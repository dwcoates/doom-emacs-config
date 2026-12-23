package workspace

import (
	"context"
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
	"zettel/daemon/internal/wsm/wsmtest"
)

// testMissingDirOp is the operation the tests' settlements are recorded under.
const testMissingDirOp = "daemon.test.missing_dir"

// errGone is the stat error a settlement is handed.
var errGone = &fs.PathError{Op: "stat", Path: "/gone", Err: fs.ErrNotExist}

func TestSettleMissingDirectory(t *testing.T) {
	merged := time.Unix(1, 0)
	tests := []struct {
		name         string
		arrange      func(f *fixture, ws wsm.Workspace)
		wantRestored bool
		wantMessage  string
		wantRestErr  bool
	}{
		{
			name:         "the branch survives: recreated, left open",
			arrange:      func(f *fixture, ws wsm.Workspace) { withBranch(f, ws) },
			wantRestored: true,
			wantMessage:  "the workspace directory was gone; its worktree was recreated from its branch",
		},
		{
			name:        "the branch is gone: closed by the daemon",
			arrange:     func(*fixture, wsm.Workspace) {},
			wantMessage: "the workspace directory is gone; the workspace is finished as abandoned",
		},
		{
			name: "the workspace was merged: closed, never recreated",
			arrange: func(f *fixture, ws wsm.Workspace) {
				withBranch(f, ws)
				ws.MergedAt = &merged
				f.db.with(ws)
			},
			wantMessage: "the workspace directory is gone; the workspace is finished as abandoned",
		},
		{
			name: "git cannot add the worktree: closed, carrying the restore's error",
			arrange: func(f *fixture, ws wsm.Workspace) {
				withBranch(f, ws)
				f.git.restoreErr = errors.New("git exploded")
			},
			wantMessage: "the workspace directory is gone; the workspace is finished as abandoned",
			wantRestErr: true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := goneWorkspace(t, f)
			tt.arrange(f, ws)
			ws = f.db.workspaces["w1"]

			// Act.
			restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

			// Assert.
			if err != nil || restored != tt.wantRestored {
				t.Fatalf("SettleMissingDirectory = (%v, %v), want (%v, nil)", restored, err, tt.wantRestored)
			}
			closures := f.db.closures["w1"]
			if tt.wantRestored && len(closures) != 0 {
				t.Fatalf("closures = %+v, want none for a recreated workspace", closures)
			}
			if !tt.wantRestored && (len(closures) != 1 || closures[0].By != wsm.FinishByDaemon || closures[0].Outcome != wsm.OutcomeAbandoned) {
				t.Fatalf("closures = %+v, want one abandoned finish by the daemon", closures)
			}
			record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: testMissingDirOp, Message: tt.wantMessage})
			if !ok {
				t.Fatalf("no INFO record %q under %s: %+v", tt.wantMessage, testMissingDirOp, f.log.logger.Records())
			}
			if record.Context[dlog.KeyWorkspaceID] != "w1" || record.Context["error"] != errGone.Error() {
				t.Fatalf("record = %+v, want the workspace and the stat error", record)
			}
			if _, carried := record.Context["restore_error"]; carried != tt.wantRestErr {
				t.Fatalf("restore_error carried = %v, want %v: %+v", carried, tt.wantRestErr, record.Context)
			}
			if _, warned := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelWarn, Operation: testMissingDirOp}); warned {
				t.Fatalf("the ruled settlement was recorded at WARN: %+v", f.log.logger.Records())
			}
		})
	}
}

// TestSettleMissingDirectoryLeavesAWorkspaceThatOwesANuke pins the guard: a
// workspace whose tree a stopped nuke set aside is neither recreated from the
// branch the nuke has yet to delete nor closed; it is left for the nuke.
func TestSettleMissingDirectoryLeavesAWorkspaceThatOwesANuke(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	withBranch(f, ws)
	owed := time.Unix(5, 0)
	ws = f.db.workspaces["w1"]
	ws.PurgeOwedAt = &owed
	f.db.with(ws)

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if err != nil || restored {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, nil)", restored, err)
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none for a workspace that owes a nuke", closures)
	}
	for _, call := range f.git.gitCalls {
		if strings.HasPrefix(call, "restore ") {
			t.Fatalf("git calls = %v, want no restore", f.git.gitCalls)
		}
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: testMissingDirOp, Message: "the workspace directory is gone because a nuke is under way; it is left for the nuke to finish"}); !ok {
		t.Fatalf("records = %+v, want the owed nuke recorded", f.log.logger.Records())
	}
}

func TestSettleMissingDirectoryLeavesARepositorysLeadOpen(t *testing.T) {
	// Arrange: the repository's main checkout is gone, its branch with it.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	ws = f.db.workspaces["w1"]
	ws.Leads = wsm.SpaceRepository
	f.db.with(ws)

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert: never closed, never restored, and said at ERROR.
	if err != nil || restored {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, nil)", restored, err)
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none: a repository's lead never closes", closures)
	}
	for _, call := range f.git.gitCalls {
		if strings.HasPrefix(call, "restore ") {
			t.Fatalf("git calls = %v, want no restore", f.git.gitCalls)
		}
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: testMissingDirOp, Message: "the repository's main checkout is gone; its lead stays open until the repository is retired"}); !ok {
		t.Fatalf("records = %+v, want the gone checkout recorded at error", f.log.logger.Records())
	}
}

// TestSettleMissingDirectoryLeavesAWorkspaceThatOwesItsWorktree pins that a
// lead whose worktree is still owed is neither restored nor closed: its
// directory was never made, and its owed create makes it.
func TestSettleMissingDirectoryLeavesAWorkspaceThatOwesItsWorktree(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	owed := time.Unix(5, 0)
	ws = f.db.workspaces["w1"]
	ws.WorktreeOwedAt = &owed
	f.db.with(ws)

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if err != nil || restored {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, nil)", restored, err)
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none for a workspace that owes its worktree", closures)
	}
	for _, call := range f.git.gitCalls {
		if strings.HasPrefix(call, "restore ") {
			t.Fatalf("git calls = %v, want no restore", f.git.gitCalls)
		}
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: testMissingDirOp,
		Message: "the workspace's directory is not made yet because it still owes its worktree; it is left for its owed create"}); !ok {
		t.Fatalf("records = %+v, want the owed worktree recorded", f.log.logger.Records())
	}
}

// TestSettleMissingDirectoryActsOnTheRowReadAfterTheStat pins the re-read: a
// caller's row read before a landing stamped and closed it never sends a
// restore into the removal still holding the branch (deploy
// 2026-11-17T00:29:50).
func TestSettleMissingDirectoryActsOnTheRowReadAfterTheStat(t *testing.T) {
	merged := time.Unix(1, 0)
	tests := []struct {
		name   string
		landed func(ws wsm.Workspace) wsm.Workspace
	}{
		{name: "merged and closed meanwhile", landed: func(ws wsm.Workspace) wsm.Workspace {
			ws.MergedAt, ws.Finished = &merged, true
			return ws
		}},
		{name: "closed meanwhile", landed: func(ws wsm.Workspace) wsm.Workspace {
			ws.Finished = true
			return ws
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := goneWorkspace(t, f)
			withBranch(f, ws)
			stale := f.db.workspaces["w1"]
			f.db.with(tt.landed(stale))

			// Act.
			restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, stale, errGone)

			// Assert.
			if err != nil || restored {
				t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, nil)", restored, err)
			}
			if closures := f.db.closures["w1"]; len(closures) != 0 {
				t.Fatalf("closures = %+v, want none for a row already closed", closures)
			}
			for _, call := range f.git.gitCalls {
				if strings.HasPrefix(call, "restore ") {
					t.Fatalf("git calls = %v, want no restore", f.git.gitCalls)
				}
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: testMissingDirOp, Message: "the workspace directory is gone and the workspace was closed meanwhile; it is left closed"}); !ok {
				t.Fatalf("records = %+v, want the closed row recorded", f.log.logger.Records())
			}
		})
	}
}

func TestSettleMissingDirectorySurfacesAFailedReRead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	withBranch(f, ws)
	f.db.workspaceErr = errors.New("registry down")

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if restored || err == nil || !strings.Contains(err.Error(), "registry down") {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want the read's failure", restored, err)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: testMissingDirOp})
	if !ok || record.Context["cause"] != "registry down" || record.Context[dlog.KeyWorkspaceID] != "w1" {
		t.Fatalf("ERROR record = (%+v, %v), want the read's cause and the workspace", record, ok)
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none after a failed read", closures)
	}
	for _, call := range f.git.gitCalls {
		if strings.HasPrefix(call, "restore ") {
			t.Fatalf("git calls = %v, want no restore", f.git.gitCalls)
		}
	}
}

func TestSettleMissingDirectorySurfacesAFailedClose(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	f.db.setClosedErr = errors.New("database is locked")

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if restored || err == nil || !strings.Contains(err.Error(), "database is locked") {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want the close's failure", restored, err)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: testMissingDirOp})
	if !ok || record.Context["cause"] != "database is locked" || record.Context[dlog.KeyWorkspaceID] != "w1" {
		t.Fatalf("ERROR record = (%+v, %v), want the close's cause and the workspace", record, ok)
	}
	if _, closedInfo := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: testMissingDirOp}); closedInfo {
		t.Fatalf("a close that was not written was stated at INFO: %+v", f.log.logger.Records())
	}
}

func TestPublishRegistrySettlesAMissingDirectory(t *testing.T) {
	tests := []struct {
		name       string
		branch     bool
		wantClosed bool
	}{
		{name: "a surviving branch recreates the worktree and keeps the row open", branch: true, wantClosed: false},
		{name: "no branch closes the row", branch: false, wantClosed: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := goneWorkspace(t, f)
			if tt.branch {
				withBranch(f, ws)
			}

			// Act.
			if err := f.verbs.PublishRegistry(context.Background()); err != nil {
				t.Fatalf("PublishRegistry: %v", err)
			}

			// Assert.
			if got := f.db.closedFlags["w1"]; got != tt.wantClosed {
				t.Fatalf("closed = %v, want %v", got, tt.wantClosed)
			}
			if restored := len(f.git.restored) == 1; restored != tt.branch {
				t.Fatalf("restored = %v, want a restore %v", f.git.restored, tt.branch)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRegister}); !ok {
				t.Fatalf("the settlement was not recorded at INFO under %s: %+v", opRegister, f.log.logger.Records())
			}
		})
	}
}

func TestSettleMissingDirectoryHoldsTheWorkspacesDirectoryGateAcrossTheRestore(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	withBranch(f, ws)
	heldDuringRestore, gate := watchDirGateDuringRestore(f, "w1")

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if err != nil || !restored {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (true, nil)", restored, err)
	}
	if !*heldDuringRestore {
		t.Fatal("the directory gate was free while the settle restored the worktree")
	}
	if !gate.TryLock() {
		t.Fatal("the directory gate stayed held after the settle answered")
	}
}

func TestSettleMissingDirectoryBindsADirectoryRestoredMeanwhile(t *testing.T) {
	// Arrange: an open holding the gate first brought the directory back.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	withBranch(f, ws)
	if err := os.MkdirAll(ws.Dir, 0o755); err != nil {
		t.Fatalf("make the restored directory: %v", err)
	}

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if err != nil || !restored {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (true, nil)", restored, err)
	}
	if len(f.git.restored) != 0 {
		t.Fatalf("restored = %+v, want no restore into a directory that is there", f.git.restored)
	}
	if got := f.footer.dirs["w1"]; got != ws.Dir {
		t.Fatalf("footer bound dir = %q, want %q", got, ws.Dir)
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none", closures)
	}
	want := "the workspace directory was gone and was restored meanwhile; its views are bound"
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: testMissingDirOp, Message: want}); !ok {
		t.Fatalf("no INFO record %q: %+v", want, f.log.logger.Records())
	}
}

func TestSettleMissingDirectorySurfacesAFailedBindOfADirectoryRestoredMeanwhile(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	if err := os.MkdirAll(ws.Dir, 0o755); err != nil {
		t.Fatalf("make the restored directory: %v", err)
	}
	f.footer.setDirErr = errors.New("bind exploded")

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if restored || err == nil || !strings.Contains(err.Error(), "bind exploded") {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, the bind's error)", restored, err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRegister, Message: "a resolver could not be bound to the workspace's directory"}); !ok {
		t.Fatalf("no ERROR record of the failed bind: %+v", f.log.logger.Records())
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none", closures)
	}
}

func TestSettleMissingDirectorySurfacesAFailedNamingOfADirectoryRestoredMeanwhile(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	if err := os.MkdirAll(ws.Dir, 0o755); err != nil {
		t.Fatalf("make the restored directory: %v", err)
	}
	f.db.sessionErr = errors.New("session exploded")

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if restored || err == nil || !strings.Contains(err.Error(), "session exploded") {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, the naming's error)", restored, err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRegister, Message: "could not read the workspace's account root for its topbar"}); !ok {
		t.Fatalf("no ERROR record of the failed naming: %+v", f.log.logger.Records())
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none", closures)
	}
}

func TestSettleMissingDirectorySurfacesAStatThatCannotTell(t *testing.T) {
	// Arrange: the directory's parent cannot be searched, so the stat under
	// the gate answers neither "there" nor "gone".
	f := newFixture(t)
	ws := goneWorkspace(t, f)
	withBranch(f, ws)
	parent := filepath.Dir(ws.Dir)
	if err := os.Chmod(parent, 0); err != nil {
		t.Fatalf("lock the parent: %v", err)
	}
	t.Cleanup(func() { _ = os.Chmod(parent, 0o755) })

	// Act.
	restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

	// Assert.
	if restored || err == nil {
		t.Fatalf("SettleMissingDirectory = (%v, %v), want (false, the stat's error)", restored, err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: testMissingDirOp, Message: "could not tell again whether the workspace directory is gone; it is left as it is"}); !ok {
		t.Fatalf("no ERROR record of the stat: %+v", f.log.logger.Records())
	}
	if len(f.git.restored) != 0 {
		t.Fatalf("restored = %+v, want no restore", f.git.restored)
	}
	if closures := f.db.closures["w1"]; len(closures) != 0 {
		t.Fatalf("closures = %+v, want none", closures)
	}
}

// TestSettleMissingDirectoryCutsASpaceLeadsGoneBranchAgain covers a lead made
// with its space whose worktree and branch both went (the landed-worktree
// reaper once removed them): its branch is cut again at its parent branch's
// tip, as it was first cut, and the lead stays open. A workspace leading no
// space, or the repository's, has nothing to cut again from.
func TestSettleMissingDirectoryCutsASpaceLeadsGoneBranchAgain(t *testing.T) {
	cases := []struct {
		leads   wsm.SpaceKind
		wantCut bool
	}{
		{leads: wsm.SpaceSubsection, wantCut: true},
		{leads: wsm.SpaceOneShots, wantCut: true},
		{leads: wsm.SpaceMergeQueue, wantCut: true},
		{leads: wsm.LeadsNothing, wantCut: false},
	}
	for _, tc := range cases {
		t.Run(string(tc.leads), func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := goneWorkspace(t, f)
			ws.Leads = tc.leads
			ws.ParentBranch = "master"
			f.db.with(ws)
			f.git.existingBranches = map[string]bool{"master": true}

			// Act.
			restored, err := f.verbs.SettleMissingDirectory(context.Background(), testMissingDirOp, ws, errGone)

			// Assert.
			if err != nil || restored != tc.wantCut {
				t.Fatalf("SettleMissingDirectory = (%v, %v), want (%v, nil)", restored, err, tc.wantCut)
			}
			if !tc.wantCut {
				if len(f.git.created) != 0 || !f.db.closedFlags["w1"] {
					t.Fatalf("created %+v, closed %v; want nothing cut and the row closed", f.git.created, f.db.closedFlags["w1"])
				}
				return
			}
			want := createdWorktree{filepath.Dir(ws.Dir), ws.Branch, "master", ws.Dir}
			if len(f.git.created) != 1 || f.git.created[0] != want || len(f.git.restored) != 0 {
				t.Fatalf("created %+v, restored %+v; want exactly %+v cut", f.git.created, f.git.restored, want)
			}
			if f.db.closedFlags["w1"] {
				t.Fatal("the lead whose worktree was cut again was closed")
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opOpen,
				Message: "the workspace's directory was gone; cut its space's lead's branch again at its parent branch's tip"}); !ok {
				t.Fatalf("no INFO %s record of the cut: %+v", opOpen, f.log.logger.Records())
			}
		})
	}
}

// TestPublishRegistrySettlesASpaceLeadsMissingDirectory covers the leads the
// arrangement's members leave out (wsm.Arrangement.SpaceLeads): an open
// subsection or one-shots lead whose directory is gone is settled by the
// roster's publish, and one that still owes its worktree is left for its
// owed create.
func TestPublishRegistrySettlesASpaceLeadsMissingDirectory(t *testing.T) {
	cases := []struct {
		name    string
		leads   wsm.SpaceKind
		owed    bool
		wantCut bool
	}{
		{name: "a subsection's lead is cut again", leads: wsm.SpaceSubsection, wantCut: true},
		{name: "the one-shots' lead is cut again", leads: wsm.SpaceOneShots, wantCut: true},
		{name: "a lead owing its worktree is left for its owed create", leads: wsm.SpaceSubsection, owed: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := goneWorkspace(t, f)
			ws.Leads = tc.leads
			ws.ParentBranch = "master"
			if tc.owed {
				owed := wsmtest.LeadWorktreeOwedAt
				ws.WorktreeOwedAt = &owed
			}
			f.db.with(ws)
			f.git.existingBranches = map[string]bool{"master": true}

			// Act.
			if err := f.verbs.PublishRegistry(context.Background()); err != nil {
				t.Fatalf("PublishRegistry: %v", err)
			}

			// Assert.
			if cut := len(f.git.created) == 1; cut != tc.wantCut {
				t.Fatalf("created %+v, want a cut %v", f.git.created, tc.wantCut)
			}
			if f.db.closedFlags["w1"] {
				t.Fatal("the publish closed the space's lead")
			}
		})
	}
}

// TestSettleGoneDirectory covers the publish walk's one settle of a
// workspace's directory: a standing directory may be bound, an owed worktree
// and a closed row are left as they are, and an open row whose directory is
// gone is settled.
func TestSettleGoneDirectory(t *testing.T) {
	cases := []struct {
		name        string
		present     bool
		owed        bool
		closed      bool
		wantPresent bool
		wantClosed  bool
	}{
		{name: "a standing directory may be bound", present: true, wantPresent: true},
		{name: "an owed worktree is left for its owed create", owed: true},
		{name: "a closed row whose directory is gone is left closed", closed: true, wantClosed: true},
		{name: "an open row whose directory is gone is settled", wantClosed: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := goneWorkspace(t, f)
			if tc.present {
				if err := os.MkdirAll(ws.Dir, 0o755); err != nil {
					t.Fatalf("make the directory: %v", err)
				}
			}
			if tc.owed {
				owed := wsmtest.LeadWorktreeOwedAt
				ws.WorktreeOwedAt = &owed
			}
			ws.Finished = tc.closed
			f.db.with(ws)
			if tc.closed {
				f.db.closedFlags["w1"] = true
			}

			// Act.
			present, err := f.verbs.(*verbs).settleGoneDirectory(context.Background(), ws)

			// Assert.
			if err != nil || present != tc.wantPresent {
				t.Fatalf("settleGoneDirectory = (%v, %v), want (%v, nil)", present, err, tc.wantPresent)
			}
			if got := f.db.closedFlags["w1"]; got != tc.wantClosed {
				t.Fatalf("closed = %v, want %v", got, tc.wantClosed)
			}
		})
	}
}
