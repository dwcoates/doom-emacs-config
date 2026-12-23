package workspace

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// finishedAt is the instant the purge tests' workspaces finished.
var finishedAt = time.Date(2026, 12, 1, 9, 0, 0, 0, time.UTC)

// finishedWorkspace registers ID at a fresh worktree, finished at AT.
func finishedWorkspace(t *testing.T, f *fixture, id ids.WorkspaceID, at time.Time) wsm.Workspace {
	t.Helper()
	ws := f.workspace(id, t.TempDir())
	ws.Finished = true
	ws.Finish = &wsm.Finish{At: at, By: wsm.FinishByUser, Outcome: wsm.OutcomeDelivered}
	f.db.with(ws)
	return ws
}

// threadToPurge registers a finished learn chat thread whose directory holds
// a file.
func (f *fixture) threadToPurge(t *testing.T) wsm.Workspace {
	t.Helper()
	dir := filepath.Join(f.home, "zettel", "threads", "why")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "notes"), []byte("x"), 0o644); err != nil {
		t.Fatal(err)
	}
	ws := wsm.Workspace{ID: "t1", Kind: wsm.WorkspaceKindThread, Dir: dir, Name: "why", Finished: true,
		Finish: &wsm.Finish{At: finishedAt, By: wsm.FinishByUser, Outcome: wsm.OutcomeDelivered}}
	f.db.with(ws)
	return ws
}

// purgeOf runs the purge of RECORD on F's verbs, logging to F's logger.
func purgeOf(f *fixture, record wsm.Workspace) error {
	return f.verbs.(*verbs).purge(context.Background(), f.log.logger, record)
}

func TestPurgeDueAt(t *testing.T) {
	owed := finishedAt.Add(time.Hour)
	tests := []struct {
		name          string
		record        wsm.Workspace
		wantPurgeable bool
		wantAt        time.Time
	}{
		{name: "an open workspace is never purged", record: wsm.Workspace{ID: "w1"}},
		{name: "a finished lead is never purged", record: wsm.Workspace{ID: "w1", Finished: true, Leads: wsm.SpaceRepository, Finish: &wsm.Finish{At: finishedAt}}},
		{name: "a finished workspace is due PurgeAge after its finish", record: wsm.Workspace{ID: "w1", Finished: true, Finish: &wsm.Finish{At: finishedAt}},
			wantPurgeable: true, wantAt: finishedAt.Add(PurgeAge)},
		{name: "a purge already owed is due at once", record: wsm.Workspace{ID: "w1", Finished: true, PurgeOwedAt: &owed, Finish: &wsm.Finish{At: finishedAt}},
			wantPurgeable: true},
		{name: "a finish with no record is due at once", record: wsm.Workspace{ID: "w1", Finished: true}, wantPurgeable: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			at, purgeable := purgeDueAt(tt.record)

			// Assert
			if purgeable != tt.wantPurgeable || !at.Equal(tt.wantAt) {
				t.Fatalf("purgeDueAt = %v, %v; want %v, %v", at, purgeable, tt.wantAt, tt.wantPurgeable)
			}
		})
	}
}

func TestPurgeDeletesEverythingButTheBranch(t *testing.T) {
	// Arrange: a finished workspace whose tree was left on disk and whose
	// shim is still held.
	f := newFixture(t)
	ws := finishedWorkspace(t, f, "w1", finishedAt)
	f.fleet.live["w1"] = true

	// Act
	err := purgeOf(f, ws)

	// Assert
	if err != nil {
		t.Fatalf("purge: %v", err)
	}
	if !slices.Equal(f.fleet.fences, []string{"fence w1", "release w1"}) {
		t.Fatalf("fences = %v, want the starts fenced across the purge and released", f.fleet.fences)
	}
	if !slices.Equal(f.db.owedNukes, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("owed purges = %v, want w1 owed", f.db.owedNukes)
	}
	if len(f.shim.killedSession) != 1 || len(f.fleet.stopped) != 1 {
		t.Fatalf("kills %v, stops %+v; want the held session ended", f.shim.killedSession, f.fleet.stopped)
	}
	if want := []nukedWorktree{{RepoDir: filepath.Dir(ws.Dir), WorktreeDir: ws.Dir}}; !slices.Equal(f.git.removed, want) {
		t.Fatalf("removed = %+v, want the left tree removed forced, %+v", f.git.removed, want)
	}
	if len(f.git.nuked) != 0 || len(f.git.deletedBranches) != 0 {
		t.Fatalf("nuked %+v, deleted branches %v; want the branch kept", f.git.nuked, f.git.deletedBranches)
	}
	if !slices.Equal(f.account.deletedProjects, []string{ws.Dir}) {
		t.Fatalf("deleted projects = %v, want the workspace's transcripts", f.account.deletedProjects)
	}
	if !slices.Equal(f.db.forgotten, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("forgotten = %v, want w1", f.db.forgotten)
	}
	if len(f.sidebar.snapshotRegistries()) == 0 {
		t.Fatal("the roster was not republished after the purge")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "purged the finished workspace; its branch is kept"}); !ok {
		t.Fatalf("records = %+v, want the purge at info", f.log.logger.Records())
	}
}

func TestPurgeLeavesWhatIsAlreadyGone(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, f *fixture, ws wsm.Workspace)
	}{
		{name: "no session is held", arrange: func(*testing.T, *fixture, wsm.Workspace) {}},
		{name: "the tree is already gone", arrange: func(t *testing.T, f *fixture, ws wsm.Workspace) {
			if err := os.RemoveAll(ws.Dir); err != nil {
				t.Fatal(err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			ws := finishedWorkspace(t, f, "w1", finishedAt)
			tt.arrange(t, f, ws)
			_, statErr := os.Stat(ws.Dir)
			treeGone := os.IsNotExist(statErr)

			// Act
			err := purgeOf(f, ws)

			// Assert
			if err != nil {
				t.Fatalf("purge: %v", err)
			}
			if len(f.fleet.stopped) != 0 || len(f.shim.killedSession) != 0 {
				t.Fatalf("stops %+v, kills %v; want no session ended where none is held", f.fleet.stopped, f.shim.killedSession)
			}
			if treeGone != (len(f.git.removed) == 0) {
				t.Fatalf("removed = %+v with the tree gone %v; want a removal only of a present tree", f.git.removed, treeGone)
			}
			if !slices.Equal(f.db.forgotten, []ids.WorkspaceID{"w1"}) || len(f.account.deletedProjects) != 1 {
				t.Fatalf("forgotten %v, deleted projects %v; want the purge finished", f.db.forgotten, f.account.deletedProjects)
			}
		})
	}
}

func TestPurgeOfAThreadDeletesItsGraphAndDirectory(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.threadToPurge(t)

	// Act
	err := purgeOf(f, ws)

	// Assert
	if err != nil {
		t.Fatalf("purge: %v", err)
	}
	if !slices.Equal(f.threads.deleted, []ids.WorkspaceID{ws.ID}) {
		t.Fatalf("deleted graphs = %v, want the thread's", f.threads.deleted)
	}
	if _, statErr := os.Stat(ws.Dir); !os.IsNotExist(statErr) {
		t.Fatalf("the thread's directory survived: %v", statErr)
	}
	if len(f.git.removed) != 0 || len(f.git.nuked) != 0 {
		t.Fatalf("removed %+v, nuked %+v; want git untouched for a thread", f.git.removed, f.git.nuked)
	}
	if !slices.Equal(f.account.deletedProjects, []string{ws.Dir}) || !slices.Equal(f.db.forgotten, []ids.WorkspaceID{ws.ID}) {
		t.Fatalf("deleted projects %v, forgotten %v; want the thread's transcripts and record gone", f.account.deletedProjects, f.db.forgotten)
	}
}

func TestPurgeWaitsForTheWorkspacesThatNameItAsTheirParent(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := finishedWorkspace(t, f, "w1", finishedAt)
	child := f.workspace("w2", t.TempDir())
	parent := ws.ID
	child.Parent = &parent
	f.db.with(child)

	// Act
	err := purgeOf(f, ws)

	// Assert
	if !errors.Is(err, errHasChildren) {
		t.Fatalf("purge = %v, want errHasChildren", err)
	}
	if len(f.fleet.fences) != 0 || len(f.db.owedNukes) != 0 || len(f.account.deletedProjects) != 0 || len(f.db.forgotten) != 0 {
		t.Fatalf("fences %v, owed %v, deleted %v, forgotten %v; want nothing done", f.fleet.fences, f.db.owedNukes, f.account.deletedProjects, f.db.forgotten)
	}
}

// TestPurgeStopsAtEachFailure covers every step's failure: it is returned,
// recorded at error where the purge records it, and leaves every later step
// undone. A failure after the purge is owed leaves it owed.
func TestPurgeStopsAtEachFailure(t *testing.T) {
	tests := []struct {
		name        string
		thread      bool
		arrange     func(f *fixture)
		wantOwed    bool
		wantDeleted bool
		// wantErr is what the answer says, for a failure that is not the
		// fakes' own errFake.
		wantErr string
		message string
	}{
		{name: "the child check cannot read the registry", arrange: func(f *fixture) { f.db.listWorkspacesErr = errFake },
			message: "could not read the workspaces for the child check; nothing was purged"},
		{name: "the start under way does not end", arrange: func(f *fixture) { f.fleet.fenceErr = errFake },
			message: "the workspace's start under way did not end; nothing was purged"},
		{name: "the purge cannot be owed", arrange: func(f *fixture) { f.db.oweNukeErr = errFake },
			message: "could not record the purge as owed; nothing was deleted"},
		{name: "the held session cannot be ended", arrange: func(f *fixture) { f.fleet.live["w1"] = true; f.fleet.stopErr = errFake },
			wantOwed: true, message: "could not stop the shim process"},
		{name: "the repository cannot be resolved", arrange: func(f *fixture) { f.db.repositories = nil },
			wantOwed: true, wantErr: `repository "repo-1" is not registered`, message: "could not resolve the repository to remove the worktree from; nothing more was purged"},
		{name: "the left tree cannot be removed", arrange: func(f *fixture) { f.git.removeErr = errFake },
			wantOwed: true, message: "could not remove the worktree left behind; nothing more was purged"},
		{name: "the thread's graph cannot be deleted", thread: true, arrange: func(f *fixture) { f.threads.err = errFake },
			wantOwed: true, message: "could not delete the thread's graph"},
		{name: "the transcripts cannot be deleted", arrange: func(f *fixture) { f.account.deleteProjectErr = errFake },
			wantOwed: true},
		{name: "the record cannot be forgotten", arrange: func(f *fixture) { f.db.forgetErr = errFake },
			wantOwed: true, wantDeleted: true, message: "could not forget the workspace's record; its transcripts are deleted, and the purge stays owed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			var ws wsm.Workspace
			if tt.thread {
				ws = f.threadToPurge(t)
			} else {
				ws = finishedWorkspace(t, f, "w1", finishedAt)
			}
			tt.arrange(f)

			// Act
			err := purgeOf(f, ws)

			// Assert
			if err == nil || (tt.wantErr == "" && !errors.Is(err, errFake)) || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("purge = %v, want the step's failure", err)
			}
			if owed := len(f.db.owedNukes) == 1; owed != tt.wantOwed {
				t.Fatalf("owed purges = %v, want owed %v", f.db.owedNukes, tt.wantOwed)
			}
			if deleted := len(f.account.deletedProjects) == 1; deleted != tt.wantDeleted {
				t.Fatalf("deleted projects = %v, want deleted %v", f.account.deletedProjects, tt.wantDeleted)
			}
			if len(f.db.forgotten) != 0 || len(f.sidebar.registries) != 0 {
				t.Fatalf("forgotten %v, republishes %d; want the record kept", f.db.forgotten, len(f.sidebar.registries))
			}
			if tt.message != "" {
				if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Message: tt.message}); !ok {
					t.Fatalf("records = %+v, want %q at error", f.log.logger.Records(), tt.message)
				}
			}
		})
	}
}

func TestPurgeOfAnOpenWorkspacePanics(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("purge of an open workspace did not panic")
		}
	}()

	// Act
	_ = purgeOf(f, ws)
}

func TestPurgeDue(t *testing.T) {
	// Arrange: at NOW, w-old and w-new are due (w-old finished first), w-soon
	// is not yet, nor w-later, w-skip is skipped though due, w-parent waits on its
	// child w-kid, and w-fail's record cannot be forgotten.
	now := finishedAt.Add(PurgeAge + 2*time.Hour)
	f := newFixture(t)
	finishedWorkspace(t, f, "w-new", finishedAt.Add(time.Hour))
	finishedWorkspace(t, f, "w-old", finishedAt)
	soon := finishedWorkspace(t, f, "w-soon", finishedAt.Add(5*time.Hour))
	finishedWorkspace(t, f, "w-later", finishedAt.Add(9*time.Hour))
	finishedWorkspace(t, f, "w-skip", finishedAt)
	finishedWorkspace(t, f, "w-parent", finishedAt.Add(time.Minute))
	kid := f.workspace("w-kid", t.TempDir())
	parent := ids.WorkspaceID("w-parent")
	kid.Parent = &parent
	f.db.with(kid)
	finishedWorkspace(t, f, "w-fail", finishedAt.Add(30*time.Minute))
	f.db.forgetErrFor = map[ids.WorkspaceID]error{"w-fail": errFake}
	skip := func(ws ids.WorkspaceID) bool { return ws == "w-skip" }

	// Act
	pass, failures, err := f.verbs.PurgeDue(context.Background(), now, skip)

	// Assert
	if err != nil {
		t.Fatalf("PurgeDue: %v", err)
	}
	if want := []ids.WorkspaceID{"w-old", "w-new"}; !slices.Equal(pass.Purged, want) {
		t.Fatalf("purged = %v, want %v, oldest first", pass.Purged, want)
	}
	if want := soon.Finish.At.Add(PurgeAge); !pass.Next.Equal(want) {
		t.Fatalf("next = %v, want w-soon's due %v", pass.Next, want)
	}
	if len(failures) != 1 || failures[0].Workspace != "w-fail" || !errors.Is(failures[0].Err, errFake) {
		t.Fatalf("failures = %+v, want w-fail's alone", failures)
	}
	for _, untouched := range []ids.WorkspaceID{"w-skip", "w-parent", "w-soon", "w-later", "w-kid"} {
		if _, ok := f.db.workspaces[untouched]; !ok {
			t.Fatalf("%s was purged, want it kept", untouched)
		}
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelDebug, Operation: opPurge,
		Message: "the finished workspace is due, and waits for the workspaces that name it as their parent to be purged first"})
	if !ok || record.Context[dlog.KeyWorkspaceID] != "w-parent" {
		t.Fatalf("record = %+v, want w-parent's wait at debug", record)
	}
}

func TestPurgeDueWithNothingLeftAnswersNoNext(t *testing.T) {
	// Arrange
	f := newFixture(t)
	finishedWorkspace(t, f, "w1", finishedAt)
	f.workspace("w2", t.TempDir())

	// Act
	pass, failures, err := f.verbs.PurgeDue(context.Background(), finishedAt.Add(PurgeAge), func(ids.WorkspaceID) bool { return false })

	// Assert
	if err != nil || len(failures) != 0 || !slices.Equal(pass.Purged, []ids.WorkspaceID{"w1"}) || !pass.Next.IsZero() {
		t.Fatalf("PurgeDue = %+v, %+v, %v; want w1 purged at its due instant and no next", pass, failures, err)
	}
}

func TestPurgeDueFailsWhenTheRegistryCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.listWorkspacesErr = errFake

	// Act
	_, _, err := f.verbs.PurgeDue(context.Background(), finishedAt, func(ids.WorkspaceID) bool { return false })

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("PurgeDue = %v, want the list failure", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge, Message: "could not list the workspaces to purge the finished ones"}); !ok {
		t.Fatalf("records = %+v, want the failure at error", f.log.logger.Records())
	}
}

func TestPurgeDueCutShortByTheDaemonStoppingIsNoFailure(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.listWorkspacesErr = context.Canceled
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	_, _, err := f.verbs.PurgeDue(ctx, finishedAt, func(ids.WorkspaceID) bool { return false })

	// Assert
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("PurgeDue = %v, want the cancellation", err)
	}
	if rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge}); ok {
		t.Fatalf("recorded %+v at error, want none: the stop is no fault", rec)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "the pass that purges the finished workspaces ended with its call before it read them; the next pass reads them"}); !ok {
		t.Fatalf("records = %+v, want the stop at info", f.log.logger.Records())
	}
}

// TestFinishOwedPurges covers the boot's sweep: an owed purge is finished, one
// that fails again stays owed with its ERROR, and a finished workspace that
// owes none is left alone.
func TestFinishOwedPurges(t *testing.T) {
	owed := time.Unix(5, 0)
	tests := []struct {
		name          string
		removeErr     error
		wantForgotten []ids.WorkspaceID
		wantRecord    dlog.RecordQuery
	}{
		{
			name:          "an owed purge is finished",
			wantForgotten: []ids.WorkspaceID{"w-owed"},
			wantRecord:    dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "finished a purge that had stopped part way"},
		},
		{
			name:       "a purge that fails again stays owed",
			removeErr:  errors.New("fatal: unable to remove the aside copy"),
			wantRecord: dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge, Message: "an owed purge could not be finished; it stays owed for the next boot"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			finishedWorkspace(t, f, "w-clean", time.Now())
			ws := finishedWorkspace(t, f, "w-owed", finishedAt)
			ws.PurgeOwedAt = &owed
			f.db.with(ws)
			f.git.removeErr = tt.removeErr

			// Act.
			err := f.verbs.FinishOwedPurges(context.Background())

			// Assert.
			if err != nil {
				t.Fatalf("FinishOwedPurges: %v", err)
			}
			if !slices.Equal(f.db.forgotten, tt.wantForgotten) {
				t.Fatalf("forgotten = %v, want %v", f.db.forgotten, tt.wantForgotten)
			}
			if slices.Contains(f.db.owedNukes, "w-clean") {
				t.Fatal("a workspace that owes no purge was purged")
			}
			rec, ok := dlog.FindRecord(f.log.logger.Records(), tt.wantRecord)
			if !ok {
				t.Fatalf("records = %+v, want %+v", f.log.logger.Records(), tt.wantRecord)
			}
			if rec.Context[dlog.KeyWorkspaceID] != "w-owed" {
				t.Fatalf("record = %+v, want it naming w-owed", rec)
			}
		})
	}
}

func TestFinishOwedPurgesSurfacesAnUnreadableRegistry(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.listWorkspacesErr = errors.New("the database is gone")

	// Act.
	err := f.verbs.FinishOwedPurges(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the database is gone") {
		t.Fatalf("FinishOwedPurges = %v, want the list failure", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge, Message: "could not list the workspaces to finish the owed purges"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}

func TestUndoCreationDestroysAndPurgesTheWorkspace(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())

	// Act
	err := f.verbs.UndoCreation(context.Background(), "w1")

	// Assert
	if err != nil {
		t.Fatalf("UndoCreation: %v", err)
	}
	if len(f.fleet.stopped) != 1 {
		t.Fatalf("stops = %+v, want the session ended", f.fleet.stopped)
	}
	if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].By != wsm.FinishByDaemon || closures[0].Outcome != wsm.OutcomeAbandoned {
		t.Fatalf("finish records = %+v, want the daemon's abandoned finish", closures)
	}
	if want := []nukedWorktree{{RepoDir: filepath.Dir(ws.Dir), WorktreeDir: ws.Dir, Branch: ws.Branch}}; !slices.Equal(f.git.nuked, want) {
		t.Fatalf("nuked = %+v, want the worktree and its branch destroyed, %+v", f.git.nuked, want)
	}
	if !slices.Equal(f.account.deletedProjects, []string{ws.Dir}) || !slices.Equal(f.db.forgotten, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("deleted projects %v, forgotten %v; want the workspace purged", f.account.deletedProjects, f.db.forgotten)
	}
}

func TestUndoCreationStopsAtEachFailure(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(f *fixture)
		wantNuked  bool
		wantRecord dlog.RecordQuery
	}{
		{name: "the finish cannot be recorded", arrange: func(f *fixture) { f.db.setClosedErr = errFake },
			wantRecord: dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge, Message: "could not record the undone creation finished; nothing was destroyed"}},
		{name: "the worktree and branch cannot be destroyed", arrange: func(f *fixture) { f.git.nukeErr = errFake },
			wantRecord: dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge, Message: "could not destroy the worktree and branch"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act
			err := f.verbs.UndoCreation(context.Background(), "w1")

			// Assert
			if !errors.Is(err, errFake) {
				t.Fatalf("UndoCreation = %v, want the failure", err)
			}
			if len(f.git.nuked) != 0 || len(f.account.deletedProjects) != 0 || len(f.db.forgotten) != 0 {
				t.Fatalf("nuked %+v, deleted %v, forgotten %v; want nothing destroyed or purged", f.git.nuked, f.account.deletedProjects, f.db.forgotten)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), tt.wantRecord); !ok {
				t.Fatalf("records = %+v, want %+v", f.log.logger.Records(), tt.wantRecord)
			}
		})
	}
}

// scriptedPass is a Purger's pass whose answers a test scripts, recording
// what the skip each call was handed said of w1 and w2 at that call.
type scriptedPass struct {
	pass     PurgePass
	failures []PurgeFailure
	err      error
	skipped  [][2]bool
}

func (s *scriptedPass) run(_ context.Context, _ time.Time, skip func(ids.WorkspaceID) bool) (PurgePass, []PurgeFailure, error) {
	s.skipped = append(s.skipped, [2]bool{skip("w1"), skip("w2")})
	return s.pass, s.failures, s.err
}

func TestPurgerRecordsEachFailureOnceAndSkipsItAfter(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	next := finishedAt.Add(time.Hour)
	pass := &scriptedPass{pass: PurgePass{Next: next}, failures: []PurgeFailure{{Workspace: "w1", Err: errFake}}}
	p := NewPurger(pass.run, closedLatch(), func() time.Time { return finishedAt }, log)

	// Act
	first := p.once(context.Background())
	pass.failures = nil
	second := p.once(context.Background())

	// Assert
	if !first.Equal(next) || !second.Equal(next) {
		t.Fatalf("next = %v, %v; want %v each", first, second, next)
	}
	if want := [][2]bool{{false, false}, {true, false}}; !slices.Equal(pass.skipped, want) {
		t.Fatalf("skipped (w1, w2) per pass = %v, want %v: w1 skipped only once it failed", pass.skipped, want)
	}
	var failed int
	for _, r := range log.Records() {
		if r.Level == dlog.LevelError && r.Operation == opPurge && r.Context["workspace"] == "w1" {
			failed++
		}
	}
	if failed != 1 {
		t.Fatalf("records = %+v, want w1's failure recorded once", log.Records())
	}
}

func TestPurgerRecordsWhatItPurged(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	pass := &scriptedPass{pass: PurgePass{Purged: []ids.WorkspaceID{"w1", "w2"}}}
	p := NewPurger(pass.run, closedLatch(), func() time.Time { return finishedAt }, log)

	// Act
	next := p.once(context.Background())

	// Assert
	if !next.IsZero() {
		t.Fatalf("next = %v, want none", next)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "purged the finished workspaces that were due"})
	if !ok || record.Context["purged"] != 2 {
		t.Fatalf("record = %+v, want the two purges counted", record)
	}
}

func TestPurgerAnswersNoNextWhenItsPassFails(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	pass := &scriptedPass{pass: PurgePass{Next: finishedAt}, err: errFake}
	p := NewPurger(pass.run, closedLatch(), func() time.Time { return finishedAt }, log)

	// Act
	next := p.once(context.Background())

	// Assert: the pass recorded its own failure; the purger adds none.
	if !next.IsZero() || len(log.Records()) != 0 {
		t.Fatalf("next = %v, records %+v; want no next and nothing recorded", next, log.Records())
	}
}

// closedLatch is a promotion latch already closed: a handle writing from the
// start.
func closedLatch() <-chan struct{} {
	latch := make(chan struct{})
	close(latch)
	return latch
}

// latchedPass records each pass on ran, so a test observes a pass without
// a sleep.
type latchedPass struct {
	ran chan struct{}
}

func (l *latchedPass) run(context.Context, time.Time, func(ids.WorkspaceID) bool) (PurgePass, []PurgeFailure, error) {
	l.ran <- struct{}{}
	return PurgePass{}, nil, nil
}

func TestThePurgerPassesOnlyOnceTheHandleWrites(t *testing.T) {
	// Arrange: a joining successor's handle, promoted later.
	log := dlog.NewTestLogger()
	latch := make(chan struct{})
	pass := &latchedPass{ran: make(chan struct{})}
	p := NewPurger(pass.run, latch, time.Now, log)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	done := make(chan struct{})
	go func() {
		defer close(done)
		p.Run(ctx)
	}()

	// Act: promote the handle, then stop the purger.
	close(latch)
	<-pass.ran
	cancel()
	<-done

	// Assert: the pass ran, and ran once.
	select {
	case <-pass.ran:
		t.Fatal("a second pass ran")
	default:
	}
}

func TestThePurgerStoppedBeforeTheHandleWritesPurgesNothing(t *testing.T) {
	// Arrange: a latch that never closes.
	log := dlog.NewTestLogger()
	pass := &latchedPass{ran: make(chan struct{}, 1)}
	p := NewPurger(pass.run, make(chan struct{}), time.Now, log)
	ctx, cancel := context.WithCancel(context.Background())

	// Act
	cancel()
	p.Run(ctx)

	// Assert: no pass ran, and the wait was recorded.
	select {
	case <-pass.ran:
		t.Fatal("a pass ran against a read-only handle")
	default:
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "the purger waits for this daemon's state handle to write; a joining successor purges nothing"}); !ok {
		t.Fatalf("records = %+v, want the wait recorded", log.Records())
	}
}

func TestAHandleWritingFromTheStartRecordsNoWait(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	pass := &latchedPass{ran: make(chan struct{}, 1)}
	p := NewPurger(pass.run, closedLatch(), time.Now, log)
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan struct{})
	go func() {
		defer close(done)
		p.Run(ctx)
	}()

	// Act
	<-pass.ran
	cancel()
	<-done

	// Assert
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "the purger waits for this daemon's state handle to write; a joining successor purges nothing"}); ok {
		t.Fatalf("records = %+v, want no wait recorded for a handle writing from the start", log.Records())
	}
}

func TestAFinishWakesThePurger(t *testing.T) {
	// Arrange
	p := NewPurger((&scriptedPass{}).run, closedLatch(), time.Now, dlog.NewTestLogger())

	// Act
	p.Finished(wsm.Workspace{ID: "w1"}, wsm.OutcomeDelivered)
	p.Finished(wsm.Workspace{ID: "w2"}, wsm.OutcomeAbandoned)

	// Assert: one wake stands however many finishes arrived.
	select {
	case <-p.wake:
	default:
		t.Fatal("no wake stands after a finish")
	}
	select {
	case <-p.wake:
		t.Fatal("a second wake stands, want the wakes coalesced")
	default:
	}
}

func TestPurgeOfAWorkspaceReopenedSinceItWasReadPurgesNothing(t *testing.T) {
	// Arrange: the store refuses the owed mark of a row that is open again.
	f := newFixture(t)
	ws := finishedWorkspace(t, f, "w1", finishedAt)
	f.db.oweNukeErr = wsm.ErrNotFinished

	// Act
	err := purgeOf(f, ws)

	// Assert
	if !errors.Is(err, errReopened) {
		t.Fatalf("purge = %v, want errReopened", err)
	}
	if len(f.account.deletedProjects) != 0 || len(f.db.forgotten) != 0 {
		t.Fatalf("deleted projects %v, forgotten %v; want nothing purged", f.account.deletedProjects, f.db.forgotten)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPurge, Message: "the workspace was reopened before its purge; nothing was purged"}); !ok {
		t.Fatalf("records = %+v, want the reopen recorded at info", f.log.logger.Records())
	}
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError {
			t.Fatalf("records = %+v, want no error for a reopen", f.log.logger.Records())
		}
	}
}

func TestPurgeDueCountsAReopenedWorkspaceAsNoFailure(t *testing.T) {
	// Arrange
	f := newFixture(t)
	finishedWorkspace(t, f, "w1", finishedAt)
	f.db.oweNukeErr = wsm.ErrNotFinished

	// Act
	pass, failures, err := f.verbs.PurgeDue(context.Background(), finishedAt.Add(PurgeAge+time.Hour), func(ids.WorkspaceID) bool { return false })

	// Assert
	if err != nil || len(failures) != 0 || len(pass.Purged) != 0 {
		t.Fatalf("PurgeDue = (%+v, %v, %v), want nothing purged and no failure", pass, failures, err)
	}
}
