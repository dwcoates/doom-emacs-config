package workspace

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

func TestKillForcesTheSessionDeath(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.shim.killedSession) != 1 || !f.shim.killedSession[0] {
		t.Fatalf("KillSession forces = %v, want exactly one forced kill", f.shim.killedSession)
	}
}

func TestKillStopsTheShimEvenWhenTheSessionWillNotAnswer(t *testing.T) {
	// Arrange: a shim that refuses the forced kill is not a reason to leave the
	// workspace alive.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.shim.killSessionErr = errors.New("the query refused to end")

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.fleet.stopped) != 1 || !f.fleet.stopped[0].Force {
		t.Fatalf("stopped sessions = %+v, want one forced stop", f.fleet.stopped)
	}
}

func TestKillClosesTheOrphanedTurns(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert: the terminal is REHYDRATABLE, so the record says how it died.
	terminal, ok := f.db.terminals["w1"]
	if !ok || terminal.Kind != "killed" {
		t.Fatalf("session terminal = %+v, want a killed terminal", terminal)
	}
}

func TestKillMarksTheRosterRowClosed(t *testing.T) {
	// Arrange: Emacs derives its tab set from closed = true.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if !f.db.closedFlags["w1"] {
		t.Fatal("Kill() did not mark the roster row closed")
	}
}

func TestKillRecordsTheUsersClose(t *testing.T) {
	// Arrange: KillWorkspace is the user's own gesture.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert: both of the kill's close writes name the user.
	closures := f.db.closures["w1"]
	if len(closures) != 2 {
		t.Fatalf("close records = %+v, want the fast half's and the teardown's", closures)
	}
	for _, closure := range closures {
		if closure.By != wsm.FinishByUser || closure.At.IsZero() {
			t.Fatalf("close record = %+v, want the user's with its instant", closure)
		}
	}
}

func TestKillTellsItsCloseAsAKill(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert: the close that tells the workspace's followers is the fast
	// half's, the first write.
	closures := f.db.closures["w1"]
	if len(closures) == 0 || closures[0].How != wsm.HowKilled {
		t.Fatalf("close records = %+v, want the first told as a kill", closures)
	}
}

func TestNukeTellsItsCloseAsANuke(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Nuke(context.Background(), "w1"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert.
	closures := f.db.closures["w1"]
	if len(closures) == 0 || closures[0].How != wsm.HowNuked {
		t.Fatalf("close records = %+v, want the first told as a nuke", closures)
	}
}

func TestKillLeavesTheWorkspaceRecordInPlace(t *testing.T) {
	// Arrange: Kill destroys no data.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.db.forgotten) != 0 {
		t.Fatalf("forgotten workspaces = %v, want none", f.db.forgotten)
	}
}

func TestKillLeavesTheWorktreeAndBranchIntact(t *testing.T) {
	// Arrange: Kill ends the session; only Nuke destroys the checkout.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.git.nuked) != 0 || len(f.git.removedClean) != 0 {
		t.Fatalf("nuked %+v, removed %+v; want the worktree and branch left intact", f.git.nuked, f.git.removedClean)
	}
}

func TestKillWithNoLiveSessionStillStopsTheShim(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.shim.killedSession) != 0 {
		t.Fatalf("KillSession calls = %v, want none without a live session", f.shim.killedSession)
	}
}

// TestKillWithoutASessionRowSucceedsAndTearsDown covers the freshly-opened
// workspace whose session bring-up never ran: it has a roster row but no
// session, so recording a terminal answers wsm.ErrNotFound. Killing it must
// still succeed and tear the workspace down -- there is no session to
// terminate.
func TestKillWithoutASessionRowSucceedsAndTearsDown(t *testing.T) {
	// Arrange: no session row, so the terminal write answers the wsm not-found
	// sentinel exactly as the store does.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.setTerminalErr = fmt.Errorf("wsm: session for workspace %s: %w", "w1", wsm.ErrNotFound)

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert: the teardown still ran -- the roster row is closed, no terminal
	// was recorded for a session that never existed, and the record survives.
	if !f.db.closedFlags["w1"] {
		t.Fatal("Kill() did not mark the roster row closed for a session-less workspace")
	}
	if _, ok := f.db.terminals["w1"]; ok {
		t.Fatalf("terminal recorded = %+v, want none for a session-less workspace", f.db.terminals["w1"])
	}
	if len(f.db.forgotten) != 0 {
		t.Fatalf("forgotten workspaces = %v, want none", f.db.forgotten)
	}
}

// TestKillWithASessionRecordsTheTerminal is the regression lock: a workspace
// that HAS a session still records its killed terminal exactly as before.
func TestKillWithASessionRecordsTheTerminal(t *testing.T) {
	// Arrange: the default fixture has a session and no terminal-write failure.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	terminal, ok := f.db.terminals["w1"]
	if !ok || terminal.Kind != "killed" {
		t.Fatalf("session terminal = %+v, want a killed terminal recorded", terminal)
	}
}

// TestKillFailsWhenTheTerminalWriteFailsForAnExistingSession locks the error
// handling: only the not-found sentinel is benign. A real failure recording a
// terminal for a session that DOES exist still fails the kill.
func TestKillFailsWhenTheTerminalWriteFailsForAnExistingSession(t *testing.T) {
	// Arrange: a non-not-found failure from the terminal write.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.setTerminalErr = errFake

	// Act.
	err := f.verbs.Kill(context.Background(), "w1")

	// Assert.
	if err == nil {
		t.Fatal("Kill() = nil error, want the terminal-write failure surfaced")
	}
	if !strings.Contains(err.Error(), "record the terminal") {
		t.Fatalf("Kill() error = %v, want it to name the terminal record failure", err)
	}
}

func TestNukeDestroysTheWorktreeAndTheBranch(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Nuke(context.Background(), "w1"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert.
	if len(f.git.nuked) != 1 {
		t.Fatalf("nuked worktrees = %+v, want exactly one", f.git.nuked)
	}
	if f.git.nuked[0].WorktreeDir != ws.Dir || f.git.nuked[0].Branch != ws.Branch {
		t.Fatalf("nuked %+v, want the workspace's own dir and branch", f.git.nuked[0])
	}
}

func TestNukeLeavesTheRoster(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Nuke(context.Background(), "w1"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert.
	if len(f.db.forgotten) != 1 || f.db.forgotten[0] != "w1" {
		t.Fatalf("forgotten workspaces = %v, want w1", f.db.forgotten)
	}
	registries := f.sidebar.snapshotRegistries()
	if len(registries) == 0 {
		t.Fatal("the roster was handed no registry after the nuke")
	}
	for _, w := range registries[len(registries)-1].Workspaces {
		if w.ID == "w1" {
			t.Fatalf("the roster's last registry still carries %+v, want the row gone", w)
		}
	}
}

func TestNukeKillsALiveSessionFirst(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.fleet.live["w1"] = true
	nukedAtKill := -1
	f.shim.onKillSession = func() { nukedAtKill = len(f.git.nuked) }

	// Act.
	if err := f.verbs.Nuke(context.Background(), "w1"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert: the kill ran before any worktree was removed.
	if len(f.shim.killedSession) != 1 {
		t.Fatalf("KillSession calls = %v, want one before the nuke", f.shim.killedSession)
	}
	if nukedAtKill != 0 || len(f.git.nuked) != 1 {
		t.Fatalf("worktrees removed when KillSession was asked = %d (after: %d), want none before the kill and one after", nukedAtKill, len(f.git.nuked))
	}
}

func TestNukeForgetsNothingWhenTheDestructionFails(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.git.nukeErr = errors.New("the worktree is locked")

	// Act.
	err := f.verbs.Nuke(context.Background(), "w1")

	// Assert.
	if err == nil {
		t.Fatal("Nuke() = nil error, want the git failure surfaced")
	}
	if len(f.db.forgotten) != 0 {
		t.Fatalf("forgotten workspaces = %v, want none after a failed destruction", f.db.forgotten)
	}
}

func TestNukeRefusesAnUnregisteredRepository(t *testing.T) {
	// Arrange: the repository the worktree belongs to is not in the registry.
	f := newFixture(t)
	f.db.with(f.workspace("w1", t.TempDir()))
	f.db.repositories = nil

	// Act.
	err := f.verbs.Nuke(context.Background(), "w1")

	// Assert.
	if err == nil {
		t.Fatal("Nuke() = nil error, want the unregistered repository surfaced")
	}
}

// TestNukeAnswersGitFailedWithGitsOwnAccount covers the arm the contract spells
// for a destruction git would not perform: the caller learns what could not be
// destroyed, not merely that something went wrong.
func TestNukeAnswersGitFailedWithGitsOwnAccount(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.git.nukeErr = errors.New("fatal: unable to remove worktree")

	// Act.
	err := f.verbs.Nuke(context.Background(), "w1")

	// Assert.
	var refusal *Refusal
	if !errors.As(err, &refusal) {
		t.Fatalf("Nuke() = %v, want a *Refusal naming git_failed", err)
	}
	if refusal.Arm != ArmGitFailed {
		t.Fatalf("refusal arm = %q, want %q", refusal.Arm, ArmGitFailed)
	}
	if !strings.Contains(refusal.Reason, "unable to remove worktree") {
		t.Fatalf("refusal reason = %q, want git's own account", refusal.Reason)
	}
}

// TestKillAbandonsTheWorkspacesWaitingMerge covers the one door a queued
// merge's workspace can leave through: Close refuses while a merge is queued,
// but Kill never blocks, so the merge has to be told the workspace is gone.
func TestKillAbandonsTheWorkspacesWaitingMerge(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.merge.closed) != 1 || f.merge.closed[0] != "w1" {
		t.Fatalf("merges told of the close = %v, want exactly the killed workspace", f.merge.closed)
	}
}

// TestNukeAbandonsTheWorkspacesWaitingMerge is the same for the nuke, which
// destroys the very worktree the merge would have run against.
func TestNukeAbandonsTheWorkspacesWaitingMerge(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Nuke(context.Background(), "w1"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert.
	if len(f.merge.closed) != 1 || f.merge.closed[0] != "w1" {
		t.Fatalf("merges told of the nuke = %v, want exactly the nuked workspace", f.merge.closed)
	}
}

// TestKillArmsTheStandDownLatchBeforeTheForcedKill covers the order the
// unconditional process stop depends on: the stop after a kill that did not
// answer is a teardown this daemon ordered, and the latch is what says so to
// every side that later sees the shim go.
func TestKillArmsTheStandDownLatchBeforeTheForcedKill(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if !f.shim.standDownBeforeKill {
		t.Fatal("the stand-down latch was not armed before the forced KillSession")
	}
}

// TestKillRecordsTheUnansweredSessionKillByWhoOrderedIt covers the record: an
// unanswered kill inside a stand-down this daemon ordered is the escalation
// working and is INFO, while one outside such a stand-down -- a DETACHED
// client, whose process is the successor daemon's -- stays a WARN.
func TestKillRecordsTheUnansweredSessionKillByWhoOrderedIt(t *testing.T) {
	tests := []struct {
		name      string
		refused   bool
		wantLevel string
	}{
		{name: "the daemon ordered this stand-down", refused: false, wantLevel: "info"},
		{name: "the kill is outside a stand-down this daemon ordered", refused: true, wantLevel: "warn"},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.shim.standDownRefused = tt.refused
			f.shim.killSessionErr = errors.New("the shim never answered")

			// Act.
			if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
				t.Fatalf("Kill: %v", err)
			}

			// Assert.
			for _, record := range f.log.logger.Records() {
				if record.Message != "the forced KillSession did not answer" {
					continue
				}
				if record.Level != tt.wantLevel {
					t.Fatalf("the unanswered kill was recorded at %q, want %q", record.Level, tt.wantLevel)
				}
				return
			}
			t.Fatalf("records = %+v, want the unanswered kill recorded at %s", f.log.logger.Records(), tt.wantLevel)
		})
	}
}

// ---- the fast half: the workspace is closed before its teardown runs ----

// beginVerbs are the two verbs with a fast half, run against one fixture.
var beginVerbs = []struct {
	name  string
	begin func(f *fixture) (Teardown, error)
}{
	{name: "kill", begin: func(f *fixture) (Teardown, error) { return f.verbs.BeginKill(context.Background(), "w1") }},
	{name: "nuke", begin: func(f *fixture) (Teardown, error) { return f.verbs.BeginNuke(context.Background(), "w1") }},
}

func TestBeginMarksTheWorkspaceClosedBeforeItsTeardownRuns(t *testing.T) {
	for _, tt := range beginVerbs {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.fleet.live["w1"] = true

			// Act.
			teardown, err := tt.begin(f)

			// Assert.
			if err != nil || teardown == nil {
				t.Fatalf("begin = (%v, %v), want a teardown", teardown != nil, err)
			}
			if !f.db.closedFlags["w1"] {
				t.Fatal("the workspace is not closed after the fast half")
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republishes = %d, want the close published at once", len(f.sidebar.registries))
			}
			if len(f.shim.killedSession) != 0 || len(f.fleet.stopped) != 0 || len(f.git.nuked) != 0 {
				t.Fatalf("the fast half tore something down: kills=%v stops=%v nuked=%v",
					f.shim.killedSession, f.fleet.stopped, f.git.nuked)
			}
			if len(f.merge.closed) != 1 {
				t.Fatalf("merges dropped = %v, want the queued merge dropped", f.merge.closed)
			}
		})
	}
}

func TestTheTeardownKillsTheSessionTheFastHalfLeftAlive(t *testing.T) {
	for _, tt := range beginVerbs {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.fleet.live["w1"] = true
			teardown, err := tt.begin(f)
			if err != nil {
				t.Fatalf("begin: %v", err)
			}

			// Act.
			if err := teardown(context.Background()); err != nil {
				t.Fatalf("teardown: %v", err)
			}

			// Assert.
			if len(f.shim.killedSession) != 1 {
				t.Fatalf("KillSession calls = %v, want the session killed by the teardown", f.shim.killedSession)
			}
		})
	}
}

func TestBeginRefusesAWorkspaceThatIsNotThisDaemonsAndClosesNothing(t *testing.T) {
	for _, tt := range beginVerbs {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.owner.standing = StandingTransferringAway

			// Act.
			teardown, err := tt.begin(f)

			// Assert.
			if err == nil || teardown != nil {
				t.Fatalf("begin = (%v, %v), want a refusal and no teardown", teardown != nil, err)
			}
			if _, set := f.db.closedFlags["w1"]; set {
				t.Fatal("a refused verb marked the workspace closed")
			}
			if len(f.merge.closed) != 0 {
				t.Fatalf("merges dropped = %v, want none for a refused verb", f.merge.closed)
			}
		})
	}
}

func TestBeginFailsLoudlyWhenTheCloseCannotBeRecorded(t *testing.T) {
	for _, tt := range beginVerbs {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.setClosedErr = errFake

			// Act.
			teardown, err := tt.begin(f)

			// Assert.
			if err == nil || teardown != nil {
				t.Fatalf("begin = (%v, %v), want the failure and no teardown", teardown != nil, err)
			}
			if !strings.Contains(err.Error(), "record closed") {
				t.Fatalf("error = %v, want it to name the close record", err)
			}
			awaitRecord(t, f, "error", "daemon.workspace."+tt.name)
			if len(f.sidebar.registries) != 0 {
				t.Fatalf("roster republishes = %d, want none for an unrecorded close", len(f.sidebar.registries))
			}
		})
	}
}

func TestAKillOrNukeOfAParentWithOpenChildrenLeavesItsMergeQueued(t *testing.T) {
	tests := []struct {
		name  string
		op    string
		begin func(f *fixture) error
	}{
		{name: "kill", op: opKill, begin: func(f *fixture) error { _, err := f.verbs.BeginKill(context.Background(), "w1"); return err }},
		{name: "nuke", op: opNuke, begin: func(f *fixture) error { _, err := f.verbs.BeginNuke(context.Background(), "w1"); return err }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.setClosedErr = errOpenChildren

			// Act.
			err := tt.begin(f)

			// Assert.
			requireFamilyAnswer(t, f, err, errOpenChildren, tt.op)
			if len(f.merge.closed) != 0 {
				t.Fatalf("merges dropped = %v, want the queued merge left standing", f.merge.closed)
			}
		})
	}
}

// threadToNuke registers a zettel chat thread whose directory holds a file.
func (f *fixture) threadToNuke(t *testing.T) wsm.Workspace {
	t.Helper()
	dir := filepath.Join(f.home, "zettel", "threads", "why")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "notes"), []byte("x"), 0o644); err != nil {
		t.Fatal(err)
	}
	ws := wsm.Workspace{ID: "t1", Kind: wsm.WorkspaceKindThread, Dir: dir, Name: "why"}
	f.db.with(ws)
	return ws
}

func TestNukeOfAThreadDeletesItsGraphAndDirectory(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.threadToNuke(t)

	// Act
	err := f.verbs.Nuke(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Nuke: %v", err)
	}
	if !slices.Equal(f.threads.deleted, []ids.WorkspaceID{ws.ID}) {
		t.Fatalf("deleted graphs = %v, want the thread's", f.threads.deleted)
	}
	if _, statErr := os.Stat(ws.Dir); !os.IsNotExist(statErr) {
		t.Fatalf("the thread's directory survived: %v", statErr)
	}
	if len(f.git.nuked) != 0 {
		t.Fatalf("git nuked %+v, want git untouched for a thread", f.git.nuked)
	}
	if !slices.Equal(f.db.forgotten, []ids.WorkspaceID{ws.ID}) {
		t.Fatalf("forgotten = %v, want the thread", f.db.forgotten)
	}
}

func TestNukeOfAThreadWhoseGraphWillNotGoForgetsNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.threadToNuke(t)
	f.threads.err = errors.New("zettelclient: DeleteThread: unavailable")

	// Act
	err := f.verbs.Nuke(context.Background(), ws.ID)

	// Assert
	var refusal *Refusal
	if !errors.As(err, &refusal) || refusal.Arm != ArmThreadDeleteFailed || !strings.Contains(refusal.Reason, "unavailable") {
		t.Fatalf("Nuke = %v, want thread_delete_failed carrying zettel's account", err)
	}
	if _, statErr := os.Stat(ws.Dir); statErr != nil {
		t.Fatalf("the directory went with the graph still standing: %v", statErr)
	}
	if len(f.db.forgotten) != 0 {
		t.Fatalf("forgotten = %v, want the record kept", f.db.forgotten)
	}
}

func TestNukeOfAThreadWhoseDirectoryWillNotGoKeepsTheRecord(t *testing.T) {
	// Arrange: the directory's parent refuses writes, so it cannot be removed.
	f := newFixture(t)
	ws := f.threadToNuke(t)
	parent := filepath.Dir(ws.Dir)
	if err := os.Chmod(parent, 0o500); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = os.Chmod(parent, 0o755) })

	// Act
	err := f.verbs.Nuke(context.Background(), ws.ID)

	// Assert
	var refusal *Refusal
	if !errors.As(err, &refusal) || refusal.Arm != ArmThreadDeleteFailed || !strings.Contains(refusal.Reason, ws.Dir) {
		t.Fatalf("Nuke = %v, want thread_delete_failed naming the directory", err)
	}
	if len(f.db.forgotten) != 0 {
		t.Fatalf("forgotten = %v, want the record kept", f.db.forgotten)
	}
	if !hasRecord(f, "error", opNuke) {
		t.Fatal("no error record for the directory that would not go")
	}
}

// TestNukeOwesItselfBeforeItDestroysAnything pins the mark a stopped nuke is
// finished from: it is recorded before git destroys the worktree.
func TestNukeOwesItselfBeforeItDestroysAnything(t *testing.T) {
	// Arrange: git fails, so the nuke stops part way.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.git.nukeErr = errors.New("fatal: unable to remove the aside copy")

	// Act.
	err := f.verbs.Nuke(context.Background(), "w1")

	// Assert.
	if err == nil {
		t.Fatal("Nuke() = nil error, want the git failure surfaced")
	}
	if !slices.Equal(f.db.owedNukes, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("owed nukes = %v, want w1", f.db.owedNukes)
	}
	if f.db.workspaces["w1"].PurgeOwedAt == nil {
		t.Fatal("the stopped nuke's record carries no owed mark")
	}
}

// TestNukeDestroysNothingWhenItCannotOweItself pins the mark's error path: a
// nuke that cannot record itself owed destroys nothing, forgets nothing, and
// records why at ERROR.
func TestNukeDestroysNothingWhenItCannotOweItself(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.oweNukeErr = errors.New("the database is gone")

	// Act.
	err := f.verbs.Nuke(context.Background(), "w1")

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the database is gone") {
		t.Fatalf("Nuke() = %v, want the failed mark surfaced", err)
	}
	if len(f.git.nuked) != 0 || len(f.db.forgotten) != 0 {
		t.Fatalf("nuked = %+v, forgotten = %v, want nothing destroyed", f.git.nuked, f.db.forgotten)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opNuke, Message: "could not record the nuke as owed; nothing was destroyed"}); !ok {
		t.Fatalf("records = %+v, want the failed mark at ERROR", f.log.logger.Records())
	}
}

// TestFinishOwedNukes covers the boot's sweep: an owed nuke is finished, one
// that fails again stays owed with its ERROR, and a workspace that owes none
// is left alone.
func TestFinishOwedNukes(t *testing.T) {
	owed := time.Unix(5, 0)
	tests := []struct {
		name          string
		gitErr        error
		wantForgotten []ids.WorkspaceID
		wantRecord    dlog.RecordQuery
	}{
		{
			name:          "an owed nuke is finished",
			wantForgotten: []ids.WorkspaceID{"w-owed"},
			wantRecord:    dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opNuke, Message: "finished a nuke that had stopped part way"},
		},
		{
			name:       "a nuke that fails again stays owed",
			gitErr:     errors.New("fatal: unable to remove the aside copy"),
			wantRecord: dlog.RecordQuery{Level: dlog.LevelError, Operation: opNuke, Message: "an owed nuke could not be finished; it stays owed for the next boot"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w-clean", t.TempDir())
			ws := f.workspace("w-owed", t.TempDir())
			ws.PurgeOwedAt = &owed
			f.db.with(ws)
			f.git.nukeErr = tt.gitErr

			// Act.
			err := f.verbs.(*verbs).FinishOwedPurges(context.Background())

			// Assert.
			if err != nil {
				t.Fatalf("FinishOwedPurges: %v", err)
			}
			if !slices.Equal(f.db.forgotten, tt.wantForgotten) {
				t.Fatalf("forgotten = %v, want %v", f.db.forgotten, tt.wantForgotten)
			}
			for _, n := range f.git.nuked {
				if n.WorktreeDir == f.db.workspaces["w-clean"].Dir {
					t.Fatal("a workspace that owes no nuke was nuked")
				}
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

// TestFinishOwedNukesSurfacesAnUnreadableRegistry pins the sweep's one
// returned failure, recorded at ERROR.
func TestFinishOwedNukesSurfacesAnUnreadableRegistry(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.listWorkspacesErr = errors.New("the database is gone")

	// Act.
	err := f.verbs.(*verbs).FinishOwedPurges(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the database is gone") {
		t.Fatalf("FinishOwedPurges = %v, want the list failure", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opNuke, Message: "could not list the workspaces to finish the owed nukes"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}

func TestKillClosesTheOrphansAndTheWorkspaceWhenItsSessionsEndCancelsTheRequest(t *testing.T) {
	// Arrange: the kill was asked by the session it ends, so stopping that
	// session cancels the request's context.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	f.fleet.onStop = cancel

	// Act.
	err := f.verbs.Kill(ctx, "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Kill = %v, want the kill to finish after its request was cancelled", err)
	}
	if len(f.db.orphanCtxErrs) != 1 || f.db.orphanCtxErrs[0] != nil {
		t.Fatalf("CloseOrphans ran under %v, want once under a live context", f.db.orphanCtxErrs)
	}
	if terminal, ok := f.db.terminals["w1"]; !ok || terminal.Kind != "killed" {
		t.Fatalf("session terminal = %+v, want a killed terminal", terminal)
	}
	if len(f.db.closures["w1"]) == 0 {
		t.Fatalf("close records = %+v, want the kill's close", f.db.closures["w1"])
	}
}
