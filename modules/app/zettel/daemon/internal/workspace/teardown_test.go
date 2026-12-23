package workspace

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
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
	// Arrange: Kill ends the session; only a finish removes the worktree.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if len(f.git.nuked) != 0 || len(f.git.removedClean) != 0 || len(f.git.removed) != 0 {
		t.Fatalf("nuked %+v, removed clean %+v, removed %+v; want the worktree and branch left intact", f.git.nuked, f.git.removedClean, f.git.removed)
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
// still succeed -- there is no session to terminate -- and leave the
// workspace open.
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

	// Assert: the teardown still ran -- the shim was stopped, no terminal was
	// recorded for a session that never existed, and the record survives open.
	if len(f.fleet.stopped) != 1 {
		t.Fatalf("stopped sessions = %+v, want the shim stopped", f.fleet.stopped)
	}
	if f.db.closedFlags["w1"] {
		t.Fatal("Kill() finished a session-less workspace, want it left open")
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

func TestKillClosesTheOrphansWhenItsSessionsEndCancelsTheRequest(t *testing.T) {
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
	if len(f.sidebar.registries) == 0 {
		t.Fatal("the roster was not republished after the kill whose request was cancelled")
	}
}

// TestKillLeavesTheWorkspaceOpen pins P1 of the finished-is-the-only-ending
// record: a kill ends only the session, so nothing is finished, and the
// roster is republished with the row still open.
func TestKillLeavesTheWorkspaceOpen(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Kill(context.Background(), "w1"); err != nil {
		t.Fatalf("Kill: %v", err)
	}

	// Assert.
	if f.db.closedFlags["w1"] || len(f.db.closures["w1"]) != 0 {
		t.Fatalf("finished %v, finish records %+v; want the workspace left open", f.db.closedFlags["w1"], f.db.closures["w1"])
	}
	registries := f.sidebar.snapshotRegistries()
	if len(registries) == 0 {
		t.Fatal("the roster was not republished after the kill")
	}
	found := false
	for _, w := range registries[len(registries)-1].Workspaces {
		if w.ID == "w1" {
			found = !w.Finished
		}
	}
	if !found {
		t.Fatalf("the roster's last registry = %+v, want w1 in it, open", registries[len(registries)-1].Workspaces)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opKill, Message: "killed the workspace's session; the workspace stays open"}); !ok {
		t.Fatalf("records = %+v, want the kill recorded at info", f.log.logger.Records())
	}
}

// TestKillOfARepositoryLeadEndsItsSession covers the lead: a kill ends only a
// session, so the lead's is ended like any other and the lead stays open.
func TestKillOfARepositoryLeadEndsItsSession(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	lead := f.workspace("w1", t.TempDir())
	lead.Leads = wsm.SpaceRepository
	f.db.with(lead)

	// Act.
	err := f.verbs.Kill(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Kill = %v, want the lead's session ended", err)
	}
	if len(f.shim.killedSession) != 1 || len(f.fleet.stopped) != 1 || f.db.closedFlags["w1"] {
		t.Fatalf("kills %v, stops %+v, finished %v; want the session ended and the lead open", f.shim.killedSession, f.fleet.stopped, f.db.closedFlags["w1"])
	}
}

func TestBeginKillTearsNothingDownBeforeItsTeardownRuns(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.fleet.live["w1"] = true

	// Act.
	teardown, err := f.verbs.BeginKill(context.Background(), "w1")

	// Assert.
	if err != nil || teardown == nil {
		t.Fatalf("BeginKill = (%v, %v), want a teardown", teardown != nil, err)
	}
	if len(f.shim.killedSession) != 0 || len(f.fleet.stopped) != 0 || len(f.sidebar.registries) != 0 {
		t.Fatalf("the fast half acted: kills=%v stops=%v republishes=%d", f.shim.killedSession, f.fleet.stopped, len(f.sidebar.registries))
	}
}

func TestTheKillTeardownEndsTheSession(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.fleet.live["w1"] = true
	teardown, err := f.verbs.BeginKill(context.Background(), "w1")
	if err != nil {
		t.Fatalf("BeginKill: %v", err)
	}

	// Act.
	if err := teardown(context.Background()); err != nil {
		t.Fatalf("teardown: %v", err)
	}

	// Assert.
	if len(f.shim.killedSession) != 1 || len(f.fleet.stopped) != 1 {
		t.Fatalf("kills %v, stops %+v; want the session killed by the teardown", f.shim.killedSession, f.fleet.stopped)
	}
}

func TestBeginKillRefusesAWorkspaceThatIsNotThisDaemons(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.owner.standing = StandingTransferringAway

	// Act.
	teardown, err := f.verbs.BeginKill(context.Background(), "w1")

	// Assert.
	if err == nil || teardown != nil {
		t.Fatalf("BeginKill = (%v, %v), want a refusal and no teardown", teardown != nil, err)
	}
	if len(f.shim.killedSession) != 0 || len(f.fleet.stopped) != 0 {
		t.Fatalf("kills %v, stops %+v; want nothing ended for a refused kill", f.shim.killedSession, f.fleet.stopped)
	}
}
