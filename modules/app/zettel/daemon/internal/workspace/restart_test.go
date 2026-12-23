package workspace

import (
	"context"
	"errors"
	"fmt"
	"testing"
	"time"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

func TestRestartDelegatesToTheRelaunchEngine(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	f.rollout.awaitRelaunch(t)
	if got := f.rollout.relaunchCalls(); len(got) != 1 || got[0].Reason != rollout.ReasonRestartVerb {
		t.Fatalf("relaunches = %+v, want one restart-verb relaunch", got)
	}
}

func TestRestartForceEndsTheRunningTurnFirst(t *testing.T) {
	// Arrange: a restart is immediate, and the running turn is ended with no
	// gentleness before the bounce.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	if len(f.shim.killedTurns) != 1 || !f.shim.killedTurns[0].Force {
		t.Fatalf("killed turns = %+v, want one forced kill", f.shim.killedTurns)
	}
}

// TestRestartEndsTheTurnInsideTheBounce pins that the restart's turn kill
// runs inside the bounce, which the registry runs drained, never before the
// bounce is asked for: a turn ended before the drain released a prompt
// deferred behind it onto the shim about to be stood down.
func TestRestartEndsTheTurnInsideTheBounce(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	killedAtAsk := -1
	f.rollout.onBounceAsked = func() { killedAtAsk = len(f.shim.killedTurns) }

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	if killedAtAsk != 0 {
		t.Fatalf("turns killed when the bounce was asked = %d, want 0: the kill belongs inside the bounce", killedAtAsk)
	}
	if got := f.rollout.relaunchCalls(); len(got) != 1 || !got[0].EndsWork {
		t.Fatalf("relaunches = %+v, want one bounce handed the turn to end", got)
	}
	if len(f.shim.killedTurns) != 1 {
		t.Fatalf("killed turns = %+v, want the one kill the bounce ran", f.shim.killedTurns)
	}
}

// TestARestartTheRegistryRefusesEndsNoTurn pins that a restart the registry
// will not take leaves the running turn alone: nothing replaces the shim, so
// nothing is owed the cut.
func TestARestartTheRegistryRefusesEndsNoTurn(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	f.rollout.refuseErr = errors.New("refused")

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err == nil {
		t.Fatal("Restart = nil, want the registry's refusal")
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none", f.shim.killedTurns)
	}
	if got := f.db.owedTurns("w1"); len(got) != 0 {
		t.Fatalf("owed = %v, want nothing owed for a restart that never ran", got)
	}
}

func TestRestartOwesTheTurnItCutsItsResumption(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	if got := f.db.owedTurns("w1"); len(got) != 1 || got[0] != turn {
		t.Fatalf("owed = %v, want the cut turn %q owed its resumption", got, turn)
	}
}

// TestRestartKillStatesNoCommand pins that a restart's kill states no HOW:
// whether it is a user stop is not settled, so it relays none.
func TestRestartKillStatesNoCommand(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	if len(f.shim.killedTurns) != 1 || f.shim.killedTurns[0].CommandedBy != nil {
		t.Fatalf("killed turns = %+v, want one kill with no commanded_by", f.shim.killedTurns)
	}
}

func TestRestartWithNoTurnKillsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none", f.shim.killedTurns)
	}
}

func TestRestartPushesTheWebappReloadAfterTheRelaunch(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	f.rollout.awaitRelaunch(t)
	if got := f.rollout.reloadCalls(); len(got) != 1 {
		t.Fatalf("webapp reloads = %v, want exactly one", got)
	}
}

// TestRestartRecordsARelaunchFailure covers the record a relaunch failure
// leaves: ERROR, and no reload.
func TestRestartRecordsARelaunchFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = errors.New("the shim would not stand down")

	// Act.
	_ = f.verbs.Restart(context.Background(), "w1")

	// Assert.
	//
	// THE RECORD IS AWAITED, NOT READ ONCE. The fake fires its relaunch signal
	// from INSIDE RelaunchShim, so `awaitRelaunch` returns while the engine's
	// goroutine is still on its way to the log line this test is about; a
	// single read of the buffer saw an empty one whenever that goroutine lost
	// the race.
	f.rollout.awaitRelaunch(t)
	awaitRecord(t, f, "error", opRestart)
	if got := f.rollout.reloadCalls(); len(got) != 0 {
		t.Fatalf("webapp reloads = %v, want none after a failed relaunch", got)
	}
}

func TestAHandedAcrossRestartIsRecordedAsAnOutcome(t *testing.T) {
	// Arrange: the restart raced a handover's move and was carried with it.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = bounce.ErrHandedAcross

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert: the fake signals only once the completion has run.
	f.rollout.awaitRelaunch(t)
	const want = "the restart was handed to the daemon the workspace moved to, which runs it after its adoption"
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Operation != opRestart {
			continue
		}
		if r.Level == dlog.LevelError || r.Level == dlog.LevelWarn {
			t.Fatalf("a handed-across restart was recorded at %s: %q", r.Level, r.Message)
		}
		if r.Level == dlog.LevelInfo && r.Message == want {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want %q at INFO", f.log.logger.Records(), want)
	}
}

func TestARestartOfAWorkspaceWhoseMoveSealedIsRefusedAsMovedAway(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.refuseErr = bounce.ErrMovedAway

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert: the refusal carries the moved-away cause the transport answers
	// as transferring_away, and it is not recorded as a failure.
	if !errors.Is(err, bounce.ErrMovedAway) {
		t.Fatalf("Restart = %v, want ErrMovedAway", err)
	}
	for _, r := range f.log.logger.Records() {
		if r.Operation == opRestart && (r.Level == dlog.LevelError || r.Level == dlog.LevelWarn) {
			t.Fatalf("a moved-away restart was recorded at %s: %q", r.Level, r.Message)
		}
	}
}

func TestAnUnregisteredRestartIsRecordedAsAnOutcome(t *testing.T) {
	// Arrange: the shim departs before the registered restart is taken.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = bounce.ErrUnregistered

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert: the fake signals only once the completion has run.
	f.rollout.awaitRelaunch(t)
	const want = "the restart was unregistered: the shim it would replace departed and nothing is left to replace"
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Operation != opRestart {
			continue
		}
		if r.Level == dlog.LevelError || r.Level == dlog.LevelWarn {
			t.Fatalf("an unregistered restart was recorded at %s: %q", r.Level, r.Message)
		}
		if r.Level == dlog.LevelInfo && r.Message == want {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want %q at INFO", f.log.logger.Records(), want)
	}
	if got := f.rollout.reloadCalls(); len(got) != 0 {
		t.Fatalf("webapp reloads = %v, want none for a restart that replaced nothing", got)
	}
}

// A FAILED TURN KILL NEVER STOPS THE RESTART: it is recorded at ERROR and the
// forced bounce, which ends the turn with the shim, proceeds.
func TestRestartProceedsPastAFailedTurnKill(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	f.shim.killTurnErr = errors.New("no turn open")

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Restart = %v, want the restart accepted past the failed kill", err)
	}
	f.rollout.awaitRelaunch(t)
	awaitRecord(t, f, "error", opRestart)
}

// A TURN KILL THE VENDOR NEVER ANSWERS is bounded: the restart proceeds to its
// forced bounce once the bound ends the call.
func TestRestartProceedsPastATurnKillThatHangs(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	f.shim.killTurnHangs = true
	f.verbs.(*verbs).restartStopBound = time.Millisecond

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Restart = %v, want the restart accepted past the hung kill", err)
	}
	f.rollout.awaitRelaunch(t)
	if got := f.rollout.relaunchCalls(); len(got) != 1 {
		t.Fatalf("relaunches = %+v, want the forced bounce after the bounded kill", got)
	}
}

func TestRestartAsksForAForcedBounce(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	f.rollout.awaitRelaunch(t)
	if got := f.rollout.relaunchCalls(); len(got) != 1 || !got[0].Force {
		t.Fatalf("relaunches = %+v, want one forced bounce", got)
	}
}

func TestRestartEndsTheVendorStartRunFirst(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.fleet.vendorRunning = true

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}

	// Assert.
	if got := f.fleet.vendorCancels; len(got) != 1 || got[0] != "w1" {
		t.Fatalf("vendor-start cancellations = %v, want one for w1", got)
	}
}

// A WORKSPACE WITH NO SHIM UP IS RESTARTED BY STARTING ITS SESSION at once
// (owner ruling, 2026-10-28); there is nothing for a bounce to replace.
func TestRestartOfAWorkspaceWithNoShimStartsItsSession(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err != nil || len(f.fleet.started) != 1 || f.fleet.started[0] != "w1" {
		t.Fatalf("Restart = %v after starts %v, want w1's session started", err, f.fleet.started)
	}
	if got := f.rollout.relaunchCalls(); len(got) != 0 {
		t.Fatalf("relaunches = %+v, want no bounce of a shim that is not up", got)
	}
}

func TestARestartWhoseStartFailsAnswersRelaunchFailed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.fleet.startErr = errFake

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	asRefusal(t, err, "relaunch_failed")
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRestart}); !ok {
		t.Fatalf("records = %+v, want the failed start at ERROR", f.log.logger.Records())
	}
}

// TestRestartEmptiesNoFeed pins the scope of the feed reset: a restart resumes
// the SAME conversation, so its rows are still the conversation's and replaying
// onto them is an upsert. Only a BIND — the one verb that changes which
// conversation a workspace runs — empties the feed.
func TestRestartEmptiesNoFeed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Restart(context.Background(), "w1"); err != nil {
		t.Fatalf("Restart: %v", err)
	}
	f.rollout.awaitRelaunch(t)

	// Assert.
	if len(f.feed.resets) != 0 {
		t.Fatalf("feed resets = %+v, want none: a restart keeps the conversation's rows", f.feed.resets)
	}
}

// The registry keeps a deferred bounce's Done for the rerun, so a deferral
// told to the restart is its contract broken: recorded at ERROR, and never
// followed by the reload a finished restart pushes.
func TestADeferralToldToTheRestartIsRecordedAsAContractBreach(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = bounce.ErrDeferred

	// Act.
	_ = f.verbs.Restart(context.Background(), "w1")

	// Assert: the fake signals only once the completion has run.
	f.rollout.awaitRelaunch(t)
	const want = "the bounce registry told the restart a deferral; it owes only the rerun's outcome"
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Operation == opRestart && r.Level == dlog.LevelError && r.Message == want {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want %q at ERROR", f.log.logger.Records(), want)
	}
	if got := f.rollout.reloadCalls(); len(got) != 0 {
		t.Fatalf("webapp reloads = %v, want none for a restart that did not finish", got)
	}
}

// TestARestartAnswersAFailedRelaunchAsRelaunchFailed pins the answer: the
// restart's caller is told the relaunch failed, with its cause (owner ruling,
// 2026-10-08), never a success for a restart that did not happen.
func TestARestartAnswersAFailedRelaunchAsRelaunchFailed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = errors.New("could not take the restart-pending hold")

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	refusal, ok := AsRefusal(err)
	if !ok || refusal.Arm != "relaunch_failed" || refusal.Fields["detail"] != "could not take the restart-pending hold" {
		t.Fatalf("Restart = %v, want the relaunch_failed refusal carrying the cause", err)
	}
}

// TestARestartAnswersADeferralAsRelaunchFailed covers the contract breach: a
// deferral is no restart that happened.
func TestARestartAnswersADeferralAsRelaunchFailed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = bounce.ErrDeferred

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if refusal, ok := AsRefusal(err); !ok || refusal.Arm != "relaunch_failed" {
		t.Fatalf("Restart = %v, want the relaunch_failed refusal", err)
	}
}

// TestARestartAnswersOnlyOnceItHappened pins the order: the reload a finished
// restart pushes has been pushed by the time the restart answers.
func TestARestartAnswersOnlyOnceItHappened(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Restart = %v, want nil", err)
	}
	if got := f.rollout.reloadCalls(); len(got) != 1 {
		t.Fatalf("webapp reloads when the restart answered = %v, want the one a finished restart pushes", got)
	}
}

// TestARestartWhoseCallerLeavesAnswersTheCallersEnd covers a caller that
// stops waiting: the answer is the context's end, recorded at ERROR.
func TestARestartWhoseCallerLeavesAnswersTheCallersEnd(t *testing.T) {
	// Arrange: a bounce that never finishes.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.hold = make(chan struct{})
	t.Cleanup(func() { close(f.rollout.hold) })
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	err := f.verbs.Restart(ctx, "w1")

	// Assert.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("Restart = %v, want the caller's end", err)
	}
	awaitRecord(t, f, "error", opRestart)
}

func TestARestartTheExitEndedIsRecordedAsTheExits(t *testing.T) {
	// Arrange: the daemon exits while the restart's bounce runs.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = fmt.Errorf("rollout: relaunch: stand down: %w", bounce.ErrExiting)

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert: the restart did not happen, nothing failed, and nothing reloads.
	f.rollout.awaitRelaunch(t)
	if err == nil {
		t.Fatal("Restart = nil, want the restart answered as not done")
	}
	const want = "the daemon exited while the restart ran; it did not finish"
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Operation != opRestart {
			continue
		}
		if r.Level == dlog.LevelError || r.Level == dlog.LevelWarn {
			t.Fatalf("a restart the exit ended was recorded at %s: %q", r.Level, r.Message)
		}
		if r.Level == dlog.LevelInfo && r.Message == want {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want %q at INFO", f.log.logger.Records(), want)
	}
	if got := f.rollout.reloadCalls(); len(got) != 0 {
		t.Fatalf("webapp reloads = %v, want none for a restart that did not finish", got)
	}
}

// TestAnUnregisteredRestartAnswersSuccess covers nothing left to replace: the
// restart's purpose already holds.
func TestAnUnregisteredRestartAnswersSuccess(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = bounce.ErrUnregistered

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Restart = %v, want nil", err)
	}
}

// TestARestartSuspendsTheWorkspacesMergeBeforeTheBounceAndResumesItAfter pins
// the order (owner ruling, 2026-10-08): the merge lets go before the shim is
// replaced and is taken back once the restart finished.
func TestARestartSuspendsTheWorkspacesMergeBeforeTheBounceAndResumesItAfter(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("Restart = %v, want nil", err)
	}
	if got := f.merge.steps; len(got) != 2 || got[0] != "suspend:w1" || got[1] != "resume:w1" {
		t.Fatalf("merge steps = %v, want the suspension then the take-back", got)
	}
}

// TestARestartTakesTheMergeBackAfterAFailedRelaunch pins the take-back on
// every outcome: a failed relaunch leaves no merge suspended for good.
func TestARestartTakesTheMergeBackAfterAFailedRelaunch(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = errors.New("the prelaunch failed")

	// Act.
	_ = f.verbs.Restart(context.Background(), "w1")

	// Assert.
	if got := f.merge.steps; len(got) != 2 || got[1] != "resume:w1" {
		t.Fatalf("merge steps = %v, want the merge taken back", got)
	}
}

// TestARestartWhoseMergeWillNotLetGoIsRefused covers the merge that does not
// reach a stopping point: the restart bounces nothing, says why, and takes the
// merge back.
func TestARestartWhoseMergeWillNotLetGoIsRefused(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.merge.suspendErr = errors.New("the merge did not let go within 7s")

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	refusal, ok := AsRefusal(err)
	if !ok || refusal.Arm != "relaunch_failed" {
		t.Fatalf("Restart = %v, want the relaunch_failed refusal", err)
	}
	if got := f.rollout.relaunchCalls(); len(got) != 0 {
		t.Fatalf("relaunches = %+v, want none when the merge would not let go", got)
	}
	if got := f.merge.steps; len(got) != 2 || got[1] != "resume:w1" {
		t.Fatalf("merge steps = %v, want the merge taken back", got)
	}
	awaitRecord(t, f, "error", opRestart)
}

// TestRelaunchFailedCarriesItsDetail pins the one refusal's shape every
// relaunch_failed site shares.
func TestRelaunchFailedCarriesItsDetail(t *testing.T) {
	// Arrange: nothing beyond the inputs.

	// Act.
	refusal := relaunchFailed("w1", "the shim died")

	// Assert.
	if refusal.Rpc != "RestartWorkspace" || refusal.Arm != "relaunch_failed" || refusal.Fields["detail"] != "the shim died" {
		t.Fatalf("refusal = %+v, want RestartWorkspace's relaunch_failed carrying the detail", refusal)
	}
}

func TestStartNotZettelFaultTellsADepartureOrAVendorFaultFromAFailure(t *testing.T) {
	tests := []struct {
		name    string
		err     error
		wantNot bool
	}{
		{name: "the fleet's lifetime ended", err: fmt.Errorf("start: %w", context.Canceled), wantNot: true},
		{name: "the daemon is standing down", err: fmt.Errorf("start: %w", shimclient.ErrStandingDown), wantNot: true},
		{name: "the start's shim was taken from it mid-start", err: fmt.Errorf("start: %w", ErrShimTaken), wantNot: true},
		{name: "the vendor would not start", err: fmt.Errorf("start: %w", &startLabel{vendor: true, err: errFake}), wantNot: true},
		{name: "the network could not be reached", err: fmt.Errorf("start: %w", &startLabel{network: true, err: errFake}), wantNot: true},
		{name: "a labeled failure that is neither the vendor's nor the network's", err: fmt.Errorf("start: %w", &startLabel{err: errFake})},
		{name: "the bring-up failed", err: errFake},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			why, not := startNotZettelFault(tt.err)

			// Assert.
			if not != tt.wantNot || (not && why == "") {
				t.Fatalf("startNotZettelFault = (%q, %v), want %v with a reason", why, not, tt.wantNot)
			}
		})
	}
}

func TestARestartWhoseVendorWillNotStartIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.fleet.startErr = &startLabel{vendor: true, err: errFake}

	// Act.
	err := f.verbs.Restart(context.Background(), "w1")

	// Assert.
	asRefusal(t, err, "relaunch_failed")
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRestart}); ok {
		t.Fatalf("records = %+v, want no ERROR for a vendor that would not start", f.log.logger.Records())
	}
}

func TestARestartWhenIdleOfAnIdleWorkspaceRunsAtOnce(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	got, err := f.verbs.RestartWhenIdle(context.Background(), "w1")

	// Assert: the restart finished before the answer, and was not scheduled.
	if err != nil || got.Scheduled {
		t.Fatalf("RestartWhenIdle = (%+v, %v), want it run at once", got, err)
	}
	if reloads := f.rollout.reloadCalls(); len(reloads) != 1 {
		t.Fatalf("webapp reloads = %v, want the one a finished restart pushes", reloads)
	}
}

func TestARestartWhenIdleAsksForAnUnforcedBounce(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if _, err := f.verbs.RestartWhenIdle(context.Background(), "w1"); err != nil {
		t.Fatalf("RestartWhenIdle: %v", err)
	}

	// Assert.
	if got := f.rollout.relaunchCalls(); len(got) != 1 || got[0].Force || got[0].Reason != rollout.ReasonRestartVerb {
		t.Fatalf("relaunches = %+v, want one unforced restart-verb bounce", got)
	}
}

func TestARestartWhenIdleInterruptsNothing(t *testing.T) {
	// Arrange: a busy workspace, whose restart the registry registers.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	f.rollout.registered = &bounce.Decision{TurnInFlight: true}

	// Act.
	if _, err := f.verbs.RestartWhenIdle(context.Background(), "w1"); err != nil {
		t.Fatalf("RestartWhenIdle: %v", err)
	}

	// Assert.
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want the running turn left alone", f.shim.killedTurns)
	}
	if len(f.fleet.vendorCancels) != 0 {
		t.Fatalf("vendor starts cancelled = %v, want none", f.fleet.vendorCancels)
	}
}

func TestARestartWhenIdleOfABusyWorkspaceAnswersScheduled(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.registered = &bounce.Decision{TurnInFlight: true, DetachedWork: 2, AlreadyPending: true}

	// Act.
	got, err := f.verbs.RestartWhenIdle(context.Background(), "w1")

	// Assert.
	want := IdleRestart{Scheduled: true, TurnInFlight: true, DetachedWork: 2, AlreadyPending: true}
	if err != nil || got != want {
		t.Fatalf("RestartWhenIdle = (%+v, %v), want (%+v, nil)", got, err, want)
	}
	if reloads := f.rollout.reloadCalls(); len(reloads) != 0 {
		t.Fatalf("webapp reloads = %v, want none before the work ends", reloads)
	}
}

func TestAScheduledRestartRecordsWhatItWaitsOn(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.registered = &bounce.Decision{TurnInFlight: true, DetachedWork: 1}

	// Act.
	if _, err := f.verbs.RestartWhenIdle(context.Background(), "w1"); err != nil {
		t.Fatalf("RestartWhenIdle: %v", err)
	}

	// Assert.
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{
		Level: dlog.LevelInfo, Operation: opRestart,
		Message: "scheduled the restart for when the workspace falls idle; it runs when its work in flight ends",
	})
	if !ok {
		t.Fatalf("records = %+v, want the scheduled restart at INFO", f.log.logger.Records())
	}
	if r.Context["turn_in_flight"] != true || r.Context["detached_work"] != 1 || r.Context["already_pending"] != false {
		t.Fatalf("context = %+v, want what the restart waits on", r.Context)
	}
}

func TestAScheduledRestartRunsWhenItsWorkEnds(t *testing.T) {
	// Arrange: the restart was registered behind a running turn.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.registered = &bounce.Decision{TurnInFlight: true}
	if _, err := f.verbs.RestartWhenIdle(context.Background(), "w1"); err != nil {
		t.Fatalf("RestartWhenIdle: %v", err)
	}

	// Act: the turn ends, and the registry runs the bounce.
	f.rollout.fireRegistered(t, nil)

	// Assert.
	if reloads := f.rollout.reloadCalls(); len(reloads) != 1 {
		t.Fatalf("webapp reloads = %v, want the one a finished restart pushes", reloads)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{
		Level: dlog.LevelInfo, Operation: opRestart, Message: "restarted the workspace",
	}); !ok {
		t.Fatalf("records = %+v, want the restart recorded at INFO", f.log.logger.Records())
	}
}

func TestARestartWhenIdleOfAWorkspaceWithNoShimStartsItsSession(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false

	// Act.
	got, err := f.verbs.RestartWhenIdle(context.Background(), "w1")

	// Assert.
	if err != nil || got.Scheduled || len(f.fleet.started) != 1 || f.fleet.started[0] != "w1" {
		t.Fatalf("RestartWhenIdle = (%+v, %v) after starts %v, want w1's session started at once", got, err, f.fleet.started)
	}
}

func TestARestartWhenIdleWhoseRelaunchFailsAnswersRelaunchFailed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.relaunchErr = errors.New("prelaunch failed")

	// Act.
	_, err := f.verbs.RestartWhenIdle(context.Background(), "w1")

	// Assert.
	var refusal *Refusal
	if !errors.As(err, &refusal) || refusal.Arm != "relaunch_failed" {
		t.Fatalf("RestartWhenIdle = %v, want relaunch_failed", err)
	}
	awaitRecord(t, f, "error", opRestart)
}

func TestARestartWhenIdleTheRegistryRefusesIsLogged(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.rollout.refuseErr = errors.New("registry closed")

	// Act.
	_, err := f.verbs.RestartWhenIdle(context.Background(), "w1")

	// Assert.
	if err == nil {
		t.Fatal("RestartWhenIdle = nil, want the registry's refusal")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{
		Level: dlog.LevelError, Operation: opRestart, Message: "the bounce registry refused the restart",
	}); !ok {
		t.Fatalf("records = %+v, want the refusal at ERROR", f.log.logger.Records())
	}
}

// ---- a completed sign-in retries a start rejected for the credential ----

func TestASignInRetriesTheRejectedStartThroughARestart(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.fleet.signInRetries = true

	// Act.
	f.verbs.OnSignedIn("w1")
	f.verbs.(*verbs).signInRestarts.Wait()

	// Assert.
	if len(f.fleet.started) != 1 || f.fleet.started[0] != "w1" {
		t.Fatalf("starts = %v, want w1's session started by the retry", f.fleet.started)
	}
}

func TestASignInWithNothingToRetryRestartsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false

	// Act.
	f.verbs.OnSignedIn("w1")
	f.verbs.(*verbs).signInRestarts.Wait()

	// Assert.
	if len(f.fleet.signedIn) != 1 || len(f.fleet.started) != 0 {
		t.Fatalf("asked %v, started %v, want the fleet asked once and nothing started", f.fleet.signedIn, f.fleet.started)
	}
}

func TestASignInRetryThatFailsIsRecordedAtError(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.fleet.signInRetries = true
	f.fleet.startErr = errFake

	// Act.
	f.verbs.OnSignedIn("w1")
	f.verbs.(*verbs).signInRestarts.Wait()

	// Assert.
	for _, r := range f.log.logger.Records() {
		if r.Level == "error" && r.Message == "the start retried after a sign-in failed" {
			return
		}
	}
	t.Fatalf("no ERROR record for the failed retry: %v", f.log.logger.Records())
}

func TestASignInForAnUnknownWorkspaceAsksTheFleetNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	f.verbs.OnSignedIn("nope")
	f.verbs.(*verbs).signInRestarts.Wait()

	// Assert.
	if len(f.fleet.signedIn) != 0 {
		t.Fatalf("asked %v, want the fleet not asked about an unregistered workspace", f.fleet.signedIn)
	}
}
