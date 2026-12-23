package workspace

import (
	"context"
	"errors"
	"fmt"
	"testing"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/wsm"
)

// runningTurn arranges an open turn with the given number of live detached
// agents, which is the axis the confirm challenge turns on.
func runningTurn(f *fixture, agents int) {
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	f.running.LiveWork = sessionwatcher.LiveWorkSet{}
	for i := 0; i < agents; i++ {
		f.running.LiveWork.Agents = append(f.running.LiveWork.Agents,
			&conversationv1.AgentId{Value: string(rune('a' + i))})
	}
}

func TestInterruptTurnWithNoAgentsKillsUnforced(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.Turn {
		t.Fatalf("outcome = %+v, want the interrupted-turn arm", outcome)
	}
	if len(f.shim.killedTurns) != 1 || f.shim.killedTurns[0].Force {
		t.Fatalf("killed turns = %+v, want one unforced kill", f.shim.killedTurns)
	}
}

// TestInterruptTurnStatesTheStopAsDirect covers the HOW the user's own stop
// carries: the record says direct, so the feed draws the interruption bubble.
func TestInterruptTurnStatesTheStopAsDirect(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if len(f.shim.killedTurns) != 1 || f.shim.killedTurns[0].CommandedBy.GetDirect() == nil {
		t.Fatalf("killed turns = %+v, want one kill commanded directly", f.shim.killedTurns)
	}
}

// TestAConfirmedKillTellsTheQueueTheTurnIsStopping covers both kills, the
// unforced and the forced: once the shim confirms either, the queue holds
// every prompt behind the turn instead of joining or interrupting it.
func TestAConfirmedKillTellsTheQueueTheTurnIsStopping(t *testing.T) {
	tests := []struct {
		name    string
		agents  int
		confirm bool
	}{
		{name: "an unforced kill", agents: 0, confirm: false},
		{name: "a confirmed, forced kill", agents: 2, confirm: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			runningTurn(f, tc.agents)

			// Act.
			if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, tc.confirm); err != nil {
				t.Fatalf("Interrupt: %v", err)
			}

			// Assert.
			if got := f.queue.stoppings; len(got) != 1 || got[0] != "t1" {
				t.Fatalf("stopping turns = %v, want t1 once", got)
			}
		})
	}
}

// TestAKillTheShimRefusesTellsTheQueueNothing covers the refused kill: no
// turn was stopped, so the queue goes on judging prompts against it.
func TestAKillTheShimRefusesTellsTheQueueNothing(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "the turn already ended", err: &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNoTurnOpen}},
		{name: "the shim refused", err: errors.New("transport failed")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			runningTurn(f, 0)
			f.shim.killTurnErr = tc.err

			// Act.
			_, _ = f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

			// Assert.
			if got := f.queue.stoppings; len(got) != 0 {
				t.Fatalf("stopping turns = %v, want none", got)
			}
		})
	}
}

func TestInterruptTurnWithLiveAgentsRaisesTheConfirmChallenge(t *testing.T) {
	// Arrange: killing the turn would take the detached agents with it.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 3)

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	var challenge *ConfirmRequired
	if !errors.As(err, &challenge) {
		t.Fatalf("error = %v, want the confirm_required challenge", err)
	}
	if challenge.LiveAgentCount != 3 {
		t.Fatalf("live agent count = %d, want 3", challenge.LiveAgentCount)
	}
}

func TestInterruptTurnWithLiveAgentsKillsNothingUnconfirmed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)

	// Act.
	_, _ = f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none before confirmation", f.shim.killedTurns)
	}
}

func TestInterruptTurnConfirmedForcesTheKill(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)

	// Act.
	if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, true); err != nil {
		t.Fatalf("Interrupt: %v", err)
	}

	// Assert.
	if len(f.shim.killedTurns) != 1 || !f.shim.killedTurns[0].Force {
		t.Fatalf("killed turns = %+v, want one forced kill", f.shim.killedTurns)
	}
}

func TestInterruptTurnFiresTheFooterStatusImmediately(t *testing.T) {
	// Arrange: the status fires the MOMENT the interrupt registers, not at the
	// turn's real end.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act.
	if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false); err != nil {
		t.Fatalf("Interrupt: %v", err)
	}

	// Assert.
	if !f.footer.interrupting["w1"] {
		t.Fatal("the footer's interrupting status was not raised")
	}
}

func TestInterruptTurnRetiresTheFooterStatusWhenTheKillFails(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = errors.New("no turn open")

	// Act.
	_, _ = f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if f.footer.interrupting["w1"] {
		t.Fatal("the footer's interrupting status was left raised after a failed kill")
	}
}

func TestInterruptOfARunningTurnStopsTheTurnAndRaisesNoMergeQueueQuestion(t *testing.T) {
	// Arrange: the workspace's merge is queued, and a turn is running.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.merge.queued = true

	// Act.
	out, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil || !out.Turn || out.MergeQueueOffered {
		t.Fatalf("Interrupt = (%+v, %v), want the turn stopped and no question", out, err)
	}
	if len(f.merge.interrupted) != 0 {
		t.Fatalf("merge interrupts = %v, want none: the running turn is what was interrupted", f.merge.interrupted)
	}
}

func TestInterruptTurnWithNothingRunningAnswersNothingRunning(t *testing.T) {
	// Arrange: "nothing was running" is a SUCCESS answer.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.NothingRunning {
		t.Fatalf("outcome = %+v, want the nothing-running arm", outcome)
	}
}

func TestInterruptWithNoLiveSessionAnswersNothingRunning(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil || !outcome.NothingRunning {
		t.Fatalf("Interrupt() = (%+v, %v), want the nothing-running arm", outcome, err)
	}
}

func TestInterruptDetachedSubagentStopsTheAgent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindDetachedSubagent, ID: "agent-7"}}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if outcome.DetachedCount != 1 || len(f.shim.stoppedAgents) != 1 || f.shim.stoppedAgents[0] != "agent-7" {
		t.Fatalf("stopped agents = %v (count %d), want agent-7", f.shim.stoppedAgents, outcome.DetachedCount)
	}
}

func TestInterruptDetachedShellStopsTheShell(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindShellHead, ID: "work-3"}}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if outcome.DetachedCount != 1 || len(f.shim.stoppedShells) != 1 || f.shim.stoppedShells[0] != "work-3" {
		t.Fatalf("stopped shells = %v (count %d), want work-3", f.shim.stoppedShells, outcome.DetachedCount)
	}
}

func TestInterruptDetachedRefusesARowThatIsNotDetachedWork(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindActivity, ID: "act-1"}}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	asRefusal(t, err, ArmNotDetachedWork)
}

func TestInterruptAllAgentsStopsEveryLiveAgent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 3)

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if outcome.DetachedCount != 3 || len(f.shim.stoppedAgents) != 3 {
		t.Fatalf("stopped agents = %v (count %d), want three", f.shim.stoppedAgents, outcome.DetachedCount)
	}
}

func TestInterruptAllAgentsWithNoneLiveAnswersNothingRunning(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	if err != nil || !outcome.NothingRunning {
		t.Fatalf("Interrupt() = (%+v, %v), want the nothing-running arm", outcome, err)
	}
}

func TestInterruptAllAgentsSurfacesAStopFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)
	f.shim.stopAgentErr = errors.New("unknown agent")

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	if err == nil {
		t.Fatal("Interrupt() = nil error, want the stop failure surfaced")
	}
}

func TestInterruptRefusesATargetThatNamesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{}, false)

	// Assert.
	if err == nil {
		t.Fatal("Interrupt(empty target) = nil error, want a failure")
	}
}

func TestConfirmRequiredRendersTheIntendedArm(t *testing.T) {
	// Arrange. Act.
	got := (&ConfirmRequired{LiveAgentCount: 4}).Error()

	// Assert.
	want := "intended arm: InterruptError.confirm_required: 4 detached agents are live"
	if got != want {
		t.Fatalf("Error() = %q, want %q", got, want)
	}
}

func TestInterruptDetachedAgentPropagatesNotDeliverable(t *testing.T) {
	// Arrange: landing 3's SDK limit is answered HONESTLY — the caller learns
	// there is no route, rather than seeing a generic failure.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.shim.stopAgentErr = &ShimRefusal{
		Verb: "UpdateAgent", Arm: ArmShimNotDeliverable, Detail: "no SDK route to a subagent",
	}
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindDetachedSubagent, ID: "agent-7"}}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	refusal := asRefusal(t, err, ArmShimNotDeliverable)
	if refusal.Rpc != "Interrupt" {
		t.Fatalf("refusal rpc = %q, want Interrupt", refusal.Rpc)
	}
}

func TestInterruptDetachedAgentAnswersNothingRunningOnABenignRefusal(t *testing.T) {
	// Arrange: the agent finished on its own between the click and the stop.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.shim.stopAgentErr = &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimNothingRunning}
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindDetachedSubagent, ID: "agent-7"}}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.NothingRunning {
		t.Fatalf("outcome = %+v, want the nothing-running arm", outcome)
	}
}

func TestInterruptDetachedAgentPropagatesAStaleRow(t *testing.T) {
	// Arrange: "the row you clicked is stale" is a different answer from "the
	// SDK has no route", so it keeps its own arm.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.shim.stopAgentErr = &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimUnknownAgent}
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindDetachedSubagent, ID: "agent-7"}}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	asRefusal(t, err, ArmShimUnknownAgent)
}

func TestInterruptDetachedShellAnswersNothingRunningWhenAlreadyEnded(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.shim.stopBashErr = &ShimRefusal{Verb: "StopBash", Arm: ArmShimAlreadyEnded}
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindShellHead, ID: "work-3"}}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.NothingRunning {
		t.Fatalf("outcome = %+v, want the nothing-running arm", outcome)
	}
}

func TestInterruptDetachedShellPropagatesUnknownWork(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.shim.stopBashErr = &ShimRefusal{Verb: "StopBash", Arm: ArmShimUnknownWork}
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindShellHead, ID: "work-3"}}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	asRefusal(t, err, ArmShimUnknownWork)
}

func TestInterruptTurnAnswersNothingRunningWhenTheTurnAlreadyEnded(t *testing.T) {
	// Arrange: the turn ended between the freeness read and the kill.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNoTurnOpen}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.NothingRunning {
		t.Fatalf("outcome = %+v, want the nothing-running arm", outcome)
	}
}

func TestInterruptTurnAnswersShimRefusedWhenTheShimNamesAnotherOpenTurn(t *testing.T) {
	// Arrange: the shim's open turn is not the one the daemon believes runs.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNotTheOpenTurn, Detail: "turn t2 is open"}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert: the typed shim_refused arm, never a nothing-running success.
	asRefusal(t, err, ArmShimRefused)
}

func TestInterruptTurnCarriesTheShimsWordsWhenTheShimNamesAnotherOpenTurn(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNotTheOpenTurn, Detail: "turn t2 is open"}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	refusal, ok := AsRefusal(err)
	if !ok || refusal.Reason != "turn t2 is open" {
		t.Fatalf("Interrupt = %v, want the shim's own detail as the refusal's reason", err)
	}
}

func TestInterruptTurnRecordsAnErrorWhenTheShimNamesAnotherOpenTurn(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNotTheOpenTurn}

	// Act.
	_, _ = f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	for _, r := range f.log.logger.Records() {
		if r.Level == "error" && r.Operation == opInterrupt {
			return
		}
	}
	t.Fatalf("records = %+v, want the disagreement recorded at error under %s", f.log.logger.Records(), opInterrupt)
}

func TestInterruptTurnPropagatesAnUninterruptibleTurn(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimTurnLive, Detail: "the query will not stop"}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	asRefusal(t, err, ArmShimTurnLive)
}

func TestInterruptTurnPropagatesAShimWithNoSession(t *testing.T) {
	// Arrange: the daemon holds a turn open, but the shim reports no session.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNoSession, Detail: "no session is open on this shim"}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	asRefusal(t, err, ArmShimNoSession)
}

func TestInterruptTurnRetiresTheFooterStatusOnAShimRefusal(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimTurnLive}

	// Act.
	_, _ = f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if f.footer.interrupting["w1"] {
		t.Fatal("the footer's interrupting status was left raised after a refused kill")
	}
}

func TestInterruptAllAgentsSkipsAnAgentThatAlreadyFinished(t *testing.T) {
	// Arrange: one agent finishing mid-sweep is not a failure of the sweep.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)
	f.shim.stopAgentErr = &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimNothingRunning}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if outcome.DetachedCount != 0 {
		t.Fatalf("outcome = %+v, want no agents counted as stopped", outcome)
	}
}

func TestInterruptAllAgentsPropagatesANonBenignRefusal(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)
	f.shim.stopAgentErr = &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimNoSession}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	asRefusal(t, err, ArmShimNoSession)
}

// TestInterruptTurnOnAnIdleQueuedWorkspaceRaisesTheMergeQueueQuestion covers
// the case the question exists for: a workspace whose merge is QUEUED and whose
// turn has already ended. The interrupt is about the merge, so it raises the
// question instead of answering nothing_running, which would offer a rollback.
func TestInterruptTurnOnAnIdleQueuedWorkspaceRaisesTheMergeQueueQuestion(t *testing.T) {
	// Arrange: a live session with nothing running, its merge queued.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	f.merge.queued = true

	// Act.
	out, err := f.verbs.Interrupt(context.Background(), ws.ID, InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !out.MergeQueueOffered || out.NothingRunning {
		t.Fatalf("Interrupt = %+v, want merge_queue_offered", out)
	}
	if len(f.merge.interrupted) != 1 || f.merge.interrupted[0] != ws.ID {
		t.Fatalf("merge interrupts = %v, want the question raised once", f.merge.interrupted)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none", f.shim.killedTurns)
	}
	if !hasLogRecord(f, "info", opInterrupt) {
		t.Fatal("raising the question was not recorded at INFO")
	}
}

// TestInterruptTurnOnAnIdleWorkspaceWithNoQueuedMergeAnswersNothingRunning
// covers the ordinary second press: with no merge queued the merge is asked and
// declines, and the answer is nothing_running.
func TestInterruptTurnOnAnIdleWorkspaceWithNoQueuedMergeAnswersNothingRunning(t *testing.T) {
	// Arrange: a live session with nothing running and no merge.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())

	// Act.
	out, err := f.verbs.Interrupt(context.Background(), ws.ID, InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil || !out.NothingRunning || out.MergeQueueOffered {
		t.Fatalf("Interrupt = (%+v, %v), want nothing_running", out, err)
	}
}

// TestInterruptWithNoLiveSessionOnAQueuedWorkspaceRaisesTheMergeQueueQuestion
// covers the same rule with no session up at all.
func TestInterruptWithNoLiveSessionOnAQueuedWorkspaceRaisesTheMergeQueueQuestion(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.merge.queued = true

	// Act.
	out, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil || !out.MergeQueueOffered {
		t.Fatalf("Interrupt = (%+v, %v), want merge_queue_offered", out, err)
	}
}

// TestInterruptTurnWithOnlyALiveShellRaisesNoChallenge pins what
// `live_agent_count` counts: AGENTS. A detached shell dies with the query like
// everything else, and the confirmed interrupt still stops it, but it is not
// an agent and the user is not challenged over one.
func TestInterruptTurnWithOnlyALiveShellRaisesNoChallenge(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.running.LiveWork.Shells = []*conversationv1.DetachedWorkId{{Value: "work-1"}}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	var challenge *ConfirmRequired
	if errors.As(err, &challenge) {
		t.Fatalf("error = %v, want no challenge over a detached shell", err)
	}
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.Turn {
		t.Fatalf("outcome = %+v, want the interrupted-turn arm", outcome)
	}
}

// TestInterruptTurnAnswersShimRefusedForATransportFailure covers the
// fallthrough: the shim would not perform the kill and the failure carried no
// arm at all, so the caller gets the contract's relay arm rather than a raw
// transport error it cannot act on.
func TestInterruptTurnAnswersShimRefusedForATransportFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = connect.NewError(connect.CodeInternal, errors.New("the vendor refused the kill"))

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	refusal := asRefusal(t, err, ArmShimRefused)
	if refusal.Reason != "the vendor refused the kill" {
		t.Fatalf("shim_refused detail = %q, want the shim's own words", refusal.Reason)
	}
}

// TestInterruptTurnAnswersShimRefusedForAFailureWithNoArm covers the other half
// of the fallthrough: a typed KillTurnFailure whose kind oneof is unset names
// no landed arm, so it relays as shim_refused instead of an unlanded arm.
func TestInterruptTurnAnswersShimRefusedForAFailureWithNoArm(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimUnspecified, Detail: "no cause was named"}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	asRefusal(t, err, ArmShimRefused)
}

// runningShells adds n detached shells to the fixture's live-work set, on top
// of whatever runningTurn already put there.
func runningShells(f *fixture, shells int) {
	for i := 0; i < shells; i++ {
		f.running.LiveWork.Shells = append(f.running.LiveWork.Shells,
			&conversationv1.DetachedWorkId{Value: fmt.Sprintf("work-%d", i)})
	}
}

// TestInterruptAllAgentsStopsEveryLiveDetachedItem pins the fan-wide stop's
// REACH: zettel.v1.Interrupt's all_agents target is "the fan-wide stop", and
// a sweep that walked past a live detached SHELL would leave the live set
// non-empty — the one thing the caller asked it to empty.
func TestInterruptAllAgentsStopsEveryLiveDetachedItem(t *testing.T) {
	tests := []struct {
		name          string
		agents        int
		shells        int
		wantCount     int
		wantAgents    int
		wantShells    int
		wantTurnStill bool
	}{
		{name: "agents and a shell", agents: 2, shells: 1, wantCount: 3, wantAgents: 2, wantShells: 1},
		{name: "shells alone", agents: 0, shells: 2, wantCount: 2, wantAgents: 0, wantShells: 2},
		{name: "agents alone", agents: 3, shells: 0, wantCount: 3, wantAgents: 3, wantShells: 0},
		{name: "an empty live set", agents: 0, shells: 0, wantTurnStill: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			runningTurn(f, tc.agents)
			runningShells(f, tc.shells)

			// Act.
			outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

			// Assert.
			if err != nil {
				t.Fatalf("Interrupt: %v", err)
			}
			// The turn is open in every case, so a sweep that reaches no
			// detached work answers the turn still running, never nothing_running.
			if outcome.NothingRunning || (outcome.TurnStillRunning != nil) != tc.wantTurnStill {
				t.Fatalf("outcome = %+v, want turn_still_running=%v and never nothing_running", outcome, tc.wantTurnStill)
			}
			if outcome.DetachedCount != tc.wantCount {
				t.Fatalf("stopped count = %d, want %d", outcome.DetachedCount, tc.wantCount)
			}
			if len(f.shim.stoppedAgents) != tc.wantAgents {
				t.Fatalf("stopped agents = %v, want %d", f.shim.stoppedAgents, tc.wantAgents)
			}
			if len(f.shim.stoppedShells) != tc.wantShells {
				t.Fatalf("stopped shells = %v, want %d", f.shim.stoppedShells, tc.wantShells)
			}
		})
	}
}

// TestInterruptAllAgentsSkipsAShellThatAlreadyFinished is the shell's half of
// the benign-refusal rule the agents already have: a shell that ended on its
// own mid-sweep is the state the caller asked for, so it is skipped rather than
// counted or surfaced as a failure.
func TestInterruptAllAgentsSkipsAShellThatAlreadyFinished(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 1)
	runningShells(f, 1)
	f.shim.stopBashErr = &ShimRefusal{Verb: "StopBash", Arm: ArmShimAlreadyEnded}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if outcome.DetachedCount != 1 {
		t.Fatalf("stopped count = %d, want 1 (the agent alone; the shell had already ended)", outcome.DetachedCount)
	}
}

// TestInterruptAllAgentsPropagatesAShellRefusal pins that a shell refusal which
// does NOT say the shell is gone fails the fan-wide stop by name, exactly as an
// agent's does. It was written against `unknown_work`, which the sweep now
// reads as staleness — a shell the shim no longer knows is a shell that is no
// longer running, and endpoint_interrupt.proto's InterruptError carries no
// `unknown_work` arm to answer it with — so it pins the same rule on the one
// remaining StopBash refusal that is a genuine failure.
func TestInterruptAllAgentsPropagatesAShellRefusal(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	runningShells(f, 1)
	f.shim.stopBashErr = &ShimRefusal{Verb: "StopBash", Arm: ArmShimUnspecified}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	asRefusal(t, err, ArmShimUnspecified)
}

// TestInterruptAllAgentsSkipsItemsTheShimHasForgotten pins the SECOND fan-wide
// stop: the freeness read's snapshot still carries the items the first stop
// ended, because the live set is stream-driven and the shim's frames have not
// landed yet. Stopping one the shim has already dropped answers `unknown_agent`
// / `unknown_work`, which endpoint_interrupt.proto's InterruptError does not
// carry at all — and could not, since a fan-wide request names no agent. Those
// items are gone, which is exactly what the caller asked for.
func TestInterruptAllAgentsSkipsItemsTheShimHasForgotten(t *testing.T) {
	tests := []struct {
		name          string
		agents        int
		shells        int
		stopAgentErr  error
		stopBashErr   error
		wantTurnStill bool
		wantCount     int
	}{
		{
			name: "every agent forgotten", agents: 2,
			stopAgentErr:  &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimUnknownAgent},
			wantTurnStill: true,
		},
		{
			name: "every shell forgotten", shells: 2,
			stopBashErr:   &ShimRefusal{Verb: "StopBash", Arm: ArmShimUnknownWork},
			wantTurnStill: true,
		},
		{
			name: "the whole live set forgotten", agents: 2, shells: 1,
			stopAgentErr:  &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimUnknownAgent},
			stopBashErr:   &ShimRefusal{Verb: "StopBash", Arm: ArmShimUnknownWork},
			wantTurnStill: true,
		},
		{
			name: "a forgotten agent beside a live shell", agents: 2, shells: 1,
			stopAgentErr: &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimUnknownAgent},
			wantCount:    1,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			runningTurn(f, tc.agents)
			runningShells(f, tc.shells)
			f.shim.stopAgentErr = tc.stopAgentErr
			f.shim.stopBashErr = tc.stopBashErr

			// Act.
			outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

			// Assert.
			if err != nil {
				t.Fatalf("Interrupt(all_agents) = error %v, want a success", err)
			}
			// The turn is open in every case, so a sweep that reaches no
			// detached work answers the turn still running, never nothing_running.
			if outcome.NothingRunning || (outcome.TurnStillRunning != nil) != tc.wantTurnStill {
				t.Fatalf("outcome = %+v, want turn_still_running=%v and never nothing_running", outcome, tc.wantTurnStill)
			}
			if outcome.DetachedCount != tc.wantCount {
				t.Fatalf("stopped count = %d, want %d", outcome.DetachedCount, tc.wantCount)
			}
		})
	}
}

// TestInterruptAllAgentsStillFailsOnARefusalThatIsNotStaleness guards the
// skip's edge: a refusal that does NOT say the item is gone must still fail the
// sweep, because a user who asked for the work to stop must not be told it is
// gone when it is not.
func TestInterruptAllAgentsStillFailsOnARefusalThatIsNotStaleness(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)
	f.shim.stopAgentErr = &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimNoSession}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	asRefusal(t, err, ArmShimNoSession)
}

// TestInterruptDetachedResolvesTheSubagentBubbleRow pins the row form the feed
// ACTUALLY serves for a subagent bubble. resolve/feed/subagent.go mints it as
// RowKey{Kind: activity, ID: <spawn unit>, Sub: <agent id>} — nothing mints
// `detached_subagent` — and endpoint_interrupt.proto's detached target takes
// "the bubble row's FeedId exactly as the feed served it", so that form must
// resolve to the subagent's stop rather than be refused as no detached work.
func TestInterruptDetachedResolvesTheSubagentBubbleRow(t *testing.T) {
	tests := []struct {
		name string
		row  feedid.RowKey
		want string
	}{
		{
			name: "the bubble row the feed serves",
			row:  feedid.RowKey{Kind: feedid.KindActivity, ID: "spawn-unit-1", Sub: "agent-7"},
			want: "agent-7",
		},
		{
			name: "the detached_subagent kind, whose id IS the agent",
			row:  feedid.RowKey{Kind: feedid.KindDetachedSubagent, ID: "agent-9"},
			want: "agent-9",
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			ref := feedid.Ref{WS: "w1", Row: tc.row}

			// Act.
			outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

			// Assert.
			if err != nil {
				t.Fatalf("Interrupt(detached) = error %v, want a success", err)
			}
			if outcome.DetachedCount != 1 {
				t.Fatalf("stopped count = %d, want 1", outcome.DetachedCount)
			}
			if len(f.shim.stoppedAgents) != 1 || f.shim.stoppedAgents[0] != tc.want {
				t.Fatalf("stopped agents = %v, want [%s]", f.shim.stoppedAgents, tc.want)
			}
		})
	}
}

// TestInterruptDetachedRefusesAnActivityRowWithNoSubagent guards the resolution's
// edge: a Sub on an activity row is what names a subagent, so a plain activity
// row — a tool call, not a bubble — still addresses no detached work.
func TestInterruptDetachedRefusesAnActivityRowWithNoSubagent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	ref := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindActivity, ID: "act-1"}}

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Detached: &ref}, false)

	// Assert.
	asRefusal(t, err, ArmNotDetachedWork)
	if len(f.shim.stoppedAgents) != 0 {
		t.Fatalf("stopped agents = %v, want none", f.shim.stoppedAgents)
	}
}

func TestInterruptTurnDuringABringUpWithdrawsTheAcceptedTurn(t *testing.T) {
	// Arrange: the session is still coming up, and the queue holds the turn.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.queue.withdrawn = true

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil || !outcome.Turn || outcome.NothingRunning {
		t.Fatalf("Interrupt() = (%+v, %v), want the interrupted-turn arm", outcome, err)
	}
	if len(f.queue.withdraws) != 1 || f.queue.withdraws[0] != "w1" {
		t.Fatalf("withdrawals = %v, want one for w1", f.queue.withdraws)
	}
}

func TestInterruptTurnWithdrawnDuringABringUpKillsNothing(t *testing.T) {
	// Arrange: a session is live, so a kill would reach it were it attempted.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.queue.withdrawn = true

	// Act.
	if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false); err != nil {
		t.Fatalf("Interrupt: %v", err)
	}

	// Assert.
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none: the withdrawn turn never reached the session", f.shim.killedTurns)
	}
}

func TestInterruptTurnWithdrawnDuringABringUpRaisesNoMergeQueueQuestion(t *testing.T) {
	// Arrange: the withdrawn turn is what was interrupted.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.queue.withdrawn = true
	f.merge.queued = true

	// Act.
	out, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if err != nil || !out.Turn {
		t.Fatalf("Interrupt = (%+v, %v), want the turn arm", out, err)
	}
	if len(f.merge.interrupted) != 0 {
		t.Fatalf("merge interrupts = %v, want none", f.merge.interrupted)
	}
}

func TestInterruptTurnSurfacesAFailedWithdrawal(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	cause := errors.New("the database is read-only")
	f.queue.withdrawErr = cause

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert: the failure is surfaced, and nothing is killed behind it.
	if !errors.Is(err, cause) {
		t.Fatalf("Interrupt() error = %v, want the withdrawal's failure", err)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none after a failed withdrawal", f.shim.killedTurns)
	}
}

func TestInterruptAllAgentsNeverWithdrawsAnAcceptedTurn(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.queue.withdrawn = true

	// Act.
	if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false); err != nil {
		t.Fatalf("Interrupt: %v", err)
	}

	// Assert.
	if len(f.queue.withdraws) != 0 {
		t.Fatalf("withdrawals = %v, want none: only a turn stop withdraws", f.queue.withdraws)
	}
}

// rollingBackTarget is a turn stop that asks to roll its prompt back.
func rollingBackTarget() InterruptTarget {
	return InterruptTarget{Turn: true, RollBack: &RollbackRequest{Turns: []ids.TurnID{"t1"}}}
}

func TestInterruptRollingBackStopsTheTurnByTheRollback(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", rollingBackTarget(), false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if outcome != (InterruptOutcome{RolledBack: true}) {
		t.Fatalf("outcome = %+v, want only the rolled-back answer", outcome)
	}
	if len(f.shim.rollBacks) != 1 || f.shim.rollBacks[0].Turns[0] != "t1" {
		t.Fatalf("shim rollbacks = %+v, want one cut before t1", f.shim.rollBacks)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none: the rollback's own interrupt stops the turn", f.shim.killedTurns)
	}
	if !hasRecord(f, "info", opInterrupt) {
		t.Fatalf("records = %+v, want the rolled-back stop recorded", f.log.logger.Records())
	}
}

func TestInterruptRollingBackWithLiveAgentsIsTheOrdinaryChallenge(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 2)

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", rollingBackTarget(), false)

	// Assert.
	var challenge *ConfirmRequired
	if !errors.As(err, &challenge) || challenge.LiveAgentCount != 2 {
		t.Fatalf("Interrupt error = %v, want the confirm challenge for 2 agents", err)
	}
	if len(f.shim.rollBacks) != 0 {
		t.Fatalf("shim rollbacks = %+v, want none while agents are live", f.shim.rollBacks)
	}
}

func TestInterruptRollingBackWithNothingRunningRollsNothingBack(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", rollingBackTarget(), false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.NothingRunning || outcome.RolledBack {
		t.Fatalf("outcome = %+v, want nothing running and no rollback", outcome)
	}
	if len(f.shim.rollBacks) != 0 {
		t.Fatalf("shim rollbacks = %+v, want none", f.shim.rollBacks)
	}
}

func TestInterruptRollingBackRefusedKillsTheTurnAndCarriesTheRefusal(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
	}{
		{name: "shim refusal", arrange: func(f *fixture) {
			f.shim.rollBackErr = &ShimRefusal{Verb: "RollBackSession", Arm: ArmShimUnseenPrompt, Detail: "unseen"}
		}},
		{name: "holds changed", arrange: func(f *fixture) { f.queue.rollBackErr = promptqueue.ErrHoldsChanged }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			runningTurn(f, 0)
			tt.arrange(f)

			// Act.
			outcome, err := f.verbs.Interrupt(context.Background(), "w1", rollingBackTarget(), false)

			// Assert.
			if err != nil {
				t.Fatalf("Interrupt: %v", err)
			}
			if !outcome.Turn || outcome.RolledBack || outcome.RollbackRefused == nil {
				t.Fatalf("outcome = %+v, want the turn stopped with the refusal carried", outcome)
			}
			if len(f.shim.killedTurns) != 1 || f.shim.killedTurns[0].Force {
				t.Fatalf("killed turns = %+v, want one unforced kill", f.shim.killedTurns)
			}
			if !hasRecord(f, "info", opInterrupt) {
				t.Fatalf("records = %+v, want the refused rollback recorded", f.log.logger.Records())
			}
		})
	}
}

func TestInterruptRollingBackRefusedAfterItsInterruptStillAnswersTheStop(t *testing.T) {
	// Arrange: the vendor refused to restore the files after the shim had
	// interrupted the turn (the one refusal that comes after the interrupt).
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.rollBackErr = &ShimRefusal{Verb: "RollBackSession", Arm: ArmShimFilesNotRestorable, Detail: "no"}
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNoTurnOpen}

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", rollingBackTarget(), false)

	// Assert.
	if err != nil {
		t.Fatalf("Interrupt: %v", err)
	}
	if !outcome.Turn || outcome.NothingRunning || outcome.RollbackRefused == nil {
		t.Fatalf("outcome = %+v, want the stop answered with the refusal", outcome)
	}
}

func TestInterruptRollingBackFailureIsTheStopsError(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.rollBackErr = errors.New("shim transport gone")

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", rollingBackTarget(), false)

	// Assert.
	if err == nil || !errors.Is(err, f.shim.rollBackErr) {
		t.Fatalf("Interrupt error = %v, want the rollback failure", err)
	}
	if outcome != (InterruptOutcome{}) {
		t.Fatalf("outcome = %+v, want none", outcome)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none after a failed rollback", f.shim.killedTurns)
	}
	if !hasRecord(f, "error", opRollBack) {
		t.Fatalf("records = %+v, want the failure recorded at ERROR", f.log.logger.Records())
	}
}

// TestInterruptTurnKillsOnlyOnceItsTurnHasStarted covers the ordering a turn
// stop keeps with its turn's StartTurn: the queue marks the turn in flight
// before the shim has it, so the kill waits for the start before it is sent.
func TestInterruptTurnKillsOnlyOnceItsTurnHasStarted(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	killsBeforeAwait := -1
	f.queue.onStartAwait = func() { killsBeforeAwait = len(f.shim.killedTurns) }

	// Act.
	if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false); err != nil {
		t.Fatalf("Interrupt: %v", err)
	}

	// Assert.
	if len(f.queue.startAwaits) != 1 || f.queue.startAwaits[0] != "t1" {
		t.Fatalf("start awaits = %v, want one for t1", f.queue.startAwaits)
	}
	if killsBeforeAwait != 0 {
		t.Fatalf("kills sent before the start was awaited = %d, want 0", killsBeforeAwait)
	}
	if len(f.shim.killedTurns) != 1 {
		t.Fatalf("killed turns = %+v, want one kill after the start", f.shim.killedTurns)
	}
}

func TestInterruptTurnSurfacesAFailedStartWaitAndKillsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.queue.startAwaitErr = context.Canceled

	// Act.
	_, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false)

	// Assert.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("Interrupt() error = %v, want the wait's failure", err)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want none after a failed wait", f.shim.killedTurns)
	}
	if f.footer.interrupting["w1"] {
		t.Fatal("the footer's interrupting status was left raised after a failed wait")
	}
}

func TestInterruptTurnWithNothingRunningAwaitsNoStart(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if _, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true}, false); err != nil {
		t.Fatalf("Interrupt: %v", err)
	}

	// Assert.
	if len(f.queue.startAwaits) != 0 {
		t.Fatalf("start awaits = %v, want none with no turn open", f.queue.startAwaits)
	}
}

// TestInterruptOfDetachedWorkAnswersWhatStillRuns pins that a stop of detached
// work which reaches none of it answers nothing_running ONLY when the
// workspace really has nothing running: with a turn open (the session's own,
// or the accepted turn waiting on a bring-up) it answers the turn still
// running, naming the turn, and leaves the turn untouched.
func TestInterruptOfDetachedWorkAnswersWhatStillRuns(t *testing.T) {
	gone := &ShimRefusal{Verb: "UpdateAgent", Arm: ArmShimNothingRunning}
	agentRow := feedid.Ref{WS: "w1", Row: feedid.RowKey{Kind: feedid.KindDetachedSubagent, ID: "agent-7"}}
	tests := []struct {
		name     string
		arrange  func(f *fixture)
		target   InterruptTarget
		wantTurn ids.TurnID // empty: want nothing_running
	}{
		{
			name:     "all agents with a turn open and no detached work",
			arrange:  func(f *fixture) { runningTurn(f, 0) },
			target:   InterruptTarget{AllAgents: true},
			wantTurn: "t1",
		},
		{
			name: "all agents with a turn open and every agent already gone",
			arrange: func(f *fixture) {
				runningTurn(f, 2)
				f.shim.stopAgentErr = gone
			},
			target:   InterruptTarget{AllAgents: true},
			wantTurn: "t1",
		},
		{
			name:    "all agents with no turn and no detached work",
			arrange: func(f *fixture) {},
			target:  InterruptTarget{AllAgents: true},
		},
		{
			name: "all agents with no turn and every agent already gone",
			arrange: func(f *fixture) {
				f.running.LiveWork.Agents = []*conversationv1.AgentId{{Value: "a"}}
				f.shim.stopAgentErr = gone
			},
			target: InterruptTarget{AllAgents: true},
		},
		{
			name: "a detached agent already gone while a turn is open",
			arrange: func(f *fixture) {
				runningTurn(f, 0)
				f.shim.stopAgentErr = gone
			},
			target:   InterruptTarget{Detached: &agentRow},
			wantTurn: "t1",
		},
		{
			name: "all agents with no session and an accepted turn waiting on the bring-up",
			arrange: func(f *fixture) {
				f.hasSession = false
				f.queue.revivalTurn, f.queue.revivalWaiting = "t-revive", true
			},
			target:   InterruptTarget{AllAgents: true},
			wantTurn: "t-revive",
		},
		{
			name: "a detached agent with no session and an accepted turn waiting on the bring-up",
			arrange: func(f *fixture) {
				f.hasSession = false
				f.queue.revivalTurn, f.queue.revivalWaiting = "t-revive", true
			},
			target:   InterruptTarget{Detached: &agentRow},
			wantTurn: "t-revive",
		},
		{
			name:    "all agents with no session and nothing waiting on a bring-up",
			arrange: func(f *fixture) { f.hasSession = false },
			target:  InterruptTarget{AllAgents: true},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act.
			outcome, err := f.verbs.Interrupt(context.Background(), "w1", tt.target, false)

			// Assert.
			if err != nil {
				t.Fatalf("Interrupt: %v", err)
			}
			if len(f.shim.killedTurns) != 0 {
				t.Fatalf("killed turns = %+v, want none: a detached stop never stops the turn", f.shim.killedTurns)
			}
			if tt.wantTurn == "" {
				if outcome != (InterruptOutcome{NothingRunning: true}) {
					t.Fatalf("outcome = %+v, want only nothing_running", outcome)
				}
				return
			}
			if outcome.NothingRunning || outcome.TurnStillRunning == nil || *outcome.TurnStillRunning != tt.wantTurn {
				t.Fatalf("outcome = %+v, want the turn %q still running and never nothing_running", outcome, tt.wantTurn)
			}
			r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{
				Level: "info", Operation: opInterrupt,
				Message: "no detached work was running, but the turn is; the turn runs on",
			})
			if !ok || r.Context["turn"] != string(tt.wantTurn) {
				t.Fatalf("records = %+v, want the turn still running recorded at info with turn %q", f.log.logger.Records(), tt.wantTurn)
			}
		})
	}
}

func TestInterruptOfDetachedWorkSurfacesAFailedBringUpRead(t *testing.T) {
	// Arrange: no session, and the queue cannot read what waits on the bring-up.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false
	f.queue.revivalErr = errors.New("the database is locked")

	// Act.
	outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{AllAgents: true}, false)

	// Assert.
	if err == nil || outcome != (InterruptOutcome{}) {
		t.Fatalf("Interrupt() = (%+v, %v), want the read failure surfaced and no answer", outcome, err)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{
		Level: "error", Operation: opInterrupt, Message: "could not read the turn waiting on the bring-up",
	})
	if !ok || r.Context["cause"] != "the database is locked" {
		t.Fatalf("records = %+v, want the failed read recorded at error with its cause", f.log.logger.Records())
	}
}

func TestAStopNamingItsTurnEndsOnlyThatTurn(t *testing.T) {
	cases := []struct {
		name string
		// arrange shapes what runs.
		arrange func(f *fixture)
		only    wsm.TurnID
		// wantKilled is whether the named turn is killed.
		wantKilled bool
	}{
		{name: "the named turn running is killed", arrange: func(f *fixture) { runningTurn(f, 0) }, only: "t1", wantKilled: true},
		{name: "another turn running is left running", arrange: func(f *fixture) { runningTurn(f, 0) }, only: "t-span"},
		{name: "no turn running stops nothing", arrange: func(*fixture) {}, only: "t-span"},
		{name: "no live session stops nothing", arrange: func(f *fixture) { f.hasSession = false }, only: "t-span"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.queue.withdrawn = true
			tc.arrange(f)
			only := tc.only

			// Act
			outcome, err := f.verbs.Interrupt(context.Background(), "w1", InterruptTarget{Turn: true, Only: &only}, true)

			// Assert: no turn waiting on a bring-up is withdrawn, since the
			// stop names its own turn.
			if err != nil || outcome.Turn != tc.wantKilled || outcome.NothingRunning == tc.wantKilled || len(f.queue.withdraws) != 0 {
				t.Fatalf("Interrupt = (%+v, %v), withdraws %v; want killed %v and nothing withdrawn", outcome, err, f.queue.withdraws, tc.wantKilled)
			}
			if killed := len(f.shim.killedTurns) == 1 && f.shim.killedTurns[0].Turn == "t1"; killed != tc.wantKilled {
				t.Fatalf("killed turns = %+v, want the named turn killed %v", f.shim.killedTurns, tc.wantKilled)
			}
		})
	}
}
