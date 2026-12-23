package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"testing"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// A PROMPT THAT ADDS TO THE RUNNING WORK JOINS THE RUNNING TURN (owner ruling,
// 2026-09-30): the after_tool_call verdict sends it at once, with nothing
// interrupted, and the vendor folds it in or runs it next.

// afterToolCall is the classifier's after_tool_call verdict.
var afterToolCall = classifier.Verdict{Route: classifier.RouteAfterToolCall, Reason: "it adds to the running work"}

// sentToJoin submits T1 against the running turn under an after_tool_call
// verdict and waits for the verdict to settle.
func sentToJoin(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = afterToolCall
	if _, err := h.q.Submit(context.Background(), submission("t1", "also cover the edge case")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
}

// verdictOf reads the verdict stamped on TURN's hold.
func verdictOf(t *testing.T, h *harness, turn ids.TurnID) wsm.Classification {
	t.Helper()
	held, ok, err := h.db.HeldPromptByTurn(context.Background(), turn)
	if err != nil || !ok || held.Classification == nil {
		t.Fatalf("hold of %s = (%+v, %v, %v), want one carrying a verdict", turn, held, ok, err)
	}
	return *held.Classification
}

func TestAnAfterToolCallVerdictSendsThePromptToJoinTheRunningTurn(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	sentToJoin(t, h)

	// Assert
	if got := h.sender.joins; len(got) != 1 || got[0] != "t1" {
		t.Fatalf("joins = %v, want t1 sent to join the running turn", got)
	}
}

func TestAnAfterToolCallVerdictInterruptsNothing(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	sentToJoin(t, h)

	// Assert
	if killed := h.sender.killed(); len(killed) != 0 {
		t.Fatalf("killed = %v, want nothing interrupted", killed)
	}
}

func TestAJoiningPromptIsRecordedWaitingBehindTheRunningTurn(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	sentToJoin(t, h)

	// Assert
	if got := h.watcher.joining; len(got) != 1 || got[0] != "t1" {
		t.Fatalf("watcher joining = %v, want t1", got)
	}
}

func TestAJoiningPromptLeavesTheTrayOnceTheSessionTakesIt(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	sentToJoin(t, h)

	// Assert
	held, ok, err := h.db.HeldPromptByTurn(context.Background(), "t1")
	if err != nil || !ok || held.Tombstone == nil || held.Tombstone.Kind != tombstoneDelivered {
		t.Fatalf("hold = (%+v, %v, %v), want it retired as delivered", held, ok, err)
	}
}

func TestAJoiningPromptsTurnIsRecordedWithItsText(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	sentToJoin(t, h)

	// Assert
	turn, ok := h.db.startedTurn("t1")
	if !ok || turn.Text != "also cover the edge case" {
		t.Fatalf("turn = (%+v, %v), want t1 recorded with its text", turn, ok)
	}
}

func TestAJoiningPromptRaisesTheAfterToolCallStage(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	sentToJoin(t, h)

	// Assert
	stages := h.footer.submissionStages()
	if len(stages) == 0 || stages[len(stages)-1].Stage != footer.StageAfterToolCall {
		t.Fatalf("stages = %+v, want the after-tool-call stage last", stages)
	}
}

func TestAJoinTheShimRefusesWaitsForTheRunningTurnAndIsLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = errors.New("turn_already_open")

	// Act
	sentToJoin(t, h)

	// Assert
	c := verdictOf(t, h, "t1")
	if c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != "the session would not take the prompt into the running turn, so it waits for it to end" {
		t.Fatalf("verdict = %+v, want the prompt waiting with the refusal's reason", c)
	}
	if !logged(h.log.Records(), dlog.LevelError, opJoin, "the shim refused the prompt sent to join the running turn; it waits for it to end") {
		t.Fatalf("records = %+v, want the refusal at error", h.log.Records())
	}
	if got := h.watcher.openFailed; len(got) != 1 || got[0] != "t1" {
		t.Fatalf("open failed = %v, want the refused join retired from the watcher", got)
	}
}

func TestAJoinBehindAVendorStartedTurnWaitsForIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.watcher.refuseJoins = true

	// Act
	sentToJoin(t, h)

	// Assert
	c := verdictOf(t, h, "t1")
	if len(h.sender.joins) != 0 || c.Arm != wsm.ArmHoldForTurnEnd {
		t.Fatalf("joins = %v, verdict = %+v; want nothing sent and the prompt waiting", h.sender.joins, c)
	}
}

func TestAJoinWhoseTurnEndedBeforeItWasSentWaitsItsTurn(t *testing.T) {
	// Arrange: the verdict is reached as the running turn ends.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = afterToolCall
	h.judge.onJudge = func() { h.watcher.idle() }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "also cover the edge case")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	c := verdictOf(t, h, "t1")
	if len(h.sender.joins) != 0 || c.Reason != "the turn it was to join ended before it was sent, so it waits its turn" {
		t.Fatalf("joins = %v, verdict = %+v; want nothing sent and the prompt waiting its turn", h.sender.joins, c)
	}
}

func TestAPromptBehindAJoiningPromptIsNeverClassified(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	asked := askedCount(h)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t2", "and another thing")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	c := verdictOf(t, h, "t2")
	if askedCount(h) != asked || c.Arm != wsm.ArmHoldForTurnEnd {
		t.Fatalf("asked %d more times, verdict = %+v; want the prompt waiting unjudged", askedCount(h)-asked, c)
	}
}

func TestASecondJoinWhileOneWaitsWaitsItsTurn(t *testing.T) {
	// Arrange: two prompts judged against the running turn at once.
	h := newHarness(t)
	sentToJoin(t, h)
	sub := submission("t2", "and another thing")
	if err := h.db.PutHeldPrompt(context.Background(), wsm.HeldPrompt{
		Workspace: theWorkspace, Turn: "t2", Said: sub.Said, Origin: sub.Origin.String(), QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}

	// Act
	h.q.settle(context.Background(), sub, "running-turn", h.q.contentEpoch(theWorkspace, "t2"), wsm.Classification{
		Arm: wsm.ArmAfterToolCall, Reason: "it adds", At: instant,
	}, classifier.RouteAfterToolCall, dlog.NewTestLogger())

	// Assert
	if got := h.sender.joins; len(got) != 1 {
		t.Fatalf("joins = %v, want only the first prompt sent", got)
	}
	if c := verdictOf(t, h, "t2"); c.Arm != wsm.ArmHoldForTurnEnd {
		t.Fatalf("verdict = %+v, want the second prompt waiting", c)
	}
}

func TestAFoldedJoinClosesItsTurnAsFoldedAndRaisesNoBanner(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)

	// Assert
	how, ok := h.db.closedTurn("t1")
	if !ok || how != wsm.CloseFolded {
		t.Fatalf("close = (%s, %v), want folded", how, ok)
	}
	if ended := h.banners.ended; len(ended) != 0 {
		t.Fatalf("banners = %+v, want none for a prompt that ran no turn", ended)
	}
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opJoin,
		Message: "the vendor folded the prompt into the running turn; its own turn closed unrun"})
	if !found || r.Context["folded_into"] != "running-turn" {
		t.Fatalf("fold record = %+v (found %v), want one naming the running turn", r, found)
	}
}

func TestAFoldedJoinLeavesTheSessionFreeAtTheRunningTurnsEnd(t *testing.T) {
	// Arrange: the vendor folds the prompt in.
	h := newHarness(t)
	sentToJoin(t, h)
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)

	// Act: the running turn ends, then the next prompt arrives.
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	if _, err := h.q.Submit(context.Background(), submission("t2", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "t2" {
		t.Fatalf("started = %v, want the next prompt started at once on a free session", started)
	}
}

func TestAnUnfoldedJoinRunsAsItsOwnTurnAndTheNextPromptFollowsIt(t *testing.T) {
	// Arrange: the running turn ends without folding the prompt in.
	h := newHarness(t)
	sentToJoin(t, h)
	h.watcher.running("t1")
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Act: the joining prompt's own turn ends, then the next prompt arrives.
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseCompleted)
	if _, err := h.q.Submit(context.Background(), submission("t2", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opJoin,
		Message: "the turn the prompt was sent to join ended without folding it in; it runs as its own turn"})
	if !found || r.Context["joining_turn"] != "t1" {
		t.Fatalf("join record = %+v (found %v), want one naming the joining turn", r, found)
	}
	if started := h.sender.started(); len(started) != 1 || started[0] != "t2" {
		t.Fatalf("started = %v, want the next prompt started on its own", started)
	}
	if joins := h.sender.joins; len(joins) != 1 || joins[0] != "t1" {
		t.Fatalf("joins = %v, want only t1 ever sent to join", joins)
	}
}

// A FOLD READ BEFORE THE JOIN'S ANSWER IS TAKEN is the joining prompt's: the
// shim's answer and the vendor's fold travel on different streams, so the
// watcher can read the fold while the call is still answering.
func TestAFoldReadWhileTheJoinIsAnsweredIsTheJoiningPrompts(t *testing.T) {
	// Arrange: the fold arrives inside the join call.
	h := newHarness(t)
	h.sender.callHook = func(what string) {
		if what == "JoinRunningTurn" {
			h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)
		}
	}

	// Act
	sentToJoin(t, h)

	// Assert
	if logged(h.log.Records(), dlog.LevelError, opJoin, "a turn closed as folded that was not the prompt joining the running turn") {
		t.Fatalf("records = %+v, want the fold taken as the joining prompt's", h.log.Records())
	}
	if how, ok := h.db.closedTurn("t1"); !ok || how != wsm.CloseFolded {
		t.Fatalf("close = (%s, %v), want folded", how, ok)
	}
}

// A JOIN THE SHIM REFUSES JOINED NOTHING: the record made before the send is
// withdrawn, so the next prompt is not held behind it.
func TestAJoinTheShimRefusesLeavesNoJoiningPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = errors.New("turn_already_open")

	// Act
	sentToJoin(t, h)

	// Assert
	if joined, ok := h.q.joining(theWorkspace); ok {
		t.Fatalf("joining = %+v, want none after a refused join", joined)
	}
}

func TestAFoldedJoinLeavesTheRunningTurnsInterruptStanding(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	before := len(h.footer.interruptions())

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)

	// Assert
	if got := len(h.footer.interruptions()); got != before {
		t.Fatalf("interrupting status moved %d times, want the running turn's left alone", got-before)
	}
}

func TestAFoldedJoinLetsTheNextPromptBeClassifiedAgain(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)
	asked := askedCount(h)
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t2", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	if askedCount(h) != asked+1 {
		t.Fatalf("asked %d more times, want the classifier asked once", askedCount(h)-asked)
	}
}

func TestAFoldedCloseForATurnThatNeverJoinedIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")

	// Act
	h.q.OnTurnEnded(theWorkspace, "stray", wsm.CloseFolded)

	// Assert
	if !logged(h.log.Records(), dlog.LevelError, opJoin, "a turn closed as folded that was not the prompt joining the running turn") {
		t.Fatalf("records = %+v, want the stray folded close at error", h.log.Records())
	}
}

func TestAJoinThatRunsAsItsOwnTurnTakesTheTurnFact(t *testing.T) {
	// Arrange: the running turn ends without folding the prompt in, and the
	// watcher stands it in flight in its place.
	h := newHarness(t)
	sentToJoin(t, h)
	h.watcher.running("t1")
	before := len(h.footer.startedTurns())

	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	turns := h.footer.startedTurns()
	if len(turns) != before+1 || turns[len(turns)-1] == nil || turns[len(turns)-1].Act != footer.ActPrompt {
		t.Fatalf("footer turns = %+v, want the joining prompt's turn fact stood after the %d before it", turns, before)
	}
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing popped into the prompt's own turn", started)
	}
}

func TestAJoinThatRanAsItsOwnTurnNoLongerHoldsPromptsBack(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	h.watcher.running("t1")
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	asked := askedCount(h)
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t2", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	if askedCount(h) != asked+1 {
		t.Fatalf("asked %d more times, want the classifier asked about the prompt behind the joined turn", askedCount(h)-asked)
	}
}

func TestAJoinThatDidNotStandWhenItsTurnEndedIsAnError(t *testing.T) {
	// Arrange: the watcher reports nothing running after the joined turn ends.
	h := newHarness(t)
	sentToJoin(t, h)
	h.watcher.idle()

	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if !logged(h.log.Records(), dlog.LevelError, opJoin, "the turn a prompt was sent to join ended, but the prompt does not run in its place") {
		t.Fatalf("records = %+v, want the missing join at error", h.log.Records())
	}
}

func TestAnAfterToolCallVerdictAgainstAQueuedPromptCoalescesTheTwo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	if _, err := h.q.Submit(context.Background(), submission("older", "an earlier question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	h.judge.verdict = afterToolCall

	// Act
	if _, err := h.q.Submit(context.Background(), submission("newer", "and also this")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	older, _, _ := h.db.HeldPromptByTurn(context.Background(), "older")
	if !older.Coalesced || len(h.sender.joins) != 0 {
		t.Fatalf("older = %+v, joins = %v; want the two coalesced and nothing sent", older, h.sender.joins)
	}
}

func TestRouteArmRecordsEachRouteAsItsVerdict(t *testing.T) {
	tests := []struct {
		route classifier.Route
		want  wsm.ClassificationArm
	}{
		{route: classifier.RouteQueue, want: wsm.ArmHoldForTurnEnd},
		{route: classifier.RouteAfterToolCall, want: wsm.ArmAfterToolCall},
		{route: classifier.RouteInterrupt, want: wsm.ArmInterject},
	}
	for _, tt := range tests {
		t.Run(tt.route.String(), func(t *testing.T) {
			// Act
			got := routeArm(tt.route)
			// Assert
			if got != tt.want {
				t.Fatalf("routeArm(%s) = %s, want %s", tt.route, got, tt.want)
			}
		})
	}
}

func TestRouteArmRefusesAnUndeclaredRoute(t *testing.T) {
	// Arrange
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("routeArm must panic on a route with no verdict arm")
		}
	}()
	// Act
	routeArm(classifier.Route(9))
}

// --- a folded prompt whose turn failed ---------------------------------------

// foldedThenEnded sends T1 to join the running turn, has the vendor fold it
// in, and ends the running turn as HOW with the session left free.
func foldedThenEnded(t *testing.T, h *harness, how wsm.TurnClose) {
	t.Helper()
	sentToJoin(t, h)
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", how)
}

// resubmitted answers the turns started since the join, none of which is the
// folded prompt's own turn.
func resubmitted(h *harness) []ids.TurnID {
	var out []ids.TurnID
	for _, turn := range h.sender.started() {
		if turn != "t1" && turn != "running-turn" {
			out = append(out, turn)
		}
	}
	return out
}

func TestAPromptFoldedIntoATurnThatFailedRunsAsItsOwnTurn(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseFailed)

	// Assert
	turns := resubmitted(h)
	if len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want the folded prompt run once as its own turn", turns)
	}
	if turn, ok := h.db.startedTurn(turns[0]); !ok || turn.Text != "also cover the edge case" {
		t.Fatalf("turn = (%+v, %v), want the folded prompt's text", turn, ok)
	}
}

// TestAResubmittedFoldedPromptIsCountedOnce pins that the queue's own
// resubmission of a folded prompt is not counted as a second submission:
// Submit counted the prompt when it arrived.
func TestAResubmittedFoldedPromptIsCountedOnce(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseFailed)

	// Assert
	if turns := resubmitted(h); len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want the folded prompt run as its own turn", turns)
	}
	if got := h.submissions.counted(); len(got) != 1 {
		t.Fatalf("counted = %v, want the one submission counted once", got)
	}
}

func TestAPromptFoldedIntoATurnWhoseAgentDiedRunsAsItsOwnTurn(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseAgentDied)

	// Assert
	if turns := resubmitted(h); len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want the folded prompt run as its own turn", turns)
	}
}

func TestAPromptFoldedIntoATurnThatCompletedIsNotResubmitted(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseCompleted)

	// Assert
	if turns := resubmitted(h); len(turns) != 0 {
		t.Fatalf("resubmitted = %v, want nothing: the turn that took the prompt answered it", turns)
	}
}

func TestAPromptFoldedIntoATurnTheUserStoppedIsNotResubmitted(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseKilled)

	// Assert
	if turns := resubmitted(h); len(turns) != 0 {
		t.Fatalf("resubmitted = %v, want nothing after a stop", turns)
	}
}

func TestAResubmittedFoldedPromptRecordsItsMoveToItsNewTurn(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseFailed)

	// Assert
	turns := resubmitted(h)
	if len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want one turn", turns)
	}
	want := wsm.TurnSuccession{Workspace: theWorkspace, Turn: "t1", Kind: wsm.SuccessionResubmitted, Successor: turns[0]}
	got := h.db.recordedSuccessions()
	if len(got) != 1 || got[0].Workspace != want.Workspace || got[0].Turn != want.Turn || got[0].Kind != want.Kind || got[0].Successor != want.Successor {
		t.Fatalf("successions = %+v, want the folded prompt's own turn moved to %s", got, turns[0])
	}
}

func TestAFoldedPromptWhoseMoveCannotBeRecordedIsNotResubmitted(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.successionErr = errors.New("disk full")

	// Act
	foldedThenEnded(t, h, wsm.CloseFailed)

	// Assert
	if turns := resubmitted(h); len(turns) != 0 {
		t.Fatalf("resubmitted = %v, want nothing run that what follows the prompt could not find", turns)
	}
	if !logged(h.log.Records(), "error", opJoin, "could not record the move of a prompt folded into a turn that failed; it is not resubmitted and stays unanswered") {
		t.Fatalf("no ERROR record of the unrecorded move: %v", h.log.Records())
	}
}

func TestAResubmittedFoldedPromptKeepsItsOrigin(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseFailed)

	// Assert
	turns := resubmitted(h)
	if len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want one turn", turns)
	}
	original, _ := h.db.startedTurn("t1")
	if turn, _ := h.db.startedTurn(turns[0]); turn.Origin != original.Origin {
		t.Fatalf("origin = %q, want the folded prompt's own %q", turn.Origin, original.Origin)
	}
}

func TestAFoldedPromptIsResubmittedOnlyOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	foldedThenEnded(t, h, wsm.CloseFailed)
	turns := resubmitted(h)
	if len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want one turn", turns)
	}

	// Act: the resubmitted turn fails too.
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, turns[0], wsm.CloseFailed)

	// Assert
	if again := resubmitted(h); len(again) != 1 {
		t.Fatalf("resubmitted = %v, want no second resubmission", again)
	}
}

func TestAResubmittedFoldedPromptKeepsItsSender(t *testing.T) {
	// Arrange: an agent's prompt joins the running turn, is folded in, and the
	// turn fails.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = afterToolCall
	if _, err := h.q.Submit(context.Background(), agentSubmission("t1", "also cover the edge case")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseFailed)

	// Assert
	joined, _ := h.db.startedTurn("t1")
	if joined.SentBy == nil || *joined.SentBy != theSender {
		t.Fatalf("joined turn = %+v, want it recorded with sender %s", joined, theSender)
	}
	turns := resubmitted(h)
	if len(turns) != 1 {
		t.Fatalf("resubmitted = %v, want one turn", turns)
	}
	if turn, _ := h.db.startedTurn(turns[0]); turn.SentBy == nil || *turn.SentBy != theSender {
		t.Fatalf("resubmitted turn = %+v, want the folded prompt's own sender %s", turn, theSender)
	}
}

func TestAnAgentsPromptJoiningTheRunningTurnDeclaresItsSender(t *testing.T) {
	// Arrange
	h := newHarness(t)
	registerSender(h, "parser-fix", "auto")
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = afterToolCall

	// Act
	if _, err := h.q.Submit(context.Background(), agentSubmission("t1", "also cover the edge case")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	if joins := h.sender.joins; len(joins) != 1 || joins[0] != "t1" {
		t.Fatalf("joins = %v, want t1 sent to join", joins)
	}
	handed := h.sender.handedSentBys()
	want := SentBy{Workspace: theSender, Name: "parser-fix", PermissionMode: "auto"}
	if last := handed[len(handed)-1]; last == nil || *last != want {
		t.Fatalf("the join's sender = %+v, want %+v", last, want)
	}
}

// A JOINING PROMPT AN ASK OVERTOOK GOES BACK TO THE HELD TRAY (owner ruling,
// 2026-10-23): refused at the join while an ask is open, or given back by the
// vendor once one opened (conversation.v1.SessionJoinWithdrawn).

// reheld answers the standing holds other than ORIGINAL, the prompt's first.
func reheld(h *harness, original ids.TurnID) []wsm.HeldPrompt {
	var out []wsm.HeldPrompt
	for turn, held := range snapshot(h) {
		if turn != original && held.Tombstone == nil {
			out = append(out, held)
		}
	}
	return out
}

func TestAJoinRefusedForAnOpenAskWaitsWithTheAsksReason(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = fmt.Errorf("shim StartTurn refused: ask_open: %w", ErrAskOpen)

	// Act
	sentToJoin(t, h)

	// Assert
	if c := verdictOf(t, h, "t1"); c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != askOpenReason {
		t.Fatalf("verdict = %+v, want the prompt waiting for the running turn's end with the ask's reason", c)
	}
}

func TestAJoinRefusedForAnOpenAskIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = fmt.Errorf("shim StartTurn refused: ask_open: %w", ErrAskOpen)

	// Act
	sentToJoin(t, h)

	// Assert
	if !logged(h.log.Records(), dlog.LevelInfo, opJoin, "an ask blocks the vendor, so the prompt cannot join the running turn; it waits for it to end") {
		t.Fatalf("records = %+v, want the ask-open refusal at info", h.log.Records())
	}
	if logged(h.log.Records(), dlog.LevelError, opJoin, "the shim refused the prompt sent to join the running turn; it waits for it to end") {
		t.Fatalf("records = %+v, want no error for an expected ask-open refusal", h.log.Records())
	}
}

// A JOIN THE SHIM REFUSED FOR HAVING NO TURN TO JOIN is held for the running
// turn's end, exactly as one an ask kept out: the running turn's terminal is
// on its way, and the prompt is delivered as the next turn.

func TestAJoinRefusedForNoTurnToJoinWaitsForTheRunningTurnsEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = fmt.Errorf("shim StartTurn refused: no_turn_to_join: %w", ErrNoTurnToJoin)

	// Act
	sentToJoin(t, h)

	// Assert
	if c := verdictOf(t, h, "t1"); c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != askOpenReason {
		t.Fatalf("verdict = %+v, want the prompt waiting for the running turn's end as under ask_open", c)
	}
}

func TestAJoinRefusedForNoTurnToJoinIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = fmt.Errorf("shim StartTurn refused: no_turn_to_join: %w", ErrNoTurnToJoin)

	// Act
	sentToJoin(t, h)

	// Assert
	if !logged(h.log.Records(), dlog.LevelInfo, opJoin, "the shim holds no turn for the prompt to join; it is held for the running turn's end, as a prompt an ask keeps out is") {
		t.Fatalf("records = %+v, want the no_turn_to_join refusal at info", h.log.Records())
	}
	if logged(h.log.Records(), dlog.LevelError, opJoin, "the shim refused the prompt sent to join the running turn; it waits for it to end") {
		t.Fatalf("records = %+v, want no error for a no_turn_to_join refusal", h.log.Records())
	}
}

func TestARefusedJoinTakesItsAcceptedRowDown(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.joinErr = errors.New("turn_already_open")

	// Act
	sentToJoin(t, h)

	// Assert
	if got := h.feed.retiredPrompts(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("retired prompts = %v, want t1's accepted row taken down", got)
	}
}

func TestAWithdrawnJoinClosesItsTurnAsWithdrawnAndRaisesNoBanner(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if how, ok := h.db.closedTurn("t1"); !ok || how != wsm.CloseWithdrawn {
		t.Fatalf("close = (%s, %v), want withdrawn", how, ok)
	}
	if ended := h.banners.ended; len(ended) != 0 {
		t.Fatalf("banners = %+v, want none for a prompt that ran no turn", ended)
	}
}

func TestAWithdrawnJoinTakesItsAcceptedRowDown(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if got := h.feed.retiredPrompts(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("retired prompts = %v, want t1's accepted row taken down", got)
	}
}

func TestAWithdrawnJoinIsHeldAgainInItsPlaceUnderANewTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	original := snapshot(h)["t1"]

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	again := reheld(h, "t1")
	if len(again) != 1 {
		t.Fatalf("held again = %+v, want exactly the withdrawn prompt", again)
	}
	got := again[0]
	if got.Turn == "t1" || !got.QueuedAt.Equal(original.QueuedAt) || saidText(got.Said) != "also cover the edge case" {
		t.Fatalf("held again = %+v, want t1's words in t1's place under a new turn", got)
	}
	if got.Classification == nil || got.Classification.Arm != wsm.ArmHoldForTurnEnd || got.Classification.Reason != askOpenReason {
		t.Fatalf("verdict = %+v, want the prompt waiting for the running turn's end with the ask's reason", got.Classification)
	}
}

func TestAWithdrawnJoinLeavesNoJoiningPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if joined, ok := h.q.joining(theWorkspace); ok {
		t.Fatalf("joining = %+v, want none after the withdrawal", joined)
	}
}

func TestAWithdrawnJoinLeavesTheRunningTurnAlone(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing delivered while the running turn runs", started)
	}
	if ends := h.footer.turnEnds(); len(ends) != 0 {
		t.Fatalf("footer ends = %v, want the running turn's status untouched", ends)
	}
}

func TestAWithdrawnJoinWhoseHoldCannotBeReadIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	h.db.byTurnErr = errors.New("the store is gone")

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if !logged(h.log.Records(), dlog.LevelError, opJoin, "could not read the withdrawn prompt's hold; it is lost from the queue") {
		t.Fatalf("records = %+v, want the unreadable hold at error", h.log.Records())
	}
}

func TestAWithdrawnPromptWithNoHoldIsAnInvariantViolation(t *testing.T) {
	// Arrange
	h := newHarness(t)
	log := h.q.deps.Log.Global()

	// Act
	h.q.reholdWithdrawn(context.Background(), theWorkspace, "never-held", log)

	// Assert
	record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opJoin, Message: "the withdrawn prompt has no hold to restore; it is lost from the queue"})
	if !ok || record.Context["withdrawn_turn"] != "never-held" {
		t.Fatalf("records = %+v, want the missing hold at error naming the turn", h.log.Records())
	}
	if again := reheld(h, ""); len(again) != 0 {
		t.Fatalf("held = %+v, want nothing held", again)
	}
}

func TestAWithdrawnJoinThatCannotBeHeldAgainIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	h.db.putHeldErr = errors.New("disk full")

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if !logged(h.log.Records(), dlog.LevelError, opJoin, "could not hold the withdrawn prompt again; it is lost from the queue") {
		t.Fatalf("records = %+v, want the failed re-hold at error", h.log.Records())
	}
}

// THE VENDOR CAN GIVE A PROMPT BACK after the turn it joined ended and it stood
// as its own turn: that turn ends, and what is held -- the prompt itself --
// is delivered.
func TestAWithdrawnPromptThatHadStoodAsItsOwnTurnIsDeliveredAgain(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	h.watcher.running("t1")
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	h.watcher.idle()

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseWithdrawn)

	// Assert
	if how, ok := h.db.closedTurn("t1"); !ok || how != wsm.CloseWithdrawn {
		t.Fatalf("close = (%s, %v), want withdrawn", how, ok)
	}
	started := h.sender.started()
	if len(started) != 1 || started[0] == "t1" {
		t.Fatalf("started = %v, want the withdrawn prompt delivered again under a new turn", started)
	}
	for _, how := range h.footer.turnEnds() {
		if how == wsm.CloseWithdrawn {
			t.Fatalf("footer ends = %v, want no result for a turn that never ran", h.footer.turnEnds())
		}
	}
}

// A prompt sent to join whose prompt the vendor already records joins nothing:
// its hold retires as delivered and its turn row closes as withdrawn.
func TestARecordedPromptSentToJoinJoinsNothingAndRetiresAsDelivered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.recorded = map[ids.TurnID]bool{"t1": true}

	// Act
	sentToJoin(t, h)

	// Assert
	how, closed := h.db.closedTurn("t1")
	retired := h.db.retired("t1")
	_, joining := h.q.joining(theWorkspace)
	if !closed || how != wsm.CloseWithdrawn || retired == nil || retired.Kind != tombstoneDelivered || joining {
		t.Fatalf("t1 close = (%v, %v), tombstone = %+v, joining = %v; want withdrawn, retired as delivered, and nothing joining",
			how, closed, retired, joining)
	}
}

// joinEndsUnderItsTurn sends t1 to join the running turn, then ends t1 while
// the turn it joined still stands in flight: the 2026-11-11 phantom.
func joinEndsUnderItsTurn(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	sentToJoin(t, h)
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseCompleted)
	return h
}

func TestAJoinEndingUnderTheTurnItJoinedIsRecordedAtError(t *testing.T) {
	// Arrange, Act
	h := joinEndsUnderItsTurn(t)

	// Assert
	record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opJoin})
	if !ok || record.Context["joining_turn"] != "t1" || record.Context["joined_turn"] != "running-turn" {
		t.Fatalf("records = %+v, want an ERROR naming t1 and the turn it joined", h.log.Records())
	}
}

func TestAJoinEndingUnderTheTurnItJoinedNoLongerStandsJoining(t *testing.T) {
	// Arrange, Act
	h := joinEndsUnderItsTurn(t)

	// Assert
	if joined, joining := h.q.joining(theWorkspace); joining {
		t.Fatalf("joining = %+v, want the ended join cleared so no later prompt waits behind it", joined)
	}
}

func TestAJoinStandingInItsTurnsPlaceIsNotRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentToJoin(t, h)
	h.watcher.running("t1")

	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opJoin}); ok {
		t.Fatalf("record = %+v, want no ERROR for the healthy join", record)
	}
}
