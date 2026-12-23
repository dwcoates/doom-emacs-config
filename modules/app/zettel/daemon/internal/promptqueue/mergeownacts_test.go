package promptqueue

import (
	"context"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// mergeSwitch is the awaited model switch a merge submits under its own lease,
// carrying ORIGIN.
func mergeSwitch(origin conversationv1.PromptOrigin) Act {
	return Act{Kind: ActSetModel, Value: "sonnet", Turn: "switch", AwaitApplied: true, Origin: origin}
}

// guardBound is the bound a test puts on an awaited act it expects to be
// applied, so a regression fails instead of hanging. It is 2.5 times the
// 4s the harness's fakes take to revive and apply an act at the slowest.
const guardBound = 10 * time.Second

func TestAnInterruptedMergeResumedWithNoShimGetsItsModelActAndItsFixingPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.q.actApplyBound = guardBound
	h.noSession = true
	h.reviveHook = func() { h.noSession = false }
	h.lease(wsm.HolderMerge, wsm.PolicyHold)

	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, mergeSwitch(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_MODEL_SWITCH))
	h.waitRevivals()
	brief := submission("t-fix", "repair the failing tests")
	brief.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	_, submitErr := h.q.Submit(context.Background(), brief)

	// Assert
	if err != nil {
		t.Fatalf("SubmitSessionAct = %v, want the merge's switch applied under its own lease", err)
	}
	if !slices.Equal(h.sender.models, []string{"sonnet"}) {
		t.Fatalf("models = %v, want the switch delivered", h.sender.models)
	}
	if submitErr != nil {
		t.Fatalf("Submit: %v", submitErr)
	}
	if started := h.sender.started(); !slices.Contains(started, "t-fix") {
		t.Fatalf("started = %v, want the fixing prompt sent", started)
	}
}

func TestAModelActWithAUserOriginIsHeldByTheMergesLeaseAndItsWaitIsBounded(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.q.actApplyBound = 20 * time.Millisecond
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
	running(t, h, "running-turn", "the running work")
	answer := submitAwaited(t, h, context.Background(), mergeSwitch(conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT))

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	err := <-answer

	// Assert
	if err == nil || !strings.Contains(err.Error(), "was not applied within") {
		t.Fatalf("SubmitSessionAct = %v, want the bound's error", err)
	}
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opAct, Message: "the held act was not applied within its bound; its caller stops waiting"})
	if !ok {
		t.Fatalf("records = %v, want the fired bound at error", h.log.Records())
	}
	if rec.Context["held_turn"] != "switch" || rec.Context["bound"] != "20ms" {
		t.Fatalf("context = %v, want the held turn and the bound named", rec.Context)
	}
	if waitingOn(h, "switch") {
		t.Fatal("the wait still stands after the bound fired")
	}
	if len(h.sender.models) != 0 {
		t.Fatalf("models = %v, want the act held by the lease", h.sender.models)
	}
}

func TestAMergeModelSwitchHeldBehindARunningTurnIsAppliedUnderTheMergesLease(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.q.actApplyBound = guardBound
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
	running(t, h, "running-turn", "the running work")
	answer := submitAwaited(t, h, context.Background(), mergeSwitch(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_MODEL_SWITCH))

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if err := <-answer; err != nil {
		t.Fatalf("SubmitSessionAct = %v, want the applied switch", err)
	}
	if !slices.Equal(h.sender.models, []string{"sonnet"}) {
		t.Fatalf("models = %v, want the switch delivered under the merge's lease", h.sender.models)
	}
}

func TestAPopThatDeliversNothingUnderAHoldingLeaseRecordsWhyAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	if _, err := h.q.Submit(context.Background(), submission("t-user", "a user prompt")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	h.lease(wsm.HolderMerge, wsm.PolicyHold)

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opTurnEnded, Message: "a holding lease withholds every entry its holder does not exempt; nothing is delivered"})
	if !ok {
		t.Fatalf("records = %v, want the withholding recorded at info", h.log.Records())
	}
	if turns, _ := rec.Context["withheld_turns"].([]string); !slices.Equal(turns, []string{"t-user"}) {
		t.Fatalf("context = %v, want the withheld turn named", rec.Context)
	}
}

func TestAPopRefusedByARefusingLeaseWithEntriesStandingRecordsAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	if _, err := h.q.Submit(context.Background(), submission("t-user", "a user prompt")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	h.lease(wsm.HolderMerge, wsm.PolicyRefuse)

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if !logged(h.log.Records(), "info", opTurnEnded, "a refusing lease stands; the held entries wait for its release") {
		t.Fatalf("records = %v, want the refusal at info while an entry stands", h.log.Records())
	}
}
