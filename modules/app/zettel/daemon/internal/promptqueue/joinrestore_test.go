package promptqueue

import (
	"context"
	"errors"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// A JOIN A PREDECESSOR DAEMON SENT IS RESTORED FROM THE SESSION'S FACTS
// (2026-12-14, page-unload-retention): its fold, its end and a failure of the
// turn it folded into are met as a live join's.

// foldedNotMine is the ERROR a fold of a turn the queue never sent to join
// is recorded under.
const foldedNotMine = "a turn closed as folded that was not the prompt joining the running turn"

// restoredHeldJoin stands running-turn in flight with t1, a prompt a previous
// daemon held and then sent to join it, retired as delivered, and tells the
// queue the session's facts name t1 joining.
func restoredHeldJoin(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	putHeld(t, h, wsm.HeldPrompt{Turn: "t1", Said: userSaid("also cover the edge case")})
	if err := h.db.TombstoneHeldPrompt(context.Background(), "t1", wsm.Tombstone{Kind: tombstoneDelivered, At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}
	h.q.OnJoiningRestored(theWorkspace, "t1", "running-turn")
}

// restoredArrivalJoin stands running-turn in flight with t1, a merge queue
// notice a previous daemon sent to join it on arrival, which no hold records.
func restoredArrivalJoin(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	if err := h.db.PutTurn(context.Background(), wsm.Turn{
		ID: "t1", Workspace: theWorkspace, Text: "the merge landed",
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_QUEUE_NOTICE.String(), StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	h.q.OnJoiningRestored(theWorkspace, "t1", "running-turn")
}

// foldThenFail folds t1 into running-turn, then fails running-turn.
func foldThenFail(h *harness) {
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseFailed)
}

func TestARestoredJoinIsRecordedAtInfo(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)
	restoredHeldJoin(t, h)

	// Assert
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opJoin,
		Message: "restored the prompt a previous daemon sent to join the running turn"})
	if !found || r.Context["turn"] != "t1" || r.Context["joined_turn"] != "running-turn" {
		t.Fatalf("record = %+v (found %v), want one naming t1 and the turn it joined", r, found)
	}
}

func TestARestoredJoinFolds(t *testing.T) {
	tests := []struct {
		name    string
		restore func(t *testing.T, h *harness)
	}{
		{name: "a held prompt's", restore: restoredHeldJoin},
		{name: "an arrival's", restore: restoredArrivalJoin},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.restore(t, h)

			// Act
			h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)

			// Assert
			if logged(h.log.Records(), dlog.LevelError, opJoin, foldedNotMine) {
				t.Fatalf("records = %+v, want the fold met as the restored join's", h.log.Records())
			}
			r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opJoin,
				Message: "the vendor folded the prompt into the running turn; its own turn closed unrun"})
			if !found || r.Context["folded_into"] != "running-turn" {
				t.Fatalf("fold record = %+v (found %v), want one naming the running turn", r, found)
			}
		})
	}
}

func TestARestoredJoinFoldedIntoATurnThatFailedIsResubmitted(t *testing.T) {
	tests := []struct {
		name     string
		restore  func(t *testing.T, h *harness)
		wantText string
	}{
		{name: "a held prompt's", restore: restoredHeldJoin, wantText: "also cover the edge case"},
		{name: "an arrival's", restore: restoredArrivalJoin, wantText: "the merge landed"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.restore(t, h)

			// Act
			foldThenFail(h)

			// Assert
			turns := resubmitted(h)
			if len(turns) != 1 {
				t.Fatalf("resubmitted = %v, want the restored prompt run once as its own turn", turns)
			}
			if turn, ok := h.db.startedTurn(turns[0]); !ok || turn.Text != tc.wantText {
				t.Fatalf("turn = (%+v, %v), want the restored prompt's text %q", turn, ok, tc.wantText)
			}
		})
	}
}

func TestARestoredJoinThatStandsRunsAsItsOwnTurn(t *testing.T) {
	// Arrange: the turn it joined ends without folding it in.
	h := newHarness(t)
	restoredHeldJoin(t, h)
	h.watcher.running("t1")

	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opJoin,
		Message: "the turn the prompt was sent to join ended without folding it in; it runs as its own turn"})
	if !found || r.Context["joining_turn"] != "t1" {
		t.Fatalf("join record = %+v (found %v), want one naming the restored join", r, found)
	}
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing popped into the restored join's turn", started)
	}
}

func TestAPromptBehindARestoredJoinIsNeverClassified(t *testing.T) {
	// Arrange
	h := newHarness(t)
	restoredHeldJoin(t, h)
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t2", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	if asked := askedCount(h); asked != 0 {
		t.Fatalf("asked %d times, want the prompt behind the restored join never classified", asked)
	}
}

func TestAJoinThisQueueAlreadyHoldsIsNotRestoredTwice(t *testing.T) {
	// Arrange: t1 was sent to join by this queue.
	h := newHarness(t)
	sentToJoin(t, h)

	// Act
	h.q.OnJoiningRestored(theWorkspace, "t1", "running-turn")

	// Assert
	h.q.mu.Lock()
	joins := len(h.q.stateLocked(theWorkspace).joins)
	h.q.mu.Unlock()
	if joins != 1 {
		t.Fatalf("joins = %d, want the one this queue sent", joins)
	}
}

func TestARestoredJoinWhosePromptCannotBeRead(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
	}{
		{name: "because the held prompt read fails", arrange: func(h *harness) { h.db.byTurnErr = errors.New("store closed") }},
		{name: "because neither a hold nor an arrival's turn names it", arrange: func(*harness) {}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			tc.arrange(h)

			// Act
			h.q.OnJoiningRestored(theWorkspace, "t1", "running-turn")

			// Assert
			r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opJoin,
				Message: "could not read back the prompt a previous daemon sent to join the running turn; it is restored as a join it cannot resubmit"})
			if !found || r.Context["turn"] != "t1" || r.Context["joined_turn"] != "running-turn" || r.Context["cause"] == nil {
				t.Fatalf("record = %+v (found %v), want an ERROR naming t1, the turn it joined and the cause", r, found)
			}
		})
	}
}

func TestAnUnreadRestoredJoinFoldsWithoutAnInvariantRecord(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.q.OnJoiningRestored(theWorkspace, "t1", "running-turn")

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseFolded)

	// Assert
	if logged(h.log.Records(), dlog.LevelError, opJoin, foldedNotMine) {
		t.Fatalf("records = %+v, want the fold met as the restored join's", h.log.Records())
	}
	if how, ok := h.db.closedTurn("t1"); !ok || how != wsm.CloseFolded {
		t.Fatalf("close = (%s, %v), want folded", how, ok)
	}
}

func TestAnUnreadRestoredJoinFoldedIntoATurnThatFailedIsNotResubmittedAndSaysSo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.q.OnJoiningRestored(theWorkspace, "t1", "running-turn")

	// Act
	foldThenFail(h)

	// Assert
	if turns := resubmitted(h); len(turns) != 0 {
		t.Fatalf("resubmitted = %v, want nothing resubmitted without its words", turns)
	}
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opJoin,
		Message: "a prompt folded into a turn that failed was restored without its words, so it cannot be resubmitted and stays unanswered"})
	if !found || r.Context["folded_turn"] != "t1" || r.Context["failed_turn"] != "running-turn" {
		t.Fatalf("record = %+v (found %v), want an ERROR naming the folded and failed turns", r, found)
	}
}
