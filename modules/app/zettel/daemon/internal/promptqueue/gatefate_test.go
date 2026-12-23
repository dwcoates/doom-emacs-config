package promptqueue

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// THE 2026-10-13 INCIDENT, deterministically: the owner answered a cold gate
// with clear and the prompts held at the gate were sent into the cleared
// session. A gate's answer now settles the held prompts' fate before the
// session comes back (gatefate.go).

// answered runs the gate's answer with FATE on the workspace, failing the test
// on an error.
func answered(t *testing.T, h *harness, fate GateFate) {
	t.Helper()
	if err := h.q.ColdGateAnswered(context.Background(), theWorkspace, fate); err != nil {
		t.Fatalf("ColdGateAnswered(%s) = %v, want nil", fate, err)
	}
}

// drawnAtColdGate answers whether the last published tray drew its waiting
// prompts at the cold gate.
func drawnAtColdGate(t *testing.T, h *harness) bool {
	t.Helper()
	return h.holds.lastAtColdGate()
}

// THE ONE RULE (owner ruling, 2026-12-22): a prompt is held for the cold gate
// if and only if the gate stands, however the gate came to be gone.
func TestAPromptIsHeldForTheColdGateExactlyWhileItStands(t *testing.T) {
	tests := []struct {
		name  string
		stand bool
	}{
		{name: "the gate there: held", stand: true},
		{name: "the gate not there: not held", stand: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := revivedIntoTheGate(t)
			if !tc.stand {
				answerGate(h)
			}

			// Act
			h.q.ReleaseReconnectHolds(theWorkspace)

			// Assert
			held := !started(h, "t1")
			if held != tc.stand {
				t.Fatalf("held = %v, want %v: t1 = %+v, started = %v", held, tc.stand, h.db.hold("t1"), h.sender.started())
			}
			if tc.stand && !drawnAtColdGate(t, h) {
				t.Fatal("the tray does not draw the held prompt at the cold gate")
			}
		})
	}
}

func TestTheTrayDrawsAWaitingPromptAtTheGateOnlyWhileItStands(t *testing.T) {
	// Arrange: the gate is gone and the session is still not up.
	h := revivedIntoTheGate(t)
	h.coldGate = ""

	// Act
	h.q.ReleaseReconnectHolds(theWorkspace)

	// Assert
	if drawnAtColdGate(t, h) || !heldUnder(h, "t1", wsm.HoldReconnect) {
		t.Fatalf("at the gate = %v, t1 = %+v; want it waiting on the session alone", drawnAtColdGate(t, h), h.db.hold("t1"))
	}
}

// DEFECT 2 (2026-12-22): a prompt left held after the gate kept a merge's
// compaction waiting behind it without end. Nothing is left held now.
func TestACompactionIsNotQueuedBehindAPromptOnceTheGateIsGone(t *testing.T) {
	// Arrange
	h := revivedIntoTheGate(t)
	answered(t, h, GateSend)
	answerGate(h)

	// Act
	h.q.ReleaseReconnectHolds(theWorkspace)

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), theWorkspace)
	if err != nil || len(standing) != 0 || !started(h, "t1") {
		t.Fatalf("standing = %+v, err = %v, started = %v; want t1 sent and nothing left for an act to wait behind", standing, err, h.sender.started())
	}
}

func TestAnsweringTheGateSettlesTheHeldPromptsFate(t *testing.T) {
	tests := []struct {
		name          string
		fate          GateFate
		wantDiscarded bool
	}{
		{name: "clear discards it", fate: GateDiscard, wantDiscarded: true},
		{name: "every other answer leaves it to be sent", fate: GateSend},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := revivedIntoTheGate(t)

			// Act
			answered(t, h, tc.fate)
			answerGate(h)
			h.q.ReleaseReconnectHolds(theWorkspace)

			// Assert
			if tc.wantDiscarded {
				got := h.db.hold("t1")
				if got.Tombstone == nil || got.Tombstone.Kind != tombstoneCleared || started(h, "t1") {
					t.Fatalf("hold = %+v, started = %v; want t1 retired as cleared and never sent", got, h.sender.started())
				}
				return
			}
			if !started(h, "t1") {
				t.Fatalf("started = %v, want t1 sent", h.sender.started())
			}
		})
	}
}

func TestTheClearLeavesAPromptOfAnotherHoldStanding(t *testing.T) {
	// Arrange
	h := revivedIntoTheGate(t)
	strandedRow(t, h, "t2")
	refresh := wsm.HoldBuildRefresh
	if err := h.db.UpdateHeldPromptHold(context.Background(), "t2", &refresh, ""); err != nil {
		t.Fatalf("UpdateHeldPromptHold: %v", err)
	}

	// Act
	answered(t, h, GateDiscard)

	// Assert
	if !heldUnder(h, "t2", wsm.HoldBuildRefresh) {
		t.Fatalf("t2 = %+v, want the build-refresh hold untouched", h.db.hold("t2"))
	}
}

func TestAnAnswerWithNothingHeldSettlesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	parkAtGate(h)

	// Act
	err := h.q.ColdGateAnswered(context.Background(), theWorkspace, GateDiscard)

	// Assert
	if err != nil || !logged(h.log.Records(), "info", opColdGate, "no prompt is held at the cold gate; the clear has nothing to discard") {
		t.Fatalf("ColdGateAnswered = %v, records = %+v; want nil and the INFO record", err, h.log.Records())
	}
}

func TestAClearWhoseDiscardFailsIsRefusedAndDiscardsNothing(t *testing.T) {
	// Arrange
	h := revivedIntoTheGate(t)
	h.db.tombstoneErr = errors.New("disk full")

	// Act
	err := h.q.ColdGateAnswered(context.Background(), theWorkspace, GateDiscard)

	// Assert
	if err == nil || !heldUnder(h, "t1", wsm.HoldReconnect) {
		t.Fatalf("ColdGateAnswered = %v, t1 = %+v; want an error and t1 still held at the gate", err, h.db.hold("t1"))
	}
}

func TestAClearWhoseDiscardFailsIsRecordedAtError(t *testing.T) {
	// Arrange
	h := revivedIntoTheGate(t)
	h.db.tombstoneErr = errors.New("disk full")

	// Act
	_ = h.q.ColdGateAnswered(context.Background(), theWorkspace, GateDiscard)

	// Assert
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opColdGate, Message: "the prompts held at the cold gate could not be discarded; the clear is refused"})
	if !ok || r.Context["cause"] != "disk full" || r.Context["held"] != 1 || r.Context["fate"] != "discard" {
		t.Fatalf("records = %+v, want the ERROR record with its cause, count and fate", h.log.Records())
	}
}

func TestAnAnswerWhoseHoldsCannotBeReadIsRefused(t *testing.T) {
	// Arrange
	h := revivedIntoTheGate(t)
	h.db.heldErr = errors.New("disk full")

	// Act
	err := h.q.ColdGateAnswered(context.Background(), theWorkspace, GateDiscard)

	// Assert
	if err == nil || !logged(h.log.Records(), "error", opColdGate, "the prompts held at the cold gate could not be read; the clear is refused") {
		t.Fatalf("ColdGateAnswered = %v, want an error and the ERROR record", err)
	}
}

func TestAnUnknownFateIsRefusedLoudly(t *testing.T) {
	// Arrange
	h := revivedIntoTheGate(t)

	// Act
	err := h.q.ColdGateAnswered(context.Background(), theWorkspace, GateFate(99))

	// Assert
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opColdGate, Message: "the cold gate's answer named no fate for its held prompts"})
	if err == nil || !ok || r.Context["invariant_violation"] == nil || !heldUnder(h, "t1", wsm.HoldReconnect) {
		t.Fatalf("ColdGateAnswered = %v, records = %+v; want an error, the invariant record, and t1 unmoved", err, h.log.Records())
	}
}

// kindPtr is a hold kind's address.
func kindPtr(k wsm.HoldKind) *wsm.HoldKind { return &k }
