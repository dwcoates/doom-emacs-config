package promptqueue

import (
	"context"
	"errors"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// awaitedSwitch is the awaited model switch the tests submit, as the merge's
// enqueue switch does.
func awaitedSwitch(turn ids.TurnID) Act {
	return Act{Kind: ActSetModel, Value: "sonnet", Turn: turn, AwaitApplied: true}
}

// submitAwaited submits ACT on its own goroutine and answers the channel its
// answer arrives on, once the caller is waiting for the held act.
func submitAwaited(t *testing.T, h *harness, ctx context.Context, act Act) <-chan error {
	t.Helper()
	waiting := make(chan struct{})
	h.q.onActAwait = func() { close(waiting) }
	answer := make(chan error, 1)
	go func() { answer <- h.q.SubmitSessionAct(ctx, theWorkspace, act) }()
	select {
	case <-waiting:
	case err := <-answer:
		t.Fatalf("SubmitSessionAct answered %v before it waited for the held act", err)
	}
	return answer
}

// waitingOn reports whether a caller still waits on TURN's act.
func waitingOn(h *harness, turn ids.TurnID) bool {
	h.q.actWaits.mu.Lock()
	defer h.q.actWaits.mu.Unlock()
	_, ok := h.q.actWaits.waiting[turn]
	return ok
}

func TestAnAwaitedActOnAClearPathIsAppliedBeforeItAnswers(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, awaitedSwitch(""))

	// Assert
	if err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	if len(h.sender.models) != 1 || h.sender.models[0] != "sonnet" {
		t.Fatalf("models = %v, want the switch applied", h.sender.models)
	}
	if len(h.q.actWaits.waiting) != 0 {
		t.Fatalf("waits = %v, want none left by an act applied at once", h.q.actWaits.waiting)
	}
}

func TestAnAwaitedActHeldBehindARunningTurnAnswersOnlyOnceApplied(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	answer := submitAwaited(t, h, context.Background(), awaitedSwitch("switch"))
	if len(h.sender.models) != 0 {
		t.Fatalf("models = %v, want the switch held behind the running turn", h.sender.models)
	}

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if err := <-answer; err != nil {
		t.Fatalf("SubmitSessionAct = %v, want the applied switch", err)
	}
	if len(h.sender.models) != 1 || h.sender.models[0] != "sonnet" {
		t.Fatalf("models = %v, want the switch applied before the caller was answered", h.sender.models)
	}
}

func TestAnAwaitedActWhoseApplicationFailsAnswersTheFailure(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	answer := submitAwaited(t, h, context.Background(), awaitedSwitch("switch"))
	h.sender.setModelErr = errors.New("the model is not served")

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if err := <-answer; err == nil || !strings.Contains(err.Error(), "the model is not served") {
		t.Fatalf("SubmitSessionAct = %v, want the shim's refusal", err)
	}
	if waitingOn(h, "switch") {
		t.Fatal("the wait outlived its answer")
	}
}

func TestAnAwaitedActDroppedBeforeItIsAppliedAnswersAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	answer := submitAwaited(t, h, context.Background(), awaitedSwitch("switch"))

	// Act
	if err := h.q.Drop(context.Background(), theWorkspace, "switch"); err != nil {
		t.Fatalf("Drop: %v", err)
	}

	// Assert
	if err := <-answer; err == nil || !strings.Contains(err.Error(), "retired dropped without being applied") {
		t.Fatalf("SubmitSessionAct = %v, want the unapplied retirement", err)
	}
	if len(h.sender.models) != 0 {
		t.Fatalf("models = %v, want no switch for a dropped act", h.sender.models)
	}
}

func TestAnAwaitedActsCallerThatWithdrawsForgetsItsWait(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	ctx, cancel := context.WithCancel(context.Background())
	answer := submitAwaited(t, h, ctx, awaitedSwitch("switch"))

	// Act
	cancel()

	// Assert
	if err := <-answer; !errors.Is(err, context.Canceled) {
		t.Fatalf("SubmitSessionAct = %v, want the withdrawal", err)
	}
	if waitingOn(h, "switch") {
		t.Fatal("a withdrawn caller's wait is still registered")
	}
}

func TestAnAwaitedActsWaitIsRecorded(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")

	// Act
	answer := submitAwaited(t, h, context.Background(), awaitedSwitch("switch"))

	// Assert
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opAct, Message: "the act is held; its caller waits for the session to apply it"})
	if !ok || rec.Context["held_turn"] != "switch" || rec.Context["value"] != "sonnet" {
		t.Fatalf("records = %v, want the wait recorded naming the held act", h.log.Records())
	}
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	<-answer
}

func TestSettleRetiredAnswersByHowTheEntryWasRetired(t *testing.T) {
	tests := []struct {
		name    string
		why     string
		wantErr bool
	}{
		{name: "delivered", why: tombstoneDelivered},
		{name: "dropped", why: tombstoneDropped, wantErr: true},
		{name: "rolled back", why: tombstoneRolledBack, wantErr: true},
		{name: "cleared at the cold gate", why: tombstoneCleared, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			q := &queue{}
			answer := q.actWaits.await("t1")

			// Act
			q.settleRetired([]ids.TurnID{"t1", "nobody-waits"}, tt.why)

			// Assert
			if err := <-answer; (err != nil) != tt.wantErr {
				t.Fatalf("answer = %v, want an error %v", err, tt.wantErr)
			}
			if len(q.actWaits.waiting) != 0 {
				t.Fatalf("waits = %v, want the settled wait gone", q.actWaits.waiting)
			}
		})
	}
}

// AN AWAITED ACT THE SHIM'S STAND-DOWN CUT KEEPS ITS WAIT: the act is held for
// the next session, so its caller is answered once that session applies it,
// never with the stand-down, whether the act ran at once or from its hold.
func TestAnAwaitedActTheShimsStandDownCutAnswersOnceTheNextSessionAppliesIt(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		cut     func(h *harness)
	}{
		{name: "an act run at once", arrange: func(h *harness) { h.sender.setModelErr = stoodDownUnderTheCall }},
		{name: "an act delivered from its hold",
			arrange: func(h *harness) { running(t, h, "running-turn", "the running work") },
			cut: func(h *harness) {
				h.sender.setModelErr = stoodDownUnderTheCall
				h.watcher.idle()
				h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)
			answer := submitAwaited(t, h, context.Background(), awaitedSwitch("switch"))
			if tt.cut != nil {
				tt.cut(h)
			}
			select {
			case err := <-answer:
				t.Fatalf("SubmitSessionAct answered %v under the stand-down, want it still waiting", err)
			default:
			}
			if !waitingOn(h, "switch") {
				t.Fatal("the wait was dropped by the stand-down")
			}

			// Act
			h.sender.setModelErr = nil
			h.q.ReleaseReconnectHolds(theWorkspace)

			// Assert
			if err := <-answer; err != nil {
				t.Fatalf("SubmitSessionAct = %v, want the switch the next session applied", err)
			}
			if len(h.sender.models) != 1 || h.sender.models[0] != "sonnet" {
				t.Fatalf("models = %v, want the switch applied once the session came up", h.sender.models)
			}
		})
	}
}
