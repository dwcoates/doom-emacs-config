package promptqueue

import (
	"context"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/wsm"
)

// continueTurns answers the turns the harness's sender started with the
// daemon's hidden continue origin, with the text each said.
func continueTurns(h *harness) []string {
	h.sender.mu.Lock()
	defer h.sender.mu.Unlock()
	var texts []string
	for i, origin := range h.sender.origins {
		if origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_MODEL_CHANGE_CONTINUE {
			texts = append(texts, saidText(h.sender.said[i]))
		}
	}
	return texts
}

func TestForcedModelActIsFollowedByAHiddenContinue(t *testing.T) {
	tests := []struct {
		name string
		run  func(t *testing.T, h *harness)
	}{
		{
			name: "a Send now that interrupts the running turn continues once that turn ends",
			run: func(t *testing.T, h *harness) {
				running(t, h, "running-turn", "the running work")
				putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}})
				if err := h.q.Release(context.Background(), theWorkspace, "a1"); err != nil {
					t.Fatalf("Release: %v", err)
				}
				h.watcher.idle()
				h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
			},
		},
		{
			name: "a Send now with nothing running continues at once",
			run: func(t *testing.T, h *harness) {
				putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}})
				if err := h.q.Release(context.Background(), theWorkspace, "a1"); err != nil {
					t.Fatalf("Release: %v", err)
				}
			},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			// Act
			tc.run(t, h)
			// Assert
			if models := h.sender.modelsSet(); len(models) != 1 || models[0] != "opus" {
				t.Fatalf("models set = %v, want opus", models)
			}
			if got := continueTurns(h); len(got) != 1 || got[0] != continueText {
				t.Fatalf("continue turns = %v, want one saying %q", got, continueText)
			}
			if stillHeld(t, h, "a1") {
				t.Fatal("the model change is still held, want it retired as delivered")
			}
		})
	}
}

func TestAnUnforcedHeldModelActIsFollowedByNoContinue(t *testing.T) {
	tests := []struct {
		name string
		act  wsm.HeldAct
		mark *wsm.SentNow
		want int
	}{
		{name: "a model change that waited its turn", act: wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}, want: 0},
		{name: "a forced permission-mode change", act: wsm.HeldAct{Kind: wsm.ActPermissionMode, Value: "plan"}, mark: &wsm.SentNow{At: instant}, want: 0},
		{name: "a model change whose Send now waited", act: wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}, mark: &wsm.SentNow{At: instant}, want: 1},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &tc.act, SentNow: tc.mark})
			// Act
			h.watcher.idle()
			h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
			// Assert
			if got := continueTurns(h); len(got) != tc.want {
				t.Fatalf("continue turns = %v, want %d", got, tc.want)
			}
		})
	}
}

func TestAForcedModelActsContinueEndsThePopBeforeTheNextHeldPrompt(t *testing.T) {
	// Arrange: a forced model change with a prompt held behind it.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}, SentNow: &wsm.SentNow{At: instant}})
	putHeld(t, h, wsm.HeldPrompt{Turn: "t2"})
	h.watcher.standOnOpening = true
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert: the continue is the one turn started, and t2 still waits.
	if started := h.sender.started(); len(started) != 1 {
		t.Fatalf("started = %v, want only the continue", started)
	}
	if !stillHeld(t, h, "t2") {
		t.Fatal("t2 was delivered beside the continue turn")
	}
}

func TestAForcedModelActsContinueWithNoSessionIsLoggedAtError(t *testing.T) {
	// Arrange: the model change is applied, then the shim is gone.
	h := newHarness(t)
	putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}})
	h.sender.callHook = func(call string) {
		if call == "SetModel" {
			h.noWatcher = true
		}
	}
	// Act
	err := h.q.Release(context.Background(), theWorkspace, "a1")
	// Assert
	if err == nil {
		t.Fatal("Release answered nil, want the continue's missing session surfaced")
	}
	if got := continueTurns(h); len(got) != 0 {
		t.Fatalf("continue turns = %v, want none", got)
	}
	if !logged(h.log.Records(), "error", opDeliver, "the forced model change was applied but the session has no watcher to continue on") {
		t.Fatalf("records = %+v, want the missing watcher recorded at error", h.log.Records())
	}
}
