package sessionwatcher

import (
	"context"
	"errors"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// frameFailed is the main agent's failed terminal, with the retry agent-repl
// promises it when PROMISED (conversation.v1.AgentFailure.retry_promised).
func frameFailed(agent string, promised bool) *conversationv1.AgentFrame {
	failure := &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_ApiRequestFailed{ApiRequestFailed: &conversationv1.ApiRequestFailed{}},
	}
	if promised {
		failure.RetryPromised = &conversationv1.AgentFailureRetryPromised{Attempt: 1}
	}
	return &conversationv1.AgentFrame{
		AgentId: agentID(agent),
		Result:  &conversationv1.AgentFrame_Failure{Failure: failure},
	}
}

// retryAbandoned is the session's statement that FAILED's promised retry was
// never made.
func retryAbandoned(failed string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_VendorErrorRetry{
		VendorErrorRetry: &conversationv1.SessionVendorErrorRetry{
			Stated: &conversationv1.SessionVendorErrorRetry_Abandoned{Abandoned: &conversationv1.SessionVendorErrorRetryAbandoned{
				FailedTurn: &conversationv1.TurnId{Value: failed},
				Cause:      "the shim stood down while the retry waited",
			}},
		},
	}}
}

// retryStep is one fact a retry-chain case routes, in order.
type retryStep struct {
	// main is a main-watch response to route; nil routes SESSION instead.
	main    *shimv1.WatchAgentResponse
	session *conversationv1.SessionUpdate
}

// TestAwaitTurnSettledFollowsTheRetryChain covers what the work of turn-1
// ends with, by how the turns of its session end.
func TestAwaitTurnSettledFollowsTheRetryChain(t *testing.T) {
	tests := []struct {
		name  string
		steps []retryStep
		want  wsm.TurnClose
	}{
		{
			name:  "a turn that completed is its own end",
			steps: []retryStep{{main: entryFrameAt(frameSuccess("main-1", completed()), "ptr-1")}},
			want:  wsm.CloseCompleted,
		},
		{
			name:  "a failure agent-repl does not retry is its own end",
			steps: []retryStep{{main: entryFrameAt(frameFailed("main-1", false), "ptr-2")}},
			want:  wsm.CloseFailed,
		},
		{
			name: "a retried failure ends with its retry's completion",
			steps: []retryStep{
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-3")},
				{main: entryVendorPrompt("turn-2", "main-1")},
				{main: entryFrameAt(frameSuccess("main-1", completed()), "ptr-4")},
			},
			want: wsm.CloseCompleted,
		},
		{
			name: "a retried failure ends with its retry's interrupt",
			steps: []retryStep{
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-5")},
				{main: entryVendorPrompt("turn-2", "main-1")},
				{main: entryFrameAt(frameSuccess("main-1", interrupted()), "ptr-6")},
			},
			want: wsm.CloseKilled,
		},
		{
			name: "a retry that fails retried again is followed to the next retry",
			steps: []retryStep{
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-7")},
				{main: entryVendorPrompt("turn-2", "main-1")},
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-8")},
				{main: entryVendorPrompt("turn-3", "main-1")},
				{main: entryFrameAt(frameSuccess("main-1", completed()), "ptr-9")},
			},
			want: wsm.CloseCompleted,
		},
		{
			name: "a retry chain abandoned ends with the failure",
			steps: []retryStep{
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-10")},
				{session: retryAbandoned("turn-1")},
			},
			want: wsm.CloseFailed,
		},
		{
			name: "an abandonment routed before the terminal still ends the chain",
			steps: []retryStep{
				{session: retryAbandoned("turn-1")},
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-11")},
			},
			want: wsm.CloseFailed,
		},
		{
			name: "an abandonment after the chain moved changes nothing",
			steps: []retryStep{
				{main: entryFrameAt(frameFailed("main-1", true), "ptr-12")},
				{main: entryVendorPrompt("turn-2", "main-1")},
				{main: entryFrameAt(frameSuccess("main-1", completed()), "ptr-13")},
				{session: retryAbandoned("turn-1")},
			},
			want: wsm.CloseCompleted,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			for _, step := range tt.steps {
				if step.main != nil {
					h.route(h.main, step.main)
					continue
				}
				h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(step.session) })
			}
			how, err := h.w.AwaitTurnSettled(context.Background(), ids.TurnID("turn-1"))

			// Assert.
			if err != nil {
				t.Fatalf("AwaitTurnSettled = %v, want the work's end", err)
			}
			if how != tt.want {
				t.Fatalf("AwaitTurnSettled close = %v, want %v", how, tt.want)
			}
		})
	}
}

// TestAwaitTurnSettledIsReleasedByTheRetry covers a wait standing before the
// chain moves: the promised failure answers nothing, and the retry's end
// releases it.
func TestAwaitTurnSettledIsReleasedByTheRetry(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, entryFrameAt(frameFailed("main-1", true), "ptr-14"))
	type answer struct {
		how wsm.TurnClose
		err error
	}
	answered := make(chan answer, 1)
	go func() {
		how, err := h.w.AwaitTurnSettled(context.Background(), ids.TurnID("turn-1"))
		answered <- answer{how, err}
	}()

	// Act.
	h.route(h.main, entryVendorPrompt("turn-2", "main-1"))
	h.route(h.main, entryFrameAt(frameSuccess("main-1", completed()), "ptr-15"))

	// Assert.
	got := <-answered
	if got.err != nil || got.how != wsm.CloseCompleted {
		t.Fatalf("AwaitTurnSettled = (%v, %v), want the retry's CloseCompleted", got.how, got.err)
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.retry_chain_opened") {
		t.Fatal("the promised failure has no retry_chain_opened record")
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.retry_chain_moved") {
		t.Fatal("the retry's end has no retry_chain_moved record")
	}
}

// TestAwaitTurnSettledAnswersACloseUnderAnOpenChain covers the watcher torn
// down while the chain awaits its retry: the wait answers loudly.
func TestAwaitTurnSettledAnswersACloseUnderAnOpenChain(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, entryFrameAt(frameFailed("main-1", true), "ptr-16"))

	// Act.
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}
	_, err := h.w.AwaitTurnSettled(context.Background(), ids.TurnID("turn-1"))

	// Assert.
	if !errors.Is(err, ErrWatcherClosed) {
		t.Fatalf("AwaitTurnSettled after Close = %v, want ErrWatcherClosed", err)
	}
}

// TestAwaitTurnSettledAnswersItsContextUnderAnOpenChain covers the abandoned
// wait while the chain awaits its retry.
func TestAwaitTurnSettledAnswersItsContextUnderAnOpenChain(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, entryFrameAt(frameFailed("main-1", true), "ptr-17"))
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	_, err := h.w.AwaitTurnSettled(ctx, ids.TurnID("turn-1"))

	// Assert.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("AwaitTurnSettled with an ended context = %v, want context.Canceled", err)
	}
}

// TestAFoldedPromptDoesNotMoveTheRetryChain covers a prompt that never ran a
// turn of its own: it continues nothing, so the chain still awaits.
func TestAFoldedPromptDoesNotMoveTheRetryChain(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, entryFrameAt(frameFailed("main-1", true), "ptr-18"))

	// Act.
	h.routeNow(func(w *watcher) { w.turnEndedLocked(ids.TurnID("turn-folded"), wsm.CloseFolded, false) })

	// Assert.
	h.w.mu.Lock()
	defer h.w.mu.Unlock()
	if link := h.w.retryChains["turn-1"]; link == nil || link.next != nil || link.abandoned {
		t.Fatalf("turn-1's chain = %+v, want it still awaiting its retry", link)
	}
}

// TestARetryChainIsForgottenWithItsTurn covers the chain memory's bound: a
// promised failure's link leaves with its turn's remembered close.
func TestARetryChainIsForgottenWithItsTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, entryFrameAt(frameFailed("main-1", true), "ptr-19"))

	// Act.
	h.routeNow(func(w *watcher) {
		for i := 0; i < closedTurnMemory; i++ {
			w.turnEndedLocked(ids.TurnID("later-"+string(rune('a'+i))), wsm.CloseCompleted, false)
		}
	})

	// Assert.
	h.w.mu.Lock()
	defer h.w.mu.Unlock()
	if _, kept := h.w.retryChains["turn-1"]; kept {
		t.Fatal("turn-1's chain outlived its remembered close")
	}
}
