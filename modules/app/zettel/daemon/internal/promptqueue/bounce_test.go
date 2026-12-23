package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"slices"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/startslots"
	"zettel/daemon/internal/wsm"
)

// gate is a bounce action a test drives: it reports that it STARTED, then
// holds until the test releases it with the outcome. It is how the tests
// observe the draining window deterministically — no sleep, only channels.
type gate struct {
	started chan struct{}
	release chan error
	runs    atomic.Int32
	done    chan error
}

func newGate() *gate {
	return &gate{started: make(chan struct{}, 8), release: make(chan error, 1), done: make(chan error, 8)}
}

func (g *gate) request(reason string, force bool) bounce.Request {
	return bounce.Request{
		Reason: reason,
		Force:  force,
		Run: func(context.Context, ids.WorkspaceID) error {
			g.runs.Add(1)
			g.started <- struct{}{}
			return <-g.release
		},
		Done: func(err error) { g.done <- err },
	}
}

// bounceStartBound is how long a test waits for a bounce the queue decided to
// start. The start is one goroutine launch away from the decision, so the
// bound is a failure ceiling, never a delay a passing test pays.
const bounceStartBound = 2 * time.Second

// awaitStart blocks until the gate's action has started, failing the test if
// the bounce was never started.
func (g *gate) awaitStart(t *testing.T) {
	t.Helper()
	select {
	case <-g.started:
	case <-time.After(bounceStartBound):
		t.Fatalf("the bounce was not started")
	}
}

// finish releases the action with an outcome and joins the queue's bounce
// goroutine, so every assertion after it sees the bounce's finish.
func (g *gate) finish(h *harness, err error) {
	g.release <- err
	h.q.bouncing.Wait()
}

func monitors(n int) sessionwatcher.LiveWorkSet {
	var live sessionwatcher.LiveWorkSet
	for i := 0; i < n; i++ {
		live.Monitors = append(live.Monitors, &conversationv1.DetachedWorkId{Value: "monitor"})
	}
	return live
}

func TestRequestBounceDecidesByWhatIsInFlight(t *testing.T) {
	tests := []struct {
		name        string
		turn        bool
		live        sessionwatcher.LiveWorkSet
		force       bool
		wantNow     bool
		wantForced  bool
		wantTurn    bool
		wantDetach  int
		wantMessage string
	}{
		{
			name:        "a free workspace is bounced now",
			wantNow:     true,
			wantMessage: "the workspace is free; bouncing it now",
		},
		{
			name:        "a turn in flight registers the bounce",
			turn:        true,
			wantTurn:    true,
			wantMessage: "the workspace has work in flight; registered the bounce for when it ends",
		},
		{
			name:        "a live monitor registers the bounce",
			live:        monitors(1),
			wantDetach:  1,
			wantMessage: "the workspace has work in flight; registered the bounce for when it ends",
		},
		{
			name:        "a background shell registers the bounce",
			live:        sessionwatcher.LiveWorkSet{Shells: []*conversationv1.DetachedWorkId{{Value: "bash-1"}}},
			wantDetach:  1,
			wantMessage: "the workspace has work in flight; registered the bounce for when it ends",
		},
		{
			name:        "a background subagent registers the bounce",
			live:        sessionwatcher.LiveWorkSet{Agents: []*conversationv1.AgentId{{Value: "sub-1"}}},
			wantDetach:  1,
			wantMessage: "the workspace has work in flight; registered the bounce for when it ends",
		},
		{
			name:        "a forced bounce goes now over a turn and its monitors",
			turn:        true,
			live:        monitors(2),
			force:       true,
			wantNow:     true,
			wantForced:  true,
			wantTurn:    true,
			wantDetach:  2,
			wantMessage: "a FORCED bounce: bouncing now over the work in flight, which ends with it",
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if tc.turn {
				running(t, h, "running-turn", "the running work")
			}
			h.watcher.detached(tc.live)
			g := newGate()

			// Act
			got, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", tc.force))

			// Assert
			if err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			if got.Now != tc.wantNow || got.Forced != tc.wantForced || got.TurnInFlight != tc.wantTurn || got.DetachedWork != tc.wantDetach {
				t.Fatalf("decision = %+v, want now=%v forced=%v turn=%v detached=%d",
					got, tc.wantNow, tc.wantForced, tc.wantTurn, tc.wantDetach)
			}
			if tc.wantNow {
				g.awaitStart(t)
				g.finish(h, nil)
			} else if g.runs.Load() != 0 {
				t.Fatalf("a registered bounce ran %d times before its work ended", g.runs.Load())
			}
			if !logged(h.log.Records(), "info", opBounce, tc.wantMessage) {
				t.Fatalf("records = %+v, want %q", h.log.Records(), tc.wantMessage)
			}
		})
	}
}

// AN ADOPTED SHIM WHOSE FACTS HAVE NOT ARRIVED IS NOT FREE: the bounce waits
// for the facts' freeness edge rather than standing a running turn down
// (2026-09-30: a stale-build relaunch judged at the opening diagnostics
// force-killed a conversation mid-turn).
func TestABounceWaitsForAnAdoptedShimsFacts(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.watcher.mu.Lock()
	h.watcher.factsPending = true
	h.watcher.mu.Unlock()
	g := newGate()

	// Act
	got, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false))

	// Assert
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	if got.Now || g.runs.Load() != 0 {
		t.Fatalf("decision = %+v, runs = %d: want the bounce registered behind the facts", got, g.runs.Load())
	}
	h.watcher.mu.Lock()
	h.watcher.factsPending = false
	h.watcher.mu.Unlock()
	h.q.OnFree(theWorkspace)
	g.awaitStart(t)
	g.finish(h, nil)
}

func TestARegisteredBounceIsTakenWhenItsWorkEndsInEitherOrder(t *testing.T) {
	tests := []struct {
		name  string
		order []string
	}{
		{name: "the turn ends, then the detached work", order: []string{"turn", "detached"}},
		{name: "the detached work ends, then the turn", order: []string{"detached", "turn"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			h.watcher.detached(monitors(1))
			g := newGate()
			if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}

			// Act
			for i, edge := range tc.order {
				switch edge {
				case "turn":
					h.watcher.idle()
					h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
				case "detached":
					h.watcher.detached(sessionwatcher.LiveWorkSet{})
					h.q.OnFree(theWorkspace)
				}
				// Assert (after the first edge): still waiting.
				if i == 0 && g.runs.Load() != 0 {
					t.Fatalf("the bounce ran after %s ended while the other work was still in flight", edge)
				}
			}

			// Assert
			g.awaitStart(t)
			g.finish(h, nil)
			if err := <-g.done; err != nil {
				t.Fatalf("done = %v, want the bounce to finish cleanly", err)
			}
			if h.q.isDraining(theWorkspace) {
				t.Fatalf("the workspace is still draining after its bounce finished")
			}
		})
	}
}

func TestAQueuedPromptDoesNotBlockABounceAndGoesToTheNewShim(t *testing.T) {
	// Arrange: a prompt waits behind the running turn; the turn ends into a
	// registered bounce.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "queued", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert: the bounce started with the prompt still queued, not started on
	// the shim being stood down.
	g.awaitStart(t)
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v while the bounce ran, want nothing dispatched", started)
	}
	g.finish(h, nil)
	if started := h.sender.started(); len(started) != 1 || started[0] != "queued" {
		t.Fatalf("started = %v after the bounce, want the queued prompt delivered to the new shim", started)
	}
}

func TestADrainingWorkspaceDispatchesNothing(t *testing.T) {
	tests := []struct {
		name string
		act  func(t *testing.T, h *harness)
		want func(t *testing.T, h *harness)
	}{
		{
			name: "a submission is held for the new shim",
			act: func(t *testing.T, h *harness) {
				disposition, err := h.q.Submit(context.Background(), submission("during", "sent while draining"))
				if err != nil {
					t.Fatalf("Submit: %v", err)
				}
				if disposition.Delivered {
					t.Fatalf("disposition = %+v, want held", disposition)
				}
			},
			want: func(t *testing.T, h *harness) {
				held, err := h.db.HeldPrompts(context.Background(), theWorkspace)
				if err != nil {
					t.Fatal(err)
				}
				for _, prompt := range held {
					if prompt.Turn == "during" {
						if prompt.Hold == nil || *prompt.Hold != wsm.HoldBuildRefresh {
							t.Fatalf("hold = %+v, want build_refresh", prompt)
						}
						return
					}
				}
				t.Fatalf("held = %+v, want the submission held", held)
			},
		},
		{
			name: "a release waits for the bounce",
			act: func(t *testing.T, h *harness) {
				if err := h.q.Release(context.Background(), theWorkspace, "queued"); err != nil {
					t.Fatalf("Release = %v, want it accepted to wait", err)
				}
			},
			want: func(t *testing.T, h *harness) {
				if mark := h.db.hold("queued").SentNow; mark == nil || mark.WaitsFor != waitsForBounce {
					t.Fatalf("sent_now = %+v, want it waiting for the bounce", mark)
				}
			},
		},
		{
			name: "a lease change delivers nothing",
			act: func(t *testing.T, h *harness) {
				h.q.OnLeaseChanged(theWorkspace)
			},
			want: func(t *testing.T, h *harness) {},
		},
		{
			name: "a session act waits behind the bounce",
			act: func(t *testing.T, h *harness) {
				if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
					t.Fatalf("SubmitSessionAct: %v", err)
				}
			},
			want: func(t *testing.T, h *harness) {
				if got := h.sender.modelsSet(); len(got) != 0 {
					t.Fatalf("models = %v while draining, want the act queued", got)
				}
			},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: a queued prompt, and a bounce running (the workspace
			// drained) that the test holds open.
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			heldPrompt(t, h, "queued", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
			h.watcher.idle()
			g := newGate()
			if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			g.awaitStart(t)

			// Act
			tc.act(t, h)

			// Assert
			if started := h.sender.started(); len(started) != 0 {
				t.Fatalf("started = %v while draining, want nothing dispatched", started)
			}
			tc.want(t, h)
			g.finish(h, nil)
		})
	}
}

func TestTheDrainClosesTheRaceBetweenFreeAndBounce(t *testing.T) {
	// Arrange: the one interleaving the design makes impossible — a turn ends
	// into a registered bounce while a submission is in flight. The
	// submission's delivery blocks INSIDE StartTurn only if it was dispatched;
	// the test holds the bounce open and proves the submission never reached
	// the shim, whichever of the two took the delivery lock first.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	h.watcher.idle()
	ended := make(chan struct{})
	go func() {
		h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
		close(ended)
	}()
	<-ended
	g.awaitStart(t)

	// Act: the submission arrives while the bounce runs.
	disposition, err := h.q.Submit(context.Background(), submission("racer", "sent at the turn's end"))

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if disposition.Delivered || len(h.sender.started()) != 0 {
		t.Fatalf("the submission reached the shim being bounced: disposition %+v, started %v", disposition, h.sender.started())
	}
	g.finish(h, nil)
	if started := h.sender.started(); len(started) != 1 || started[0] != "racer" {
		t.Fatalf("started = %v, want the racer delivered to the new shim", started)
	}
}

func TestAFailedBounceResumesDispatchAndSaysSo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "queued", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.watcher.idle()
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)

	// Act
	g.finish(h, errors.New("the prelaunch failed"))

	// Assert
	if err := <-g.done; err == nil {
		t.Fatalf("done = nil, want the bounce's failure")
	}
	if started := h.sender.started(); len(started) != 1 || started[0] != "queued" {
		t.Fatalf("started = %v, want the held prompt delivered to the shim that still serves", started)
	}
	if !logged(h.log.Records(), "error", opBounce, "the bounce failed; dispatch resumes on what serves the workspace") {
		t.Fatalf("records = %+v, want the failure at ERROR", h.log.Records())
	}
}

func TestABounceDroppedUnrunResumesDispatchAtInfo(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "nothing is left to replace", err: fmt.Errorf("the workspace is closed: %w", bounce.ErrUnregistered)},
		{name: "a move carried it across", err: fmt.Errorf("moved: %w", bounce.ErrHandedAcross)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			heldPrompt(t, h, "queued", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
			h.watcher.idle()
			g := newGate()
			if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			g.awaitStart(t)

			// Act
			g.finish(h, tt.err)

			// Assert
			<-g.done
			if !logged(h.log.Records(), "info", opBounce, "the bounce ended unperformed; dispatch resumes on what serves the workspace") {
				t.Fatalf("records = %+v, want the unperformed end at INFO", h.log.Records())
			}
			if logged(h.log.Records(), "error", opBounce, "the bounce failed") {
				t.Fatalf("records = %+v, want no failure recorded", h.log.Records())
			}
		})
	}
}

// TestABounceThatLetsTheWorkspaceGoSaysSoOnceItNoLongerBounces pins the edge a
// stand-down the bounce deferred is retried on (Deps.BounceEnded): told once
// dispatch resumes, however the bounce ended, and only after Bouncing reads
// false, so the retried stand-down is not deferred again by the bounce itself.
func TestABounceThatLetsTheWorkspaceGoSaysSoOnceItNoLongerBounces(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "a bounce that finished", err: nil},
		{name: "a bounce that failed", err: errors.New("the replacement shim did not start")},
		{name: "a bounce dropped unrun", err: fmt.Errorf("the workspace is closed: %w", bounce.ErrUnregistered)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.watcher.idle()
			g := newGate()
			if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			g.awaitStart(t)

			// Act
			g.finish(h, tt.err)

			// Assert
			ends := h.bounceEnds.await(t, bounceStartBound)
			if len(ends) != 1 || ends[0].ws != theWorkspace || ends[0].stillBouncing {
				t.Fatalf("bounce ends = %+v, want one for the workspace, told once it no longer bounced", ends)
			}
		})
	}
}

// TestAKeepDrainingBounceTellsNoBounceEnd pins that a workspace a bounce keeps
// drained (its new owner's) raises no edge: nothing here may stand it down.
func TestAKeepDrainingBounceTellsNoBounceEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	req := g.request("handover_transfer", false)
	req.KeepDraining = true
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, req); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)

	// Act: finish joins the bounce's goroutine, which reports any end before
	// it returns.
	g.finish(h, nil)

	// Assert
	if ends := h.bounceEnds.reported(); len(ends) != 0 {
		t.Fatalf("bounce ends = %+v, want none for a workspace kept drained", ends)
	}
}

func TestAKeepDrainingBounceLeavesTheWorkspaceDrained(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	req := g.request("handover_transfer", false)
	req.KeepDraining = true
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, req); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)

	// Act
	g.finish(h, nil)
	disposition, err := h.q.Submit(context.Background(), submission("after", "sent after the transfer"))

	// Assert: the workspace stays drained, and a prompt sent to it here is
	// refused for its new owner rather than held for a shim this daemon never
	// starts (movedAway).
	if !errors.Is(err, bounce.ErrMovedAway) {
		t.Fatalf("Submit = (%+v, %v), want ErrMovedAway", disposition, err)
	}
	if !h.q.isDraining(theWorkspace) || disposition.Delivered {
		t.Fatalf("draining=%v disposition=%+v, want the workspace to stay drained and nothing delivered", h.q.isDraining(theWorkspace), disposition)
	}
	noHolds(t, h)
}

// TestEndingAKeptDrainResumesDispatch pins the handover reclaim's queue half:
// a workspace taken back after its transfer ran leaves draining, and a prompt
// sent then is delivered here rather than held behind a finished bounce.
func TestEndingAKeptDrainResumesDispatch(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	req := g.request("handover_transfer", false)
	req.KeepDraining = true
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, req); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)
	g.finish(h, nil)

	// Act
	h.q.EndKeptDrain(theWorkspace)
	disposition, err := h.q.Submit(context.Background(), submission("after", "sent after the reclaim"))

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if h.q.isDraining(theWorkspace) || !disposition.Delivered {
		t.Fatalf("draining=%v disposition=%+v, want dispatch resumed and the prompt delivered", h.q.isDraining(theWorkspace), disposition)
	}
}

func TestEndingAKeptDrainWithNoneStandingChangesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.q.EndKeptDrain(theWorkspace)
	disposition, err := h.q.Submit(context.Background(), submission("free", "sent with no drain"))

	// Assert
	if err != nil || !disposition.Delivered {
		t.Fatalf("Submit = (%+v, %v), want an ordinary delivery", disposition, err)
	}
}

func TestASecondRequestJoinsThePendingBounce(t *testing.T) {
	tests := []struct {
		name        string
		secondForce bool
		wantNow     bool
	}{
		{name: "an unforced second request joins the registered bounce", wantNow: false},
		{name: "a forced second request takes the registered bounce now", secondForce: true, wantNow: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			first, second := newGate(), newGate()
			if _, err := h.q.RequestBounce(context.Background(), theWorkspace, first.request("build_stale", false)); err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}

			// Act
			got, err := h.q.RequestBounce(context.Background(), theWorkspace, second.request("build_stale", tc.secondForce))

			// Assert
			if err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			if !got.AlreadyPending || got.Now != tc.wantNow {
				t.Fatalf("decision = %+v, want already pending, now=%v", got, tc.wantNow)
			}
			if tc.wantNow {
				// The NEWEST action runs, and both requesters are told.
				second.awaitStart(t)
				second.finish(h, nil)
				if first.runs.Load() != 0 {
					t.Fatalf("the superseded action ran")
				}
				if err := <-first.done; err != nil {
					t.Fatalf("first done = %v", err)
				}
			}
		})
	}
}

func TestARequestWhileDrainingJoinsTheRunningBounce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	first, second := newGate(), newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, first.request("build_stale", false)); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	first.awaitStart(t)

	// Act
	got, err := h.q.RequestBounce(context.Background(), theWorkspace, second.request("build_stale", false))

	// Assert
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	if !got.AlreadyPending || !got.Now {
		t.Fatalf("decision = %+v, want it to join the running bounce", got)
	}
	first.finish(h, nil)
	if second.runs.Load() != 0 {
		t.Fatalf("the joining request ran a second bounce")
	}
	if err := <-second.done; err != nil {
		t.Fatalf("second done = %v, want the running bounce's outcome", err)
	}
}

func TestAMalformedBounceRequestIsRefusedLoudly(t *testing.T) {
	tests := []struct {
		name string
		req  bounce.Request
	}{
		{name: "no reason", req: bounce.Request{Run: func(context.Context, ids.WorkspaceID) error { return nil }}},
		{name: "no action", req: bounce.Request{Reason: "build_stale"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.q.RequestBounce(context.Background(), theWorkspace, tc.req)

			// Assert
			if !errors.Is(err, ErrBounceMalformed) {
				t.Fatalf("RequestBounce = %v, want ErrBounceMalformed", err)
			}
			if !logged(h.log.Records(), "error", opBounce, "refused a malformed bounce request") {
				t.Fatalf("records = %+v, want the refusal at ERROR", h.log.Records())
			}
		})
	}
}

func TestOnFreeWithNoBounceRegisteredDispatchesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.q.OnFree(theWorkspace)

	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing", started)
	}
	if h.q.isDraining(theWorkspace) {
		t.Fatalf("a freeness edge with nothing registered drained the workspace")
	}
}

// ---- a departed shim resolves the work its registered bounce waited on ----

// departedUnasked is a shim that died on its own; departedOrdered is one this
// daemon ended itself.
var (
	departedUnasked = sessionwatcher.Departure{Ordered: false, Cause: sessionwatcher.DepartureLinkDead}
	departedOrdered = sessionwatcher.Departure{Ordered: true, Cause: sessionwatcher.DepartureClosed}
)

// relaunching is a gate's request marked as replacing the shim, which is what
// every rollout shim bounce asks.
func (g *gate) relaunching(reason string) bounce.Request {
	req := g.request(reason, false)
	req.ReplacesShim = true
	return req
}

// registerBehindWork registers req on a workspace whose shim has a turn and a
// monitor in flight, failing the test unless it was registered rather than
// started.
func registerBehindWork(t *testing.T, h *harness, req bounce.Request) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	h.watcher.detached(monitors(1))
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, req)
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	if decision.Now {
		t.Fatalf("decision = %+v, want the bounce registered behind the work", decision)
	}
}

// depart tells the queue the watcher's shim is gone and joins the decision.
func depart(h *harness, w *fakeWatcher, d sessionwatcher.Departure) {
	w.depart(d)
	h.q.OnDeparted(theWorkspace, w, d)
	h.q.departing.Wait()
}

// awaitDone answers the gate's Done, failing the test if it never came.
func (g *gate) awaitDone(t *testing.T) error {
	t.Helper()
	select {
	case err := <-g.done:
		return err
	case <-time.After(bounceStartBound):
		t.Fatalf("the bounce's requester was never told how it ended")
		return nil
	}
}

func TestADepartureDecidesTheRegisteredBounceAtOnce(t *testing.T) {
	tests := []struct {
		name string
		// relaunch marks the request as replacing the shim.
		relaunch bool
		// closed records the workspace as closed before the departure.
		closed bool
		// forgotten makes the workspace read answer not-found.
		forgotten bool
		departure sessionwatcher.Departure
		wantRun   bool
		wantMsg   string
	}{
		{
			name:      "a shim that died under a relaunch is relaunched now",
			relaunch:  true,
			departure: departedUnasked,
			wantRun:   true,
			wantMsg:   "the shim died with work recorded in flight; that work ended with it, so its registered bounce relaunches it now",
		},
		{
			name:      "a shim this daemon ended under a relaunch is unregistered",
			relaunch:  true,
			departure: departedOrdered,
			wantMsg:   "the shim departed under a registered bounce with nothing left to replace; unregistered it",
		},
		{
			name:      "a shim that died in a closed workspace is unregistered",
			relaunch:  true,
			closed:    true,
			departure: departedUnasked,
			wantMsg:   "the shim departed under a registered bounce with nothing left to replace; unregistered it",
		},
		{
			name:      "a shim that died in a forgotten workspace is unregistered",
			relaunch:  true,
			forgotten: true,
			departure: departedUnasked,
			wantMsg:   "the shim departed under a registered bounce with nothing left to replace; unregistered it",
		},
		{
			name:      "a transfer is taken whoever ended the shim",
			relaunch:  false,
			departure: departedOrdered,
			wantRun:   true,
			wantMsg:   "the shim departed; the work its registered bounce waited on ended with it, so the bounce is taken now",
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			g := newGate()
			req := g.request("build_stale", false)
			if tc.relaunch {
				req = g.relaunching("build_stale")
			}
			registerBehindWork(t, h, req)
			if tc.closed {
				h.db.workspaces[theWorkspace] = wsm.Workspace{ID: theWorkspace, Dir: "/tmp/ws-1", Finished: true}
			}
			if tc.forgotten {
				h.db.workspaceErr = wsm.ErrNotFound
			}

			// Act
			depart(h, h.watcher, tc.departure)

			// Assert
			if tc.wantRun {
				g.awaitStart(t)
				g.finish(h, nil)
				if err := g.awaitDone(t); err != nil {
					t.Fatalf("done = %v, want the bounce to finish cleanly", err)
				}
			} else {
				if err := g.awaitDone(t); !errors.Is(err, bounce.ErrUnregistered) {
					t.Fatalf("done = %v, want ErrUnregistered", err)
				}
				if runs := g.runs.Load(); runs != 0 {
					t.Fatalf("an unregistered bounce ran %d times", runs)
				}
			}
			if !logged(h.log.Records(), "info", opBounce, tc.wantMsg) {
				t.Fatalf("records = %+v, want %q", h.log.Records(), tc.wantMsg)
			}
		})
	}
}

func TestADepartureWhoseWorkspaceCannotBeReadFailsTheBounceLoudly(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	registerBehindWork(t, h, g.relaunching("build_stale"))
	h.db.workspaceErr = errors.New("the state client is gone")

	// Act
	depart(h, h.watcher, departedUnasked)

	// Assert
	err := g.awaitDone(t)
	if err == nil || errors.Is(err, bounce.ErrUnregistered) {
		t.Fatalf("done = %v, want the read failure", err)
	}
	if runs := g.runs.Load(); runs != 0 {
		t.Fatalf("the bounce ran %d times on a workspace that could not be read", runs)
	}
	const want = "the shim departed under a registered bounce and its workspace could not be read; the bounce is failed rather than left waiting"
	if !logged(h.log.Records(), "error", opBounce, want) {
		t.Fatalf("records = %+v, want %q at ERROR", h.log.Records(), want)
	}
}

func TestADepartureAfterANewerShimServesDoesNotBounceIt(t *testing.T) {
	tests := []struct {
		name     string
		relaunch bool
		// newerBusy leaves the newer shim with a turn in flight.
		newerBusy bool
		wantRun   bool
		wantDone  error
	}{
		{name: "a relaunch is unregistered: the newer shim runs the installed build", relaunch: true, wantDone: bounce.ErrUnregistered},
		{name: "a transfer waits on the newer shim's own work", relaunch: false, newerBusy: true},
		{name: "a transfer is taken when the newer shim is free", relaunch: false, wantRun: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the bounce registers behind the old shim's work, the old
			// shim dies, and a revival brings a newer one up before the
			// departure is decided.
			h := newHarness(t)
			g := newGate()
			req := g.request("handover_transfer", false)
			if tc.relaunch {
				req = g.relaunching("build_stale")
			}
			registerBehindWork(t, h, req)
			old := h.watcher
			newer := &fakeWatcher{}
			if tc.newerBusy {
				newer.detached(monitors(1))
			}
			h.watcher = newer

			// Act
			depart(h, old, departedUnasked)

			// Assert
			switch {
			case tc.wantRun:
				g.awaitStart(t)
				g.finish(h, nil)
			case tc.wantDone != nil:
				if err := g.awaitDone(t); !errors.Is(err, tc.wantDone) {
					t.Fatalf("done = %v, want %v", err, tc.wantDone)
				}
			default:
				h.q.mu.Lock()
				pending := h.q.states[theWorkspace].bounce
				h.q.mu.Unlock()
				if pending == nil || pending.draining {
					t.Fatalf("pending = %+v, want the bounce still registered behind the newer shim's work", pending)
				}
			}
			if !tc.wantRun && g.runs.Load() != 0 {
				t.Fatalf("the bounce ran over the newer shim")
			}
		})
	}
}

func TestALateDepartureOfAShimTheBounceDoesNotWaitOnJudgesTheCurrentShim(t *testing.T) {
	// Arrange: the bounce registers behind the CURRENT shim's work; an edge
	// then arrives for a shim that was replaced before the registration.
	h := newHarness(t)
	g := newGate()
	earlier := &fakeWatcher{}
	registerBehindWork(t, h, g.relaunching("build_stale"))

	// Act
	depart(h, earlier, departedUnasked)

	// Assert
	h.q.mu.Lock()
	pending := h.q.states[theWorkspace].bounce
	h.q.mu.Unlock()
	if pending == nil || pending.draining {
		t.Fatalf("pending = %+v, want the bounce still waiting on the current shim's work", pending)
	}
	if runs := g.runs.Load(); runs != 0 {
		t.Fatalf("a late edge for another shim ran the bounce %d times", runs)
	}
}

func TestADepartureAndAFreeEdgeTakeTheBounceOnce(t *testing.T) {
	// Arrange: the shim dies with its recorded work, and a freeness edge
	// races the departure for the same registered bounce.
	h := newHarness(t)
	g := newGate()
	registerBehindWork(t, h, g.relaunching("build_stale"))
	h.watcher.depart(departedUnasked)
	var edges sync.WaitGroup
	edges.Add(2)

	// Act
	go func() {
		defer edges.Done()
		h.q.OnDeparted(theWorkspace, h.watcher, departedUnasked)
		h.q.departing.Wait()
	}()
	go func() {
		defer edges.Done()
		h.q.OnFree(theWorkspace)
	}()
	edges.Wait()

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if runs := g.runs.Load(); runs != 1 {
		t.Fatalf("the bounce ran %d times, want exactly once", runs)
	}
}

func TestABounceAskedOfADepartedShimDoesNotWaitOnItsRecordedWork(t *testing.T) {
	// Arrange: the dead shim's watcher still records a turn and a monitor.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.watcher.detached(monitors(1))
	h.watcher.depart(departedUnasked)
	g := newGate()

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale"))

	// Assert
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	if !decision.Now || decision.Forced {
		t.Fatalf("decision = %+v, want an unforced bounce now: the recorded work ended with the shim", decision)
	}
	g.awaitStart(t)
	g.finish(h, nil)
}

func TestADepartureWithNoBounceRegisteredDecidesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	depart(h, h.watcher, departedUnasked)

	// Assert
	if !logged(h.log.Records(), "debug", opBounce, "the shim departed with no bounce registered") {
		t.Fatalf("records = %+v, want the no-op recorded", h.log.Records())
	}
	if h.q.isDraining(theWorkspace) {
		t.Fatalf("a departure with nothing registered drained the workspace")
	}
}

func TestADepartureAfterTheExitsDrainDecidesNothing(t *testing.T) {
	// Arrange: the exit has joined the queue's work; a watcher closed by the
	// exit then reports its shim departed.
	h := newHarness(t)
	g := newGate()
	registerBehindWork(t, h, g.relaunching("build_stale"))
	if !h.q.Drain(bounceStartBound) {
		t.Fatalf("Drain did not join the queue's work")
	}

	// Act
	depart(h, h.watcher, departedOrdered)

	// Assert
	if runs := g.runs.Load(); runs != 0 {
		t.Fatalf("a departure at the exit ran the bounce %d times", runs)
	}
	if !logged(h.log.Records(), "debug", opBounce, "the daemon is exiting; a shim departure at the exit decides nothing") {
		t.Fatalf("records = %+v, want the exit's no-op recorded", h.log.Records())
	}
}

// warnOrWorse answers the records at WARN or ERROR.
func warnOrWorse(records []dlog.Record) []dlog.Record {
	var loud []dlog.Record
	for _, r := range records {
		if r.Level == "warn" || r.Level == "error" {
			loud = append(loud, r)
		}
	}
	return loud
}

// THE EXIT'S DRAIN ENDS A BOUNCE IN FLIGHT. A bounce runs under the queue's
// own lifetime, which Drain ends with bounce.ErrExiting, so a relaunch waiting
// on a shim or a vendor start stops where it stands instead of holding the
// join past its bound (2026-12-14 22:32:18: a relaunch whose vendor start
// retried for five minutes held the exit's join past 2000 ms).
func TestTheExitsDrainEndsABounceInFlight(t *testing.T) {
	// Arrange: a free workspace's bounce runs until its context ends.
	h := newHarness(t)
	started := make(chan struct{}, 1)
	done := make(chan error, 1)
	var cause error
	_, err := h.q.RequestBounce(context.Background(), theWorkspace, bounce.Request{
		Reason: "build_stale",
		Run: func(ctx context.Context, _ ids.WorkspaceID) error {
			started <- struct{}{}
			<-ctx.Done()
			cause = context.Cause(ctx)
			return fmt.Errorf("relaunch: %w", cause)
		},
		Done: func(err error) { done <- err },
	})
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	select {
	case <-started:
	case <-time.After(bounceStartBound):
		t.Fatal("the bounce was not started")
	}

	// Act
	left := h.q.Drain(bounceStartBound)

	// Assert
	t.Run("the drain joins the bounce", func(t *testing.T) {
		if !left {
			t.Fatal("Drain = false, want the bounce ended by the exit and joined")
		}
	})
	t.Run("the bounce's context ends with the exit's cause", func(t *testing.T) {
		if !errors.Is(cause, bounce.ErrExiting) {
			t.Fatalf("cause = %v, want bounce.ErrExiting", cause)
		}
	})
	t.Run("its completion hears the exited outcome", func(t *testing.T) {
		if got := bounce.OutcomeOf(<-done); got != bounce.OutcomeExited {
			t.Fatalf("outcome = %d, want OutcomeExited", got)
		}
	})
	t.Run("the end is recorded as unperformed and nothing louder", func(t *testing.T) {
		if !logged(h.log.Records(), "info", opBounce, "the bounce ended unperformed; dispatch resumes on what serves the workspace") {
			t.Fatalf("records = %+v, want the unperformed end at INFO", h.log.Records())
		}
		if loud := warnOrWorse(h.log.Records()); len(loud) > 0 {
			t.Fatalf("records = %+v, want nothing at WARN or ERROR", loud)
		}
	})
}

// ---- a shim that died on its own is brought back ----

// dieAndRevive tells the queue its shim departed and joins every revival the
// departure started.
func dieAndRevive(h *harness, d sessionwatcher.Departure) {
	depart(h, h.watcher, d)
	h.waitRevivals()
}

// THE EXIT'S DRAIN ENDS A REVIVAL IN FLIGHT, and its prompts stay held: the
// revival runs under the queue's lifetime, whatever context started it.
func TestTheExitsDrainEndsARevivalInFlight(t *testing.T) {
	// Arrange: a shim that died on its own is being brought back, and the
	// bring-up runs until its context ends.
	h := newHarness(t)
	h.reviveUntilEnded = true
	h.reviveStarted = make(chan struct{}, 1)
	depart(h, h.watcher, departedUnasked)
	select {
	case <-h.reviveStarted:
	case <-time.After(bounceStartBound):
		t.Fatal("the revival was not started")
	}

	// Act
	left := h.q.Drain(bounceStartBound)

	// Assert
	t.Run("the drain joins the revival", func(t *testing.T) {
		if !left {
			t.Fatal("Drain = false, want the revival ended by the exit and joined")
		}
	})
	t.Run("the end is recorded as the exit's", func(t *testing.T) {
		if !logged(h.log.Records(), "info", opSubmit, "the daemon exited while the revival ran; its prompts stay held for the next daemon") {
			t.Fatalf("records = %+v, want the exit's end at INFO", h.log.Records())
		}
	})
	t.Run("nothing is recorded louder", func(t *testing.T) {
		if loud := warnOrWorse(h.log.Records()); len(loud) > 0 {
			t.Fatalf("records = %+v, want nothing at WARN or ERROR", loud)
		}
	})
}

func TestADeathWithNoBounceBringsTheSessionBack(t *testing.T) {
	tests := []struct {
		name string
		// arrange shapes the workspace before its shim departs.
		arrange   func(h *harness)
		departure sessionwatcher.Departure
		want      int
	}{
		{
			name:      "a shim that died on its own is brought back",
			arrange:   func(*harness) {},
			departure: departedUnasked,
			want:      1,
		},
		{
			name:      "a shim this daemon ended is not",
			arrange:   func(*harness) {},
			departure: departedOrdered,
		},
		{
			name: "a closed workspace's shim is not",
			arrange: func(h *harness) {
				h.db.workspaces[theWorkspace] = wsm.Workspace{ID: theWorkspace, Dir: "/tmp/ws-1", Finished: true}
			},
			departure: departedUnasked,
		},
		{
			name:      "a forgotten workspace's shim is not",
			arrange:   func(h *harness) { h.db.workspaceErr = wsm.ErrNotFound },
			departure: departedUnasked,
		},
		{
			name:      "a shim whose workspace directory is gone is not",
			arrange:   func(h *harness) { h.statErr = fs.ErrNotExist },
			departure: departedUnasked,
		},
		{
			name:      "a directory that cannot be stat-ed is never read as gone",
			arrange:   func(h *harness) { h.statErr = fs.ErrPermission },
			departure: departedUnasked,
			want:      1,
		},
		{
			name:      "an unreadable workspace's shim is not",
			arrange:   func(h *harness) { h.db.workspaceErr = errors.New("the state client is gone") },
			departure: departedUnasked,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)

			// Act
			dieAndRevive(h, tc.departure)

			// Assert
			if h.revivals != tc.want {
				t.Fatalf("revivals = %d, want %d", h.revivals, tc.want)
			}
		})
	}
}

func TestADeathWithNoBounceIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	dieAndRevive(h, departedUnasked)

	// Assert
	if !logged(h.log.Records(), "info", opRevive, "the shim died on its own; its session is brought back now") {
		t.Fatalf("records = %+v, want the INFO revival record", h.log.Records())
	}
}

// TestADeathsRevivalIsARelaunchForTheHeldSection pins the owner ruling of
// 2026-10-28: the prompts held while a shim that died is relaunched read
// "after reconnect", for exactly as long as the relaunch runs.
func TestADeathsRevivalIsARelaunchForTheHeldSection(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	dieAndRevive(h, departedUnasked)

	// Assert
	if got := h.holds.relaunchMarks(); len(got) != 2 || !got[0] || got[1] {
		t.Fatalf("relaunch marks = %v, want raised for the revival and lowered after it", got)
	}
}

func TestARevivalStatesItsStartsCause(t *testing.T) {
	tests := []struct {
		name  string
		cause revivalCause
		want  shimlife.StartCause
	}{
		{name: "a prompt's revival", cause: revivalLoad, want: shimlife.StartPrompt},
		{name: "a dead shim's relaunch", cause: revivalRelaunch, want: shimlife.StartRelaunch},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true

			// Act
			h.q.reviveInBackground(context.Background(), "ws-1", tt.cause, h.log.Global())
			h.waitRevivals()

			// Assert
			if len(h.reviveCauses) != 1 || h.reviveCauses[0] != tt.want {
				t.Fatalf("revival causes = %v, want [%s]", h.reviveCauses, tt.want)
			}
		})
	}
}

func TestAPromptsRevivalIsNoRelaunch(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true

	// Act
	h.q.reviveInBackground(context.Background(), "ws-1", revivalLoad, h.log.Global())
	h.waitRevivals()

	// Assert
	if got := h.holds.relaunchMarks(); len(got) != 0 {
		t.Fatalf("relaunch marks = %v, want none for a load", got)
	}
}

func TestADeathWhoseWorkspaceCannotBeReadIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.workspaceErr = errors.New("the state client is gone")

	// Act
	dieAndRevive(h, departedUnasked)

	// Assert
	if !logged(h.log.Records(), "error", opRevive, "the shim died and its workspace could not be read; its session is not brought back") {
		t.Fatalf("records = %+v, want the ERROR record", h.log.Records())
	}
}

func TestASecondDeathBeforeAnyTurnEndedIsLeftDown(t *testing.T) {
	// Arrange: the daemon already brought the session back once.
	h := newHarness(t)
	dieAndRevive(h, departedUnasked)

	// Act
	dieAndRevive(h, departedUnasked)

	// Assert
	if h.revivals != 1 {
		t.Fatalf("revivals = %d, want only the first", h.revivals)
	}
	if !logged(h.log.Records(), "warn", opRevive, "the shim died again before any turn ended since the daemon last brought it back; it is left down until the next prompt") {
		t.Fatalf("records = %+v, want the WARN naming the loop", h.log.Records())
	}
}

func TestADeathAfterATurnEndedIsBroughtBackAgain(t *testing.T) {
	// Arrange: brought back once, and a turn has ended since.
	h := newHarness(t)
	dieAndRevive(h, departedUnasked)
	running(t, h, "running-turn", "the running work")
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Act
	dieAndRevive(h, departedUnasked)

	// Assert
	if h.revivals != 2 {
		t.Fatalf("revivals = %d, want both deaths brought back", h.revivals)
	}
}

func TestAPromptSentWhileTheDeathsRevivalRunsIsHeldAndDeliveredOnce(t *testing.T) {
	// Arrange: the shim died on its own, and its revival is still bringing a
	// session up when the prompt arrives.
	h := newHarness(t)
	h.noSession = true
	entered := make(chan struct{})
	release := make(chan struct{})
	h.reviveHook = func() {
		close(entered)
		<-release
		h.noSession = false
	}
	depart(h, h.watcher, departedUnasked)
	<-entered

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "the prompt sent into the gap"))
	close(release)
	h.waitRevivals()

	// Assert
	if err != nil {
		t.Fatalf("Submit into the revival = %v, want it held, not refused", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("disposition = %+v, want the revival-pending hold", got)
	}
	if h.revivals != 1 || !slices.Equal(h.reviveCauses, []shimlife.StartCause{shimlife.StartRelaunch}) {
		t.Fatalf("revivals = %d with causes %v, want the death's one relaunch", h.revivals, h.reviveCauses)
	}
	if started := h.sender.started(); !slices.Equal(started, []ids.TurnID{"t1"}) {
		t.Fatalf("started = %v, want the prompt delivered once to the revived session", started)
	}
}

func TestTheNextPromptBringsBackAWorkspaceLeftDownByTheLoopGuard(t *testing.T) {
	// Arrange: brought back once, died again before any turn ended, left down.
	h := newHarness(t)
	dieAndRevive(h, departedUnasked)
	dieAndRevive(h, departedUnasked)
	h.noSession = true
	h.reviveHook = func() { h.noSession = false }

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "the next prompt"))
	h.waitRevivals()

	// Assert
	if err != nil {
		t.Fatalf("Submit = %v, want it held pending the revival", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("disposition = %+v, want the revival-pending hold", got)
	}
	if h.revivals != 2 || len(h.reviveCauses) != 2 || h.reviveCauses[1] != shimlife.StartPrompt {
		t.Fatalf("revivals = %d with causes %v, want the prompt's own revival second", h.revivals, h.reviveCauses)
	}
	if started := h.sender.started(); !slices.Equal(started, []ids.TurnID{"t1"}) {
		t.Fatalf("started = %v, want exactly the next prompt", started)
	}
}

// ---- a replacement and a move coalesce into two stages, never one ----

// moving is a gate's request marked as moving the workspace off this daemon,
// which is what a handover's transfer asks.
func (g *gate) moving(reason string) bounce.Request {
	req := g.request(reason, false)
	req.KeepDraining = true
	return req
}

// releaseStage lets a gate's action return with an outcome WITHOUT joining the
// queue's bounce goroutine, which a stage with another behind it keeps alive.
func (g *gate) releaseStage(err error) { g.release <- err }

// TestACoalescedReplacementAndMoveRunBoth pins the 2026-09-27 regression: a
// handover's transfer registered behind a busy workspace, the restart verb
// joined it, and the newest action won -- the restart ran, the transfer's
// requester was told it had finished, and the daemon exited without the
// transfer notice. Whichever arrives first, both stages run, the replacement
// first, and each requester is told its own stage's outcome.
func TestACoalescedReplacementAndMoveRunBoth(t *testing.T) {
	tests := []struct {
		name string
		// moveFirst registers the move before the replacement joins it.
		moveFirst bool
	}{
		{name: "a restart joining a registered transfer", moveFirst: true},
		{name: "a transfer joining a registered restart", moveFirst: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			restart, transfer := newGate(), newGate()
			first, second := transfer.moving("handover_transfer"), restart.relaunching("restart_verb")
			if !tc.moveFirst {
				first, second = restart.relaunching("restart_verb"), transfer.moving("handover_transfer")
			}
			registerBehindWork(t, h, first)
			second.Force = true

			// Act
			decision, err := h.q.RequestBounce(context.Background(), theWorkspace, second)

			// Assert
			if err != nil || !decision.Now || !decision.AlreadyPending {
				t.Fatalf("RequestBounce = (%+v, %v), want the forced request to take the joined bounce now", decision, err)
			}
			restart.awaitStart(t)
			if transfer.runs.Load() != 0 {
				t.Fatalf("the move ran before the replacement finished")
			}
			restart.releaseStage(nil)
			if err := restart.awaitDone(t); err != nil {
				t.Fatalf("restart done = %v, want its own stage's clean finish", err)
			}
			transfer.awaitStart(t)
			transfer.finish(h, nil)
			if err := transfer.awaitDone(t); err != nil {
				t.Fatalf("transfer done = %v, want its own stage's clean finish", err)
			}
			if !h.q.isDraining(theWorkspace) {
				t.Fatalf("the workspace left draining after its move; want it kept for its new owner")
			}
		})
	}
}

// TestAMoveAskedWhileAReplacementRunsIsQueuedBehindIt pins the running half
// of the same regression: a transfer that arrives while a restart is already
// running must not be told the restart's outcome in its place.
func TestAMoveAskedWhileAReplacementRunsIsQueuedBehindIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.relaunching("restart_verb")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	restart.awaitStart(t)

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, transfer.moving("handover_transfer"))

	// Assert
	if err != nil || !decision.Now || !decision.AlreadyPending {
		t.Fatalf("RequestBounce = (%+v, %v), want the move queued behind the running bounce", decision, err)
	}
	if !logged(h.log.Records(), "info", opBounce, "a bounce is already running for the workspace; the request's move runs after it") {
		t.Fatalf("records = %+v, want the queued move recorded", h.log.Records())
	}
	restart.releaseStage(nil)
	transfer.awaitStart(t)
	transfer.finish(h, nil)
	if err := transfer.awaitDone(t); err != nil {
		t.Fatalf("transfer done = %v, want the move's own clean finish", err)
	}
}

// TestAFailedReplacementStillRunsTheMove pins that a move is owed whatever
// became of the replacement ahead of it: the handover cannot finish while
// this daemon still serves the workspace.
func TestAFailedReplacementStillRunsTheMove(t *testing.T) {
	// Arrange
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	registerBehindWork(t, h, transfer.moving("handover_transfer"))
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.request("restart_verb", true)); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	restart.awaitStart(t)

	// Act
	restart.releaseStage(errors.New("the prelaunch failed"))

	// Assert
	if err := restart.awaitDone(t); err == nil {
		t.Fatalf("restart done = nil, want its own failure")
	}
	transfer.awaitStart(t)
	transfer.finish(h, nil)
	if err := transfer.awaitDone(t); err != nil {
		t.Fatalf("transfer done = %v, want the move's own clean finish", err)
	}
	if !logged(h.log.Records(), "error", opBounce, "a stage of the bounce failed; the workspace stays draining for the stage after it") {
		t.Fatalf("records = %+v, want the failed stage at ERROR", h.log.Records())
	}
}

// TestARequestAfterAKeptMoveIsUnregistered pins that a workspace moved off
// this daemon runs nothing more here, and its requester is told so rather
// than joining a bounce whose requesters were already told.
func TestARequestAfterAKeptMoveIsUnregistered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	transfer, restart := newGate(), newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, transfer.moving("handover_transfer")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	transfer.awaitStart(t)
	transfer.finish(h, nil)

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.relaunching("restart_verb"))

	// Assert
	if err != nil || decision.Now {
		t.Fatalf("RequestBounce = (%+v, %v), want nothing started", decision, err)
	}
	if err := restart.awaitDone(t); !errors.Is(err, bounce.ErrUnregistered) {
		t.Fatalf("restart done = %v, want ErrUnregistered", err)
	}
	if restart.runs.Load() != 0 {
		t.Fatalf("a request ran on a workspace this daemon had moved away")
	}
}

// TestADepartureDropsTheReplacementButTakesTheMove pins the departure edge on
// a two-stage bounce: the shim this daemon ended itself needs no replacement,
// but the workspace still has to leave.
func TestADepartureDropsTheReplacementButTakesTheMove(t *testing.T) {
	// Arrange
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	registerBehindWork(t, h, transfer.moving("handover_transfer"))
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.relaunching("restart_verb")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	depart(h, h.watcher, departedOrdered)

	// Assert
	if err := restart.awaitDone(t); !errors.Is(err, bounce.ErrUnregistered) {
		t.Fatalf("restart done = %v, want ErrUnregistered", err)
	}
	transfer.awaitStart(t)
	transfer.finish(h, nil)
	if err := transfer.awaitDone(t); err != nil {
		t.Fatalf("transfer done = %v, want the move's own clean finish", err)
	}
	if restart.runs.Load() != 0 {
		t.Fatalf("the unregistered replacement ran")
	}
	if !logged(h.log.Records(), "info", opBounce, "the shim departed under a registered bounce; its move is taken now without the replacement") {
		t.Fatalf("records = %+v, want the move taken without the replacement", h.log.Records())
	}
}

// quietMoving is a move that waits only for the delivery lock: a handover's
// transfer.
func (g *gate) quietMoving(reason string) bounce.Request {
	req := g.moving(reason)
	req.WaitFor = bounce.GateDispatchQuiet
	return req
}

// busy puts a turn and a monitor in flight on the workspace's shim.
func busy(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	h.watcher.detached(monitors(1))
}

// startQuietMove asks for a dispatch-quiet move and waits for its action to
// start.
func startQuietMove(t *testing.T, h *harness, transfer *gate) {
	t.Helper()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, transfer.quietMoving("handover_transfer")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	transfer.awaitStart(t)
}

// A HANDOVER NEVER WAITS ON WORK (owner ruling, 2026-09-27): a dispatch-quiet
// move is decided at once under the delivery lock, over a turn and detached
// work in flight, and it ends none of them.
func TestADispatchQuietMoveRunsAtOnceOverWorkInFlight(t *testing.T) {
	// Arrange
	h := newHarness(t)
	busy(t, h)
	transfer := newGate()

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, transfer.quietMoving("handover_transfer"))

	// Assert
	if err != nil || !decision.Now || decision.Forced || !decision.TurnInFlight || decision.DetachedWork != 1 {
		t.Fatalf("RequestBounce = (%+v, %v), want the move started now, unforced, over the turn and the monitor", decision, err)
	}
	transfer.awaitStart(t)
	if kills := h.sender.killed(); len(kills) != 0 {
		t.Fatalf("KillTurn was sent for %v, want nothing interrupted by a move", kills)
	}
	transfer.finish(h, nil)
}

func TestADispatchQuietMoveOvertakesAReplacementRegisteredBehindWork(t *testing.T) {
	// Arrange: a stale-build replacement waits for the workspace's freeness.
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	registerBehindWork(t, h, restart.relaunching("build_stale"))

	// Act
	startQuietMove(t, h, transfer)

	// Assert: the move runs without it, and the seal hands it to the move.
	if restart.runs.Load() != 0 {
		t.Fatalf("the overtaken replacement ran on the daemon the workspace is leaving")
	}
	_, carried, err := h.q.SealMove(context.Background(), theWorkspace)
	if err != nil || len(carried) != 1 || carried[0].Reason != "build_stale" {
		t.Fatalf("SealMove = (%+v, %v), want the overtaken replacement carried", carried, err)
	}
	transfer.finish(h, nil)
}

// Ruling 2 (owner, 2026-09-27): a forced restart racing a transfer that is
// already running is not folded into the transfer; it runs on the successor.
func TestAReplacementJoiningARunningQuietMoveIsCarriedAcross(t *testing.T) {
	// Arrange
	h := newHarness(t)
	busy(t, h)
	restart, transfer := newGate(), newGate()
	startQuietMove(t, h, transfer)

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.request("restart_verb", true))

	// Assert
	if err != nil || !decision.AlreadyPending {
		t.Fatalf("RequestBounce = (%+v, %v), want the restart to join the running move", decision, err)
	}
	_, carried, err := h.q.SealMove(context.Background(), theWorkspace)
	if err != nil || len(carried) != 1 || carried[0].Reason != "restart_verb" || !carried[0].Force {
		t.Fatalf("SealMove = (%+v, %v), want the forced restart carried across", carried, err)
	}
	transfer.finish(h, nil)
	if err := transfer.awaitDone(t); err != nil {
		t.Fatalf("transfer done = %v, want its own clean finish", err)
	}
	select {
	case got := <-restart.done:
		t.Fatalf("the restart's requester was told %v, want nothing until the next daemon runs it", got)
	default:
	}
	if restart.runs.Load() != 0 {
		t.Fatalf("the carried restart ran on the daemon the workspace left")
	}
}

func TestARequestAfterTheMoveSealedIsRefusedAsMovedAway(t *testing.T) {
	// Arrange
	h := newHarness(t)
	busy(t, h)
	restart, transfer := newGate(), newGate()
	startQuietMove(t, h, transfer)
	if _, _, err := h.q.SealMove(context.Background(), theWorkspace); err != nil {
		t.Fatalf("SealMove: %v", err)
	}

	// Act
	_, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.request("restart_verb", true))

	// Assert
	if !errors.Is(err, bounce.ErrMovedAway) {
		t.Fatalf("RequestBounce after the seal = %v, want ErrMovedAway", err)
	}
	transfer.finish(h, nil)
}

func TestAReplacementAskingForTheDispatchQuietGateIsMalformed(t *testing.T) {
	// Arrange
	h := newHarness(t)
	restart := newGate()
	req := restart.relaunching("restart_verb")
	req.WaitFor = bounce.GateDispatchQuiet

	// Act
	_, err := h.q.RequestBounce(context.Background(), theWorkspace, req)

	// Assert
	if !errors.Is(err, ErrBounceMalformed) {
		t.Fatalf("RequestBounce = %v, want ErrBounceMalformed", err)
	}
}

func TestAMoveThatFailsBeforeSealingLeavesItsReplacementRegisteredHere(t *testing.T) {
	// Arrange: the move overtook a replacement and then failed unsealed.
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	registerBehindWork(t, h, restart.relaunching("build_stale"))
	startQuietMove(t, h, transfer)
	transfer.finish(h, errors.New("the quiesce failed"))

	// Act: the workspace's work ends.
	h.watcher.idle()
	h.watcher.detached(monitors(0))
	h.q.OnFree(theWorkspace)

	// Assert: the replacement runs here, at the freeness it waited for.
	restart.awaitStart(t)
	restart.finish(h, nil)
	if err := restart.awaitDone(t); err != nil {
		t.Fatalf("restart done = %v, want its own clean finish here", err)
	}
}

func TestAMoveThatFinishesWithoutSealingFailsItsCarriedReplacementLoudly(t *testing.T) {
	// Arrange
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	registerBehindWork(t, h, restart.relaunching("build_stale"))
	startQuietMove(t, h, transfer)

	// Act: the move finishes and never sealed what it carried.
	transfer.finish(h, nil)

	// Assert
	if err := restart.awaitDone(t); !errors.Is(err, errMoveNeverSealed) {
		t.Fatalf("restart done = %v, want errMoveNeverSealed", err)
	}
	if !logged(h.log.Records(), "error", opBounce, "the move finished without sealing the replacements it carried; they were not handed to the next daemon") {
		t.Fatalf("records = %+v, want the broken carry at ERROR", h.log.Records())
	}
}

// errDeferredRun is what a replacement's run answers when the shim refused its
// unforced stand-down as live (rollout.ErrStandDownLive wraps the same
// sentinel).
var errDeferredRun = fmt.Errorf("rollout: the shim refused the unforced stand-down because work is live in it: %w", bounce.ErrDeferred)

// startFreeReplacement asks for a stale-build replacement on a FREE workspace
// and waits for its run to start.
func startFreeReplacement(t *testing.T, h *harness, g *gate) {
	t.Helper()
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale"))
	if err != nil || !decision.Now {
		t.Fatalf("RequestBounce = (%+v, %v), want the free workspace bounced now", decision, err)
	}
	g.awaitStart(t)
}

// registeredReplacement answers the workspace's registered replacement stage,
// nil when none stands.
func registeredReplacement(h *harness) *bounceStage {
	state := h.q.state(theWorkspace)
	h.q.mu.Lock()
	defer h.q.mu.Unlock()
	pending := state.bounce
	if pending == nil {
		return nil
	}
	return pending.replace
}

// AN UNFORCED SHIM REPLACEMENT NEVER ENDS LIVE WORK (2026-10-01,
// footer-activity-updates): the vendor started a turn on its own the instant
// the last subagent concluded, the shim refused the stand-down as live, and
// the bounce must be re-registered behind that turn rather than ended.
func TestADeferredReplacementIsRegisteredAgainBehindTheWork(t *testing.T) {
	// Arrange: the workspace fell free and its replacement started; the vendor
	// then started a turn of its own.
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)
	running(t, h, "vendor-turn", "the subagent's completion notification")

	// Act
	g.finish(h, errDeferredRun)

	// Assert
	stage := registeredReplacement(h)
	if stage == nil || stage.started || stage.req.Reason != "build_stale" {
		t.Fatalf("replacement = %+v, want the build_stale replacement registered again, unstarted", stage)
	}
	if h.q.isDraining(theWorkspace) {
		t.Fatalf("the workspace is still draining after its replacement was deferred")
	}
	if g.runs.Load() != 1 {
		t.Fatalf("the replacement ran %d times, want once: the turn still runs", g.runs.Load())
	}
	if !logged(h.log.Records(), "info", opBounce, "the shim refused to stand down over live work; the bounce is re-registered behind that work and dispatch resumes on the shim that keeps serving") {
		t.Fatalf("records = %+v, want the deferral at INFO", h.log.Records())
	}
}

func TestADeferredReplacementsRequesterIsNotToldTheDeferral(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)
	running(t, h, "vendor-turn", "the subagent's completion notification")

	// Act
	g.finish(h, errDeferredRun)

	// Assert
	select {
	case err := <-g.done:
		t.Fatalf("done = %v, want the requester kept for the rerun's outcome", err)
	default:
	}
}

func TestADeferredReplacementRunsAtTheNextFreenessAndTellsItsRequesterOnce(t *testing.T) {
	// Arrange: a deferred replacement behind the vendor's own turn.
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)
	running(t, h, "vendor-turn", "the subagent's completion notification")
	g.finish(h, errDeferredRun)

	// Act: the vendor's turn ends.
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "vendor-turn", wsm.CloseCompleted)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v, want the rerun's clean finish", err)
	}
	select {
	case err := <-g.done:
		t.Fatalf("done told a second time (%v), want once", err)
	default:
	}
	if registeredReplacement(h) != nil {
		t.Fatalf("a replacement is still registered after the rerun finished")
	}
}

func TestADeferredReplacementResumesDispatchOnTheShimThatKeepsServing(t *testing.T) {
	// Arrange: a prompt is queued, the workspace falls free into the bounce,
	// and a detached item comes alive before the stand-down.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "queued", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.watcher.idle()
	g := newGate()
	startFreeReplacement(t, h, g)
	h.watcher.detached(monitors(1))

	// Act
	g.finish(h, errDeferredRun)

	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "queued" {
		t.Fatalf("started = %v, want the held prompt delivered to the shim that keeps serving", started)
	}
}

// A freeness edge that arrived while the run was deciding found the workspace
// draining and decided nothing; the deferral is what takes it.
func TestADeferredReplacementIsTakenAtOnceWhenItsWorkEndedWhileItRan(t *testing.T) {
	// Arrange: the vendor's turn starts and ends inside the run.
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)
	running(t, h, "vendor-turn", "the subagent's completion notification")
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "vendor-turn", wsm.CloseCompleted)

	// Act
	g.releaseStage(errDeferredRun)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v, want the rerun's clean finish", err)
	}
}

// A shim that says live while the watcher reads it free must not spin the
// bounce: with no edge since the run started, the deferral waits for one.
func TestADeferredReplacementWithNoEdgeSinceItsRunIsNotRetakenAtOnce(t *testing.T) {
	// Arrange: the watcher reads the workspace free throughout.
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)

	// Act
	g.finish(h, errDeferredRun)

	// Assert
	if g.runs.Load() != 1 {
		t.Fatalf("the replacement ran %d times, want it left registered for the next edge", g.runs.Load())
	}
	if stage := registeredReplacement(h); stage == nil || stage.started {
		t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
	}
}

// THE RUN'S OWN RESTART HOLD IS NOT AN EDGE (2026-10-14 15:24-15:36,
// cpu-orphaned-test-processes): the replacement releases its restart hold as
// it gives the bounce back, that release is a lease change, and taking it as a
// freeness edge retook the bounce 2ms later, about five times a second for as
// long as the shim's background shell ran.
func TestADeferredReplacementIsNotRetakenOnALeaseChangeDuringItsRun(t *testing.T) {
	// Arrange: the watcher reads the workspace free throughout, and the run's
	// own hold release lands while it drains. A spare outcome lets a wrong
	// rerun finish rather than hang the test.
	h := newHarness(t)
	g := newGate()
	g.release = make(chan error, 2)
	startFreeReplacement(t, h, g)
	h.q.OnLeaseChanged(theWorkspace)

	// Act
	g.release <- errDeferredRun
	g.release <- errDeferredRun
	h.q.bouncing.Wait()

	// Assert
	if got := g.runs.Load(); got != 1 {
		t.Fatalf("the replacement ran %d times, want once: a lease change never ends live work", got)
	}
	if stage := registeredReplacement(h); stage == nil || stage.started {
		t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
	}
}

func TestABounceDeferredBehindALeaseIsRetakenAtOnceWhenTheLeaseChangedWhileItRan(t *testing.T) {
	// Arrange: the merge releases its lease while the run is deciding.
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)
	h.q.OnLeaseChanged(theWorkspace)

	// Act
	g.releaseStage(bounce.ErrDeferredBehindLease)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v, want the rerun's clean finish", err)
	}
}

func TestADeferralBehindALeaseIsRecordedAsTheLeaseNotLiveWork(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)

	// Act
	g.finish(h, bounce.ErrDeferredBehindLease)

	// Assert
	if !logged(h.log.Records(), "info", opBounce, "another holder's lease holds the workspace; the bounce is re-registered behind it and dispatch resumes on the shim that keeps serving") {
		t.Fatalf("records = %+v, want the lease deferral at INFO", h.log.Records())
	}
}

func TestADeferralRecordsTheWatchersOwnReadingBesideTheRefusal(t *testing.T) {
	// Arrange: the watcher reads the workspace free while the shim refuses.
	h := newHarness(t)
	g := newGate()
	startFreeReplacement(t, h, g)

	// Act
	g.finish(h, errDeferredRun)

	// Assert
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
		Operation: opBounce,
		Message:   "the shim refused to stand down over live work; the bounce is re-registered behind that work and dispatch resumes on the shim that keeps serving",
	})
	if !ok {
		t.Fatalf("records = %+v, want the deferral recorded", h.log.Records())
	}
	if r.Context["watcher_free"] != true || r.Context["watcher_detached_work"] != 0 || r.Context["watcher_turn_in_flight"] != false {
		t.Fatalf("context = %+v, want the watcher's free reading recorded", r.Context)
	}
}

// liveStatementRun is a replacement run's live refusal carrying the shim's
// statement, as rollout.StandDownLiveError carries it: a deferral
// (errDeferredRun) the queue matches structurally.
type liveStatementRun struct{ live *conversationv1.SessionLive }

func (e liveStatementRun) Error() string {
	return "rollout: relaunch: stand down: " + errDeferredRun.Error()
}
func (e liveStatementRun) Unwrap() error                            { return errDeferredRun }
func (e liveStatementRun) RefusedLive() *conversationv1.SessionLive { return e.live }

// refusedOverTurn is the 2026-12-01 refusal: the shim names a turn in flight
// the watcher no longer holds.
func refusedOverTurn(turn string) liveStatementRun {
	return liveStatementRun{live: &conversationv1.SessionLive{TurnInFlight: &conversationv1.TurnId{Value: turn}}}
}

// refuseFreeReplacement starts a stale-build replacement on a workspace the
// watcher reads free and finishes its run with REFUSAL. A spare refusal is
// queued, so a wrong rerun is refused again rather than hanging the test.
func refuseFreeReplacement(t *testing.T, h *harness, g *gate, refusal error) {
	t.Helper()
	g.release = make(chan error, 2)
	startFreeReplacement(t, h, g)
	g.finish(h, refusal)
	g.release <- refusal
}

// takeSpare takes back the spare refusal refuseFreeReplacement queued, failing
// the test when a rerun already spent it.
func takeSpare(t *testing.T, g *gate) {
	t.Helper()
	select {
	case <-g.release:
	default:
		t.Fatalf("the spare refusal was spent: the replacement ran again before the shim stated a change")
	}
}

// A SHIM'S LIVE REFUSAL HOLDS THE BOUNCE UNTIL THE SHIM STATES A CHANGE.
// Regression, 2026-12-01 (cee-triage-skill): the shim refused over a turn the
// watcher had closed, and every later edge -- the cold park's lease change,
// the killed replacement's departure -- read the watcher free and took the
// bounce again, about every 170ms for over ten minutes.
func TestAReplacementRefusedAsLiveIsNotRetakenOnTheWatchersReading(t *testing.T) {
	tests := []struct {
		name string
		edge func(h *harness)
	}{
		{name: "a lease change after the run", edge: func(h *harness) { h.q.OnLeaseChanged(theWorkspace) }},
		{name: "a freeness edge", edge: func(h *harness) { h.q.OnFree(theWorkspace) }},
		{name: "a departure of a shim the bounce does not wait on", edge: func(h *harness) {
			depart(h, &fakeWatcher{}, sessionwatcher.Departure{Cause: sessionwatcher.DepartureLinkDead})
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			g := newGate()
			refuseFreeReplacement(t, h, g, refusedOverTurn("6cd940bda1eb40af"))

			// Act
			tc.edge(h)
			h.q.bouncing.Wait()

			// Assert
			if got := g.runs.Load(); got != 1 {
				t.Fatalf("the replacement ran %d times, want once: the shim still states its turn", got)
			}
			if stage := registeredReplacement(h); stage == nil || stage.started {
				t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
			}
		})
	}
}

func TestALiveRefusalIsHandedToTheWatcher(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	refusal := refusedOverTurn("6cd940bda1eb40af")

	// Act
	refuseFreeReplacement(t, h, g, refusal)

	// Assert
	if got := h.watcher.refusals(); len(got) != 1 || got[0] != refusal.live {
		t.Fatalf("refusals handed over = %v, want the shim's statement once", got)
	}
}

func TestARefusalWithNoStatementHandsTheWatcherNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()

	// Act
	refuseFreeReplacement(t, h, g, errDeferredRun)

	// Assert
	if got := h.watcher.refusals(); len(got) != 0 {
		t.Fatalf("refusals handed over = %v, want none", got)
	}
}

func TestARegisteredBounceWaitingOnTheShimsStatedTurnRecordsIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	refuseFreeReplacement(t, h, g, refusedOverTurn("6cd940bda1eb40af"))

	// Act
	h.q.OnFree(theWorkspace)

	// Assert
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
		Operation: opBounce, Message: "a registered bounce is still waiting on the workspace's work",
	})
	if !ok || r.Context["turn_in_flight"] != true {
		t.Fatalf("record = %+v (found %v), want the wait recorded with the shim's turn in flight", r.Context, ok)
	}
}

func TestADeferralRecordsTheShimsStatementBesideTheWatchersReading(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()

	// Act
	refuseFreeReplacement(t, h, g, refusedOverTurn("6cd940bda1eb40af"))

	// Assert
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
		Operation: opBounce,
		Message:   "the shim refused to stand down over live work; the bounce is re-registered behind that work and dispatch resumes on the shim that keeps serving",
	})
	if !ok || r.Context["watcher_free"] != true || r.Context["shim_turn_in_flight"] != "6cd940bda1eb40af" {
		t.Fatalf("context = %+v (found %v), want the watcher's free reading beside the shim's turn", r.Context, ok)
	}
}

func TestAReplacementRefusedAsLiveRunsOnceTheShimStatesTheChange(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	refuseFreeReplacement(t, h, g, refusedOverTurn("6cd940bda1eb40af"))
	takeSpare(t, g)

	// Act: the shim states the turn's end, which clears its statement and
	// raises the watcher's freeness edge.
	h.watcher.clearShimLive()
	h.q.OnFree(theWorkspace)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v, want the rerun's clean finish", err)
	}
}

// THE 2026-12-01 SPIN, END TO END: refusals in a row, each followed by the
// lease edges that re-took the bounce, run the replacement exactly once per
// change the shim states.
func TestRepeatedLiveRefusalsRunOncePerShimStatedChange(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	refusal := refusedOverTurn("6cd940bda1eb40af")
	refuseFreeReplacement(t, h, g, refusal)
	takeSpare(t, g)

	for change := 1; change <= 3; change++ {
		// Act: the cold park's lease edges, then the shim's stated change.
		h.q.OnLeaseChanged(theWorkspace)
		h.q.OnLeaseChanged(theWorkspace)
		h.q.bouncing.Wait()
		ranBeforeChange := g.runs.Load()
		h.watcher.clearShimLive()
		h.q.OnFree(theWorkspace)
		g.awaitStart(t)
		g.finish(h, refusal)

		// Assert
		if ranBeforeChange != int32(change) {
			t.Fatalf("before change %d the replacement ran %d times, want %d: a lease edge took it", change, ranBeforeChange, change)
		}
		if got := g.runs.Load(); got != int32(change+1) {
			t.Fatalf("after change %d the replacement ran %d times, want %d", change, got, change+1)
		}
	}
}

func TestADeferredReplacementWithADispatchQuietMoveBehindItIsCarriedAcross(t *testing.T) {
	// Arrange: a transfer is asked while the replacement runs, and the vendor
	// starts a turn of its own.
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	startFreeReplacement(t, h, restart)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, transfer.quietMoving("handover_transfer")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	running(t, h, "vendor-turn", "the subagent's completion notification")

	// Act
	restart.releaseStage(errDeferredRun)

	// Assert: the move runs now, and its seal carries the replacement.
	transfer.awaitStart(t)
	_, carried, err := h.q.SealMove(context.Background(), theWorkspace)
	if err != nil || len(carried) != 1 || carried[0].Reason != "build_stale" {
		t.Fatalf("SealMove = (%+v, %v), want the deferred replacement carried", carried, err)
	}
	transfer.finish(h, nil)
	if restart.runs.Load() != 1 {
		t.Fatalf("the replacement ran %d times here, want only its deferred run", restart.runs.Load())
	}
}

// A SHIM KNOWN TO HOLD NO SESSION NEVER HOLDS A BOUNCE (2026-10-02: a
// relaunched shim whose vendor start failed got a pure-attach watcher that
// could never state freeness, and every later unforced bounce waited forever).
func TestAnUnforcedBounceOfAShimKnownToHoldNoSessionRunsAtOnce(t *testing.T) {
	// Arrange: the watcher has no facts and never will; the shim is known
	// to hold no session.
	h := newHarness(t)
	h.watcher.mu.Lock()
	h.watcher.factsPending = true
	h.watcher.mu.Unlock()
	h.sessionAbsent = true
	g := newGate()

	// Act
	got, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false))

	// Assert
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	if !got.Now {
		t.Fatalf("decision = %+v, want the bounce run at once", got)
	}
	g.awaitStart(t)
	g.finish(h, nil)
}

func TestAnUnforcedBounceOfAStartedSessionWithATurnStillWaits(t *testing.T) {
	// Arrange: a running turn on a started session.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	g := newGate()

	// Act
	got, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false))

	// Assert
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	if got.Now || g.runs.Load() != 0 {
		t.Fatalf("decision = %+v, runs = %d: want the bounce registered behind the turn", got, g.runs.Load())
	}
}

// A LEASE CHANGE TAKES A DEFERRED BOUNCE: a stale-build bounce a merge's lease
// gave back unperformed reruns once the merge releases the lease, the edge it
// was waiting on (rollout shimBounce).
func TestABounceDeferredBehindALeaseRunsAgainWhenTheLeaseChanges(t *testing.T) {
	// Arrange: the bounce runs at once and gives itself back deferred.
	h := newHarness(t)
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.request("build_stale", false)); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)
	g.finish(h, bounce.ErrDeferred)

	// Act
	h.q.OnLeaseChanged(theWorkspace)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := <-g.done; err != nil {
		t.Fatalf("done = %v, want the rerun to finish cleanly", err)
	}
	if got := g.runs.Load(); got != 2 {
		t.Fatalf("the bounce ran %d times, want twice: deferred, then taken at the lease change", got)
	}
}

// fullRestartSlots gives the harness's queue a one-slot restart pool that
// another workspace already holds, and answers that holder's release and a
// channel told each time a handed slot was taken or given back.
func fullRestartSlots(h *harness) (*startslots.Pool, startslots.Release, chan struct{}) {
	pool := startslots.New(1)
	release, _ := pool.TryAcquire("ws-other")
	h.q.deps.RestartSlots = pool
	handled := make(chan struct{}, 4)
	h.q.onSlotHandled = func() { handled <- struct{}{} }
	return pool, release, handled
}

func TestAShimReplacementWaitsInLineToRestart(t *testing.T) {
	tests := []struct {
		name   string
		assert func(t *testing.T, h *harness, g *gate, decision bounce.Decision)
	}{
		{name: "is not started now", assert: func(t *testing.T, _ *harness, _ *gate, decision bounce.Decision) {
			if decision.Now {
				t.Fatalf("decision = %+v, want the replacement in line", decision)
			}
		}},
		{name: "leaves the workspace undrained, serving on its shim", assert: func(t *testing.T, h *harness, _ *gate, _ bounce.Decision) {
			if h.q.isDraining(theWorkspace) {
				t.Fatal("the workspace drained while its replacement waited in line")
			}
		}},
		{name: "runs nothing", assert: func(t *testing.T, _ *harness, g *gate, _ bounce.Decision) {
			if g.runs.Load() != 0 {
				t.Fatalf("the replacement ran %d times while in line", g.runs.Load())
			}
		}},
		{name: "says it waits in line", assert: func(t *testing.T, h *harness, _ *gate, _ bounce.Decision) {
			if !logged(h.log.Records(), "info", opBounce, "the shim replacement waits in line for a restart slot; the workspace keeps serving on its shim until its turn") {
				t.Fatalf("records = %+v, want the wait in line", h.log.Records())
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: every restart slot is held.
			h := newHarness(t)
			fullRestartSlots(h)
			g := newGate()

			// Act.
			decision, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale"))

			// Assert.
			if err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			tt.assert(t, h, g, decision)
		})
	}
}

func TestAShimReplacementInLineRunsWhenItsTurnComes(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	_, release, handled := fullRestartSlots(h)
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act.
	release()
	<-handled

	// Assert.
	g.awaitStart(t)
	g.finish(h, nil)
}

func TestARunningShimReplacementHoldsItsRestartSlot(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	pool := startslots.New(1)
	h.q.deps.RestartSlots = pool
	g := newGate()

	// Act.
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)

	// Assert.
	if !pool.Holds(theWorkspace) {
		t.Fatal("the running replacement holds no restart slot")
	}
	g.finish(h, nil)
}

func TestAShimReplacementGivesBackItsRestartSlotWhenItsStageEnds(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "finished", err: nil},
		{name: "failed", err: errors.New("the prelaunch failed")},
		{name: "deferred", err: bounce.ErrDeferred},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			pool := startslots.New(1)
			h.q.deps.RestartSlots = pool
			g := newGate()
			if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			g.awaitStart(t)

			// Act.
			g.finish(h, tt.err)

			// Assert.
			if pool.Holds(theWorkspace) {
				t.Fatal("the replacement kept its restart slot after its stage ended")
			}
		})
	}
}

func TestAShimReplacementWhoseTurnComesWhileBusyGivesTheSlotBack(t *testing.T) {
	// Arrange: in line, then the workspace starts a turn before its turn comes.
	h := newHarness(t)
	pool, release, handled := fullRestartSlots(h)
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	running(t, h, "running-turn", "the running work")

	// Act.
	release()
	<-handled

	// Assert.
	if pool.Holds(theWorkspace) || g.runs.Load() != 0 {
		t.Fatalf("holds=%v runs=%d, want the slot given back and nothing run while the workspace is busy",
			pool.Holds(theWorkspace), g.runs.Load())
	}
}

func TestAMoveTakesNoRestartSlot(t *testing.T) {
	// Arrange: every restart slot is held.
	h := newHarness(t)
	fullRestartSlots(h)
	g := newGate()

	// Act.
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, g.moving("handover"))

	// Assert.
	if err != nil || !decision.Now {
		t.Fatalf("RequestBounce = %+v, %v; want the move started at once", decision, err)
	}
	g.awaitStart(t)
	g.releaseStage(nil)
	h.q.bouncing.Wait()
}

func TestAShimReplacementWhoseShimDiedIsTakenWithoutWaitingInLine(t *testing.T) {
	// Arrange: every restart slot is held, and the replacement waits on work.
	h := newHarness(t)
	fullRestartSlots(h)
	g := newGate()
	registerBehindWork(t, h, g.relaunching("build_stale"))

	// Act.
	depart(h, h.watcher, departedUnasked)

	// Assert.
	g.awaitStart(t)
	g.finish(h, nil)
}

// mergeWaitingReplacement is a stale-build replacement that waits behind a
// merge's lease (bounce.Request.WaitsBehindMerge), as rollout asks for one.
func (g *gate) mergeWaitingReplacement() bounce.Request {
	req := g.relaunching("build_stale")
	req.WaitsBehindMerge = true
	return req
}

// heldMergeBrief holds the merge's own repair brief behind the running turn.
func heldMergeBrief(t *testing.T, h *harness, turn string) {
	t.Helper()
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	brief := submission(idsTurn(turn), "repair the conflicts")
	brief.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR
	if _, err := h.q.Submit(context.Background(), brief); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
}

// A BOUNCE AND A MERGE NEVER WAIT ON EACH OTHER (2026-11-14, doom queue
// stalled 8.5 hours): a stale-build bounce was taken at the end of the turn
// the merge's own brief was held behind, its run deferred behind the merge's
// lease, and the drain's end delivered nothing under that lease -- the merge
// waited on its brief and the bounce on the merge. Before the fix this test's
// brief was never started.
func TestATurnEndUnderAMergesLeaseDeliversTheMergesBriefAndLeavesTheBounceRegistered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	running(t, h, "running-turn", "the running work")
	heldMergeBrief(t, h, "t-brief")
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.mergeWaitingReplacement()); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if started := h.sender.started(); !slices.Contains(started, ids.TurnID("t-brief")) {
		t.Fatalf("started = %v, want the merge's brief delivered at the turn's end", started)
	}
	if g.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
		t.Fatalf("runs = %d, draining = %v, want the bounce never taken under the merge's lease", g.runs.Load(), h.q.isDraining(theWorkspace))
	}
	if stage := registeredReplacement(h); stage == nil || stage.started {
		t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
	}
	if !logged(h.log.Records(), "info", opBounce, "a merge's lease holds the workspace; the bounce stays registered, the workspace is not drained, and the lease's release takes it") {
		t.Fatalf("records = %+v, want the held bounce recorded at INFO", h.log.Records())
	}
}

// A HANDOVER NEVER WAITS BEHIND A MERGE (2026-11-15, 0.444.10's rollout
// never settled): a handover's transfer joined a replacement held behind a
// merge's lease on a free workspace, and the whole bounce stayed held while
// the handover kept the merge suspended under that lease.
func TestAQuietMoveBesideAReplacementHeldBehindAMergeRunsAndCarriesIt(t *testing.T) {
	// Arrange: a free workspace whose replacement is held behind a merge.
	h := newHarness(t)
	restart, transfer := newGate(), newGate()
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, restart.mergeWaitingReplacement()); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, transfer.quietMoving("handover_transfer"))

	// Assert: the move runs now, carrying the replacement it overtook.
	if err != nil || !decision.Now {
		t.Fatalf("RequestBounce = (%+v, %v), want the move started at once", decision, err)
	}
	transfer.awaitStart(t)
	_, carried, err := h.q.SealMove(context.Background(), theWorkspace)
	if err != nil || len(carried) != 1 || carried[0].Reason != "build_stale" {
		t.Fatalf("SealMove = (%+v, %v), want the held replacement carried", carried, err)
	}
	transfer.finish(h, nil)
	if restart.runs.Load() != 0 {
		t.Fatalf("the carried replacement ran on the daemon the workspace left")
	}
	if !logged(h.log.Records(), "info", opBounce, "a merge's lease holds the workspace; the dispatch-quiet move runs now and carries the replacement waiting behind the merge to the daemon it moves to") {
		t.Fatalf("records = %+v, want the overtaking move recorded at INFO", h.log.Records())
	}
}

func TestABounceHeldBehindAMergesLeaseIsTakenWhenTheLeaseIsReleased(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.mergeWaitingReplacement()); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	h.clearLease()
	h.q.OnLeaseChanged(theWorkspace)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v, want the bounce's clean finish", err)
	}
}

func TestRequestBounceOnAFreeWorkspaceDecidesByTheMergesLease(t *testing.T) {
	tests := []struct {
		name string
		// leased stands a lease held by holder.
		leased  bool
		holder  wsm.LeaseHolder
		waits   bool
		force   bool
		wantNow bool
	}{
		{name: "a merge-waiting replacement under a merge's lease is registered", leased: true, holder: wsm.HolderMerge, waits: true, wantNow: false},
		{name: "a merge-waiting replacement with no lease runs now", waits: true, wantNow: true},
		{name: "a merge-waiting replacement under another holder's lease runs now", leased: true, holder: wsm.HolderDrain, waits: true, wantNow: true},
		{name: "a replacement that does not wait behind a merge runs now", leased: true, holder: wsm.HolderMerge, wantNow: true},
		{name: "a forced replacement runs now", leased: true, holder: wsm.HolderMerge, waits: true, force: true, wantNow: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			g := newGate()
			if tc.leased {
				h.lease(tc.holder, wsm.PolicyHold)
			}
			req := g.relaunching("build_stale")
			req.WaitsBehindMerge, req.Force = tc.waits, tc.force

			// Act
			decision, err := h.q.RequestBounce(context.Background(), theWorkspace, req)

			// Assert
			if err != nil {
				t.Fatalf("RequestBounce: %v", err)
			}
			if decision.Now != tc.wantNow {
				t.Fatalf("decision = %+v, want now = %v", decision, tc.wantNow)
			}
			if tc.wantNow {
				g.awaitStart(t)
				g.finish(h, nil)
			} else if g.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
				t.Fatalf("runs = %d, draining = %v, want nothing taken", g.runs.Load(), h.q.isDraining(theWorkspace))
			}
		})
	}
}

func TestABounceWhoseLeaseCannotBeReadStaysRegisteredAndIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.mergeWaitingReplacement()); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	h.db.mu.Lock()
	h.db.leaseErr = errors.New("the store is gone")
	h.db.mu.Unlock()

	// Act
	h.watcher.idle()
	h.q.OnFree(theWorkspace)

	// Assert
	if g.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
		t.Fatalf("runs = %d, draining = %v, want nothing taken on an unread lease", g.runs.Load(), h.q.isDraining(theWorkspace))
	}
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
		Level: "error", Operation: opBounce,
		Message: "could not read the occupancy lease before taking a bounce that waits behind a merge; it stays registered for the next edge",
	})
	if !ok || r.Context["cause"] != "the store is gone" || r.Context["reason"] != "build_stale" {
		t.Fatalf("records = %+v, want the unread lease at ERROR with its cause and reason", h.log.Records())
	}
	if stage := registeredReplacement(h); stage == nil || stage.started {
		t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
	}
}

// A drain that ends under a merge's holding lease still runs the pop, which
// delivers only what the lease exempts: the merge's own brief goes, and the
// user's prompt waits for the lease's release.
func TestADrainEndingUnderAMergesLeaseDeliversOnlyTheMergesOwnBrief(t *testing.T) {
	// Arrange: the bounce started before the merge's lease was taken, and
	// gives itself back behind it.
	h := newHarness(t)
	g := newGate()
	running(t, h, "running-turn", "the running work")
	heldMergeBrief(t, h, "t-brief")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	if _, err := h.q.Submit(context.Background(), submission("t-user", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	g.awaitStart(t)
	h.lease(wsm.HolderMerge, wsm.PolicyHold)

	// Act
	g.finish(h, bounce.ErrDeferredBehindLease)

	// Assert
	started := h.sender.started()
	if !slices.Contains(started, ids.TurnID("t-brief")) || slices.Contains(started, ids.TurnID("t-user")) {
		t.Fatalf("started = %v, want the merge's brief and not the user's prompt", started)
	}
}

// drainedUnderAMerge starts a free replacement, holds a user prompt behind
// its drain, and then stands a merge's lease over the workspace. With BRIEF,
// the merge's own brief is submitted while the drain still runs: exempt from
// the merge's lease, it is held by the drain's stamp alone.
func drainedUnderAMerge(t *testing.T, h *harness, g *gate, brief bool) {
	t.Helper()
	startFreeReplacement(t, h, g)
	if _, err := h.q.Submit(context.Background(), submission("t-user", "hello")); err != nil {
		t.Fatalf("Submit the user's prompt: %v", err)
	}
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
	if !brief {
		return
	}
	sub := submission("t-brief", "repair the tests")
	sub.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR
	got, err := h.q.Submit(context.Background(), sub)
	if err != nil {
		t.Fatalf("Submit the merge's brief: %v", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldBuildRefresh {
		t.Fatalf("the brief's disposition = %+v, want it held by the drain", got)
	}
}

// THE 2026-10-26 22:17 DEADLOCK (governor-atomicfile-replace): the merge's
// brief, stamped by a stale-build bounce's drain WHILE THAT DRAIN RAN, stayed
// on the stamp once the drain ended under the merge's lease, so the merge
// waited for its brief and the brief for the merge. However the replacement
// ends, the drain's end unstamps what the lease exempts and delivers it; the
// user's prompt keeps the drain's stamp for the lease's release.
func TestADrainEndingUnderAMergeLeaseDeliversTheBriefItStampedWhileItRan(t *testing.T) {
	tests := []struct {
		name string
		// outcome is how the replacement's run ends.
		outcome error
	}{
		{name: "a replacement deferred behind the merge's lease", outcome: bounce.ErrDeferredBehindLease},
		{name: "a replacement that finished under the merge's lease", outcome: nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			g := newGate()
			drainedUnderAMerge(t, h, g, true)

			// Act
			g.finish(h, tc.outcome)

			// Assert
			if started := h.sender.started(); len(started) != 1 || started[0] != "t-brief" {
				t.Fatalf("started = %v, want the merge's own brief delivered", started)
			}
			if user := h.db.hold("t-user"); user.Hold == nil || *user.Hold != wsm.HoldBuildRefresh {
				t.Fatalf("the user's hold = %v, want the drain's stamp kept for the lease's release", user.Hold)
			}
		})
	}
}

func TestADrainEndingUnderAMergeLeaseWithNoBriefOfItsOwnDeliversNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	drainedUnderAMerge(t, h, g, false)

	// Act
	g.finish(h, bounce.ErrDeferredBehindLease)

	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing delivered under the merge's lease", started)
	}
	if user := h.db.hold("t-user"); user.Hold == nil || *user.Hold != wsm.HoldBuildRefresh {
		t.Fatalf("the user's hold = %v, want the drain's stamp kept for the lease's release", user.Hold)
	}
	if !logged(h.log.Records(), "debug", opBounce, "a holding lease still stands; its release delivers what the drain held that it does not exempt") {
		t.Fatalf("records = %+v, want the standing lease recorded", h.log.Records())
	}
}

// A BOUNCE AND A STAND-DOWN NEVER BOTH ACT ON ONE FREE WORKSPACE (2026-11-16
// 13:42:27, merge-view-one-source): a stale-build bounce taken at a turn's end
// under the idle sweep's hibernation lease could not take its restart hold,
// and failed. Under that lease the bounce now stays registered.
func TestATurnEndUnderAStandDownsLeaseLeavesTheBounceRegistered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	h.lease(wsm.HolderHibernate, wsm.PolicyHold)

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if g.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
		t.Fatalf("runs = %d, draining = %v, want the bounce never taken under the stand-down's lease", g.runs.Load(), h.q.isDraining(theWorkspace))
	}
	if stage := registeredReplacement(h); stage == nil || stage.started {
		t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
	}
	if !logged(h.log.Records(), "info", opBounce, "a stand-down's lease holds the workspace; the bounce stays registered, the workspace is not drained, and the lease's release takes it") {
		t.Fatalf("records = %+v, want the held bounce recorded at INFO", h.log.Records())
	}
}

// A BOUNCE AND A FINISH NEVER BOTH ACT ON ONE FREE WORKSPACE (2026-12-14
// 22:27:28, landed-record-gone-compaction): a stale-build bounce taken at a
// turn's end beside a standing finish relaunched the shim in the worktree the
// finish was removing. Under the finish's lease the bounce stays registered.
func TestATurnEndUnderAFinishsLeaseLeavesTheBounceRegistered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	h.lease(wsm.HolderFinish, wsm.PolicyRefuse)

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if g.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
		t.Fatalf("runs = %d, draining = %v, want the bounce never taken under the finish's lease", g.runs.Load(), h.q.isDraining(theWorkspace))
	}
	if stage := registeredReplacement(h); stage == nil || stage.started {
		t.Fatalf("replacement = %+v, want it registered, unstarted", stage)
	}
	if !logged(h.log.Records(), "info", opBounce, "a finish's lease holds the workspace; the bounce stays registered, the workspace is not drained, and the finish's record drops it or its refusal's release takes it") {
		t.Fatalf("records = %+v, want the held bounce recorded at INFO", h.log.Records())
	}
}

func TestABounceHeldBehindAStandDownsLeaseIsTakenWhenTheLeaseIsReleased(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	h.lease(wsm.HolderHibernate, wsm.PolicyHold)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	h.clearLease()
	h.q.OnLeaseChanged(theWorkspace)

	// Assert
	g.awaitStart(t)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v, want the bounce's clean finish", err)
	}
}

func TestABounceWhoseLeaseCannotBeReadForAStandDownStaysRegisteredAndIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	h.db.mu.Lock()
	h.db.leaseErr = errors.New("the store is gone")
	h.db.mu.Unlock()

	// Act
	h.watcher.idle()
	h.q.OnFree(theWorkspace)

	// Assert
	if g.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
		t.Fatalf("runs = %d, draining = %v, want nothing taken on an unread lease", g.runs.Load(), h.q.isDraining(theWorkspace))
	}
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
		Level: "error", Operation: opBounce,
		Message: "could not read the occupancy lease before taking a bounce; it stays registered for the next edge",
	})
	if !ok || r.Context["cause"] != "the store is gone" || r.Context["reason"] != "build_stale" {
		t.Fatalf("records = %+v, want the unread lease at ERROR with its cause and reason", h.log.Records())
	}
}

func TestBouncingAnswersWhetherABounceDrainsTheWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	before := h.q.Bouncing(theWorkspace)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.relaunching("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)

	// Act
	during := h.q.Bouncing(theWorkspace)
	g.finish(h, nil)
	if err := g.awaitDone(t); err != nil {
		t.Fatalf("done = %v", err)
	}

	// Assert
	if before || !during {
		t.Fatalf("Bouncing = (before %v, during %v), want (false, true)", before, during)
	}
}

// moveOff takes the workspace off this daemon as a handover does: a
// dispatch-quiet move over work in flight, sealed (SealMove), and, when KEPT,
// finished so its drain is kept for the new owner. A move left sealed has its
// transfer finished at the test's end.
func moveOff(t *testing.T, h *harness, kept bool) {
	t.Helper()
	busy(t, h)
	transfer := newGate()
	startQuietMove(t, h, transfer)
	if _, _, err := h.q.SealMove(context.Background(), theWorkspace); err != nil {
		t.Fatalf("SealMove: %v", err)
	}
	if kept {
		transfer.finish(h, nil)
		return
	}
	t.Cleanup(func() { transfer.finish(h, nil) })
}

func TestMovedAwayIsASealedMoveOrAKeptDrain(t *testing.T) {
	tests := []struct {
		name    string
		pending *pendingBounce
		want    bool
	}{
		{name: "no bounce stands", pending: nil, want: false},
		{name: "a bounce drains, neither sealed nor kept", pending: &pendingBounce{draining: true}, want: false},
		{name: "a move has sealed what it carries", pending: &pendingBounce{draining: true, sealed: true}, want: true},
		{name: "a finished move keeps the drain", pending: &pendingBounce{draining: true, kept: true}, want: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.q.state(theWorkspace).bounce = tc.pending

			// Act
			got := h.q.movedAway(theWorkspace)

			// Assert
			if got != tc.want {
				t.Fatalf("movedAway = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestMovedAwayIsFalseForAWorkspaceNeverSeen(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	got := h.q.movedAway(theWorkspace)

	// Assert
	if got {
		t.Fatal("movedAway = true for a workspace the queue never saw, want false")
	}
}

// TestEndingAKeptDrainTakesIntakeAgain pins that a workspace taken back
// (EndKeptDrain) is this daemon's again: a session act sent then is run here,
// not refused as moved away.
func TestEndingAKeptDrainTakesIntakeAgain(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.moving("handover_transfer")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)
	g.finish(h, nil)

	// Act
	h.q.EndKeptDrain(theWorkspace)
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus", Turn: "t-model"})

	// Assert
	if err != nil {
		t.Fatalf("SubmitSessionAct after the reclaim = %v, want it run", err)
	}
	if h.q.movedAway(theWorkspace) {
		t.Fatal("movedAway = true after the reclaim, want false")
	}
}

// ---- a replacement that carries the session's work ----

// carrying is a gate's request marked as a shim replacement that hands the
// session's running work to the fresh shim.
func (g *gate) carrying(reason string) bounce.Request {
	req := g.relaunching(reason)
	req.CarriesWork = true
	return req
}

// startCarryingReplacement asks for a carrying replacement while a turn and a
// monitor run, and waits for its run to start.
func startCarryingReplacement(t *testing.T, h *harness, g *gate) bounce.Decision {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	h.watcher.detached(monitors(1))
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, g.carrying("build_stale"))
	if err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)
	return decision
}

func TestACarryingReplacementStartsOverRunningWorkWithoutForcingIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := newGate()

	// Act
	decision := startCarryingReplacement(t, h, g)

	// Assert
	g.finish(h, nil)
	if !decision.Now || decision.Forced || !decision.TurnInFlight || decision.DetachedWork != 1 {
		t.Fatalf("decision = %+v, want it started now, unforced, naming the turn and the monitor", decision)
	}
	if !logged(h.log.Records(), "info", opBounce, "bouncing now over the work in flight, which the fresh shim takes over") {
		t.Fatalf("records = %+v, want the carry said", h.log.Records())
	}
}

func TestAForcedCarryingReplacementStillReadsForced(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	g := newGate()
	req := g.carrying("build_stale")
	req.Force = true

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, req)

	// Assert
	if err != nil || !decision.Now || !decision.Forced {
		t.Fatalf("RequestBounce = (%+v, %v), want it forced over the turn", decision, err)
	}
	g.awaitStart(t)
	g.finish(h, nil)
}

func TestACarriedTurnIsNotOvertakenByAPromptHeldThroughTheSwap(t *testing.T) {
	// Arrange: a prompt waits behind the running turn.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "queued", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	g := newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, g.carrying("build_stale")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	g.awaitStart(t)

	// Act: the replacement finishes with the turn still running.
	g.finish(h, nil)

	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want the prompt still held behind the carried turn", started)
	}
}

func TestWhatADeferredCarryWaitsFor(t *testing.T) {
	tests := []struct {
		name     string
		outcome  error
		wantRuns int32
	}{
		{name: "work that cannot be carried is waited out", outcome: errDeferredRun, wantRuns: 1},
		{name: "a session mid-exchange is carried at the next edge", outcome: fmt.Errorf("rollout: %w", bounce.ErrCarryBusy), wantRuns: 2},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the carry was deferred with a turn and a monitor running.
			h := newHarness(t)
			g := newGate()
			startCarryingReplacement(t, h, g)
			g.finish(h, tc.outcome)

			// Act: the turn ends; the monitor still runs.
			h.watcher.idle()
			h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

			// Assert
			if tc.wantRuns == 2 {
				g.awaitStart(t)
				g.finish(h, nil)
			}
			if got := g.runs.Load(); got != tc.wantRuns {
				t.Fatalf("the replacement ran %d times, want %d", got, tc.wantRuns)
			}
		})
	}
}

func TestANewerRequestCarriesAgainAfterWorkCouldNotBeCarried(t *testing.T) {
	// Arrange: one build's carry was refused for good.
	h := newHarness(t)
	first := newGate()
	startCarryingReplacement(t, h, first)
	first.finish(h, errDeferredRun)
	second := newGate()

	// Act: a later deploy asks with its own build.
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, second.carrying("build_stale"))

	// Assert
	if err != nil || !decision.Now {
		t.Fatalf("RequestBounce = (%+v, %v), want the newer replacement started over the work", decision, err)
	}
	second.awaitStart(t)
	second.finish(h, nil)
}

func TestACarryingReplacementBesideAMoveWaitsForFreeness(t *testing.T) {
	// Arrange: a move that waits for freeness is registered behind a turn.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	move, replacement := newGate(), newGate()
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, move.moving("handover_transfer")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	decision, err := h.q.RequestBounce(context.Background(), theWorkspace, replacement.carrying("build_stale"))

	// Assert
	if err != nil || decision.Now || replacement.runs.Load() != 0 {
		t.Fatalf("RequestBounce = (%+v, %v) with %d runs, want both left registered", decision, err, replacement.runs.Load())
	}
}

func TestAMoveJoiningACarryWaitsForTheCarriedWork(t *testing.T) {
	// Arrange: a freeness-gated move joins while the carry runs.
	h := newHarness(t)
	replacement, move := newGate(), newGate()
	startCarryingReplacement(t, h, replacement)
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, move.moving("handover_transfer")); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}

	// Act
	replacement.finish(h, nil)

	// Assert
	if move.runs.Load() != 0 || h.q.isDraining(theWorkspace) {
		t.Fatalf("the move ran %d times (draining %v), want it registered behind the carried work", move.runs.Load(), h.q.isDraining(theWorkspace))
	}
	h.watcher.idle()
	h.watcher.detached(sessionwatcher.LiveWorkSet{})
	h.q.OnFree(theWorkspace)
	move.awaitStart(t)
	move.finish(h, nil)
}

// A FORCED REPLACEMENT CARRIES NOTHING, even one that could have: the move
// behind it has no carried work to wait for.
func TestAMoveBehindAForcedCarryingReplacementRunsRightBehindIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	replacement, move := newGate(), newGate()
	registerBehindWork(t, h, move.moving("handover_transfer"))
	forced := replacement.carrying("build_stale")
	forced.Force = true
	if _, err := h.q.RequestBounce(context.Background(), theWorkspace, forced); err != nil {
		t.Fatalf("RequestBounce: %v", err)
	}
	replacement.awaitStart(t)

	// Act
	replacement.releaseStage(nil)

	// Assert
	move.awaitStart(t)
	move.finish(h, nil)
}

func TestACarryingReplacementDeferredBehindAShimCallStartsAtItsSettle(t *testing.T) {
	// Arrange: a turn runs and a shim call stands on it.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	g := newGate()
	d := h.q.lockDelivery(theWorkspace)
	h.q.mu.Lock()
	d.state.bounce = &pendingBounce{replace: newStage(g.carrying("build_stale")), waitsOn: h.watcher}
	h.q.mu.Unlock()

	// Act
	started := h.q.decideBounceLocked(d, h.log.Global())
	d.unlock()

	// Assert
	if !started {
		t.Fatal("the bounce was not started over the work it carries")
	}
	g.awaitStart(t)
	g.finish(h, nil)
}
