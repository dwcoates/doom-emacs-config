package sessionwatcher

import (
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
)

// The shim's statement of live work (shimlive.go): a live refusal of a
// stand-down holds the workspace busy until the shim itself states a change.
// These pin each rule, and the 2026-12-01 regression (cee-triage-skill): a
// refusal over a turn this watcher had closed was read free at every later
// edge, and the bounce spun.

// disagreementMessage is the ERROR the two ledgers' split is recorded with.
const disagreementMessage = "the shim and this daemon disagree about the turn in flight; the shim's statement holds"

// liveOverTurn is a refusal naming TURN in flight, and nothing else.
func liveOverTurn(turn string) *conversationv1.SessionLive {
	return &conversationv1.SessionLive{TurnInFlight: &conversationv1.TurnId{Value: turn}, VendorActivity: activityIdle()}
}

// liveOverWork is a refusal naming no turn and live detached work.
func liveOverWork(handles ...string) *conversationv1.SessionLive {
	live := &conversationv1.SessionLive{VendorActivity: activityIdle()}
	for _, handle := range handles {
		live.LiveWork = append(live.LiveWork, workID(handle))
	}
	return live
}

// reannouncedOver is the shim's re-announcement with its vendor idle, naming
// TURN in flight ("" for none) and no live work.
func reannouncedOver(turn string) *conversationv1.SessionStarted {
	started := activityStarted(activityIdle())
	if turn != "" {
		started.TurnInFlight = &conversationv1.TurnId{Value: turn}
	}
	return started
}

// disagreements counts the ERROR records of the two ledgers' split.
func (h *harness) disagreements() int {
	return len(dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: "error", Message: disagreementMessage}))
}

// freeHarness is a watcher whose own reading is free: facts in, nothing in
// flight, the vendor idle, every freeness edge so far drained.
func freeHarness(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t, Session{Started: activityStarted(activityIdle())})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.drainFrees()
	return h
}

func TestALiveRefusalHoldsAWatcherThatReadsFreeBusy(t *testing.T) {
	tests := []struct {
		name string
		live *conversationv1.SessionLive
		// wantTurn is the turn the statement names, "" for none.
		wantTurn string
	}{
		{name: "a refusal naming a turn", live: liveOverTurn("turn-9"), wantTurn: "turn-9"},
		{name: "a refusal naming live work alone", live: liveOverWork("w-1")},
		{name: "a refusal naming only a busy vendor", live: &conversationv1.SessionLive{VendorActivity: activityBusy()}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := freeHarness(t)

			// Act
			h.w.OnStandDownRefusedLive(tc.live)

			// Assert
			if h.w.Free() {
				t.Fatal("Free() = true while the shim's refusal stands")
			}
			stated, ok := h.w.ShimLive()
			if !ok || ids.Optional(stated.Turn) != tc.wantTurn {
				t.Fatalf("ShimLive = (%+v, %v), want the statement naming %q", stated, ok, tc.wantTurn)
			}
			h.noFree(t)
		})
	}
}

func TestALiveRefusalIsRecordedAtInfoWithBothReadings(t *testing.T) {
	// Arrange
	h := freeHarness(t)

	// Act
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))

	// Assert
	r := h.recordContext(t, "info", "daemon.sessionwatcher.shim_live")
	if r["shim_turn_in_flight"] != "turn-9" || r["turn_in_flight"] != "" || r["vendor_busy"] != false {
		t.Fatalf("context = %+v, want the shim's turn beside the watcher's empty reading", r)
	}
}

func TestTheNamedTurnsEndClearsTheStatementAndIsAFreenessEdge(t *testing.T) {
	tests := []struct {
		name string
		// closeFirst ends turn-1 on the watcher before the refusal names it:
		// the 2026-12-01 shape, the shim's terminal arriving after.
		closeFirst bool
	}{
		{name: "a turn the watcher still holds"},
		{name: "a turn the watcher already closed", closeFirst: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()
			if tc.closeFirst {
				h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-end-1", "turn-1"))
			}
			h.w.OnStandDownRefusedLive(liveOverTurn("turn-1"))
			h.drainFrees()

			// Act
			h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-end-2", "turn-1"))

			// Assert
			if _, ok := h.w.ShimLive(); ok || !h.w.Free() {
				t.Fatalf("statement standing = %v, Free() = %v; want it cleared and the workspace free", ok, h.w.Free())
			}
			h.freeToldNow(t)
		})
	}
}

func TestAnotherTurnsEndKeepsTheStatement(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))

	// Act
	h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-end-1", "turn-1"))

	// Assert
	if _, ok := h.w.ShimLive(); !ok || h.w.Free() {
		t.Fatalf("statement standing = %v, Free() = %v; want it kept over turn-1's end", ok, h.w.Free())
	}
}

func TestAReannouncementAfterARefusal(t *testing.T) {
	tests := []struct {
		name     string
		turn     string
		wantHeld bool
	}{
		{name: "naming the same turn keeps the statement", turn: "turn-9", wantHeld: true},
		{name: "with nothing in flight and an idle vendor clears it", turn: "", wantHeld: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := freeHarness(t)
			h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))

			// Act
			h.reannounce(t, reannouncedOver(tc.turn))

			// Assert
			if _, held := h.w.ShimLive(); held != tc.wantHeld || h.w.Free() == tc.wantHeld {
				t.Fatalf("statement standing = %v, Free() = %v; want standing %v", held, h.w.Free(), tc.wantHeld)
			}
		})
	}
}

func TestAReannouncementClearingTheStatementIsAFreenessEdge(t *testing.T) {
	// Arrange
	h := freeHarness(t)
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))

	// Act
	h.reannounce(t, reannouncedOver(""))

	// Assert
	h.freeToldNow(t)
}

func TestARefusalOverLiveWorkAloneClearsWhenTheShimStatesItIdle(t *testing.T) {
	tests := []struct {
		name     string
		vendor   *conversationv1.SessionVendorActivity
		wantHeld bool
	}{
		{name: "an empty level with the vendor idle clears it", vendor: activityIdle(), wantHeld: false},
		{name: "an empty level with the vendor busy keeps it", vendor: activityBusy(), wantHeld: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := freeHarness(t)
			h.pushLevel(t, "w-1")
			h.w.OnStandDownRefusedLive(liveOverWork("w-1"))
			h.pushActivity(t, tc.vendor)

			// Act
			h.pushLevel(t)

			// Assert
			if _, held := h.w.ShimLive(); held != tc.wantHeld {
				t.Fatalf("statement standing = %v, want %v", held, tc.wantHeld)
			}
		})
	}
}

func TestARefusalOverLiveWorkAloneClearingIsAFreenessEdge(t *testing.T) {
	// Arrange
	h := freeHarness(t)
	h.pushLevel(t, "w-1")
	h.w.OnStandDownRefusedLive(liveOverWork("w-1"))
	h.drainFrees()

	// Act
	h.pushLevel(t)

	// Assert
	h.freeToldNow(t)
}

func TestAWatchersCloseDropsTheStatement(t *testing.T) {
	// Arrange
	h := freeHarness(t)
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))

	// Act
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Assert
	if _, held := h.w.ShimLive(); held {
		t.Fatal("a closed watcher still holds the shim's statement")
	}
}

func TestTheDisagreementIsRecordedOncePerTurn(t *testing.T) {
	// Arrange
	h := freeHarness(t)

	// Act: the 2026-12-01 loop's refusals, then one naming another turn.
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-9"))
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-10"))

	// Assert
	if got := h.disagreements(); got != 2 {
		t.Fatalf("disagreement records = %d, want one per turn (2)", got)
	}
	r := h.recordContext(t, "error", "daemon.sessionwatcher.shim_live_disagreement")
	if r["invariant_violation"] == nil || r["shim_turn_in_flight"] != "turn-9" || r["turn_in_flight"] != "" {
		t.Fatalf("context = %+v, want both readings named", r)
	}
}

func TestARefusalAgreeingWithTheWatchersTurnIsNoDisagreement(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()

	// Act
	h.w.OnStandDownRefusedLive(liveOverTurn("turn-1"))

	// Assert
	if got := h.disagreements(); got != 0 {
		t.Fatalf("disagreement records = %d, want none", got)
	}
}

// THE SAME DISAGREEMENT ON THE SECOND CHANNEL: the shim re-announced the
// turn it refused over after each refusal, and the watcher, already holding
// facts, ignored it.
func TestAReannouncedTurnTheWatcherDoesNotHoldHoldsItBusy(t *testing.T) {
	tests := []struct {
		name   string
		assert func(t *testing.T, h *harness)
	}{
		{name: "it is not free", assert: func(t *testing.T, h *harness) {
			if h.w.Free() {
				t.Fatal("Free() = true over a re-announced turn the watcher does not hold")
			}
		}},
		{name: "no freeness edge is raised", assert: func(t *testing.T, h *harness) { h.noFree(t) }},
		{name: "the disagreement is recorded once", assert: func(t *testing.T, h *harness) {
			if got := h.disagreements(); got != 1 {
				t.Fatalf("disagreement records = %d, want 1", got)
			}
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := freeHarness(t)

			// Act
			h.reannounce(t, reannouncedOver("turn-9"))
			h.reannounce(t, reannouncedOver("turn-9"))

			// Assert
			tc.assert(t, h)
		})
	}
}
