package footer

import (
	"testing"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"
)

// graceOf reads the published working step's within_grace, naming the step.
func graceOf(t *testing.T, h *harness) (step string, grace bool) {
	t.Helper()
	arm := working(t, h)
	switch {
	case arm.GetSubmitting() != nil:
		return "submitting", arm.GetSubmitting().GetWithinGrace()
	case arm.GetWaiting().GetAwaitingResponse() != nil:
		return "waiting/awaiting_response", arm.GetWaiting().GetAwaitingResponse().GetWithinGrace()
	case arm.GetWaiting().GetSilent() != nil:
		return "waiting/silent", false
	default:
		return stepName(arm), false
	}
}

func TestAWaitOnTheVendorIsWithinGraceUntilTheGracePasses(t *testing.T) {
	tests := []struct {
		name      string
		advance   time.Duration
		wantStep  string
		wantGrace bool
	}{
		{name: "just after the shim took the turn", wantStep: "waiting/awaiting_response", wantGrace: true},
		{name: "one tick before the grace passes", advance: testVendorWaitGrace - time.Millisecond, wantStep: "waiting/awaiting_response", wantGrace: true},
		{name: "at the grace", advance: testVendorWaitGrace, wantStep: "waiting/awaiting_response", wantGrace: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			waitStatingSession(h)
			ackedTurn(h, testTurnID)

			// Act
			h.clock.Advance(tt.advance)

			// Assert
			step, grace := graceOf(t, h)
			if step != tt.wantStep || grace != tt.wantGrace {
				t.Fatalf("step = %q within_grace = %v, want %q %v", step, grace, tt.wantStep, tt.wantGrace)
			}
		})
	}
}

func TestSubmittingIsWithinGraceFromTheTurnOpening(t *testing.T) {
	// Arrange: a turn stands and the shim has taken nothing of it.
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{ID: testTurnID, At: instant, Act: ActPrompt})

	// Assert: red at first
	if step, grace := graceOf(t, h); step != "submitting" || !grace {
		t.Fatalf("step = %q within_grace = %v, want submitting true", step, grace)
	}

	// Act
	h.clock.Advance(testVendorWaitGrace)

	// Assert: blue once the grace has passed
	if step, grace := graceOf(t, h); step != "submitting" || grace {
		t.Fatalf("step = %q within_grace = %v, want submitting false", step, grace)
	}
}

func TestTheGraceRestartsWithEachRequestOfTheTurn(t *testing.T) {
	// Arrange: the first request overran the grace, then the vendor answered.
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)
	h.clock.Advance(testVendorWaitGrace)
	h.r.OnSessionUpdate(testWS, responseWait(testTurnID, false))

	// Act: tool results went back and the next request awaits.
	h.r.OnSessionUpdate(testWS, responseWait(testTurnID, true))

	// Assert
	if step, grace := graceOf(t, h); step != "waiting/awaiting_response" || !grace {
		t.Fatalf("step = %q within_grace = %v, want waiting/awaiting_response true", step, grace)
	}
}

func TestTheSilentVendorIsNeverWithinGrace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)

	// Act
	h.clock.Advance(DefaultVendorSilence)

	// Assert
	if step, grace := graceOf(t, h); step != "waiting/silent" || grace {
		t.Fatalf("step = %q within_grace = %v, want waiting/silent false", step, grace)
	}
}

func TestTheGracePassingRepublishesTheStrip(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)
	if status := h.r.Status(testWS); !statusWithinGrace(status) {
		t.Fatalf("status = %v, want within grace", status)
	}

	// Act: no fact changes, only the clock.
	h.clock.Advance(testVendorWaitGrace)

	// Assert
	if status := h.r.Status(testWS); statusWithinGrace(status) {
		t.Fatalf("status = %v, want past grace", status)
	}
}

func TestTheGraceEndsWithTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)

	// Act
	h.r.SetTurn(testWS, nil)

	// Assert: no timer or start survives the turn.
	h.r.mu.Lock()
	defer h.r.mu.Unlock()
	s := h.r.stateLocked(testWS)
	if !s.waitSince.IsZero() || s.waitGrace != nil {
		t.Fatalf("waitSince = %v waitGrace = %v, want both cleared", s.waitSince, s.waitGrace)
	}
}

func statusWithinGrace(status *frontendv1.FooterStatus) bool {
	return status.GetWorking().GetWaiting().GetAwaitingResponse().GetWithinGrace()
}

// TestTheNoAPIResponseLineStandsExactlyWhenTheVendorWaitIsBlue pins the
// invariant (owner ruling, 2026-12-01): the vendor-silence line, the blue
// name and the blue status indicator all begin together once the grace has
// passed, never before.
func TestTheNoAPIResponseLineStandsExactlyWhenTheVendorWaitIsBlue(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		advance time.Duration
		blue    bool
	}{
		{name: "submitting within the grace", arrange: func(h *harness) { submittingTurn(h) }, advance: testVendorWaitGrace - time.Millisecond},
		{name: "submitting past the grace", arrange: func(h *harness) { submittingTurn(h) }, advance: testVendorWaitGrace, blue: true},
		{name: "awaiting response within the grace", arrange: func(h *harness) { waitStatingSession(h); ackedTurn(h, testTurnID) }, advance: testVendorWaitGrace - time.Millisecond},
		{name: "awaiting response past the grace", arrange: func(h *harness) { waitStatingSession(h); ackedTurn(h, testTurnID) }, advance: testVendorWaitGrace, blue: true},
		{name: "silent vendor", arrange: func(h *harness) { waitStatingSession(h); ackedTurn(h, testTurnID) }, advance: DefaultVendorSilence, blue: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			h.clock.Advance(tt.advance)

			// Assert
			arm := working(t, h)
			_, grace := graceOf(t, h)
			if blue := !grace; blue != tt.blue {
				t.Fatalf("within_grace = %v, want blue = %v", grace, tt.blue)
			}
			if got := arm.GetActivity().GetSalient().GetVendorSilence() != nil; got != tt.blue {
				t.Fatalf("vendor-silence line standing = %v, want %v (blue = %v)", got, tt.blue, tt.blue)
			}
		})
	}
}

// submittingTurn opens a turn the shim has taken nothing of.
func submittingTurn(h *harness) {
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{ID: testTurnID, At: instant, Act: ActPrompt})
}
