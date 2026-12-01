package merge

import (
	"context"
	"slices"
	"testing"
	"time"
)

// activities answers every mediator activity the harness's meter recorded, as
// "<activity>:<outcome>", in order.
func activities(h *harness) []string {
	var out []string
	for _, got := range h.meter.all() {
		if len(got) > len("mediator_activity:") && got[:len("mediator_activity:")] == "mediator_activity:" {
			out = append(out, got[len("mediator_activity:"):])
		}
	}
	return out
}

func TestAFinishTimesEachActivityItRuns(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    []string
	}{
		{name: "a gate that passes and a landing that lands", arrange: func(*harness) {},
			want: []string{"testing:passed", "landing:landed"}},
		{name: "a gate whose suite fails", arrange: func(h *harness) { h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}} },
			want: []string{"testing:failed"}},
		{name: "a gate whose command was not found did not run", arrange: func(h *harness) { h.runner.runs = []scriptedRun{{Output: "no such command", Code: 127}} },
			want: []string{"testing:did_not_run"}},
		{name: "a gate whose runner failed to start did not run", arrange: func(h *harness) { h.runner.runs = []scriptedRun{{Err: context.DeadlineExceeded}} },
			want: []string{"testing:did_not_run"}},
		{name: "a landing the script refuses is sent back", arrange: func(h *harness) { h.hooks.exits["feature"] = landDirectRefused },
			want: []string{"testing:passed", "landing:refused"}},
		{name: "a landing that exits with an operational error failed", arrange: func(h *harness) { h.hooks.exits["feature"] = 2 },
			want: []string{"testing:passed", "landing:failed"}},
		{name: "a landing cut by its bound failed", arrange: func(h *harness) { h.hooks.timeouts["feature"] = true },
			want: []string{"testing:passed", "landing:failed"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			tt.arrange(h)

			// Act
			_ = h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if got := activities(h); !slices.Equal(got, tt.want) {
				t.Fatalf("activities = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAFixingEndsWhenItsWorkspaceFinishesAgain(t *testing.T) {
	// Arrange: a failing gate sends the workspace back to fix.
	h := finishing(t)
	h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}
	if err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch); err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	h.mu.Lock()
	h.now = h.now.Add(7 * time.Minute)
	h.mu.Unlock()
	h.git.mu.Lock()
	h.git.ancestry[tipBefore+">HEAD"] = true
	h.git.ancestry[tipAfter+">HEAD"] = true
	h.git.mu.Unlock()

	// Act
	if err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch); err != nil {
		t.Fatalf("FinishRemediation again: %v", err)
	}

	// Assert
	got := activities(h)
	if !slices.Contains(got, "fixing:refinished") {
		t.Fatalf("activities = %v, want the fixing ended by the second finish", got)
	}
	if took := h.meter.activityDurations(); !slices.ContainsFunc(took, func(d time.Duration) bool { return d >= 7*time.Minute }) {
		t.Fatalf("durations = %v, want the fixing's to span the 7 minutes the workspace worked", took)
	}
}

func TestAFirstFinishTimesNoFixing(t *testing.T) {
	// Arrange
	h := finishing(t)

	// Act
	_ = h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	for _, a := range activities(h) {
		if a == "fixing:refinished" {
			t.Fatalf("activities = %v, want no fixing before the workspace was sent back", activities(h))
		}
	}
}

func TestReleasingADeployHoldTimesItFromTheHold(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.heldWith(0)
	h.mu.Lock()
	h.now = time.Unix(1, 0).Add(9 * time.Minute)
	h.mu.Unlock()

	// Act
	if _, err := h.o.ReleaseDeploys(context.Background(), theScope); err != nil {
		t.Fatalf("ReleaseDeploys: %v", err)
	}

	// Assert
	took := h.meter.holdDurations()
	if len(took) != 1 || took[0] < 9*time.Minute || took[0] > 10*time.Minute {
		t.Fatalf("hold durations = %v, want one of about 9 minutes", took)
	}
}

func TestARefusedReleaseTimesNoHold(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, _ = h.o.ReleaseDeploys(context.Background(), theScope)

	// Assert
	if took := h.meter.holdDurations(); len(took) != 0 {
		t.Fatalf("hold durations = %v, want none for a repository that was not held", took)
	}
}
