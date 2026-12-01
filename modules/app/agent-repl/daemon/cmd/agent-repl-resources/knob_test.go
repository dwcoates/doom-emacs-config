package main

import (
	"testing"
	"time"

	"agent-repld/internal/durationknob"
)

// TestEveryDurationKnobRefusesInTheSharedWords pins that the service's knobs
// go through the one parse the daemon's do (internal/durationknob): a knob
// that hand-rolled its own would refuse in words of its own, and this table
// would catch the divergence.
func TestEveryDurationKnobRefusesInTheSharedWords(t *testing.T) {
	cases := []struct {
		name    string
		env     string
		resolve func(value string) (time.Duration, error)
	}{
		{"worktree reap idle threshold", envWorktreeReapIdle, resolveWorktreeReapIdle},
		{"worktree reap expiry", envWorktreeReapExpire, resolveWorktreeReapExpire},
		{"worktree reap closed expiry", envWorktreeReapClosedExpire, resolveWorktreeReapClosedExpire},
		{"worktree reap start delay", envWorktreeReapStartDelay, resolveWorktreeReapStartDelay},
		{"worktree reap cadence", envWorktreeReapEvery, resolveWorktreeReapEvery},
	}
	for _, tc := range cases {
		for _, value := range []string{"soon", "0s"} {
			t.Run(tc.name+"/"+value, func(t *testing.T) {
				// Arrange.
				_, shared := durationknob.Parse(tc.env, value)

				// Act.
				_, got := tc.resolve(value)

				// Assert.
				if got == nil || got.Error() != "agent-repl-resources: "+shared.Error() {
					t.Fatalf("%s refused %q with %v, want the shared refusal %v naming this command", tc.name, value, got, shared)
				}
			})
		}
	}
}

func TestResolveKnobAnswersTheFallbackWhenUnset(t *testing.T) {
	got, err := resolveKnob("KNOB", "", time.Minute)

	if err != nil || got != time.Minute {
		t.Fatalf("resolveKnob(unset) = (%v, %v), want the fallback", got, err)
	}
}
