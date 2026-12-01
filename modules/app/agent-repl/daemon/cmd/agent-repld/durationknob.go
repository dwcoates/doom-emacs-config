package main

import (
	"fmt"
	"time"

	"agent-repld/internal/durationknob"
)

// parsePositiveDuration reads one duration knob's value through the one
// shared parse (internal/durationknob), naming this command in its refusal.
//
// The caller decides what an UNSET knob means (a default, or zero for the
// component's own default) before calling this; the value here is always one
// somebody set.
func parsePositiveDuration(name, value string) (time.Duration, error) {
	d, err := durationknob.Parse(name, value)
	if err != nil {
		return 0, fmt.Errorf("agent-repld: %w", err)
	}
	return d, nil
}

// resolveDurationKnob is a positive-duration knob whose UNSET value is a
// default: blank answers fallback, anything else goes through
// parsePositiveDuration.
func resolveDurationKnob(name, value string, fallback time.Duration) (time.Duration, error) {
	d, err := durationknob.Resolve(name, value, fallback)
	if err != nil {
		return 0, fmt.Errorf("agent-repld: %w", err)
	}
	return d, nil
}
