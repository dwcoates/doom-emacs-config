// Package durationknob reads a positive-duration knob: an operator's or a
// test's environment variable holding a Go duration. It is the ONE parse every
// such knob of every command goes through (the daemon's, the Resource
// Manager's), so every knob refuses a malformed or non-positive value in the
// same words: a knob that silently did nothing would make the run it was set
// for report a window it never used.
package durationknob

import (
	"fmt"
	"strings"
	"time"
)

// Parse reads one knob's set value, naming the knob in its refusal. The
// caller decides what an UNSET knob means before calling it; the value here
// is always one somebody set.
func Parse(name, value string) (time.Duration, error) {
	d, err := time.ParseDuration(value)
	if err != nil {
		return 0, fmt.Errorf("%s=%q is not a duration: %w", name, value, err)
	}
	if d <= 0 {
		return 0, fmt.Errorf("%s=%q is not a positive duration", name, value)
	}
	return d, nil
}

// Resolve is a knob whose UNSET value is a default: blank answers fallback,
// anything else goes through Parse.
func Resolve(name, value string, fallback time.Duration) (time.Duration, error) {
	if strings.TrimSpace(value) == "" {
		return fallback, nil
	}
	return Parse(name, value)
}
