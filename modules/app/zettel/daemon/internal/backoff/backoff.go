// Package backoff is the daemon's one shape of a wait that grows with each
// consecutive failure: the first wait, doubled per further failure, never
// past a ceiling. Every retry that backs off computes its wait here, so the
// call sites cannot drift into a different growth or an overflowing doubling.
package backoff

import (
	"fmt"
	"time"
)

// Doubling answers the wait after the FAILURES-th consecutive failure:
// FIRST after the first, doubled per further failure, capped at MOST. It
// stops doubling at MOST, so no run of failures overflows. FAILURES below
// one, or a FIRST or MOST that is not positive, is a caller's bug and panics.
func Doubling(first, most time.Duration, failures int) time.Duration {
	if failures < 1 || first <= 0 || most <= 0 {
		panic(fmt.Sprintf("backoff.Doubling(%s, %s, %d): first and most must be positive and failures at least one", first, most, failures))
	}
	wait := first
	for i := 1; i < failures && wait < most; i++ {
		wait *= 2
	}
	return min(wait, most)
}
