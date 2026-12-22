package main

import "testing"

func TestTheLoopsBoundIsTwoToThreeTimesTheWorstGitCallMeasured(t *testing.T) {
	// Assert: a loop's stop waits out one git call in flight, so its bound
	// is sized from that call's measured worst, with the usual headroom.
	if loopsGrace < 2*gitRunWorst || loopsGrace > 3*gitRunWorst {
		t.Fatalf("loopsGrace = %s, want 2 to 3 times gitRunWorst (%s)", loopsGrace, gitRunWorst)
	}
}
