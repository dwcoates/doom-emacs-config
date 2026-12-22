package sockethold

import (
	"context"
	"net"
	"time"
)

// TakeBound bounds taking one listener from a socket holder, and probing
// one: the holder's start, when launchd is still spawning it, and the
// exchange itself. Sized at two and a half times TakeMeasured, the healthy
// worst take the merge queue's gate recorded across the daemon's integration
// package on 2026-12-14 (the harness prints every daemon's takes: 65, 70,
// 73, 98, 100 and 200 ms that run, its host at 6.5 of 8 cores), after a take
// at 251 ms ran past the earlier 250 ms bound, which was sized from a worst
// of 101 ms on 2026-11-18. Production takes, from the holder's own process,
// ran 1197 times since 2026-12-01 at 2 ms at worst. Every caller records
// each take's time at INFO, so the bound is re-sized from real takes.
const TakeBound = 500 * time.Millisecond

// TakeMeasured is the healthy worst take or probe TakeBound was sized from.
const TakeMeasured = 200 * time.Millisecond

// TakeFunc is Take's shape: a caller's seam takes a stand-in of it.
type TakeFunc func(ctx context.Context, control, name string) (net.Listener, error)

// TakeTimed runs TAKE (Take, or a test's stand-in) for the socket NAME at
// CONTROL within TakeBound, and answers how long it took, for the caller to
// record through its own log.
func TakeTimed(take TakeFunc, control, name string) (net.Listener, time.Duration, error) {
	ctx, cancel := context.WithTimeout(context.Background(), TakeBound)
	defer cancel()
	began := time.Now()
	ln, err := take(ctx, control, name)
	return ln, time.Since(began), err
}

// ProbeFunc is Probe's shape: a caller's seam takes a stand-in of it.
type ProbeFunc func(ctx context.Context, control string) error

// ProbeTimed runs PROBE (Probe, or a test's stand-in) of CONTROL within
// TakeBound, the same holder start and exchange a take waits on, and answers
// how long it took, for the caller to record through its own log.
func ProbeTimed(probe ProbeFunc, control string) (time.Duration, error) {
	ctx, cancel := context.WithTimeout(context.Background(), TakeBound)
	defer cancel()
	began := time.Now()
	err := probe(ctx, control)
	return time.Since(began), err
}
