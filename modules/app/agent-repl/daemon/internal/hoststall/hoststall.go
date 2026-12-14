// Package hoststall measures how long the daemon went unscheduled, so a bound
// that runs out can tell a peer that was slow from a host that stopped.
//
// WHY IT EXISTS (2026-12-14). On 2026-12-07 at 02:25Z the Mac woke from a
// 32-minute sleep and stopped every process for about 2.4 seconds: Emacs
// recorded an unattributed 2.4s stall, the daemon recorded nothing, and nine
// shims took the daemon's network-change call only after its 2s bound had run
// out, each recorded at ERROR as a shim that did not answer in time. None of
// them was wedged. A bound measures its peer only while the host runs it, so
// the time the host stalled inside a bound is measured here and the bound's
// owner records a miss the stall caused as the stall's.
//
// HOW IT MEASURES. A ticker fires every period; each tick the monitor
// receives later than one period after the last is a gap, and a gap of at
// least two periods counts as stalled for all but its first period. Ticker
// jitter and a busy moment stay under a period and are never counted. The
// monitor keeps one running total, so a window's stall is the difference of
// the totals at its two ends (Mark, Since): no record of past stalls is kept
// or pruned, and a window of any length is measured whole. A stall still
// under way, whose tick has not been received yet, is counted to the moment
// it is asked about, so a bound that fires as the host resumes sees the stall
// before the ticker's goroutine runs.
package hoststall

import (
	"context"
	"sync"
	"time"
)

// Period is how often the monitor ticks: its resolution, since a stall
// shorter than a period is never counted, and a stall that began just before
// a Mark may be counted in it by up to a period. An eighth of the
// network-change bound (workspace.networkChangedBound, 2s) measures that
// bound's stalls to within an eighth, at four wakeups a second.
const Period = 250 * time.Millisecond

// Mark is a moment a window begins: the instant and the stall total then.
type Mark struct {
	at      time.Time
	stalled time.Duration
}

// Monitor measures the host's stalls (Run) and answers them per window.
type Monitor struct {
	period time.Duration
	now    func() time.Time

	mu sync.Mutex
	// last is when the last tick was received, or when the monitor was made.
	last time.Time
	// total is every counted stall up to last.
	total time.Duration
}

// New makes a monitor that ticks every period, reading the time from now
// (time.Now in production).
func New(period time.Duration, now func() time.Time) *Monitor {
	if period <= 0 || now == nil {
		panic("hoststall: a positive period and a clock are required")
	}
	return &Monitor{period: period, now: now, last: now()}
}

// Run receives ticks every period until ctx ends.
func (m *Monitor) Run(ctx context.Context) {
	ticker := time.NewTicker(m.period)
	defer ticker.Stop()
	m.Follow(ctx, ticker.C)
}

// Follow receives TICKS until ctx ends, observing each when it is received:
// Run's loop, apart from its ticker, so a test drives the ticks.
func (m *Monitor) Follow(ctx context.Context, ticks <-chan time.Time) {
	for {
		select {
		case <-ctx.Done():
			return
		case <-ticks:
			m.observe()
		}
	}
}

// observe takes one tick received now.
func (m *Monitor) observe() {
	m.mu.Lock()
	defer m.mu.Unlock()
	at := m.now()
	m.total = m.stalledAtLocked(at)
	m.last = at
}

// stalledAtLocked answers the stall total at AT: the total to the last tick
// and the stall since it, if the gap since it is already at least two
// periods.
func (m *Monitor) stalledAtLocked(at time.Time) time.Duration {
	late := at.Sub(m.last) - m.period
	if late < m.period {
		return m.total
	}
	return m.total + late
}

// Mark answers the moment a window begins.
func (m *Monitor) Mark() Mark {
	m.mu.Lock()
	defer m.mu.Unlock()
	at := m.now()
	return Mark{at: at, stalled: m.stalledAtLocked(at)}
}

// Since answers how long has passed since FROM and how much of it the host
// stalled.
func (m *Monitor) Since(from Mark) (elapsed, stalled time.Duration) {
	m.mu.Lock()
	defer m.mu.Unlock()
	at := m.now()
	return at.Sub(from.at), m.stalledAtLocked(at) - from.stalled
}
