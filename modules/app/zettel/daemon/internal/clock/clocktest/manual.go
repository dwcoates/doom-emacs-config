package clocktest

import (
	"sync"
	"time"

	"zettel/daemon/internal/clock"
)

// Manual is the one hand-driven clock.Scheduler for tests: it never moves on
// its own, and a scheduled callback runs only when the test advances past it,
// on the test's own goroutine. Nothing that uses it sleeps.
type Manual struct {
	mu      sync.Mutex
	now     time.Time
	pending []*manualTimer
}

var _ clock.Scheduler = (*Manual)(nil)

// manualTimer is one scheduled callback.
type manualTimer struct {
	at      time.Time
	f       func()
	stopped bool
}

// Stop cancels the callback.
func (t *manualTimer) Stop() bool {
	t.stopped = true
	return true
}

// NewManual is a manual clock standing at now.
func NewManual(now time.Time) *Manual { return &Manual{now: now} }

// Now is the instant the clock stands at.
func (c *Manual) Now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.now
}

// AfterFunc records the callback rather than running it.
func (c *Manual) AfterFunc(d time.Duration, f func()) clock.Timer {
	c.mu.Lock()
	defer c.mu.Unlock()
	t := &manualTimer{at: c.now.Add(d), f: f}
	c.pending = append(c.pending, t)
	return t
}

// Advance moves the clock by d and runs every callback that came due, in the
// order they were scheduled, after releasing the clock's lock.
func (c *Manual) Advance(d time.Duration) {
	c.mu.Lock()
	c.now = c.now.Add(d)
	due := make([]*manualTimer, 0, len(c.pending))
	keep := c.pending[:0]
	for _, t := range c.pending {
		switch {
		case t.stopped:
		case !t.at.After(c.now):
			due = append(due, t)
		default:
			keep = append(keep, t)
		}
	}
	c.pending = keep
	c.mu.Unlock()
	for _, t := range due {
		t.f()
	}
}

// Pending is how many callbacks the clock holds: every one scheduled since
// the last Advance, stopped or not, and every earlier one not yet due.
func (c *Manual) Pending() int {
	c.mu.Lock()
	defer c.mu.Unlock()
	return len(c.pending)
}
