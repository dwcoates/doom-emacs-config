package clock

import "time"

// Scheduler is a view of time for code that SCHEDULES a callback rather than
// waiting on a channel: the footer's dwells, its vendor-silence clock and its
// vendor-wait hold. Its tests drive every callback by hand
// (clocktest.Manual), so no test waits on wall-clock.
type Scheduler interface {
	// Now is the current instant.
	Now() time.Time
	// AfterFunc runs f once, after d has passed. The returned Timer cancels
	// it.
	AfterFunc(d time.Duration, f func()) Timer
}

// Timer is one scheduled callback.
type Timer interface {
	// Stop cancels the callback, reporting whether it had not yet run.
	Stop() bool
}

// AfterFunc is time.AfterFunc.
func (System) AfterFunc(d time.Duration, f func()) Timer { return time.AfterFunc(d, f) }

var _ Scheduler = System{}
