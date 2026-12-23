package drain

import (
	"context"
	"errors"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// errFireWithdrawn ends a fire whose schedule was cancelled or replaced, or
// whose daemon began a handover, before it committed to the exit.
var errFireWithdrawn = errors.New("drain: the fire was withdrawn before it committed to the exit")

// ErrShuttingDown refuses a handover on a daemon already exiting for a
// scheduled shutdown.
var ErrShuttingDown = errors.New("drain: the daemon is already exiting for a scheduled shutdown")

// firing is one fire of the schedule in force.
//
// A FIRE ENDS IN EXACTLY ONE OF TWO WAYS, decided under controller.mu: it
// commits to the exit (commitFire), after which nothing withdraws it, or it is
// withdrawn (withdrawFire), after which it can never commit.
type firing struct {
	// ctx is what the fire runs on; a withdrawal cancels it, which ends a
	// freeness wait.
	ctx    context.Context
	cancel context.CancelFunc
	// withdrawn is guarded by controller.mu.
	withdrawn bool
	// done closes once the fire has returned, its holds released.
	done chan struct{}
}

// claimDue answers the fire of the schedule in force when its deadline has
// passed and this daemon may fire it, and the schedule as read. The reading
// and the claim are one step (scheduleMu), so a schedule cancelled between
// them never fires.
func (c *controller) claimDue(ctx context.Context) (*firing, *wsm.DrainSchedule, error) {
	c.scheduleMu.Lock()
	defer c.scheduleMu.Unlock()
	schedule, err := c.deps.DB.DrainSchedule(ctx)
	if err != nil {
		return nil, nil, err
	}
	if schedule == nil || c.deps.Clock.Now().Before(schedule.Deadline) {
		return nil, schedule, nil
	}
	return c.claimFire(ctx), schedule, nil
}

// claimFire claims the schedule's one fire, or answers nil: a deadline
// observed twice announces once, and a daemon standing aside, or one whose
// elders still serve, fires nothing.
func (c *controller) claimFire(ctx context.Context) *firing {
	c.mu.Lock()
	defer c.mu.Unlock()
	if c.fired || c.aside || c.eldersGone() != nil {
		return nil
	}
	c.fired = true
	fireCtx, cancel := context.WithCancel(ctx)
	c.firing = &firing{ctx: fireCtx, cancel: cancel, done: make(chan struct{})}
	return c.firing
}

// eldersGone answers the channel that closes once no older daemon runs, or nil
// when none does now.
func (c *controller) eldersGone() <-chan struct{} {
	gone := c.deps.EldersGone()
	select {
	case <-gone:
		return nil
	default:
		return gone
	}
}

// commitFire commits F to the exit for SCHEDULE, or answers false when it was
// withdrawn first.
func (c *controller) commitFire(f *firing, schedule string) bool {
	c.mu.Lock()
	defer c.mu.Unlock()
	if f.withdrawn {
		return false
	}
	c.spent = schedule
	return true
}

// fireWithdrawn reports whether F was withdrawn.
func (c *controller) fireWithdrawn(f *firing) bool {
	c.mu.Lock()
	defer c.mu.Unlock()
	return f.withdrawn
}

// endFire records that F has returned.
func (c *controller) endFire(f *firing) {
	c.mu.Lock()
	if c.firing == f {
		c.firing = nil
	}
	c.mu.Unlock()
	f.cancel()
	close(f.done)
}

// withdrawFire withdraws the fire under way, if any, and lets the schedule in
// force fire again. It answers false when the fire had already committed to
// the exit. A withdrawn fire has returned, its holds released, by the time
// this answers: nothing in a cancelled fire waits on anything but the store.
func (c *controller) withdrawFire(why string) bool {
	return c.withdraw(why, func() {})
}

// withdraw is withdrawFire, running ALSO under the same hold of the lock when
// the withdrawal wins.
func (c *controller) withdraw(why string, also func()) bool {
	c.mu.Lock()
	if c.spent != "" {
		c.mu.Unlock()
		return false
	}
	c.fired = false
	f := c.firing
	if f != nil {
		f.withdrawn = true
	}
	also()
	c.mu.Unlock()
	if f == nil {
		return true
	}
	f.cancel()
	<-f.done
	c.log.Info(opFire, "withdrew the scheduled drain under way; this daemon goes on serving", dlog.Context{"why": why})
	return true
}

// StandAside is Controller.StandAside.
func (c *controller) StandAside() error {
	if !c.withdraw("a handover began", func() { c.aside = true }) {
		c.log.Warn(opAside, "refused a handover: the daemon is already exiting for a scheduled shutdown", nil)
		return ErrShuttingDown
	}
	c.log.Debug(opAside, "a handover decides this daemon's exit now; no schedule fires here", nil)
	return nil
}

// StandBack is Controller.StandBack.
func (c *controller) StandBack() {
	c.mu.Lock()
	was := c.aside
	c.aside = false
	c.mu.Unlock()
	if !was {
		return
	}
	c.wake()
	c.log.Debug(opAside, "a schedule in force fires here again", nil)
}
