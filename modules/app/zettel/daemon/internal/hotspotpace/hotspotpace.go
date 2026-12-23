// Package hotspotpace slows a process's own background network work while
// the Mac is on the phone hotspot, where every byte is the phone's data.
//
// THE PACE FOLLOWS THE PERSISTENT-WIFI STANDING: the service reads whether
// the joined network is the configured hotspot
// (persistentwifi.v1.PersistentWifiState.on_hotspot), and each process that
// follows the standing hands it to Set. A standing the service did not serve
// (service_unreachable) carries no on_hotspot, so a process that cannot reach
// the service keeps the normal pace.
//
// A job paced here runs on two cadences (Cadence): its normal one, and a
// slower one while on the hotspot. The wait between runs is read again the
// moment the Mac joins or leaves the hotspot (Changed), so leaving it never
// waits out a slow interval. Work a running agent turn needs is never paced
// here: the persistent-wifi design doc's "On the hotspot" inventory records
// which jobs are and why.
package hotspotpace

import (
	"context"
	"fmt"
	"sync"
	"time"

	"zettel/daemon/internal/changesignal"
	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
)

const opPace = "daemon.hotspotpace"

// Cadence is a job's two intervals.
type Cadence struct {
	// Normal is the interval off the hotspot.
	Normal time.Duration
	// OnHotspot is the interval on it, never shorter than Normal.
	OnHotspot time.Duration
}

// Validate refuses a cadence that is not positive, or that would run more
// often on the hotspot.
func (c Cadence) Validate() error {
	if c.Normal <= 0 || c.OnHotspot < c.Normal {
		return fmt.Errorf("hotspotpace: a cadence must be positive and no faster on the hotspot (normal %v, on the hotspot %v)", c.Normal, c.OnHotspot)
	}
	return nil
}

// Pace is whether the Mac is on the hotspot, as the standing last said.
type Pace struct {
	log dlog.Logger

	// mu guards on, and Changed and Notify are called under it
	// (changesignal).
	mu      sync.Mutex
	on      bool
	changed changesignal.Signal
}

// New answers a Pace off the hotspot, recording each change through log.
func New(log dlog.Logger) *Pace {
	if log == nil {
		panic("hotspotpace: a logger is required")
	}
	return &Pace{log: log}
}

// Set takes whether the standing says the Mac is on the hotspot. A change is
// recorded at INFO and wakes every wait on Changed.
func (p *Pace) Set(on bool) {
	p.mu.Lock()
	defer p.mu.Unlock()
	if p.on == on {
		return
	}
	p.on = on
	p.changed.Notify()
	if on {
		p.log.Info(opPace, "the Mac joined the phone hotspot; background network work slows to its hotspot cadence", nil)
	} else {
		p.log.Info(opPace, "the Mac left the phone hotspot; background network work is back at its normal cadence", nil)
	}
}

// On answers whether the Mac is on the hotspot.
func (p *Pace) On() bool {
	p.mu.Lock()
	defer p.mu.Unlock()
	return p.on
}

// Changed answers a channel closed at the next change.
func (p *Pace) Changed() <-chan struct{} {
	p.mu.Lock()
	defer p.mu.Unlock()
	return p.changed.Changed()
}

// Every answers c's interval for the pace now.
func (p *Pace) Every(c Cadence) time.Duration {
	if p.On() {
		return c.OnHotspot
	}
	return c.Normal
}

// Wait waits out c's interval for the pace, from now, until ctx ends: a
// change of pace starts the wait again at the new interval. It answers
// ctx's error when ctx ended, else nil.
func (p *Pace) Wait(ctx context.Context, clk clock.Clock, c Cadence) error {
	for {
		changed := p.Changed()
		select {
		case <-ctx.Done():
			return ctx.Err()
		case <-clk.After(p.Every(c)):
			return nil
		case <-changed:
		}
	}
}

// Loop runs fn at once, then again after every interval of c for the pace
// (Wait), until ctx ends, answering its error. Runs never overlap: each
// wait starts once fn returns.
func (p *Pace) Loop(ctx context.Context, clk clock.Clock, c Cadence, fn func(context.Context)) error {
	for {
		fn(ctx)
		if err := p.Wait(ctx, clk, c); err != nil {
			return err
		}
	}
}
