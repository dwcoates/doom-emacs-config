package persistentwifi

import (
	"context"
	"errors"
	"strconv"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"agent-repld/internal/dlog"
)

const opDisplay = "daemon.persistentwifi.display"

// LegacyLidDims is the pre-close brightness an earlier build kept when it
// dimmed the display to 0 for a closed lid (wsm's persistent_wifi_lid_dim
// row). The display now sleeps instead and keeps its brightness, so nothing
// writes the row again: a row left in force is read once at boot, the
// display is set back to it, and the row is cleared (restoreLegacyDimLocked).
type LegacyLidDims interface {
	// LidDimLevel answers the kept level, and false when no dim is in force.
	LidDimLevel(ctx context.Context) (float64, bool, error)
	// ClearLidDimLevel forgets the kept level.
	ClearLidDimLevel(ctx context.Context) error
}

// modeKnown is the mode as the quiet decision reads it.
type modeKnown int

const (
	modeUnknown modeKnown = iota
	modeIsOn
	modeIsOff
)

// modeOf reads the mode out of a standing.
func modeOf(s *persistentwifiv1.PersistentWifiState) modeKnown {
	switch {
	case s.GetOn() != nil:
		return modeIsOn
	case s.GetOff() != nil:
		return modeIsOff
	}
	return modeUnknown
}

func modeName(m modeKnown) string {
	switch m {
	case modeIsOn:
		return "on"
	case modeIsOff:
		return "off"
	}
	return "unknown"
}

// sleepDisplayLocked puts the built-in display to sleep (`pmset
// displaysleepnow`, which needs no sudo), so nothing is composited for a
// screen nobody sees. Sleeping never touches the brightness, so the display
// wakes at the level it had. A failure is recorded at ERROR (one its caller
// abandoned at INFO, with no cause kept) and answered as the failed arm; the standing then says the display is awake, and the next
// lid or mode change tries again. Caller holds mu.
func (c *Controller) sleepDisplayLocked(ctx context.Context, trigger string) *persistentwifiv1.UpdatePersistentWifiModeDisplay {
	if err := c.host.SleepDisplay(ctx); err != nil {
		if ctxErr := ctx.Err(); ctxErr != nil {
			// A sleep its caller abandoned (the daemon standing down) says
			// nothing about whether the display can sleep: nothing is recorded.
			c.log.Info(opDisplay, "the display sleep was abandoned by its caller; nothing is recorded", dlog.Context{
				"trigger": trigger, "cause": ctxErr.Error()})
			return displayFailed(err.Error())
		}
		c.displayCause = err.Error()
		c.log.Error(opDisplay, "the display could not be put to sleep for the closed lid; it stays awake", dlog.Context{
			"trigger": trigger, "cause": err.Error()})
		return displayFailed(err.Error())
	}
	c.displayAsleep, c.displayCause = true, ""
	c.log.Info(opDisplay, "the display was put to sleep for the closed lid", dlog.Context{"trigger": trigger})
	return &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Slept{
		Slept: &persistentwifiv1.UpdatePersistentWifiModeDisplaySlept{},
	}}
}

// wakeDisplayLocked wakes a display the quiet state put to sleep, declaring
// user activity (`caffeinate -u -t 1`). Opening the lid wakes it as well, so
// this is what wakes it when the mode is turned off with the lid closed.
// Caller holds mu.
func (c *Controller) wakeDisplayLocked(ctx context.Context, trigger string) *persistentwifiv1.UpdatePersistentWifiModeDisplay {
	if !c.displayAsleep {
		c.displayCause = ""
		return displayUnchanged()
	}
	if err := c.host.WakeDisplay(ctx); err != nil {
		if ctxErr := ctx.Err(); ctxErr != nil {
			// A wake its caller abandoned says nothing about whether the
			// display can wake: nothing is recorded, and the display is taken
			// as awake as a failed wake's is.
			c.log.Info(opDisplay, "the display wake was abandoned by its caller; nothing is recorded", dlog.Context{
				"trigger": trigger, "cause": ctxErr.Error()})
			c.displayAsleep = false
			return displayFailed(err.Error())
		}
		c.log.Error(opDisplay, "the display could not be woken from the quiet state's sleep", dlog.Context{
			"trigger": trigger, "cause": err.Error()})
		c.displayAsleep = false
		return displayFailed(err.Error())
	}
	c.displayAsleep = false
	c.log.Info(opDisplay, "the display was woken from the quiet state's sleep", dlog.Context{"trigger": trigger})
	return &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Woke{
		Woke: &persistentwifiv1.UpdatePersistentWifiModeDisplayWoke{},
	}}
}

// restoreLegacyDimLocked undoes a lid dim an earlier build left in force:
// the display is set back to the kept level and the level is forgotten. A
// level that cannot be read, set or cleared is recorded at ERROR and kept, so
// the next boot tries again; one whose step its caller abandoned is recorded
// at INFO (legacyDimAbandoned) and kept the same way. Caller holds mu.
func (c *Controller) restoreLegacyDimLocked(ctx context.Context) {
	level, ok, err := c.legacy.LidDimLevel(ctx)
	if err != nil {
		if c.legacyDimAbandoned(ctx, "read") {
			return
		}
		c.log.Error(opDisplay, "a lid dim an earlier build kept could not be read; the display is left as it is", dlog.Context{"cause": err.Error()})
		return
	}
	if !ok {
		return
	}
	fields := dlog.Context{"restore_level": level}
	if err := c.host.SetBrightness(ctx, level); errors.Is(err, errNoBrightness) {
		fields["cause"] = err.Error()
		c.log.Error(opDisplay, "a lid dim an earlier build left in force cannot be undone: the brightness tool is not installed; set the brightness by hand", fields)
		return
	} else if err != nil {
		if c.legacyDimAbandoned(ctx, "set") {
			return
		}
		fields["cause"] = err.Error()
		c.log.Error(opDisplay, "a lid dim an earlier build left in force could not be undone; it is tried again at the next boot", fields)
		return
	}
	if err := c.legacy.ClearLidDimLevel(ctx); err != nil {
		if c.legacyDimAbandoned(ctx, "clear") {
			return
		}
		fields["cause"] = err.Error()
		c.log.Error(opDisplay, "the display was set back from an earlier build's lid dim, but the kept level could not be cleared", fields)
		return
	}
	c.log.Info(opDisplay, "a lid dim an earlier build left in force was undone; the display sleeps for a closed lid from now on", fields)
}

// legacyDimAbandoned reports whether ctx ended, which makes the failed STEP
// of undoing an earlier build's lid dim one its caller abandoned (the daemon
// standing down mid-boot): it says nothing about whether the dim can be
// undone, so it is recorded at INFO with nothing kept, and the dim stays for
// the next boot.
func (c *Controller) legacyDimAbandoned(ctx context.Context, step string) bool {
	ctxErr := ctx.Err()
	if ctxErr == nil {
		return false
	}
	c.log.Info(opDisplay, "undoing an earlier build's lid dim was abandoned by its caller at its {step}; nothing is recorded",
		dlog.Context{"step": step, "cause": ctxErr.Error()})
	return true
}

func displayFailed(detail string) *persistentwifiv1.UpdatePersistentWifiModeDisplay {
	return &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Failed{
		Failed: &persistentwifiv1.UpdatePersistentWifiModeDisplayFailed{Detail: detail},
	}}
}

func displayUnchanged() *persistentwifiv1.UpdatePersistentWifiModeDisplay {
	return &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Unchanged{
		Unchanged: &persistentwifiv1.UpdatePersistentWifiModeDisplayUnchanged{},
	}}
}

// formatLevel spells a level as the brightness tool takes it: the shortest
// decimal.
func formatLevel(level float64) string { return strconv.FormatFloat(level, 'f', -1, 64) }
