package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"time"

	"agentrepl/logging/hostpower"

	"agent-repld/internal/dlog"
	"agent-repld/internal/usersetup"
)

// energyModeLowPower is `pmset -a powermode`'s Low Power Mode, which the
// lid-closed quiet state runs; leaving it restores whatever mode was in use
// before (energy.go). The sudoers grant names `powermode 0`, `1` and `2`.
const energyModeLowPower = hostpower.EnergyModeLowPower

// energyModeHighPower is High Power Mode, which the quiet state runs on AC
// power.
const energyModeHighPower = hostpower.EnergyModeHighPower

// powerSettings are the three `pmset -a` settings the mode writes, in order:
// sleep disabled outright, the network kept up over sleep, and wake on network
// access. The sudoers grant names each of these exact invocations.
var powerSettings = []string{"disablesleep", "networkoversleep", "womp"}

// errNoHotspot is THE ONE configuration fault of a host that named no hotspot:
// a user-setup error naming the variable, for every step that needs the
// hotspot.
func errNoHotspot() error {
	return usersetup.Errorf("persistentwifi: no hotspot is configured; set %s to the phone hotspot's name", EnvHotspot)
}

// hotspotJoinBound bounds one hotspot join (Host.JoinHotspot). Measured
// 2026-11-26 13:07:49-13:08:03 on this host, lid closed: the helper's ask of
// the phone, its scan for the hotspot and its join took 14s together; the
// bound is three times that. The helper bounds each of its steps inside it
// (wifi-helper/hotspot.swift's HotspotBounds).
const hotspotJoinBound = 42 * time.Second

// hotspotJoinMeasured is the join's measured healthy time hotspotJoinBound is
// sized from.
const hotspotJoinMeasured = "14s"

// hotspotOutcome is how one failover hotspot join ended. THE ARM IS THE
// OUTCOME; network and detail are set only by the arms that name them.
type hotspotOutcome struct {
	arm hotspotOutcomeArm
	// network is the hotspot's network name: the one joined, already joined,
	// or tried.
	network string
	// detail is why a failed join did not take.
	detail string
}

// hotspotOutcomeArm names how a hotspot join ended, as its records spell it.
type hotspotOutcomeArm string

const (
	// hotspotJoinedArm: the machine joined the hotspot.
	hotspotJoinedArm hotspotOutcomeArm = "joined"
	// hotspotAlreadyJoinedArm: the machine was already on the hotspot.
	hotspotAlreadyJoinedArm hotspotOutcomeArm = "already_joined"
	// hotspotNoWifiInterfaceArm: the machine has no Wi-Fi interface.
	hotspotNoWifiInterfaceArm hotspotOutcomeArm = "no_wifi_interface"
	// hotspotFailedArm: the join was attempted and did not take.
	hotspotFailedArm hotspotOutcomeArm = "failed"
)

// hotspotFailed is a failed join of NETWORK, for DETAIL.
func hotspotFailed(network, detail string) hotspotOutcome {
	return hotspotOutcome{arm: hotspotFailedArm, network: network, detail: detail}
}

// hotspotStep is a hotspot join's say: its outcome, what the host's join
// steps took, and whether hotspotJoinBound cut the join.
type hotspotStep struct {
	outcome hotspotOutcome
	steps   dlog.Context
	cut     bool
}

// joinHotspot is the failover's hotspot join, bounded by hotspotJoinBound. A
// failure to join is an outcome, never an error: the failover's retry
// schedule answers it.
func (c *Controller) joinHotspot(ctx context.Context, before reading) hotspotStep {
	var step hotspotStep
	switch {
	case before.wifiErr != nil:
		step.outcome = hotspotFailed(c.cfg.Hotspot, "the Wi-Fi interface could not be read: "+before.wifiErr.Error())
	case before.device == "":
		step.outcome = hotspotOutcome{arm: hotspotNoWifiInterfaceArm}
	case sameNetwork(before.link.name, c.cfg.Hotspot):
		step.outcome = hotspotOutcome{arm: hotspotAlreadyJoinedArm, network: before.link.name}
	default:
		bounded, cancel := context.WithTimeout(ctx, c.hotspotJoinBound)
		defer cancel()
		join, err := c.host.JoinHotspot(bounded, before.device, c.cfg.Hotspot)
		c.recordHelperNotStopped("hotspot", err)
		step.steps, step.cut = join.steps, bounded.Err() != nil && ctx.Err() == nil
		switch {
		case step.cut:
			step.outcome = hotspotFailed(join.network, fmt.Sprintf("the hotspot join did not answer within %s (measured %s): %v",
				c.hotspotJoinBound, hotspotJoinMeasured, err))
		case err != nil:
			step.outcome = hotspotFailed(join.network, err.Error())
		default:
			step.outcome = hotspotOutcome{arm: hotspotJoinedArm, network: join.network}
		}
	}
	return step
}

// apostrophes folds the apostrophe spellings a network name takes -- the ASCII
// one, and the curly right and left single quotation marks an iPhone and an
// autocorrecting keyboard write -- onto one, for comparison only.
var apostrophes = strings.NewReplacer("\u2019", "'", "\u2018", "'")

// sameNetwork is THE ONE comparison of two network names: equal once their
// apostrophe spellings are folded together. The join, the "already joined"
// check and the "still on the hotspot" check all ask it, so they cannot
// disagree about which network the hotspot is.
func sameNetwork(a, b string) bool {
	return a != "" && apostrophes.Replace(a) == apostrophes.Replace(b)
}

// recordHelperNotStopped records, at ERROR, a Wi-Fi helper launch (VERB)
// whose wait ended and whose helper could not be stopped (errHelperNotStopped
// in ERR), so it may still act on the network unasked. Every other error is
// its caller's to record.
func (c *Controller) recordHelperNotStopped(verb string, err error) {
	if errors.Is(err, errHelperNotStopped) {
		c.log.Error(opFailover, "an abandoned Wi-Fi helper could not be stopped; it may still act on the network",
			dlog.Context{"verb": verb, "cause": err.Error()})
	}
}

// withNote appends a note to a failure's detail, when there is one.
func withNote(detail, note string) string {
	if note == "" {
		return detail
	}
	return detail + " (" + note + ")"
}

// pmsetWrite is THE ONE privileged power write: `sudo -n pmset -a <setting>
// <value>`, the exact shape every line of the sudoers grant names. The error
// names the invocation.
func pmsetWrite(ctx context.Context, r Runner, tools Tools, setting, value string) error {
	if _, err := run(ctx, r, tools.Sudo, "-n", tools.Pmset, "-a", setting, value); err != nil {
		return fmt.Errorf("pmset -a %s %s: %w", setting, value, err)
	}
	return nil
}
