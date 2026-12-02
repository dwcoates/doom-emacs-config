package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"slices"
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

// hotspotJoinBound bounds one hotspot join (Host.JoinHotspot): the helper's
// ask of the phone, its scan for the hotspot and its associate. Measured
// 2026-11-26 13:07:49-13:08:03 on this host, lid closed: the three took 14s
// together, the worst the failover has recorded (the associate alone 9.0s);
// the bound is three times that. The best case, 2026-11-30 10:53:30-10:53:37,
// was the ask 2.5s, the scan 3.9s and the associate 0.65s, 7.2s together. The
// helper bounds each of its steps inside it (wifi-helper/hotspot.swift's
// HotspotBounds).
const hotspotJoinBound = 42 * time.Second

// hotspotJoinMeasured is the join's measured worst healthy time
// hotspotJoinBound is sized from.
const hotspotJoinMeasured = "14s"

// knownJoinBound bounds one join of a known network (Host.JoinKnown): the
// helper's launch and its `networksetup -setairportnetwork`, which scans for
// the network and joins it with the credentials macOS holds (the helper's
// CoreWLAN associate with no password failed with tmpErr after 843ms and had
// dropped the hotspot, 2026-12-02 17:46:14, so it is not used). Its two steps are measured apart on this host: the
// helper's CoreWLAN scan for one network by name 4.1-4.2s (2026-11-26
// 13:04-13:07), and airportd's join of a saved network with the credentials
// it holds 0.57s to 9.9s over five auto-joins (2026-12-02 13:56-15:38,
// airportd's "AUTO-JOIN: Join SUCCEEDED (duration=...)"), the associate the
// networksetup asks airportd for. Together 14.1s at worst; the bound is three
// times that. networksetup's own time is not yet measured whole (no known join
// has succeeded): every known join's record keeps join_ms, which measures it.
// The helper bounds the join inside this bound (wifi-helper/hotspot.swift's
// HotspotBounds: knownJoin 35s).
const knownJoinBound = 42 * time.Second

// knownJoinMeasured is the known join's measured worst healthy time
// knownJoinBound is sized from.
const knownJoinMeasured = "14.1s"

// addressBound bounds the wait, once a network is joined, for the address it
// gives the Mac. Measured on this host from configd's "link ACTIVE" to "DHCP
// en0: BOUND": the hotspot 1.06s and 2.3s (2026-12-01), the known networks
// 0.99s to 2.15s over ten joins (2026-12-02 13:50-15:38); the bound is 2.6
// times the worst. macOS's own DHCP gives up at about 68s.
const addressBound = 6 * time.Second

// addressMeasured is the address's measured healthy time addressBound is
// sized from.
const addressMeasured = "2.3s"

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
	// hotspotOnOtherNetworkArm: the interface was on a network other than the
	// one the controller read it on when it chose the join, so nothing was
	// joined and nothing dropped (errOnOtherNetwork). A known join's outcome
	// takes the same arms.
	hotspotOnOtherNetworkArm hotspotOutcomeArm = "on_other_network"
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

// joinHotspot is the failover's hotspot join, bounded by hotspotJoinBound,
// leaving at most FROM (the network the attempt's survey read the interface
// on; empty, none). A failure to join is an outcome, never an error: the
// failover's retry schedule answers it.
func (c *Controller) joinHotspot(ctx context.Context, before reading, from string) hotspotStep {
	var step hotspotStep
	switch {
	case before.wifiErr != nil:
		step.outcome = hotspotFailed(c.cfg.Hotspot, "the Wi-Fi interface could not be read: "+before.wifiErr.Error())
	case before.device == "":
		step.outcome = hotspotOutcome{arm: hotspotNoWifiInterfaceArm}
	case sameNetwork(before.link.name, c.cfg.Hotspot):
		step.outcome = hotspotOutcome{arm: hotspotAlreadyJoinedArm, network: before.link.name}
	default:
		started := c.clock.Now()
		saved := c.hotspotSaved(ctx, before.device)
		bounded, cancel := context.WithTimeout(ctx, c.hotspotJoinBound)
		defer cancel()
		join, err := c.host.JoinHotspot(bounded, before.device, c.cfg.Hotspot, from)
		c.recordHelperNotStopped("hotspot", err)
		step = c.joinOutcome(ctx, join, err, bounded.Err() != nil && ctx.Err() == nil, "the hotspot join", c.hotspotJoinBound, hotspotJoinMeasured)
		defer c.recordJoinAftermath(ctx, before.device, started, saved, step.steps)
	}
	return step
}

// joinOutcome is THE ONE reading of a helper join's answer (JOIN, ERR) into
// its step, for the hotspot join and the known join alike: CUT when the
// join's BOUND (sized from MEASURED) cut it, a refusal for another network
// (errOnOtherNetwork), any other failure, or, once joined, the wait for the
// network's address (awaitAddress). WHAT names the join in a detail.
func (c *Controller) joinOutcome(ctx context.Context, join hotspotJoin, err error, cut bool, what string, bound time.Duration, measured string) hotspotStep {
	step := hotspotStep{steps: join.steps, cut: cut}
	switch {
	case cut:
		step.outcome = hotspotFailed(join.network, fmt.Sprintf("%s did not answer within %s (measured %s): %v", what, bound, measured, err))
	case errors.Is(err, errOnOtherNetwork):
		step.outcome = hotspotOutcome{arm: hotspotOnOtherNetworkArm, network: join.network, detail: err.Error()}
	case err != nil:
		step.outcome = hotspotFailed(join.network, err.Error())
	default:
		step.outcome = c.awaitAddress(ctx, join.network, step.steps)
	}
	return step
}

// awaitAddress waits, bounded by addressBound, for the network the Mac joined
// (NETWORK: the hotspot or a known one) to give it an address: the standing
// read as joined (probe). A JOIN IS ONLY A JOIN WITH AN ADDRESS (2026-12-01:
// the phone's hotspot took every association and answered no DHCP, and the
// failover recorded each as joined). Each read follows taking the network's
// change signal, so an address that comes between the two wakes the wait.
// STEPS gains whether the address came, the address, and how long it took.
func (c *Controller) awaitAddress(ctx context.Context, network string, steps dlog.Context) hotspotOutcome {
	bounded, cancel := context.WithTimeout(ctx, c.addressBound)
	defer cancel()
	start := c.clock.Now()
	for {
		changed := c.network()
		rd := c.host.Read(bounded)
		steps["address"] = rd.address
		dhcp := parseDHCP(rd.summary)
		steps["dhcp_state"], steps["dhcp_last_failure"] = dhcp.state, dhcp.lastFailure
		switch {
		case rd.wifiErr != nil:
			steps["address_came"] = false
			return hotspotFailed(network, fmt.Sprintf("the Mac joined %s, but the link could not be read: %v", network, rd.wifiErr))
		case rd.state.GetJoined() != nil:
			steps["address_came"], steps["address_ms"] = true, c.clock.Now().Sub(start).Milliseconds()
			return hotspotOutcome{arm: hotspotJoinedArm, network: network}
		}
		select {
		case <-changed:
		case <-bounded.Done():
			steps["address_came"] = false
			return hotspotFailed(network, fmt.Sprintf("the Mac joined %s, but it gave the Mac no address within %s (measured %s)",
				network, c.addressBound, addressMeasured))
		}
	}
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

// Expected times and bounds of a join's diagnostic reads. Measured
// 2026-12-01 16:10 on this host at load average 12: `networksetup
// -listpreferredwirelessnetworks en0` took 60ms at worst over five reads, and
// `log show` of configd's IPConfiguration lines over a 30s window 0.99s. Each
// bound is 2.5 times its measurement.
const (
	savedNetworksExpected = 60 * time.Millisecond
	savedNetworksBound    = 150 * time.Millisecond
	dhcpLogExpected       = 990 * time.Millisecond
	dhcpLogBound          = 2500 * time.Millisecond
)

// dhcpLogLines is how many of macOS's DHCP log lines a join's record keeps,
// the last ones, each cut at dhcpLogLineMax bytes: a hotspot that answers no
// DHCP logs about one line a second for each retry of its client.
const (
	dhcpLogLines   = 60
	dhcpLogLineMax = 240
)

// savedNetworks is THE ONE read of DEVICE's saved networks
// (Host.SavedNetworks), bounded by savedNetworksBound: for a join's record
// (hotspotSaved) and for the choice between known Wi-Fi and the hotspot. It
// runs off the lock.
func (c *Controller) savedNetworks(ctx context.Context, device string) ([]string, error) {
	var names []string
	err := boundedCall(ctx, c.savedNetworksBound, savedNetworksExpected, "the saved networks", func(bounded context.Context) error {
		var err error
		names, err = c.host.SavedNetworks(bounded, device)
		return err
	})
	return names, err
}

// hotspotSaved answers whether the configured hotspot is one of DEVICE's
// saved networks, for a join's record: true or false, or "unreadable" with
// why.
func (c *Controller) hotspotSaved(ctx context.Context, device string) dlog.Context {
	names, err := c.savedNetworks(ctx, device)
	if err != nil {
		return dlog.Context{"saved": "unreadable", "cause": err.Error()}
	}
	return dlog.Context{"saved": slices.ContainsFunc(names, func(n string) bool { return sameNetwork(n, c.cfg.Hotspot) })}
}

// recordJoinAftermath adds to a join's STEPS what stood around it: whether
// the configured hotspot was saved before the join (SAVED, hotspotSaved's
// answer then) and after it, and, when the Mac joined but no address came,
// macOS's own DHCP lines since the join STARTED.
func (c *Controller) recordJoinAftermath(ctx context.Context, device string, started time.Time, saved dlog.Context, steps dlog.Context) {
	for when, fields := range map[string]dlog.Context{"before": saved, "after": c.hotspotSaved(ctx, device)} {
		steps["hotspot_saved_"+when] = fields["saved"]
		if cause, ok := fields["cause"]; ok {
			steps["hotspot_saved_"+when+"_cause"] = cause
		}
	}
	if steps["address_came"] != false {
		return
	}
	var out string
	err := boundedCall(ctx, c.dhcpLogBound, dhcpLogExpected, "macOS's DHCP log", func(bounded context.Context) error {
		var err error
		out, err = c.host.DHCPLog(bounded, started)
		return err
	})
	if err != nil {
		steps["dhcp_log_cause"] = err.Error()
		return
	}
	steps["dhcp_log"] = lastLines(out, dhcpLogLines, dhcpLogLineMax)
}

// lastLines keeps OUT's last N non-empty lines, each cut at MAXBYTES bytes.
func lastLines(out string, n, maxBytes int) string {
	var lines []string
	for line := range strings.SplitSeq(strings.TrimSpace(out), "\n") {
		if line == "" {
			continue
		}
		if len(line) > maxBytes {
			line = line[:maxBytes]
		}
		lines = append(lines, line)
	}
	return strings.Join(lines[max(0, len(lines)-n):], "\n")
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
