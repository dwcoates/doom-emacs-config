package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"regexp"
	"strings"
	"time"

	"agent-repld/internal/dlog"
)

// THE WI-FI SCAN (owner ruling, 2026-11-14): the failover joins only networks
// macOS knows that are visible now, then the hotspot. macOS names Wi-Fi
// networks only to an app allowed Location Services (`ipconfig` and
// `system_profiler` print "<redacted>"), so the names come from agent-repl's
// Wi-Fi helper app (wifi-helper/), launched with `open` so the permission is
// the helper's own, and answering in a file, since `open` hands back no
// output.

// scanBound bounds one scan: the helper's launch, its wait for the client
// seat (wifi-helper/seats.swift) behind at most one scan ahead of it, and its
// own CoreWLAN scan. One scan measured 3.9s (2026-11-14, `open -W` of the
// helper on this host, lid open), so two back to back are 7.8s; the bound is
// 2.5 times that. The helper bounds its own seat wait inside it (seatBound,
// 9s), so a helper always answers before this bound cuts it.
const scanBound = 20 * time.Second

// scanMeasured is the scan's measured healthy time scanBound is sized from.
const scanMeasured = "7.8s"

// wifiScan is the helper's answer (wifi-helper/main.swift's Answer).
type wifiScan struct {
	// Authorization is the helper's Location Services standing:
	// "authorized", or why it names no networks ("not_determined",
	// "denied", "restricted", or "awaiting_owner": an ask holds the helper's
	// one Location Services seat, waiting on the owner's answer).
	Authorization string `json:"authorization"`
	// Current is the joined network's name; empty while none is joined or
	// names are not readable.
	Current string `json:"current"`
	// Visible is every network the scan saw, strongest first.
	Visible []visibleNetwork `json:"visible"`
	// StandingMs is how long Location Services took to tell the helper its
	// standing, nil when the helper never heard it: the measurement the
	// helper's standing bound is sized from.
	StandingMs *int64 `json:"standing_ms"`
	// Error is why the scan itself failed, when it did.
	Error string `json:"error"`
	// WaitLost is `open -W`'s failure to wait on a helper that had already
	// answered and exited (darwinHost.Scan); empty when the wait held.
	WaitLost string `json:"-"`
}

// visibleNetwork is one network a scan saw.
type visibleNetwork struct {
	SSID string `json:"ssid"`
	RSSI int    `json:"rssi"`
	// Channel is the strongest sighting's channel; nil when the helper
	// named none.
	Channel *int `json:"channel"`
}

// authorized reports whether the scan could name networks.
func (s wifiScan) authorized() bool { return s.Authorization == "authorized" }

// sighting answers the scan's network named NAME (sameNetwork), and whether
// the scan saw one.
func (s wifiScan) sighting(name string) (visibleNetwork, bool) {
	for _, v := range s.Visible {
		if sameNetwork(v.SSID, name) {
			return v, true
		}
	}
	return visibleNetwork{}, false
}

// errScanUnauthorized is a scan whose helper is not allowed Location
// Services, so it names no network: only the owner can allow it.
var errScanUnauthorized = errors.New("agent-repl's Wi-Fi helper is not allowed Location Services, so no network can be named")

// unauthorizedRemedy is what the owner does to allow the helper Location
// Services from STANDING. The remedy turns on the standing (2026-11-16): a
// helper macOS never asked about is not listed in System Settings, so only
// the helper's own prompt can allow it, while one the owner denied is
// allowed only in System Settings.
func unauthorizedRemedy(standing string) string {
	if standing == standingNotDetermined {
		return "macOS never asked about it, so it is not yet listed in System Settings; allow it in the Location Services prompt agent-repl asks macOS to show, or run `bin/requirements.sh install` to ask again"
	}
	return "allow it in System Settings > Privacy & Security > Location Services"
}

// unauthorizedScan is errScanUnauthorized for a scan whose helper's standing
// is STANDING, naming the standing and its remedy.
func unauthorizedScan(standing string) error {
	return fmt.Errorf("%w; %s (its standing: %s)", errScanUnauthorized, unauthorizedRemedy(standing), standing)
}

// helperWait says whether a helper launch waits for the helper to exit.
type helperWait bool

const (
	// helperWaits is a verb whose answer the launch waits for (`open -W`).
	helperWaits helperWait = true
	// helperLeftRunning is a verb that waits on the owner, launched and left.
	helperLeftRunning helperWait = false
)

// The helper's verbs (wifi-helper/main.swift).
const (
	verbScan      = "scan"
	verbAuthorize = "authorize"
	verbHotspot   = "hotspot"
	verbJoin      = "join"
)

// helperLaunch is the one argv that runs the Wi-Fi helper's VERB with FLAGS,
// answering in OUT: a fresh instance (-n) in the background (-g), launched by
// `open` so macOS attributes the permission to the helper's own bundle.
func helperLaunch(tools Tools, wait helperWait, verb, out string, flags ...string) []string {
	argv := []string{tools.Open}
	if wait {
		argv = append(argv, "-W")
	}
	argv = append(argv, "-n", "-g", "-a", tools.WifiApp, "--args", verb)
	argv = append(argv, flags...)
	return append(argv, "--out", out)
}

// scanWifi runs one scan, bounded by scanBound. A scan that could not run,
// did not answer in time, failed, or names no network for want of the
// permission is an error naming why. It runs OFF the lock.
func (c *Controller) scanWifi(ctx context.Context) (wifiScan, error) {
	bounded, cancel := context.WithTimeout(ctx, c.scanBound)
	defer cancel()
	start := c.clock.Now()
	scan, err := c.host.Scan(bounded)
	c.recordHelperNotStopped("scan", err)
	took := c.clock.Now().Sub(start)
	switch {
	case ctx.Err() != nil:
		return wifiScan{}, ctx.Err()
	case bounded.Err() != nil:
		return wifiScan{}, fmt.Errorf("the Wi-Fi scan did not answer within %s (measured %s): %w", c.scanBound, scanMeasured, bounded.Err())
	case err != nil:
		if scan.Authorization == standingNotDetermined {
			c.askAuthorization(ctx)
		}
		return scan, err
	}
	// AN ALLOWED STANDING ENDS THE ASK: a deploy that installs a rebuilt
	// helper re-signs it, macOS may forget the answer, and the next
	// not_determined is asked for again.
	c.mu.Lock()
	c.authorizeAsked = false
	c.mu.Unlock()
	// INFO, so every scan's standing time is kept: the helper's standing
	// bound is sized from it under the host's real load (2026-11-18, the
	// 40ms bound measured idle ran out during a deploy).
	c.log.Info(opFailover, "scanned the visible Wi-Fi networks", scanContext(scan, took))
	return scan, nil
}

// standingNotDetermined is the helper's standing while the owner was never
// asked: macOS shows its Location Services prompt only to an app that asks.
const standingNotDetermined = "not_determined"

// askAuthorization asks macOS, once per standing never asked for, to show the owner the helper's
// Location Services prompt, through the helper's authorize verb
// (wifi-helper/main.swift).
//
// A STANDING NO ONE WAS ASKED FOR IS ASKED FOR HERE. The installer asks once
// (bin/requirements.sh, install_location_permission), but macOS forgets an ad
// hoc signed helper's answer when a rebuild re-signs it, and nothing asked
// again: on 2026-11-16 every failover scan reported not_determined and no
// prompt was ever shown. The verb waits for the owner's answer, unbounded, so
// it is launched without -W and left running; the launch itself is bounded by
// scanBound, which a scan's whole launch and scan fit inside. Asked once
// until a scan hears the helper allowed, because a waiting prompt is not
// asked for twice. It runs OFF the lock.
func (c *Controller) askAuthorization(ctx context.Context) {
	c.mu.Lock()
	if c.authorizeAsked {
		c.mu.Unlock()
		return
	}
	c.authorizeAsked = true
	c.mu.Unlock()
	bounded, cancel := context.WithTimeout(ctx, c.scanBound)
	defer cancel()
	fields, err := c.host.AskScanPermission(bounded)
	if err != nil {
		c.log.Error(opFailover, "could not ask macOS for the Wi-Fi helper's Location Services permission", dlog.WithCause(fields, err))
		return
	}
	c.log.Info(opFailover, "asked macOS for the Wi-Fi helper's Location Services permission; its prompt waits for the owner", fields)
}

// Expected time and bound of pkillHelper's pkill, spawned the way the daemon
// spawns it. The live daemon deploys on the same host the merge queue's test
// gate runs on, so the healthy worst case is the one under that gate's load.
// Measured 2026-11-17 19:07 in the gate's full run of the selected suites
// (8 slots, 1146s of cpu in 180s): the deploy timed this stop of a one-line
// fake pkill at 200ms, and the daemon's 259 spawns of a fake git across that
// run's kept artifacts had a p99 of 78ms and a worst of 91ms. The expected
// time is the 200ms the gate measured, and the bound 2.5 times it. The
// earlier 140ms bound, measured 2026-11-16 at load average 4 to 6 (1500
// pkills, worst 56ms), fired under that gate.
const (
	pkillHelperExpected = 200 * time.Millisecond
	pkillHelperBound    = 500 * time.Millisecond
)

// StopAsks stops every authorize ask of the helper app installed in TOOLS
// (TOOLS.WifiApp) that is still running, and reports whether one was. The
// deploy calls it once it installed a rebuilt helper: an ask waits on the
// owner unbounded and holds the bundle's one Location Services client, so an
// ask of the build the install replaced (whose answer would go to the old
// signature) kept every scan of the installed build from hearing its
// standing (2026-11-16 02:53). The next scan asks again, from the installed
// helper. A scan is never stopped: it ends on its own within scanBound.
func StopAsks(ctx context.Context, r Runner, tools Tools) (bool, error) {
	return pkillHelper(ctx, r, tools, "asks", verbAuthorize, "( |$)")
}

// pkillHelper is THE ONE stop of Wi-Fi helper processes: `pkill -f` of the
// helper executable installed in TOOLS (TOOLS.WifiApp) running VERB, the rest
// of its argv matching TAIL (a regexp), bounded by pkillHelperBound. It
// reports whether one was running; WHAT names the processes in an error.
func pkillHelper(ctx context.Context, r Runner, tools Tools, what, verb, tail string) (bool, error) {
	bounded, cancel := context.WithTimeout(ctx, pkillHelperBound)
	defer cancel()
	exe := filepath.Join(tools.WifiApp, wifiAppExecutable)
	pattern := "^" + regexp.QuoteMeta(exe) + " " + verb + tail
	out, code, err := r.Run(bounded, runDir, []string{tools.Pkill, "-f", pattern})
	switch {
	case bounded.Err() != nil:
		return false, fmt.Errorf("pkill of the Wi-Fi helper's %s did not end within %s (expected %s): %w", what, pkillHelperBound, pkillHelperExpected, bounded.Err())
	case err != nil:
		return false, fmt.Errorf("pkill could not be run: %w", err)
	case code == 0:
		return true, nil
	case code == 1:
		// pkill answers 1 when nothing matched: no such helper was running.
		return false, nil
	default:
		return false, fmt.Errorf("pkill exited %d: %s", code, strings.TrimSpace(out))
	}
}

// recordScanCauseLocked records a scan's failure once per distinct cause
// (recordStandingCause), at ERROR: a failover that cannot see which networks
// are visible joins only the hotspot. Caller holds mu.
func (c *Controller) recordScanCauseLocked(err error) {
	c.recordStandingCause(&c.scanCause, err.Error(), func(cause string) {
		c.log.Error(opFailover, "the visible Wi-Fi networks could not be read; only the hotspot can be joined", dlog.Context{"cause": cause})
	})
}

// scanContext is the record of one answered scan: what it saw, how long it
// took, and how long the helper waited on its Location Services standing.
func scanContext(scan wifiScan, took time.Duration) dlog.Context {
	ctx := dlog.Context{"visible": len(scan.Visible), "joined_named": scan.Current != "", "took_ms": took.Milliseconds()}
	if scan.StandingMs != nil {
		ctx["standing_ms"] = *scan.StandingMs
	}
	if scan.WaitLost != "" {
		ctx["launch_wait_lost"] = scan.WaitLost
	}
	return ctx
}
