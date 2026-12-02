package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"time"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"agent-repld/internal/dlog"
)

const opFailover = "daemon.persistentwifi.failover"

// tick is one beat of Run: read the standing, then hold the energy mode to
// the quiet state as it stands (holdEnergyLocked: a Low Power write or a
// restore that failed is retried; with neither owed nothing is written) and
// the Wi-Fi failover to the reading. The read and both decisions run under the
// one lock, so a beat never acts on a reading an Update changed underneath
// it; a failover attempt that is due then runs OFF the lock
// (attemptFailover).
func (c *Controller) tick(ctx context.Context) {
	c.mu.Lock()
	rd := c.readLocked(ctx)
	if ctx.Err() != nil {
		// An abandoned read says nothing about either fact (readLocked).
		c.mu.Unlock()
		return
	}
	if c.powerSource.kind == powerSourceAC {
		// AC power holds the mode on: a mode turned off outside agent-repl is
		// turned on again (holdModeLocked). On battery nothing is enforced.
		rd = c.holdModeLocked(ctx, rd, "beat")
	}
	c.holdEnergyLocked(ctx, rd.energy, "beat")
	if !c.quiet || rd.state.GetOn() == nil {
		// THE SWITCH NEVER OUTLIVES THE QUIET STATE OR THE MODE: the next
		// closed lid starts with nothing seen and nothing barred.
		c.resetSupersedeLocked()
	}
	attempt, due := c.failoverDueLocked(ctx, rd)
	watch, watchDue := c.watchDueLocked(ctx, rd)
	c.mu.Unlock()
	switch {
	case due:
		c.attemptFailover(attempt, rd)
	case watchDue:
		c.watchStep(watch, rd)
	}
}

// nextStepIn answers how long until the failover's or the hotspot watch's
// next step is due, whichever is sooner, and whether one is waiting at all.
func (c *Controller) nextStepIn() (time.Duration, bool) {
	retry, retrying := c.failoverRetryIn()
	watch, watching := c.watchIn()
	switch {
	case retrying && watching:
		return min(retry, watch), true
	case retrying:
		return retry, true
	}
	return watch, watching
}

// failoverRetryIn answers how long until the Wi-Fi failover's next step is
// due, and whether one is waiting at all: while a loss stands in the lid-closed
// quiet state, its retry interval running.
func (c *Controller) failoverRetryIn() (time.Duration, bool) {
	c.mu.Lock()
	defer c.mu.Unlock()
	if c.last == nil || !c.quiet {
		return 0, false
	}
	s := c.failover
	if !s.lost.IsZero() && !s.next.IsZero() && failoverWants(c.last) {
		return max(s.next.Sub(c.clock.Now()), 0), true
	}
	return 0, false
}

// failoverDueLocked is THE WI-FI FAILOVER's decision (owner rulings
// 2026-11-13 and 2026-11-14): while the lid-closed quiet state stands (the
// lid closed, the mode on), a Wi-Fi interface joined to nothing is brought
// back to a network at once: the configured hotspot (joinHotspotStep), unless
// a known network is in sight (chooseOnLoss, owner ruling 2026-12-02). A
// known network in sight is macOS's own auto-join to rejoin (owner ruling,
// 2026-11-26: macOS rejoined saved networks with the lid closed, while this
// daemon's own immediate rejoin of them fought it), until it has been in
// sight for more than supersedeAfter; then the failover joins it, never
// taking a network macOS joined meanwhile (Host.JoinKnown's guard). It
// answers the attempt that is due, if one is.
//
// IT NEVER POWER-CYCLES THE RADIO, and it never acts with the lid open. On
// 2026-11-13 a radio cycle 71ms into an ordinary network switch, with the lid
// open, cut the owner's connection twice; with the lid open macOS roams on its
// own and the owner is there to see it.
//
// A step that does not take is an outcome, never an error: the attempt is
// made again on the retry schedule (failoverBackoff), which backs off to once
// a minute after five minutes and never gives up while the loss lasts. Each
// distinct cause a step cannot take is recorded once per step (scanCause,
// failoverCause), and the failover's end is recorded when it made
// an attempt.
// Caller holds mu.
func (c *Controller) failoverDueLocked(ctx context.Context, rd reading) (failoverAttempt, bool) {
	if !c.quiet || !failoverWants(rd.state) {
		c.standDownFailoverLocked(rd)
		return failoverAttempt{}, false
	}
	now := c.clock.Now()
	if c.failover.lost.IsZero() {
		// THE FIRST ATTEMPT IS AT ONCE (owner ruling, 2026-11-14); a switch
		// macOS finishes by itself meanwhile is read again before the join
		// (joinHotspotStep), so the join never undoes it.
		c.failover.lost = now
		c.failover.next = now
		c.recordLossLocked(ctx, rd)
	}
	if !c.failover.due(now) {
		return failoverAttempt{}, false
	}
	c.failover.attempts++
	attempt := c.startAttemptLocked(ctx, c.failover.attempts, failoverWants, "failover")
	c.log.Info(opFailover, "a Wi-Fi failover attempt starts", dlog.Context{
		"device": rd.device, "attempt": attempt.number, "lost_for": now.Sub(c.failover.lost).String()})
	return attempt, true
}

// failoverAttempt is one failover attempt or hotspot watch scan in flight:
// its context, which leaving the quiet state cancels
// (abandonFailoverLocked), its number (zero for the watch's), the standing
// it acts on (failoverWants, watchWants), and which of the two runs it.
type failoverAttempt struct {
	ctx    context.Context
	cancel context.CancelFunc
	number int
	wants  func(*persistentwifiv1.PersistentWifiState) bool
	by     string
}

// startAttemptLocked is THE ONE start of a failover attempt or hotspot watch
// scan: its context, a child of CTX that leaving the quiet state cancels
// (failoverCancel, abandonFailoverLocked), NUMBER, the standing WANTS it
// acts on, and BY, which runs it. Caller holds mu.
func (c *Controller) startAttemptLocked(ctx context.Context, number int, wants func(*persistentwifiv1.PersistentWifiState) bool, by string) failoverAttempt {
	attemptCtx, cancel := context.WithCancel(ctx)
	c.failoverCancel = cancel
	return failoverAttempt{ctx: attemptCtx, cancel: cancel, number: number, wants: wants, by: by}
}

// endAttempt is THE ONE end of what startAttemptLocked started: its context
// cancelled, and nothing left for the quiet state to cancel. It takes the
// lock.
func (c *Controller) endAttempt(attempt failoverAttempt) {
	attempt.cancel()
	c.mu.Lock()
	defer c.mu.Unlock()
	c.failoverCancel = nil
}

// failoverStep is how one failover step ended.
type failoverStep int

const (
	// stepNotJoined: nothing was joined yet; the next step follows.
	stepNotJoined failoverStep = iota + 1
	// stepAbandoned: the quiet state ended or the daemon stood down
	// mid-attempt; nothing more is joined, and the schedule is left to the
	// next beat.
	stepAbandoned
)

// attemptFailover runs ATTEMPT OFF THE LOCK (2026-11-13: an attempt joining
// 116 saved networks one by one held the lock for six minutes, and the lid
// opening waited behind it, so the lid-closed quiet state kept every page
// view frozen six minutes after the owner opened the lid). Each step takes the
// lock only to read or record, so a lid fact lands between any two joins; each
// join first checks that the quiet state still stands (stillWanted); and
// leaving the quiet state cancels the attempt, which ends the join in flight.
func (c *Controller) attemptFailover(attempt failoverAttempt, rd reading) {
	defer c.endAttempt(attempt)
	survey, step := c.surveyAttempt(attempt, rd)
	if step == stepAbandoned {
		return
	}
	c.mu.Lock()
	view := c.observeKnownLocked(survey.scan, survey.scanErr, survey.saved, survey.savedErr, c.clock.Now())
	choice, due, why := chooseOnLoss(view)
	fields := view.fields()
	fields["attempt"], fields["choice"], fields["why"], fields["hotspot"] = attempt.number, string(choice), why, c.cfg.Hotspot
	c.log.Info(opFailover, "the Wi-Fi failover chose between known Wi-Fi and the hotspot", fields)
	if choice == lossWaitKnown {
		c.failover.failed(c.clock.Now())
		c.mu.Unlock()
		return
	}
	c.mu.Unlock()
	if choice == lossJoinKnown {
		c.joinKnownStep(attempt, rd, due, survey.from(), why)
		c.mu.Lock()
		defer c.mu.Unlock()
		if !c.failover.lost.IsZero() {
			// Not joined: the next attempt is on the retry schedule.
			c.failover.failed(c.clock.Now())
		}
		return
	}
	c.joinHotspotStep(attempt, rd, survey.from())
}

// attemptSurvey is what an attempt's survey read: its scan (nil when none was
// read, scanErr why) and the saved networks (savedErr why not).
type attemptSurvey struct {
	scan     *wifiScan
	scanErr  error
	saved    []string
	savedErr error
}

// from is the network the survey's scan read the interface on, which the
// attempt's join may leave: an active link with no address (2026-12-01); empty
// when it read none or no scan was read.
func (s attemptSurvey) from() string {
	if s.scan == nil {
		return ""
	}
	return s.scan.Current
}

// THE ATTEMPT'S SURVEY (owner request, 2026-11-20): every attempt, before
// either step, scans once and records what stood around it, never
// de-duplicated: whether the hotspot was in sight and how strong, Bluetooth's
// power (Instant Hotspot finds the phone over it), the lid, the display and
// the power. Seven days of hotspot joins failing with "Could not find
// network" said nothing of whether the phone was broadcasting, since the
// scans before them recorded only counts.

// Expected time and bound of one Bluetooth read (`system_profiler
// SPBluetoothDataType -json`). Measured 2026-11-20 19:20 on this host at load
// average 249: five reads took 449ms to 639ms. The bound is 2.5 times the
// worst.
const (
	bluetoothExpected = 640 * time.Millisecond
	bluetoothBound    = 1600 * time.Millisecond
)

// surveyAttempt is the attempt's survey: one scan and the saved networks
// (none when there is no Wi-Fi interface; a failed scan's cause recorded
// once) and its record. It runs off the lock.
func (c *Controller) surveyAttempt(attempt failoverAttempt, rd reading) (attemptSurvey, failoverStep) {
	ctx := attempt.ctx
	fields := dlog.Context{"attempt": attempt.number, "device": rd.device}
	var survey attemptSurvey
	var scan *wifiScan
	if rd.device == "" {
		fields["scan"] = "no_wifi_interface"
		survey.scanErr, survey.savedErr = errNoWifiInterface, errNoWifiInterface
	} else {
		if !c.stillWanted(attempt, "scan") {
			return survey, stepAbandoned
		}
		got, err := c.scanWifi(ctx)
		if ctx.Err() != nil {
			c.stillWanted(attempt, "scan")
			return survey, stepAbandoned
		}
		survey.saved, survey.savedErr = c.savedNetworks(ctx, rd.device)
		if ctx.Err() != nil {
			c.stillWanted(attempt, "saved_networks")
			return survey, stepAbandoned
		}
		c.mu.Lock()
		if err != nil {
			c.recordScanCauseLocked(err)
			fields["scan"], fields["scan_cause"] = "failed", err.Error()
			survey.scanErr = err
		} else {
			c.scanCause = ""
			fields["scan"], fields["visible"], fields["network_name"] = "read", len(got.Visible), got.Current
			scan = &got
			survey.scan = scan
		}
		c.mu.Unlock()
	}
	power, err := c.bluetoothPower(ctx)
	if ctx.Err() != nil {
		c.stillWanted(attempt, "bluetooth")
		return survey, stepAbandoned
	}
	fields["bluetooth_power"] = power
	if err != nil {
		fields["bluetooth_power_cause"] = err.Error()
	}
	for k, v := range hotspotSighting(c.cfg.Hotspot, scan) {
		fields[k] = v
	}
	c.mu.Lock()
	defer c.mu.Unlock()
	fields["lid"], fields["quiet"], fields["display_asleep"] = c.lid.name(), c.quiet, c.displayAsleep
	fields["display_cause"], fields["power_source"], fields["energy_mode"] = c.displayCause, c.powerSource.name(), rd.energy
	c.log.Info(opFailover, "a Wi-Fi failover attempt's survey: the hotspot's sighting, Bluetooth, the lid, the display and the power", fields)
	return survey, stepNotJoined
}

// errNoWifiInterface is a survey of a machine with no Wi-Fi interface: no
// scan and no saved networks were read.
var errNoWifiInterface = errors.New("persistentwifi: the machine has no Wi-Fi interface")

// bluetoothPower reads Bluetooth's power, bounded by bluetoothBound:
// "on", "off", or "unreadable" with why.
func (c *Controller) bluetoothPower(ctx context.Context) (string, error) {
	var power string
	err := boundedCall(ctx, c.bluetoothBound, bluetoothExpected, "the Bluetooth read", func(bounded context.Context) error {
		var err error
		power, err = c.host.BluetoothPower(bounded)
		return err
	})
	switch {
	case ctx.Err() != nil:
		return "", ctx.Err()
	case err != nil:
		return "unreadable", err
	}
	return power, nil
}

// boundedCall runs CALL bounded by BOUND. A call the bound cut while CTX
// itself still stood answers an error naming WHAT, the bound and the call's
// EXPECTED time; any other answer is CALL's own.
func boundedCall(ctx context.Context, bound, expected time.Duration, what string, call func(bounded context.Context) error) error {
	bounded, cancel := context.WithTimeout(ctx, bound)
	defer cancel()
	err := call(bounded)
	if bounded.Err() != nil && ctx.Err() == nil {
		return fmt.Errorf("%s did not answer within %s (expected %s): %w", what, bound, expected, bounded.Err())
	}
	return err
}

// hotspotSighting is the survey's say on HOTSPOT in SCAN: "visible" with the
// SSID as seen, its RSSI and channel; "not_visible"; or why it is unknown
// ("unscanned": no scan was read; "no_hotspot_configured").
func hotspotSighting(hotspot string, scan *wifiScan) dlog.Context {
	switch {
	case hotspot == "":
		return dlog.Context{"hotspot_sighting": "no_hotspot_configured"}
	case scan == nil:
		return dlog.Context{"hotspot": hotspot, "hotspot_sighting": "unscanned"}
	}
	seen, ok := scan.sighting(hotspot)
	if !ok {
		return dlog.Context{"hotspot": hotspot, "hotspot_sighting": "not_visible"}
	}
	fields := dlog.Context{"hotspot": hotspot, "hotspot_sighting": "visible", "hotspot_ssid": seen.SSID, "hotspot_rssi": seen.RSSI}
	if seen.Channel != nil {
		fields["hotspot_channel"] = *seen.Channel
	}
	return fields
}

// stillWanted reports whether ATTEMPT may make its next step: the daemon has
// not stood down, the quiet state stands, and the standing is still one the
// attempt acts on (attempt.wants). An attempt that may not is recorded as
// abandoned, naming the step it stopped before.
func (c *Controller) stillWanted(attempt failoverAttempt, step string) bool {
	c.mu.Lock()
	defer c.mu.Unlock()
	if attempt.ctx.Err() == nil && c.quiet && c.last != nil && attempt.wants(c.last) {
		return true
	}
	c.log.Info(opFailover, "a Wi-Fi failover attempt was abandoned: the quiet state ended, the mode changed or the daemon stood down", dlog.Context{
		"attempt": attempt.number, "by": attempt.by, "before": step, "quiet": c.quiet, "lid": c.lid.name()})
	return false
}

// abandonFailoverLocked cancels the failover attempt in flight, if one is,
// ending the join it is running. Caller holds mu.
func (c *Controller) abandonFailoverLocked() {
	if c.failoverCancel != nil {
		c.failoverCancel()
	}
}

// joinHotspotStep is the failover's step: join the configured hotspot,
// leaving at most FROM (attemptSurvey.from). A join that does not take, or a
// hotspot that is not configured, schedules the next attempt. It runs off
// the lock (attemptFailover).
func (c *Controller) joinHotspotStep(attempt failoverAttempt, rd reading, from string) {
	ctx := attempt.ctx
	if c.cfg.Hotspot == "" {
		c.mu.Lock()
		defer c.mu.Unlock()
		c.failover.failed(c.clock.Now())
		c.recordFailoverCause(errNoHotspot().Error(), func(cause string) {
			c.log.Error(opFailover, "Wi-Fi was lost with the lid closed, and no hotspot is configured to join",
				dlog.Context{"env": EnvHotspot, "cause": cause})
		})
		return
	}
	if !c.stillWanted(attempt, "hotspot_join") {
		return
	}
	rd, lost := c.stillLost(attempt)
	if !lost {
		return
	}
	c.log.Info(opFailover, "joining the hotspot after Wi-Fi was lost", dlog.Context{
		"hotspot": c.cfg.Hotspot, "device": rd.device, "attempt": attempt.number, "from": from,
	})
	start := c.clock.Now()
	step := c.joinHotspot(ctx, rd, from)
	outcome := step.outcome
	took := c.clock.Now().Sub(start)
	if ctx.Err() != nil {
		c.stillWanted(attempt, "hotspot_outcome")
		return
	}
	// EVERY HOTSPOT JOIN'S EXACT OUTCOME IS RECORDED (owner request,
	// 2026-11-20), whatever the de-duplicated cause record below says.
	c.log.Info(opFailover, "joined the hotspot, or tried to", hotspotJoinRecord(rd.device, attempt.number, c.cfg.Hotspot, step, took))
	c.mu.Lock()
	defer c.mu.Unlock()
	if outcome.arm == hotspotJoinedArm {
		after := c.readLocked(ctx)
		c.log.Info(opFailover, "the hotspot was joined after Wi-Fi was lost", dlog.Context{
			"hotspot": outcome.network, "wifi": wifiArm(after.state), "was": c.failoverCause,
			"attempts": attempt.number,
		})
		// THE HOTSPOT IS LEFT FOR KNOWN WI-FI (owner ruling, 2026-12-02,
		// superseding the 2026-11-18 "the hotspot stays"): macOS never leaves
		// a working network for a known one, lid open or closed, so the
		// hotspot watch (watchStep) joins a known network once it has been in
		// sight for more than supersedeAfter. The old reason, an idle hotspot
		// that stops broadcasting and cannot be rejoined, no longer holds: the
		// failover wakes the phone through sharingd.
		c.endFailoverLocked()
		return
	}
	if outcome.arm == hotspotOnOtherNetworkArm {
		// THE HELPER KEPT A NETWORK JOINED DURING THE JOIN (joinGuard): no
		// failure, so no cause; the next beat reads what was joined.
		c.log.Info(opFailover, "the interface was on another network when the hotspot join was to associate, so the hotspot was not joined",
			dlog.Context{"hotspot": c.cfg.Hotspot, "from": from, "cause": outcome.detail, "attempt": attempt.number})
		c.failover.failed(c.clock.Now())
		return
	}
	cause := string(outcome.arm)
	if outcome.arm == hotspotFailedArm {
		cause = outcome.detail
	}
	failedAt := c.clock.Now()
	every, backedOff := c.failover.failed(failedAt)
	// INFO, MARKED TRANSIENT: a hotspot that is out of sight or will not take
	// a join (the phone's hotspot off, the phone away, macOS's `tmpErr`) is
	// the machine's surroundings, which this daemon expects and cannot fix,
	// and the retry schedule answers it when the hotspot comes back
	// (2026-11-17 14:30: `Could not find network Dodge's iPhone.`).
	c.recordFailoverCause(cause, func(cause string) {
		c.log.Info(opFailover, "the hotspot could not be joined after Wi-Fi was lost; the failover is tried again on the retry schedule",
			dlog.AsTransient(dlog.Context{"hotspot": c.cfg.Hotspot, "outcome": string(outcome.arm), "cause": cause,
				"retry_every": every.String()}))
	})
	if backedOff {
		c.log.Info(opFailover, "the Wi-Fi failover backs off: it is now tried less often",
			dlog.Context{"hotspot": c.cfg.Hotspot, "retry_every": every.String(),
				"lost_for": failedAt.Sub(c.failover.lost).String(), "attempts": attempt.number})
	}
}

// stillLost reads the standing again right before the hotspot join and
// answers it, and whether Wi-Fi is still lost. THE JOIN NEVER UNDOES A
// NETWORK MACOS REJOINED (2026-11-26 13:08:04: an attempt whose survey began
// while the link was down joined the hotspot six seconds after the Mac was
// back on a network, and the join dropped it): a network joined meanwhile
// stands the failover down, recorded with what was joined. It takes the lock
// for the read alone.
func (c *Controller) stillLost(attempt failoverAttempt) (reading, bool) {
	c.mu.Lock()
	rd := c.readLocked(attempt.ctx)
	if attempt.ctx.Err() != nil {
		// An abandoned read says nothing about the link (readLocked).
		c.mu.Unlock()
		c.stillWanted(attempt, "hotspot_reread")
		return rd, false
	}
	defer c.mu.Unlock()
	if failoverWants(rd.state) {
		return rd, true
	}
	c.log.Info(opFailover, "Wi-Fi came back before the hotspot join, so the hotspot is not joined", dlog.Context{
		"attempt": attempt.number, "wifi": wifiArm(rd.state), "mode": modeArm(rd.state),
		"network_name": rd.state.GetJoined().GetNetworkName(), "lost_for": c.clock.Now().Sub(c.failover.lost).String(),
	})
	c.standDownFailoverLocked(rd)
	return rd, false
}

// hotspotJoinRecord is THE ONE record of a hotspot join: joinStepRecord, and
// the hotspot it named.
func hotspotJoinRecord(device string, attempt int, hotspot string, step hotspotStep, took time.Duration) dlog.Context {
	record := joinStepRecord(device, attempt, step, took)
	record["hotspot"] = hotspot
	return record
}

// joinStepRecord is the record every helper join keeps, the hotspot's and the
// known network's: the interface, the network it joined or tried, how long
// the join took and whether its bound cut it, whether it joined, the
// outcome's arm, its detail when it did not, and what each of the host's join
// steps took.
func joinStepRecord(device string, attempt int, step hotspotStep, took time.Duration) dlog.Context {
	outcome := step.outcome
	network, cause := "", ""
	switch outcome.arm {
	case hotspotJoinedArm:
		network = outcome.network
	case hotspotFailedArm, hotspotOnOtherNetworkArm:
		network, cause = outcome.network, outcome.detail
	default:
		cause = string(outcome.arm)
	}
	record := dlog.Context{"device": device, "network": network, "took_ms": took.Milliseconds(), "took_bound": step.cut,
		"joined": cause == "", "attempt": attempt, "outcome": string(outcome.arm)}
	for k, v := range step.steps {
		record[k] = v
	}
	if cause != "" {
		record["error"] = cause
	}
	return record
}

// endFailoverLocked clears the failover once a step joined a network: its
// schedule restarts from nothing on the next loss. Caller holds mu.
func (c *Controller) endFailoverLocked() {
	c.failoverCause = ""
	c.failover = failoverSchedule{}
}

// recordLossLocked is THE RECORD OF A LOSS: once per loss, at the beat that
// first finds Wi-Fi lost with the mode on, it records what the machine stood at
// when the link dropped, so a loss nobody saw says whether macOS powered the
// radio down or only disassociated it: the radio's power, the link summary
// ipconfig gave, the address the link held (an active link with no routable
// address is a loss), the lid, the quiet state, the display and the energy
// mode. A radio power that cannot be read is named in the record with its
// cause, since the record is the only place the loss is seen. Caller holds mu.
func (c *Controller) recordLossLocked(ctx context.Context, rd reading) {
	fields := dlog.Context{
		"device": rd.device, "link_active": rd.link.joined, "address": rd.address, "link_summary": strings.TrimSpace(rd.summary),
		"lid": c.lid.name(), "quiet": c.quiet, "display_asleep": c.displayAsleep,
		"display_cause": c.displayCause, "energy_mode": rd.energy,
	}
	// A loss is a read Wi-Fi standing (failoverWants), so the interface was
	// read; only a machine with none has no radio to ask.
	if rd.device == "" {
		fields["radio_power"] = "no_wifi_interface"
	} else if power, err := c.host.RadioPower(ctx, rd.device); err != nil {
		fields["radio_power"] = "unreadable"
		fields["radio_power_cause"] = err.Error()
	} else {
		fields["radio_power"] = power
	}
	c.log.Info(opFailover, "Wi-Fi was lost with persistent wifi on", fields)
}

// standDownFailoverLocked ends the failover once the mode is off or a network
// is joined, or the lid opens: its schedule restarts from nothing on the next
// loss, and its end is recorded when it made an attempt or something stood
// against it. Caller holds mu.
func (c *Controller) standDownFailoverLocked(rd reading) {
	switch {
	case c.failoverCause != "" || c.failover.attempts > 0:
		c.log.Info(opFailover, "the Wi-Fi failover stood down: a network is joined, the lid opened or the mode is off",
			dlog.Context{"wifi": wifiArm(rd.state), "mode": modeArm(rd.state), "quiet": c.quiet,
				"network_name": rd.state.GetJoined().GetNetworkName(),
				"was":          c.failoverCause, "attempts": c.failover.attempts})
	}
	c.endFailoverLocked()
}

// recordFailoverCause records the hotspot step's cause (recordStandingCause).
func (c *Controller) recordFailoverCause(cause string, record func(cause string)) {
	c.recordStandingCause(&c.failoverCause, cause, record)
}

// recordStandingCause hands a NEW cause to record and keeps it as the one
// standing in *standing; a cause already standing is recorded at DEBUG only,
// so a step out of reach for an hour is one warning and not one per attempt.
func (c *Controller) recordStandingCause(standing *string, cause string, record func(cause string)) {
	if cause == *standing {
		c.log.Debug(opFailover, "a Wi-Fi failover step still cannot take", dlog.Context{"cause": cause})
		return
	}
	record(cause)
	*standing = cause
}

// failoverWants answers whether a standing is one the failover acts on: the
// mode on and no network joined.
func failoverWants(s *persistentwifiv1.PersistentWifiState) bool {
	return s.GetOn() != nil && s.GetNotJoined() != nil
}

// failoverBackoff is the Wi-Fi failover's retry schedule: a failed attempt that
// ends less than `until` after Wi-Fi was lost is tried again `every` later, and
// one that ends later is tried again failoverRetryAfterBackoff later, for as
// long as Wi-Fi stays lost with the mode on. It never gives up: a give-up after
// three hours left the machine offline for hours on 2026-11-12, and an attempt
// a minute costs a few joins that disconnect nothing.
var failoverBackoff = []struct{ until, every time.Duration }{
	{until: 5 * time.Minute, every: 5 * time.Second},
}

// failoverRetryAfterBackoff is the retry interval once every tier of
// failoverBackoff has passed.
const failoverRetryAfterBackoff = time.Minute

// failoverRetryEvery answers how long after a failed attempt that ended `lost`
// after Wi-Fi was lost the next attempt waits.
func failoverRetryEvery(lost time.Duration) time.Duration {
	for _, tier := range failoverBackoff {
		if lost < tier.until {
			return tier.every
		}
	}
	return failoverRetryAfterBackoff
}

// failoverSchedule is one loss's retries. The zero value is a failover
// standing down: the next beat that wants it starts the loss (failoverDueLocked
// sets lost) and attempts at once.
type failoverSchedule struct {
	// lost is when the failover first found Wi-Fi lost; zero before.
	lost time.Time
	// next is the earliest instant the next step may start.
	next time.Time
	// every is the retry interval the last failure set.
	every time.Duration
	// attempts counts the attempts run since the loss.
	attempts int
}

// due answers whether a beat at now runs the failover's next step. The beat
// that first found the loss set next to the end of its grace.
func (s *failoverSchedule) due(now time.Time) bool {
	return !now.Before(s.next)
}

// failed schedules the attempt after one that failed at `at`, answering the
// retry interval and whether it grew.
func (s *failoverSchedule) failed(at time.Time) (time.Duration, bool) {
	every := failoverRetryEvery(at.Sub(s.lost))
	backedOff := s.every != 0 && every != s.every
	s.every = every
	s.next = at.Add(every)
	return every, backedOff
}
