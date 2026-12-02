package persistentwifi

import (
	"context"
	"fmt"
	"slices"
	"strings"
	"time"

	"agentrepl/logging/logsite"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"agent-repld/internal/dlog"
)

// KNOWN WI-FI SUPERSEDES THE HOTSPOT (owner ruling, 2026-12-02). With the lid
// closed and the mode on, a known network (one in macOS's preferred list,
// Host.SavedNetworks, other than the hotspot) wins over the phone hotspot:
//
//   - An attempt of the failover never joins the hotspot while a known
//     network is in sight. It leaves the network to macOS's auto-join until
//     the network has been in sight for over supersedeAfter, then joins it
//     itself (chooseOnLoss).
//   - While the Mac is on the hotspot, the hotspot watch scans every
//     hotspotWatchEvery and joins a known network once it has been in sight
//     for over supersedeAfter, continuously (watchStep). This supersedes the
//     2026-11-18 ruling that the hotspot stays while the lid is closed: its
//     reason, an idle hotspot that stops broadcasting and cannot be rejoined,
//     no longer holds, because the failover wakes the phone through sharingd
//     (section 14 of docs/protobuf-design/persistent-wifi.md). macOS itself
//     never leaves a working network for a known one (2026-12-02: the Mac
//     stayed on the hotspot with 282 Burger Guest saved, set to auto-join and
//     in range).
//   - Every join, the hotspot's and the known network's, names the network
//     the controller read the interface on when it chose the join, and the
//     helper associates only while the interface is still on it or on none
//     (Host.JoinHotspot's guard, wifi-helper/hotspot.swift's joinGuard).
//
// THE END STATE IS THE KNOWN NETWORK WHATEVER THE INTERLEAVING. A known
// network in sight before an attempt's survey: the hotspot is never joined
// (IMPOSSIBLE, the survey's own scan decides). One macOS joins during the
// hotspot join's wake or scan: the helper's guard keeps it and joins nothing
// (IMPOSSIBLE for a join macOS finished before the guard's last check). One
// that comes into sight after the survey, or a join macOS makes between the
// guard's last check and the associate (only UNLIKELY: microseconds): the Mac
// lands on the hotspot, and the watch leaves it for the known network once it
// has been in sight for over supersedeAfter.
//
// NO PING-PONG (the hysteresis). A known join that does not take (the helper
// fails, or no address comes within addressBound) BARS that network: it is
// never chosen again, by the switch or as a reason to keep off the hotspot,
// until a scan finds it out of sight or the quiet state ends. The failover's
// loss handling then takes the Mac back to the hotspot, and the barred
// network's sighting no longer holds it off. A network that comes back into
// sight after leaving starts a new supersedeAfter wait.

// supersedeAfter is how long a known network must have been in sight,
// continuously, before agent-repl joins it (owner ruling, 2026-12-02: "more
// than 30 seconds"): a network the scans see for EXACTLY this long is not yet
// due.
const supersedeAfter = 30 * time.Second

// hotspotWatchEvery is the hotspot watch's scan cadence: every scan that sees a
// known network extends its time in sight, so a known network in sight is
// joined at the first scan past supersedeAfter, at most this much later.
const hotspotWatchEvery = 10 * time.Second

// knownSightings is what the scans while the quiet state stands saw of the
// known networks. The zero value has seen nothing.
type knownSightings struct {
	// since is when each known network's unbroken run in sight began: the
	// first scan of the run that saw it. A scan that does not see it, or a
	// scan that could not be read, ends the run.
	since map[string]time.Time
	// barred names each known network whose known join did not take, with
	// why: it is not chosen until a scan finds it out of sight or the quiet
	// state ends.
	barred map[string]string
}

// knownSighting is one known network a scan saw: its name as seen, its
// strength, how long it has been in sight, and why it is barred (empty when
// it is not).
type knownSighting struct {
	ssid    string
	rssi    int
	inSight time.Duration
	barred  string
}

// due reports whether agent-repl joins the sighting now: in sight for more
// than supersedeAfter and not barred.
func (s knownSighting) due() bool { return s.barred == "" && s.inSight > supersedeAfter }

// knownView is a scan's say on the known networks: every one in sight,
// strongest first, or why none can be named.
type knownView struct {
	sightings []knownSighting
	// unread is why the scan or the saved list could not be read; empty when
	// both were.
	unread string
}

// held answers the known networks in sight that are not barred: the ones that
// keep the failover off the hotspot.
func (v knownView) held() []knownSighting {
	return slices.DeleteFunc(slices.Clone(v.sightings), func(s knownSighting) bool { return s.barred != "" })
}

// due answers the strongest known network in sight that is due, and whether
// one is.
func (v knownView) due() (knownSighting, bool) {
	for _, s := range v.sightings {
		if s.due() {
			return s, true
		}
	}
	return knownSighting{}, false
}

// fields is the view's say in a record: every known network in sight with
// its time in sight, and the barred ones with why.
func (v knownView) fields() dlog.Context {
	if v.unread != "" {
		return dlog.Context{"known_in_sight": "unread", "known_unread_cause": v.unread}
	}
	sighted, barred := make([]string, 0, len(v.sightings)), []string{}
	for _, s := range v.sightings {
		sighted = append(sighted, fmt.Sprintf("%s (%s, %d dBm)", s.ssid, s.inSight, s.rssi))
		if s.barred != "" {
			barred = append(barred, s.ssid+": "+s.barred)
		}
	}
	return dlog.Context{"known_in_sight": strings.Join(sighted, "; "), "known_barred": strings.Join(barred, "; ")}
}

// knownNetworks reads DEVICE's saved networks, bounded by savedNetworksBound,
// for the choice between known Wi-Fi and the hotspot. It runs off the lock.
func (c *Controller) knownNetworks(ctx context.Context, device string) ([]string, error) {
	var names []string
	err := boundedCall(ctx, c.savedNetworksBound, savedNetworksExpected, "the saved networks", func(bounded context.Context) error {
		var err error
		names, err = c.host.SavedNetworks(bounded, device)
		return err
	})
	return names, err
}

// observeKnownLocked takes one scan of the known networks at NOW: SCAN (nil
// when it could not be read, SCANERR why) and the SAVED networks (SAVEDERR
// why not). A known network in sight starts or extends its run; one out of
// sight ends its run and lifts its bar, recorded; a scan or a saved list that
// could not be read ends every run, since nothing says they lasted. Caller
// holds mu.
func (c *Controller) observeKnownLocked(scan *wifiScan, scanErr error, saved []string, savedErr error, now time.Time) knownView {
	k := &c.known
	switch {
	case scan == nil:
		k.since = nil
		return knownView{unread: "the scan: " + errText(scanErr)}
	case savedErr != nil:
		k.since = nil
		return knownView{unread: "the saved networks: " + savedErr.Error()}
	}
	inSight := map[string]visibleNetwork{}
	for _, v := range scan.Visible {
		if !sameNetwork(v.SSID, c.cfg.Hotspot) && slices.ContainsFunc(saved, func(n string) bool { return sameNetwork(n, v.SSID) }) {
			inSight[v.SSID] = v
		}
	}
	for ssid := range k.since {
		if _, ok := inSight[ssid]; !ok {
			delete(k.since, ssid)
		}
	}
	for ssid, why := range k.barred {
		if _, ok := inSight[ssid]; !ok {
			delete(k.barred, ssid)
			c.log.Info(opFailover, "a known network whose join did not take left sight, so it may be chosen again once back in sight",
				dlog.Context{"network": ssid, "was": why})
		}
	}
	if k.since == nil {
		k.since = map[string]time.Time{}
	}
	var view knownView
	for _, v := range scan.Visible {
		if _, ok := inSight[v.SSID]; !ok {
			continue
		}
		if _, ok := k.since[v.SSID]; !ok {
			k.since[v.SSID] = now
		}
		view.sightings = append(view.sightings, knownSighting{ssid: v.SSID, rssi: v.RSSI, inSight: now.Sub(k.since[v.SSID]), barred: k.barred[v.SSID]})
	}
	slices.SortStableFunc(view.sightings, func(a, b knownSighting) int { return b.rssi - a.rssi })
	return view
}

// errText is ERR's text, or "unknown" when there is none.
func errText(err error) string {
	if err == nil {
		return "unknown"
	}
	return err.Error()
}

// barKnownLocked bars NETWORK, whose known join did not take for WHY.
// Caller holds mu.
func (c *Controller) barKnownLocked(network, why string) {
	if c.known.barred == nil {
		c.known.barred = map[string]string{}
	}
	c.known.barred[network] = why
	delete(c.known.since, network)
}

// resetSupersedeLocked forgets every sighting, every bar and the watch: the
// quiet state ended or the mode is off, so the next closed lid starts afresh.
// Caller holds mu.
func (c *Controller) resetSupersedeLocked() {
	c.known = knownSightings{}
	c.watch = hotspotWatch{}
}

// lossChoice is what a failover attempt does once its survey read the known
// networks: join the hotspot, leave a known network in sight to macOS's
// auto-join, or join a known network due.
type lossChoice string

const (
	lossJoinHotspot lossChoice = "join_hotspot"
	lossWaitKnown   lossChoice = "wait_for_known"
	lossJoinKnown   lossChoice = "join_known"
)

// chooseOnLoss is THE FAILOVER'S CHOICE once Wi-Fi is lost, from the known
// networks the survey read (VIEW): a known network due is joined; a known
// network in sight and not barred keeps the hotspot unjoined, macOS's
// auto-join given until it is due; otherwise the hotspot is joined. Known
// networks that cannot be named never hold the hotspot off: a Mac that cannot
// read them is still brought back to a network. It answers the choice, the
// network due, and why, for the record.
func chooseOnLoss(view knownView) (lossChoice, knownSighting, string) {
	if s, ok := view.due(); ok {
		return lossJoinKnown, s, fmt.Sprintf("%s has been in sight for more than %s", s.ssid, supersedeAfter)
	}
	switch held := view.held(); {
	case view.unread != "":
		return lossJoinHotspot, knownSighting{}, "the known networks in sight could not be read"
	case len(held) > 0:
		return lossWaitKnown, knownSighting{}, fmt.Sprintf("a known network is in sight (%s), so the hotspot is not joined; macOS's auto-join is given until it has been in sight for more than %s",
			held[0].ssid, supersedeAfter)
	case len(view.sightings) > 0:
		return lossJoinHotspot, knownSighting{}, "every known network in sight is barred: its join did not take"
	}
	return lossJoinHotspot, knownSighting{}, "no known network is in sight"
}

// hotspotWatch is the hotspot watch's schedule while the quiet state stands
// and the Mac is joined. The zero value waits for its first scan.
type hotspotWatch struct {
	// armed is whether the watch runs: the quiet state, the mode on, the Mac
	// joined.
	armed bool
	// settled is whether a scan found the Mac on a network other than the
	// hotspot: nothing is watched until the network next changes.
	settled bool
	// next is when the next scan is due.
	next time.Time
	// said is the last decision the watch recorded at INFO, so an unchanged
	// one is recorded at DEBUG.
	said string
}

// watchWants answers whether a standing is one the hotspot watch acts on: the
// mode on and a network joined.
func watchWants(s *persistentwifiv1.PersistentWifiState) bool {
	return s.GetOn() != nil && s.GetJoined() != nil
}

// networkChanged tells the watch the network changed (Run): a watch that
// found the Mac off the hotspot looks again.
func (c *Controller) networkChanged() {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.watch.settled = false
}

// watchDueLocked is THE HOTSPOT WATCH's decision: while the quiet state
// stands, the mode is on and the Mac is joined, a scan is due at once when
// the watch arms (to learn whether the network joined is the hotspot), then
// every hotspotWatchEvery while it is. It answers the attempt that is due,
// if one is. Caller holds mu.
func (c *Controller) watchDueLocked(ctx context.Context, rd reading) (failoverAttempt, bool) {
	if !c.quiet || !watchWants(rd.state) || c.cfg.Hotspot == "" || rd.device == "" {
		c.watch.armed = false
		return failoverAttempt{}, false
	}
	now := c.clock.Now()
	if !c.watch.armed {
		c.watch.armed, c.watch.next = true, now
	}
	if c.watch.settled || now.Before(c.watch.next) {
		return failoverAttempt{}, false
	}
	attemptCtx, cancel := context.WithCancel(ctx)
	c.failoverCancel = cancel
	return failoverAttempt{ctx: attemptCtx, cancel: cancel, wants: watchWants, by: "watch"}, true
}

// watchIn answers how long until the hotspot watch's next scan, and whether
// one is waiting at all.
func (c *Controller) watchIn() (time.Duration, bool) {
	c.mu.Lock()
	defer c.mu.Unlock()
	if !c.quiet || !c.watch.armed || c.watch.settled {
		return 0, false
	}
	return max(c.watch.next.Sub(c.clock.Now()), 0), true
}

// watchStep is one scan of the hotspot watch, run off the lock: a scan and
// the saved networks, then, when the Mac is on the hotspot, the switch to a
// known network due.
func (c *Controller) watchStep(attempt failoverAttempt, rd reading) {
	defer attempt.cancel()
	defer func() {
		c.mu.Lock()
		c.failoverCancel = nil
		c.mu.Unlock()
	}()
	if !c.stillWanted(attempt, "watch_scan") {
		return
	}
	scan, scanErr := c.scanWifi(attempt.ctx)
	saved, savedErr := c.knownNetworks(attempt.ctx, rd.device)
	if attempt.ctx.Err() != nil {
		c.stillWanted(attempt, "watch_scan")
		return
	}
	c.mu.Lock()
	now := c.clock.Now()
	c.watch.next = now.Add(hotspotWatchEvery)
	var read *wifiScan
	if scanErr != nil {
		c.recordScanCauseLocked(scanErr)
	} else {
		c.scanCause = ""
		read = &scan
		if !sameNetwork(scan.Current, c.cfg.Hotspot) {
			// THE MAC IS NOT ON THE HOTSPOT: nothing to supersede, and the
			// next look waits for the network to change.
			c.watch.settled = true
			c.known.since = nil
			c.recordWatchLocked(logsite.Msg("the hotspot watch found the Mac on a network other than the hotspot; it looks again when the network changes"),
				dlog.Context{"network_name": scan.Current, "hotspot": c.cfg.Hotspot})
			c.mu.Unlock()
			return
		}
	}
	view := c.observeKnownLocked(read, scanErr, saved, savedErr, now)
	due, ok := view.due()
	fields := view.fields()
	fields["hotspot"], fields["retry_in"] = c.cfg.Hotspot, hotspotWatchEvery.String()
	if !ok {
		c.recordWatchLocked(logsite.Msg("the Mac stays on the hotspot: no known network has been in sight for more than 30s"), fields)
		c.mu.Unlock()
		return
	}
	c.mu.Unlock()
	c.joinKnownStep(attempt, rd, due, scan.Current, "it supersedes the hotspot")
}

// recordWatchLocked records a watch decision: at INFO when it differs from
// the last one recorded, at DEBUG when it repeats, so hours on the hotspot
// record each change once. Caller holds mu.
func (c *Controller) recordWatchLocked(msg logsite.Message, fields dlog.Context) {
	said := fmt.Sprint(msg, fields["known_in_sight"], fields["known_barred"], fields["known_unread_cause"], fields["network_name"])
	level := dlog.LevelInfo
	if said == c.watch.said {
		level = dlog.LevelDebug
	}
	c.watch.said = said
	c.log.Log(level, opFailover, msg, fields)
}

// joinKnownStep joins the known network S, leaving FROM (the network a scan
// read the interface on; empty, none), WHY naming the reason in the record.
// Joined, the failover and the watch end; a join refused for another network
// bars nothing; any other failure bars S (the hysteresis), and the
// failover's loss handling answers the Mac's state from the next beat. It
// runs off the lock.
func (c *Controller) joinKnownStep(attempt failoverAttempt, rd reading, s knownSighting, from, why string) {
	if !c.stillWanted(attempt, "known_join") {
		return
	}
	c.log.Info(opFailover, "joining a known network", dlog.Context{
		"network": s.ssid, "from": from, "in_sight_for": s.inSight.String(), "rssi": s.rssi, "why": why,
		"device": rd.device, "attempt": attempt.number,
	})
	ctx := attempt.ctx
	start := c.clock.Now()
	bounded, cancel := context.WithTimeout(ctx, c.knownJoinBound)
	join, err := c.host.JoinKnown(bounded, rd.device, s.ssid, from)
	cut := bounded.Err() != nil && ctx.Err() == nil
	cancel()
	c.recordHelperNotStopped("join", err)
	if ctx.Err() != nil {
		c.stillWanted(attempt, "known_join_outcome")
		return
	}
	step := c.joinOutcome(ctx, join, err, cut, "the join of "+s.ssid, c.knownJoinBound, knownJoinMeasured)
	if ctx.Err() != nil {
		c.stillWanted(attempt, "known_join_outcome")
		return
	}
	record := joinStepRecord(rd.device, attempt.number, step, c.clock.Now().Sub(start))
	record["from"], record["why"] = from, why
	c.log.Info(opFailover, "joined a known network, or tried to", record)
	c.mu.Lock()
	defer c.mu.Unlock()
	outcome := step.outcome
	switch outcome.arm {
	case hotspotJoinedArm:
		c.log.Info(opFailover, "a known network was joined; it supersedes the hotspot", dlog.Context{
			"network": outcome.network, "from": from, "in_sight_for": s.inSight.String()})
		c.known.since = nil
		c.watch.settled = true
		c.endFailoverLocked()
	case hotspotOnOtherNetworkArm:
		c.log.Info(opFailover, "the interface was on another network when the known join was to associate, so nothing was joined",
			dlog.Context{"network": s.ssid, "from": from, "cause": outcome.detail})
	default:
		c.barKnownLocked(s.ssid, outcome.detail)
		// INFO, MARKED TRANSIENT: a known network that takes no join or gives
		// no address is the machine's surroundings; the hotspot answers it.
		c.log.Info(opFailover, "a known network could not be joined; it is barred until it leaves sight or the lid opens, and the failover takes the Mac back to the hotspot",
			dlog.AsTransient(dlog.Context{"network": s.ssid, "outcome": string(outcome.arm), "cause": outcome.detail, "from": from}))
	}
}
