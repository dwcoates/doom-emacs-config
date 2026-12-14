package persistentwifi

import (
	"fmt"
	"slices"
	"strings"
	"time"

	"agent-repld/internal/dlog"
)

// KNOWN WI-FI IS GIVEN MACOS'S AUTO-JOIN BEFORE THE HOTSPOT (owner ruling,
// 2026-12-02, reworked 2026-12-04). With the lid closed and the mode on, a
// known network (one in macOS's preferred list, Host.SavedNetworks, other
// than the hotspot) in sight wins over the phone hotspot while macOS can still
// join it:
//
//   - An attempt of the failover never joins the hotspot while a known
//     network has been in sight for no more than supersedeAfter. It leaves the
//     Mac to macOS's auto-join (chooseOnLoss).
//   - Once a known network has been in sight for more than supersedeAfter and
//     the Mac still has no Wi-Fi, macOS did not join it, and the attempt joins
//     the hotspot.
//   - Every hotspot join names the network the controller read the interface
//     on when it chose the join, and the helper associates only while the
//     interface is still on it or on none (Host.JoinHotspot's guard,
//     wifi-helper/hotspot.swift's joinGuard).
//
// AGENT-REPL NEVER JOINS A KNOWN NETWORK ITSELF (owner rulings and evidence,
// 2026-12-02 and 2026-12-04). The saved passwords sit in the System keychain,
// which only airportd reads without an admin prompt, so an association asked
// by CoreWLAN or by `networksetup -setairportnetwork` with no password fails
// with tmpErr ("Missing password for upper auth 8") for any network that has
// one, and the failed association drops the network the Mac was on. A join of
// a known network can only come from macOS's own auto-join (airportd's, or
// WiFiAgent's when the lid is open). A known network whose Auto-Join macOS has
// turned off is never joined by macOS either, and agent-repl cannot read that
// setting (it lives in a root-only plist), so after the window the hotspot
// answers it.
//
// THE HOTSPOT STAYS ONCE JOINED. Leaving a working hotspot for a known network
// would depend on macOS's auto-join joining it once the hotspot is left,
// which nothing here can show: the Mac could end on no network. So with the
// lid closed the Mac stays on the hotspot until it loses it, and the failover
// then runs this same choice again.
//
// THE END STATE IS THE KNOWN NETWORK WHEN BOTH BECOME AVAILABLE, WHATEVER THE
// INTERLEAVING. A known network in sight before an attempt's survey: the
// hotspot is not joined inside the window (IMPOSSIBLE, the survey's own scan
// decides). One macOS joins during the hotspot join's wake or scan: the
// helper's guard keeps it and joins nothing (IMPOSSIBLE for a join macOS
// finished before the guard's last check). One that comes into sight after
// the survey, or a join macOS makes between the guard's last check and the
// associate (only UNLIKELY: microseconds): the Mac lands on the hotspot.

// supersedeAfter is how long a known network must have been in sight,
// continuously, before the failover stops leaving the Mac to macOS's auto-join
// and joins the hotspot (owner ruling, 2026-12-02: "more than 30 seconds"): a
// network the surveys see for EXACTLY this long is still in the window.
const supersedeAfter = 30 * time.Second

// knownSightings is what the surveys of one loss saw of the known networks.
// The zero value has seen nothing.
type knownSightings struct {
	// since is when each known network's unbroken run in sight began: the
	// first survey of the run that saw it. A survey that does not see it, or
	// one that could not be read, ends the run. A loss ending
	// (endFailoverLocked) ends every run.
	since map[string]time.Time
}

// knownSighting is one known network a survey saw: its name as seen, its
// strength, and how long it has been in sight.
type knownSighting struct {
	ssid    string
	rssi    int
	inSight time.Duration
}

// pastWindow reports whether the sighting has been in sight for more than
// supersedeAfter, so macOS had its window to join it.
func (s knownSighting) pastWindow() bool { return s.inSight > supersedeAfter }

// knownView is a survey's say on the known networks: every one in sight,
// strongest first, or why none can be named.
type knownView struct {
	sightings []knownSighting
	// unread is why the scan or the saved list could not be read; empty when
	// both were.
	unread string
}

// inWindow answers the known networks in sight that macOS still has its
// window to join: the ones that keep the failover off the hotspot.
func (v knownView) inWindow() []knownSighting {
	return slices.DeleteFunc(slices.Clone(v.sightings), knownSighting.pastWindow)
}

// fields is the view's say in a record: every known network in sight with
// its time in sight.
func (v knownView) fields() dlog.Context {
	if v.unread != "" {
		return dlog.Context{"known_in_sight": "unread", "known_unread_cause": v.unread}
	}
	sighted := make([]string, 0, len(v.sightings))
	for _, s := range v.sightings {
		sighted = append(sighted, fmt.Sprintf("%s (%s, %d dBm)", s.ssid, s.inSight, s.rssi))
	}
	return dlog.Context{"known_in_sight": strings.Join(sighted, "; ")}
}

// observeKnownLocked takes one survey of the known networks at NOW: SCAN (nil
// when it could not be read, SCANERR why) and the SAVED networks (SAVEDERR
// why not). A known network in sight starts or extends its run; one out of
// sight ends its run; a scan or a saved list that could not be read ends every
// run, since nothing says they lasted. Caller holds mu.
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
	inSight := map[string]bool{}
	for _, v := range scan.Visible {
		if !sameNetwork(v.SSID, c.cfg.Hotspot) && slices.ContainsFunc(saved, func(n string) bool { return sameNetwork(n, v.SSID) }) {
			inSight[v.SSID] = true
		}
	}
	for ssid := range k.since {
		if !inSight[ssid] {
			delete(k.since, ssid)
		}
	}
	if k.since == nil {
		k.since = map[string]time.Time{}
	}
	var view knownView
	for _, v := range scan.Visible {
		if !inSight[v.SSID] {
			continue
		}
		if _, ok := k.since[v.SSID]; !ok {
			k.since[v.SSID] = now
		}
		view.sightings = append(view.sightings, knownSighting{ssid: v.SSID, rssi: v.RSSI, inSight: now.Sub(k.since[v.SSID])})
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

// lossChoice is what a failover attempt does once its survey read the known
// networks: join the hotspot, or leave a known network in sight to macOS's
// auto-join.
type lossChoice string

const (
	lossJoinHotspot lossChoice = "join_hotspot"
	lossWaitKnown   lossChoice = "wait_for_known"
)

// chooseOnLoss is THE FAILOVER'S CHOICE once Wi-Fi is lost, from the known
// networks the survey read (VIEW): a known network in sight within its window
// keeps the hotspot unjoined, macOS's auto-join given until the window passes;
// otherwise the hotspot is joined. Known networks that cannot be named never
// hold the hotspot off: a Mac that cannot read them is still brought back to a
// network. It answers the choice and why, for the record.
func chooseOnLoss(view knownView) (lossChoice, string) {
	if view.unread != "" {
		return lossJoinHotspot, "the known networks in sight could not be read"
	}
	if held := view.inWindow(); len(held) > 0 {
		return lossWaitKnown, fmt.Sprintf("a known network is in sight (%s), so the hotspot is not joined; macOS's auto-join is given until it has been in sight for more than %s",
			held[0].ssid, supersedeAfter)
	}
	if len(view.sightings) > 0 {
		return lossJoinHotspot, fmt.Sprintf("%s has been in sight for more than %s and macOS has not joined it, so the hotspot is joined",
			view.sightings[0].ssid, supersedeAfter)
	}
	return lossJoinHotspot, "no known network is in sight"
}

// recordChoiceLocked records a failover attempt's choice. Caller holds mu.
func (c *Controller) recordChoiceLocked(attempt failoverAttempt, view knownView, choice lossChoice, why string) {
	fields := view.fields()
	fields["attempt"], fields["choice"], fields["why"], fields["hotspot"] = attempt.number, string(choice), why, c.cfg.Hotspot
	c.log.Info(opFailover, "the Wi-Fi failover chose between known Wi-Fi and the hotspot", fields)
}
