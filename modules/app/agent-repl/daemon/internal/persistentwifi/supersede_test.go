package persistentwifi

import (
	"encoding/json"
	"strings"
	"testing"
	"time"
)

// home is the known network the tests bring into sight: the harness's saved
// list names it beside the hotspot.
const home = "Home"

// argHotspotFrom is the hotspot join leaving FROM.
func argHotspotFrom(from string) string {
	return "/t/open -W -n -g -a /t/AgentReplWifi.app --args hotspot --name " + hotspot + " --from " + from + " --out OUT"
}

// helperSays is the helper's answer to the hotspot verb whose join ended at
// STAGE on NETWORK, with DETAIL as its error and CURRENT the network the
// interface was on when the helper refused it.
func helperSays(stage, network, detail, current string) answer {
	raw, err := json.Marshal(map[string]any{"verb": "hotspot", "authorization": "authorized",
		"hotspot": map[string]any{"stage": stage, "network": network, "error": detail, "current": current, "join_ms": 900}})
	if err != nil {
		panic(err)
	}
	return answer{file: string(raw)}
}

// choiceRecords answers the failover's choices between known Wi-Fi and the
// hotspot.
func (h *harness) choiceRecords() []map[string]any {
	return h.failoverRecords("info", "the Wi-Fi failover chose between known Wi-Fi and the hotspot")
}

// attemptsEvery runs a beat every STEP from 0 through LAST.
func (h *harness) attemptsEvery(step, last time.Duration) {
	for d := time.Duration(0); d <= last; d += step {
		h.tickAt(d)
	}
}

// TestKnownWifiInSightKeepsTheFailoverOffTheHotspotFor30Seconds pins ruling
// 1's first guarantee: a known network the survey sees is not dropped for the
// hotspot while macOS has its window, and macOS, not agent-repl, joins it.
func TestKnownWifiInSightKeepsTheFailoverOffTheHotspotFor30Seconds(t *testing.T) {
	// Arrange: Wi-Fi lost with Home in sight, macOS never joining it.
	h := lostClosed(t)
	h.sight(inSight("", home))

	// Act: attempts every 5s for 30s.
	h.attemptsEvery(5*time.Second, 30*time.Second)

	// Assert: the hotspot was never joined, and every attempt chose to wait.
	if n := h.r.count(argJoin); n != 0 {
		t.Fatalf("hotspot joins = %d, want none within 30s of Home in sight", n)
	}
	choices := h.choiceRecords()
	if len(choices) != 7 || choices[0]["choice"] != "wait_for_known" || !strings.Contains(choices[0]["known_in_sight"].(string), home) {
		t.Fatalf("choice records = %+v, want seven waits naming Home", choices)
	}
}

// TestTheHotspotIsJoinedOnceKnownWifiHadItsWindowAndMacOSDidNotJoinIt pins
// ruling 2's reworked arm: after the window, the failover goes to the hotspot.
func TestTheHotspotIsJoinedOnceKnownWifiHadItsWindowAndMacOSDidNotJoinIt(t *testing.T) {
	// Arrange: Home in sight throughout, macOS never joining it; the hotspot
	// joins.
	h := lostClosed(t)
	h.sight(inSight("", home))
	h.r.on(argJoin, hotspotJoins)
	h.attemptsEvery(5*time.Second, 30*time.Second)

	// Act: the attempt past 30s.
	h.tickAt(35 * time.Second)

	// Assert.
	if n := h.r.count(argJoin); n != 1 {
		t.Fatalf("calls = %v, want the hotspot joined once", h.r.ran())
	}
	choices := h.choiceRecords()
	last := choices[len(choices)-1]
	if last["choice"] != "join_hotspot" || !strings.Contains(last["why"].(string), "macOS has not joined it") {
		t.Fatalf("last choice = %+v, want join_hotspot because macOS did not join Home", last)
	}
}

func TestTheWindowsThirtySecondBoundary(t *testing.T) {
	cases := []struct {
		name         string
		last         time.Duration
		wantHotspots int
	}{
		{name: "a known network in sight for exactly 30s is still in its window", last: 30 * time.Second},
		{name: "a known network in sight for just over 30s is past its window", last: 30*time.Second + time.Millisecond, wantHotspots: 1},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := lostClosed(t)
			h.sight(inSight("", home))
			h.r.on(argJoin, hotspotJoins)
			h.tickAt(0)
			h.c.failover.next = time.Unix(0, 0)

			// Act: the next survey at the boundary.
			h.tickAt(tc.last)

			// Assert.
			if n := h.r.count(argJoin); n != tc.wantHotspots {
				t.Fatalf("hotspot joins = %d, want %d", n, tc.wantHotspots)
			}
		})
	}
}

func TestAKnownNetworkThatLeavesSightStartsItsWindowAgain(t *testing.T) {
	// Arrange: Home in sight, out of sight at the third survey, back after.
	h := lostClosed(t)
	h.sight(inSight("", home), inSight("", home), inSight(""), inSight("", home))
	h.r.on(argJoin, hotspotUnjoined)

	// Act: surveys at 0, 20, 40 (Home out of sight), 60 (back).
	for _, d := range []time.Duration{0, 20 * time.Second, 40 * time.Second, 60 * time.Second} {
		h.c.failover.next = time.Unix(0, 0)
		h.tickAt(d)
	}

	// Assert: the surveys at 0 and 20 waited, 40 (nothing in sight) joined the
	// hotspot, and Home's run restarted at 60.
	if n := h.r.count(argJoin); n != 1 {
		t.Fatalf("hotspot joins = %d (calls %v), want one, for the survey that saw nothing", n, h.r.ran())
	}
	if got := h.c.known.since[home]; got != time.Unix(60, 0) {
		t.Fatalf("Home in sight since %v, want the survey that saw it back", got)
	}
}

func TestASurveyThatFailsEndsEveryRunInSight(t *testing.T) {
	// Arrange: Home in sight, then a scan that fails.
	h := lostClosed(t)
	h.sight(inSight("", home), wifiScan{Authorization: "authorized", Error: "the scan failed: busy"})

	// Act.
	h.tickAt(0)
	h.c.failover.next = time.Unix(0, 0)
	h.tickAt(40 * time.Second)

	// Assert: the unread survey joined the hotspot, since nothing says Home
	// was in sight throughout.
	if h.c.known.since != nil || h.r.count(argJoin) != 1 {
		t.Fatalf("known = %+v, hotspot joins = %d; want every run ended and the hotspot joined", h.c.known, h.r.count(argJoin))
	}
}

// TestAKnownNetworkMacOSJoinsDuringTheHotspotJoinIsKept pins ruling 1's
// second guarantee: the helper refuses the hotspot's associate once the
// interface is on another network, and the refusal is no failure.
func TestAKnownNetworkMacOSJoinsDuringTheHotspotJoinIsKept(t *testing.T) {
	// Arrange: nothing in sight at the survey; macOS joins Home during the
	// phone's wake.
	h := lostClosed(t)
	h.r.on(argJoin, helperSays("on_other_network", hotspot, "", home))

	// Act.
	h.tickAt(0)

	// Assert.
	refused := h.failoverRecords("info", "the interface was on another network when the hotspot join was to associate, so the hotspot was not joined")
	if len(refused) != 1 || !strings.Contains(refused[0]["cause"].(string), "the interface was on Home") {
		t.Fatalf("refused records = %+v, want the hotspot join refused naming Home", refused)
	}
	if h.c.failoverCause != "" {
		t.Fatalf("failoverCause = %q, want no cause for a refusal", h.c.failoverCause)
	}
	if n := len(h.failoverRecords("info", "the hotspot could not be joined after Wi-Fi was lost; the failover is tried again on the retry schedule")); n != 0 {
		t.Fatalf("failure records = %d, want none", n)
	}
}

func TestTheHotspotJoinNamesTheNetworkTheSurveyReadTheInterfaceOn(t *testing.T) {
	// Arrange: the interface on Cafe with no address; Cafe is not known.
	h := lostClosed(t)
	h.sight(inSight("Cafe", "Cafe"))
	h.r.on(argHotspotFrom("Cafe"), hotspotUnjoined)

	// Act.
	h.tickAt(0)

	// Assert.
	if n := h.r.count(argHotspotFrom("Cafe")); n != 1 {
		t.Fatalf("calls = %v, want the hotspot join leaving Cafe", h.r.ran())
	}
}

// TestTheMacStaysOnTheHotspotWhileKnownWifiIsInSight pins the decision that
// agent-repl never leaves a joined hotspot: no scan, no join and no record of
// a choice follows the hotspot's join, however long Home stays in sight.
func TestTheMacStaysOnTheHotspotWhileKnownWifiIsInSight(t *testing.T) {
	// Arrange: nothing in sight at the loss; the hotspot joins; Home comes
	// into sight on the hotspot.
	h := lostClosed(t)
	h.r.on(argJoin, hotspotJoins)
	h.sight(inSight(""), inSight(hotspot, home))
	h.tickAt(0)
	h.standing(pmsetOn, summary(true, ""))
	scans, joins := h.scanCount(), h.r.count(argJoin)

	// Act: beats for two minutes on the hotspot with Home in sight.
	h.attemptsEvery(10*time.Second, 2*time.Minute)

	// Assert.
	if h.scanCount() != scans || h.r.count(argJoin) != joins || len(h.choiceRecords()) != 1 {
		t.Fatalf("scans %d then %d, hotspot joins %d then %d, choices %d; want nothing after the hotspot joined",
			scans, h.scanCount(), joins, h.r.count(argJoin), len(h.choiceRecords()))
	}
	if h.c.known.since != nil {
		t.Fatalf("known = %+v, want the loss's sightings ended with it", h.c.known)
	}
}

func TestAKnownJoinIsNeverLaunched(t *testing.T) {
	// Arrange: a lid-closed loss with Home in sight for longer than the window.
	h := lostClosed(t)
	h.sight(inSight("", home))
	h.r.on(argJoin, hotspotUnjoined)

	// Act.
	h.attemptsEvery(5*time.Second, 2*time.Minute)

	// Assert: the helper's only join is the hotspot's.
	for _, c := range h.r.ran() {
		if strings.Contains(c, "--args join ") {
			t.Fatalf("calls = %v, want no known join: only macOS's auto-join joins a known network", h.r.ran())
		}
	}
}

func TestTheLidOpeningOrTheModeOffEndsTheWindow(t *testing.T) {
	cases := []struct {
		name  string
		pmset string
		quiet bool
	}{
		{name: "the lid open", pmset: pmsetOn, quiet: false},
		{name: "the mode off", pmset: pmsetOff, quiet: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: Home in sight, a survey taken.
			h := lostClosed(t)
			h.sight(inSight("", home))
			h.tickAt(0)
			scans := h.scanCount()
			h.c.quiet = tc.quiet
			h.standing(tc.pmset, summary(false, ""))

			// Act.
			h.attemptsEvery(10*time.Second, 50*time.Second)

			// Assert.
			if h.scanCount() != scans || h.r.count(argJoin) != 0 {
				t.Fatalf("scans %d then %d, hotspot joins %d; want nothing run", scans, h.scanCount(), h.r.count(argJoin))
			}
			if h.c.known.since != nil {
				t.Fatalf("known = %+v, want every sighting forgotten", h.c.known)
			}
		})
	}
}

func TestChooseOnLoss(t *testing.T) {
	cases := []struct {
		name       string
		view       knownView
		wantChoice lossChoice
	}{
		{name: "no known network in sight joins the hotspot", view: knownView{}, wantChoice: lossJoinHotspot},
		{name: "known networks that cannot be read never hold the hotspot off", view: knownView{unread: "the scan: busy"}, wantChoice: lossJoinHotspot},
		{name: "a known network in sight for under 30s waits for macOS",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: 29 * time.Second}}}, wantChoice: lossWaitKnown},
		{name: "a known network in sight for exactly 30s still waits",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: supersedeAfter}}}, wantChoice: lossWaitKnown},
		{name: "a known network in sight for over 30s joins the hotspot",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: supersedeAfter + time.Nanosecond}}}, wantChoice: lossJoinHotspot},
		{name: "one known network still in its window holds the hotspot off beside one past it",
			view: knownView{sightings: []knownSighting{{ssid: "Cafe", rssi: -40, inSight: time.Hour},
				{ssid: home, rssi: -60, inSight: time.Second}}}, wantChoice: lossWaitKnown},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			choice, why := chooseOnLoss(tc.view)

			// Assert.
			if choice != tc.wantChoice || why == "" {
				t.Fatalf("chooseOnLoss = (%s, %q), want %s with why", choice, why, tc.wantChoice)
			}
		})
	}
}

func TestObserveKnownNamesOnlyKnownNetworksOtherThanTheHotspot(t *testing.T) {
	// Arrange: the hotspot, a saved network under the other apostrophe, and
	// an unknown one in sight.
	h := newHarness(t)
	scan := wifiScan{Authorization: "authorized", Visible: []visibleNetwork{
		{SSID: hotspot, RSSI: -30}, {SSID: "Unknown", RSSI: -35}, {SSID: "Dodge’s Wi-Fi", RSSI: -50}, {SSID: home, RSSI: -45}}}

	// Act.
	h.c.mu.Lock()
	view := h.c.observeKnownLocked(&scan, nil, []string{hotspot, home, "Dodge's Wi-Fi"}, nil, time.Unix(5, 0))
	h.c.mu.Unlock()

	// Assert: strongest first.
	if len(view.sightings) != 2 || view.sightings[0].ssid != home || view.sightings[1].ssid != "Dodge’s Wi-Fi" {
		t.Fatalf("sightings = %+v, want Home then Dodge’s Wi-Fi", view.sightings)
	}
}

func TestObserveKnownEndsEveryRunWhenNothingCanBeRead(t *testing.T) {
	cases := []struct {
		name       string
		scan       *wifiScan
		savedErr   error
		wantUnread string
	}{
		{name: "a scan that could not be read", wantUnread: "the scan: unknown"},
		{name: "a saved list that could not be read", scan: &wifiScan{Authorization: "authorized"},
			savedErr: errNoWifiInterface, wantUnread: "the saved networks: persistentwifi: the machine has no Wi-Fi interface"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: Home in sight since the epoch.
			h := newHarness(t)
			h.c.known.since = map[string]time.Time{home: time.Unix(0, 0)}

			// Act.
			h.c.mu.Lock()
			view := h.c.observeKnownLocked(tc.scan, nil, nil, tc.savedErr, time.Unix(5, 0))
			h.c.mu.Unlock()

			// Assert.
			if view.unread != tc.wantUnread || h.c.known.since != nil {
				t.Fatalf("view = %+v, since = %+v; want unread %q and every run ended", view, h.c.known.since, tc.wantUnread)
			}
		})
	}
}

func TestObserveKnownEndsTheRunOfANetworkOutOfSight(t *testing.T) {
	// Arrange: Home in sight since the epoch, and out of sight now.
	h := newHarness(t)
	h.c.known.since = map[string]time.Time{home: time.Unix(0, 0)}
	scan := wifiScan{Authorization: "authorized"}

	// Act.
	h.c.mu.Lock()
	view := h.c.observeKnownLocked(&scan, nil, []string{home}, nil, time.Unix(5, 0))
	h.c.mu.Unlock()

	// Assert.
	if len(view.sightings) != 0 || len(h.c.known.since) != 0 {
		t.Fatalf("view = %+v, since = %+v; want the run ended", view, h.c.known.since)
	}
}
