package persistentwifi

import (
	"context"
	"encoding/json"
	"strings"
	"testing"
	"time"
)

// home is the known network the tests bring into sight: the harness's saved
// list names it beside the hotspot.
const home = "Home"

// argKnownJoin is the Wi-Fi helper's join of the known network NETWORK,
// leaving FROM (none when empty).
func argKnownJoin(network, from string) string {
	argv := "/t/open -W -n -g -a /t/AgentReplWifi.app --args join --name " + network
	if from != "" {
		argv += " --from " + from
	}
	return argv + " --out OUT"
}

// argHotspotFrom is the hotspot join leaving FROM.
func argHotspotFrom(from string) string {
	return "/t/open -W -n -g -a /t/AgentReplWifi.app --args hotspot --name " + hotspot + " --from " + from + " --out OUT"
}

// helperSays is the helper's answer to VERB ("hotspot" or "join") whose join
// ended at STAGE on NETWORK, with DETAIL as its error and CURRENT the network
// the interface was on when the helper refused it.
func helperSays(verb, stage, network, detail, current string) answer {
	raw, err := json.Marshal(map[string]any{"verb": verb, "authorization": "authorized",
		verb: map[string]any{"stage": stage, "network": network, "error": detail, "current": current, "scan_ms": 4100, "join_ms": 900}})
	if err != nil {
		panic(err)
	}
	return answer{file: string(raw)}
}

// onHotspotClosed is a harness whose lid is closed into the quiet state with
// the mode on and the Mac on the hotspot: the standing the hotspot watch acts
// on. The known join takes unless a test says otherwise.
func onHotspotClosed(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t).standing(pmsetOn, summary(true, "")).withLid(lidClosed)
	h.c.quiet = true
	h.r.on(argKnownJoin(home, hotspot), helperSays("join", "joined", home, "", ""))
	return h
}

// knownJoins answers how many known joins ran.
func (h *harness) knownJoins() int {
	n := 0
	for _, c := range h.r.ran() {
		if strings.Contains(c, "--args "+verbJoin+" ") {
			n++
		}
	}
	return n
}

// joinedKnownRecords answers the records of a known network joined.
func (h *harness) joinedKnownRecords() []map[string]any {
	return h.failoverRecords("info", "a known network was joined; it supersedes the hotspot")
}

// barRecords answers the records of a known network barred.
func (h *harness) barRecords() []map[string]any {
	return h.failoverRecords("info", "a known network could not be joined; it is barred until it leaves sight or the lid opens, and the failover takes the Mac back to the hotspot")
}

// choiceRecords answers the failover's choices between known Wi-Fi and the
// hotspot.
func (h *harness) choiceRecords() []map[string]any {
	return h.failoverRecords("info", "the Wi-Fi failover chose between known Wi-Fi and the hotspot")
}

// watchAt runs a beat at each of DS.
func (h *harness) watchAt(ds ...time.Duration) {
	for _, d := range ds {
		h.tickAt(d)
	}
}

func TestTheWatchJoinsAKnownNetworkInSightForMoreThan30Seconds(t *testing.T) {
	// Arrange: on the hotspot, Home in sight from the first scan.
	h := onHotspotClosed(t)
	h.sight(inSight(hotspot, home))

	// Act: scans every 10s, the last 40s after the first.
	h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second, 40*time.Second)

	// Assert.
	if n := h.knownJoins(); n != 1 {
		t.Fatalf("known joins = %d (calls %v), want one", n, h.r.ran())
	}
	if n := h.r.count(argKnownJoin(home, hotspot)); n != 1 {
		t.Fatalf("calls = %v, want the join of Home leaving the hotspot", h.r.ran())
	}
	joining := h.failoverRecords("info", "joining a known network")
	if len(joining) != 1 || joining[0]["network"] != home || joining[0]["from"] != hotspot ||
		joining[0]["in_sight_for"] != "40s" || joining[0]["why"] != "it supersedes the hotspot" {
		t.Fatalf("joining records = %+v, want Home named with its time in sight and why", joining)
	}
	joined := h.joinedKnownRecords()
	if len(joined) != 1 || joined[0]["network"] != home || joined[0]["from"] != hotspot {
		t.Fatalf("joined records = %+v, want Home joined from the hotspot", joined)
	}
	tried := h.failoverRecords("info", "joined a known network, or tried to")
	if len(tried) != 1 || tried[0]["joined"] != true || tried[0]["outcome"] != "joined" || tried[0]["scan_ms"] != int64(4100) {
		t.Fatalf("join records = %+v, want one joined with its step times", tried)
	}
	if !h.c.watch.settled {
		t.Fatal("the watch is not settled once the Mac is on the known network")
	}
}

func TestTheWatchsThirtySecondBoundary(t *testing.T) {
	cases := []struct {
		name     string
		last     time.Duration
		wantJoin int
	}{
		{name: "a known network in sight for exactly 30s is not joined", last: 30 * time.Second},
		{name: "a known network in sight for just over 30s is joined", last: 30*time.Second + time.Millisecond, wantJoin: 1},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := onHotspotClosed(t)
			h.sight(inSight(hotspot, home))

			// Act.
			h.watchAt(0, 10*time.Second, 20*time.Second, tc.last)

			// Assert.
			if n := h.knownJoins(); n != tc.wantJoin {
				t.Fatalf("known joins = %d, want %d", n, tc.wantJoin)
			}
		})
	}
}

func TestAKnownNetworkThatLeavesSightBefore30SecondsStartsItsWaitAgain(t *testing.T) {
	// Arrange: Home in sight, out of sight at 20s, back from 30s.
	h := onHotspotClosed(t)
	h.sight(inSight(hotspot, home), inSight(hotspot, home), inSight(hotspot), inSight(hotspot, home))

	// Act: 50s after the first sighting, but only 30s after it came back.
	h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second, 40*time.Second, 50*time.Second, 60*time.Second)

	// Assert.
	if n := h.knownJoins(); n != 0 {
		t.Fatalf("known joins = %d, want none: its run in sight restarted at 30s", n)
	}
	if got := h.c.known.since[home]; got != time.Unix(0, 0).Add(30*time.Second) {
		t.Fatalf("Home in sight since %v, want the scan that saw it back", got)
	}

	// Act: the first scan more than 30s after it came back.
	h.tickAt(70 * time.Second)

	// Assert.
	if n := h.knownJoins(); n != 1 {
		t.Fatalf("known joins = %d, want one once back in sight for over 30s", n)
	}
}

func TestTheWatchNeverRunsWithTheLidOpenOrTheModeOff(t *testing.T) {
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
			// Arrange: Home in sight 20s, then the state changes.
			h := onHotspotClosed(t)
			h.sight(inSight(hotspot, home))
			h.watchAt(0, 10*time.Second, 20*time.Second)
			scans := h.scanCount()
			h.c.quiet = tc.quiet
			h.standing(tc.pmset, summary(true, ""))

			// Act.
			h.watchAt(30*time.Second, 40*time.Second, 50*time.Second)

			// Assert.
			if h.scanCount() != scans || h.knownJoins() != 0 {
				t.Fatalf("scans %d then %d, known joins %d; want no scan and no join", scans, h.scanCount(), h.knownJoins())
			}
			if len(h.c.known.since) != 0 || h.c.watch.armed {
				t.Fatalf("known = %+v, watch = %+v; want both forgotten", h.c.known, h.c.watch)
			}
		})
	}
}

func TestLeavingTheQuietStateForgetsEverySightingAndBar(t *testing.T) {
	// Arrange: a sighting and a bar.
	h := onHotspotClosed(t)
	h.c.known = knownSightings{since: map[string]time.Time{home: time.Unix(0, 0)}, barred: map[string]string{"Cafe": "no address"}}
	h.c.watch = hotspotWatch{armed: true, next: time.Unix(10, 0)}

	// Act.
	h.c.mu.Lock()
	h.c.resetSupersedeLocked()
	h.c.mu.Unlock()

	// Assert.
	if h.c.known.since != nil || h.c.known.barred != nil || h.c.watch.armed {
		t.Fatalf("known = %+v, watch = %+v; want both zero", h.c.known, h.c.watch)
	}
}

func TestTheLidOpeningMidJoinAbandonsItAndBarsNothing(t *testing.T) {
	// Arrange: Home due; the lid opens while its join runs.
	h := onHotspotClosed(t)
	h.sight(inSight(hotspot, home))
	h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second)
	h.r.whileRunning(argKnownJoin(home, hotspot), func(context.Context) {
		h.c.mu.Lock()
		h.c.quiet = false
		h.c.abandonFailoverLocked()
		h.c.mu.Unlock()
	})

	// Act.
	h.tickAt(40 * time.Second)

	// Assert.
	abandoned := h.failoverRecords("info", "a Wi-Fi failover attempt was abandoned: the quiet state ended, the mode changed or the daemon stood down")
	if len(abandoned) != 1 || abandoned[0]["by"] != "watch" || abandoned[0]["before"] != "known_join_outcome" {
		t.Fatalf("abandoned records = %+v, want the watch's join abandoned", abandoned)
	}
	if len(h.barRecords()) != 0 || len(h.c.known.barred) != 0 || len(h.joinedKnownRecords()) != 0 {
		t.Fatalf("bars %+v, joined %+v; want neither", h.barRecords(), h.joinedKnownRecords())
	}
}

func TestAKnownJoinThatDoesNotTakeBarsTheNetwork(t *testing.T) {
	cases := []struct {
		name      string
		says      answer
		address   string
		bound     time.Duration
		wantCause string
	}{
		{name: "the associate fails", says: helperSays("join", "join_failed", home, "the join failed: -3925", ""),
			wantCause: "the join of Home stopped at join_failed: Home could not be joined: the join failed: -3925"},
		{name: "the network is out of sight", says: helperSays("join", "not_visible", home, "no network named Home is in range", ""),
			wantCause: "the join of Home stopped at not_visible: Home was not in range: no network named Home is in range"},
		{name: "the helper fails", says: answer{file: `{"verb":"join","authorization":"authorized","error":"no Wi-Fi interface"}`},
			wantCause: "the Wi-Fi helper's no Wi-Fi interface"},
		{name: "the network gives no address", says: helperSays("join", "joined", home, "", ""), address: "169.254.65.28",
			wantCause: "the Mac joined Home, but it gave the Mac no address within 10ms (measured 2.3s)"},
		{name: "the join is cut by its bound", bound: 10 * time.Millisecond,
			wantCause: "the join of Home did not answer within 10ms (measured 14.1s): the Wi-Fi helper's join was abandoned before it answered: context deadline exceeded"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: Home due.
			h := onHotspotClosed(t)
			h.c.addressBound = 10 * time.Millisecond
			h.sight(inSight(hotspot, home))
			h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second)
			if tc.bound != 0 {
				h.c.knownJoinBound = tc.bound
				h.r.hangPrefix(argKnownJoin(home, hotspot))
			} else {
				h.r.on(argKnownJoin(home, hotspot), tc.says)
			}
			if tc.address != "" {
				h.r.whileRunning(argKnownJoin(home, hotspot), func(context.Context) {
					h.r.on(argAddress, answer{out: tc.address + "\n"})
				})
			}

			// Act.
			h.tickAt(40 * time.Second)

			// Assert.
			bars := h.barRecords()
			if len(bars) != 1 || bars[0]["network"] != home || bars[0]["cause"] != tc.wantCause || bars[0]["transient"] != true {
				t.Fatalf("bar records = %+v, want Home barred for %q", bars, tc.wantCause)
			}
			if h.c.known.barred[home] != tc.wantCause {
				t.Fatalf("barred = %+v, want Home", h.c.known.barred)
			}
			if len(h.joinedKnownRecords()) != 0 {
				t.Fatalf("joined records = %+v, want none", h.joinedKnownRecords())
			}
		})
	}
}

func TestAKnownJoinRefusedForAnotherNetworkBarsNothing(t *testing.T) {
	// Arrange: Home due; macOS joined Cafe before the helper's associate.
	h := onHotspotClosed(t)
	h.sight(inSight(hotspot, home))
	h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second)
	h.r.on(argKnownJoin(home, hotspot), helperSays("join", "on_other_network", home, "", "Cafe"))

	// Act.
	h.tickAt(40 * time.Second)

	// Assert.
	refused := h.failoverRecords("info", "the interface was on another network when the known join was to associate, so nothing was joined")
	if len(refused) != 1 || refused[0]["network"] != home || !strings.Contains(refused[0]["cause"].(string), "the interface was on Cafe") {
		t.Fatalf("refused records = %+v, want Home's join refused naming Cafe", refused)
	}
	if len(h.c.known.barred) != 0 || len(h.barRecords()) != 0 {
		t.Fatalf("barred = %+v, want nothing barred", h.c.known.barred)
	}
}

func TestTheWatchSettlesWhenTheMacIsNotOnTheHotspot(t *testing.T) {
	// Arrange: the Mac is on Home, not the hotspot.
	h := onHotspotClosed(t)
	h.sight(inSight(home, home))

	// Act: a beat, then beats long after with no network change.
	h.watchAt(0, time.Minute, 2*time.Minute)

	// Assert: one scan.
	if n := h.scanCount(); n != 1 {
		t.Fatalf("scans = %d, want one until the network changes", n)
	}
	settled := h.failoverRecords("info", "the hotspot watch found the Mac on a network other than the hotspot; it looks again when the network changes")
	if len(settled) != 1 || settled[0]["network_name"] != home {
		t.Fatalf("settled records = %+v, want one naming Home", settled)
	}
	if _, waiting := h.c.watchIn(); waiting {
		t.Fatal("watchIn waits on a settled watch")
	}

	// Act: the network changes.
	h.c.networkChanged()
	h.tickAt(3 * time.Minute)

	// Assert: it looks again.
	if n := h.scanCount(); n != 2 {
		t.Fatalf("scans = %d, want a second once the network changed", n)
	}
}

func TestTheWatchRecordsAnUnchangedDecisionAtDebug(t *testing.T) {
	// Arrange.
	h := onHotspotClosed(t)
	h.sight(inSight(hotspot))

	// Act: three scans that see the same.
	h.watchAt(0, 10*time.Second, 20*time.Second)

	// Assert.
	const stays = "the Mac stays on the hotspot: no known network has been in sight for more than 30s"
	if info, debug := h.failoverRecords("info", stays), h.failoverRecords("debug", stays); len(info) != 1 || len(debug) != 2 {
		t.Fatalf("stays records: %d at INFO, %d at DEBUG; want one and two", len(info), len(debug))
	}
}

func TestTheWatchsScanThatFailsEndsEveryRunInSight(t *testing.T) {
	// Arrange: Home in sight 20s, then a scan that fails.
	h := onHotspotClosed(t)
	h.sight(inSight(hotspot, home), inSight(hotspot, home), inSight(hotspot, home),
		wifiScan{Authorization: "authorized", Error: "the scan failed: busy"}, inSight(hotspot, home))

	// Act.
	h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second, 40*time.Second)

	// Assert: no join, and Home's run restarted at 40s.
	if n := h.knownJoins(); n != 0 {
		t.Fatalf("known joins = %d, want none across a scan that failed", n)
	}
	if got := h.c.known.since[home]; got != time.Unix(40, 0) {
		t.Fatalf("Home in sight since %v, want the scan after the failure", got)
	}
}

// TestKnownWifiInSightKeepsTheFailoverOffTheHotspot pins ruling 1's first
// guarantee: a known network the survey sees is never dropped for the
// hotspot, and is joined by the failover once in sight for over 30s.
func TestKnownWifiInSightKeepsTheFailoverOffTheHotspot(t *testing.T) {
	// Arrange: Wi-Fi lost with Home in sight, macOS never joining it.
	h := lostClosed(t)
	h.sight(inSight("", home))
	h.r.on(argKnownJoin(home, ""), helperSays("join", "joined", home, "", ""))
	h.r.whileRunning(argKnownJoin(home, ""), func(context.Context) {
		h.r.on(argSummary, answer{out: summary(true, "")})
	})

	// Act: attempts every 5s for 30s.
	for d := time.Duration(0); d <= 30*time.Second; d += 5 * time.Second {
		h.tickAt(d)
	}

	// Assert: the hotspot was never joined, the known network not yet.
	if n := h.r.count(argJoin); n != 0 || h.knownJoins() != 0 {
		t.Fatalf("hotspot joins %d, known joins %d; want neither within 30s", n, h.knownJoins())
	}
	choices := h.choiceRecords()
	if len(choices) != 7 || choices[0]["choice"] != "wait_for_known" || !strings.Contains(choices[0]["known_in_sight"].(string), home) {
		t.Fatalf("choice records = %+v, want seven waits naming Home", choices)
	}

	// Act: the attempt past 30s.
	h.tickAt(35 * time.Second)

	// Assert.
	if n := h.r.count(argKnownJoin(home, "")); n != 1 {
		t.Fatalf("calls = %v, want the failover's join of Home from no network", h.r.ran())
	}
	if last := h.choiceRecords()[7]; last["choice"] != "join_known" {
		t.Fatalf("last choice = %+v, want join_known", last)
	}
	if len(h.joinedKnownRecords()) != 1 || !h.c.failover.lost.IsZero() {
		t.Fatalf("joined %+v, failover %+v; want Home joined and the failover ended", h.joinedKnownRecords(), h.c.failover)
	}
}

// TestAKnownNetworkMacOSJoinsDuringTheHotspotJoinIsKept pins ruling 1's
// second guarantee: the helper refuses the hotspot's associate once the
// interface is on another network, and the refusal is no failure.
func TestAKnownNetworkMacOSJoinsDuringTheHotspotJoinIsKept(t *testing.T) {
	// Arrange: nothing in sight at the survey; macOS joins Home during the
	// phone's wake.
	h := lostClosed(t)
	h.r.on(argJoin, helperSays("hotspot", "on_other_network", hotspot, "", home))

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

// TestAKnownNetworkThatCameIntoSightAfterTheSurveySupersedesTheHotspot pins
// ruling 1's convergence: an interleaving that lands on the hotspot ends on
// the known network.
func TestAKnownNetworkThatCameIntoSightAfterTheSurveySupersedesTheHotspot(t *testing.T) {
	// Arrange: nothing in sight at the loss; the hotspot joins; Home comes
	// into sight on the hotspot.
	h := lostClosed(t)
	h.r.on(argJoin, hotspotJoins)
	h.r.on(argSummary, answer{out: summary(false, "")}, answer{out: summary(false, "")}, answer{out: summary(true, "")})
	h.r.on(argKnownJoin(home, hotspot), helperSays("join", "joined", home, "", ""))
	h.sight(inSight(""), inSight(hotspot, home))

	// Act: the loss, then the watch on the hotspot.
	h.tickAt(0)
	h.c.networkChanged()
	h.watchAt(time.Second, 11*time.Second, 21*time.Second, 31*time.Second, 41*time.Second)

	// Assert.
	if h.r.count(argJoin) != 1 || h.r.count(argKnownJoin(home, hotspot)) != 1 {
		t.Fatalf("calls = %v, want the hotspot joined, then Home", h.r.ran())
	}
	if len(h.joinedKnownRecords()) != 1 {
		t.Fatalf("joined records = %+v, want Home joined", h.joinedKnownRecords())
	}
}

// TestAFailedKnownJoinNeverPingPongs pins the hysteresis: a barred network
// keeps neither the failover off the hotspot nor the watch on it, until it
// leaves sight.
func TestAFailedKnownJoinNeverPingPongs(t *testing.T) {
	// Arrange: on the hotspot, Home due; its join gives no address.
	h := onHotspotClosed(t)
	h.c.addressBound = 10 * time.Millisecond
	h.sight(inSight(hotspot, home))
	h.watchAt(0, 10*time.Second, 20*time.Second, 30*time.Second)
	h.r.whileRunning(argKnownJoin(home, hotspot), func(context.Context) {
		h.r.on(argSummary, answer{out: summary(true, "")})
		h.r.on(argAddress, answer{out: "169.254.65.28\n"})
	})
	h.tickAt(40 * time.Second)

	t.Run("the failover leaves the barred network for the hotspot", func(t *testing.T) {
		// Arrange: the Mac sits on Home with no address.
		h.sight(inSight(home, home))
		h.r.on(argHotspotFrom(home), hotspotJoins)

		// Act.
		h.tickAt(41 * time.Second)

		// Assert.
		if n := h.r.count(argHotspotFrom(home)); n != 1 {
			t.Fatalf("calls = %v, want the hotspot join leaving Home", h.r.ran())
		}
		choices := h.choiceRecords()
		if len(choices) != 1 || choices[0]["choice"] != "join_hotspot" || choices[0]["why"] != "every known network in sight is barred: its join did not take" {
			t.Fatalf("choice records = %+v, want the hotspot for a barred Home", choices)
		}
	})

	t.Run("the watch does not take the barred network again", func(t *testing.T) {
		// Arrange: back on the hotspot, Home still in sight.
		h.r.on(argSummary, answer{out: summary(true, "")})
		h.r.on(argAddress, answer{out: heldAddress + "\n"})
		h.sight(inSight(hotspot, home))
		h.c.networkChanged()

		// Act: two minutes of scans.
		for d := 50 * time.Second; d < 170*time.Second; d += 10 * time.Second {
			h.tickAt(d)
		}

		// Assert.
		if n := h.knownJoins(); n != 1 {
			t.Fatalf("known joins = %d, want only the first", n)
		}
	})

	t.Run("the bar lifts once the network leaves sight", func(t *testing.T) {
		// Arrange.
		h.sight(inSight(hotspot))

		// Act.
		h.tickAt(170 * time.Second)

		// Assert.
		lifted := h.failoverRecords("info", "a known network whose join did not take left sight, so it may be chosen again once back in sight")
		if len(lifted) != 1 || lifted[0]["network"] != home {
			t.Fatalf("lifted records = %+v, want Home's bar lifted", lifted)
		}
		if len(h.c.known.barred) != 0 {
			t.Fatalf("barred = %+v, want none", h.c.known.barred)
		}
	})
}

func TestChooseOnLoss(t *testing.T) {
	cases := []struct {
		name        string
		view        knownView
		wantChoice  lossChoice
		wantNetwork string
	}{
		{name: "no known network in sight joins the hotspot", view: knownView{}, wantChoice: lossJoinHotspot},
		{name: "known networks that cannot be read never hold the hotspot off", view: knownView{unread: "the scan: busy"}, wantChoice: lossJoinHotspot},
		{name: "a known network in sight for under 30s waits for macOS",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: 29 * time.Second}}}, wantChoice: lossWaitKnown},
		{name: "a known network in sight for exactly 30s still waits",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: supersedeAfter}}}, wantChoice: lossWaitKnown},
		{name: "a known network in sight for over 30s is joined",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: supersedeAfter + time.Nanosecond}}}, wantChoice: lossJoinKnown, wantNetwork: home},
		{name: "every known network barred joins the hotspot",
			view: knownView{sightings: []knownSighting{{ssid: home, inSight: time.Hour, barred: "no address"}}}, wantChoice: lossJoinHotspot},
		{name: "the strongest network due is joined, a barred one passed over",
			view: knownView{sightings: []knownSighting{{ssid: "Cafe", rssi: -40, inSight: time.Hour, barred: "no address"},
				{ssid: home, rssi: -60, inSight: time.Minute}}}, wantChoice: lossJoinKnown, wantNetwork: home},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			choice, due, why := chooseOnLoss(tc.view)

			// Assert.
			if choice != tc.wantChoice || due.ssid != tc.wantNetwork || why == "" {
				t.Fatalf("chooseOnLoss = (%s, %q, %q), want (%s, %q) with why", choice, due.ssid, why, tc.wantChoice, tc.wantNetwork)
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

func TestNextStepInIsTheSoonerOfTheRetryAndTheWatch(t *testing.T) {
	cases := []struct {
		name     string
		failover failoverSchedule
		watch    hotspotWatch
		want     time.Duration
		waiting  bool
	}{
		{name: "neither waits"},
		{name: "only the watch", watch: hotspotWatch{armed: true, next: time.Unix(10, 0)}, want: 10 * time.Second, waiting: true},
		{name: "a settled watch waits on nothing", watch: hotspotWatch{armed: true, settled: true, next: time.Unix(10, 0)}},
		{name: "the sooner of both", failover: failoverSchedule{lost: time.Unix(0, 0), next: time.Unix(5, 0)},
			watch: hotspotWatch{armed: true, next: time.Unix(10, 0)}, want: 5 * time.Second, waiting: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the quiet state with Wi-Fi lost, so a retry is wanted.
			h := lostClosed(t)
			h.tickAt(0)
			h.c.failover, h.c.watch = tc.failover, tc.watch

			// Act.
			got, waiting := h.c.nextStepIn()

			// Assert.
			if got != tc.want || waiting != tc.waiting {
				t.Fatalf("nextStepIn = (%v, %v), want (%v, %v)", got, waiting, tc.want, tc.waiting)
			}
		})
	}
}
