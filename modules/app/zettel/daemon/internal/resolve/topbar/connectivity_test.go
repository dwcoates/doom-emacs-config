package topbar

import (
	"testing"
	"time"

	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/vocab"
	"zettel/daemon/internal/wsm"
)

func TestAnUnobservedLinkIsNoSession(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(false, shimclient.LinkConnected, true, wsm.ParkNone, false)

	// Assert
	if got != linkNoSession {
		t.Fatalf("key = %q, want no_session: nothing has been asked to connect yet", got)
	}
}

func TestADialingLinkIsConnecting(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(true, shimclient.LinkDialing, true, wsm.ParkNone, false)

	// Assert
	if got != linkConnecting {
		t.Fatalf("key = %q, want connecting", got)
	}
}

func TestAServingLinkIsConnected(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(true, shimclient.LinkConnected, true, wsm.ParkNone, false)

	// Assert
	if got != linkConnected {
		t.Fatalf("key = %q, want connected", got)
	}
}

func TestARedialingLinkIsSevered(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(true, shimclient.LinkRedialing, true, wsm.ParkNone, false)

	// Assert
	if got != linkSevered {
		t.Fatalf("key = %q, want severed: a retry in progress and a broken route read alike", got)
	}
}

func TestADeadLinkIsDead(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(true, shimclient.LinkDead, true, wsm.ParkNone, false)

	// Assert
	if got != linkDead {
		t.Fatalf("key = %q, want dead", got)
	}
}

func TestAServingLinkWithAPeerHopDownIsSevered(t *testing.T) {
	// Arrange, Act: the shim hop serves but a client hop does not.
	got := connectivityKey(true, shimclient.LinkConnected, false, wsm.ParkNone, false)

	// Assert
	if got != linkSevered {
		t.Fatalf("key = %q, want severed: a workspace is connected only while all three hops are live", got)
	}
}

func TestADialingLinkWithAPeerHopDownIsStillConnecting(t *testing.T) {
	// Arrange, Act: the shim hop already says not-connected, and the peer hop
	// must not overwrite the more specific bring-up state.
	got := connectivityKey(true, shimclient.LinkDialing, false, wsm.ParkNone, false)

	// Assert
	if got != linkConnecting {
		t.Fatalf("key = %q, want connecting", got)
	}
}

func TestADeadLinkWithAPeerHopDownIsStillDead(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(true, shimclient.LinkDead, false, wsm.ParkNone, false)

	// Assert
	if got != linkDead {
		t.Fatalf("key = %q, want dead", got)
	}
}

func TestAnUnobservedLinkWithAPeerHopDownIsStillNoSession(t *testing.T) {
	// Arrange, Act
	got := connectivityKey(false, shimclient.LinkConnected, false, wsm.ParkNone, false)

	// Assert
	if got != linkNoSession {
		t.Fatalf("key = %q, want no_session", got)
	}
}

func TestTheToneComesFromTheVocabulary(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Assert
	got := h.view(t).GetConnectivity()
	if got.GetTone() != "green" {
		t.Fatalf("tone = %q, want the vocabulary's green for a serving route", got.GetTone())
	}
	if got.GetGlyph() == "" || got.GetTitle() == "" {
		t.Fatalf("connectivity = %+v, want a literal glyph and a tooltip", got)
	}
}

func TestACompromisedRouteTakesTheVocabularysBlue(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnLink(testWS, shimclient.LinkRedialing)

	// Assert
	if got := h.view(t).GetConnectivity().GetTone(); got != "blue" {
		t.Fatalf("tone = %q, want blue for a compromised route", got)
	}
}

func TestNoSessionTakesTheVocabularysNoneTone(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	if got := h.view(t).GetConnectivity().GetTone(); got != "none" {
		t.Fatalf("tone = %q, want none when there is no route to have", got)
	}
}

func TestEachLinkStateDrawsItsOwnGlyph(t *testing.T) {
	// Arrange
	keys := []string{linkNoSession, linkConnecting, linkConnected, linkSevered, linkDead}
	seen := map[string]string{}

	// Act
	for _, key := range keys {
		seen[connectivityGlyph(key)] = key
	}

	// Assert
	if len(seen) != len(keys) {
		t.Fatalf("glyphs = %+v, want one distinct glyph per link state", seen)
	}
}

func TestAMissingConnectivityRowIsRefused(t *testing.T) {
	// Arrange
	colors := testColors()
	delete(colors.TopbarConnectivity, linkConnected)
	r, err := newResolver(colors, testSurfaces(t), WithClock(fixedClock{now: instant}))
	if err != nil {
		t.Fatalf("newResolver: %v", err)
	}

	// Act
	_, gotErr := r.connectivity(linkConnected)

	// Assert
	if gotErr == nil {
		t.Fatalf("a link state with no color row resolved; the daemon refuses an unpainted state")
	}
}

func TestAToneOutsideTheClosedSetIsRefused(t *testing.T) {
	// Arrange
	colors := testColors()
	colors.TopbarConnectivity[linkConnected] = "teal"
	r, err := newResolver(colors, testSurfaces(t), WithClock(fixedClock{now: instant}))
	if err != nil {
		t.Fatalf("newResolver: %v", err)
	}

	// Act
	_, gotErr := r.connectivity(linkConnected)

	// Assert
	if gotErr == nil {
		t.Fatalf("a tone outside topbar_tones resolved; the closed set is what a consumer validates against")
	}
}

func TestAnUnpaintedStateIsRecordedAndNothingIsPublished(t *testing.T) {
	// Arrange
	colors := vocab.RenderColors{
		TopbarConnectivity: map[string]string{linkNoSession: "none"},
		TopbarTones:        []string{"none"},
	}
	log := testSurfaces(t)
	r, err := newResolver(colors, log, WithClock(fixedClock{now: instant}))
	if err != nil {
		t.Fatalf("newResolver: %v", err)
	}
	if err := r.SetWorkspaceDir(testWS, t.TempDir()); err != nil {
		t.Fatalf("SetWorkspaceDir: %v", err)
	}

	// Act
	r.OnLink(testWS, shimclient.LinkConnected)

	// Assert
	if _, ok := r.Topic(testWS).Latest(); ok {
		t.Fatalf("a view was published for an unpainted state")
	}
	records := log.Records()
	if len(records) == 0 || records[len(records)-1].Level != "error" {
		t.Fatalf("records = %+v, want the failure recorded at ERROR", records)
	}
}

func TestAServingLinkWithNoWebStreamDrawsTheCompromisedTone(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Act
	h.r.SetParticipants(testWS, true, false)

	// Assert
	got := h.view(t).GetConnectivity()
	if got.GetTone() != "blue" {
		t.Fatalf("tone = %q, want the compromised tone: a client hop is down", got.GetTone())
	}
	if got.GetTitle() == "connected to the session" {
		t.Fatalf("title = %q, want the not-connected tooltip while a client hop is down", got.GetTitle())
	}
}

func TestTheLastPeerHopComingUpDrawsTheServingTone(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetParticipants(testWS, true, false)
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Act
	h.r.SetParticipants(testWS, true, true)

	// Assert
	got := h.view(t).GetConnectivity()
	if got.GetTone() != "green" {
		t.Fatalf("tone = %q, want green once every hop is live", got.GetTone())
	}
	if got.GetTitle() != "connected to the session" {
		t.Fatalf("title = %q, want the connected tooltip once every hop is live", got.GetTitle())
	}
}

func TestAParkedDeadLinkIsTheLiveRouteItStandsInFor(t *testing.T) {
	// Arrange, Act: the daemon's deliberate stand-down, whatever stood it down.
	got := connectivityKey(true, shimclient.LinkDead, true, wsm.Parked(time.Time{}), false)

	// Assert: `dead` hollows the indicator with "the session's process is
	// gone", which reports a fault for a route the daemon put down itself.
	if got != linkConnected {
		t.Fatalf("connectivityKey = %q, want %q for a parked session", got, linkConnected)
	}
}

func TestARevivalLiftsTheParkFromTheIndicator(t *testing.T) {
	// Arrange: parked, then the reviving prompt's own shim attaches.
	h := newHarness(t)
	h.ready(t)
	h.r.OnLink(testWS, shimclient.LinkDead)
	h.r.SetParked(testWS, true)
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Act: the revived shim dies for real.
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if got := h.view(t).GetConnectivity().GetGlyph(); got != connectivityGlyph(linkDead) {
		t.Fatalf("connectivity glyph = %q, want the dead glyph: the park was lifted by the revival", got)
	}
}

func TestConnectivityKeyOfADeadLinkUnderAPark(t *testing.T) {
	tests := []struct {
		name  string
		peers bool
		park  wsm.Park
		want  string
	}{
		{name: "no park: a dead link is dead", peers: true, park: wsm.ParkNone, want: linkDead},
		{name: "a park with both hops held: connected", peers: true, park: wsm.Parked(time.Time{}), want: linkConnected},
		{name: "a park with a hop down: severed", peers: false, park: wsm.Parked(time.Time{}), want: linkSevered},
		{name: "a park with a keep-alive scheduled draws alike", peers: true, park: wsm.Parked(instant), want: linkConnected},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := connectivityKey(true, shimclient.LinkDead, tt.peers, tt.park, false)

			// Assert
			if got != tt.want {
				t.Fatalf("key = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestADeadLinkUnderAStandingColdGateIsNoSession(t *testing.T) {
	// Arrange, Act: the gate runs no shim until it is answered.
	got := connectivityKey(true, shimclient.LinkDead, true, wsm.ParkNone, true)

	// Assert
	if got != linkNoSession {
		t.Fatalf("key = %q, want no_session: a gate's route is down on purpose", got)
	}
}

func TestAServingLinkUnderAStandingColdGateIsConnected(t *testing.T) {
	// Arrange, Act: a gate whose shim is still up draws its live route.
	got := connectivityKey(true, shimclient.LinkConnected, true, wsm.ParkNone, true)

	// Assert
	if got != linkConnected {
		t.Fatalf("key = %q, want connected", got)
	}
}
