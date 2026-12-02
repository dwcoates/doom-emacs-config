package daemonrules

import (
	"testing"

	"agent-repld/reposcans/internal/sourcescan"
)

// internalPersistentwifiDir is the package these rules hold, under the daemon module's root.
const internalPersistentwifiDir = "internal/persistentwifi"

// TestTheStandingIsHeardNeverRepeated pins the re-read to the host's own
// change signals: a clock.Repeat beside them, or a second hand-rolled wait
// beside the failover's one retry timer, fails here.
func TestTheStandingIsHeardNeverRepeated(t *testing.T) {
	sourcescan.InPackage(t, internalPersistentwifiDir)
	// Act.
	repeats := sourcescan.Count(t, internalPersistentwifiDir, "clock.Repeat(")
	waits := sourcescan.Count(t, internalPersistentwifiDir, "Clock.After(") + sourcescan.Count(t, internalPersistentwifiDir, "clock.After(")

	// Assert.
	if repeats != 0 || waits != 1 {
		t.Fatalf("clock.Repeat( appears %d times and a clock .After( wait %d times; want no Repeat and only the failover retry's wait", repeats, waits)
	}
}

// TestTheNoHotspotFaultIsBuiltOnce pins the no-hotspot configuration fault to
// errNoHotspot: a step that spells its own fault beside it fails here.
func TestTheNoHotspotFaultIsBuiltOnce(t *testing.T) {
	sourcescan.InPackage(t, internalPersistentwifiDir)
	// Act.
	built := sourcescan.Count(t, internalPersistentwifiDir, "usersetup.Errorf(")

	// Assert.
	if built != 1 {
		t.Fatalf("usersetup.Errorf( appears %d times; want only errNoHotspot's", built)
	}
}

// TestTheSavedNetworksAreReadAtOneSite pins every read of the saved networks
// to persistentwifi's savedNetworks, so the join's record and the choice
// between known Wi-Fi and the hotspot cannot read them with different bounds.
func TestTheSavedNetworksAreReadAtOneSite(t *testing.T) {
	sourcescan.InPackage(t, internalPersistentwifiDir)
	// Act.
	reads := sourcescan.Count(t, internalPersistentwifiDir, "c.host.SavedNetworks(")

	// Assert.
	if reads != 1 {
		t.Fatalf("c.host.SavedNetworks( appears %d times; want only savedNetworks'", reads)
	}
}

// TestEveryAttemptStartsAndEndsAtOneSite pins the failover's attempts and the
// hotspot watch's scans to startAttemptLocked and endAttempt, so leaving the
// quiet state cancels every one of them.
func TestEveryAttemptStartsAndEndsAtOneSite(t *testing.T) {
	sourcescan.InPackage(t, internalPersistentwifiDir)
	// Act.
	starts := sourcescan.Count(t, internalPersistentwifiDir, "c.failoverCancel = cancel")
	ends := sourcescan.Count(t, internalPersistentwifiDir, "c.failoverCancel = nil")

	// Assert.
	if starts != 1 || ends != 1 {
		t.Fatalf("the attempt cancel is set at %d sites and cleared at %d; want only startAttemptLocked's and endAttempt's", starts, ends)
	}
}
