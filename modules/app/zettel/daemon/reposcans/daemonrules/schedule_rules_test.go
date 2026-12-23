package daemonrules

import (
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestTheScheduleIsClockRepeat pins each periodic package's loop to the one
// shared schedule: a hand-rolled wait-and-run loop beside it fails here. A
// job the phone hotspot paces runs on the paced schedule instead
// (hotspotpace.Pace.Loop), which is the one schedule of every paced job.
func TestTheScheduleIsClockRepeat(t *testing.T) {
	for _, tc := range []struct{ dir, schedule string }{
		{internalRepodivergenceDir, ".Pace.Loop("},
		{internalWorktreereapDir, "clock.Repeat("},
	} {
		dir := tc.dir
		t.Run(dir, func(t *testing.T) {
			// Act.
			repeats := sourcescan.Count(t, dir, tc.schedule)
			waits := sourcescan.Count(t, dir, "Clock.After(") + sourcescan.Count(t, dir, "clock.After(")

			// Assert.
			if repeats != 1 || waits != 0 {
				t.Fatalf("%s appears %d times and a hand-rolled .After( wait %d times; want one and no own wait", tc.schedule, repeats, waits)
			}
		})
	}
}
