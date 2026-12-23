package feed

import (
	"testing"

	"zettel/daemon/internal/ids"
)

// The accumulators hold exactly what the wire cannot restate. Each resolves on
// first sight, because a frame of an upserted unit may be the FIRST one a late
// consumer receives.

func TestUnitResolvesOnFirstSightAndIsStableAfterwards(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.resolver.mu.Lock()
	defer h.resolver.mu.Unlock()
	s := h.resolver.state(testWorkspace)

	// Act.
	first := s.unit("unit-1")
	first.startedAtMs = 1_000
	second := s.unit("unit-1")

	// Assert.
	if second != first {
		t.Fatal("a second lookup minted a new unit rather than resolving the first")
	}
	if second.startedAtMs != 1_000 {
		t.Fatalf("startedAtMs = %d, want the carried fact", second.startedAtMs)
	}
}

func TestProseResolvesOnFirstSightAndIsStableAfterwards(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.resolver.mu.Lock()
	defer h.resolver.mu.Unlock()
	s := h.resolver.state(testWorkspace)

	// Act.
	first := s.prose("unit-1")
	first.markdown = "hello"
	second := s.prose("unit-1")

	// Assert.
	if second != first || second.markdown != "hello" {
		t.Fatal("the prose fold did not resolve to the same accumulation")
	}
}

func TestShellResolvesOnFirstSightAndIsStableAfterwards(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.resolver.mu.Lock()
	defer h.resolver.mu.Unlock()
	s := h.resolver.state(testWorkspace)

	// Act.
	first := s.shell("work-1")
	first.spool = "out"
	second := s.shell("work-1")

	// Assert.
	if second != first || second.spool != "out" {
		t.Fatal("the shell accumulation did not resolve to the same state")
	}
}

func TestSeparateUnitsNeverShareAccumulation(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.resolver.mu.Lock()
	defer h.resolver.mu.Unlock()
	s := h.resolver.state(testWorkspace)

	// Act.
	a := s.unit("unit-1")
	b := s.unit("unit-2")

	// Assert: two blocks arriving at once cannot merge.
	if a == b {
		t.Fatal("two units resolved to one accumulation")
	}
}

func TestADetachmentsSourceFollowsTheReplayednessOfItsPlane(t *testing.T) {
	for _, tc := range []struct {
		plane rowPlane
		want  detachmentSource
	}{
		{planeLive, detachmentLive},
		{planeHistory, detachmentReplayed},
		{planeInherited, detachmentReplayed},
	} {
		t.Run(tc.plane.String(), func(t *testing.T) {
			// Act / Assert.
			if got := detachmentSourceOf(tc.plane); got != tc.want {
				t.Fatalf("source of %s = %s, want %s", tc.plane, got, tc.want)
			}
		})
	}
}

func TestEveryDetachmentSourceHasAName(t *testing.T) {
	for _, tc := range []struct {
		source detachmentSource
		want   string
	}{
		{detachmentLive, "live"},
		{detachmentReplayed, "replayed"},
		{detachmentStanding, "standing"},
		{detachmentAcrossAttach, "across_attach"},
		{detachmentAcrossAttach + 1, "unknown"},
	} {
		t.Run(tc.want, func(t *testing.T) {
			// Act / Assert.
			if got := tc.source.String(); got != tc.want {
				t.Fatalf("String() = %q, want %q", got, tc.want)
			}
		})
	}
}

// TestAHeldDetachmentsSourceSaysWhetherThisViewCouldHaveSeenItsCall pins
// holdSource: a unit once shown to predate the view stays so, and a live
// announcement of a unit never heard in a turn running at the attach predates
// the view too.
func TestAHeldDetachmentsSourceSaysWhetherThisViewCouldHaveSeenItsCall(t *testing.T) {
	for _, tc := range []struct {
		name    string
		arrange func(s *wsState)
		source  detachmentSource
		want    detachmentSource
	}{
		{
			name:   "a live announcement outside any attach stays live",
			source: detachmentLive,
			want:   detachmentLive,
		},
		{
			name: "a live announcement of an unheard unit in the stamped turn running at attach predates the view",
			arrange: func(s *wsState) {
				turn := ids.TurnID("turn-1")
				s.runningAtAttach[turn] = true
				s.entryTurn = &turn
			},
			source: detachmentLive,
			want:   detachmentAcrossAttach,
		},
		{
			name: "an unstamped announcement is judged by the turn in flight",
			arrange: func(s *wsState) {
				turn := ids.TurnID("turn-1")
				s.runningAtAttach[turn] = true
				s.turnInFlight = &turn
			},
			source: detachmentLive,
			want:   detachmentAcrossAttach,
		},
		{
			name: "a unit this view heard stays live in a turn running at attach",
			arrange: func(s *wsState) {
				turn := ids.TurnID("turn-1")
				s.runningAtAttach[turn] = true
				s.entryTurn = &turn
				s.unit("unit-1")
			},
			source: detachmentLive,
			want:   detachmentLive,
		},
		{
			name: "a live announcement in a turn not running at attach stays live",
			arrange: func(s *wsState) {
				s.runningAtAttach[ids.TurnID("turn-0")] = true
				turn := ids.TurnID("turn-1")
				s.entryTurn = &turn
			},
			source: detachmentLive,
			want:   detachmentLive,
		},
		{
			name:    "a unit already shown standing stays standing when restated live",
			arrange: func(s *wsState) { s.holdSource("unit-1", detachmentStanding) },
			source:  detachmentLive,
			want:    detachmentStanding,
		},
		{
			name:    "a unit already shown replayed stays replayed when restated live",
			arrange: func(s *wsState) { s.holdSource("unit-1", detachmentReplayed) },
			source:  detachmentLive,
			want:    detachmentReplayed,
		},
		{
			name:    "a unit held live is judged afresh",
			arrange: func(s *wsState) { s.holdSource("unit-1", detachmentLive) },
			source:  detachmentStanding,
			want:    detachmentStanding,
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.resolver.mu.Lock()
			defer h.resolver.mu.Unlock()
			s := h.resolver.state(testWorkspace)
			if tc.arrange != nil {
				tc.arrange(s)
			}

			// Act.
			got := s.holdSource("unit-1", tc.source)

			// Assert.
			if got != tc.want {
				t.Fatalf("holdSource = %s, want %s", got, tc.want)
			}
		})
	}
}
