package feed

import (
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/ids"
)

// A LIVE ROW TAKES THE TURN ITS ENTRY NAMES, not the turn in flight.
func TestALiveRowIsStampedWithItsEntrysTurn(t *testing.T) {
	cases := []struct {
		name  string
		stamp *conversationv1.TurnId
		want  string
	}{
		{name: "a stamped entry of an earlier turn keeps that turn", stamp: &conversationv1.TurnId{Value: "turn-1"}, want: "turn-1"},
		{name: "an unstamped entry falls back to the turn in flight", stamp: nil, want: "turn-2"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: turn-2 is in flight.
			h := newHarness(t)
			h.resolver.OnTurnOpened(testWorkspace, ids.TurnID("turn-1"))
			h.resolver.OnTurnOpened(testWorkspace, ids.TurnID("turn-2"))

			// Act
			h.resolver.OnActivity(testWorkspace, mainAgent(),
				responseFrame("unit-1", &conversationv1.AgentResponseStart{}, nil), tc.stamp, nil)

			// Assert
			if got := h.activityRow("unit-1").GetTurn().GetValue(); got != tc.want {
				t.Fatalf("row turn = %q, want %q", got, tc.want)
			}
		})
	}
}

// A ROW THE DAEMON COMPOSES INSIDE AN ENTRY IS NO ROW OF THAT ENTRY while it
// leaves it, and the entry is back in force once the row is drawn.
func TestLeavingAnEntryTakesItsPlaceOutOfForceUntilRestored(t *testing.T) {
	cases := []struct {
		name  string
		place *conversationv1.ConversationPlace
	}{
		{name: "a placed entry", place: &conversationv1.ConversationPlace{AtMs: 300, Ordinal: 4}},
		{name: "an entry whose serving side stated no place", place: nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s := &wsState{}
			leaveEntry := s.placingEntry(tc.place)

			// Act
			restore := s.leavingEntry()
			left, leftIn := s.entryPlace, s.inEntry
			restore()

			// Assert
			if left != nil || leftIn {
				t.Fatalf("while left: place %v, in entry %v; want no entry in force", left, leftIn)
			}
			if s.entryPlace != tc.place || !s.inEntry {
				t.Fatalf("after restore: place %v, in entry %v; want the entry back in force", s.entryPlace, s.inEntry)
			}
			leaveEntry()
			if s.entryPlace != nil || s.inEntry {
				t.Fatalf("after the entry: place %v, in entry %v; want none", s.entryPlace, s.inEntry)
			}
		})
	}
}

// THE ENTRY IN FORCE IS SWAPPED IN ONE SHAPE: placing an entry and leaving one
// each leave exactly what swappingEntry leaves, and restore what it restores.
func TestPlacingAndLeavingAnEntryShareTheSwap(t *testing.T) {
	place := &conversationv1.ConversationPlace{AtMs: 300, Ordinal: 4}
	prior := &conversationv1.ConversationPlace{AtMs: 100}
	cases := []struct {
		name  string
		swap  func(s *wsState) func()
		place *conversationv1.ConversationPlace
		in    bool
	}{
		{name: "placing an entry", swap: func(s *wsState) func() { return s.placingEntry(place) }, place: place, in: true},
		{name: "leaving an entry", swap: func(s *wsState) func() { return s.leavingEntry() }, place: nil, in: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: one entry already in force, on two states.
			viaSite, viaSwap := &wsState{entryPlace: prior, inEntry: true}, &wsState{entryPlace: prior, inEntry: true}

			// Act
			restoreSite, restoreSwap := tc.swap(viaSite), viaSwap.swappingEntry(tc.place, tc.in)

			// Assert
			if viaSite.entryPlace != viaSwap.entryPlace || viaSite.inEntry != viaSwap.inEntry {
				t.Fatalf("in force: (%v, %v), want swappingEntry's (%v, %v)", viaSite.entryPlace, viaSite.inEntry, viaSwap.entryPlace, viaSwap.inEntry)
			}
			restoreSite()
			restoreSwap()
			if viaSite.entryPlace != prior || !viaSite.inEntry || viaSwap.entryPlace != prior || !viaSwap.inEntry {
				t.Fatalf("restored: (%v, %v) and (%v, %v), want the prior entry back on both", viaSite.entryPlace, viaSite.inEntry, viaSwap.entryPlace, viaSwap.inEntry)
			}
		})
	}
}
