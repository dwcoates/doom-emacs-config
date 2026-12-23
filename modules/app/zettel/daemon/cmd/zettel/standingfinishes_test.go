package main

import (
	"slices"
	"testing"

	"zettel/daemon/internal/ids"
)

// recordingLeaseWatcher is a promptqueue.LeaseWatcher that records what it
// was told.
type recordingLeaseWatcher struct{ told []ids.WorkspaceID }

func (r *recordingLeaseWatcher) LeaseChanged(ws ids.WorkspaceID) { r.told = append(r.told, ws) }

func TestLeasesTellingStandingFinishesTellBothTheOrchestratorAndTheFinishes(t *testing.T) {
	// Arrange
	inner := &recordingLeaseWatcher{}
	var finishes []ids.WorkspaceID
	sink := leasesTellingStandingFinishes{LeaseWatcher: inner, changed: func(ws ids.WorkspaceID) { finishes = append(finishes, ws) }}

	// Act
	sink.LeaseChanged("w1")

	// Assert
	if !slices.Equal(inner.told, []ids.WorkspaceID{"w1"}) || !slices.Equal(finishes, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("orchestrator told %v, finishes told %v; want both told w1", inner.told, finishes)
	}
}
