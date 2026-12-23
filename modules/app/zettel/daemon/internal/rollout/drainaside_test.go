package rollout

import (
	"context"
	"errors"
	"slices"
	"strings"
	"sync"
	"testing"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// leaseMoves is a state client that records which leases were handed off to a
// successor and which were taken back.
type leaseMoves struct {
	wsm.DB
	mu                sync.Mutex
	handedOff, backed []ids.LeaseID
}

func (l *leaseMoves) HandOffLease(id ids.LeaseID) {
	l.mu.Lock()
	l.handedOff = append(l.handedOff, id)
	l.mu.Unlock()
	l.DB.HandOffLease(id)
}

func (l *leaseMoves) TakeBackLease(id ids.LeaseID) {
	l.mu.Lock()
	l.backed = append(l.backed, id)
	l.mu.Unlock()
	l.DB.TakeBackLease(id)
}

func (l *leaseMoves) moves() (handedOff, backed []ids.LeaseID) {
	l.mu.Lock()
	defer l.mu.Unlock()
	return slices.Clone(l.handedOff), slices.Clone(l.backed)
}

func newLeaseMovesHarness(t *testing.T) (*harness, *leaseMoves) {
	t.Helper()
	db := &leaseMoves{}
	h := newHarness(t, func(d *Deps) {
		db.DB = d.DB
		d.DB = db
	})
	return h, db
}

func TestAHandoverStandsTheScheduledDrainAside(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)

	// Act
	if err := runHandover(t, h, 1); err != nil {
		t.Fatalf("Handover: %v", err)
	}

	// Assert
	if aside, back := h.drainAside.Load(), h.drainBack.Load(); aside != 1 || back != 0 {
		t.Fatalf("drain stood aside %d times and back %d, want once and never", aside, back)
	}
}

func TestARestartStandsTheScheduledDrainAside(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)

	// Act
	runRestart(t, h)

	// Assert
	if aside, back := h.drainAside.Load(), h.drainBack.Load(); aside != 1 || back != 0 {
		t.Fatalf("drain stood aside %d times and back %d, want once and never", aside, back)
	}
}

func TestAnAbandonedHandoverLetsTheScheduledDrainFireAgain(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.spawner.err = errFake

	// Act
	_, err := h.c.HandOver(context.Background(), unforcedAsk)

	// Assert
	if err == nil {
		t.Fatalf("HandOver succeeded with no successor")
	}
	if aside, back := h.drainAside.Load(), h.drainBack.Load(); aside != 1 || back != 1 {
		t.Fatalf("drain stood aside %d times and back %d, want once each", aside, back)
	}
}

func TestADaemonExitingForAScheduleClaimsNoHandover(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.drainRefuses = errFake

	// Act
	_, err := h.c.HandOver(context.Background(), unforcedAsk)

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("HandOver = %v, want the drain's refusal", err)
	}
	if len(h.announcer.Sent()) != 0 {
		t.Fatalf("a stand-down was announced by a handover that claimed nothing")
	}
	// The slot is free: the next attempt is refused by the drain alone.
	var inFlight *ErrAlreadyRollingOut
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); errors.As(err, &inFlight) {
		t.Fatalf("the refused handover left its slot claimed: %v", err)
	}
}

func TestATransferHandsItsHoldOffToTheSuccessor(t *testing.T) {
	// Arrange
	h, db := newLeaseMovesHarness(t)
	ws, _ := h.workspace(t)
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err != nil {
		t.Fatalf("HandOver: %v", err)
	}

	// Act: the transfer runs to its adoption window.
	h.clock.awaitArmed(t, adoptionWindow)

	// Assert
	hold, held, err := h.db.Lease(context.Background(), ws)
	if err != nil || !held {
		t.Fatalf("Lease = (held %v, %v), want the transfer's hold", held, err)
	}
	if handedOff, backed := db.moves(); !slices.Equal(handedOff, []ids.LeaseID{hold.ID}) || len(backed) != 0 {
		t.Fatalf("handed off %v and took back %v, want [%s] and nothing", handedOff, backed, hold.ID)
	}
}

func TestARestartKeepsItsHoldsForItsOwnExit(t *testing.T) {
	// Arrange
	h, db := newLeaseMovesHarness(t)
	h.workspace(t)

	// Act
	runRestart(t, h)

	// Assert
	if handedOff, _ := db.moves(); len(handedOff) != 0 {
		t.Fatalf("handed off %v, want nothing: a restart's replacement drains no hold", handedOff)
	}
}

func TestATransferTakenBackTakesItsHoldBack(t *testing.T) {
	// Arrange
	h, db := newLeaseMovesHarness(t)
	h.workspace(t)

	// Act: no successor adopts within the window.
	expireAdoption(t, h)

	// Assert
	handedOff, backed := db.moves()
	if len(handedOff) != 1 || !slices.Equal(handedOff, backed) {
		t.Fatalf("handed off %v and took back %v, want the one hold in both", handedOff, backed)
	}
}

func TestNewRefusesWithoutTheScheduledDrainsStandingAside(t *testing.T) {
	// Arrange
	h := newHarness(t)
	for _, drop := range []func(*Deps){
		func(d *Deps) { d.StandDrainAside = nil },
		func(d *Deps) { d.StandDrainBack = nil },
	} {
		deps := h.c.deps
		drop(&deps)

		// Act
		_, err := New(deps)

		// Assert
		if err == nil || !strings.Contains(err.Error(), "scheduled drain") {
			t.Fatalf("New = %v, want the missing wiring refused", err)
		}
	}
}
