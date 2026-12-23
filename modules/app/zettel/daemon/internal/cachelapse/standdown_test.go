package cachelapse

import (
	"context"
	"errors"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycle"
	"zettel/daemon/internal/sessionwhy"
	"zettel/daemon/internal/wsm"
)

// visitAt is when a settings pick started the harness workspace's shim.
var visitAt = now.Add(-time.Minute)

// warm is a visible workspace whose last turn ended ten minutes ago, so a
// beat is owed.
func warm() wsm.Workspace {
	rec := visible()
	ended := now.Add(-10 * time.Minute)
	rec.LastTurnEndedAt = &ended
	rec.LastWorkAt = &ended
	return rec
}

// idleWarm is warm() with its last turn ended two hours ago, past the idle
// grace, so a park its owner takes is taken at once.
func idleWarm() wsm.Workspace {
	rec := visible()
	ended := now.Add(-2 * time.Hour)
	rec.LastTurnEndedAt = &ended
	rec.LastWorkAt = &ended
	return rec
}

// knownCold is a visible workspace whose cache was marked cold at its last
// turn's end, so no beat is owed: a held keep-alive cadence's lapse.
func knownCold() wsm.Workspace {
	rec := warm()
	rec.CacheColdTurnAt = rec.LastTurnEndedAt
	return rec
}

// visited is REC with a settings visit begun at visitAt.
func visited(rec wsm.Workspace) wsm.Workspace {
	at := visitAt
	rec.SettingsVisitAt = &at
	return rec
}

// idle makes the harness workspace's last work, and its last turn end, two
// hours ago, past the idle grace; a cache marked cold at that turn stays so.
func (h *harness) idle() *harness {
	ago := now.Add(-2 * time.Hour)
	h.db.sessions[theWorkspace] = liveSession(theWorkspace)
	rec := h.db.records[theWorkspace]
	rec.LastWorkAt = &ago
	if ended := rec.LastTurnEndedAt; ended != nil {
		if cold := rec.CacheColdTurnAt; cold != nil && cold.Equal(*ended) {
			rec.CacheColdTurnAt = &ago
		}
		rec.LastTurnEndedAt = &ago
	}
	h.db.records[theWorkspace] = rec
	return h
}

// reconcile applies one reconcile edge to the harness workspace.
func (h *harness) reconcile(why string) {
	h.keeper.apply(context.Background(), edge{ws: theWorkspace, why: why})
}

// ownerRecords are the INFO records of the workspace's owner changing.
func (h *harness) ownerRecords() []dlog.Record {
	var out []dlog.Record
	for _, r := range h.log.Records() {
		if r.Operation == opOwner && r.Level == "info" {
			out = append(out, r)
		}
	}
	return out
}

func TestAHeldKeepaliveIdleSessionIsParkedWhenItsCacheIsCold(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold()).idle()

	// Act
	h.reconcile("a session came up")

	// Assert
	if len(h.coldDowns) != 1 || h.coldDowns[0].ws != theWorkspace || !h.coldDowns[0].beat.Equal(now) {
		t.Fatalf("cold parks = %+v, want one for the workspace at %v", h.coldDowns, now)
	}
	if len(h.cycled) != 0 || len(h.visitDowns) != 0 {
		t.Fatalf("cycle %+v, visit %+v: want only the cold park", h.cycled, h.visitDowns)
	}
	records := h.ownerRecords()
	if len(records) != 1 || records[0].Context["owner"] != ownerCold || records[0].Message != "the session's stand-down owner changed" {
		t.Fatalf("owner records = %+v, want one naming %s", records, ownerCold)
	}
}

func TestEachOwnerIsGivenByWhyNoBeatIsOwed(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    string
	}{
		{name: "a warm cache owes a beat", arrange: func(h *harness) { h.db.records[theWorkspace] = warm() }, want: ownerCycle},
		{name: "a cache with nothing warm to keep", arrange: func(h *harness) {}, want: ownerCold},
		{name: "a run at its break-even", arrange: func(h *harness) {
			rec := idleWarm()
			rec.KeepaliveRunBeats = KeepaliveRunCap
			h.db.records[theWorkspace] = rec
		}, want: ownerCold},
		{name: "a backlogged workspace whose lapse is armed", arrange: func(h *harness) {
			h.db.records[theWorkspace] = backlogged()
			h.keeper.deadlines[theWorkspace] = lapseAt
		}, want: ownerLapse},
		{name: "a backlogged workspace with no lapse armed", arrange: func(h *harness) {
			rec := backlogged()
			worked := now.Add(-2 * time.Hour)
			rec.LastWorkAt = &worked
			h.db.records[theWorkspace] = rec
		}, want: ownerCold},
		{name: "a closed workspace whose last beat is spent", arrange: func(h *harness) {
			rec := idleWarm()
			rec.Finished = true
			rec.Finish = &wsm.Finish{At: now.Add(-3 * time.Hour)}
			h.db.records[theWorkspace] = rec
		}, want: ownerCold},
		{name: "a session idle past the cutoff before its beat", arrange: func(h *harness) {
			rec := warm()
			worked := now.Add(-6 * time.Hour)
			rec.LastWorkAt = &worked
			h.db.records[theWorkspace] = rec
		}, want: ownerSweep},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, visible()).idle()
			tt.arrange(h)

			// Act
			h.reconcile("a session came up")

			// Assert
			if got := h.keeper.owners[theWorkspace]; got.owner != tt.want || got.up {
				t.Fatalf("owner = %+v, want %s", got, tt.want)
			}
			if parked := len(h.coldDowns) == 1; parked != (tt.want == ownerCold) {
				t.Fatalf("cold parks = %+v, want one only for the cold park", h.coldDowns)
			}
		})
	}
}

func TestAnOwnerThatStandsIsRecordedAtInfoOnce(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold()).idle()
	h.reconcile("a session came up")

	// Act
	h.reconcile("the session fell free")

	// Assert
	if records := h.ownerRecords(); len(records) != 1 {
		t.Fatalf("owner records = %+v, want the one change", records)
	}
	if len(h.coldDowns) != 2 {
		t.Fatalf("cold parks = %+v, want the park asked on each reconcile", h.coldDowns)
	}
}

func TestAnAdoptedSessionKeepsItsOwnerAcrossAHandover(t *testing.T) {
	tests := []struct {
		name   string
		rec    wsm.Workspace
		assert func(t *testing.T, h *harness)
	}{
		{name: "a cold cache", rec: knownCold(), assert: func(t *testing.T, h *harness) {
			if len(h.coldDowns) != 1 {
				t.Fatalf("cold parks = %+v, want the successor's park", h.coldDowns)
			}
		}},
		{name: "a settings visit", rec: visited(knownCold()), assert: func(t *testing.T, h *harness) {
			if len(h.visitDowns) != 1 || !h.visitDowns[0].beat.Equal(visitAt) {
				t.Fatalf("visit stand-downs = %+v, want the successor's at the pick", h.visitDowns)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the predecessor owned the session, and handed it over;
			// the successor shares only the store.
			before := newHarness(t, tt.rec).idle()
			before.reconcile("a session came up")
			after := newHarness(t, tt.rec)
			after.db = before.db
			after.keeper.deps.DB = before.db
			want := before.keeper.owners[theWorkspace]

			// Act: the adoption's session coming up.
			after.keeper.SessionUp(theWorkspace)
			after.applyQueued()

			// Assert
			if got := after.keeper.owners[theWorkspace]; got != want {
				t.Fatalf("successor's owner = %+v, want the predecessor's %+v", got, want)
			}
			tt.assert(t, after)
		})
	}
}

func TestAnAPISettingsVisitIsStoodDownWithNoSwitchAway(t *testing.T) {
	// Arrange: the pick is recorded before its bring-up; nobody is looking
	// at the workspace.
	h := newHarness(t, warm())
	h.keeper.SettingsVisitStarted(theWorkspace, visitAt)

	// Act: the revival's session comes up.
	h.applyQueued()

	// Assert
	if len(h.visitDowns) == 0 || h.visitDowns[len(h.visitDowns)-1] != (cycleCall{ws: theWorkspace, beat: visitAt}) {
		t.Fatalf("visit stand-downs = %+v, want one since the pick", h.visitDowns)
	}
	if got := h.keeper.owners[theWorkspace].owner; got != ownerVisit {
		t.Fatalf("owner = %q, want %s", got, ownerVisit)
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: opVisit, Message: "a settings pick started the workspace's shim; the visit owns its stand-down until it ends"}) {
		t.Fatal("the visit's start was not recorded at info")
	}
}

func TestASettingsVisitThatCannotBeRecordedIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t, warm())
	h.db.visitErr = errors.New("store unreachable")

	// Act
	h.keeper.SettingsVisitStarted(theWorkspace, visitAt)

	// Assert
	if !h.found(dlog.RecordQuery{Level: "error", Operation: opVisit}) {
		t.Fatal("the failed visit was not recorded at error")
	}
	if h.db.records[theWorkspace].SettingsVisitAt != nil || len(h.keeper.take()) != 0 {
		t.Fatal("a visit that could not be recorded left a mark or an edge")
	}
}

func TestARevivalThatOnlyDeliversHeldPromptsIsNoRealTurn(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(h *harness)
		wantVisit bool
	}{
		{name: "the bring-up started the session after the pick", arrange: func(h *harness) {
			session := liveSession(theWorkspace)
			session.StartedAt = visitAt.Add(2 * time.Second)
			h.db.sessions[theWorkspace] = session
		}, wantVisit: true},
		{name: "a delivered prompt's turn closed after the pick", arrange: func(h *harness) {
			rec := h.db.records[theWorkspace]
			ended := visitAt.Add(30 * time.Second)
			rec.LastTurnEndedAt = &ended
			rec.LastWorkAt = &ended
			h.db.records[theWorkspace] = rec
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, visited(warm()))
			tt.arrange(h)

			// Act
			h.reconcile("a session came up")

			// Assert
			if asked := len(h.visitDowns) == 1; asked != tt.wantVisit {
				t.Fatalf("visit stand-downs = %+v, want asked %v", h.visitDowns, tt.wantVisit)
			}
			if ended := h.db.records[theWorkspace].SettingsVisitAt == nil; ended == tt.wantVisit {
				t.Fatalf("visit ended = %v, want it ended only after a real turn", ended)
			}
		})
	}
}

func TestARealTurnHandsTheVisitsSessionToTheCycle(t *testing.T) {
	// Arrange
	rec := visited(warm())
	ended := visitAt.Add(30 * time.Second)
	rec.LastTurnEndedAt = &ended
	rec.LastWorkAt = &ended
	h := newHarness(t, rec)

	// Act
	h.reconcile("a turn's close was recorded")

	// Assert
	if got := h.keeper.owners[theWorkspace].owner; got != ownerCycle {
		t.Fatalf("owner = %q, want %s", got, ownerCycle)
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: opVisit, Message: "the settings visit ended"}) {
		t.Fatal("the visit's end was not recorded at info")
	}
}

func TestAVisitEndsOnlyOnceItsSessionIsStoodDown(t *testing.T) {
	tests := []struct {
		name     string
		parkedAt time.Time
		wantEnd  bool
	}{
		{name: "the park the pick revived", parkedAt: visitAt.Add(-time.Hour)},
		{name: "a park after the pick", parkedAt: visitAt.Add(time.Minute), wantEnd: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, visited(warm()))
			h.serving = false
			session := liveSession(theWorkspace)
			session.Terminal = &wsm.SessionTerminal{Kind: wsm.TerminalParked, At: tt.parkedAt}
			h.db.sessions[theWorkspace] = session

			// Act
			h.reconcile("the workspace was backlogged, shown, selected or deselected")

			// Assert
			if ended := h.db.records[theWorkspace].SettingsVisitAt == nil; ended != tt.wantEnd {
				t.Fatalf("visit ended = %v, want %v", ended, tt.wantEnd)
			}
			if len(h.visitDowns) != 0 || len(h.coldDowns) != 0 {
				t.Fatalf("visit %+v, cold %+v: want nothing asked of a session no shim serves", h.visitDowns, h.coldDowns)
			}
		})
	}
}

func TestTheExemptionsLeaveTheSessionUp(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    string
	}{
		{name: "the workspace the user is looking at", arrange: func(h *harness) {
			rec := h.db.records[theWorkspace]
			rec.Current = true
			h.db.records[theWorkspace] = rec
		}, want: upInView},
		{name: "a workspace in remote control", arrange: func(h *harness) {
			h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
		}, want: upRemoteControl},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a cold cache and a standing visit, either of which
			// would stand an exempt-free session down.
			h := newHarness(t, visited(knownCold()))
			tt.arrange(h)

			// Act
			h.reconcile("a session came up")

			// Assert
			if len(h.coldDowns) != 0 || len(h.visitDowns) != 0 || len(h.cycled) != 0 {
				t.Fatalf("cold %+v, visit %+v, cycle %+v: want nothing asked", h.coldDowns, h.visitDowns, h.cycled)
			}
			records := h.ownerRecords()
			if len(records) != 1 || records[0].Context["left_up"] != tt.want {
				t.Fatalf("owner records = %+v, want the session left up for %s", records, tt.want)
			}
		})
	}
}

func TestAModeTurnedOffGivesTheSessionItsOwnerAgain(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold()).idle()
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
	h.reconcile("a session came up")
	h.db.remote[theWorkspace] = false

	// Act
	h.keeper.RemoteControlChanged(theWorkspace)
	h.applyQueued()

	// Assert
	if len(h.coldDowns) != 1 {
		t.Fatalf("cold parks = %+v, want the park once the mode is off", h.coldDowns)
	}
}

func TestARemoteControlModeThatCannotBeReadLeavesTheOwnerAsItWas(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold())
	h.db.remoteErr = errors.New("store unreachable")

	// Act
	h.reconcile("a session came up")

	// Assert
	if len(h.coldDowns) != 0 {
		t.Fatalf("cold parks = %+v, want none on an unread mode", h.coldDowns)
	}
	if _, owned := h.keeper.owners[theWorkspace]; owned {
		t.Fatal("an owner was recorded from an unread mode")
	}
	if !h.found(dlog.RecordQuery{Level: "error", Operation: lifecycle.OpRegistry, Message: "could not read the workspace's standing, so its lifecycle is not decided"}) {
		t.Fatal("the unread standing was not recorded at error by the registry")
	}
}

func TestASessionNoShimServesHasNoOwner(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold()).idle()
	h.reconcile("a session came up")
	h.serving = false

	// Act
	h.reconcile("the session parked")

	// Assert
	if _, owned := h.keeper.owners[theWorkspace]; owned {
		t.Fatal("a session no shim serves kept an owner")
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: opOwner, Message: "the session is no longer live here; it needs no stand-down owner"}) {
		t.Fatal("the dropped owner was not recorded at info")
	}
	if len(h.coldDowns) != 1 {
		t.Fatalf("cold parks = %+v, want only the live session's", h.coldDowns)
	}
}

func TestTheColdParkWaitsOutTheGraceAfterTheLastWork(t *testing.T) {
	// Arrange: a cold workspace that last worked ten minutes ago, as a cold
	// gate's answer or a new workspace's first prompt leaves it.
	h := newHarness(t, knownCold())
	h.reconcile("a session came up")
	if len(h.coldDowns) != 0 {
		t.Fatalf("cold parks = %+v, want none inside the grace", h.coldDowns)
	}
	due := lastWorked().Add(testHoldAfterWork)
	if got := h.keeper.idleDue[theWorkspace]; !got.Equal(due) {
		t.Fatalf("cold park armed at %v, want %v", got, due)
	}
	h.clock.Set(due)

	// Act
	h.keeper.idleParksDue(context.Background())

	// Assert
	if len(h.coldDowns) != 1 || !h.coldDowns[0].beat.Equal(due) {
		t.Fatalf("cold parks = %+v, want one at %v", h.coldDowns, due)
	}
	if _, armed := h.keeper.idleDue[theWorkspace]; armed {
		t.Fatal("a cold park taken stayed armed")
	}
}

func TestATurnDuringTheGraceHandsTheParkToTheIdlePark(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold())
	h.reconcile("a session came up")
	rec := h.db.records[theWorkspace]
	ended := now.Add(time.Minute)
	rec.LastTurnEndedAt = &ended
	rec.LastWorkAt = &ended
	h.db.records[theWorkspace] = rec
	h.clock.Set(now.Add(2 * time.Minute))

	// Act
	h.reconcile("a turn's close was recorded")

	// Assert: the idle park, timed from the turn, takes the cold park's place.
	if got, want := h.keeper.idleDue[theWorkspace], ended.Add(testHoldAfterWork); !got.Equal(want) {
		t.Fatalf("idle park armed at %v, want the turn's grace %v", got, want)
	}
	if got := h.keeper.owners[theWorkspace].owner; got != ownerCycle {
		t.Fatalf("owner = %q, want %s", got, ownerCycle)
	}
}

func TestAColdParkWhoseEngagementCannotBeReadIsAnError(t *testing.T) {
	// Arrange: the remote-control read passes, the session read fails.
	h := newHarness(t, knownCold())
	h.db.sessions = nil
	h.db.sessionErr = errors.New("store unreachable")

	// Act
	h.keeper.ownCold(context.Background(), h.log.Global(), h.db.records[theWorkspace], "a test", time.Time{}, false)

	// Assert
	if len(h.coldDowns) != 0 {
		t.Fatalf("cold parks = %+v, want none on an unread engagement", h.coldDowns)
	}
	if !h.found(dlog.RecordQuery{Level: "error", Operation: opOwner}) {
		t.Fatal("the unread engagement was not recorded at error")
	}
}

// idleFor makes the harness workspace's last turn, and its last work, end
// AGO before now, its cache warm.
func (h *harness) idleFor(ago time.Duration) *harness {
	at := now.Add(-ago)
	rec := h.db.records[theWorkspace]
	rec.LastTurnEndedAt = &at
	rec.LastWorkAt = &at
	h.db.records[theWorkspace] = rec
	h.db.sessions[theWorkspace] = liveSession(theWorkspace)
	return h
}

// keptAliveAgo makes the harness workspace's last keep-alive AGO before now.
func (h *harness) keptAliveAgo(ago time.Duration) *harness {
	at := now.Add(-ago)
	rec := h.db.records[theWorkspace]
	rec.LastKeepaliveAt = &at
	h.db.records[theWorkspace] = rec
	return h
}

func TestAnIdleSessionIsParkedOnceItsGraceRunsOut(t *testing.T) {
	// Arrange: the last turn ended 30 minutes ago, so the beat is 22 minutes off.
	h := newHarness(t, visible()).idleFor(30 * time.Minute)

	// Act
	h.reconcile("a session came up")

	// Assert
	want := now.Add(-30 * time.Minute)
	if len(h.idleDowns) != 1 || !h.idleDowns[0].beat.Equal(want) {
		t.Fatalf("idle parks = %+v, want one idle since %v", h.idleDowns, want)
	}
	if got := h.keeper.owners[theWorkspace].owner; got != ownerCycle {
		t.Fatalf("owner = %q, want %s", got, ownerCycle)
	}
}

func TestAnIdleParkWaitsOutTheGraceAfterTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t, visible()).idleFor(5 * time.Minute)
	h.reconcile("a turn's close was recorded")
	due := now.Add(-5 * time.Minute).Add(testHoldAfterWork)
	if got := h.keeper.idleDue[theWorkspace]; !got.Equal(due) {
		t.Fatalf("idle park armed at %v, want %v", got, due)
	}
	if len(h.idleDowns) != 0 {
		t.Fatalf("idle parks = %+v, want none inside the grace", h.idleDowns)
	}
	h.clock.Set(due)

	// Act
	h.keeper.idleParksDue(context.Background())

	// Assert
	if len(h.idleDowns) != 1 {
		t.Fatalf("idle parks = %+v, want one once the grace ran out", h.idleDowns)
	}
	if _, armed := h.keeper.idleDue[theWorkspace]; armed {
		t.Fatal("an idle park taken stayed armed")
	}
}

func TestAnIdleParkIsMeasuredFromTheLastWork(t *testing.T) {
	// Arrange: a turn 30 minutes ago, and work ending 5 minutes ago.
	h := newHarness(t, visible()).idleFor(30 * time.Minute)
	ended := now.Add(-5 * time.Minute)
	rec := h.db.records[theWorkspace]
	rec.LastWorkAt = &ended
	h.db.records[theWorkspace] = rec

	// Act
	h.reconcile("a turn's close was recorded")

	// Assert
	if len(h.idleDowns) != 0 {
		t.Fatalf("idle parks = %+v, want none 5 minutes after the turn", h.idleDowns)
	}
	if got, want := h.keeper.idleDue[theWorkspace], ended.Add(testHoldAfterWork); !got.Equal(want) {
		t.Fatalf("idle park armed at %v, want %v", got, want)
	}
}

func TestAnIdleParkWhoseGraceRunsIntoTheRestoreLeadIsLeftToTheBeat(t *testing.T) {
	// Arrange: a keep-alive 45 minutes ago puts the beat 7 minutes off, and
	// work 5 minutes ago puts the grace 15 minutes off.
	h := newHarness(t, visible()).idleFor(2 * time.Hour).keptAliveAgo(45 * time.Minute)
	rec := h.db.records[theWorkspace]
	worked := now.Add(-5 * time.Minute)
	rec.LastWorkAt = &worked
	h.db.records[theWorkspace] = rec

	// Act
	h.reconcile("a session came up")

	// Assert
	if len(h.idleDowns) != 0 {
		t.Fatalf("idle parks = %+v, want none: the beat's stand-down parks it", h.idleDowns)
	}
	if _, armed := h.keeper.idleDue[theWorkspace]; armed {
		t.Fatal("an idle park past the restore was armed")
	}
}

func TestASessionRestoredForItsBeatIsNotParkedBeforeTheBeat(t *testing.T) {
	// Arrange: idle two hours, its beat 30 seconds off, inside the restore lead.
	h := newHarness(t, visible()).idleFor(2 * time.Hour).keptAliveAgo(KeepaliveInterval - 30*time.Second)

	// Act
	h.reconcile("a session came up")

	// Assert
	if len(h.idleDowns) != 0 {
		t.Fatalf("idle parks = %+v, want none inside the restore lead", h.idleDowns)
	}
}

func TestASessionAwaitingItsKeepalivesAnswerIsNotIdleParked(t *testing.T) {
	// Arrange
	h := newHarness(t, visible()).idleFor(30 * time.Minute)
	h.keeper.answering[theWorkspace] = now.Add(-time.Second)

	// Act
	h.reconcile("a session came up")

	// Assert
	if len(h.idleDowns) != 0 {
		t.Fatalf("idle parks = %+v, want none while the keep-alive's answer is awaited", h.idleDowns)
	}
}

func TestAnIdleParkWhoseSessionCannotBeReadIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t, visible()).idleFor(30 * time.Minute)
	h.db.sessionErr = errors.New("store unreachable")

	// Act
	h.keeper.ownIdle(context.Background(), h.log.Global(), h.db.records[theWorkspace], now.Add(time.Hour), time.Time{}, false)

	// Assert
	if len(h.idleDowns) != 0 {
		t.Fatalf("idle parks = %+v, want none on an unread session", h.idleDowns)
	}
	if !h.found(dlog.RecordQuery{Level: "error", Operation: opOwner, Message: "could not read the workspace's session; its idle park is not armed"}) {
		t.Fatal("the unread session was not recorded at error")
	}
}

// INVARIANT A (owner rule, 2026-11-23): the idle clock is the workspace's
// last real work, which a keep-alive cycle never moves: its restore's start,
// its turn's free edge (which says no work ended) and the reconciles they
// raise leave the park measured from the same instant.
func TestAKeepaliveCycleDoesNotMoveTheParkInstant(t *testing.T) {
	// Arrange: idle five minutes, so the park waits its grace.
	h := newHarness(t, visible()).idleFor(5 * time.Minute)
	h.reconcile("a turn's close was recorded")
	due := h.keeper.idleDue[theWorkspace]
	restored := liveSession(theWorkspace)
	restored.StartedAt = now
	restored.KeepaliveRestoredAt = &now
	h.db.sessions[theWorkspace] = restored

	// Act
	h.reconcile("a session came up")
	h.keeper.apply(context.Background(), edge{ws: theWorkspace, kind: edgeFree, why: "the keep-alive's turn ended"})

	// Assert
	if got := h.keeper.idleDue[theWorkspace]; !got.Equal(due) || !due.Equal(now.Add(-5*time.Minute).Add(testHoldAfterWork)) {
		t.Fatalf("idle park armed at %v after the cycle, want the unmoved %v", got, due)
	}
	if len(h.db.works) != 0 {
		t.Fatalf("work writes = %v, want none for a keep-alive cycle", h.db.works)
	}
}

// A successor reads the instant its predecessor parks from, so a deploy's
// handover and the takeover start it makes cannot change when a session
// parks.
func TestAHandoverDoesNotMoveTheParkInstant(t *testing.T) {
	// Arrange
	h := newHarness(t, visible()).idleFor(5 * time.Minute)
	h.reconcile("the daemon started")
	due := h.keeper.idleDue[theWorkspace]
	adopted := liveSession(theWorkspace)
	adopted.StartedAt = now
	h.db.sessions[theWorkspace] = adopted
	successor, err := New(h.keeper.deps)
	if err != nil {
		t.Fatalf("New: %v", err)
	}

	// Act
	successor.apply(context.Background(), edge{ws: theWorkspace, why: "the daemon started"})

	// Assert
	if got := successor.idleDue[theWorkspace]; !got.Equal(due) {
		t.Fatalf("successor armed the park at %v, want its predecessor's %v", got, due)
	}
}

// INVARIANT B: a backlogged workspace's idle session is owned and parked at its
// grace, whatever owns its stand-down: the lapse, with no lapse armed the
// cold park, or the sweep.
func TestABackloggedWorkspacesIdleSessionIsParked(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(h *harness)
		wantOwner string
	}{
		{name: "its lapse armed", arrange: func(h *harness) { h.keeper.deadlines[theWorkspace] = lapseAt }, wantOwner: ownerLapse},
		{name: "no lapse armed", arrange: func(h *harness) {}, wantOwner: ownerCold},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, backlogged()).idle()
			tt.arrange(h)

			// Act
			h.reconcile("the workspace was backlogged, shown, selected or deselected")

			// Assert
			if got := h.keeper.owners[theWorkspace].owner; got != tt.wantOwner {
				t.Fatalf("owner = %q, want %s", got, tt.wantOwner)
			}
			if parks := len(h.idleDowns) + len(h.coldDowns); parks != 1 {
				t.Fatalf("idle parks %+v, cold parks %+v; want one park of the idle session", h.idleDowns, h.coldDowns)
			}
		})
	}
}

func TestASessionTheSweepOwnsIsParkedAtItsGrace(t *testing.T) {
	// Arrange: idle six hours with a warm cache, so the sweep owns it.
	h := newHarness(t, warm()).workedAgo(6 * time.Hour)

	// Act
	h.reconcile("a session came up")

	// Assert
	if got := h.keeper.owners[theWorkspace].owner; got != ownerSweep {
		t.Fatalf("owner = %q, want %s", got, ownerSweep)
	}
	if len(h.idleDowns) != 1 || !h.idleDowns[0].beat.Equal(now.Add(-6*time.Hour)) {
		t.Fatalf("idle parks = %+v, want one idle since six hours ago", h.idleDowns)
	}
}

// A WITHHELD STAND-DOWN IS ASKED AGAIN WHEN ITS REASON ENDS: a collapse the
// drain withheld because the workspace was shown is settled there, and the
// hide that ends the showing reconciles the keeper, which parks the idle
// session at once.
func TestAWithheldStandDownIsTakenOnceTheWorkspaceIsHiddenAgain(t *testing.T) {
	// Arrange: shown, in view, then backlogged again.
	h := newHarness(t, selectedBacklogged()).idle()
	h.reconcile("the workspace was backlogged, shown, selected or deselected")
	if len(h.idleDowns)+len(h.coldDowns) != 0 {
		t.Fatalf("parks = %+v %+v, want none while in view", h.idleDowns, h.coldDowns)
	}
	rec := h.db.records[theWorkspace]
	rec.Current = false
	h.db.records[theWorkspace] = rec
	h.keeper.deadlines[theWorkspace] = lapseAt

	// Act
	h.reconcile("the workspace was backlogged, shown, selected or deselected")

	// Assert
	if len(h.idleDowns) != 1 || !h.idleDowns[0].beat.Equal(now.Add(-2*time.Hour)) {
		t.Fatalf("idle parks = %+v, want one idle since two hours ago", h.idleDowns)
	}
}

func TestTheKeeperMirrorsTheSessionsStandingIntoTheFactsTable(t *testing.T) {
	tests := []struct {
		name    string
		rec     wsm.Workspace
		arrange func(h *harness)
		want    sessionwhy.Facts
	}{
		{name: "the workspace the user is looking at", rec: knownCold(), arrange: func(h *harness) {
			rec := h.db.records[theWorkspace]
			rec.Current = true
			h.db.records[theWorkspace] = rec
		}, want: sessionwhy.Facts{Owner: sessionwhy.OwnerInView}},
		{name: "a workspace in remote control", rec: knownCold(), arrange: func(h *harness) {
			h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
		}, want: sessionwhy.Facts{Owner: sessionwhy.OwnerRemoteControl}},
		{name: "a cold park waiting out its grace", rec: knownCold(), arrange: func(*harness) {},
			want: sessionwhy.Facts{Owner: sessionwhy.OwnerCold, ParkDue: now.Add(-10 * time.Minute).Add(testHoldAfterWork)}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tt.rec)
			tt.arrange(h)

			// Act
			h.reconcile("a session came up")

			// Assert
			if got := h.why.Facts(theWorkspace); !got.ParkDue.Equal(tt.want.ParkDue) || got.Owner != tt.want.Owner || got.Hold != tt.want.Hold {
				t.Fatalf("facts = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestASessionNoLongerServedIsForgottenInTheFactsTable(t *testing.T) {
	// Arrange
	h := newHarness(t, knownCold())
	h.reconcile("a session came up")
	h.why.SetHold(theWorkspace, sessionwhy.HoldDeferredBusy)
	h.serving = false

	// Act
	h.reconcile("the session went away")

	// Assert
	if got := h.why.Facts(theWorkspace); got != (sessionwhy.Facts{}) {
		t.Fatalf("facts = %+v, want none for a session no shim serves", got)
	}
}

func TestAnIdleParkFollowsTheWorkspacesShimHold(t *testing.T) {
	tests := []struct {
		name       string
		hold       wsm.ShimHold
		wantParked bool
		wantArmed  bool
	}{
		{name: "a hold while its cause stands arms nothing and parks nothing", hold: wsm.ShimHold{Indefinite: true}},
		{name: "a hold that ends later arms the park at its end", hold: wsm.ShimHold{Until: now.Add(time.Minute)}, wantArmed: true},
		{name: "no hold parks the idle session at once", hold: wsm.ShimHold{}, wantParked: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, knownCold())
			h.hold = func(ids.WorkspaceID) wsm.ShimHold { return tt.hold }

			// Act
			h.reconcile("a session came up")

			// Assert
			if parked := len(h.coldDowns) == 1; parked != tt.wantParked {
				t.Fatalf("cold parks = %+v, want parked %v", h.coldDowns, tt.wantParked)
			}
			if due, armed := h.keeper.idleDue[theWorkspace]; armed != tt.wantArmed || (armed && !due.Equal(tt.hold.Until)) {
				t.Fatalf("idle park armed = %v at %v, want %v at %v", armed, due, tt.wantArmed, tt.hold.Until)
			}
		})
	}
}

func TestAShimHoldChangeReconcilesTheWorkspace(t *testing.T) {
	// Arrange: the hold stood while its cause did.
	h := newHarness(t, knownCold())
	h.hold = func(ids.WorkspaceID) wsm.ShimHold { return wsm.ShimHold{Indefinite: true} }
	h.reconcile("a session came up")
	h.hold = func(ids.WorkspaceID) wsm.ShimHold { return wsm.ShimHold{} }

	// Act
	h.keeper.ShimHoldChanged(theWorkspace)
	h.applyQueued()

	// Assert
	if len(h.coldDowns) != 1 {
		t.Fatalf("cold parks = %+v, want one once the hold ended", h.coldDowns)
	}
}

func TestASessionBroughtUpForWorkIsNeverParkedBeforeItsTurnCloses(t *testing.T) {
	tests := []struct {
		name       string
		upAgo      time.Duration
		wantParked bool
	}{
		{name: "brought up for work after its last turn closed, it waits for the next close", upAgo: time.Second},
		{name: "brought up for work before its last turn closed, it follows the ordinary hold", upAgo: 3 * time.Hour, wantParked: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: no roster hold at all, which alone would park it.
			h := newHarness(t, knownCold())
			h.hold = func(ids.WorkspaceID) wsm.ShimHold { return wsm.ShimHold{} }
			s := liveSession(theWorkspace)
			up := now.Add(-tt.upAgo)
			s.WorkBroughtUpAt = &up
			h.db.sessions[theWorkspace] = s

			// Act
			h.reconcile("a session came up")

			// Assert
			if parked := len(h.coldDowns) == 1; parked != tt.wantParked {
				t.Fatalf("cold parks = %+v, want parked %v", h.coldDowns, tt.wantParked)
			}
		})
	}
}

func TestClosingAWorkspaceInRemoteControlStandsNothingDown(t *testing.T) {
	// Arrange: closed now, its cache warm, no resource allocation holding it,
	// and remote control on, as a workspace's mode stands by default.
	rec := warm()
	rec.Finished = true
	rec.Finish = &wsm.Finish{At: now}
	h := newHarness(t, rec)
	h.hold = func(ids.WorkspaceID) wsm.ShimHold { return wsm.ShimHold{} }
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}

	// Act
	h.reconcile("the workspace was closed or reopened")

	// Assert: nothing parked or hibernated, and its one last beat still owed.
	if len(h.idleDowns) != 0 || len(h.coldDowns) != 0 || len(h.visitDowns) != 0 {
		t.Fatalf("idle %+v, cold %+v, visit %+v: want nothing stood down at the close", h.idleDowns, h.coldDowns, h.visitDowns)
	}
	if _, armed := h.keeper.beats[theWorkspace]; !armed {
		t.Fatal("no beat armed: a closed workspace owes its conversation one last keep-alive")
	}
	records := h.ownerRecords()
	if len(records) != 1 || records[0].Context["left_up"] != upRemoteControl {
		t.Fatalf("owner records = %+v, want the session left up for %s", records, upRemoteControl)
	}
}

func TestAClosedWorkspacesSessionIsParkedAtOnceAndOwesOneLastBeat(t *testing.T) {
	// Arrange: closed now, its cache warm from a turn ten minutes ago, and no
	// resource allocation holding it, as the roster says of a closed workspace.
	rec := warm()
	rec.Finished = true
	rec.Finish = &wsm.Finish{At: now}
	h := newHarness(t, rec)
	h.hold = func(ids.WorkspaceID) wsm.ShimHold { return wsm.ShimHold{} }

	// Act
	h.reconcile("the workspace was closed or reopened")

	// Assert: parked now, and its one last beat still owed.
	if len(h.idleDowns) != 1 {
		t.Fatalf("idle parks = %+v, want the closed workspace's session parked at once", h.idleDowns)
	}
	if _, armed := h.keeper.beats[theWorkspace]; !armed {
		t.Fatal("no beat armed: a closed workspace owes its conversation one last keep-alive")
	}
}
