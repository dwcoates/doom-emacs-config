package promptqueue

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/wsm"
)

func TestOnTurnEndedStampsTheTurnsClose(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseFailed)
	// Assert
	if got := h.db.closedTurns["running-turn"]; got != wsm.CloseFailed {
		t.Fatalf("close = %s, want failed", got.String())
	}
}

// TestOnTurnEndedWithNothingHeldIsRecordedAtInfo covers the turn end that
// delivers nothing: it still leaves an INFO record, so a turn end reaching the
// queue is always visible on disk and "the queue was never told" cannot be
// confused with "the queue was told and had nothing to do".
func TestOnTurnEndedWithNothingHeldIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	beforeRecords := len(h.log.Records())
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	for _, record := range h.log.Records()[beforeRecords:] {
		if record.Level == "info" && record.Operation == "daemon.promptqueue.turn_ended" {
			return
		}
	}
	t.Fatalf("records = %+v, want an info daemon.promptqueue.turn_ended", h.log.Records()[beforeRecords:])
}

func TestOnTurnEndedClearsTheInterruptingStatus(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseKilled)
	// Assert
	got := h.footer.interruptions()
	if len(got) == 0 || got[len(got)-1] {
		t.Fatalf("footer = %v, want the interrupting status cleared", got)
	}
}

func TestOnTurnEndedDeliversTheNextHeldPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "t1" {
		t.Fatalf("started = %v, want the held prompt", started)
	}
}

// TestOnTurnEndedDeliversNothingAheadOfAStandingFinish: a finish that is due,
// or that cannot be judged, keeps the held prompt held.
func TestOnTurnEndedDeliversNothingAheadOfAStandingFinish(t *testing.T) {
	tests := []struct {
		name     string
		finishes fakeFinishes
	}{
		{name: "a due finish", finishes: fakeFinishes{due: true}},
		{name: "a finish that cannot be judged", finishes: fakeFinishes{err: errors.New("store down")}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
			*h.finishes = tt.finishes
			// Act
			h.watcher.idle()
			h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
			// Assert
			if started := h.sender.started(); len(started) != 0 {
				t.Fatalf("started = %v, want the held prompt kept", started)
			}
		})
	}
}

func TestOnTurnEndedDeliversTheOldestHoldFirst(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	h.q.deps.Now = func() time.Time { return instant }
	if _, err := h.q.Submit(context.Background(), submission("older", "first")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.deps.Now = func() time.Time { return instant.Add(time.Minute) }
	if _, err := h.q.Submit(context.Background(), submission("newer", "second")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "older" {
		t.Fatalf("started = %v, want the oldest hold first", started)
	}
}

func TestOnTurnEndedLeavesAHoldADaemonConditionStillHolds(t *testing.T) {
	// Arrange: a drain hold is not released by a turn ending.
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if len(h.sender.started()) != 0 {
		t.Fatal("a prompt the drain still holds must not be delivered")
	}
}

func TestOnLeaseChangedStampsANewHoldOnEveryStandingPrompt(t *testing.T) {
	// Arrange: a prompt held for the running turn, then a drain lease arrives.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	// Act
	h.q.OnLeaseChanged(theWorkspace)
	// Assert
	held := h.db.hold("t1")
	if held.Hold == nil || *held.Hold != wsm.HoldShutdown {
		t.Fatalf("hold = %+v, want a shutdown hold", held.Hold)
	}
}

func TestOnLeaseChangedReleasesAHoldTheLeaseNoLongerProjects(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.clearLease()
	// Act
	h.q.OnLeaseChanged(theWorkspace)
	// Assert
	if h.db.hold("t1").Hold != nil {
		t.Fatal("a hold the lease no longer projects must be released")
	}
}

func TestOnLeaseChangedDeliversAReleasedHoldWhenNothingIsRunning(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.clearLease()
	// Act
	h.q.OnLeaseChanged(theWorkspace)
	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "t1" {
		t.Fatalf("started = %v, want the released hold delivered", started)
	}
}

func TestOnLeaseChangedReleasesThePromptHeldBeforeACompactFirst(t *testing.T) {
	// Arrange: a prompt the lease holds, then a /compact behind it.
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "t-compact"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	h.clearLease()
	// Act
	h.q.OnLeaseChanged(theWorkspace)
	// Assert: first in, first out: the prompt, then the cut at its end.
	if started := h.sender.started(); len(started) != 1 || started[0] != "t1" {
		t.Fatalf("started = %v, want the prompt held first delivered first", started)
	}
}
func TestOnLeaseChangedReleasesAHeldActAtTheLeasesEnd(t *testing.T) {
	// Arrange: a model change held behind a holding lease.
	h := newHarness(t)
	h.lease(wsm.HolderRestart, wsm.PolicyHold)
	heldModelChange(t, h, "t-model", "opus")
	h.q.OnLeaseChanged(theWorkspace)
	h.clearLease()

	// Act
	h.q.OnLeaseChanged(theWorkspace)

	// Assert
	if models := h.sender.modelsSet(); len(models) != 1 || models[0] != "opus" {
		t.Fatalf("models = %v, want the held act applied at the lease's release", models)
	}
}

func TestOnLeaseChangedKeepsAHeldActWhileTheLeaseStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.lease(wsm.HolderRestart, wsm.PolicyHold)
	heldModelChange(t, h, "t-model", "opus")

	// Act
	h.q.OnLeaseChanged(theWorkspace)

	// Assert
	if models := h.sender.modelsSet(); len(models) != 0 {
		t.Fatalf("models = %v, want the act kept behind the standing lease", models)
	}
}

// heldModelChange records a held model change, as SubmitSessionAct holds one
// that must wait.
func heldModelChange(t *testing.T, h *harness, turn ids.TurnID, model string) {
	t.Helper()
	sub := heldActSubmission(theWorkspace, Act{Kind: ActSetModel, Value: model, Turn: turn})
	if err := h.db.PutHeldPrompt(context.Background(), wsm.HeldPrompt{
		Workspace: theWorkspace, Turn: sub.Turn, Said: sub.Said, Origin: sub.Origin.String(),
		QueuedAt: instant, Act: sub.Act,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
}

func TestOnLeaseChangedHoldsBackWhileATurnStillRuns(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.clearLease()
	h.watcher.running("running-turn")
	// Act
	h.q.OnLeaseChanged(theWorkspace)
	// Assert
	if len(h.sender.started()) != 0 {
		t.Fatal("a released hold waits for the running turn to end")
	}
}

func TestRestoreHoldsPublishesEveryStandingHoldPerWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.holds.pushes = nil
	// Act
	if err := h.q.RestoreHolds(context.Background()); err != nil {
		t.Fatalf("RestoreHolds: %v", err)
	}
	// Assert
	if len(h.holds.last()) != 1 {
		t.Fatalf("tray = %v, want the restored hold", h.holds.last())
	}
}

func TestRestoreHoldsIsAllOrNothing(t *testing.T) {
	// Arrange: a corrupt row fails the read, and nothing is loaded.
	h := newHarness(t)
	h.db.allHeldErr = errors.New("a held-prompt row does not decode")
	// Act
	err := h.q.RestoreHolds(context.Background())
	// Assert
	if err == nil {
		t.Fatal("a failed restore must be surfaced")
	}
	if h.holds.pushCount() != 0 {
		t.Fatal("nothing may be published when the restore failed")
	}
}

func TestRestoreHoldsClosesTheOrphanedTurnsOfADeadSession(t *testing.T) {
	// Arrange: a turn was in flight and the workspace has no session left.
	h := newHarness(t)
	if err := h.db.PutTurn(context.Background(), wsm.Turn{
		ID: "running-turn", Workspace: theWorkspace, Text: "work", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	h.noSession = true
	// Act
	if err := h.q.RestoreHolds(context.Background()); err != nil {
		t.Fatalf("RestoreHolds: %v", err)
	}
	// Assert
	if len(h.db.orphaned) != 1 || h.db.orphaned[0] != theWorkspace {
		t.Fatalf("orphaned = %v, want the dead session's workspace", h.db.orphaned)
	}
}

func TestRestoreHoldsLeavesALiveSessionsTurnsToTheWatcher(t *testing.T) {
	// Arrange
	h := newHarness(t)
	if err := h.db.PutTurn(context.Background(), wsm.Turn{
		ID: "running-turn", Workspace: theWorkspace, Text: "work", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	// Act
	if err := h.q.RestoreHolds(context.Background()); err != nil {
		t.Fatalf("RestoreHolds: %v", err)
	}
	// Assert
	if len(h.db.orphaned) != 0 {
		t.Fatal("a live session's in-flight turn is the watcher's, not an orphan")
	}
}

func TestNextDeliverablePrefersTheSemanticHead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	if _, err := h.q.Submit(context.Background(), submission("older", "first")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	head := ids.TurnID("older")
	if _, err := h.q.Submit(context.Background(), submission("newer", "second")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	h.q.state(theWorkspace).head = &head
	// Act
	got, ok, _, err := h.q.nextDeliverable(context.Background(), theWorkspace, nil, dlog.NewTestLogger())
	// Assert
	if err != nil || !ok {
		t.Fatalf("nextDeliverable: %v, ok=%v", err, ok)
	}
	if got.Turn != head {
		t.Fatalf("next = %q, want the semantic head", got.Turn)
	}
}

// TestOnTurnsEndedUnobservedClosesEachTurnAsOrphaned covers the adoption's
// reconciliation: each turn ended while no daemon was watching, which is the
// orphaned close.
func TestOnTurnsEndedUnobservedClosesEachTurnAsOrphaned(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	h.q.OnTurnsEndedUnobserved(theWorkspace, []ids.TurnID{"turn-1", "turn-2"})
	// Assert
	for _, turn := range []ids.TurnID{"turn-1", "turn-2"} {
		if got, closed := h.db.closedTurns[turn]; !closed || got != wsm.CloseOrphaned {
			t.Fatalf("%s close = (%s, closed %v), want orphaned", turn, got.String(), closed)
		}
	}
}

// TestOnTurnsEndedUnobservedIsRecordedAtInfo covers the record: an ordinary
// reconciliation, stated per turn at INFO.
func TestOnTurnsEndedUnobservedIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	beforeRecords := len(h.log.Records())
	// Act
	h.q.OnTurnsEndedUnobserved(theWorkspace, []ids.TurnID{"turn-1"})
	// Assert
	for _, record := range h.log.Records()[beforeRecords:] {
		if record.Level == "info" && record.Operation == "daemon.promptqueue.turn_ended" && record.Context["turn"] == "turn-1" {
			return
		}
	}
	t.Fatalf("records = %+v, want an info daemon.promptqueue.turn_ended naming turn-1", h.log.Records()[beforeRecords:])
}

// TestOnTurnsEndedUnobservedDeliversNothing covers what the close is not: no
// turn of these was the session's turn in flight, so nothing held is popped.
func TestOnTurnsEndedUnobservedDeliversNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.watcher.idle()
	// Act
	h.q.OnTurnsEndedUnobserved(theWorkspace, []ids.TurnID{"stale-turn"})
	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v after the reconciliation, want nothing delivered", started)
	}
}

// TestOnTurnsEndedUnobservedRecordsAFailedCloseAndClosesTheRest covers the
// error path: a close that fails is ERROR, and the other turns still close.
func TestOnTurnsEndedUnobservedRecordsAFailedCloseAndClosesTheRest(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.closeTurnErrs = map[ids.TurnID]error{"turn-1": errors.New("the store is down")}
	// Act
	h.q.OnTurnsEndedUnobserved(theWorkspace, []ids.TurnID{"turn-1", "turn-2"})
	// Assert
	failed := false
	for _, record := range h.log.Records() {
		failed = failed || (record.Level == "error" && record.Operation == "daemon.promptqueue.turn_ended" && record.Context["turn"] == "turn-1")
	}
	if !failed {
		t.Fatalf("records = %+v, want an error daemon.promptqueue.turn_ended for the failed close", h.log.Records())
	}
	if got := h.db.closedTurns["turn-2"]; got != wsm.CloseOrphaned {
		t.Fatalf("turn-2 close = %s, want orphaned despite turn-1's failure", got.String())
	}
}

// THE ADOPTED TURN. A turn the vendor started on its own is recorded exactly as
// a delivered turn is, so its end closes through the one door.

// vendorStartedTurn is a turn the vendor started on its own, as the watcher
// hands it over: its origin, and no words.
var vendorStartedTurn = sessionwatcher.AdoptedTurn{
	Turn: "vendor-turn", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED,
}

// TestOnTurnAdoptedRecordsTheTurnsDurableRow covers the row: written open, with
// the vendor-started origin.
func TestOnTurnAdoptedRecordsTheTurnsDurableRow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	got, ok := h.db.turns["vendor-turn"]
	if !ok {
		t.Fatal("no turn row was written for the adopted turn")
	}
	if got.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED.String() || got.Close != nil {
		t.Fatalf("row = %+v, want an open vendor-started row", got)
	}
}

// TestOnTurnAdoptedGivesTheFooterTheTurn covers the footer, whose status the
// roster projects: it takes the adopted turn beside the roster.
func TestOnTurnAdoptedGivesTheFooterTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	turns := h.footer.startedTurns()
	if len(turns) != 1 || turns[0] == nil || turns[0].Act != footer.ActPrompt {
		t.Fatalf("footer turns = %v, want the adopted turn installed", turns)
	}
}

// TestOnTurnAdoptedGivesTheRosterTheTurn covers the roster: the turn fact is the
// daemon's own, so the roster takes it thinking.
func TestOnTurnAdoptedGivesTheRosterTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	turns := h.sidebar.rosterTurns()
	if len(turns) != 1 || turns[0] == nil || turns[0].Act != footer.ActPrompt {
		t.Fatalf("roster turns = %v, want the adopted turn installed", turns)
	}
}

// TestOnTurnAdoptedIsRecordedAtInfo covers the record: the adoption is an
// ordinary event, stated at INFO naming the turn.
func TestOnTurnAdoptedIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	beforeRecords := len(h.log.Records())
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	for _, record := range h.log.Records()[beforeRecords:] {
		if record.Level == "info" && record.Operation == "daemon.promptqueue.turn_adopted" && record.Context["turn"] == "vendor-turn" {
			return
		}
	}
	t.Fatalf("records = %+v, want an info daemon.promptqueue.turn_adopted naming vendor-turn", h.log.Records()[beforeRecords:])
}

// TestOnTurnAdoptedDeliversNothing covers the hold: a prompt held behind the
// running work is never delivered into the adopted turn.
func TestOnTurnAdoptedDeliversNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "vendor-turn", "")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v after the adoption, want nothing delivered", started)
	}
}

// TestOnTurnAdoptedRecordsAFailedRowWriteAtError covers the error path: a row
// that could not be written is loud.
func TestOnTurnAdoptedRecordsAFailedRowWriteAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.putTurnErr = errors.New("the store is down")
	beforeRecords := len(h.log.Records())
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	for _, record := range h.log.Records()[beforeRecords:] {
		if record.Level == "error" && record.Operation == "daemon.promptqueue.turn_adopted" {
			return
		}
	}
	t.Fatalf("records = %+v, want an error daemon.promptqueue.turn_adopted", h.log.Records()[beforeRecords:])
}

// TestOnTurnAdoptedStillGivesTheRosterTheTurnWhenTheRowWriteFails covers what a
// failed write does not undo: the turn is running whether or not its row was
// written.
func TestOnTurnAdoptedStillGivesTheRosterTheTurnWhenTheRowWriteFails(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.putTurnErr = errors.New("the store is down")
	// Act
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	// Assert
	if turns := h.sidebar.rosterTurns(); len(turns) != 1 || turns[0] == nil {
		t.Fatalf("roster turns = %v, want the adopted turn installed", turns)
	}
}

// ANOTHER TURN ALREADY RUNS. A turn end arriving after a vendor-started turn was
// adopted (or another turn delivered) must not treat the session as free.

// TestOnTurnEndedWhileAnotherTurnRunsDeliversNothing covers the pop: nothing
// held is started into the running turn.
func TestOnTurnEndedWhileAnotherTurnRunsDeliversNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "earlier-turn", "the earlier work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.watcher.running("vendor-turn")
	// Act
	h.q.OnTurnEnded(theWorkspace, "earlier-turn", wsm.CloseCompleted)
	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want the held prompt to wait for the running turn", started)
	}
}

// TestOnTurnEndedWhileAnotherTurnRunsLeavesTheRosterAlone covers the roster:
// its thinking is the running turn's, so the earlier turn's end does not close it.
func TestOnTurnEndedWhileAnotherTurnRunsLeavesTheRosterAlone(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "earlier-turn", "the earlier work")
	h.watcher.running("vendor-turn")
	// Act
	h.q.OnTurnEnded(theWorkspace, "earlier-turn", wsm.CloseCompleted)
	// Assert
	if ends := h.sidebar.rosterEnds(); len(ends) != 0 {
		t.Fatalf("roster ends = %v, want none while another turn runs", ends)
	}
}

// TestOnTurnEndedWhileAnotherTurnRunsStillClosesItsRow covers the door: the
// ended turn's row closes all the same.
func TestOnTurnEndedWhileAnotherTurnRunsStillClosesItsRow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "earlier-turn", "the earlier work")
	h.watcher.running("vendor-turn")
	// Act
	h.q.OnTurnEnded(theWorkspace, "earlier-turn", wsm.CloseCompleted)
	// Assert
	if got, closed := h.db.closedTurns["earlier-turn"]; !closed || got != wsm.CloseCompleted {
		t.Fatalf("close = (%s, closed %v), want completed", got.String(), closed)
	}
}

// TestAPromptRacingAVendorStartedTurnStartsTheHeldPromptOnlyAtItsOwnEnd covers
// the race (ruled 2026-09-28): a delivered prompt's turn runs behind a turn
// the vendor started, the vendor turn's end pops nothing into it, and the
// prompt held behind both starts once the racing turn ends on its own terminal.
func TestAPromptRacingAVendorStartedTurnStartsTheHeldPromptOnlyAtItsOwnEnd(t *testing.T) {
	// Arrange: the racing prompt runs, the vendor's turn is adopted, a prompt is held.
	h := newHarness(t)
	running(t, h, "racing-turn", "the racing prompt")
	h.q.OnTurnAdopted(theWorkspace, vendorStartedTurn)
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.q.OnTurnEnded(theWorkspace, "vendor-turn", wsm.CloseCompleted)
	startedAfterVendorEnd := h.sender.started()
	rec, recorded := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opTurnEnded,
		Message: "the turn ended while another turn already runs; what is held waits for that one"})

	// Act: the racing turn ends on its own terminal.
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "racing-turn", wsm.CloseCompleted)

	// Assert
	if len(startedAfterVendorEnd) != 0 {
		t.Fatalf("started after the vendor turn ended = %v, want nothing popped into the racing turn", startedAfterVendorEnd)
	}
	if !recorded || rec.Context["turn_in_flight"] != "racing-turn" {
		t.Fatalf("record = %+v (found %v), want the INFO naming the racing turn in flight", rec, recorded)
	}
	if started := h.sender.started(); !slices.Equal(started, []ids.TurnID{"t1"}) {
		t.Fatalf("started = %v, want the held prompt exactly once, after the racing turn's end", started)
	}
}

// THE TURN'S BANNER: every live turn end raises it, after the door has drawn
// the ending it is composed from.

func TestOnTurnEndedRaisesTheTurnsBanner(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseFailed)
	// Assert
	want := bannerEnd{WS: theWorkspace, Turn: "running-turn", How: wsm.CloseFailed}
	if got := h.banners.raised(); len(got) != 1 || got[0] != want {
		t.Fatalf("banners = %+v, want [%+v]", got, want)
	}
}

func TestOnTurnEndedWhileAnotherTurnRunsStillRaisesItsBanner(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "earlier-turn", "the earlier work")
	h.watcher.running("vendor-turn")
	// Act
	h.q.OnTurnEnded(theWorkspace, "earlier-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 1 || got[0].Turn != "earlier-turn" {
		t.Fatalf("banners = %+v, want the earlier turn's", got)
	}
}

func TestOnTurnEndedForAnUnresolvableWorkspaceStillRaisesItsBanner(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	h.q.OnTurnEnded("nowhere", "lost-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 1 || got[0].Turn != "lost-turn" {
		t.Fatalf("banners = %+v, want the turn's banner", got)
	}
}

// runningFrom stands a turn of origin running in the workspace.
func runningFrom(t *testing.T, h *harness, turn string, origin conversationv1.PromptOrigin) {
	t.Helper()
	if err := h.db.PutTurn(context.Background(), wsm.Turn{
		ID: idsTurn(turn), Workspace: theWorkspace, Text: "the work", Origin: origin.String(), StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	h.watcher.running(idsTurn(turn))
}

func TestOnTurnEndedRaisesNoBannerForAMergesOwnTurn(t *testing.T) {
	cases := []conversationv1.PromptOrigin{
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR,
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR,
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION,
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_AFTER_ACTION,
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_HANDBACK,
	}
	for _, origin := range cases {
		t.Run(origin.String(), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			runningFrom(t, h, "merge-turn", origin)
			h.watcher.idle()
			// Act
			h.q.OnTurnEnded(theWorkspace, "merge-turn", wsm.CloseCompleted)
			// Assert
			if got := h.banners.raised(); len(got) != 0 {
				t.Fatalf("banners = %+v, want none for a merge's own turn", got)
			}
			if got, closed := h.db.closedTurns["merge-turn"]; !closed || got != wsm.CloseCompleted {
				t.Fatalf("close = (%s, closed %v), want the merge's turn closed all the same", got.String(), closed)
			}
			for _, r := range h.log.Records() {
				if r.Level == "info" && r.Operation == opTurnEnded && r.Message == "a merge's own turn ended; no desktop banner" &&
					r.Context["turn"] == "merge-turn" && r.Context["origin"] == origin.String() {
					return
				}
			}
			t.Fatalf("the withheld banner was not recorded with its turn and origin: %v", h.log.Records())
		})
	}
}

func TestOnTurnEndedRaisesTheBannerForADisplacedTurnResumedAfterAMerge(t *testing.T) {
	// Arrange
	h := newHarness(t)
	runningFrom(t, h, "resumed-turn", conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_DISPLACED_TURN_RESUME)
	h.watcher.idle()
	// Act
	h.q.OnTurnEnded(theWorkspace, "resumed-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 1 || got[0].Turn != "resumed-turn" {
		t.Fatalf("banners = %+v, want the resumed turn's", got)
	}
}

func TestOnTurnEndedRaisesTheBannerForATurnTheWorkspaceNeverRecorded(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.watcher.running("unrecorded-turn")
	h.watcher.idle()
	// Act
	h.q.OnTurnEnded(theWorkspace, "unrecorded-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 1 || got[0].Turn != "unrecorded-turn" {
		t.Fatalf("banners = %+v, want the unrecorded turn's", got)
	}
}

func TestOnTurnEndedRaisesNoBannerWhenTheTurnCannotBeRead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.watcher.idle()
	h.db.turnErr = errors.New("the store is gone")
	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 0 {
		t.Fatalf("banners = %+v, want none for an unreadable turn", got)
	}
	if got, closed := h.db.closedTurns["running-turn"]; !closed || got != wsm.CloseCompleted {
		t.Fatalf("close = (%s, closed %v), want the turn closed all the same", got.String(), closed)
	}
	for _, r := range h.log.Records() {
		if r.Level == "error" && r.Operation == opTurnEnded && r.Message == "could not read the turn's origin; no desktop banner" &&
			r.Context["turn"] == "running-turn" && r.Context["cause"] == "the store is gone" {
			return
		}
	}
	t.Fatalf("the unreadable turn was not recorded at error with its cause: %v", h.log.Records())
}

func TestOnTurnEndedRaisesTheBannerAfterTheDoorClosedTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	closedFirst := false
	h.banners.onEnded = func() { _, closedFirst = h.db.closedTurns["running-turn"] }
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if !closedFirst {
		t.Fatal("the banner was raised before the door closed the turn")
	}
}

// THE FOOTER TAKES THE CLOSE THE ROSTER TAKES (owner ruling, 2026-10-06): a
// failed turn's fault is raised from it on both, so both are told every close.
func TestOnTurnEndedTellsTheFooterTheTurnsClose(t *testing.T) {
	cases := []struct {
		name string
		how  wsm.TurnClose
		want wsm.TurnClose
	}{
		{name: "a completion", how: wsm.CloseCompleted, want: wsm.CloseCompleted},
		{name: "a failure", how: wsm.CloseFailed, want: wsm.CloseFailed},
		// A shim's death cut the turn: it reads interrupted (resumeShimCrash).
		{name: "the agent process dying", how: wsm.CloseAgentDied, want: wsm.CloseKilled},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			h.watcher.idle()

			// Act
			h.q.OnTurnEnded(theWorkspace, "running-turn", tc.how)

			// Assert
			if got := h.footer.turnEnds(); len(got) != 1 || got[0] != tc.want {
				t.Fatalf("footer closes = %v, want exactly [%s]", got, tc.want)
			}
		})
	}
}

func TestOnTurnEndedForAShimDeath(t *testing.T) {
	tests := []struct {
		name      string
		origin    conversationv1.PromptOrigin
		wantClose wsm.TurnClose
		wantOwed  bool
	}{
		{name: "an ordinary turn ends interrupted and is owed its resumption",
			origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_WEBAPP_USER_SENT, wantClose: wsm.CloseKilled, wantOwed: true},
		{name: "a resumption that dies is not resumed again",
			origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_RESUME_AFTER_RESTART, wantClose: wsm.CloseAgentDied, wantOwed: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			h.db.mu.Lock()
			h.db.turns["running-turn"].Origin = tc.origin.String()
			h.db.mu.Unlock()
			h.watcher.idle()

			// Act
			h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseAgentDied)

			// Assert
			if got := h.db.closedTurns["running-turn"]; got != tc.wantClose {
				t.Fatalf("durable close = %s, want %s", got, tc.wantClose)
			}
			if got := h.db.owed[theWorkspace]["running-turn"]; got != tc.wantOwed {
				t.Fatalf("owed = %v, want %v", got, tc.wantOwed)
			}
		})
	}
}

// orphanRecordLevel answers the level of the boot's orphan-close record.
func orphanRecordLevel(t *testing.T, h *harness) string {
	t.Helper()
	for _, r := range h.log.Records() {
		if r.Operation == opRestore && strings.HasPrefix(r.Message, "closed the in-flight turns") {
			return r.Level
		}
	}
	t.Fatal("the boot wrote no orphan-close record")
	return ""
}

func TestRestoreHoldsRecordsAnOrphanTheStandDownOwedAtInfo(t *testing.T) {
	// Arrange: the stand-down cut the turn before its terminal could arrive.
	h := newHarness(t)
	if err := h.db.PutTurn(context.Background(), wsm.Turn{
		ID: "running-turn", Workspace: theWorkspace, Text: "work", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	if err := h.db.OweResumption(context.Background(), theWorkspace, "running-turn", instant); err != nil {
		t.Fatalf("OweResumption: %v", err)
	}
	h.noSession = true

	// Act
	if err := h.q.RestoreHolds(context.Background()); err != nil {
		t.Fatalf("RestoreHolds: %v", err)
	}

	// Assert
	if level := orphanRecordLevel(t, h); level != "info" {
		t.Fatalf("orphan-close level = %q, want info for an ordered cut", level)
	}
}

func TestRestoreHoldsRecordsAnOrphanNobodyOwesAtWarn(t *testing.T) {
	// Arrange: a turn whose submission was never accepted is owed nothing.
	h := newHarness(t)
	if err := h.db.PutTurn(context.Background(), wsm.Turn{
		ID: "running-turn", Workspace: theWorkspace, Text: "work", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	h.db.unaccepted = map[ids.TurnID]bool{"running-turn": true}
	h.noSession = true

	// Act
	if err := h.q.RestoreHolds(context.Background()); err != nil {
		t.Fatalf("RestoreHolds: %v", err)
	}

	// Assert
	if level := orphanRecordLevel(t, h); level != "warn" {
		t.Fatalf("orphan-close level = %q, want warn for a turn nobody owes", level)
	}
}

func TestOnTurnEndedRaisesNoBannerForATurnADaemonNoticeCaused(t *testing.T) {
	cases := []struct {
		origin conversationv1.PromptOrigin
		banner bool
	}{
		{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_NOTICE},
		{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE},
		{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_SUBSECTION_PLACEMENT},
		{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_COMPACT},
		{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_OWNER_NOTICE, banner: true},
		{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, banner: true},
	}
	for _, tt := range cases {
		t.Run(tt.origin.String(), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			runningFrom(t, h, "notice-turn", tt.origin)
			h.watcher.idle()

			// Act
			h.q.OnTurnEnded(theWorkspace, "notice-turn", wsm.CloseCompleted)

			// Assert
			if got := len(h.banners.raised()) > 0; got != tt.banner {
				t.Fatalf("banner raised = %v, want %v", got, tt.banner)
			}
			_, recorded := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opTurnEnded,
				Message: "a turn a daemon notice or an agent's compaction caused ended; no desktop banner"})
			if recorded == tt.banner {
				t.Errorf("withheld-banner record = %v, want %v: %+v", recorded, !tt.banner, h.log.Records())
			}
		})
	}
}

func TestOnTurnEndedRaisesNoBannerForTheTurnThatAskedForAMerge(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "asking-turn", "the work that ends by merging")
	h.leases.requesting = map[ids.WorkspaceID]ids.TurnID{theWorkspace: "asking-turn"}
	h.watcher.idle()
	// Act
	h.q.OnTurnEnded(theWorkspace, "asking-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 0 {
		t.Fatalf("banners = %+v, want none for the turn that asked for a merge", got)
	}
	if got, closed := h.db.closedTurns["asking-turn"]; !closed || got != wsm.CloseCompleted {
		t.Fatalf("close = (%s, closed %v), want the turn closed all the same", got.String(), closed)
	}
	for _, r := range h.log.Records() {
		if r.Level == "info" && r.Operation == opTurnEnded && r.Context["turn"] == "asking-turn" &&
			strings.Contains(r.Message, "asked for a merge") {
			return
		}
	}
	t.Fatalf("the withheld banner was not recorded: %v", h.log.Records())
}

func TestOnTurnEndedStillRaisesItsBannerWhenAnotherTurnAskedForAMerge(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "plain-turn", "unrelated work")
	h.leases.requesting = map[ids.WorkspaceID]ids.TurnID{theWorkspace: "asking-turn"}
	h.watcher.idle()
	// Act
	h.q.OnTurnEnded(theWorkspace, "plain-turn", wsm.CloseCompleted)
	// Assert
	if got := h.banners.raised(); len(got) != 1 || got[0].Turn != "plain-turn" {
		t.Fatalf("banners = %+v, want the plain turn's", got)
	}
}

// TestOnTurnAdoptedRecordsARemoteControlTurnAsSaid covers a turn a claude.ai
// prompt started: its row carries the remote-control origin and the words.
func TestOnTurnAdoptedRecordsARemoteControlTurnAsSaid(t *testing.T) {
	// Arrange
	h := newHarness(t)
	adopted := sessionwatcher.AdoptedTurn{
		Turn: "remote-turn", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_REMOTE_CONTROL,
		Said: &conversationv1.UserSaid{Content: &conversationv1.UserContent{Blocks: []*conversationv1.UserContentBlock{{
			Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: "fix the build"}},
		}}}},
	}

	// Act
	h.q.OnTurnAdopted(theWorkspace, adopted)

	// Assert
	got, ok := h.db.turns["remote-turn"]
	if !ok || got.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_REMOTE_CONTROL.String() || got.Text != "fix the build" {
		t.Fatalf("row = %+v (written %v), want the remote-control origin and its words", got, ok)
	}
}

func TestAdoptedOrigin(t *testing.T) {
	tests := []struct {
		name   string
		origin conversationv1.PromptOrigin
		want   conversationv1.PromptOrigin
	}{
		{"a vendor-started turn keeps its origin", conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED, conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED},
		{"a remote-control turn keeps its origin", conversationv1.PromptOrigin_PROMPT_ORIGIN_REMOTE_CONTROL, conversationv1.PromptOrigin_PROMPT_ORIGIN_REMOTE_CONTROL},
		{"an origin no adoption names reads as vendor-started", conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := adoptedOrigin(tt.origin)

			// Assert
			if got != tt.want {
				t.Fatalf("adoptedOrigin(%s) = %s, want %s", tt.origin, got, tt.want)
			}
		})
	}
}

// heldBehind stores a standing prompt of theWorkspace whose verdict judged
// JUDGED, as one held behind a context cut is stored.
func heldBehind(h *harness, turn, judged ids.TurnID) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	h.db.held[turn] = &wsm.HeldPrompt{Turn: turn, Workspace: theWorkspace, Classification: &wsm.Classification{
		Arm: wsm.ArmUninterruptibleTurn, Command: conversationv1.SessionCommand_SESSION_COMMAND_COMPACT, Turn: judged,
	}}
}

func TestAnEndedTurnRetiresTheVerdictsJudgedAgainstIt(t *testing.T) {
	cases := []struct {
		name     string
		judged   ids.TurnID
		wantKept bool
	}{
		{name: "a verdict judged against the ended cut is retired", judged: "cut-1", wantKept: false},
		{name: "a verdict judged against another turn is kept", judged: "cut-2", wantKept: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			heldBehind(h, "t1", tc.judged)

			// Act
			h.q.retireVerdictsAgainst(context.Background(), theWorkspace, "cut-1", h.q.deps.Log.Global())

			// Assert
			h.db.mu.Lock()
			kept := h.db.held["t1"].Classification != nil
			h.db.mu.Unlock()
			if kept != tc.wantKept {
				t.Fatalf("verdict kept = %v, want %v", kept, tc.wantKept)
			}
		})
	}
}

func TestARetiredVerdictRepublishesTheTray(t *testing.T) {
	// Arrange
	h := newHarness(t)
	heldBehind(h, "t1", "cut-1")
	before := h.holds.pushCount()

	// Act
	h.q.retireVerdictsAgainst(context.Background(), theWorkspace, "cut-1", h.q.deps.Log.Global())

	// Assert
	if h.holds.pushCount() == before {
		t.Fatal("the tray was not republished after the verdict was retired")
	}
}

func TestAVerdictThatCannotBeRetiredIsLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	heldBehind(h, "t1", "cut-1")
	h.db.retireErr = errors.New("disk full")

	// Act
	h.q.retireVerdictsAgainst(context.Background(), theWorkspace, "cut-1", h.q.deps.Log.Global())

	// Assert
	if !logged(h.log.Records(), "error", opTurnEnded, "could not retire the verdicts judged against the ended turn; the prompts held behind it still read as waiting for it") {
		t.Fatalf("records = %v, want the failure at error", h.log.Records())
	}
}

// heldMergeBriefUnderLease holds the merge's own brief behind a running turn,
// under the merge's lease, and leaves the workspace idle with no edge left to
// deliver it.
func heldMergeBriefUnderLease(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	heldMergeBrief(t, h, "t-brief")
	h.lease(wsm.HolderMerge, wsm.PolicyHold)
}

func TestDeliverHeldDeliversTheMergesHeldBriefOnAnIdleWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	heldMergeBriefUnderLease(t, h)
	h.watcher.idle()

	// Act
	err := h.q.DeliverHeld(context.Background(), theWorkspace)

	// Assert
	if err != nil {
		t.Fatalf("DeliverHeld: %v", err)
	}
	if started := h.sender.started(); !slices.Equal(started, []ids.TurnID{"t-brief"}) {
		t.Fatalf("started = %v, want the merge's brief", started)
	}
}

func TestDeliverHeldWithATurnRunningLeavesItToThatTurnsEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	heldMergeBriefUnderLease(t, h)

	// Act
	err := h.q.DeliverHeld(context.Background(), theWorkspace)

	// Assert
	if err != nil {
		t.Fatalf("DeliverHeld: %v", err)
	}
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing beside the running turn", started)
	}
	if !logged(h.log.Records(), "info", opTurnEnded, "asked to deliver what is held, with a turn running; its end delivers it") {
		t.Fatalf("records = %+v, want the deferral recorded", h.log.Records())
	}
}

// A HANDOVER'S SUCCESSOR DRAINS ITS INTAKE UNDER THE MERGE'S LEASE: the
// merge's brief another holder held is un-stamped there, and is delivered,
// since the merge resumed on the successor waits for that brief's turn and
// nothing else would pop it. Anyone else's prompt waits for the merge.
func TestOnLeaseChangedUnderAMergeLeaseDeliversOnlyTheMergesOwnEntry(t *testing.T) {
	tests := []struct {
		name        string
		origin      conversationv1.PromptOrigin
		wantStarted []ids.TurnID
		wantHold    *wsm.HoldKind
	}{
		{
			name:        "the merge's own brief",
			origin:      conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR,
			wantStarted: []ids.TurnID{"t1"},
		},
		{
			name:     "the user's prompt",
			origin:   conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
			wantHold: kindPtr(wsm.HoldMerge),
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: a prompt another holder's lease held, then the merge's
			// lease is what stands.
			h := newHarness(t)
			h.lease(wsm.HolderRestart, wsm.PolicyHold)
			sub := submission("t1", "repair the tests")
			sub.Origin = tc.origin
			if _, err := h.q.Submit(context.Background(), sub); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			h.lease(wsm.HolderMerge, wsm.PolicyHold)

			// Act
			h.q.OnLeaseChanged(theWorkspace)

			// Assert
			if started := h.sender.started(); !slices.Equal(started, tc.wantStarted) {
				t.Fatalf("started = %v, want %v", started, tc.wantStarted)
			}
			if got := h.db.hold("t1").Hold; (got == nil) != (tc.wantHold == nil) || (got != nil && *got != *tc.wantHold) {
				t.Fatalf("hold = %v, want %v", got, tc.wantHold)
			}
		})
	}
}

// sessionlessHoldWhoseLeaseEnds arranges a hold that outlived a session: a
// prompt held behind a running turn, the session then gone with its lease.
func sessionlessHoldWhoseLeaseEnds(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	h.noSession = true
	return h
}

func TestALeaseEndingOnAnOpenWorkspaceWithNoSessionRevivesItForItsHolds(t *testing.T) {
	// Arrange
	h := sessionlessHoldWhoseLeaseEnds(t)

	// Act
	h.q.OnLeaseChanged(theWorkspace)
	h.waitRevivals()

	// Assert
	if len(h.reviveCauses) != 1 {
		t.Fatalf("revival causes = %v, want one revival for the hold that outlived the session", h.reviveCauses)
	}
}

func TestALeaseEndingOnAClosedWorkspaceRevivesNothing(t *testing.T) {
	// Arrange: the workspace was killed, which closes it, as its lease drops.
	h := sessionlessHoldWhoseLeaseEnds(t)
	closed := h.db.workspaces[theWorkspace]
	closed.Finished = true
	h.db.workspaces[theWorkspace] = closed

	// Act
	h.q.OnLeaseChanged(theWorkspace)
	h.waitRevivals()

	// Assert
	if len(h.reviveCauses) != 0 {
		t.Fatalf("revival causes = %v, want none: a closed workspace's holds wait for it to be opened", h.reviveCauses)
	}
	if held := h.db.hold("t1"); held.Turn != "t1" || held.Tombstone != nil {
		t.Fatalf("held prompt = %+v, want it standing: it waits for the workspace to be opened again", held)
	}
	var recorded bool
	for _, r := range h.log.Records() {
		if r.Operation == opLeaseChange && r.Level == "info" && strings.Contains(r.Message, "closed workspace") {
			recorded = true
		}
	}
	if !recorded {
		t.Fatal("no record said the lease ended on a closed workspace and no revival started")
	}
}

func TestALeaseEndingWhoseWorkspaceReadFailsRevivesNothingAndRecordsTheError(t *testing.T) {
	// Arrange: the registry read that decides the revival fails after the
	// logger resolved.
	h := sessionlessHoldWhoseLeaseEnds(t)
	h.db.workspaceErrAfter = h.db.workspaceReads + 1
	h.db.workspaceErrLate = errors.New("the registry read failed")

	// Act
	h.q.OnLeaseChanged(theWorkspace)
	h.waitRevivals()

	// Assert
	if len(h.reviveCauses) != 0 {
		t.Fatalf("revival causes = %v, want none when the workspace cannot be read", h.reviveCauses)
	}
	var recorded bool
	for _, r := range h.log.Records() {
		if r.Operation == opLeaseChange && r.Level == "error" && r.Context["cause"] != nil {
			recorded = true
		}
	}
	if !recorded {
		t.Fatal("no ERROR record carried the failed workspace read")
	}
}
