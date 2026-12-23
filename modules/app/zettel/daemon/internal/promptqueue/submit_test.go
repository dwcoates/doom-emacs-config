package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"reflect"
	"slices"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/bringup"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptorigin"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
)

func TestQueueStateTransitionsRecordTheirBeforeAndAfter(t *testing.T) {
	tests := []struct {
		name   string
		state  string
		before any
		after  any
		act    func(*harness, dlog.Logger) func()
	}{
		{
			name: "a bring-up enters flight", state: "bring_ups", before: 0, after: 1,
			act: func(h *harness, log dlog.Logger) func() {
				h.q.noteBringUp("ws-1", 1, log)
				return func() { h.q.noteBringUp("ws-1", -1, log) }
			},
		},
		{
			name: "a bring-up leaves flight", state: "bring_ups", before: 1, after: 0,
			act: func(h *harness, log dlog.Logger) func() {
				h.q.state("ws-1").bringUps = 1
				h.q.noteBringUp("ws-1", -1, log)
				return func() {}
			},
		},
		{
			name: "a background revival starts", state: "reviving", before: false, after: true,
			act: func(h *harness, log dlog.Logger) func() {
				entered := make(chan struct{})
				release := make(chan struct{})
				h.noSession = true
				h.reviveHook = func() {
					close(entered)
					<-release
					h.noSession = false
				}
				h.q.reviveInBackground(context.Background(), "ws-1", revivalLoad, log)
				<-entered
				return func() { close(release); h.waitRevivals() }
			},
		},
		{
			name: "a background revival finishes", state: "reviving", before: true, after: false,
			act: func(h *harness, log dlog.Logger) func() {
				h.noSession = true
				h.reviveHook = func() { h.noSession = false }
				h.q.reviveInBackground(context.Background(), "ws-1", revivalLoad, log)
				h.waitRevivals()
				return func() {}
			},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			log, err := h.q.logger(context.Background(), "ws-1")
			if err != nil {
				t.Fatalf("logger: %v", err)
			}
			beforeRecords := len(h.log.Records())

			// Act.
			cleanup := tt.act(h, log)
			defer cleanup()

			// Assert.
			for _, record := range h.log.Records()[beforeRecords:] {
				if record.Level == "debug" && record.Operation == "daemon.promptqueue.state_transition" &&
					record.Context["state"] == tt.state && reflect.DeepEqual(record.Context["before"], tt.before) &&
					reflect.DeepEqual(record.Context["after"], tt.after) {
					return
				}
			}
			t.Fatalf("records = %+v, want %s before=%v after=%v", h.log.Records()[beforeRecords:], tt.state, tt.before, tt.after)
		})
	}
}

func TestSubmitRefusesAnUnspecifiedOrigin(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sub := submission("t1", "hello")
	sub.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED
	// Act
	_, err := h.q.Submit(context.Background(), sub)
	// Assert
	if err == nil {
		t.Fatal("a submission with no origin must be refused")
	}
	if len(h.sender.started()) != 0 {
		t.Fatal("nothing may reach the shim before the origin is checked")
	}
}

func TestSubmitRefusesUnderTheMergeLease(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.lease(wsm.HolderMerge, wsm.PolicyRefuse)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if !errors.Is(err, ErrMerging) {
		t.Fatalf("err = %v, want ErrMerging", err)
	}
	if got.RefusedArm != ArmMerging {
		t.Fatalf("arm = %q, want %q", got.RefusedArm, ArmMerging)
	}
}

func TestSubmitRefusesUnderARetiredParkedMergeLease(t *testing.T) {
	// Arrange: a lease row an older build wrote parked.
	h := newHarness(t)
	h.lease(wsm.HolderMerge, wsm.PolicyParked)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if !errors.Is(err, ErrMerging) || got.RefusedArm != ArmMerging {
		t.Fatalf("Submit = (%+v, %v), want the merging refusal", got, err)
	}
	if len(h.sender.started()) != 0 {
		t.Fatal("a submission under a retired parked lease reached the shim")
	}
}

func TestSubmitHoldsUnderTheDrainLease(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if !got.Parked() || got.Held == nil || *got.Held != wsm.HoldShutdown {
		t.Fatalf("disposition = %+v, want a shutdown hold", got)
	}
}

func TestSubmitStampsTheDrainsScheduleOnTheDurableShutdownHold(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	want := drain.ScheduleID(*h.db.schedule)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "fix the flaky test")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	held, ok := h.db.held["t1"]
	if !ok || held.Hold == nil || *held.Hold != wsm.HoldShutdown {
		t.Fatalf("held row = %+v (found %v), want it held under the shutdown hold", held, ok)
	}
	if want == "" || held.ScheduleID != want {
		t.Fatalf("schedule id = %q, want the drain's own %q", held.ScheduleID, want)
	}
}

func TestSubmitNotesEveryDrainRefusedSubmission(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if h.drain.count() != 1 {
		t.Fatalf("drain refusals noted = %d, want 1", h.drain.count())
	}
}

func TestSubmitRefusesADrainLeaseWithNoScheduleInForce(t *testing.T) {
	// Arrange: a drain lease stands but nothing is scheduled — the hold has no
	// schedule to wait on, and the queue never invents one.
	h := newHarness(t)
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err == nil {
		t.Fatal("a shutdown hold with no schedule in force must be surfaced")
	}
}

func TestSubmitHoldsUnderARestartLeaseAsABuildRefresh(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.lease(wsm.HolderRestart, wsm.PolicyHold)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldBuildRefresh {
		t.Fatalf("disposition = %+v, want a build-refresh hold", got)
	}
}

func TestSubmitRefusesAWorkspaceWithNoSessionAndNoRevivalWired(t *testing.T) {
	// Arrange
	h := newHarnessWithoutRevival(t)
	h.noSession = true
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	var cause *NoSessionError
	if !errors.As(err, &cause) || cause.Cause != causeNoRevival {
		t.Fatalf("err = %v, want ErrNoSession stating %q", err, causeNoRevival)
	}
	if rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Operation: opSubmit, Message: "the workspace has no session to submit to"}); !ok || rec.Context["cause"] != causeNoRevival {
		t.Fatalf("records = %+v, want the refusal recorded with its cause", h.log.Records())
	}
}

func TestNoSessionErrorMatchesErrNoSessionAndStatesItsCause(t *testing.T) {
	// Arrange
	err := noSession(causeNoWatcher)

	// Act
	matches, text := errors.Is(err, ErrNoSession), err.Error()

	// Assert
	if !matches || text != ErrNoSession.Error()+": "+causeNoWatcher {
		t.Fatalf("errors.Is = %v, Error = %q; want a match stating the cause", matches, text)
	}
}

func TestSubmitDeliversWhenNothingIsRunning(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if !got.Delivered {
		t.Fatalf("disposition = %+v, want delivered", got)
	}
	if started := h.sender.started(); len(started) != 1 || started[0] != "t1" {
		t.Fatalf("started = %v, want the minted turn", started)
	}
}

func TestSubmitHoldsWhenATurnIsRunning(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.watcher.running("running-turn")
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "a follow-up"))
	h.q.waitForClassifications()
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if !got.Parked() {
		t.Fatalf("disposition = %+v, want a hold", got)
	}
	if len(h.sender.started()) != 0 {
		t.Fatal("a held prompt never reaches the shim")
	}
}

func TestSubmitAnswersAHoldWithTheClassifyingVerdict(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.watcher.running("running-turn")
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "a follow-up"))
	h.q.waitForClassifications()
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if got.Classification == nil || got.Classification.Arm != wsm.ArmClassifying {
		t.Fatalf("disposition = %+v, want the classifying verdict", got)
	}
}

func TestSubmitMirrorsAHeldPromptToTheTrayOnly(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.watcher.running("running-turn")
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "a follow-up")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	// Assert
	if len(h.feed.mirrored()) != 0 {
		t.Fatal("a held prompt earns no feed row")
	}
	if len(h.holds.last()) != 1 {
		t.Fatalf("tray = %v, want the held prompt", h.holds.last())
	}
}

func TestSubmitRefusesALeasePolicyItDoesNotKnow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.lease(wsm.HolderMerge, wsm.LeasePolicy(99))
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err == nil {
		t.Fatal("an unknown lease policy must be surfaced rather than defaulted")
	}
}

// TestTurnsOnALiveSessionBringNothingUp pins that a workspace's opening is its
// one bring-up: a turn on the live session reaches the shim it already has,
// and the queue's one path to a bring-up (Deps.Revive) is never taken.
func TestTurnsOnALiveSessionBringNothingUp(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act: two turns, each run to its end.
	for _, turn := range []ids.TurnID{"t1", "t2"} {
		if _, err := h.q.Submit(context.Background(), submission(turn, "say something")); err != nil {
			t.Fatalf("Submit(%s): %v", turn, err)
		}
		h.watcher.idle()
		h.q.OnTurnEnded(theWorkspace, turn, wsm.CloseCompleted)
	}
	h.waitRevivals()

	// Assert
	if started := h.sender.started(); !slices.Equal(started, []ids.TurnID{"t1", "t2"}) {
		t.Fatalf("started = %v, want both turns on the live session", started)
	}
	if h.revivals != 0 {
		t.Fatalf("revivals = %d, want no bring-up for a turn on a live session", h.revivals)
	}
}

// TestSubmitRevivesAParkedWorkspaceRatherThanRefusingIt pins the hibernation
// revival: a session hibernated by the idle sweep is idle, not dead, and the
// prompt is what brings it back.
func TestSubmitRevivesAParkedWorkspaceRatherThanRefusingIt(t *testing.T) {
	// Arrange: no session, and the revival makes one.
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() { h.noSession = false }

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "wake up"))

	// Assert: the rpc answers AT ONCE under the revival-pending hold -- the
	// bring-up gates on the shim's diagnostics and is never awaited inside the
	// request -- and the revival then delivers the prompt.
	if err != nil {
		t.Fatalf("Submit onto a parked workspace = %v, want it held pending the revival", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("disposition = %+v, want the revival-pending hold", got)
	}
	h.waitRevivals()
	if h.revivals != 1 {
		t.Fatalf("revivals = %d, want exactly one", h.revivals)
	}
	if len(h.sender.started()) != 1 {
		t.Fatalf("started turns = %d, want the revived prompt delivered", len(h.sender.started()))
	}
}

// TestRevivingReportsTheRevivalAcrossItsBringUp pins that the idle sweep's
// revival answer is raised while the revival's bring-up runs.
func TestRevivingReportsTheRevivalAcrossItsBringUp(t *testing.T) {
	// Arrange: a bring-up the test holds open.
	h := newHarness(t)
	h.noSession = true
	entered := make(chan struct{})
	release := make(chan struct{})
	h.reviveHook = func() { close(entered); <-release }
	t.Cleanup(func() { close(release); h.waitRevivals() })
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	<-entered

	// Act
	got := h.q.Reviving(theWorkspace)

	// Assert
	if !got {
		t.Fatal("Reviving = false during the bring-up, want true")
	}
}

// TestRevivingReportsTheRevivalUntilItsPromptIsDelivered pins that the answer
// stays raised while the revived prompt is being handed to the new shim: the
// session's record still reads idle there, and only the turn the delivery
// starts claims it.
func TestRevivingReportsTheRevivalUntilItsPromptIsDelivered(t *testing.T) {
	// Arrange: the revival makes a session, and the delivery observes the flag.
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() { h.noSession = false }
	var duringDelivery bool
	h.sender.startHook = func() { duringDelivery = h.q.Reviving(theWorkspace) }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.waitRevivals()

	// Assert
	if !duringDelivery {
		t.Fatal("Reviving = false while the revived prompt was delivered, want true")
	}
}

// TestRevivingIsLoweredOnceTheRevivalHasDelivered pins that a finished revival
// no longer defers the sweep.
func TestRevivingIsLoweredOnceTheRevivalHasDelivered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() { h.noSession = false }
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.waitRevivals()

	// Act
	got := h.q.Reviving(theWorkspace)

	// Assert
	if got {
		t.Fatal("Reviving = true after the revival delivered, want false")
	}
}

// TestSubmitAnswersARevivalAtOnceRatherThanAwaitingTheBringUp is the rpc-shape
// half: the minted turn comes back before the revival has run at all.
func TestSubmitAnswersARevivalAtOnceRatherThanAwaitingTheBringUp(t *testing.T) {
	// Arrange: a bring-up that never finishes while the test looks at the
	// answer, exactly as a shim withholding its diagnostics does.
	h := newHarness(t)
	h.noSession = true
	release := make(chan struct{})
	h.reviveHook = func() { <-release }
	t.Cleanup(func() { close(release); h.waitRevivals() })

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "wake up"))

	// Assert
	if err != nil {
		t.Fatalf("Submit during a bring-up = %v, want an answer", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("disposition = %+v, want the revival-pending hold", got)
	}
}

// TestARevivalPendingHoldRaisesTheRostersTurnAtAcceptance pins that the roster
// takes the accepted turn when the rpc mints it, not when the revival delivers
// it: between the shim's SessionStarted and the hold's release the roster
// otherwise reads a live idle session and paints `ready` over a workspace whose
// prompt the daemon has already taken.
func TestARevivalPendingHoldRaisesTheRostersTurnAtAcceptance(t *testing.T) {
	// Arrange: a bring-up that has not finished while the test looks.
	h := newHarness(t)
	h.noSession = true
	release := make(chan struct{})
	h.reviveHook = func() { <-release }
	t.Cleanup(func() { close(release); h.waitRevivals() })

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit during a bring-up = %v, want an answer", err)
	}

	// Assert: the roster holds a prompt turn before any delivery happened.
	turns := h.sidebar.rosterTurns()
	if len(turns) != 1 || turns[0] == nil {
		t.Fatalf("roster turns = %+v, want exactly one accepted prompt turn at acceptance", turns)
	}
	if turns[0].Act != footer.ActPrompt {
		t.Fatalf("roster turn act = %d, want a prompt", turns[0].Act)
	}
	if got := h.sender.started(); len(got) != 0 {
		t.Fatalf("started turns = %d, want none while the bring-up still runs", len(got))
	}
}

// TestAFailedRevivalClearsTheRostersTurn pins the exit: a failed revival takes
// the roster's turn down, so the row falls back to the route's own fault arm
// rather than standing at `submitting` for a prompt that is waiting, not
// running.
func TestAFailedRevivalClearsTheRostersTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveErr = errors.New("the shim would not spawn")

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert: accepted, then cleared, in that order.
	turns := h.sidebar.rosterTurns()
	if len(turns) != 2 || turns[0] == nil || turns[1] != nil {
		t.Fatalf("roster turns = %+v, want the accepted turn followed by its clearing", turns)
	}
}

// TestARevivalPendingHoldRaisesTheFootersTurnAtAcceptance pins the footer's
// half of the acceptance: the roster projects the footer's status, so a turn
// told to the roster alone would never be drawn.
func TestARevivalPendingHoldRaisesTheFootersTurnAtAcceptance(t *testing.T) {
	// Arrange: a bring-up that has not finished while the test looks.
	h := newHarness(t)
	h.noSession = true
	release := make(chan struct{})
	h.reviveHook = func() { <-release }
	t.Cleanup(func() { close(release); h.waitRevivals() })

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit during a bring-up = %v, want an answer", err)
	}

	// Assert
	turns := h.footer.startedTurns()
	if len(turns) != 1 || turns[0] == nil || turns[0].Act != footer.ActPrompt {
		t.Fatalf("footer turns = %+v, want exactly one accepted prompt turn at acceptance", turns)
	}
}

// TestAFailedRevivalClearsTheFootersTurn is the footer's half of the exit.
func TestAFailedRevivalClearsTheFootersTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveErr = errors.New("the shim would not spawn")

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert: accepted, then cleared, in that order.
	turns := h.footer.startedTurns()
	if len(turns) != 2 || turns[0] == nil || turns[1] != nil {
		t.Fatalf("footer turns = %+v, want the accepted turn followed by its clearing", turns)
	}
}

// TestSubmitSurfacesAFailedRevival is the other edge: a workspace that will not
// come back answers the submission with the revival-pending hold, off the
// request path, and the failure is surfaced by the revival's own record.
func TestSubmitSurfacesAFailedRevival(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveErr = errors.New("the shim would not spawn")

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "wake up"))
	h.waitRevivals()

	// Assert
	if err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	if got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("disposition = %+v, want the revival-pending hold", got)
	}
}

// TestARevivalAStandDownCutShortIsRecordedAsOne pins the revival's record: a
// revival a stand-down this daemon ordered cut short (the workspace's session
// stopped, or handed to a successor, while it ran; bringup.IsStandDown) is
// recorded at INFO, and only a revival that genuinely failed is an ERROR.
// Either way the submission keeps its revival-pending hold.
func TestARevivalAStandDownCutShortIsRecordedAsOne(t *testing.T) {
	tests := []struct {
		name      string
		reviveErr error
		level     string
		message   string
		notLevel  string
	}{
		{name: "a stop of the session is a stand-down", reviveErr: fmt.Errorf("start session: %w", bringup.ErrNotServed), level: "info",
			message: "a stand-down this daemon ordered cut the revival short; the submission waits for the session's next bring-up", notLevel: "error"},
		{name: "a shim that would not spawn is a failure", reviveErr: errors.New("the shim would not spawn"), level: "error",
			message: "the revival failed; the submission cannot be delivered", notLevel: "info"},
		{name: "a workspace forgotten while the revival ran is no failure", reviveErr: fmt.Errorf("claim serving: %w", wsm.ErrNotFound), level: "info",
			message: "the workspace was forgotten while its revival ran; the submission cannot be delivered", notLevel: "error"},
		{name: "a closed workspace is never revived", reviveErr: fmt.Errorf("start session: %w", bringup.ErrWorkspaceClosed), level: "info",
			message: "the workspace is closed, so it is never revived; the submission stays held until the workspace is opened", notLevel: "error"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true
			h.reviveErr = tt.reviveErr

			// Act
			got, err := h.q.Submit(context.Background(), submission("t1", "wake up"))
			h.waitRevivals()

			// Assert
			if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
				t.Fatalf("Submit = %+v, %v; want the revival-pending hold", got, err)
			}
			if !logged(h.log.Records(), tt.level, opSubmit, tt.message) {
				t.Fatalf("records = %v, want %q at %s", h.log.Records(), tt.message, tt.level)
			}
			other := map[string]string{
				"error": "the revival failed; the submission cannot be delivered",
				"info":  "a stand-down this daemon ordered cut the revival short; the submission waits for the session's next bring-up",
			}[tt.notLevel]
			if logged(h.log.Records(), tt.notLevel, opSubmit, other) {
				t.Fatalf("records = %v, want no %q at %s", h.log.Records(), other, tt.notLevel)
			}
		})
	}
}

// TestAClosedWorkspacesRevivalDeliversNothing pins the closed workspace's
// refusal from the queue's side: its revival is refused
// (bringup.ErrWorkspaceClosed), so no held entry is delivered and the prompt
// stays held under the reconnect hold until the open verb brings it back.
func TestAClosedWorkspacesRevivalDeliversNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveErr = fmt.Errorf("start session for %q: %w", "ws-1", bringup.ErrWorkspaceClosed)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "after the kill")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started turns = %v, want none: a closed workspace delivers nothing", started)
	}
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 || standing[0].Hold == nil || *standing[0].Hold != wsm.HoldReconnect {
		t.Fatalf("standing holds = %+v, want t1 still held under the reconnect hold", standing)
	}
	if !logged(h.log.Records(), "info", opSubmit, "the workspace is closed, so it is never revived; its prompts stay held under the reconnect hold until the workspace is opened") {
		t.Fatalf("records = %v, want the kept holds recorded at INFO as a closed workspace's", h.log.Records())
	}
	if logged(h.log.Records(), "warn", opSubmit, "the revival failed; its prompts stay held under the reconnect hold until a session comes up") {
		t.Fatalf("records = %v, want no WARN: a closed workspace's refusal is no failed revival", h.log.Records())
	}
}

func TestRevivalEndOf(t *testing.T) {
	tests := []struct {
		name      string
		err       error
		stoodDown bool
		want      revivalEnd
	}{
		{name: "a closed workspace", err: fmt.Errorf("start: %w", bringup.ErrWorkspaceClosed), want: revivalClosed},
		{name: "a closed workspace stood down too", err: fmt.Errorf("start: %w", bringup.ErrWorkspaceClosed), stoodDown: true, want: revivalClosed},
		{name: "a stand-down", err: errors.New("cut"), stoodDown: true, want: revivalStoodDown},
		{name: "a failure", err: errors.New("the shim would not spawn"), want: revivalFailed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := revivalEndOf(tt.err, tt.stoodDown)

			// Assert
			if got != tt.want {
				t.Fatalf("revivalEndOf(%v, %v) = %d, want %d", tt.err, tt.stoodDown, got, tt.want)
			}
		})
	}
}

// TestAFailedRevivalKeepsItsReconnectHolds pins feed_held.proto's settled
// exit for HeldPromptReconnectHold: "A FAILED BRING-UP NEVER DROPS THESE
// ENTRIES." The prompt waits for whatever brings a session up next.
func TestAFailedRevivalKeepsItsReconnectHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveErr = errors.New("the shim would not spawn")

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 || standing[0].Hold == nil || *standing[0].Hold != wsm.HoldReconnect {
		t.Fatalf("standing holds = %+v, want t1 still held under the reconnect hold", standing)
	}
	if retired := h.db.retired("t1"); retired != nil {
		t.Fatalf("tombstone = %+v, want none: a failed bring-up drops nothing", retired)
	}
}

// TestAFailedRevivalRecordsTheHoldsItLeavesStanding pins that the kept holds
// are LOUD: the record names how many prompts wait and why.
func TestAFailedRevivalRecordsTheHoldsItLeavesStanding(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveErr = errors.New("the shim would not spawn")

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	for _, rec := range h.log.Records() {
		if rec.Level == dlog.LevelWarn && rec.Operation == opSubmit && rec.Context["held"] == 1 {
			return
		}
	}
	t.Fatalf("records = %+v, want a WARN naming the one prompt the failed revival leaves held", h.log.Records())
}

// unroutableSurfaces is dlog.Surfaces whose per-workspace sink never opens, so
// a test can drive the one condition production hits when a workspace's
// directory is a scratch path or a deleted worktree.
type unroutableSurfaces struct {
	*dlog.TestSurfaces
}

func (unroutableSurfaces) Workspace(string) (dlog.Logger, error) {
	return nil, errors.New("the workspace owns no durable log sink")
}

func (s unroutableSurfaces) WorkspaceOrCentral(dir string) dlog.Logger {
	return s.TestSurfaces.Global().With(dlog.Context{dlog.KeyUnroutableWorkspace: dir})
}

// TestSubmitSurvivesAWorkspaceThatOwnsNoLogSink pins that A PROMPT IS NEVER
// LOST OVER ITS OWN LOGGING. Resolving a named workspace's sink is a TOTAL
// function: a directory that cannot host one routes the records to the central
// sink, and the submission goes through.
func TestSubmitSurvivesAWorkspaceThatOwnsNoLogSink(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.q.deps.Log = unroutableSurfaces{h.log}

	// Act.
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert.
	if err != nil {
		t.Fatalf("Submit() = %v, want the prompt delivered despite the unroutable sink", err)
	}
	if len(h.sender.started()) != 1 {
		t.Fatalf("started = %d prompts, want the one submitted", len(h.sender.started()))
	}
}

// TestSubmitStillRefusesAWorkspaceTheStateStoreWillNotName pins the error that
// REMAINS: an unknown workspace has nothing to submit to.
func TestSubmitStillRefusesAWorkspaceTheStateStoreWillNotName(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	sub := submission("t1", "hello")
	sub.WS = "a-workspace-nobody-registered"

	// Act.
	_, err := h.q.Submit(context.Background(), sub)

	// Assert.
	if err == nil {
		t.Fatal("Submit(unknown workspace) = nil error, want the refusal surfaced")
	}
}

// ---- the cold gate refuses by its own name -------------------------------
//
// Owner's report, 2026-09-14: three prompts to a workspace parked at its cold
// gate were answered `no_session`, about a session that was up and serving.
// A gate is a fact of its own and it is named as one.

func TestSubmitRefusesAColdGatedWorkspaceByTheGatesOwnName(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.coldGate = "the conversation is cold at 101600 context tokens"
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if !errors.Is(err, ErrColdGate) {
		t.Fatalf("err = %v, want ErrColdGate", err)
	}
}

func TestSubmitsColdGateRefusalIsNotTheNoSessionRefusal(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.coldGate = "the conversation is cold at 101600 context tokens"
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if errors.Is(err, ErrNoSession) {
		t.Fatalf("err = %v, want a cold gate refusal and NOT no_session", err)
	}
}

func TestSubmitsColdGateRefusalCarriesTheGatesOwnSentence(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.coldGate = "the conversation is cold at 101600 context tokens"
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	var refusal *ColdGateRefusal
	if !errors.As(err, &refusal) || refusal.Detail != h.coldGate {
		t.Fatalf("err = %v, want the gate's own sentence carried", err)
	}
}

func TestSubmitIsUnaffectedWhenNoColdGateStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err != nil || !got.Delivered {
		t.Fatalf("Submit = (%+v, %v), want an ordinary delivery", got, err)
	}
}

func TestSubmitDoesNotReviveAColdGatedWorkspace(t *testing.T) {
	// Arrange. A gated workspace's shim is UP; a revival would be a bring-up
	// of a session that already exists and is refusing on purpose.
	h := newHarness(t)
	h.coldGate = "the conversation is cold at 101600 context tokens"
	// Act
	_, _ = h.q.Submit(context.Background(), submission("t1", "hello"))
	h.waitRevivals()
	// Assert
	if h.revivals != 0 {
		t.Fatalf("revivals = %d, want none for a gated workspace", h.revivals)
	}
}

// ---- the prompts nobody resends wait out a standing cold gate ------------

// gateWaitingOrigins are the origins held at a standing cold gate rather than
// refused by it.
var gateWaitingOrigins = []conversationv1.PromptOrigin{
	conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_REVERT,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_HANDBACK,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_QUEUE_NOTICE,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_NOTICE,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_SUBSECTION_PLACEMENT,
}

// gateWaitingSubmission is a deferred submission of ORIGIN.
func gateWaitingSubmission(turn ids.TurnID, origin conversationv1.PromptOrigin) Submission {
	sub := submission(turn, "a brief nobody resends")
	sub.Origin = origin
	sub.Delivery = wsm.DeliveryDeferred
	return sub
}

func TestSubmitHoldsAGateWaitingPromptAtAStandingColdGate(t *testing.T) {
	for _, origin := range gateWaitingOrigins {
		t.Run(origin.String(), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.coldGate = "the conversation is cold at 101600 context tokens"
			// Act
			got, err := h.q.Submit(context.Background(), gateWaitingSubmission("t1", origin))
			// Assert
			if err != nil || !got.Parked() {
				t.Fatalf("Submit = (%+v, %v), want the prompt held, not refused", got, err)
			}
		})
	}
}

func TestAGateWaitingPromptStandsOnTheGatesHoldOrWait(t *testing.T) {
	for _, origin := range gateWaitingOrigins {
		t.Run(origin.String(), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.coldGate = "the conversation is cold at 101600 context tokens"
			// Act
			if _, err := h.q.Submit(context.Background(), gateWaitingSubmission("t1", origin)); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			// Assert: a notice is never held; it waits out the gate instead.
			if promptorigin.DeliveredOnArrival(origin) {
				waitsUnder(t, h, "t1", wsm.WaitColdGate)
				noHolds(t, h)
				return
			}
			held, err := h.db.HeldPrompts(context.Background(), theWorkspace)
			if err != nil {
				t.Fatalf("HeldPrompts: %v", err)
			}
			if len(held) != 1 || held[0].Hold == nil || *held[0].Hold != wsm.HoldReconnect {
				t.Fatalf("held = %+v, want the prompt on the cold gate's hold", held)
			}
		})
	}
}

func TestAGateWaitingPromptStartsNothing(t *testing.T) {
	for _, origin := range gateWaitingOrigins {
		t.Run(origin.String(), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.coldGate = "the conversation is cold at 101600 context tokens"
			// Act
			_, _ = h.q.Submit(context.Background(), gateWaitingSubmission("t1", origin))
			// Assert
			if started := h.sender.started(); len(started) != 0 {
				t.Fatalf("started = %v, want nothing delivered into a gated session", started)
			}
		})
	}
}

func TestWhichPromptsWaitOutAColdGate(t *testing.T) {
	tests := []struct {
		origin conversationv1.PromptOrigin
		want   bool
	}{
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_REVERT, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_HANDBACK, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_QUEUE_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_OWNER_NOTICE, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_PULL_REQUEST_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_GITHUB_MERGE_QUEUE_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_GITHUB_WORKFLOW_RUN_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_SLACK_THREAD_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_SUBSECTION_PLACEMENT, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_FINISH_HOOK, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_COMPACT, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_RETARGETED, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATE_FAILED, false},
	}
	for _, tt := range tests {
		t.Run(tt.origin.String(), func(t *testing.T) {
			// Act
			got := waitsOutColdGate(tt.origin)
			// Assert
			if got != tt.want {
				t.Fatalf("waitsOutColdGate(%s) = %v, want %v", tt.origin, got, tt.want)
			}
		})
	}
}

// cutRecordedBeforeTheWatcherKnows records a context cut as runContextCut does
// in its first step, before the watcher has been told of the turn.
func cutRecordedBeforeTheWatcherKnows(h *harness) {
	h.beginCut("cut-1", conversationv1.SessionCommand_SESSION_COMMAND_COMPACT)
	h.watcher.idle()
}

func TestSubmitStartsNothingBesideACutTheWatcherHasNotYetSeen(t *testing.T) {
	// Arrange
	h := newHarness(t)
	cutRecordedBeforeTheWatcherKnows(h)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "a follow-up")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want the prompt held behind the recorded act", started)
	}
}

func TestSubmitHoldsBehindACutTheWatcherHasNotYetSeenAsUninterruptible(t *testing.T) {
	// Arrange
	h := newHarness(t)
	cutRecordedBeforeTheWatcherKnows(h)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "a follow-up"))
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if got.Classification == nil || got.Classification.Arm != wsm.ArmUninterruptibleTurn {
		t.Fatalf("classification = %+v, want uninterruptible_turn", got.Classification)
	}
}

func TestSubmitHoldsBehindACutNamingTheCutsTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	cutRecordedBeforeTheWatcherKnows(h)
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "a follow-up"))
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if got.Classification == nil || got.Classification.Turn != "cut-1" {
		t.Fatalf("classification = %+v, want the verdict to name the cut's turn", got.Classification)
	}
}

// TestSubmitOfTheTurnAlreadyInFlightStartsNothing pins the re-drive of a claim
// whose original DID reach the shim: the retry comes back under the same turn
// id, finds that turn running, and is answered as the delivery the original
// was -- never held behind itself, never started a second time -- with the
// repeat recorded at ERROR.
func TestSubmitOfTheTurnAlreadyInFlightStartsNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "t1", "hello")
	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if !got.Delivered || got.Parked() {
		t.Fatalf("disposition = %+v, want delivered and not held", got)
	}
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want nothing started again", started)
	}
	held, err := h.db.HeldPrompts(context.Background(), theWorkspace)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if len(held) != 0 {
		t.Fatalf("held = %+v, want the turn never queued behind itself", held)
	}
	if !logged(h.log.Records(), "error", opSubmit, repeatedStartMessage) {
		t.Fatalf("the repeated start was not recorded at error: %v", h.log.Records())
	}
}

// repeatedStartMessage is the record a submission of the turn in flight
// writes.
const repeatedStartMessage = "a submission repeated the turn already in flight; it is answered as the delivery the original was and nothing is started again"

// TestARevivedSessionThatHasSinceDepartedIsNotAFailedRevival is the race the
// integration suite caught: the shim a revival brought up died and was reaped
// before the revival read the workspace's client back.
func TestARevivedSessionThatHasSinceDepartedIsNotAFailedRevival(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() {
		h.noSession = false
		h.clientReaped = true
		h.watcher.depart(sessionwatcher.Departure{Cause: "exit"})
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("a revival whose session came up and died was recorded as a failed revival")
	}
	if !logged(h.log.Records(), "info", opSubmit, "the revived session came up and has since departed; its departure decides what follows") {
		t.Fatalf("records = %+v, want the departure named at INFO", h.log.Records())
	}
}

func TestARevivedSessionThatHasSinceDepartedKeepsItsHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() {
		h.noSession = false
		h.clientReaped = true
		h.watcher.depart(sessionwatcher.Departure{Cause: "exit"})
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 {
		t.Fatalf("standing holds = %+v, want the prompt still held for the next bring-up", standing)
	}
}

// TestARevivedSessionReapedBeforeItsDepartureIsNotAFailedRevival is the
// narrower race: the revived shim's client is reaped, and the watcher has not
// yet recorded the departure the dead-link edge will bring.
func TestARevivedSessionReapedBeforeItsDepartureIsNotAFailedRevival(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() {
		h.noSession = false
		h.clientReaped = true
		h.watcher.reap()
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("a revival whose session came up and was reaped was recorded as a failed revival")
	}
	for _, rec := range h.log.Records() {
		if rec.Level == "info" && rec.Message == "the revived session came up and has since departed; its departure decides what follows" {
			if rec.Context["departure"] != "pending" {
				t.Fatalf("context = %v, want the departure named pending", rec.Context)
			}
			return
		}
	}
	t.Fatalf("records = %+v, want the reaped session named at INFO", h.log.Records())
}

func TestARevivedSessionReapedBeforeItsDepartureKeepsItsHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() {
		h.noSession = false
		h.clientReaped = true
		h.watcher.reap()
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 {
		t.Fatalf("standing holds = %+v, want the prompt still held for the next bring-up", standing)
	}
}

// TestARevivalWhoseWatcherStillRunsIsRecordedAtError pins that a served
// watcher alone does not excuse a missing client: only a gone shim does.
func TestARevivalWhoseWatcherStillRunsIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() {
		h.noSession = false
		h.clientReaped = true
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if !logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("records = %+v, want the unexplained missing client at ERROR", h.log.Records())
	}
}

// TestNoRevivalStartsWhileAColdGateAnswerBringsTheSessionUp pins that a
// submission held while an answered gate's resume runs starts no revival: the
// answer owns the bring-up, and its session coming up delivers the prompt.
func TestNoRevivalStartsWhileAColdGateAnswerBringsTheSessionUp(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.gateAnswering.Store(true)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held for the answer's session", err)
	}
	h.waitRevivals()

	// Assert
	if h.revivals != 0 {
		t.Fatalf("revivals = %d, want none beside the gate's answer", h.revivals)
	}
	if !logged(h.log.Records(), "info", opSubmit, "a cold gate's answer is bringing the session up; no revival starts beside it") {
		t.Fatalf("records = %+v, want the skipped revival recorded", h.log.Records())
	}
	if logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("records = %+v, want no revival that lied", h.log.Records())
	}
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 {
		t.Fatalf("standing holds = %+v, want the prompt held for the answer's session", standing)
	}
}

// TestAColdGateAnsweredWhileTheRevivalRanIsNotARevivalThatLied pins the
// 2026-11-25 11:20:56 race: the answer takes the gate while the revival runs,
// the fleet's start finds the answered gate and starts nothing, and the
// missing session is the answer's to bring up, never an ERROR.
func TestAColdGateAnsweredWhileTheRevivalRanIsNotARevivalThatLied(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() { h.gateAnswering.Store(true) }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("records = %+v, want no revival that lied", h.log.Records())
	}
	if !logged(h.log.Records(), "info", opSubmit, "a cold gate's answer took the bring-up while the revival ran; its session coming up delivers the held prompts") {
		t.Fatalf("records = %+v, want the answer's bring-up recorded", h.log.Records())
	}
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 {
		t.Fatalf("standing holds = %+v, want the prompt held for the answer's session", standing)
	}
}

// TestASubmissionToAStartingAnsweredSessionNamesTheAnswer pins sessionWait's
// answered arm: a shim the answer spawned holds no started session yet, and
// the hold says the answer is bringing it up.
func TestASubmissionToAStartingAnsweredSessionNamesTheAnswer(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true
	h.gateAnswering.Store(true)

	// Act
	_, why, waiting := h.q.sessionWait(theWorkspace)

	// Assert
	if !waiting || why != "the cold gate's answer is bringing the session up" {
		t.Fatalf("sessionWait = (%q, %v), want the answer named", why, waiting)
	}
}

func TestGateStateOf(t *testing.T) {
	tests := []struct {
		name                string
		detail              string
		standing, answering bool
		wantDetail          string
		want                GateState
	}{
		{name: "no gate", want: GateNone},
		{name: "standing keeps its detail", detail: "cold at 1 token", standing: true, wantDetail: "cold at 1 token", want: GateStanding},
		{name: "answering has no detail", detail: "stale", answering: true, want: GateAnswering},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			detail, got := GateStateOf(tt.detail, tt.standing, tt.answering)

			// Assert
			if detail != tt.wantDetail || got != tt.want {
				t.Fatalf("GateStateOf = (%q, %d), want (%q, %d)", detail, got, tt.wantDetail, tt.want)
			}
		})
	}
	t.Run("standing and answering at once panics", func(t *testing.T) {
		defer func() {
			if recover() == nil {
				t.Fatal("GateStateOf did not panic on a gate both standing and answering")
			}
		}()
		GateStateOf("", true, true)
	})
}

func TestARevivalThatLeavesNoSessionAtAllIsRecordedAtError(t *testing.T) {
	// Arrange: the revival answers success and nothing serves the workspace.
	h := newHarness(t)
	h.noSession = true

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if !logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("records = %+v, want the lying revival at ERROR", h.log.Records())
	}
}

// ---- a re-driven refusal is the re-driver's to record ---------------------
//
// The held-prompt ingress retries a refused entry on a backoff for as long as
// the standing condition lasts, and records the refusal itself once per entry
// and refusal kind. Recorded at the arm's own level here as well, one merge
// produced the same WARN on every retry of every waiting prompt.

func TestSubmitRecordsAStandingRefusalAtItsLevelOrDebugForARedrive(t *testing.T) {
	const (
		merging   = "the submission is refused: a merge is in flight"
		coldGate  = "the session is parked at its cold gate, so the submission is refused by the gate's own name"
		noSession = "the workspace has no session to submit to"
	)
	tests := []struct {
		name      string
		arrange   func(t *testing.T) *harness
		redrive   bool
		message   string
		wantLevel string
	}{
		{name: "a live merge refusal warns", arrange: mergingHarness, message: merging, wantLevel: "warn"},
		{name: "a re-driven merge refusal is debug", arrange: mergingHarness, redrive: true, message: merging, wantLevel: "debug"},
		{name: "a live cold gate refusal is info", arrange: coldGatedHarness, message: coldGate, wantLevel: "info"},
		{name: "a re-driven cold gate refusal is debug", arrange: coldGatedHarness, redrive: true, message: coldGate, wantLevel: "debug"},
		{name: "a live no-session refusal warns", arrange: sessionlessHarness, message: noSession, wantLevel: "warn"},
		{name: "a re-driven no-session refusal is debug", arrange: sessionlessHarness, redrive: true, message: noSession, wantLevel: "debug"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := tc.arrange(t)
			ctx := context.Background()
			if tc.redrive {
				ctx = WithRedrive(ctx)
			}

			// Act
			_, err := h.q.Submit(ctx, submission("t1", "hello"))

			// Assert
			if err == nil {
				t.Fatal("Submit = nil error, want the refusal")
			}
			if !logged(h.log.Records(), tc.wantLevel, opSubmit, tc.message) {
				t.Fatalf("records = %+v, want %q at %s", h.log.Records(), tc.message, tc.wantLevel)
			}
		})
	}
}

func mergingHarness(t *testing.T) *harness {
	h := newHarness(t)
	h.lease(wsm.HolderMerge, wsm.PolicyRefuse)
	return h
}

func coldGatedHarness(t *testing.T) *harness {
	h := newHarness(t)
	h.coldGate = "the conversation is cold"
	return h
}

func sessionlessHarness(t *testing.T) *harness {
	h := newHarnessWithoutRevival(t)
	h.noSession = true
	return h
}

// A SHIM WITH NO STARTED SESSION TAKES NO PROMPT: the submission waits under
// the reconnect hold (2026-10-02: one was drawn and then refused no_session).
func TestSubmitHoldsAPromptForASessionThatIsNotStarted(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("Submit = (%+v, %v), want the reconnect hold", got, err)
	}
}

// A STARTED SESSION WHOSE WATCHER HAS NOT OPENED YET TAKES NO PROMPT EITHER:
// the bring-up marks the session started before its watcher opens, and a
// prompt in between was refused no_session (2026-10-12).
func TestSubmitHoldsAPromptForAStartedSessionWithNoWatcherYet(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noWatcher = true

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("Submit = (%+v, %v), want the reconnect hold", got, err)
	}
	if !logged(h.log.Records(), "info", opSubmit, "the workspace's session does not serve yet; the prompt is held until it comes up") {
		t.Fatalf("records = %+v, want the hold recorded at info", h.log.Records())
	}
}

func TestAWatcherOpeningDeliversThePromptHeldForIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noWatcher = true
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.noWatcher = false

	// Act
	h.q.ReleaseReconnectHolds("ws-1")

	// Assert
	if got := h.sender.started(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("started turns = %v, want t1 delivered once the watcher is up", got)
	}
}

func TestSubmitToASessionThatIsNotStartedStartsNoTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true

	// Act
	_, _ = h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if got := h.sender.started(); len(got) != 0 {
		t.Fatalf("started turns = %v, want none before the session is up", got)
	}
}

func TestSubmitToASessionThatIsNotStartedRevivesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true

	// Act
	_, _ = h.q.Submit(context.Background(), submission("t1", "hello"))
	h.waitRevivals()

	// Assert: the shim is there; its session coming up is what delivers.
	if h.revivals != 0 {
		t.Fatalf("revivals = %d, want none for a workspace whose shim is up", h.revivals)
	}
}

func TestASessionComingUpDeliversItsReconnectHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.notStarted = false

	// Act
	h.q.ReleaseReconnectHolds("ws-1")

	// Assert
	if got := h.sender.started(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("started turns = %v, want t1 delivered once the session is up", got)
	}
}

func TestASessionComingUpRetiresTheDeliveredReconnectHold(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.notStarted = false

	// Act
	h.q.ReleaseReconnectHolds("ws-1")

	// Assert
	if retired := h.db.retired("t1"); retired == nil || retired.Kind != tombstoneDelivered {
		t.Fatalf("tombstone = %+v, want the hold retired as delivered", retired)
	}
}

func TestASessionComingUpWithNoReconnectHoldDeliversNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.q.ReleaseReconnectHolds("ws-1")

	// Assert
	if got := h.sender.started(); len(got) != 0 {
		t.Fatalf("started turns = %v, want none", got)
	}
}

// revivalPending arranges a workspace whose bring-up has not finished, with
// one prompt per turn submitted and held for it.
func revivalPending(t *testing.T, turns ...ids.TurnID) *harness {
	t.Helper()
	h := newHarness(t)
	h.noSession = true
	release := make(chan struct{})
	h.reviveHook = func() { <-release }
	t.Cleanup(func() { close(release); h.waitRevivals() })
	for _, turn := range turns {
		if _, err := h.q.Submit(context.Background(), submission(turn, "wake up")); err != nil {
			t.Fatalf("Submit(%s) during a bring-up = %v, want an answer", turn, err)
		}
	}
	return h
}

func TestWithdrawRevivalTurnRetiresTheAcceptedTurn(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1")
	// Act
	withdrawn, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err != nil || !withdrawn {
		t.Fatalf("WithdrawRevivalTurn = %v, %v; want the accepted turn withdrawn", withdrawn, err)
	}
	if tomb := h.db.hold("t1").Tombstone; tomb == nil || tomb.Kind != tombstoneWithdrawn {
		t.Fatalf("tombstone = %+v, want a withdrawn tombstone", tomb)
	}
	if !logged(h.log.Records(), "info", opWithdraw, "a stop withdrew the accepted turn before its session came up") {
		t.Fatalf("records = %+v, want the withdrawal recorded at info", h.log.Records())
	}
}

func TestWithdrawRevivalTurnClearsBothStatusSurfacesTurn(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1")
	// Act
	if _, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace); err != nil {
		t.Fatalf("WithdrawRevivalTurn: %v", err)
	}
	// Assert: accepted, then cleared, on the footer and the roster alike.
	footerTurns, rosterTurns := h.footer.startedTurns(), h.sidebar.rosterTurns()
	if len(footerTurns) != 2 || footerTurns[1] != nil {
		t.Fatalf("footer turns = %+v, want the accepted turn followed by its clearing", footerTurns)
	}
	if len(rosterTurns) != 2 || rosterTurns[1] != nil {
		t.Fatalf("roster turns = %+v, want the accepted turn followed by its clearing", rosterTurns)
	}
}

func TestWithdrawRevivalTurnRepublishesTheTray(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1")
	before := h.holds.pushCount()
	// Act
	if _, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace); err != nil {
		t.Fatalf("WithdrawRevivalTurn: %v", err)
	}
	// Assert
	if h.holds.pushCount() <= before || len(h.holds.last()) != 0 {
		t.Fatalf("tray = %v after %d pushes, want it republished without the withdrawn prompt", h.holds.last(), h.holds.pushCount()-before)
	}
}

func TestWithdrawRevivalTurnLeavesThePromptsBehindItHeld(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1", "t2")
	turnsBefore := len(h.footer.startedTurns())
	// Act
	if _, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace); err != nil {
		t.Fatalf("WithdrawRevivalTurn: %v", err)
	}
	// Assert: the first is retired, the second stands, and the status keeps
	// showing the accepted turn the second now is.
	if h.db.hold("t1").Tombstone == nil {
		t.Fatal("the first waiting prompt was not withdrawn")
	}
	if tomb := h.db.hold("t2").Tombstone; tomb != nil {
		t.Fatalf("the prompt behind it was retired: %+v", tomb)
	}
	if got := len(h.footer.startedTurns()); got != turnsBefore {
		t.Fatalf("footer was told %d more turns, want none: a prompt still waits", got-turnsBefore)
	}
}

func TestWithdrawRevivalTurnAnswersFalseWithNoRevivalInFlight(t *testing.T) {
	// Arrange: a live session, so nothing waits on a bring-up.
	h := newHarness(t)
	// Act
	withdrawn, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err != nil || withdrawn {
		t.Fatalf("WithdrawRevivalTurn = %v, %v; want false with no error", withdrawn, err)
	}
	if !logged(h.log.Records(), "debug", opWithdraw, "no revival is in flight; no accepted turn waits on a bring-up") {
		t.Fatalf("records = %+v, want the no-revival branch recorded", h.log.Records())
	}
}

func TestWithdrawRevivalTurnAnswersFalseWhenNoPromptWaits(t *testing.T) {
	// Arrange: the revival is still running, but its prompt was dropped.
	h := revivalPending(t, "t1")
	if err := h.q.Drop(context.Background(), theWorkspace, "t1"); err != nil {
		t.Fatalf("Drop: %v", err)
	}
	// Act
	withdrawn, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err != nil || withdrawn {
		t.Fatalf("WithdrawRevivalTurn = %v, %v; want false with no error", withdrawn, err)
	}
	if tomb := h.db.hold("t1").Tombstone; tomb == nil || tomb.Kind != tombstoneDropped {
		t.Fatalf("tombstone = %+v, want the drop's own left in place", tomb)
	}
}

func TestWithdrawRevivalTurnFailsWhenTheHoldsCannotBeRead(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1")
	h.db.heldErr = errors.New("the database is locked")
	// Act
	withdrawn, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err == nil || withdrawn {
		t.Fatalf("WithdrawRevivalTurn = %v, %v; want the read failure surfaced", withdrawn, err)
	}
	if !logged(h.log.Records(), "error", opWithdraw, "could not read the holds waiting on the bring-up") {
		t.Fatalf("records = %+v, want the read failure recorded at error", h.log.Records())
	}
	if h.db.hold("t1").Tombstone != nil {
		t.Fatal("a failed read must retire nothing")
	}
}

func TestWithdrawRevivalTurnFailsWhenTheDurableRetireFails(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1")
	turnsBefore := len(h.footer.startedTurns())
	h.db.tombstoneErr = errors.New("the database is read-only")
	// Act
	withdrawn, err := h.q.WithdrawRevivalTurn(context.Background(), theWorkspace)
	// Assert: refused, recorded, and the status still shows the turn.
	if err == nil || withdrawn {
		t.Fatalf("WithdrawRevivalTurn = %v, %v; want the failed retire surfaced", withdrawn, err)
	}
	if !logged(h.log.Records(), "error", opWithdraw, "the drop was refused: the hold could not be retired") {
		t.Fatalf("records = %+v, want the failed retire recorded at error", h.log.Records())
	}
	if got := len(h.footer.startedTurns()); got != turnsBefore {
		t.Fatalf("footer was told %d more turns, want none after a failed withdrawal", got-turnsBefore)
	}
}

func TestRevivalTurnAnswersTheFirstWaitingTurnAndRetiresNothing(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1", "t2")
	turnsBefore := len(h.footer.startedTurns())
	// Act
	turn, waiting, err := h.q.RevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err != nil || !waiting || turn != "t1" {
		t.Fatalf("RevivalTurn = %q, %v, %v; want t1 waiting", turn, waiting, err)
	}
	if h.db.hold("t1").Tombstone != nil || h.db.hold("t2").Tombstone != nil {
		t.Fatal("a read retired a waiting prompt")
	}
	if got := len(h.footer.startedTurns()); got != turnsBefore {
		t.Fatalf("footer was told %d more turns, want none from a read", got-turnsBefore)
	}
	if !logged(h.log.Records(), "debug", opRevivalTurn, "an accepted turn waits on the bring-up") {
		t.Fatalf("records = %+v, want the waiting turn recorded", h.log.Records())
	}
}

func TestRevivalTurnAnswersNoneWithNoRevivalInFlight(t *testing.T) {
	// Arrange: a live session, so nothing waits on a bring-up.
	h := newHarness(t)
	// Act
	turn, waiting, err := h.q.RevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err != nil || waiting || turn != "" {
		t.Fatalf("RevivalTurn = %q, %v, %v; want none with no error", turn, waiting, err)
	}
	if !logged(h.log.Records(), "debug", opRevivalTurn, "no revival is in flight; no accepted turn waits on a bring-up") {
		t.Fatalf("records = %+v, want the no-revival branch recorded", h.log.Records())
	}
}

func TestRevivalTurnAnswersNoneWhenNoPromptWaits(t *testing.T) {
	// Arrange: the revival is still running, but its prompt was dropped.
	h := revivalPending(t, "t1")
	if err := h.q.Drop(context.Background(), theWorkspace, "t1"); err != nil {
		t.Fatalf("Drop: %v", err)
	}
	// Act
	turn, waiting, err := h.q.RevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err != nil || waiting || turn != "" {
		t.Fatalf("RevivalTurn = %q, %v, %v; want none with no error", turn, waiting, err)
	}
}

func TestRevivalTurnFailsWhenTheHoldsCannotBeRead(t *testing.T) {
	// Arrange
	h := revivalPending(t, "t1")
	h.db.heldErr = errors.New("the database is locked")
	// Act
	_, waiting, err := h.q.RevivalTurn(context.Background(), theWorkspace)
	// Assert
	if err == nil || waiting {
		t.Fatalf("RevivalTurn = %v, %v; want the read failure surfaced", waiting, err)
	}
	if !logged(h.log.Records(), "error", opRevivalTurn, "could not read the holds waiting on the bring-up") {
		t.Fatalf("records = %+v, want the read failure recorded at error", h.log.Records())
	}
}

// awaitDuringStart submits T1 and, from inside its StartTurn call, asks
// AwaitTurnStarted for TURN under CTX, answering what the ask returned.
func awaitDuringStart(t *testing.T, h *harness, ctx context.Context, turn ids.TurnID) error {
	t.Helper()
	var during error
	h.sender.startHook = func() {
		h.sender.startHook = nil
		during = h.q.AwaitTurnStarted(ctx, theWorkspace, turn)
	}
	if _, err := h.q.Submit(context.Background(), submission("t1", "go")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	return during
}

func TestAwaitTurnStarted(t *testing.T) {
	cancelled, cancel := context.WithCancel(context.Background())
	cancel()
	tests := []struct {
		name    string
		turn    ids.TurnID
		wantErr error
		// wantMessage is the record the ask leaves, empty for none.
		wantMessage string
	}{
		{"a stop of the turn being started waits for its start", "t1", context.Canceled,
			"a turn stop stopped waiting for its turn's start"},
		{"a stop of another turn does not wait", "t9", nil, ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act — the cancelled context answers at once only if the ask
			// would otherwise have waited.
			err := awaitDuringStart(t, h, cancelled, tc.turn)

			// Assert
			if !errors.Is(err, tc.wantErr) || (tc.wantErr == nil) != (err == nil) {
				t.Fatalf("AwaitTurnStarted() = %v, want %v", err, tc.wantErr)
			}
			if tc.wantMessage == "" {
				return
			}
			record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opCall, Message: tc.wantMessage})
			if !ok {
				t.Fatalf("records = %+v, want %q", h.log.Records(), tc.wantMessage)
			}
			if record.Context["turn"] != string(tc.turn) || record.Context["call"] != "start_turn" {
				t.Fatalf("record context = %v, want the turn and its start call", record.Context)
			}
		})
	}
}

func TestAwaitTurnStartedReturnsOnceTheStartSettles(t *testing.T) {
	// Arrange
	h := newHarness(t)
	returned := make(chan bool, 1)
	h.sender.startHook = func() {
		h.sender.startHook = nil
		go func() {
			err := h.q.AwaitTurnStarted(context.Background(), theWorkspace, "t1")
			_, standing := h.q.standingCall(theWorkspace)
			returned <- err == nil && !standing
		}()
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "go")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if !<-returned {
		t.Fatal("AwaitTurnStarted returned while the start still stood, or failed")
	}
}

func TestAwaitTurnStartedWithNoCallStandingAnswersAtOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	cancelled, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	err := h.q.AwaitTurnStarted(cancelled, theWorkspace, "t1")

	// Assert
	if err != nil {
		t.Fatalf("AwaitTurnStarted() = %v, want nil with no call standing", err)
	}
}

func TestSubmitRefusesASenderThatDisagreesWithTheOrigin(t *testing.T) {
	other := theSender
	tests := []struct {
		name string
		sub  Submission
	}{
		{name: "an agent-sent prompt naming no sender", sub: func() Submission {
			sub := agentSubmission("t1", "hello")
			sub.SentBy = nil
			return sub
		}()},
		{name: "a user's prompt naming a sender", sub: func() Submission {
			sub := submission("t1", "hello")
			sub.SentBy = &other
			return sub
		}()},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.q.Submit(context.Background(), tt.sub)

			// Assert
			if !errors.Is(err, promptorigin.ErrSenderMismatch) {
				t.Fatalf("Submit = %v, want ErrSenderMismatch", err)
			}
			if started := h.sender.started(); len(started) != 0 {
				t.Fatalf("started = %v, want nothing delivered", started)
			}
			if _, recorded := h.db.startedTurn("t1"); recorded {
				t.Fatal("a refused submission recorded a turn")
			}
			if !logged(h.log.Records(), "error", opSubmit, "a submission reached the queue with a sender that disagrees with its origin") {
				t.Fatalf("records = %+v, want the mismatch recorded at error", h.log.Records())
			}
		})
	}
}

// TestSubmitReadsTheLeaseUnderTheDeliveryLock pins the submission's half of
// the stand-down race: the lease is read with the delivery lock held, so a
// hibernation lease taken before a stand-down asks Delivering is either read
// here or follows a shim call Delivering sees. Read before the lock, a prompt
// went to a shim the stand-down had just hibernated (2026-10-31).
func TestSubmitReadsTheLeaseUnderTheDeliveryLock(t *testing.T) {
	// Arrange
	h := newHarness(t)
	var lockFreeAtRead []bool
	h.db.leaseHook = func() { lockFreeAtRead = append(lockFreeAtRead, lockFree(h)) }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "go")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if len(lockFreeAtRead) == 0 || lockFreeAtRead[0] {
		t.Fatalf("delivery lock free at each lease read = %v, want the first read under the lock", lockFreeAtRead)
	}
}

// TestDeliveringAnswersAShimCallStanding pins Delivering: true while a
// submission's StartTurn stands, false once it has settled.
func TestDeliveringAnswersAShimCallStanding(t *testing.T) {
	// Arrange
	h := newHarness(t)
	var during []bool
	h.sender.startHook = func() { during = append(during, h.q.Delivering(theWorkspace)) }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "go")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	after := h.q.Delivering(theWorkspace)

	// Assert
	if got, want := []any{during, after}, []any{[]bool{true}, false}; !reflect.DeepEqual(got, want) {
		t.Fatalf("(Delivering during the call, after it) = %v, want %v", got, want)
	}
}

// TestDeliveringAnswersFalseWithNothingDelivered pins that a workspace no
// submission has reached has no delivery under way.
func TestDeliveringAnswersFalseWithNothingDelivered(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	got := h.q.Delivering(theWorkspace)

	// Assert
	if got {
		t.Fatal("Delivering = true, want false with no shim call standing")
	}
}

func TestHoldAndRevive(t *testing.T) {
	compact := footer.ActCompact
	tests := []struct {
		name       string
		cause      revivalCause
		act        footer.SessionAct
		putHeldErr error
		wantErr    bool
		wantHeld   bool
		wantCauses []shimlife.StartCause
		wantTurn   *footer.SessionAct
	}{
		{name: "a load revival holds the entry and tells the status of its turn", cause: revivalLoad, act: footer.ActCompact,
			wantHeld: true, wantCauses: []shimlife.StartCause{shimlife.StartPrompt}, wantTurn: &compact},
		{name: "a settings revival holds the entry and takes no turn", cause: revivalSettings, act: footer.ActPrompt,
			wantHeld: true, wantCauses: []shimlife.StartCause{shimlife.StartSettings}},
		{name: "a hold that cannot be written starts nothing", cause: revivalLoad, act: footer.ActPrompt,
			putHeldErr: errors.New("disk full"), wantErr: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true
			h.db.putHeldErr = tc.putHeldErr
			log, err := h.q.logger(context.Background(), theWorkspace)
			if err != nil {
				t.Fatalf("logger: %v", err)
			}

			// Act
			_, err = h.q.holdAndRevive(context.Background(), submission("t1", "wake up"), tc.cause, tc.act, log)
			h.waitRevivals()

			// Assert
			if (err != nil) != tc.wantErr {
				t.Fatalf("holdAndRevive = %v, want an error %t", err, tc.wantErr)
			}
			held := h.db.held["t1"]
			if gotHeld := held != nil && held.Hold != nil && *held.Hold == wsm.HoldReconnect; gotHeld != tc.wantHeld {
				t.Fatalf("held = %+v, want the reconnect hold %t", held, tc.wantHeld)
			}
			if !reflect.DeepEqual(h.reviveCauses, tc.wantCauses) {
				t.Fatalf("revival causes = %v, want %v", h.reviveCauses, tc.wantCauses)
			}
			var gotTurn *footer.SessionAct
			if len(h.footer.turns) > 0 && h.footer.turns[0] != nil {
				gotTurn = &h.footer.turns[0].Act
			}
			if !reflect.DeepEqual(gotTurn, tc.wantTurn) {
				t.Fatalf("first footer turn act = %v, want %v", gotTurn, tc.wantTurn)
			}
		})
	}
}

func TestRefuseAtColdGate(t *testing.T) {
	const message = "the session is parked at its cold gate, so the act is refused by the gate's own name"
	tests := []struct {
		name      string
		gate      string
		noProbe   bool
		redrive   bool
		wantGate  bool
		wantLevel string
	}{
		{name: "no gate stands", gate: ""},
		{name: "no gate probe is wired", gate: "cold for 2h", noProbe: true},
		{name: "a standing gate refuses by its name at info", gate: "cold for 2h", wantGate: true, wantLevel: "info"},
		{name: "a re-driven refusal is debug", gate: "cold for 2h", redrive: true, wantGate: true, wantLevel: "debug"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.coldGate = tc.gate
			if tc.noProbe {
				h.q.deps.ColdGate = nil
			}
			ctx := context.Background()
			if tc.redrive {
				ctx = WithRedrive(ctx)
			}
			log, err := h.q.logger(ctx, theWorkspace)
			if err != nil {
				t.Fatalf("logger: %v", err)
			}

			// Act
			err = h.q.refuseAtColdGate(ctx, theWorkspace, opAct, "the act", log)

			// Assert
			var gate *ColdGateRefusal
			if gated := errors.As(err, &gate); gated != tc.wantGate {
				t.Fatalf("refuseAtColdGate = %v, want a gate refusal %t", err, tc.wantGate)
			}
			if tc.wantGate && gate.Detail != tc.gate {
				t.Fatalf("detail = %q, want %q", gate.Detail, tc.gate)
			}
			if tc.wantGate && !logged(h.log.Records(), tc.wantLevel, opAct, message) {
				t.Fatalf("records = %+v, want %q at %s", h.log.Records(), message, tc.wantLevel)
			}
		})
	}
}

// --- counting submissions -----------------------------------------------------

func TestSubmitCountsEachTakenSubmissionByItsOrigin(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		sub     Submission
		want    conversationv1.PromptOrigin
	}{
		{
			name:    "an agent-sent prompt delivered at once",
			arrange: func(*harness) {},
			sub:     agentSubmission("t1", "from another workspace"),
			want:    conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT,
		},
		{
			name:    "a user's prompt held behind a running turn",
			arrange: func(h *harness) { running(t, h, "running-turn", "the running work") },
			sub:     submission("t1", "next"),
			want:    conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			if _, err := h.q.Submit(context.Background(), tt.sub); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			h.q.waitForClassifications()

			// Assert
			if got := h.submissions.counted(); !reflect.DeepEqual(got, []conversationv1.PromptOrigin{tt.want}) {
				t.Fatalf("counted = %v, want [%v]", got, tt.want)
			}
		})
	}
}

func TestSubmitCountsNoRefusedSubmission(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		sub     func() Submission
	}{
		{
			name:    "no origin",
			arrange: func(*harness) {},
			sub: func() Submission {
				sub := submission("t1", "hello")
				sub.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED
				return sub
			},
		},
		{
			name:    "an undeclared origin",
			arrange: func(*harness) {},
			sub: func() Submission {
				sub := submission("t1", "hello")
				sub.Origin = conversationv1.PromptOrigin(9999)
				return sub
			},
		},
		{
			name:    "an agent-sent prompt naming no sender",
			arrange: func(*harness) {},
			sub: func() Submission {
				sub := agentSubmission("t1", "hello")
				sub.SentBy = nil
				return sub
			},
		},
		{
			name:    "the merge lease's refusal",
			arrange: func(h *harness) { h.lease(wsm.HolderMerge, wsm.PolicyRefuse) },
			sub:     func() Submission { return agentSubmission("t1", "hello") },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			_, err := h.q.Submit(context.Background(), tt.sub())

			// Assert
			if err == nil {
				t.Fatal("the submission must be refused")
			}
			if got := h.submissions.counted(); len(got) != 0 {
				t.Fatalf("counted = %v, want a refused submission uncounted", got)
			}
		})
	}
}

func TestSubmitRefusesAnOriginTheContractDoesNotDeclare(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sub := submission("t1", "hello")
	sub.Origin = conversationv1.PromptOrigin(9999)

	// Act
	_, err := h.q.Submit(context.Background(), sub)

	// Assert
	if err == nil {
		t.Fatal("a submission with an undeclared origin must be refused")
	}
	if len(h.sender.started()) != 0 {
		t.Fatal("nothing may reach the shim before the origin is checked")
	}
	if _, recorded := h.db.startedTurn("t1"); recorded {
		t.Fatal("a refused submission recorded a turn")
	}
	if !logged(h.log.Records(), "error", opSubmit, "a submission reached the queue with an origin conversation.v1.PromptOrigin does not declare") {
		t.Fatalf("records = %+v, want the undeclared origin recorded at error", h.log.Records())
	}
}

// TestARevivedSessionStoodDownWhileTheRevivalRanIsNotAFailedRevival is the
// 2026-11-20 race: a forget stood the revived session down, watcher and all,
// between the bring-up's return and the revival's read of the client.
func TestARevivedSessionStoodDownWhileTheRevivalRanIsNotAFailedRevival(t *testing.T) {
	// Arrange: the revival brings the session up, and this daemon stands it
	// down before the revival reads it back.
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() { h.standDowns.Add(1) }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("a revival whose session this daemon stood down was recorded as a failed revival")
	}
	for _, rec := range h.log.Records() {
		if rec.Level == "info" && rec.Message == "the revived session was stood down by this daemon while the revival ran; the stand-down decides what follows" {
			if rec.Context["stand_downs_before"] != uint64(0) || rec.Context["stand_downs_after"] != uint64(1) {
				t.Fatalf("context = %v, want the count before and after", rec.Context)
			}
			return
		}
	}
	t.Fatalf("records = %+v, want the stand-down named at INFO", h.log.Records())
}

func TestARevivedSessionStoodDownWhileTheRevivalRanKeepsItsHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.reviveHook = func() { h.standDowns.Add(1) }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("reading the standing holds: %v", err)
	}
	if len(standing) != 1 {
		t.Fatalf("standing holds = %+v, want the prompt still held for the next bring-up", standing)
	}
}

// TestARevivalCutByThisDaemonsStandDownKeepsItsHoldsQuietly is the
// 2026-11-25 race: a workspace killed mid-merge stood its session down while
// the revival of its held prompts ran, and the bring-up failed for it.
func TestARevivalCutByThisDaemonsStandDownKeepsItsHoldsQuietly(t *testing.T) {
	tests := []struct {
		name      string
		standDown bool
		level     string
		message   string
	}{
		{name: "a bring-up the stand-down cut is recorded at INFO", standDown: true, level: "info",
			message: "this daemon stood the session down while its revival ran; its prompts stay held under the reconnect hold until a session comes up"},
		{name: "a bring-up that failed on its own is a WARN", level: "warn",
			message: "the revival failed; its prompts stay held under the reconnect hold until a session comes up"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true
			h.reviveErr = errors.New("the shim this start held was taken from it")
			if tt.standDown {
				h.reviveHook = func() { h.standDowns.Add(1) }
			}

			// Act
			if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
				t.Fatalf("Submit = %v, want the submission held pending the revival", err)
			}
			h.waitRevivals()

			// Assert
			if !logged(h.log.Records(), tt.level, opSubmit, tt.message) {
				t.Fatalf("records = %+v, want %q at %s", h.log.Records(), tt.message, tt.level)
			}
			standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
			if err != nil || len(standing) != 1 {
				t.Fatalf("standing holds = (%+v, %v), want the prompt still held", standing, err)
			}
		})
	}
}

// TestAStandDownBeforeTheRevivalBeganDoesNotExcuseIt pins that the count is
// read when the revival starts: a stand-down already counted then explains
// nothing about this revival.
func TestAStandDownBeforeTheRevivalBeganDoesNotExcuseIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true
	h.standDowns.Store(3)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "wake up")); err != nil {
		t.Fatalf("Submit = %v, want the submission held pending the revival", err)
	}
	h.waitRevivals()

	// Assert
	if !logged(h.log.Records(), "error", opSubmit, "the revival reported success but the workspace still has no session") {
		t.Fatalf("records = %+v, want the lying revival at ERROR", h.log.Records())
	}
}

// TestSubmitToAMovedOffWorkspaceIsRefusedAsMovedAway pins that a workspace
// moved off this daemon takes no prompt here, of any delivery: held "for the
// new shim", it waited on a shim this daemon never starts, and with the shim
// handed over it started a revival the successor's ownership refused.
func TestSubmitToAMovedOffWorkspaceIsRefusedAsMovedAway(t *testing.T) {
	const movedAway = "the workspace was moved off this daemon; the submission is refused so it is asked of the daemon it moved to"
	tests := []struct {
		name     string
		kept     bool
		shimGone bool
		sub      Submission
	}{
		{name: "sealed, the shim still answering", sub: submission("t-after", "sent after the seal")},
		{name: "sealed, the shim handed over", shimGone: true, sub: submission("t-after", "sent after the seal")},
		{name: "kept, the shim still answering", kept: true, sub: submission("t-after", "sent after the move")},
		{name: "kept, the shim handed over", kept: true, shimGone: true, sub: submission("t-after", "sent after the move")},
		{name: "a prompt delivered on arrival, kept, the shim handed over", kept: true, shimGone: true, sub: notice("t-notice")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			moveOff(t, h, tc.kept)
			h.clientReaped = tc.shimGone

			// Act
			disposition, err := h.q.Submit(context.Background(), tc.sub)

			// Assert
			if !errors.Is(err, bounce.ErrMovedAway) {
				t.Fatalf("Submit = (%+v, %v), want ErrMovedAway", disposition, err)
			}
			if disposition.Delivered {
				t.Fatalf("disposition = %+v, want nothing delivered", disposition)
			}
			h.waitRevivals()
			if h.revivals != 0 {
				t.Fatalf("revivals = %d, want none started for a workspace moved away", h.revivals)
			}
			noHolds(t, h)
			if waits := h.db.arrivalWaits(t); len(waits) != 0 {
				t.Fatalf("arrival waits = %+v, want none recorded", waits)
			}
			if !logged(h.log.Records(), "info", opSubmit, movedAway) {
				t.Fatalf("records = %+v, want %q at info", h.log.Records(), movedAway)
			}
		})
	}
}
