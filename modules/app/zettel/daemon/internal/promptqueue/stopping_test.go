package promptqueue

import (
	"context"
	"testing"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// A RUNNING TURN WHOSE KILL THE SHIM CONFIRMED IS STOPPING (2026-12-14,
// container-sidebar-overhaul): no prompt is judged against it, joins it, or
// interrupts it, and its end delivers what waits behind it.

// interruptVerdict is the classifier's interrupt verdict.
var interruptVerdict = classifier.Verdict{Route: classifier.RouteInterrupt, Reason: "it countermands"}

// stopping stands running-turn in flight and tells the queue its kill was
// confirmed.
func stopping(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	h.q.OnTurnStopping(context.Background(), theWorkspace, "running-turn")
}

// submittedBehindStopping submits t1, which the classifier would send to
// join the running turn, while that turn is stopping.
func submittedBehindStopping(t *testing.T, h *harness) {
	t.Helper()
	stopping(t, h)
	h.judge.verdict = afterToolCall
	if _, err := h.q.Submit(context.Background(), submission("t1", "also cover the edge case")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
}

// queueLog resolves the workspace's logger, as an entry point does.
func queueLog(t *testing.T, h *harness) dlog.Logger {
	t.Helper()
	log, err := h.q.logger(context.Background(), theWorkspace)
	if err != nil {
		t.Fatalf("logger: %v", err)
	}
	return log
}

func TestOnTurnStoppingIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")

	// Act
	h.q.OnTurnStopping(context.Background(), theWorkspace, "running-turn")

	// Assert
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opStopping,
		Message: "the shim confirmed the kill; the running turn is stopping, and no prompt joins it, is judged against it, or interrupts it"})
	if !found || r.Context["turn"] != "running-turn" {
		t.Fatalf("record = %+v (found %v), want one naming the stopping turn", r, found)
	}
}

func TestAPromptSubmittedWhileTheRunningTurnIsStopping(t *testing.T) {
	tests := []struct {
		name   string
		assert func(t *testing.T, h *harness)
	}{
		{
			name: "is never classified",
			assert: func(t *testing.T, h *harness) {
				if asked := askedCount(h); asked != 0 {
					t.Fatalf("asked %d times, want the classifier never asked", asked)
				}
			},
		},
		{
			name: "is never sent to join the stopping turn",
			assert: func(t *testing.T, h *harness) {
				if joins := h.sender.joins; len(joins) != 0 {
					t.Fatalf("joins = %v, want none", joins)
				}
			},
		},
		{
			name: "never interrupts the stopping turn",
			assert: func(t *testing.T, h *harness) {
				if killed := h.sender.killed(); len(killed) != 0 {
					t.Fatalf("killed = %v, want nothing interrupted", killed)
				}
			},
		},
		{
			name: "is held for the turn's end with the stopping reason",
			assert: func(t *testing.T, h *harness) {
				if c := verdictOf(t, h, "t1"); c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != stoppingReason {
					t.Fatalf("verdict = %+v, want held for the turn's end with the stopping reason", c)
				}
			},
		},
		{
			name: "is recorded at info naming both turns",
			assert: func(t *testing.T, h *harness) {
				r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opHold, Message: stoppingReason})
				if !found || r.Context["turn"] != "t1" || r.Context["stopping_turn"] != "running-turn" {
					t.Fatalf("record = %+v (found %v), want one naming t1 and the stopping turn", r, found)
				}
			},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			submittedBehindStopping(t, h)

			// Assert
			tc.assert(t, h)
		})
	}
}

func TestAPromptHeldBehindAStoppingTurnRunsNextWhenItEnds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	submittedBehindStopping(t, h)

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseKilled)

	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "t1" {
		t.Fatalf("started = %v, want t1 run as the next turn", started)
	}
}

func TestTheStoppingMarkClears(t *testing.T) {
	tests := []struct {
		name      string
		close     func(t *testing.T, h *harness)
		wantStill bool
	}{
		{
			name: "when the stopping turn ends",
			close: func(t *testing.T, h *harness) {
				h.watcher.idle()
				h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseKilled)
			},
		},
		{
			name: "when the stopping turn is closed as an orphan",
			close: func(t *testing.T, h *harness) {
				if _, err := h.q.CloseOrphans(context.Background(), theWorkspace, instant, wsm.ResumeCut); err != nil {
					t.Fatalf("CloseOrphans: %v", err)
				}
			},
		},
		{
			name: "not when another turn closes",
			close: func(t *testing.T, h *harness) {
				_ = h.q.closeTurn(context.Background(), theWorkspace, "another-turn", wsm.CloseCompleted, queueLog(t, h))
			},
			wantStill: true,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			stopping(t, h)

			// Act
			tc.close(t, h)

			// Assert
			if _, still := h.q.stoppingTurn(theWorkspace); still != tc.wantStill {
				t.Fatalf("stopping mark stands = %v, want %v", still, tc.wantStill)
			}
		})
	}
}

func TestTheStoppingMarksClearingIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	stopping(t, h)

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseKilled)

	// Assert
	r, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opStopping,
		Message: "the stopping turn closed; prompts are judged and joined again"})
	if !found || r.Context["stopping_turn"] != "running-turn" {
		t.Fatalf("record = %+v (found %v), want one naming the closed turn", r, found)
	}
}

func TestAPromptAfterTheStoppingTurnEndedIsClassifiedAgain(t *testing.T) {
	// Arrange: the stopping turn ends, and another turn runs.
	h := newHarness(t)
	stopping(t, h)
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseKilled)
	running(t, h, "next-turn", "the next work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t2", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert
	if asked := askedCount(h); asked != 1 {
		t.Fatalf("asked %d times, want the classifier asked once", asked)
	}
}

func TestAVerdictInFlightWhenTheKillIsConfirmed(t *testing.T) {
	tests := []struct {
		name    string
		verdict classifier.Verdict
		assert  func(t *testing.T, h *harness)
	}{
		{
			name:    "to join does not join the stopping turn",
			verdict: afterToolCall,
			assert: func(t *testing.T, h *harness) {
				if joins := h.sender.joins; len(joins) != 0 {
					t.Fatalf("joins = %v, want none", joins)
				}
				if c := verdictOf(t, h, "t1"); c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != stoppingReason {
					t.Fatalf("verdict = %+v, want held for the turn's end with the stopping reason", c)
				}
			},
		},
		{
			name:    "to interrupt does not interrupt the stopping turn again",
			verdict: interruptVerdict,
			assert: func(t *testing.T, h *harness) {
				if killed := h.sender.killed(); len(killed) != 0 {
					t.Fatalf("killed = %v, want nothing interrupted again", killed)
				}
				if c := verdictOf(t, h, "t1"); c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != stoppingReason {
					t.Fatalf("verdict = %+v, want held for the turn's end with the stopping reason", c)
				}
			},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the kill is confirmed while the model decides.
			h := newHarness(t)
			running(t, h, "running-turn", "the running work")
			h.judge.verdict = tc.verdict
			h.judge.onJudge = func() { h.q.OnTurnStopping(context.Background(), theWorkspace, "running-turn") }

			// Act
			if _, err := h.q.Submit(context.Background(), submission("t1", "also cover the edge case")); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			h.q.waitForClassifications()

			// Assert
			tc.assert(t, h)
		})
	}
}

func TestVerdictForAStoppingTurnNeverAsksTheModel(t *testing.T) {
	// Arrange
	h := newHarness(t)
	stopping(t, h)
	h.judge.verdict = afterToolCall

	// Act
	c, route := h.q.verdictFor(context.Background(), submission("t1", "also cover the edge case"), "running-turn", queueLog(t, h))

	// Assert
	if route != classifier.RouteQueue || c.Arm != wsm.ArmHoldForTurnEnd || c.Reason != stoppingReason {
		t.Fatalf("verdict = (%+v, %v), want held for the turn's end with the stopping reason", c, route)
	}
	if asked := askedCount(h); asked != 0 {
		t.Fatalf("asked %d times, want the model never asked", asked)
	}
}

func TestAnInterruptRegisteredBeforeTheKillWasConfirmedIsNotSentAgain(t *testing.T) {
	// Arrange: the interjection registered, then the user's kill confirmed.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	log := queueLog(t, h)
	sub := submission("t1", "stop and do this instead")
	if !h.q.registerInterjection(context.Background(), sub, "running-turn", log) {
		t.Fatal("registerInterjection refused, want it registered")
	}
	h.q.OnTurnStopping(context.Background(), theWorkspace, "running-turn")

	// Act
	h.q.sendInterrupt(context.Background(), sub, "running-turn", log)

	// Assert
	if killed := h.sender.killed(); len(killed) != 0 {
		t.Fatalf("killed = %v, want no second interrupt", killed)
	}
	if !logged(h.log.Records(), dlog.LevelInfo, opInterject, "the running turn is already stopping; the interrupt is not sent again, and its end delivers the prompt") {
		t.Fatalf("records = %+v, want the skipped interrupt at info", h.log.Records())
	}
}

func TestAReleaseWhileTheRunningTurnIsStopping(t *testing.T) {
	tests := []struct {
		name string
		hold func(t *testing.T, h *harness)
		turn string
	}{
		{
			name: "of a held prompt neither joins nor interrupts it",
			hold: func(t *testing.T, h *harness) {
				putHeld(t, h, wsm.HeldPrompt{Turn: "t1"})
			},
			turn: "t1",
		},
		{
			name: "of a held session act does not interrupt it",
			hold: func(t *testing.T, h *harness) {
				putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}})
			},
			turn: "a1",
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			stopping(t, h)
			tc.hold(t, h)

			// Act
			if err := h.q.Release(context.Background(), theWorkspace, idsTurn(tc.turn)); err != nil {
				t.Fatalf("Release: %v", err)
			}

			// Assert
			if killed := h.sender.killed(); len(killed) != 0 {
				t.Fatalf("killed = %v, want the stopping turn not interrupted again", killed)
			}
			if joins := h.sender.joins; len(joins) != 0 {
				t.Fatalf("joins = %v, want none", joins)
			}
			if !stillHeld(t, h, idsTurn(tc.turn)) {
				t.Fatalf("%s left the tray, want it held to run next", tc.turn)
			}
		})
	}
}

func TestAReleasedSessionActBehindAStoppingTurnIsNotSentToInterruptIt(t *testing.T) {
	// Arrange: the act's release reaches the interrupt path directly.
	h := newHarness(t)
	stopping(t, h)
	putHeld(t, h, wsm.HeldPrompt{Turn: "a1", Act: &wsm.HeldAct{Kind: wsm.ActModel, Value: "opus"}})
	held := h.db.hold("a1")
	d := h.q.lockDelivery(theWorkspace)

	// Act
	decision := h.q.releaseByInterrupt(context.Background(), d, held, "running-turn", queueLog(t, h))
	d.unlock()

	// Assert
	if decision.verdict != releaseWaits || decision.waitsFor != waitsForStoppingTurn {
		t.Fatalf("decision = %+v, want it waiting for the stopping turn to end", decision)
	}
	if killed := h.sender.killed(); len(killed) != 0 {
		t.Fatalf("killed = %v, want nothing interrupted again", killed)
	}
}

func TestAnArrivalWhileTheRunningTurnIsStoppingWaitsForItsEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	stopping(t, h)

	// Act
	got, err := h.q.Submit(context.Background(), notice("t1"))

	// Assert
	if err != nil || got.Delivered {
		t.Fatalf("Submit = (%+v, %v), want the arrival waiting", got, err)
	}
	if joins := h.sender.joins; len(joins) != 0 {
		t.Fatalf("joins = %v, want none", joins)
	}
	waitsUnder(t, h, "t1", wsm.WaitTurnEnd)
}
