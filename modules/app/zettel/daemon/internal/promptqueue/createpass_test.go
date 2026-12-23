package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// THE 2026-12-22 INCIDENT, deterministically: an agent's create prompt stood
// at the new workspace's cold gate as if the user had left it there, and the
// workspace sat idle. It is the agent's prompt, so it passes the gate
// (gatepass.go).

// agentCreated records that theSender's agent created the harness workspace.
func agentCreated(h *harness) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	record := h.db.workspaces[theWorkspace]
	creator := theSender
	record.RequestedBy = &creator
	h.db.workspaces[theWorkspace] = record
}

// createPrompt is a create's first prompt.
func createPrompt(turn ids.TurnID) Submission {
	sub := submission(turn, "do the work")
	sub.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED
	return sub
}

// heldCreatePromptRow records a create prompt already held on KIND, as a
// predecessor daemon or an earlier edge left it.
func heldCreatePromptRow(t *testing.T, h *harness, kind wsm.HoldKind) {
	t.Helper()
	if err := h.db.PutHeldPrompt(context.Background(), wsm.HeldPrompt{
		Workspace: theWorkspace, Turn: "t1", Said: userSaid("do the work"), Hold: &kind,
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED.String(), QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
}

// submitCreatePrompt submits a create prompt, failing the test on an error.
func submitCreatePrompt(t *testing.T, h *harness) {
	t.Helper()
	if _, err := h.q.Submit(context.Background(), createPrompt("t1")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
}

func TestAnAgentsCreatePromptAtAColdGateIsPassedAndSentOnceTheSessionIsUp(t *testing.T) {
	// Arrange: the new workspace's session is parked at its cold gate.
	h := newHarness(t)
	agentCreated(h)
	parkAtGate(h)
	called, answer := blockPasses(h)

	// Act
	submitCreatePrompt(t, h)

	// Assert: held at the gate with the pass running.
	<-called
	if !heldUnder(h, "t1", wsm.HoldReconnect) {
		t.Fatalf("t1 = %+v, want it held at the gate", h.db.hold("t1"))
	}

	// Act: the pass's compaction answers the gate and brings the session up.
	answered(t, h, GateSend)
	answerGate(h)
	answer <- gatePassAnswer{up: true}
	passesOfTheWorkspace(t, h, 1)
	h.q.ReleaseReconnectHolds(theWorkspace)

	// Assert
	if !started(h, "t1") {
		t.Fatalf("started = %v, t1 = %+v; want the create prompt sent", h.sender.started(), h.db.hold("t1"))
	}
}

func TestAUsersCreatePromptAtAColdGateWaitsForTheUsersAnswer(t *testing.T) {
	// Arrange: the user created the workspace.
	h := newHarness(t)
	parkAtGate(h)

	// Act
	submitCreatePrompt(t, h)

	// Assert: no pass, and it waits at the gate.
	passesOfTheWorkspace(t, h, 0)
	if !heldUnder(h, "t1", wsm.HoldReconnect) || started(h, "t1") {
		t.Fatalf("t1 = %+v, started = %v; want it waiting for the user's answer", h.db.hold("t1"), h.sender.started())
	}

	// Act: the user answers.
	answered(t, h, GateSend)
	answerGate(h)
	h.q.ReleaseReconnectHolds(theWorkspace)

	// Assert
	if !started(h, "t1") {
		t.Fatalf("started = %v, want the prompt sent once answered", h.sender.started())
	}
}

func TestAGateRaisedOverAHeldCreatePromptIsPassed(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
	}{
		{name: "the prompt's own revival parks at the gate", arrange: func(t *testing.T, h *harness) {
			h.noSession = true
			h.reviveHook = func() { parkAtGate(h) }
			submitCreatePrompt(t, h)
			h.waitRevivals()
		}},
		{name: "a session-up edge finds it already held at the gate", arrange: func(t *testing.T, h *harness) {
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
			parkAtGate(h)
			h.q.ReleaseReconnectHolds(theWorkspace)
		}},
		{name: "a lease change finds it already held at the gate", arrange: func(t *testing.T, h *harness) {
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
			parkAtGate(h)
			h.q.OnLeaseChanged(theWorkspace)
		}},
		{name: "the boot finds the gate standing", arrange: func(t *testing.T, h *harness) {
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
			parkAtGate(h)
			driveBoot(t, h)
		}},
		{name: "the boot finds no shim and revives into the gate", arrange: func(t *testing.T, h *harness) {
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
			h.noSession = true
			h.reviveHook = func() { parkAtGate(h) }
			driveBoot(t, h)
			h.waitRevivals()
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			agentCreated(h)

			// Act
			tt.arrange(t, h)

			// Assert
			passesOfTheWorkspace(t, h, 1)
			if !heldUnder(h, "t1", wsm.HoldReconnect) {
				t.Fatalf("t1 = %+v, want it held at the gate", h.db.hold("t1"))
			}
		})
	}
}

// driveBoot runs the boot's drive, failing the test on an error.
func driveBoot(t *testing.T, h *harness) {
	t.Helper()
	if err := h.q.DriveArrivalWaits(context.Background()); err != nil {
		t.Fatalf("DriveArrivalWaits: %v", err)
	}
}

func TestTheBootLeavesEveryOtherHeldPromptAlone(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
	}{
		{name: "a user's create prompt with no shim", arrange: func(t *testing.T, h *harness) {
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
			h.noSession = true
		}},
		{name: "an agent's create prompt on a session with a shim and no gate", arrange: func(t *testing.T, h *harness) {
			agentCreated(h)
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(t, h)

			// Act
			driveBoot(t, h)
			h.waitRevivals()

			// Assert
			passesOfTheWorkspace(t, h, 0)
			if h.revivals != 0 {
				t.Fatalf("revivals = %d, want none", h.revivals)
			}
		})
	}
}

func TestAFailedPassForACreatePromptTellsItsCreatorOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	agentCreated(h)
	parkAtGate(h)
	failed := errors.New("the compaction failed")
	h.gatePass.run = func(ids.WorkspaceID) (bool, error) { return false, failed }

	// Act
	submitCreatePrompt(t, h)
	passesOfTheWorkspace(t, h, 1)
	h.q.ReleaseReconnectHolds(theWorkspace)

	// Assert: the creator is told, the prompt waits, and no second pass runs.
	want := []toldPassFailed{{sender: theSender, ws: theWorkspace, cause: failed.Error()}}
	if got := h.gatePass.toldFailed(); !slices.Equal(got, want) {
		t.Fatalf("told = %+v, want %+v", got, want)
	}
	passesOfTheWorkspace(t, h, 1)
	if !heldUnder(h, "t1", wsm.HoldReconnect) {
		t.Fatalf("t1 = %+v, want it still held at the gate", h.db.hold("t1"))
	}
}

func TestAReadFailureOnTheCreatePassIsSurfaced(t *testing.T) {
	broken := errors.New("the registry read failed")
	// failSecondRead lets the workspace logger resolve and fails the read of
	// who created the workspace.
	failSecondRead := func(h *harness) {
		h.db.mu.Lock()
		defer h.db.mu.Unlock()
		h.db.workspaceReads, h.db.workspaceErrAfter, h.db.workspaceErrLate = 0, 1, broken
	}
	tests := []struct {
		name string
		op   string
		act  func(t *testing.T, h *harness)
	}{
		{name: "the tray's publish answers it", op: opGatePass, act: func(t *testing.T, h *harness) {
			failSecondRead(h)
			log, err := h.q.logger(context.Background(), theWorkspace)
			if err != nil {
				t.Fatalf("logger: %v", err)
			}
			if err := h.q.pushTray(context.Background(), theWorkspace, log); !errors.Is(err, broken) {
				t.Fatalf("pushTray = %v, want %v", err, broken)
			}
		}},
		{name: "the boot's drive records it", op: opGatePass, act: func(t *testing.T, h *harness) {
			failSecondRead(h)
			driveBoot(t, h)
		}},
		{name: "the boot's read of the held prompts answers it", op: opGatePass, act: func(t *testing.T, h *harness) {
			h.db.allHeldErr = broken
			if err := h.q.DriveArrivalWaits(context.Background()); !errors.Is(err, broken) {
				t.Fatalf("DriveArrivalWaits = %v, want %v", err, broken)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			agentCreated(h)
			heldCreatePromptRow(t, h, wsm.HoldReconnect)
			parkAtGate(h)

			// Act
			tt.act(t, h)

			// Assert
			passesOfTheWorkspace(t, h, 0)
			record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: tt.op})
			if !ok || !strings.Contains(fmt.Sprint(record.Context["cause"]), broken.Error()) {
				t.Fatalf("records = %+v, want the failure at ERROR with its cause", h.log.Records())
			}
		})
	}
}
