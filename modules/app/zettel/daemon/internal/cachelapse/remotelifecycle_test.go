package cachelapse

import (
	"context"
	"errors"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycle"
	"zettel/daemon/internal/wsm"
)

// A WORKSPACE IN REMOTE CONTROL IS NEVER GATED, NEVER PARKED AND NEVER
// COMPACTED (owner ruling, 2026-12-19): at the instant its gate would be raised
// its session is left as it is and the next remote prompt pays the cold read,
// and its keep-alives go out inside the live session.

func remoteProjected(t *testing.T) *harness {
	t.Helper()
	h := projectedHarness(t, visibleWorkspace())
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
	h.db.projected = map[ids.WorkspaceID]wsm.ProjectedColdGate{theWorkspace: {
		Workspace: theWorkspace, DueAt: h.clock.Now(), Cold: &conversationv1.SessionCold{ContextTokens: 120_000},
	}}
	return h
}

const lapseLeftMessage = "the remote-control session's cache lapsed; the session is left as it is and the next remote prompt pays the cold read"

func TestRaiseGateLeavesARemoteControlWorkspaceToPayItsColdRead(t *testing.T) {
	// Arrange
	h := remoteProjected(t)

	// Act
	h.keeper.raiseGate(context.Background(), theWorkspace, h.clock.Now())

	// Assert
	if len(h.raised) != 0 {
		t.Fatalf("raised = %v, want no gate for a workspace in remote control", h.raised)
	}
	if _, kept := h.db.projected[theWorkspace]; kept {
		t.Fatalf("projection kept after the lapse, want it retired")
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: "daemon.lifecycle.remote", Message: lapseLeftMessage}) {
		t.Fatalf("no INFO record of the lapse left as it is: %v", h.log.Records())
	}
	if h.found(dlog.RecordQuery{Level: "error"}) {
		t.Fatalf("an ERROR was recorded for a lapse left as it is: %v", h.log.Records())
	}
}

func TestRaiseGateOfAWorkspaceWhoseLifecycleCannotBeDecidedRaisesNothingAndRetries(t *testing.T) {
	// Arrange
	h := remoteProjected(t)
	h.db.remoteErr = errors.New("store unreachable")
	now := h.clock.Now()

	// Act
	h.keeper.raiseGate(context.Background(), theWorkspace, now)

	// Assert
	if len(h.raised) != 0 || h.found(dlog.RecordQuery{Operation: "daemon.lifecycle.remote", Message: lapseLeftMessage}) {
		t.Fatalf("raised %v; want no gate and no lapse record on an undecided lifecycle", h.raised)
	}
	if !h.found(dlog.RecordQuery{Level: "error", Operation: lifecycle.OpRegistry, Message: "could not read the workspace's standing, so its lifecycle is not decided"}) {
		t.Fatalf("the registry did not record the failure: %v", h.log.Records())
	}
	if !h.keeper.gateDue[theWorkspace].Equal(now.Add(BeatRetry)) {
		t.Fatalf("armed %v, want a retry at %v", h.keeper.gateDue[theWorkspace], now.Add(BeatRetry))
	}
}

func TestABeatJudgedLapsedInRemoteControlLeavesTheSessionAndParksNothing(t *testing.T) {
	// Arrange
	h := dueHarness(t, skipped(&shimv1.SendKeepaliveSkipped{Reason: &shimv1.SendKeepaliveSkipped_CacheLapsed{CacheLapsed: &shimv1.SendKeepaliveSkippedCacheLapsed{LapsedAtMs: 1}}}))
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
	h.keeper.beats[theWorkspace] = now

	// Act
	h.keeper.beatsDue(context.Background())

	// Assert
	if !h.found(dlog.RecordQuery{Level: "info", Operation: "daemon.lifecycle.remote", Message: lapseLeftMessage}) {
		t.Fatalf("no INFO record of the lapse left as it is: %v", h.log.Records())
	}
	if len(h.coldDowns) != 0 {
		t.Fatalf("cold parks = %+v, want none for a workspace in remote control", h.coldDowns)
	}
}

func TestABeatJudgedLapsedOutOfRemoteControlParksAndLeavesNothing(t *testing.T) {
	// Arrange
	h := dueHarness(t, skipped(&shimv1.SendKeepaliveSkipped{Reason: &shimv1.SendKeepaliveSkipped_CacheLapsed{CacheLapsed: &shimv1.SendKeepaliveSkippedCacheLapsed{LapsedAtMs: 1}}}))
	h.keeper.beats[theWorkspace] = now

	// Act
	h.keeper.beatsDue(context.Background())

	// Assert
	if h.found(dlog.RecordQuery{Operation: "daemon.lifecycle.remote", Message: lapseLeftMessage}) || len(h.coldDowns) != 1 {
		t.Fatalf("cold parks %+v; want the ordinary park alone", h.coldDowns)
	}
}

func TestABeatInRemoteControlIsSentInsideTheSessionAndStandsNothingDown(t *testing.T) {
	// Arrange
	h := dueHarness(t, sent())
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
	h.keeper.beats[theWorkspace] = now

	// Act
	h.keeper.beatsDue(context.Background())
	h.applyQueued()

	// Assert
	if h.shim.beats != 1 {
		t.Fatalf("beats = %d, want the keep-alive sent once on the live shim", h.shim.beats)
	}
	if len(h.restoring) != 0 || len(h.cycled) != 0 {
		t.Fatalf("restores %v, stand-downs %+v; want neither around a remote-control keep-alive", h.restoring, h.cycled)
	}
	if !h.keeper.answerKeepsUp[theWorkspace] {
		t.Fatal("the keep-alive's answer is awaited for a stand-down, want the session kept up after it")
	}
}

func TestABeatInRemoteControlWhoseLifecycleCannotBeDecidedIsRetried(t *testing.T) {
	// Arrange
	h := dueHarness(t, sent())
	h.db.remoteErr = errors.New("store unreachable")
	h.keeper.beats[theWorkspace] = now

	// Act
	h.keeper.beatsDue(context.Background())

	// Assert
	if h.shim.beats != 0 {
		t.Fatalf("beats = %d, want no keep-alive on an undecided lifecycle", h.shim.beats)
	}
	if got := h.keeper.beats[theWorkspace]; !got.Equal(now.Add(BeatRetry)) {
		t.Fatalf("retry = %v, want %v", got, now.Add(BeatRetry))
	}
}
