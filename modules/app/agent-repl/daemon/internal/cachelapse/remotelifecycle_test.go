package cachelapse

import (
	"context"
	"errors"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycle"
	"agent-repld/internal/lifecycle/remote"
	"agent-repld/internal/wsm"
)

// A WORKSPACE IN REMOTE CONTROL IS NEVER GATED, AND NEVER PARKED (owner ruling,
// 2026-11-27): at the instant its gate would be raised its session is
// compacted instead, and its keep-alives go out inside the live session.

func remoteProjected(t *testing.T) *harness {
	t.Helper()
	h := projectedHarness(t, visibleWorkspace())
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
	h.db.projected = map[ids.WorkspaceID]wsm.ProjectedColdGate{theWorkspace: {
		Workspace: theWorkspace, DueAt: h.clock.Now(), Cold: &conversationv1.SessionCold{ContextTokens: 120_000},
	}}
	return h
}

func TestRaiseGateCompactsARemoteControlWorkspaceInPlaceOfAGate(t *testing.T) {
	// Arrange
	h := remoteProjected(t)

	// Act
	h.keeper.raiseGate(context.Background(), theWorkspace, h.clock.Now())

	// Assert
	if len(h.raised) != 0 {
		t.Fatalf("raised = %v, want no gate for a workspace in remote control", h.raised)
	}
	if len(h.compacted) != 1 || h.compacted[0] != theWorkspace {
		t.Fatalf("compacted = %v, want the session compacted once", h.compacted)
	}
	if _, kept := h.db.projected[theWorkspace]; kept {
		t.Fatalf("projection kept after the compaction, want it retired")
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: "daemon.lifecycle.remote", Message: "compacted the session at its cache lapse, in place of a cold gate"}) {
		t.Fatalf("no INFO record of the compaction: %v", h.log.Records())
	}
}

func TestRaiseGateThatFailsToCompactARemoteControlWorkspaceIsLoggedAndAskedAgainShortly(t *testing.T) {
	// Arrange
	h := remoteProjected(t)
	h.compactErr = errors.New("summarizer refused")
	now := h.clock.Now()

	// Act
	h.keeper.raiseGate(context.Background(), theWorkspace, now)

	// Assert
	if !h.found(dlog.RecordQuery{Level: "error", Operation: "daemon.lifecycle.remote", Message: "the automatic compaction at a cache lapse failed; the session keeps its lapsed context"}) {
		t.Fatalf("no ERROR record of the failed compaction: %v", h.log.Records())
	}
	if !h.keeper.gateDue[theWorkspace].Equal(now.Add(BeatRetry)) {
		t.Fatalf("armed %v, want a retry at %v", h.keeper.gateDue[theWorkspace], now.Add(BeatRetry))
	}
	if len(h.raised) != 0 {
		t.Fatalf("raised = %v, want no gate beside a failed compaction", h.raised)
	}
}

func TestRaiseGateWithABusyRemoteControlSessionWaitsForTheNextProjection(t *testing.T) {
	// Arrange
	h := remoteProjected(t)
	h.compactErr = remote.ErrBusy

	// Act
	h.keeper.raiseGate(context.Background(), theWorkspace, h.clock.Now())

	// Assert
	if !h.found(dlog.RecordQuery{Level: "info", Operation: "daemon.lifecycle.remote", Message: "work runs on the session, so its compaction at the cache lapse waits; the shim states the cache again when the work ends"}) {
		t.Fatalf("no INFO record of the deferred compaction: %v", h.log.Records())
	}
	if h.found(dlog.RecordQuery{Level: "error", Operation: "daemon.lifecycle.remote"}) {
		t.Fatalf("a busy session was recorded as a failure: %v", h.log.Records())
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
	if len(h.raised) != 0 || len(h.compacted) != 0 {
		t.Fatalf("raised %v, compacted %v; want neither on an undecided lifecycle", h.raised, h.compacted)
	}
	if !h.found(dlog.RecordQuery{Level: "error", Operation: lifecycle.OpRegistry, Message: "could not read the workspace's standing, so its lifecycle is not decided"}) {
		t.Fatalf("the registry did not record the failure: %v", h.log.Records())
	}
	if !h.keeper.gateDue[theWorkspace].Equal(now.Add(BeatRetry)) {
		t.Fatalf("armed %v, want a retry at %v", h.keeper.gateDue[theWorkspace], now.Add(BeatRetry))
	}
}

func TestABeatJudgedLapsedInRemoteControlCompactsAndParksNothing(t *testing.T) {
	// Arrange
	h := dueHarness(t, skipped(&shimv1.SendKeepaliveSkipped{Reason: &shimv1.SendKeepaliveSkipped_CacheLapsed{CacheLapsed: &shimv1.SendKeepaliveSkippedCacheLapsed{LapsedAtMs: 1}}}))
	h.db.remote = map[ids.WorkspaceID]bool{theWorkspace: true}
	h.keeper.beats[theWorkspace] = now

	// Act
	h.keeper.beatsDue(context.Background())

	// Assert
	if len(h.compacted) != 1 || h.compacted[0] != theWorkspace {
		t.Fatalf("compacted = %v, want the lapsed session compacted once", h.compacted)
	}
	if len(h.coldDowns) != 0 {
		t.Fatalf("cold parks = %+v, want none for a workspace in remote control", h.coldDowns)
	}
}

func TestABeatJudgedLapsedOutOfRemoteControlParksAndCompactsNothing(t *testing.T) {
	// Arrange
	h := dueHarness(t, skipped(&shimv1.SendKeepaliveSkipped{Reason: &shimv1.SendKeepaliveSkipped_CacheLapsed{CacheLapsed: &shimv1.SendKeepaliveSkippedCacheLapsed{LapsedAtMs: 1}}}))
	h.keeper.beats[theWorkspace] = now

	// Act
	h.keeper.beatsDue(context.Background())

	// Assert
	if len(h.compacted) != 0 || len(h.coldDowns) != 1 {
		t.Fatalf("compacted %v, cold parks %+v; want the ordinary park alone", h.compacted, h.coldDowns)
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
