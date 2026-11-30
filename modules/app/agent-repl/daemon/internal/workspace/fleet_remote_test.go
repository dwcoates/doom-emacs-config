package workspace

import (
	"context"
	"errors"
	"strings"
	"testing"
	"time"

	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycle/remote"
	"agent-repld/internal/wsm"
)

// A WORKSPACE IN REMOTE CONTROL IS NEVER GATED (owner ruling, 2026-11-27): the
// places the fleet stands a cold gate for an ordinary workspace compact the
// remote-control one by Haiku instead.

func inRemoteControl(f *fleetFixture, ws ids.WorkspaceID) {
	f.db.setRemote(ws, wsm.RemoteControl{On: true})
}

func TestAColdRefusalOfAWorkspaceInRemoteControlIsCompactedInPlaceOfAGate(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	f.client.responses = []*shimv1.StartSessionResponse{coldResponse()}

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Start = %v, want the session up after the compaction", err)
	}
	if len(f.client.requests) != 2 {
		t.Fatalf("starts = %d, want the refused resume and the compacting one", len(f.client.requests))
	}
	remediation := f.client.requests[1].GetResume().GetColdRemediation()
	if remediation.GetCompact() == nil || remediation.GetCompact().GetModel().GetName() == "" {
		t.Fatalf("second start's remediation = %v, want the default summarizer's compaction", remediation)
	}
	if _, standing := f.fleet.ColdGate(ws); standing {
		t.Fatal("a cold gate stands for a workspace in remote control")
	}
	if _, recorded := f.db.gates[ws]; recorded {
		t.Fatal("a cold gate was recorded for a workspace in remote control")
	}
}

func TestAColdRefusalOfAnOrdinaryWorkspaceStillRaisesItsGate(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	f.client.responses = []*shimv1.StartSessionResponse{coldResponse()}

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Start = %v, want the start parked at its gate", err)
	}
	if _, standing := f.fleet.ColdGate(ws); !standing {
		t.Fatal("no gate stands for an ordinary workspace the shim refused cold")
	}
	if len(f.client.requests) != 1 {
		t.Fatalf("starts = %d, want the one refused resume", len(f.client.requests))
	}
}

func TestACompactingResumeRefusedColdAgainIsAnErrorWithNoGate(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	f.client.responses = []*shimv1.StartSessionResponse{coldResponse(), coldResponse()}

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err == nil {
		t.Fatal("Start = nil, want the refused compacting resume to fail the start")
	}
	if _, standing := f.fleet.ColdGate(ws); standing {
		t.Fatal("a cold gate stands for a workspace in remote control after a failed compaction")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opRemoteLifecycle,
		Message: "the shim refused the remote-control workspace's compacting resume as cold again, and the remote lifecycle has no cold gate to stand"}); !ok {
		t.Fatalf("records = %+v, want the invariant violation recorded at error", f.log.logger.Records())
	}
}

func TestACompactionInSessionAnswersBusyWhileATurnRuns(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}
	turn := ids.TurnID("turn-1")
	f.watcher.turn = &turn
	spawned := len(f.supervisor.spawns)

	// Act
	err := f.fleet.CompactInSession(context.Background(), ws, projectedCold())

	// Assert
	if !errors.Is(err, remote.ErrBusy) {
		t.Fatalf("CompactInSession = %v, want ErrBusy beside a turn in flight", err)
	}
	if len(f.supervisor.spawns) != spawned || !f.fleet.Live(ws) {
		t.Fatalf("spawns %d (were %d), live %v; want the busy session left as it was", len(f.supervisor.spawns), spawned, f.fleet.Live(ws))
	}
}

func TestACompactionInSessionAnswersBusyWhileTheVendorIsBusy(t *testing.T) {
	// Arrange: no turn and no live work, but the vendor states itself busy,
	// as the shim does while a vendor-error retry is owed.
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}
	f.watcher.vendorBusy = true
	spawned := len(f.supervisor.spawns)

	// Act
	err := f.fleet.CompactInSession(context.Background(), ws, projectedCold())

	// Assert
	if !errors.Is(err, remote.ErrBusy) {
		t.Fatalf("CompactInSession = %v, want ErrBusy beside a busy vendor", err)
	}
	if len(f.supervisor.spawns) != spawned || !f.fleet.Live(ws) {
		t.Fatalf("spawns %d (were %d), live %v; want the busy session left as it was", len(f.supervisor.spawns), spawned, f.fleet.Live(ws))
	}
}

func TestACompactionInSessionReplacesTheShimWithOneThatResumesCompacted(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}
	starts := len(f.client.requests)

	// Act
	err := f.fleet.CompactInSession(context.Background(), ws, projectedCold())

	// Assert
	if err != nil {
		t.Fatalf("CompactInSession = %v, want the session compacted", err)
	}
	if len(f.client.requests) != starts+1 {
		t.Fatalf("starts = %d (were %d), want one compacting resume", len(f.client.requests), starts)
	}
	last := f.client.requests[len(f.client.requests)-1]
	if last.GetResume().GetVendorSessionId() != "vendor-1" || last.GetResume().GetColdRemediation().GetCompact() == nil {
		t.Fatalf("last start = %v, want a resume of vendor-1 carrying the compaction", last)
	}
	if !f.fleet.Live(ws) {
		t.Fatal("the workspace holds no live session after its compaction")
	}
	if _, standing := f.fleet.ColdGate(ws); standing {
		t.Fatal("a cold gate stands after an automatic compaction")
	}
	if term, ok := f.db.terminals[ws]; ok && term.Kind == wsm.TerminalParked {
		t.Fatalf("terminal = %+v, want no park recorded for a workspace in remote control", term)
	}
}

func TestACompactionInSessionOfAWorkspaceWithNoRecordedConversationDoesNothing(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	inRemoteControl(f, ws.ID)

	// Act
	err := f.fleet.CompactInSession(context.Background(), ws.ID, projectedCold())

	// Assert
	if err != nil || len(f.client.requests) != 0 {
		t.Fatalf("CompactInSession = %v after %d starts, want nothing done", err, len(f.client.requests))
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opRemoteLifecycle,
		Message: "the remote-control workspace has no recorded conversation to compact"}); !ok {
		t.Fatalf("records = %+v, want the absence recorded", f.log.logger.Records())
	}
}

func TestACompactionInSessionWhoseSessionReadFailsIsRefused(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	f.db.sessionErr = errFake

	// Act
	err := f.fleet.CompactInSession(context.Background(), ws, projectedCold())

	// Assert
	if err == nil {
		t.Fatal("CompactInSession = nil, want the unreadable session surfaced")
	}
}

func TestRemoteControlTurnedOnAtAStandingGatePassesTheGateByCompaction(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := parkAtColdGate(t, f)

	// Act
	err := f.fleet.putRemoteControlInForce(context.Background(), f.log.logger, ws, true, dlog.Context{})
	f.fleet.DrainStarts(time.Minute)

	// Assert
	if err != nil {
		t.Fatalf("putRemoteControlInForce = %v, want the gate passed", err)
	}
	select {
	case answered := <-f.paid:
		if answered.ws != ws || answered.answer.GetCompact() == nil {
			t.Fatalf("answer = %+v, want a compact answer for %s", answered, ws)
		}
	default:
		t.Fatal("the standing gate was not answered when remote control turned on")
	}
}

func TestRemoteControlTurnedOnAtAStandingGateThatCannotBePassedIsLogged(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := parkAtColdGate(t, f)
	f.payErr = errFake

	// Act
	_ = f.fleet.putRemoteControlInForce(context.Background(), f.log.logger, ws, true, dlog.Context{})
	f.fleet.DrainStarts(time.Minute)

	// Assert
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opRemoteControl,
		Message: "the cold gate could not be passed by compaction for the workspace turned to remote control"}); !ok {
		t.Fatalf("records = %+v, want the failed pass recorded at error", f.log.logger.Records())
	}
}

func TestRemoteControlTurnedOffAtAStandingGateLeavesTheGateStanding(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := parkAtColdGate(t, f)

	// Act
	err := f.fleet.putRemoteControlInForce(context.Background(), f.log.logger, ws, false, dlog.Context{})
	f.fleet.DrainStarts(time.Minute)

	// Assert
	if err != nil {
		t.Fatalf("putRemoteControlInForce = %v, want nothing asked", err)
	}
	if _, standing := f.fleet.ColdGate(ws); !standing {
		t.Fatal("the gate was retired by remote control turning off")
	}
	select {
	case answered := <-f.paid:
		t.Fatalf("the gate was answered %+v by remote control turning off", answered)
	default:
	}
}

func TestTheEndOfARemoteControlWorkspacesShimIsNoPark(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Act
	err := f.fleet.Stop(context.Background(), ws, false)

	// Assert
	if err != nil {
		t.Fatalf("Stop = %v", err)
	}
	if term, ok := f.db.terminals[ws]; ok && term.Kind == wsm.TerminalParked {
		t.Fatalf("terminal = %+v, want no park recorded for a workspace in remote control", term)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info",
		Message: "the workspace's remote control is on, so the end of its shim is no park; it is started again at the next boot or deploy"}); !ok {
		t.Fatalf("records = %+v, want the unrecorded park stated", f.log.logger.Records())
	}
}

func TestTheEndOfAnOrdinaryWorkspacesShimIsAPark(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Act
	err := f.fleet.Stop(context.Background(), ws, false)

	// Assert
	if err != nil {
		t.Fatalf("Stop = %v", err)
	}
	if term, ok := f.db.terminals[ws]; !ok || term.Kind != wsm.TerminalParked {
		t.Fatalf("terminal = %+v (%v), want the park recorded", term, ok)
	}
}

func TestAStartOfAWorkspaceInRemoteControlRetiresAGateAnEarlierBuildRecorded(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	f.db.gates[ws] = wsm.ColdGateRecord{VendorSessionID: "vendor-1", Cold: projectedCold()}
	inRemoteControl(f, ws)

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Start = %v, want the session up", err)
	}
	if _, recorded := f.db.gates[ws]; recorded {
		t.Fatal("the recorded gate stands, want it retired for a workspace in remote control")
	}
	if _, standing := f.fleet.ColdGate(ws); standing {
		t.Fatal("a cold gate stands for a workspace in remote control")
	}
	if len(f.client.requests) != 1 {
		t.Fatalf("starts = %d, want the session started through the shim", len(f.client.requests))
	}
}

func TestAStartOfAWorkspaceWhoseLifecycleCannotBeDecidedIsRefused(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	f.db.remoteErr = errFake

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("Start = %v, want the unreadable mode surfaced", err)
	}
	if len(f.client.requests) != 0 {
		t.Fatalf("starts = %d, want none on an undecided lifecycle", len(f.client.requests))
	}
}

// parkedByAnEarlierBuild records the park an older build's drain wrote for WS
// past the one entry that now refuses it for a workspace in remote control.
func parkedByAnEarlierBuild(f *fleetFixture, ws ids.WorkspaceID) {
	park := wsm.SessionTerminal{Kind: wsm.TerminalParked, Detail: "idle", At: fixedNow}
	session := f.db.sessions[ws]
	session.Terminal = &park
	f.db.sessions[ws] = session
	f.db.terminals[ws] = park
}

func TestAStartOfAWorkspaceInRemoteControlRetiresAParkAnEarlierBuildRecorded(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	parkedByAnEarlierBuild(f, ws)

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Start = %v, want the session up", err)
	}
	if len(f.db.retireParks) == 0 || f.db.retireParks[0] != (retireParkCall{ws: ws}) {
		t.Fatalf("retires = %+v, want the park retired before any read of the remote-control mode", f.db.retireParks)
	}
	standing, err := f.db.Standing(context.Background(), ws)
	if err != nil {
		t.Fatalf("Standing = %v, want the park retired", err)
	}
	if _, ok := standing.(wsm.StandingLiveRemote); !ok {
		t.Fatalf("standing = %v, want live_remote", standing)
	}
	if len(f.client.requests) != 1 {
		t.Fatalf("starts = %d, want the session started through the shim", len(f.client.requests))
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{
		Level: dlog.LevelInfo, Operation: opBringUp,
		Message: "the start retired the park an earlier build recorded; a workspace in remote control never parks",
	}); !ok {
		t.Fatalf("records = %+v, want the retire recorded", f.log.logger.Records())
	}
}

func TestAStartWhoseParkRetireFailsIsRefused(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	parkedByAnEarlierBuild(f, ws)
	f.db.retireParkErr = errFake

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("Start = %v, want the store's error surfaced", err)
	}
	if want := `start session for "` + string(ws) + `": `; err == nil || !strings.HasPrefix(err.Error(), want) {
		t.Fatalf("Start = %v, want it wrapped as %q", err, want)
	}
	if len(f.client.requests) != 0 {
		t.Fatalf("starts = %d, want none when the park could not be retired", len(f.client.requests))
	}
}
