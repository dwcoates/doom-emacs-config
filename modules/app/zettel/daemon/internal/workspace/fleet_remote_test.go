package workspace

import (
	"context"
	"errors"
	"strings"
	"testing"
	"time"

	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// A WORKSPACE IN REMOTE CONTROL IS NEVER GATED (owner ruling, 2026-11-27) AND
// PAYS THE COLD READ (2026-12-19): the places the fleet stands a cold gate for
// an ordinary workspace answer the remote-control one with pay instead.

func inRemoteControl(f *fleetFixture, ws ids.WorkspaceID) {
	f.db.setRemote(ws, wsm.RemoteControl{On: true})
}

func TestAColdRefusalOfAWorkspaceInRemoteControlPaysInPlaceOfAGate(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	f.client.responses = []*shimv1.StartSessionResponse{coldResponse()}

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Start = %v, want the session up after the paying resume", err)
	}
	if len(f.client.requests) != 2 {
		t.Fatalf("starts = %d, want the refused resume and the paying one", len(f.client.requests))
	}
	remediation := f.client.requests[1].GetResume().GetColdRemediation()
	if remediation.GetPay() == nil || remediation.GetCompact() != nil {
		t.Fatalf("second start's remediation = %v, want pay and never a compaction", remediation)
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

func TestAPayingResumeRefusedColdAgainIsAnErrorWithNoGate(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	inRemoteControl(f, ws)
	f.client.responses = []*shimv1.StartSessionResponse{coldResponse(), coldResponse()}

	// Act
	err := f.fleet.Start(context.Background(), ws)

	// Assert
	if err == nil {
		t.Fatal("Start = nil, want the refused paying resume to fail the start")
	}
	if _, standing := f.fleet.ColdGate(ws); standing {
		t.Fatal("a cold gate stands for a workspace in remote control after a failed paying resume")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opRemoteLifecycle,
		Message: "the shim refused the remote-control workspace's paying resume as cold again, and the remote lifecycle has no cold gate to stand"}); !ok {
		t.Fatalf("records = %+v, want the invariant violation recorded at error", f.log.logger.Records())
	}
}

func TestRemoteControlTurnedOnAtAStandingGatePassesTheGateByPay(t *testing.T) {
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
		if answered.ws != ws || answered.answer.GetPay() == nil {
			t.Fatalf("answer = %+v, want a pay answer for %s", answered, ws)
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
		Message: "the cold gate could not be passed by pay for the workspace turned to remote control"}); !ok {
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
