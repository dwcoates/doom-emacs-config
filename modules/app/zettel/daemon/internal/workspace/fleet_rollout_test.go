package workspace

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"fmt"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/shimsocket"
	"zettel/daemon/internal/wsm"
)

func TestWorkspaceFleetTransitionsRecordTheirBeforeAndAfter(t *testing.T) {
	tests := []struct {
		name   string
		state  string
		before any
		after  any
		act    func(*testing.T, *fleetFixture, ids.WorkspaceID)
	}{
		{
			name: "a replacement advances the shim generation", state: "shim_generation", before: 0, after: 1,
			act: func(_ *testing.T, f *fleetFixture, ws ids.WorkspaceID) { f.fleet.freshSocketPath(ws) },
		},
		{
			name: "a session enters the live fleet", state: "session_live", before: false, after: true,
			act: func(_ *testing.T, f *fleetFixture, ws ids.WorkspaceID) { f.fleet.remember(ws, &live{client: f.client}) },
		},
		{
			name: "an answered cold gate retires", state: "cold_gate_standing", before: true, after: false,
			act: func(_ *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
				f.fleet.coldGates[ws] = coldGate{served: ServedColdGate{VendorSessionID: "vendor-1"}}
				f.fleet.TakeColdGate(ws, "vendor-1")
			},
		},
		{
			name: "a session leaves the live fleet", state: "session_live", before: true, after: false,
			act: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
				f.fleet.remember(ws, &live{client: f.client})
				if err := f.fleet.Stop(context.Background(), ws, true); err != nil {
					t.Fatalf("Stop: %v", err)
				}
			},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1").ID
			beforeRecords := len(f.log.logger.Records())

			// Act.
			tt.act(t, f, ws)

			// Assert.
			for _, record := range f.log.logger.Records()[beforeRecords:] {
				if record.Level == "debug" && record.Operation == "daemon.workspace.state_transition" &&
					record.Context["workspace"] == string(ws) && record.Context["state"] == tt.state &&
					reflect.DeepEqual(record.Context["before"], tt.before) && reflect.DeepEqual(record.Context["after"], tt.after) {
					return
				}
			}
			t.Fatalf("records = %+v, want %s before=%v after=%v", f.log.logger.Records()[beforeRecords:], tt.state, tt.before, tt.after)
		})
	}
}

func TestFleetLifecycleEdgesRecordTheirCompletionAtInfo(t *testing.T) {
	tests := []struct {
		name      string
		operation string
		message   string
		act       func(*fleetFixture, ids.WorkspaceID) error
	}{
		{
			name: "an inert replacement finishes prelaunching", operation: opFleetRollout,
			message: "the replacement shim is prelaunched and inert",
			act: func(f *fleetFixture, ws ids.WorkspaceID) error {
				_, err := f.fleet.Prelaunch(context.Background(), ws)
				return err
			},
		},
		{
			name: "a replacement client finishes installing", operation: opFleetRollout,
			message: "installed the replacement shim client",
			act: func(f *fleetFixture, ws ids.WorkspaceID) error {
				return f.fleet.Install(context.Background(), ws, f.client)
			},
		},
		{
			name: "a live session finishes hibernating", operation: opFleetRollout,
			message: "hibernated the workspace session",
			act: func(f *fleetFixture, ws ids.WorkspaceID) error {
				f.fleet.remember(ws, &live{client: f.client})
				_, err := f.fleet.Hibernate(context.Background(), ws)
				return err
			},
		},
		{
			name: "a live session finishes stopping", operation: opBringUp,
			message: "stopped the workspace session",
			act: func(f *fleetFixture, ws ids.WorkspaceID) error {
				f.fleet.remember(ws, &live{client: f.client})
				return f.fleet.Stop(context.Background(), ws, true)
			},
		},
		{
			name: "a cold session finishes parking", operation: opBringUp,
			message: "the session is parked at its cold gate",
			act: func(f *fleetFixture, ws ids.WorkspaceID) error {
				f.db.sessions[ws] = wsm.Session{Workspace: ws, VendorSessionID: "vendor-1"}
				f.client.response = coldResponse()
				return f.fleet.Start(context.Background(), ws)
			},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1").ID
			before := len(f.log.logger.Records())

			// Act.
			if err := tt.act(f, ws); err != nil {
				t.Fatalf("lifecycle act: %v", err)
			}

			// Assert.
			for _, record := range f.log.logger.Records()[before:] {
				if record.Level == "info" && record.Operation == tt.operation && record.Message == tt.message &&
					record.Context["workspace"] == string(ws) {
					return
				}
			}
			t.Fatalf("records = %+v, want INFO %s %q for %s", f.log.logger.Records()[before:], tt.operation, tt.message, ws)
		})
	}
}

// TestFreeReportsAWorkspaceWithNoSessionFree covers the lease holder's wait on
// a hibernated workspace: there is nothing in flight to wait for.
func TestFreeReportsAWorkspaceWithNoSessionFree(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)

	// Act
	free := f.fleet.Free("ws-1")

	// Assert
	if !free {
		t.Fatal("Free reported a workspace with no session busy, want free")
	}
}

// TestAwaitFreeReturnsAtOnceForAWorkspaceWithNoSession covers the same fact on
// the blocking side: the wait must not hang forever on a session-less
// workspace.
func TestAwaitFreeReturnsAtOnceForAWorkspaceWithNoSession(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)

	// Act
	err := f.fleet.AwaitFree(context.Background(), "ws-1")

	// Assert
	if err != nil {
		t.Fatalf("AwaitFree on a session-less workspace = %v, want nil", err)
	}
}

// TestOccupyReportsAWorkspaceWithNoSession covers the merge on a workspace
// whose session is down: there is no process to occupy, and that is legal.
func TestOccupyReportsAWorkspaceWithNoSession(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)

	// Act
	_, ok, err := f.fleet.Occupy("ws-1", "merge")

	// Assert
	if err != nil {
		t.Fatalf("Occupy = error %v, want a clean false", err)
	}
	if ok {
		t.Fatal("Occupy took an occupancy on a workspace with no session")
	}
}

// TestCaptureDisplacedReportsNothingInFlight covers the ordinary merge: no
// turn was running, so nothing was displaced.
func TestCaptureDisplacedReportsNothingInFlight(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)

	// Act
	_, captured, err := f.fleet.CaptureDisplaced(context.Background(), "ws-1")

	// Assert
	if err != nil {
		t.Fatalf("CaptureDisplaced = error %v, want a clean false", err)
	}
	if captured {
		t.Fatal("CaptureDisplaced captured a turn on a workspace with no session")
	}
}

// TestCaptureDisplacedEndsOnlyTheTurn covers a merge admitted over a running
// user turn. The turn is marked displaced BEFORE it is ended, and it is ended
// UNFORCED: the user asked for a merge, never for the turn's detached work to
// stop. Every failure is recorded through the fleet's own logger or returned.
func TestCaptureDisplacedEndsOnlyTheTurn(t *testing.T) {
	const ws, turn = ids.WorkspaceID("ws-1"), ids.TurnID("turn-1")
	record := wsm.Turn{ID: turn, Workspace: ws, Text: "keep going"}
	tests := []struct {
		name         string
		openTurns    []wsm.Turn
		openTurnsErr error
		putTurnErr   error
		killTurnErr  error
		wantCaptured bool
		wantErr      string
		wantMarked   bool
		wantKills    int
		wantLevel    string
		wantMsg      string
		wantCause    any
	}{
		{
			name: "the turn is marked and ended unforced", openTurns: []wsm.Turn{record},
			wantCaptured: true, wantMarked: true, wantKills: 1,
			wantLevel: "debug", wantMsg: "captured the displaced turn",
		},
		{
			name: "a refused kill leaves the turn captured", openTurns: []wsm.Turn{record},
			killTurnErr:  errors.New("the shim would not answer"),
			wantCaptured: true, wantMarked: true, wantKills: 1,
			wantLevel: "warn", wantMsg: "the displaced turn could not be ended", wantCause: "the shim would not answer",
		},
		{
			name: "a kill that finds the turn already ended leaves the turn captured", openTurns: []wsm.Turn{record},
			killTurnErr:  &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNoTurnOpen, Detail: "no turn is open"},
			wantCaptured: true, wantMarked: true, wantKills: 1,
			wantLevel: "info", wantMsg: "the displaced turn had already ended when the kill landed",
			wantCause: "shim KillTurn refused: no_turn_open: no turn is open",
		},
		{
			name: "a kill the shim's stand-down cut leaves the turn captured", openTurns: []wsm.Turn{record},
			killTurnErr:  fmt.Errorf("%w: %w", shimclient.ErrStandDownOrdered, &ShimRefusal{Verb: "KillTurn", Arm: "query_dead", Detail: "Query closed before response received"}),
			wantCaptured: true, wantMarked: true, wantKills: 1,
			wantLevel: "info", wantMsg: "the displaced turn's shim went under the kill; its session ends with it",
			wantCause: "the shim was stood down by this daemon: shim KillTurn refused: query_dead: Query closed before response received",
		},
		{
			name:         "an unreadable record captures and ends nothing",
			openTurnsErr: errors.New("the store is down"),
			wantErr:      "the store is down",
		},
		{
			name: "an unwritable mark ends nothing", openTurns: []wsm.Turn{record},
			putTurnErr: errors.New("the store is read-only"),
			wantErr:    "the store is read-only",
		},
		{
			name:      "a turn with no durable record is left running",
			wantLevel: "warn", wantMsg: "the in-flight turn has no open durable record to displace",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			f.db.openTurns = tt.openTurns
			f.db.openTurnsErr = tt.openTurnsErr
			f.db.putTurnErr = tt.putTurnErr
			f.client.killTurnErr = tt.killTurnErr
			inFlight := turn
			f.fleet.remember(ws, &live{client: f.client, watcher: &fakeWatcher{turn: &inFlight}})

			// Act
			got, captured, err := f.fleet.CaptureDisplaced(context.Background(), ws)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("CaptureDisplaced = error %v, want one carrying %q", err, tt.wantErr)
				}
			} else if err != nil {
				t.Fatalf("CaptureDisplaced = error %v, want none", err)
			}
			if captured != tt.wantCaptured {
				t.Fatalf("captured = %v, want %v", captured, tt.wantCaptured)
			}
			if tt.wantCaptured && (got != Displaced{Turn: turn, Text: "keep going"}) {
				t.Fatalf("displaced = %+v, want the in-flight turn and its text", got)
			}
			marked := len(f.db.putTurns) == 1 && f.db.putTurns[0].ID == turn && f.db.putTurns[0].Displaced
			if marked != tt.wantMarked {
				t.Fatalf("durable marks = %+v, want marked=%v", f.db.putTurns, tt.wantMarked)
			}
			if len(f.client.killTurns) != tt.wantKills {
				t.Fatalf("KillTurn requests = %d, want %d", len(f.client.killTurns), tt.wantKills)
			}
			for _, req := range f.client.killTurns {
				if req.GetForce() {
					t.Fatal("the displaced turn's KillTurn was forced, want an unforced kill that spares its detached work")
				}
				if req.GetTurn().GetValue() != string(turn) {
					t.Fatalf("KillTurn turn = %q, want %q", req.GetTurn().GetValue(), turn)
				}
			}
			if tt.wantMsg == "" {
				return
			}
			for _, r := range f.log.logger.Records() {
				if r.Level == tt.wantLevel && r.Operation == opFleetRollout && r.Message == tt.wantMsg &&
					r.Context["turn"] == string(turn) && (tt.wantCause == nil || r.Context["cause"] == tt.wantCause) {
					return
				}
			}
			t.Fatalf("records = %+v, want %s %q", f.log.logger.Records(), tt.wantLevel, tt.wantMsg)
		})
	}
}

// TestCaptureDisplacedReportsNothingWhenNoTurnIsInFlight covers a live session
// that is idle: nothing is read, marked or ended.
func TestCaptureDisplacedReportsNothingWhenNoTurnIsInFlight(t *testing.T) {
	// Arrange
	const ws = ids.WorkspaceID("ws-1")
	f := newFleetFixture(t)
	f.db.openTurns = []wsm.Turn{{ID: "turn-1", Workspace: ws, Text: "keep going"}}
	f.fleet.remember(ws, &live{client: f.client, watcher: &fakeWatcher{}})

	// Act
	_, captured, err := f.fleet.CaptureDisplaced(context.Background(), ws)

	// Assert
	if err != nil || captured {
		t.Fatalf("CaptureDisplaced = (captured %v, error %v), want a clean false", captured, err)
	}
	if len(f.db.putTurns) != 0 || len(f.client.killTurns) != 0 {
		t.Fatalf("marks %+v, kills %d, want nothing marked or ended on an idle session", f.db.putTurns, len(f.client.killTurns))
	}
}

// TestRaiseColdGateRefusesWithoutColdFacts covers the gate with nothing to
// draw: the shim's own numbers are what the card shows.
func TestRaiseColdGateRefusesWithoutColdFacts(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)

	// Act
	err := f.fleet.RaiseColdGate(context.Background(), "ws-1", nil)

	// Assert
	if err == nil {
		t.Fatal("RaiseColdGate accepted a gate with no cold facts")
	}
}

func TestAwaitFactsAnswersAtOnceForAWorkspaceWithNoWatcher(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.fleet.remember(ws.ID, &live{client: f.client})

	// Act.
	err := f.fleet.AwaitFacts(context.Background(), ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("AwaitFacts with no watcher = %v, want nil: there is no conversation to announce", err)
	}
}

func TestAwaitFactsSurfacesTheWatchersRefusal(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: &fakeWatcher{factsErr: errFake}})

	// Act.
	err := f.fleet.AwaitFacts(context.Background(), ws.ID)

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("AwaitFacts = %v, want the watcher's refusal surfaced", err)
	}
}

func TestColdGateStandingAnswersTheRaisedGatesFacts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	cold := &conversationv1.SessionCold{ContextTokens: 123456}
	if err := f.fleet.RaiseColdGate(context.Background(), ws.ID, cold); err != nil {
		t.Fatalf("RaiseColdGate: %v", err)
	}

	// Act.
	got, standing := f.fleet.ColdGateStanding(ws.ID)

	// Assert.
	if !standing || got.GetContextTokens() != 123456 {
		t.Fatalf("ColdGateStanding = (%v, %v), want the raised gate's facts", got, standing)
	}
}

func TestAtColdGate(t *testing.T) {
	tests := []struct {
		name  string
		raise bool
		want  bool
	}{
		{name: "a raised gate stands", raise: true, want: true},
		{name: "no gate was raised", raise: false, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if tt.raise {
				if err := f.fleet.RaiseColdGate(context.Background(), ws.ID, &conversationv1.SessionCold{ContextTokens: 1}); err != nil {
					t.Fatalf("RaiseColdGate: %v", err)
				}
			}

			// Act.
			got := f.fleet.AtColdGate(ws.ID)

			// Assert.
			if got != tt.want {
				t.Fatalf("AtColdGate = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestColdGateStandingAnswersFalseWithNoGate(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	_, standing := f.fleet.ColdGateStanding(ws.ID)

	// Assert.
	if standing {
		t.Fatal("ColdGateStanding reports a gate nobody raised")
	}
}

func TestAdoptParkedRaisesTheGateAndStandsTheAdoptedShimDown(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", HostSessionID: "host-1"}
	cold := &conversationv1.SessionCold{ContextTokens: 123456}

	// Act.
	if _, err := f.fleet.AdoptParked(context.Background(), ws.ID, cold); err != nil {
		t.Fatalf("AdoptParked: %v", err)
	}
	if !f.fleet.DrainStarts(time.Minute) {
		t.Fatal("the fleet's detached stand-down did not finish")
	}

	// Assert.
	if gate, standing := f.fleet.ColdGate(ws.ID); !standing || gate.VendorSessionID != "vendor-1" {
		t.Fatalf("ColdGate = (%+v, %v), want the carried gate raised on the parked conversation", gate, standing)
	}
	if _, held := f.fleet.Client(ws.ID); held {
		t.Fatal("the adopted shim is still held, want it stood down: a gate runs no shim")
	}
	if !slices.Equal(f.shimLife.standDowns, []string{"w1 cold_gate"}) {
		t.Fatalf("stand-downs = %v, want the adopted shim stood down once for its gate", f.shimLife.standDowns)
	}
}

func TestStandDownInertStandsDownTheListeningSurvivor(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.socketState = shimsocket.StateLive

	// Act.
	pid, stood, err := f.fleet.StandDownInert(context.Background(), ws.ID)

	// Assert.
	_, held := f.fleet.Client(ws.ID)
	if err != nil || !stood || pid != f.client.pid || held || !slices.Equal(f.shimLife.standDowns, []string{"w1 handover"}) {
		t.Fatalf("StandDownInert = (%d, %v, %v) holding %v, stand-downs %v; want the survivor adopted and stood down", pid, stood, err, held, f.shimLife.standDowns)
	}
}

func TestStandDownInertStandsNothingDownWhenNoShimListens(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	_, stood, err := f.fleet.StandDownInert(context.Background(), ws.ID)

	// Assert.
	if _, held := f.fleet.Client(ws.ID); err != nil || stood || held || len(f.shimLife.standDowns) != 0 {
		t.Fatalf("StandDownInert = (%v, %v) holding %v, stand-downs %v; want nothing held or stood down for an absent listener", stood, err, held, f.shimLife.standDowns)
	}
}

func TestStandDownInertRefusesASocketItCannotProbe(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.socketState = shimsocket.StateUndetermined
	f.socketErr = errors.New("arranged: the probe failed")

	// Act.
	_, stood, err := f.fleet.StandDownInert(context.Background(), ws.ID)

	// Assert.
	if err == nil || stood || len(f.shimLife.standDowns) != 0 {
		t.Fatalf("StandDownInert = (%v, %v), stand-downs %v; want an undetermined socket refused, never read as absent", stood, err, f.shimLife.standDowns)
	}
}

func TestStandDownInertSurfacesAFailedAdoption(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.socketState = shimsocket.StateLive
	f.supervisor.adoptErr = errors.New("arranged: the dial failed")

	// Act.
	_, stood, err := f.fleet.StandDownInert(context.Background(), ws.ID)

	// Assert.
	if _, held := f.fleet.Client(ws.ID); err == nil || stood || held || len(f.shimLife.standDowns) != 0 {
		t.Fatalf("StandDownInert = (%v, %v) holding %v, stand-downs %v; want the failed adoption surfaced and nothing stood down", stood, err, held, f.shimLife.standDowns)
	}
}

// TestStandDownInertLeavesTheSessionThisDaemonStartedServing pins the
// 0.573.1 handover (2026-11-25 13:10:44): the takeover judged a merge
// workspace to run nothing, a merge's pick then started its session, and the
// stand-down that followed the adoption stopped the pick's shim under its
// ForkSession. A client the fleet holds is this daemon's own, never the
// survivor.
func TestStandDownInertLeavesTheSessionThisDaemonStartedServing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	f.socketState = shimsocket.StateLive

	// Act.
	_, stood, err := f.fleet.StandDownInert(context.Background(), ws.ID)

	// Assert.
	_, held := f.fleet.Client(ws.ID)
	if err != nil || stood || !held || len(f.shimLife.standDowns) != 0 {
		t.Fatalf("StandDownInert = (%v, %v) holding %v, stand-downs %v; want the started session left serving", stood, err, held, f.shimLife.standDowns)
	}
	left := dlog.FilterRecords(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opFleetRollout, Message: "the workspace's shim is this daemon's own; it is no inert survivor and keeps serving"})
	if len(left) != 1 || left[0].Context["shim_pid"] != f.client.pid {
		t.Fatalf("records of the session left serving = %+v, want one naming its shim", left)
	}
}

// TestStandDownInertWaitsOutAStartUnderWay pins the window before a start
// holds its shim: the spawned shim already listens on the workspace's socket,
// and a stand-down that did not wait on the start gate would adopt it as the
// survivor and stop it.
func TestStandDownInertWaitsOutAStartUnderWay(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	type answer struct {
		stood bool
		err   error
	}
	answered := make(chan answer, 1)
	f.supervisor.onSpawn = func() {
		f.supervisor.onSpawn = nil
		f.socketState = shimsocket.StateLive
		go func() {
			_, stood, err := f.fleet.StandDownInert(context.Background(), ws.ID)
			answered <- answer{stood, err}
		}()
	}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	got := <-answered

	// Assert.
	_, held := f.fleet.Client(ws.ID)
	if got.err != nil || got.stood || !held || len(f.shimLife.standDowns) != 0 {
		t.Fatalf("StandDownInert = (%v, %v) holding %v, stand-downs %v; want the started session left serving", got.stood, got.err, held, f.shimLife.standDowns)
	}
}

func TestAdoptParkedServesTheCompactMenuForAWorkAccount(t *testing.T) {
	// Arrange: the parked session lives under the work account.
	f := newFleetFixture(t)
	f.accounts.multiRepoDir = "/work"
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", HostSessionID: "host-1", ConfigDir: "/work"}

	// Act.
	if _, err := f.fleet.AdoptParked(context.Background(), ws.ID, &conversationv1.SessionCold{ContextTokens: 1}); err != nil {
		t.Fatalf("AdoptParked: %v", err)
	}

	// Assert.
	if gate, standing := f.fleet.ColdGate(ws.ID); !standing || gate.Compact == nil {
		t.Fatalf("ColdGate = (%+v, %v), want the gate raised with its compact menu", gate, standing)
	}
}

func TestRaiseColdGateServesTheCompactMenuForAWorkAccount(t *testing.T) {
	// Arrange: the relaunched session is filed under the work account.
	f := newFleetFixture(t)
	f.accounts.multiRepoDir = "/work"
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", ConfigDir: "/work"}

	// Act.
	if err := f.fleet.RaiseColdGate(context.Background(), ws.ID, &conversationv1.SessionCold{ContextTokens: 1}); err != nil {
		t.Fatalf("RaiseColdGate: %v", err)
	}

	// Assert.
	if gate, standing := f.fleet.ColdGate(ws.ID); !standing || gate.Compact == nil {
		t.Fatalf("ColdGate = (%+v, %v), want the gate raised with its compact menu", gate, standing)
	}
}

func TestAdoptParkedRefusesWithNoColdFacts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	_, err := f.fleet.AdoptParked(context.Background(), ws.ID, nil)

	// Assert.
	if err == nil {
		t.Fatal("AdoptParked accepted a parked shim with no cold facts")
	}
	if len(f.supervisor.adopts) != 0 {
		t.Fatalf("adoptions = %v, want nothing dialed", f.supervisor.adopts)
	}
}

func TestAdoptParkedWhoseClaimIsRefusedLetsTheDialedShimGo(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.claimErr = errFake

	// Act.
	_, err := f.fleet.AdoptParked(context.Background(), ws.ID, &conversationv1.SessionCold{ContextTokens: 1})

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("AdoptParked = %v, want the refused claim surfaced", err)
	}
	if f.client.detached != 1 || len(f.client.kills) != 0 {
		t.Fatalf("detaches = %d, kills = %d; want the link let go and the shim left running", f.client.detached, len(f.client.kills))
	}
}

// TestHostSessionFactsAnswersTheDaemonsOwnSessionFacts covers the seam the
// host stream's HostSessionExisting arm is composed from.
func TestHostSessionFactsAnswersTheDaemonsOwnSessionFacts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Act.
	facts, ok := f.fleet.HostSessionFacts(ws.ID)

	// Assert.
	if !ok {
		t.Fatalf("HostSessionFacts = (%+v, %v), want the operated session's facts", facts, ok)
	}
	if facts.SessionID == "" {
		t.Fatalf("facts = %+v, want a minted host session id", facts)
	}
	if facts.Generation == "" || facts.Generation == "0" {
		t.Fatalf("facts.Generation = %q, want the first generation", facts.Generation)
	}
	if !facts.ShimAttached {
		t.Fatal("facts report the shim detached while the watcher is connected")
	}
	if facts.BackfillKnown {
		t.Fatal("facts claim to know the backfill; the daemon holds no store client and can state none")
	}
	if recorded := f.db.sessions[ws.ID].HostSessionID; recorded != facts.SessionID {
		t.Fatalf("recorded host session id = %q, want the answered %q", recorded, facts.SessionID)
	}
}

func TestSDKVersionAnswersWhatTheLastSessionStartReported(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if version, ok := f.fleet.SDKVersion(); !ok || version != fixtureSDKVersion {
		t.Fatalf("SDKVersion = (%q, %v), want the reported %q", version, ok, fixtureSDKVersion)
	}
}

func TestSDKVersionIsUnknownBeforeAnySessionStarts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)

	// Act.
	version, ok := f.fleet.SDKVersion()

	// Assert.
	if ok || version != "" {
		t.Fatalf("SDKVersion = (%q, %v), want unknown", version, ok)
	}
}

func TestASessionStartReportingNoSDKVersionKeepsNoneAndIsAnError(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response.GetSuccess().GetSession().GetRuntime().SdkVersion = ""

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if _, ok := f.fleet.SDKVersion(); ok {
		t.Fatal("an empty reported version was kept")
	}
	if !recordedAt(f, "error", opBringUp, "the session start reported no Agent SDK version") {
		t.Fatalf("the empty version was not recorded at ERROR: %v", f.log.logger.Records())
	}
}

// TestHostSessionFactsAnswersNoSessionUntilTheBringUpAnswers covers the host
// stream's readiness gate: while the shim's spawn has not answered (it blocks
// on the shim's first healthy diagnostics), the daemon operates no session for
// the workspace, so the host view can only be `none`; once it answers, the
// session's facts read the shim attached.
func TestHostSessionFactsAnswersNoSessionUntilTheBringUpAnswers(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	var duringSpawn bool
	var recordedDuringSpawn string
	f.supervisor.onSpawn = func() {
		_, duringSpawn = f.fleet.HostSessionFacts(ws.ID)
		recordedDuringSpawn = f.db.sessions[ws.ID].HostSessionID
	}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if duringSpawn {
		t.Fatal("HostSessionFacts reported a session while its spawn was still bringing the shim up")
	}
	if recordedDuringSpawn != "" {
		t.Fatalf("the session record carried host session %q mid-spawn, want none recorded yet", recordedDuringSpawn)
	}
	facts, ok := f.fleet.HostSessionFacts(ws.ID)
	if !ok || !facts.ShimAttached {
		t.Fatalf("HostSessionFacts after the bring-up = (%+v, %v), want the shim attached", facts, ok)
	}
}

// TestHostSessionFactsAnswersNoSessionForAWorkspaceWithNone covers the host
// stream's `none` arm: a registered workspace that never had a session.
func TestHostSessionFactsAnswersNoSessionForAWorkspaceWithNone(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)

	// Act.
	_, ok := f.fleet.HostSessionFacts("w1")

	// Assert.
	if ok {
		t.Fatal("HostSessionFacts reports a session this daemon does not operate")
	}
}

// TestResumeComesUpFreshWhenTheRecordedTranscriptIsMissing is the bounce of a
// session that pre-minted a vendor id and never took a turn: naming that id
// earned `unknown_session` from the shim, no client was installed, and every
// later prompt answered `no_session` forever.
func TestResumeComesUpFreshWhenTheRecordedTranscriptIsMissing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-never-turned"}
	f.accounts.transcriptErr = errors.New("no such file")

	// Act.
	resumed, err := f.fleet.Resume(context.Background(), ws.ID, f.client)

	// Assert.
	if err != nil {
		t.Fatalf("Resume = %v, want a fresh session rather than a failure", err)
	}
	if resumed.Cold != nil {
		t.Fatalf("Resume = %+v, want no cold gate", resumed)
	}
	if got := f.client.requests[0].GetFresh(); got == nil {
		t.Fatalf("StartSession source = %+v, want the fresh arm", f.client.requests[0].GetSource())
	}
	if _, live := f.fleet.Client(ws.ID); !live {
		t.Fatal("the workspace has no installed client; every prompt would answer no_session")
	}
}

// TestResumeKeepsTheVendorIdWhenTheTranscriptIsFound is the classifier's other
// arm: a real conversation still really resumes.
func TestResumeKeepsTheVendorIdWhenTheTranscriptIsFound(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}

	// Act.
	if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Resume: %v", err)
	}

	// Assert.
	if got := f.client.requests[0].GetResume().GetVendorSessionId(); got != "vendor-1" {
		t.Fatalf("resumed vendor session id = %q, want the recorded conversation", got)
	}
	if got := f.db.sessions[ws.ID].VendorSessionID; got != "vendor-1" {
		t.Fatalf("recorded vendor session id = %q, want it unchanged by the resume", got)
	}
}

// TestResumeRunsOnTheWorkspacesRecordedModel covers the model a restart brings
// the session back on: the one wsm records for the workspace, which the start
// leaves recorded whatever the shim reports in effect. Only a workspace with
// none recorded leaves the shim to read the transcript back, and records what
// it put in effect.
func TestResumeRunsOnTheWorkspacesRecordedModel(t *testing.T) {
	tests := []struct {
		name         string
		recorded     string
		wantResume   string
		wantRecorded string
	}{
		{name: "a recorded model is named and kept", recorded: "haiku", wantResume: "haiku", wantRecorded: "haiku"},
		{name: "no recorded model names none and records the effective one", wantResume: "", wantRecorded: "opus"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", Model: tt.recorded}

			// Act.
			if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
				t.Fatalf("Resume: %v", err)
			}

			// Assert.
			resume := f.client.requests[0].GetResume()
			if resume == nil || resume.GetModel().GetName() != tt.wantResume || (tt.wantResume == "") != (resume.Model == nil) {
				t.Fatalf("StartSession request = %v, want a resume naming model %q", f.client.requests[0], tt.wantResume)
			}
			if got := f.db.sessions[ws.ID].Model; got != tt.wantRecorded {
				t.Fatalf("recorded model = %q, want %q", got, tt.wantRecorded)
			}
		})
	}
}

// TestResumePropagatesTheUnknownSessionArm covers a GENUINELY vanished
// transcript reaching the shim: the arm is named, never a generic sentence.
func TestResumePropagatesTheUnknownSessionArm(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_UnknownSession{UnknownSession: &shimv1.StartSessionUnknownSession{}},
			Detail: "no transcript exists",
		}},
	}

	// Act.
	_, err := f.fleet.Resume(context.Background(), ws.ID, f.client)

	// Assert.
	asRefusal(t, err, ArmUnknownSession)
}

// TestResumeDoesNotRetryARejectedVendorStart is the RULING GUARD: a vendor
// start the shim labels REJECTED fails the same way every time, so nothing
// retries it.
func TestResumeDoesNotRetryARejectedVendorStart(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: rejectedVendorStart()},
			Detail: "the vendor binary is missing",
		}},
	}

	// Act.
	_, err := f.fleet.Resume(context.Background(), ws.ID, f.client)

	// Assert.
	if err == nil {
		t.Fatal("Resume() = nil error, want the vendor-start failure surfaced")
	}
	if len(f.client.requests) != 1 {
		t.Fatalf("StartSession calls = %d, want exactly one; a rejection is never retried", len(f.client.requests))
	}
}

// TestKillSessionTellsTheWatcherBeforeItEndsTheSession covers the ordering the
// stand-down rests on: the shim closes its standing streams as the session
// ends, so a watcher told afterwards would have already read the daemon's own
// act as a severed link and redialed a shim this call is about to stop.
// TestKillSessionTellsTheWatcherBeforeItEndsTheSession covers the FORCED
// kill, which ends the session whatever is live, so the watcher is told
// before the ask. The unforced kill arms nothing before its ask
// (TestUnforcedKillSessionHonorsTheShimsLiveRefusal).
func TestKillSessionTellsTheWatcherBeforeItEndsTheSession(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	*f.standDown = nil

	// Act.
	if err := f.fleet.KillSession(context.Background(), ws.ID, true); err != nil {
		t.Fatalf("KillSession: %v", err)
	}

	// Assert.
	got := *f.standDown
	want := []string{"watcher.SessionEnding", "shim.KillSession"}
	if len(got) != len(want) || got[0] != want[0] || got[1] != want[1] {
		t.Fatalf("stand-down order = %v, want %v", got, want)
	}
}

// TestUnforcedKillSessionHonorsTheShimsLiveRefusal covers the unforced kill
// the idle sweep sends after a hibernate ack. A `live` refusal is the shim's
// answer that work is live in it: nothing is stopped, the session stays in
// the fleet, nothing was armed before the ask, and the call answers
// drain.ErrSessionLive. Every other answer is still followed by the stop.
func TestUnforcedKillSessionHonorsTheShimsLiveRefusal(t *testing.T) {
	refusal := func(cause *shimv1.KillSessionFailure) *shimv1.KillSessionResponse {
		return &shimv1.KillSessionResponse{Result: &shimv1.KillSessionResponse_Failure{Failure: cause}}
	}
	tests := []struct {
		name        string
		answer      *shimv1.KillSessionResponse
		answerErr   error
		wantLive    bool
		wantStopped bool
	}{
		{
			name: "a live refusal leaves the shim serving",
			answer: refusal(&shimv1.KillSessionFailure{
				Detail: "the session has no turn in flight and 1 live item(s)",
				Cause:  &shimv1.KillSessionFailure_Live{Live: &conversationv1.SessionLive{}},
			}),
			wantLive: true,
		},
		{
			name: "a no-session refusal is still stopped",
			answer: refusal(&shimv1.KillSessionFailure{
				Cause: &shimv1.KillSessionFailure_NoSession{NoSession: &shimv1.KillSessionNoSession{}},
			}),
			wantStopped: true,
		},
		{
			name:        "an unanswered kill is still stopped",
			answerErr:   errors.New("the shim never answered"),
			wantStopped: true,
		},
		{
			name:        "an accepted kill is stopped",
			wantStopped: true,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.killSessionAnswer = tt.answer
			f.client.killSessionErr = tt.answerErr
			f.fleet.remember(ws.ID, &live{client: f.client, watcher: &fakeWatcher{standDown: f.standDown}, sessionStarted: true})
			*f.standDown = nil

			// Act.
			err := f.fleet.KillSession(context.Background(), ws.ID, false)

			// Assert.
			if got := errors.Is(err, drain.ErrSessionLive); got != tt.wantLive {
				t.Fatalf("KillSession error = %v, want ErrSessionLive %v", err, tt.wantLive)
			}
			if !tt.wantLive && err != nil {
				t.Fatalf("KillSession: %v", err)
			}
			if stopped := len(f.client.kills) > 0; stopped != tt.wantStopped {
				t.Fatalf("process stops = %+v, want stopped %v", f.client.kills, tt.wantStopped)
			}
			if f.client.standDownBeforeKill {
				t.Fatal("the stand-down latch was armed before the unforced ask")
			}
			for _, step := range *f.standDown {
				if step == "watcher.SessionEnding" {
					t.Fatalf("steps = %v, want the watcher untold before the unforced ask", *f.standDown)
				}
			}
			if _, held := f.fleet.Client(ws.ID); held != tt.wantLive {
				t.Fatalf("session held after the kill = %v, want %v", held, tt.wantLive)
			}
		})
	}
}

// TestClientAnswersALiveShimOnlyWhileItsProcessLives is the headless-run
// defect at its lowest seam: a shim SIGKILLed out from under the daemon leaves
// its row in the fleet, and answering that row as a live client sends a
// submitted prompt down the delivery path — StartTurn onto a socket nothing is
// listening on — instead of the revival path a workspace with no client takes.
func TestClientAnswersALiveShimOnlyWhileItsProcessLives(t *testing.T) {
	tests := []struct {
		name     string
		reaped   bool
		wantLive bool
	}{
		{name: "the shim is running", reaped: false, wantLive: true},
		{name: "the shim process is gone", reaped: true, wantLive: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}
			f.client.reaped = tt.reaped

			// Act.
			client, live := f.fleet.Client(ws.ID)

			// Assert.
			if live != tt.wantLive {
				t.Fatalf("Client() live = %v, want %v", live, tt.wantLive)
			}
			if live && client == nil {
				t.Fatal("Client() answered live with no client")
			}
			if !live && client != nil {
				t.Fatalf("Client() answered not live with client %v", client)
			}
		})
	}
}

// ---- a displaced watcher is closed, and a resume's watcher outlives its call ----

// TestResumeOpensItsWatchesOnAContextItsCallerCannotCancel is the defect the
// realtest sweep caught. `Resume` handed the watcher the RELAUNCH's own
// context, and a relaunch returns the moment the session is up: the freshly
// opened fleet was torn down by the daemon's own cancel within a millisecond,
// which the watcher then read back as `canceled: context canceled` on both
// standing streams -- two ERRORs, a `link_severed` WARN and its health fault --
// and the shim reported as two h2c CANCELs (2026-09-12T15:23:03.338).
func TestResumeOpensItsWatchesOnAContextItsCallerCannotCancel(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	var opened context.Context
	f.fleet.watch = func(ctx context.Context, _ ids.WorkspaceID, _ shimclient.Client, _ sessionwatcher.Session, _ sessionwatcher.Sinks, _ dlog.Logger) (sessionwatcher.Watcher, error) {
		opened = ctx
		return &fakeWatcher{}, nil
	}
	ctx, cancel := context.WithCancel(context.Background())

	// Act.
	if _, err := f.fleet.Resume(ctx, ws.ID, f.client); err != nil {
		t.Fatalf("Resume: %v", err)
	}
	cancel()

	// Assert.
	if opened == nil {
		t.Fatal("the resume opened no watch fleet")
	}
	if err := opened.Err(); err != nil {
		t.Fatalf("the resumed fleet's context = %v, want it still live: a watcher outlives the call that opened it", err)
	}
}

// TestRememberClosesTheWatcherItDisplaces pins the leak the same bounce left
// behind. The fleet's map entry is a watcher's ONLY handle: overwriting it with
// a new session dropped the previous watcher with its streams still standing,
// and those streams then ended against a fleet nothing had told -- which is
// recorded as a severing.
func TestRememberClosesTheWatcherItDisplaces(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	displaced := &fakeWatcher{}
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: displaced})

	// Act.
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: &fakeWatcher{}})

	// Assert.
	if !displaced.closed {
		t.Fatal("the watcher a new session displaced was left open with its streams standing")
	}
}

// TestRememberLeavesAWatcherItDidNotDisplaceOpen is the guard against closing
// the very watcher being installed: a fleet that re-records the SAME watcher
// under a rotated client must not tear down the watches it just kept.
func TestRememberLeavesAWatcherItDidNotDisplaceOpen(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	kept := &fakeWatcher{}
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: kept})

	// Act.
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: kept})

	// Assert.
	if kept.closed {
		t.Fatal("a watcher carried across into the new session was closed")
	}
}

// TestRememberOverAWatcherlessSessionClosesNothing covers the cold-attach case:
// a session recorded with no watcher has nothing to displace, and reaching for
// one would be a nil dereference on every first bring-up.
func TestRememberOverAWatcherlessSessionClosesNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.fleet.remember(ws.ID, &live{client: f.client})
	installed := &fakeWatcher{}

	// Act.
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: installed})

	// Assert.
	if installed.closed {
		t.Fatal("the newly installed watcher was closed")
	}
}

// TestFleetServingAnswersWhatTheDirectiveCanReach covers the sweep's selection
// predicate: it must answer exactly what Hibernate's own client lookup
// answers, so a workspace the sweep selects is one the directive can land on.
func TestFleetServingAnswersWhatTheDirectiveCanReach(t *testing.T) {
	tests := []struct {
		name    string
		install func(*fleetFixture, ids.WorkspaceID)
		want    bool
	}{
		{
			name:    "a session this daemon never installed",
			install: func(*fleetFixture, ids.WorkspaceID) {},
			want:    false,
		},
		{
			name: "a session whose shim has been reaped",
			install: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.client.reaped = true
				f.fleet.remember(ws, &live{client: f.client, sessionStarted: true})
			},
			want: false,
		},
		{
			name: "a live shim parked behind a cold gate, whose session never started",
			install: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.fleet.remember(ws, &live{client: f.client})
			},
			want: false,
		},
		{
			// THE SESSION-UP RELEASE RUNS INSIDE THE START and reads Serving:
			// a started session serves while its start is still under way.
			name: "a started session whose start has not returned yet",
			install: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.fleet.remember(ws, &live{client: f.client, sessionStarted: true})
				f.fleet.markStarting(ws, true)
			},
			want: true,
		},
		{
			name: "a session with a live shim",
			install: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.fleet.remember(ws, &live{client: f.client, sessionStarted: true})
			},
			want: true,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1").ID
			tt.install(f, ws)

			// Act.
			serving := f.fleet.Serving(ws)

			// Assert.
			if serving != tt.want {
				t.Fatalf("Serving(%q) = %v, want %v", ws, serving, tt.want)
			}
		})
	}
}

// TestHibernateAnswersTheTypedNoLiveSessionState covers the sweep's other
// half: the directive's refusal on a workspace with no shim is a STATE the
// sweep matches on, not a message it reads.
func TestHibernateAnswersTheTypedNoLiveSessionState(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID

	// Act.
	_, err := f.fleet.Hibernate(context.Background(), ws)

	// Assert.
	if !errors.Is(err, drain.ErrNoLiveSession) {
		t.Fatalf("Hibernate on a workspace with no session = %v, want drain.ErrNoLiveSession", err)
	}
}

// TestHibernateAnswersTheShimsFailure pins Hibernate's error: a live shim's
// failed Hibernate call is the sweep's answer, unwrapped, and the session is
// never recorded as hibernated.
func TestHibernateAnswersTheShimsFailure(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	f.fleet.remember(ws, &live{client: f.client})
	hibernateErr := errors.New("the shim hung up")
	f.client.hibernateErr = hibernateErr

	// Act.
	response, err := f.fleet.Hibernate(context.Background(), ws)

	// Assert.
	if !errors.Is(err, hibernateErr) || response != nil {
		t.Fatalf("Hibernate = %v, %v; want the shim's failure and no response", response, err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Operation: opFleetRollout, Message: "hibernated the workspace session"}); ok {
		t.Fatalf("records = %+v, want no hibernation recorded for a failed call", f.log.logger.Records())
	}
}

// TestKillSessionSkipsTheDirectiveWhenNoSessionWasStarted is the other half of
// the stand-down ordering above: a shim that never started a session can only
// answer the directive `no_session`, and the daemon reported that answer as a
// kill that "did not answer" -- a WARN per teardown of every cold-gated
// workspace. The stop is what such a workspace was owed, and the directive is
// not sent at all.
func TestKillSessionSkipsTheDirectiveWhenNoSessionWasStarted(t *testing.T) {
	tests := []struct {
		name           string
		sessionStarted bool
		wantDirective  bool
	}{
		{
			name:           "a shim holding a started session is directed",
			sessionStarted: true,
			wantDirective:  true,
		},
		{
			name:           "a shim parked behind a cold gate is only stopped",
			sessionStarted: false,
			wantDirective:  false,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.fleet.remember(ws.ID, &live{client: f.client, sessionStarted: tt.sessionStarted})
			*f.standDown = nil

			// Act.
			if err := f.fleet.KillSession(context.Background(), ws.ID, true); err != nil {
				t.Fatalf("KillSession: %v", err)
			}

			// Assert.
			var directed bool
			for _, step := range *f.standDown {
				if step == "shim.KillSession" {
					directed = true
				}
			}
			if directed != tt.wantDirective {
				t.Fatalf("shim.KillSession sent = %v, want %v (steps %v)",
					directed, tt.wantDirective, *f.standDown)
			}
		})
	}
}

// TestKillSessionArmsTheStandDownLatchBeforeTheAsk covers the ORDER the
// escalation depends on: the process stop after a kill that did not answer is
// a teardown this daemon ordered, and every side that later sees the departure
// -- the exit watcher, the redialer, the adopted-death witness -- reads the
// latch to tell it from a shim that died on its own.
func TestKillSessionArmsTheStandDownLatchBeforeTheAsk(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.fleet.remember(ws.ID, &live{client: f.client, sessionStarted: true})

	// Act.
	if err := f.fleet.KillSession(context.Background(), ws.ID, true); err != nil {
		t.Fatalf("KillSession: %v", err)
	}

	// Assert.
	if !f.client.standDownBeforeKill {
		t.Fatal("the stand-down latch was not armed before the KillSession ask")
	}
}

// TestKillSessionRecordsTheUnansweredKillByWhoOrderedIt covers the record the
// escalation writes. A forced stop under a stand-down THIS DAEMON ordered is
// the mechanism working and is recorded at INFO; a kill that does not answer
// outside one -- a DETACHED client, whose process belongs to the successor
// daemon -- stays a WARN.
func TestKillSessionRecordsTheUnansweredKillByWhoOrderedIt(t *testing.T) {
	tests := []struct {
		name      string
		refused   bool
		wantLevel string
	}{
		{name: "the daemon ordered this stand-down", refused: false, wantLevel: "info"},
		{name: "the kill is outside a stand-down this daemon ordered", refused: true, wantLevel: "warn"},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.standDownRefused = tt.refused
			f.client.killSessionErr = errors.New("the shim never answered")
			f.fleet.remember(ws.ID, &live{client: f.client, sessionStarted: true})
			before := len(f.log.logger.Records())

			// Act.
			if err := f.fleet.KillSession(context.Background(), ws.ID, true); err != nil {
				t.Fatalf("KillSession: %v", err)
			}

			// Assert.
			for _, record := range f.log.logger.Records()[before:] {
				if record.Message != "the session kill did not answer; stopping the process anyway" {
					continue
				}
				if record.Level != tt.wantLevel {
					t.Fatalf("the unanswered kill was recorded at %q, want %q", record.Level, tt.wantLevel)
				}
				return
			}
			t.Fatalf("records = %+v, want the unanswered kill recorded at %s", f.log.logger.Records()[before:], tt.wantLevel)
		})
	}
}

func TestPrelaunchStampsTheSpawnWithTheBundleItHolds(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	heldDuringSpawn := false
	f.supervisor.onSpawn = func() { heldDuringSpawn = f.bundle.holding() }

	// Act
	if _, err := f.fleet.Prelaunch(context.Background(), ws); err != nil {
		t.Fatalf("Prelaunch: %v", err)
	}

	// Assert
	if got := f.supervisor.spawns[0].ShimBuildSHA; got != "installed-build" {
		t.Fatalf("prelaunch build = %q, want the bundle's own", got)
	}
	if !heldDuringSpawn || f.bundle.holding() {
		t.Fatalf("held during the spawn = %v, still held after = %v; want held across it and released after", heldDuringSpawn, f.bundle.holding())
	}
}

func TestPrelaunchRefusesAnUnresolvableBundle(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	f.bundle.err = errors.New("main.js does not exist and SHIM_BUILD_SHA is unset")

	// Act
	_, err := f.fleet.Prelaunch(context.Background(), ws)

	// Assert
	if err == nil {
		t.Fatal("Prelaunch() = nil error, want the unresolvable bundle refused")
	}
	if f.supervisor.spawnAttempts != 0 {
		t.Fatalf("spawn attempts = %d, want none", f.supervisor.spawnAttempts)
	}
}

// A REFUSED SERVING CLAIM LEAVES NO HALF-ADOPTION. The live deploy of
// 2026-09-24 15:07 claimed after Install's map write on a read-only handle:
// the claim was refused and the fleet was left holding three clients with no
// watches that their callers believed were given up.

func TestAnInstallWhoseClaimIsRefusedHoldsNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.claimErr = errFake

	// Act.
	err := f.fleet.Install(context.Background(), ws.ID, f.client)

	// Assert.
	if err == nil {
		t.Fatal("Install() = nil error, want the refused claim surfaced")
	}
	if _, held := f.fleet.Client(ws.ID); held {
		t.Fatal("the fleet holds the client of a refused install")
	}
}

func TestAnAdoptionWhoseClaimIsRefusedLetsTheDialedShimGo(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.claimErr = errFake

	// Act.
	_, err := f.fleet.Adopt(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Adopt() = nil error, want the refused claim surfaced")
	}
	if f.client.detached != 1 || len(f.client.kills) != 0 {
		t.Fatalf("detaches = %d, kills = %d; want the link let go and the shim left running", f.client.detached, len(f.client.kills))
	}
}

func TestAdoptDialsTheNewestLiveSocketGeneration(t *testing.T) {
	// Arrange: a relaunch moved the running shim onto `<base>.n1.sock`.
	dir := t.TempDir()
	f := newFleetFixture(t)
	f.socketDir = dir
	ws := f.workspace("w1")
	base := filepath.Join(dir, "w1.sock")
	generation := strings.TrimSuffix(base, ".sock") + ".n1.sock"
	if err := os.WriteFile(generation, nil, 0o600); err != nil {
		t.Fatalf("writing the generation's socket path: %v", err)
	}
	f.socketState = shimsocket.StateAbsent
	f.socketStates = map[string]shimsocket.State{generation: shimsocket.StateLive}

	// Act.
	if _, err := f.fleet.Adopt(context.Background(), ws.ID); err != nil {
		t.Fatalf("Adopt: %v", err)
	}

	// Assert.
	if len(f.supervisor.adopts) != 1 || f.supervisor.adopts[0] != generation {
		t.Fatalf("adoptions = %+v, want exactly one of %q", f.supervisor.adopts, generation)
	}
}

// ---- the turns open at attach ----

// TestAnInstallHandsTheWatcherTheTurnsOpenAtAttach covers the adoption's
// snapshot: the workspace's open turn rows reach the watcher, which compares
// them with the shim's own turn_in_flight when its facts arrive.
func TestAnInstallHandsTheWatcherTheTurnsOpenAtAttach(t *testing.T) {
	// Arrange: an adopted conversation with two turn rows left open.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	started := time.Date(2026, 9, 29, 12, 0, 0, 0, time.UTC)
	f.db.openTurns = []wsm.Turn{
		{ID: "turn-1", Workspace: ws.ID, StartedAt: started},
		{ID: "turn-2", Workspace: ws.ID, StartedAt: started.Add(time.Minute)},
	}

	// Act.
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}

	// Assert.
	if len(f.openAtAttach) != 1 {
		t.Fatalf("watchers started = %d, want exactly one", len(f.openAtAttach))
	}
	want := []sessionwatcher.OpenTurn{
		{ID: "turn-1", StartedAt: started},
		{ID: "turn-2", StartedAt: started.Add(time.Minute)},
	}
	if got := f.openAtAttach[0]; len(got) != 2 || got[0] != want[0] || got[1] != want[1] {
		t.Fatalf("OpenAtAttach = %v, want %v: each open row with its own start", got, want)
	}
}

// TestAnInstallWhoseOpenTurnsCannotBeReadHoldsNothing covers the read's
// failure: it happens before the map write, so the fleet is left as it was
// and the caller still owns the client it passed.
func TestAnInstallWhoseOpenTurnsCannotBeReadHoldsNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.openTurnsErr = errFake

	// Act.
	err := f.fleet.Install(context.Background(), ws.ID, f.client)

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("Install() = %v, want the failed read surfaced", err)
	}
	if _, held := f.fleet.Client(ws.ID); held {
		t.Fatal("the fleet holds the client of an install whose open turns could not be read")
	}
}

// TestABringUpHandsTheWatcherNoTurnsOpenAtAttach pins the snapshot's scope to
// an ADOPTION. A bring-up's own StartSession answers for a session this daemon
// is starting, and a turn row already written for it (a created workspace's
// first prompt, recorded before its session exists) is not one that ended
// unobserved.
func TestABringUpHandsTheWatcherNoTurnsOpenAtAttach(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.openTurns = []wsm.Turn{{ID: "turn-1", Workspace: ws.ID}}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if len(f.openAtAttach) != 1 || len(f.openAtAttach[0]) != 0 {
		t.Fatalf("OpenAtAttach per watcher start = %v, want one start carrying none", f.openAtAttach)
	}
}

func TestAnInstallOfADeadShimIsRefusedAndHoldsNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.reaped = true

	// Act.
	err := f.fleet.Install(context.Background(), ws.ID, f.client)

	// Assert.
	if !errors.Is(err, ErrInstallDeadShim) {
		t.Fatalf("Install() = %v, want ErrInstallDeadShim", err)
	}
	f.fleet.mu.RLock()
	_, held := f.fleet.sessions[ws.ID]
	f.fleet.mu.RUnlock()
	if held {
		t.Fatal("the fleet holds a dead client")
	}
}

func TestHandOverClosesTheWatchesBeforeItDetaches(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	var order []string
	watcher := &fakeWatcher{onClose: func() { order = append(order, fmt.Sprintf("close(detached=%d)", f.client.detached)) }}
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: watcher})

	// Act.
	handed, err := f.fleet.HandOver(ws.ID)

	// Assert.
	if err != nil || !handed {
		t.Fatalf("HandOver = (%v, %v), want (true, nil)", handed, err)
	}
	if !watcher.closed || f.client.detached != 1 {
		t.Fatalf("closed=%v detached=%d, want the watches closed and the shim detached once", watcher.closed, f.client.detached)
	}
	if len(order) != 1 || order[0] != "close(detached=0)" {
		t.Fatalf("close order = %v, want the watches closed before the detach", order)
	}
}

// TestAHandedOverShimIsNoLongerTheFleets pins that the detached client leaves
// the session map: a workspace taken back after its adoption window expired
// is re-dialed by Adopt, never answered with the closed link.
func TestAHandedOverShimIsNoLongerTheFleets(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: &fakeWatcher{}})

	// Act.
	if _, err := f.fleet.HandOver(ws.ID); err != nil {
		t.Fatalf("HandOver: %v", err)
	}

	// Assert.
	if client, held := f.fleet.Client(ws.ID); held {
		t.Fatalf("Client after the handover = %v, want no client: the detached link is not the fleet's", client)
	}
}

func TestHandOverAnswersFalseForAWorkspaceWithNoSession(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	handed, err := f.fleet.HandOver(ws.ID)

	// Assert.
	if err != nil || handed {
		t.Fatalf("HandOver = (%v, %v), want (false, nil)", handed, err)
	}
	if f.client.detached != 0 {
		t.Fatalf("detached = %d, want nothing detached", f.client.detached)
	}
}

func TestHandOverSurfacesAFailedCloseAndDetachesNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.fleet.remember(ws.ID, &live{client: f.client, watcher: &fakeWatcher{closeErr: errors.New("the sinks would not join")}})

	// Act.
	_, err := f.fleet.HandOver(ws.ID)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the sinks would not join") {
		t.Fatalf("HandOver error = %v, want the failed close surfaced", err)
	}
	if f.client.detached != 0 {
		t.Fatalf("detached = %d, want nothing detached after a failed close", f.client.detached)
	}
}

func TestAPrelaunchBesideAnAdoptedRelaunchedShimTakesTheNextGeneration(t *testing.T) {
	// Arrange.
	dir := t.TempDir()
	f := newFleetFixture(t)
	f.socketDir = dir
	ws := f.workspace("w1")
	held := filepath.Join(dir, "w1.n1.sock")
	if err := os.WriteFile(held, nil, 0o600); err != nil {
		t.Fatalf("writing the adopted shim's socket path: %v", err)
	}

	// Act.
	got := f.fleet.freshSocketPath(ws.ID)

	// Assert.
	if want := filepath.Join(dir, "w1.n2.sock"); got != want {
		t.Fatalf("freshSocketPath = %q, want %q past the adopted shim's generation", got, want)
	}
}

func TestRaiseCarriedColdGateRaisesTheGateOverTheAdoptedShim(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", HostSessionID: "host-1"}
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}

	// Act.
	err := f.fleet.RaiseCarriedColdGate(context.Background(), ws.ID, &conversationv1.SessionCold{ContextTokens: 123456})

	// Assert.
	if err != nil {
		t.Fatalf("RaiseCarriedColdGate: %v", err)
	}
	if gate, standing := f.fleet.ColdGate(ws.ID); !standing || gate.VendorSessionID != "vendor-1" {
		t.Fatalf("ColdGate = (%+v, %v), want the carried gate raised on the parked conversation", gate, standing)
	}
}

func TestRaiseCarriedColdGateRefusesWithNoColdFacts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}

	// Act.
	err := f.fleet.RaiseCarriedColdGate(context.Background(), ws.ID, nil)

	// Assert.
	if err == nil {
		t.Fatal("RaiseCarriedColdGate accepted no cold facts")
	}
	if _, standing := f.fleet.ColdGate(ws.ID); standing {
		t.Fatal("a gate was raised with no cold facts")
	}
}

func TestRaiseCarriedColdGateRefusesAWorkspaceWithNoShim(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	err := f.fleet.RaiseCarriedColdGate(context.Background(), ws.ID, &conversationv1.SessionCold{ContextTokens: 1})

	// Assert.
	if err == nil {
		t.Fatal("RaiseCarriedColdGate raised a gate over no shim")
	}
	if _, standing := f.fleet.ColdGate(ws.ID); standing {
		t.Fatal("a gate was raised over no shim")
	}
}

// ---- a prelaunched shim is KNOWN to hold no session until it starts one ----

// installedForResume installs the fixture's client as a relaunch does, ahead
// of its Resume.
func installedForResume(t *testing.T, f *fleetFixture) ids.WorkspaceID {
	t.Helper()
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}
	return ws.ID
}

func TestAnInstalledShimIsNotKnownToHoldNoSession(t *testing.T) {
	// Arrange, Act: an install alone, as an adoption makes before noting the
	// adopted shim's started session.
	f := newFleetFixture(t)
	ws := installedForResume(t, f)

	// Assert: unknown, never absent.
	if f.fleet.SessionAbsent(ws) {
		t.Fatal("SessionAbsent = true for a shim nothing has asked to start")
	}
}

func TestAResumeWhoseVendorStartFailedLeavesTheShimKnownToHoldNoSession(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := installedForResume(t, f)
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: rejectedVendorStart()},
			Detail: "the vendor binary is missing",
		}},
	}

	// Act.
	_, err := f.fleet.Resume(context.Background(), ws, f.client)

	// Assert.
	if err == nil {
		t.Fatal("Resume succeeded, want the vendor-start failure")
	}
	if !f.fleet.SessionAbsent(ws) {
		t.Fatal("SessionAbsent = false after a failed start, want the shim known to hold no session")
	}
}

func TestAResumeThatStartsTheSessionClearsTheKnownAbsence(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := installedForResume(t, f)

	// Act.
	if _, err := f.fleet.Resume(context.Background(), ws, f.client); err != nil {
		t.Fatalf("Resume: %v", err)
	}

	// Assert.
	if f.fleet.SessionAbsent(ws) {
		t.Fatal("SessionAbsent = true after the session started")
	}
}

// A RESUME IS NEVER FILED UNDER AN EMPTY HOST IDENTITY: a workspace whose
// session never came up (a restart after a failed first start) has none
// recorded, which the session record refuses.
func TestResumeFilesTheSessionUnderAHostIdentity(t *testing.T) {
	tests := []struct {
		name     string
		recorded string
		carried  string
		want     func(string) bool
	}{
		{"the recorded identity is kept", "recorded-1", "carried-1", func(id string) bool { return id == "recorded-1" }},
		{"none recorded takes the entry's carried one", "", "carried-1", func(id string) bool { return id == "carried-1" }},
		{"none at all mints one", "", "", func(id string) bool { return id != "" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if tt.recorded != "" {
				f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, HostSessionID: tt.recorded}
			}
			f.fleet.sessions[ws.ID] = &live{client: f.client, hostSessionID: tt.carried}

			// Act.
			if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
				t.Fatalf("Resume: %v", err)
			}

			// Assert.
			if got := f.db.sessions[ws.ID].HostSessionID; !tt.want(got) {
				t.Fatalf("recorded host identity = %q", got)
			}
		})
	}
}

// A RESUME'S SESSION FACTS ARE DURABLE BEFORE ITS WATCH OPENS, as the cold
// bring-up's are: the watch's re-announcement writes the vendor id into the
// session row (SetVendorSessionID), so the row must exist first. A restart of
// a workspace whose first vendor start was rejected has no row at all, and the
// watch opened first raced recordFacts to it: "wsm: not found" at ERROR
// (integration TestARestartBringsUpAWorkspaceWhoseVendorWasRejected,
// 2026-10-08).
func TestAResumesSessionFactsAreRecordedBeforeTheWatchOpens(t *testing.T) {
	// Arrange: no session row, as after a rejected first start.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	delete(f.db.sessions, ws.ID)
	recordedAtWatch := ""
	f.onStartWatcher = func() { recordedAtWatch = f.db.sessions[ws.ID].VendorSessionID }

	// Act.
	if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Resume: %v", err)
	}

	// Assert.
	if recordedAtWatch != "vendor-1" {
		t.Fatalf("session row's vendor id when the watch opened = %q, want vendor-1 recorded first", recordedAtWatch)
	}
}

// TestAwaitFreeMovesToTheNextWatcherWhenItsWatcherCloses reproduces
// 2026-10-08T19:02:40: the watcher a freeness wait stood on closed (an
// adoption, a re-open, a relaunch), and the wait must stand on the
// workspace's next watcher rather than fail.
func TestAwaitFreeMovesToTheNextWatcherWhenItsWatcherCloses(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	first := &fakeWatcher{free: make(chan error, 1)}
	next := &fakeWatcher{free: make(chan error, 1)}
	f.fleet.remember("ws-1", &live{client: f.client, watcher: first})
	answered := make(chan error, 1)
	go func() { answered <- f.fleet.AwaitFree(context.Background(), "ws-1") }()

	// Act
	f.fleet.remember("ws-1", &live{client: f.client, watcher: next})
	first.free <- sessionwatcher.ErrWatcherClosed
	next.free <- nil

	// Assert
	select {
	case err := <-answered:
		if err != nil {
			t.Fatalf("AwaitFree = %v, want nil from the next watcher", err)
		}
	case <-time.After(5 * time.Second):
		t.Fatal("AwaitFree never answered after the next watcher fell free")
	}
}

// TestAwaitFreeWaitsForAClosedWatchersReplacement covers the order the other
// way round: the watcher closes before the fleet installs its replacement, and
// the wait stands until it does.
func TestAwaitFreeWaitsForAClosedWatchersReplacement(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	first := &fakeWatcher{free: make(chan error, 1)}
	next := &fakeWatcher{free: make(chan error, 1)}
	f.fleet.remember("ws-1", &live{client: f.client, watcher: first})
	first.free <- sessionwatcher.ErrWatcherClosed
	answered := make(chan error, 1)
	go func() { answered <- f.fleet.AwaitFree(context.Background(), "ws-1") }()

	// Act
	next.free <- nil
	f.fleet.remember("ws-1", &live{client: f.client, watcher: next})

	// Assert
	select {
	case err := <-answered:
		if err != nil {
			t.Fatalf("AwaitFree = %v, want nil from the replacement", err)
		}
	case <-time.After(5 * time.Second):
		t.Fatal("AwaitFree never answered after the replacement was installed")
	}
}

// TestAwaitFreeWaitsThroughASessionComingUp pins the gap: a shim installed
// with no watcher yet is coming up, never free.
func TestAwaitFreeWaitsThroughASessionComingUp(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	f.fleet.remember("ws-1", &live{client: f.client})
	ctx, cancel := context.WithCancel(context.Background())
	answered := make(chan error, 1)
	go func() { answered <- f.fleet.AwaitFree(ctx, "ws-1") }()

	// Act
	cancel()

	// Assert
	select {
	case err := <-answered:
		if !errors.Is(err, context.Canceled) {
			t.Fatalf("AwaitFree = %v, want the context's end: a session coming up is not free", err)
		}
	case <-time.After(5 * time.Second):
		t.Fatal("AwaitFree never answered its context's end")
	}
}

// TestAwaitFreeAnswersAWatchersOwnError pins that only a closed watcher is
// waited past: any other failure is the caller's.
func TestAwaitFreeAnswersAWatchersOwnError(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	w := &fakeWatcher{free: make(chan error, 1)}
	f.fleet.remember("ws-1", &live{client: f.client, watcher: w})
	boom := errors.New("boom")
	w.free <- boom

	// Act
	err := f.fleet.AwaitFree(context.Background(), "ws-1")

	// Assert
	if !errors.Is(err, boom) {
		t.Fatalf("AwaitFree = %v, want %v", err, boom)
	}
}

func TestKillSessionDuringAStandDownOwesTheRunningTurn(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	turn := ids.TurnID("t-running")
	f.watcher.turn = &turn
	f.fleet.remember(ws, &live{client: f.client, watcher: f.watcher, sessionStarted: true})
	f.supervisor.mu.Lock()
	f.supervisor.standingDown = true
	f.supervisor.mu.Unlock()

	// Act
	_ = f.fleet.KillSession(context.Background(), ws, true)

	// Assert
	if got := f.db.owedTurns(ws); len(got) != 1 || got[0] != turn {
		t.Fatalf("owed = %v, want the running turn %q owed", got, turn)
	}
}

func TestKillSessionNoStandDownOrderedOwesNothing(t *testing.T) {
	// Arrange: the idle sweep's or a user's kill.
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	turn := ids.TurnID("t-running")
	f.watcher.turn = &turn
	f.fleet.remember(ws, &live{client: f.client, watcher: f.watcher, sessionStarted: true})

	// Act
	_ = f.fleet.KillSession(context.Background(), ws, true)

	// Assert
	if got := f.db.owedTurns(ws); len(got) != 0 {
		t.Fatalf("owed = %v, want nothing owed for a kill no stand-down ordered", got)
	}
}

func TestKillSessionTheDaemonOrdersOwesTheRunningTurn(t *testing.T) {
	tests := []struct {
		name   string
		reason shimlife.StandDownReason
	}{
		{name: "a forced handover", reason: shimlife.StandDownHandover},
		{name: "a replacement", reason: shimlife.StandDownReplaced},
		{name: "a rebind", reason: shimlife.StandDownRebind},
		{name: "a shutdown", reason: shimlife.StandDownShutdown},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: no daemon-wide stand-down; the kill carries its reason.
			f := newFleetFixture(t)
			ws := f.workspace("w1").ID
			turn := ids.TurnID("t-running")
			f.watcher.turn = &turn
			f.fleet.remember(ws, &live{client: f.client, watcher: f.watcher, sessionStarted: true})

			// Act
			_ = f.fleet.KillSession(shimlife.WithStandDown(context.Background(), tc.reason), ws, true)

			// Assert
			if got := f.db.owedTurns(ws); len(got) != 1 || got[0] != turn {
				t.Fatalf("owed = %v, want the running turn %q owed", got, turn)
			}
		})
	}
}

func TestKillSessionTheUserOrdersOwesNothingEvenDuringAStandDown(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	turn := ids.TurnID("t-running")
	f.watcher.turn = &turn
	f.fleet.remember(ws, &live{client: f.client, watcher: f.watcher, sessionStarted: true})
	f.supervisor.mu.Lock()
	f.supervisor.standingDown = true
	f.supervisor.mu.Unlock()

	// Act
	_ = f.fleet.KillSession(shimlife.WithStandDown(context.Background(), shimlife.StandDownKill), ws, true)

	// Assert
	if got := f.db.owedTurns(ws); len(got) != 0 {
		t.Fatalf("owed = %v, want nothing owed for the user's own kill", got)
	}
}

func TestKillSessionDuringAStandDownWithNoTurnRunningOwesNothing(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1").ID
	f.fleet.remember(ws, &live{client: f.client, watcher: f.watcher, sessionStarted: true})
	f.supervisor.mu.Lock()
	f.supervisor.standingDown = true
	f.supervisor.mu.Unlock()

	// Act
	_ = f.fleet.KillSession(context.Background(), ws, true)

	// Assert
	if got := f.db.owedTurns(ws); len(got) != 0 {
		t.Fatalf("owed = %v, want nothing owed for an idle session", got)
	}
}

func TestStartUnderWayAnswersTheStartsInFlight(t *testing.T) {
	tests := []struct {
		name    string
		install func(*fleetFixture, ids.WorkspaceID)
		want    bool
	}{
		{name: "no start was ever made", install: func(*fleetFixture, ids.WorkspaceID) {}, want: false},
		{
			name:    "a start that has not returned",
			install: func(f *fleetFixture, ws ids.WorkspaceID) { f.fleet.markStarting(ws, true) },
			want:    true,
		},
		{
			name: "a start that returned",
			install: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.fleet.markStarting(ws, true)
				f.fleet.markStarting(ws, false)
			},
			want: false,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1").ID
			tt.install(f, ws)

			// Act.
			got := f.fleet.StartUnderWay(ws)

			// Assert.
			if got != tt.want {
				t.Fatalf("StartUnderWay(%q) = %v, want %v", ws, got, tt.want)
			}
		})
	}
}

func TestResumeTimesItsVendorStartAsARelaunch(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}

	// Act.
	if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Resume: %v", err)
	}

	// Assert.
	if got := sessionSteps(&f.restarts); fmt.Sprint(got) != fmt.Sprint([]string{"slot_wait/relaunch/ok", "vendor/relaunch/ok"}) {
		t.Fatalf("steps = %v, want the relaunch's slot wait and vendor start", got)
	}
}

// TestHoldStartsTakesTheGateEveryStartTakes pins that a relaunch's hold is the
// start gate itself: held, no start can take it; released, the next one can.
func TestHoldStartsTakesTheGateEveryStartTakes(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)

	// Act
	release := f.fleet.HoldStarts("ws-1")
	takenWhileHeld := f.fleet.startGate("ws-1").TryLock()
	release()
	takenAfter := f.fleet.startGate("ws-1").TryLock()

	// Assert
	if takenWhileHeld {
		t.Fatal("the start gate was free while starts were held")
	}
	if !takenAfter {
		t.Fatal("the start gate stayed held after the release")
	}
}

// TestAStartAskedDuringAHoldWaitsForTheRelease pins the waiter's side: a start
// asked while starts are held does not return before the release.
func TestAStartAskedDuringAHoldWaitsForTheRelease(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	release := f.fleet.HoldStarts("ws-1")
	returned := make(chan struct{})
	gate := f.fleet.startGate("ws-1")

	// Act
	go func() {
		_ = f.fleet.Start(context.Background(), "ws-1")
		close(returned)
	}()
	select {
	case <-returned:
		t.Fatal("the start returned while starts were held")
	default:
	}
	release()

	// Assert
	<-returned
	if !gate.TryLock() {
		t.Fatal("the start left the gate held")
	}
}

func TestAwaitTurnEndWaitsForTheSessionOfAHeldTurn(t *testing.T) {
	// Arrange: the turn is held, and the workspace has no session yet.
	f := newFleetFixture(t)
	f.db.holds = map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-1", Turn: "t-1"}}
	w := &fakeWatcher{turnEnded: make(chan wsm.TurnClose, 1)}
	answered := make(chan error, 1)
	var got wsm.TurnClose
	go func() {
		var err error
		got, err = f.fleet.AwaitTurnEnd(context.Background(), "ws-1", "t-1")
		answered <- err
	}()

	// Act: the session comes up and the turn ends on it.
	w.turnEnded <- wsm.CloseCompleted
	f.fleet.remember("ws-1", &live{client: f.client, watcher: w})

	// Assert
	select {
	case err := <-answered:
		if err != nil || got != wsm.CloseCompleted {
			t.Fatalf("AwaitTurnEnd = (%v, %v), want the turn's end on the session that came up", got, err)
		}
	case <-time.After(5 * time.Second):
		t.Fatal("AwaitTurnEnd never answered once the session came up")
	}
}

// TestTheFleetsTurnWaitsEachAskTheirOwnWatcherWait pins that the fleet's two
// turn waits share one wait loop (awaitTurn) and differ only in the watcher
// method they ask: AwaitTurnSettled answers the watcher's settled work, which
// follows a retried failure to its retry, and AwaitTurnEnd the turn's own end.
func TestTheFleetsTurnWaitsEachAskTheirOwnWatcherWait(t *testing.T) {
	tests := []struct {
		name string
		wait func(f *Fleet) func(context.Context, ids.WorkspaceID, ids.TurnID) (wsm.TurnClose, error)
		want wsm.TurnClose
	}{
		{name: "AwaitTurnEnd asks the turn's end", wait: func(f *Fleet) func(context.Context, ids.WorkspaceID, ids.TurnID) (wsm.TurnClose, error) {
			return f.AwaitTurnEnd
		}, want: wsm.CloseFailed},
		{name: "AwaitTurnSettled asks the work's end", wait: func(f *Fleet) func(context.Context, ids.WorkspaceID, ids.TurnID) (wsm.TurnClose, error) {
			return f.AwaitTurnSettled
		}, want: wsm.CloseCompleted},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the turn's own end failed; its work, retried, completed.
			f := newFleetFixture(t)
			w := &fakeWatcher{turnEnded: make(chan wsm.TurnClose, 1), settled: make(chan wsm.TurnClose, 1)}
			w.turnEnded <- wsm.CloseFailed
			w.settled <- wsm.CloseCompleted
			f.fleet.remember("ws-1", &live{client: f.client, watcher: w})

			// Act
			got, err := tt.wait(f.fleet)(context.Background(), "ws-1", "t-1")

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("wait = (%v, %v), want %v", got, err, tt.want)
			}
		})
	}
}

// TestAwaitTurnSettledWaitsForTheSessionOfAHeldTurn pins that the settled
// wait takes the held-turn wait AwaitTurnEnd states.
func TestAwaitTurnSettledWaitsForTheSessionOfAHeldTurn(t *testing.T) {
	// Arrange: the turn is held, and the workspace has no session yet.
	f := newFleetFixture(t)
	f.db.holds = map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-1", Turn: "t-1"}}
	w := &fakeWatcher{settled: make(chan wsm.TurnClose, 1)}
	answered := make(chan error, 1)
	var got wsm.TurnClose
	go func() {
		var err error
		got, err = f.fleet.AwaitTurnSettled(context.Background(), "ws-1", "t-1")
		answered <- err
	}()

	// Act: the session comes up and the turn's work ends on it.
	w.settled <- wsm.CloseCompleted
	f.fleet.remember("ws-1", &live{client: f.client, watcher: w})

	// Assert
	select {
	case err := <-answered:
		if err != nil || got != wsm.CloseCompleted {
			t.Fatalf("AwaitTurnSettled = (%v, %v), want the work's end on the session that came up", got, err)
		}
	case <-time.After(5 * time.Second):
		t.Fatal("AwaitTurnSettled never answered once the session came up")
	}
}

func TestAwaitTurnEndOfAHeldTurnWaitsRatherThanRefusing(t *testing.T) {
	// Arrange: the turn is held, no session is up, and the caller has gone.
	f := newFleetFixture(t)
	f.db.holds = map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-1", Turn: "t-1"}}
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	_, err := f.fleet.AwaitTurnEnd(ctx, "ws-1", "t-1")

	// Assert: it waited for the session, recorded, until its context ended.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("AwaitTurnEnd = %v, want the wait cut by its context, not a refusal", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.workspace.await_turn_end",
		Message: "the turn is held until the workspace's session comes up; its end is awaited from then"}); !ok {
		t.Fatalf("records = %+v, want the wait for the session recorded", f.log.logger.Records())
	}
}

func TestAwaitTurnEndRefusesATurnNoSessionWillRun(t *testing.T) {
	retired := wsm.Tombstone{Kind: "delivered"}
	tests := []struct {
		name    string
		holds   map[ids.TurnID]wsm.HeldPrompt
		holdErr error
	}{
		{name: "a turn never held"},
		{name: "a hold already retired", holds: map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-1", Turn: "t-1", Tombstone: &retired}}},
		{name: "another workspace's hold", holds: map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-2", Turn: "t-1"}}},
		{name: "a hold that cannot be read", holdErr: errors.New("disk gone")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			f.db.holds, f.db.holdErr = tt.holds, tt.holdErr

			// Act
			_, err := f.fleet.AwaitTurnEnd(context.Background(), "ws-1", "t-1")

			// Assert
			if err == nil {
				t.Fatal("AwaitTurnEnd = nil, want a refusal: no session will run the turn")
			}
		})
	}
}

// TestAwaitTurnEndOfAHeldTurnMovesPastAWatcherClosedBeforeIt reproduces
// 2026-11-21 21:38:14: the merge queue lead awaited a held turn on an adopted
// inert shim's watcher, the session start the turn's delivery brought up
// closed that watcher, and the wait must be answered by the turn's end on
// the started session's watcher rather than by the close.
func TestAwaitTurnEndOfAHeldTurnMovesPastAWatcherClosedBeforeIt(t *testing.T) {
	tests := []struct {
		name string
		// gap installs a session entry with no watcher between the closed
		// watcher and its replacement, so the wait goes through the hold.
		gap bool
	}{
		{name: "the session start installs the next watcher"},
		{name: "the next watcher comes after a gap with none", gap: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the turn is held, and the wait stands on the
			// session-less shim's watcher.
			f := newFleetFixture(t)
			f.db.holds = map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-1", Turn: "t-1"}}
			inert := &fakeWatcher{turnErr: make(chan error)}
			started := &fakeWatcher{turnEnded: make(chan wsm.TurnClose, 1)}
			f.fleet.remember("ws-1", &live{client: f.client, watcher: inert})
			started.turnEnded <- wsm.CloseCompleted
			answered := make(chan error, 1)
			var got wsm.TurnClose
			go func() {
				var err error
				got, err = f.fleet.AwaitTurnEnd(context.Background(), "ws-1", "t-1")
				answered <- err
			}()

			// Act: the inert watcher closes before the turn reached it (the
			// unbuffered send returns once the wait standing on it took the
			// answer), and the session comes up on its own watcher, where the
			// turn ends.
			inert.turnErr <- sessionwatcher.ErrClosedBeforeTurn
			if tt.gap {
				f.fleet.remember("ws-1", &live{client: f.client})
			}
			f.fleet.remember("ws-1", &live{client: f.client, watcher: started})

			// Assert
			select {
			case err := <-answered:
				if err != nil || got != wsm.CloseCompleted {
					t.Fatalf("AwaitTurnEnd = (%v, %v), want the turn's end on the started session's watcher", got, err)
				}
			case <-time.After(5 * time.Second):
				t.Fatal("AwaitTurnEnd never answered once the started session's watcher stood")
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.workspace.await_turn_end",
				Message: "the watcher closed before the held turn reached it; its end is awaited on the workspace's next watcher"}); !ok {
				t.Fatalf("records = %+v, want the move past the closed watcher recorded", f.log.logger.Records())
			}
		})
	}
}

// TestAwaitTurnEndReturnsAWatchersCloseUnchanged pins what is NOT waited past:
// a close before a turn that was not held when the wait began (it was
// delivered elsewhere, or never submitted), and a close of a watcher that had
// the turn in hand, which merge.cutByHandover reads as ErrWatcherClosed.
func TestAwaitTurnEndReturnsAWatchersCloseUnchanged(t *testing.T) {
	tests := []struct {
		name  string
		held  bool
		close error
	}{
		{name: "a close before a turn that was not held", close: sessionwatcher.ErrClosedBeforeTurn},
		{name: "a close of a watcher that had the held turn", held: true, close: sessionwatcher.ErrWatcherClosed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			if tt.held {
				f.db.holds = map[ids.TurnID]wsm.HeldPrompt{"t-1": {Workspace: "ws-1", Turn: "t-1"}}
			}
			w := &fakeWatcher{turnErr: make(chan error, 1)}
			f.fleet.remember("ws-1", &live{client: f.client, watcher: w})
			w.turnErr <- tt.close

			// Act
			_, err := f.fleet.AwaitTurnEnd(context.Background(), "ws-1", "t-1")

			// Assert
			if err != tt.close {
				t.Fatalf("AwaitTurnEnd = %v, want the watcher's own %v", err, tt.close)
			}
		})
	}
}

// TestAwaitTurnEndSurfacesAHoldReadFailureBeforeAWatchersWait pins that the
// hold read a standing watcher's wait now begins with is refused loudly, with
// its ERROR record, rather than read as "not held".
func TestAwaitTurnEndSurfacesAHoldReadFailureBeforeAWatchersWait(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	boom := errors.New("disk gone")
	f.db.holdErr = boom
	w := &fakeWatcher{turnEnded: make(chan wsm.TurnClose, 1)}
	w.turnEnded <- wsm.CloseCompleted
	f.fleet.remember("ws-1", &live{client: f.client, watcher: w})

	// Act
	_, err := f.fleet.AwaitTurnEnd(context.Background(), "ws-1", "t-1")

	// Assert
	if !errors.Is(err, boom) {
		t.Fatalf("AwaitTurnEnd = %v, want the hold read's failure %v", err, boom)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.workspace.await_turn_end",
		Message: "could not read whether the turn awaited stands held; the wait is refused"}); !ok {
		t.Fatalf("records = %+v, want the failed hold read recorded", f.log.logger.Records())
	}
}

// TestAwaitTurnEndRecordsACallerThatLeftDuringTheHoldReadAsNoError pins that a
// hold read cut short by the caller's own cancelled context ends the wait with
// that cancellation and writes no ERROR record, only an INFO one.
func TestAwaitTurnEndRecordsACallerThatLeftDuringTheHoldReadAsNoError(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	f.db.holdErr = context.Canceled
	w := &fakeWatcher{turnEnded: make(chan wsm.TurnClose, 1)}
	f.fleet.remember("ws-1", &live{client: f.client, watcher: w})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	_, err := f.fleet.AwaitTurnEnd(ctx, "ws-1", "t-1")

	// Assert
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("AwaitTurnEnd = %v, want the caller's cancellation", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.workspace.await_turn_end"}); ok {
		t.Fatalf("records = %+v, want no ERROR record for a caller that left", f.log.logger.Records())
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.workspace.await_turn_end",
		Message: "the caller left before the hold read answered; the wait ends"}); !ok {
		t.Fatalf("records = %+v, want the INFO record of the caller leaving", f.log.logger.Records())
	}
}

func TestARelaunchedShimIsPutBackAtThePickedEffort(t *testing.T) {
	tests := []struct {
		name        string
		picked      conversationv1.AgentEffortLevel
		wantEfforts []conversationv1.AgentEffortLevel
	}{
		{name: "a workspace whose effort was picked", picked: effortLow, wantEfforts: []conversationv1.AgentEffortLevel{effortLow}},
		{name: "a workspace with no pick is asked nothing"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a rollout relaunches the session on a new shim.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
			f.picked = tt.picked

			// Act.
			if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
				t.Fatalf("Resume: %v", err)
			}

			// Assert.
			var asked []conversationv1.AgentEffortLevel
			for _, req := range f.client.efforts {
				asked = append(asked, req.GetEffort())
			}
			if !reflect.DeepEqual(asked, tt.wantEfforts) {
				t.Fatalf("SetSessionEffort asks = %v, want %v", asked, tt.wantEfforts)
			}
		})
	}
}

// A GATE WHOSE ANSWER IS IN FLIGHT OUTLIVES AN INSTALL: the answer's re-open
// runs on the installed shim, and its views retire when it settles
// (2026-11-21: a turn-end bounce retired the merge queue lead's gate mid-answer,
// and its compaction's spend panicked the footer).
func TestAnInstallKeepsAGateWhoseAnswerIsInFlightAndDropsOneNobodyAnswers(t *testing.T) {
	tests := []struct {
		name        string
		answering   bool
		wantKept    bool
		wantRetired bool
	}{
		{name: "a gate mid-answer is kept with its views", answering: true, wantKept: true},
		{name: "a gate nobody answers is dropped with its views", wantRetired: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
			f.fleet.coldGates[ws.ID] = coldGate{served: ServedColdGate{VendorSessionID: "vendor-1"}}
			if tt.answering && !f.fleet.TakeColdGate(ws.ID, "vendor-1") {
				t.Fatal("TakeColdGate refused the standing gate")
			}

			// Act
			if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
				t.Fatalf("Install: %v", err)
			}

			// Assert
			_, kept := f.fleet.coldGates[ws.ID]
			gate, drawn := f.footer.coldGates[ws.ID]
			retired := drawn && !gate.Standing
			if rowRetired := len(f.feed.retired) == 1; rowRetired != tt.wantRetired {
				t.Fatalf("retired feed rows = %v, want the gate's row retired %v", f.feed.retired, tt.wantRetired)
			}
			if kept != tt.wantKept || retired != tt.wantRetired {
				t.Fatalf("gate kept %v, views retired %v; want kept %v, retired %v", kept, retired, tt.wantKept, tt.wantRetired)
			}
		})
	}
}
