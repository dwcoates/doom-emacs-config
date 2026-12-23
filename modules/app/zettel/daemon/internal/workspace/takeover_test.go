package workspace

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"
	"time"

	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// moving is a served workspace and the shim its session is to move to.
func moving(t *testing.T) (f *fleetFixture, ws wsm.Workspace, next *fakeClient) {
	t.Helper()
	f = newFleetFixture(t)
	ws = f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	return f, ws, &fakeClient{response: startedResponse("vendor-1"), pid: 5151}
}

// moveRecorded reports a take-over record at level whose message holds says.
func moveRecorded(f *fleetFixture, level, says string) bool {
	_, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: level, Operation: opTakeOver, Match: func(rec dlog.Record) bool {
		return strings.Contains(rec.Message, says)
	}})
	return ok
}

// letGoSession names a session its shim let go.
var letGoSession = &shimv1.DetachedSession{CarryPath: "/carry/w1.bin"}

// served answers the shim the fleet holds for ws.
func served(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) shimclient.Client {
	t.Helper()
	c, ok := f.fleet.Client(ws)
	if !ok {
		t.Fatalf("the fleet holds no shim for %q", ws)
	}
	return c
}

func TestTakeUpHasTheNextShimAttachToTheLetGoSession(t *testing.T) {
	// Arrange
	f, ws, next := moving(t)

	// Act
	err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession)

	// Assert
	if err != nil {
		t.Fatalf("TakeUp: %v", err)
	}
	if len(next.requests) != 1 {
		t.Fatalf("StartSession requests = %d, want one", len(next.requests))
	}
	asked := next.requests[0]
	if asked.GetAttach().GetDetached().GetCarryPath() != "/carry/w1.bin" || asked.GetProfile() == nil || asked.GetWorkspaceName() != "name-w1" {
		t.Fatalf("StartSession = %v, want the attach with the workspace's name and profile", asked)
	}
}

func TestTakeUpKeepsTheWatcherAndServesTheNextShim(t *testing.T) {
	// Arrange
	f, ws, next := moving(t)
	watchers := len(f.openings)

	// Act
	err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession)

	// Assert
	if err != nil {
		t.Fatalf("TakeUp: %v", err)
	}
	if got := served(t, f, ws.ID); got != shimclient.Client(next) {
		t.Fatalf("the fleet serves %v, want the next shim", got)
	}
	if len(f.openings) != watchers || f.watcher.closed || !slices.Equal(f.watcher.moves, []string{"take_up: 5151"}) {
		t.Fatalf("watchers started = %d, closed = %v, told %v; want the one watcher moved", len(f.openings)-watchers, f.watcher.closed, f.watcher.moves)
	}
	if !moveRecorded(f, dlog.LevelInfo, "the running session is served by the new shim") {
		t.Fatalf("records = %+v, want the move at INFO", f.log.logger.Records())
	}
}

// A DEATH AFTER A MOVE IS THE NEXT SHIM'S: the watcher's sinks were built for
// the shim it started on.
func TestADepartureAfterAMoveIsRecordedForTheNextShim(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	var sinks sessionwatcher.Sinks
	f.onStartWatcherSinks = func(s sessionwatcher.Sinks) { sinks = s }
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	next := &fakeClient{response: startedResponse("vendor-1"), pid: 5151}
	if err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession); err != nil {
		t.Fatalf("TakeUp: %v", err)
	}

	// Act
	sinks.Lifecycle.OnDeparted(ws.ID, nil, sessionwatcher.Departure{Cause: sessionwatcher.DepartureLinkDead})
	if err := inflight.Default.AwaitIdleFor(context.Background(), []string{string(ws.ID)}); err != nil {
		t.Fatalf("AwaitIdleFor: %v", err)
	}

	// Assert
	if _, recorded := f.db.terminals[ws.ID]; !recorded {
		t.Fatal("the next shim's death was not recorded as this workspace's")
	}
}

func TestAFailedTakeUpLeavesTheFleetAsItWas(t *testing.T) {
	refused := &shimv1.StartSessionResponse{Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
		Cause:  &shimv1.StartSessionFailure_AttachFailed{AttachFailed: &shimv1.StartSessionAttachFailed{}},
		Detail: "the holder is gone",
	}}}
	tests := []struct {
		name    string
		arrange func(f *fleetFixture, next *fakeClient)
		want    string
	}{
		{name: "the shim refused", arrange: func(_ *fleetFixture, next *fakeClient) { next.response = refused }, want: "the holder is gone"},
		{name: "the call failed", arrange: func(_ *fleetFixture, next *fakeClient) { next.startErr = errors.New("the socket closed") }, want: "the socket closed"},
		{name: "the workspace is unreadable", arrange: func(f *fleetFixture, _ *fakeClient) { f.db.workspaceErr = errors.New("the database is shut") }, want: "the database is shut"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f, ws, next := moving(t)
			tt.arrange(f, next)

			// Act
			err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) || errors.Is(err, rollout.ErrTakenAway) {
				t.Fatalf("TakeUp = %v, want %q", err, tt.want)
			}
			if got := served(t, f, ws.ID); got != shimclient.Client(f.client) || len(f.watcher.moves) != 0 {
				t.Fatalf("the fleet serves %v, watcher told %v; want both untouched", got, f.watcher.moves)
			}
		})
	}
}

func TestASessionStoppedDuringItsMoveEndsTheNextShim(t *testing.T) {
	tests := []struct {
		name    string
		killErr error
		level   string
		says    string
	}{
		{name: "the next shim is stopped", level: dlog.LevelInfo, says: "that shim is stopped too"},
		{name: "the next shim cannot be stopped", killErr: errors.New("no such process"), level: dlog.LevelError, says: "that shim could not be stopped"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f, ws, next := moving(t)
			next.killErr = tt.killErr
			next.onStart = func() {
				if err := f.fleet.Stop(context.Background(), ws.ID, true); err != nil {
					t.Errorf("Stop: %v", err)
				}
			}

			// Act
			err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession)

			// Assert
			if !errors.Is(err, rollout.ErrTakenAway) || (tt.killErr != nil && !errors.Is(err, tt.killErr)) {
				t.Fatalf("TakeUp = %v, want the session taken away", err)
			}
			if _, held := f.fleet.Client(ws.ID); held {
				t.Fatal("the fleet holds a shim, want the workspace stopped")
			}
			if tt.killErr == nil && len(next.kills) != 1 {
				t.Fatalf("kills = %d, want the next shim ended", len(next.kills))
			}
			if !moveRecorded(f, tt.level, tt.says) {
				t.Fatalf("records = %+v, want %q at %s", f.log.logger.Records(), tt.says, tt.level)
			}
		})
	}
}

func TestATakeUpWhoseWatcherClosedStillServesTheNextShim(t *testing.T) {
	// Arrange: the stop that closed the watcher ends the session itself.
	f, ws, next := moving(t)
	f.watcher.takeUpErr = sessionwatcher.ErrWatcherClosed

	// Act
	err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession)

	// Assert
	if err != nil || served(t, f, ws.ID) != shimclient.Client(next) {
		t.Fatalf("TakeUp = %v, want the next shim held for the stop to end", err)
	}
	if !moveRecorded(f, dlog.LevelInfo, "watcher closed as the session moved") {
		t.Fatalf("records = %+v, want the closed watcher at INFO", f.log.logger.Records())
	}
}

func TestLetGoAndLostReachTheSessionsWatcher(t *testing.T) {
	// Arrange
	f, ws, _ := moving(t)

	// Act
	f.fleet.LetGo(ws.ID)
	f.fleet.Lost(ws.ID, "nothing took it up")

	// Assert
	if want := []string{"let_go", "lost: nothing took it up"}; !slices.Equal(f.watcher.moves, want) {
		t.Fatalf("the watcher was told %v, want %v", f.watcher.moves, want)
	}
}

func TestCarryHeldBackFollowsTheAccountTheNextStartRoutesTo(t *testing.T) {
	broken := errors.New("the database is shut")
	tests := []struct {
		name    string
		arrange func(f *fleetFixture, ws ids.WorkspaceID)
		held    bool
		wantErr error
	}{
		{name: "the same account", arrange: func(f *fleetFixture, ws ids.WorkspaceID) {
			f.db.sessions[ws] = wsm.Session{Workspace: ws, ConfigDir: "/config"}
		}},
		{name: "another account was selected", held: true, arrange: func(f *fleetFixture, ws ids.WorkspaceID) {
			f.db.sessions[ws] = wsm.Session{Workspace: ws, ConfigDir: "/config", SelectedConfigDir: "/work"}
		}},
		{name: "the workspace is unreadable", wantErr: broken, arrange: func(f *fleetFixture, _ ids.WorkspaceID) { f.db.workspaceErr = broken }},
		{name: "the session is unreadable", wantErr: broken, arrange: func(f *fleetFixture, _ ids.WorkspaceID) { f.db.sessionErr = broken }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f, ws, _ := moving(t)
			tt.arrange(f, ws.ID)

			// Act
			why, err := f.fleet.CarryHeldBack(context.Background(), ws.ID)

			// Assert
			if !errors.Is(err, tt.wantErr) || (why != "") != tt.held {
				t.Fatalf("CarryHeldBack = %q, %v; want held %v, error %v", why, err, tt.held, tt.wantErr)
			}
		})
	}
}

// verbWaitBound bounds a held verb's answer once its hold is released, which
// takes one goroutine wake; it is the package's bound on a hang.
const verbWaitBound = 5 * time.Second

func TestAVerbWaitsForTheShimThatTakesTheSessionUp(t *testing.T) {
	// Arrange
	f, ws, next := moving(t)
	release := f.fleet.HoldVerbs(ws.ID)
	answered := make(chan bool, 1)
	go func() {
		_, ok := f.fleet.Shim(ws.ID)
		answered <- ok
	}()
	waiting, end := context.WithTimeout(context.Background(), verbWaitBound)
	defer end()
	if _, err := f.log.logger.Await(waiting, dlog.RecordQuery{Level: dlog.LevelDebug, Operation: opTakeOver}); err != nil {
		t.Fatalf("the verb never said it waits: %v", err)
	}
	if err := f.fleet.TakeUp(context.Background(), ws.ID, next, letGoSession); err != nil {
		t.Fatalf("TakeUp: %v", err)
	}

	// Assert: the hold stands, so the waiting verb has no answer.
	select {
	case <-answered:
		t.Fatal("a verb was answered while the session moved")
	default:
	}

	// Act
	release()

	// Assert
	select {
	case ok := <-answered:
		if !ok {
			t.Fatal("the released verb found no shim")
		}
	case <-time.After(verbWaitBound):
		t.Fatal("the verb was never released")
	}
}

func TestKeepalivesNeverWaitForAMovingSession(t *testing.T) {
	// Arrange
	f, ws, _ := moving(t)
	defer f.fleet.HoldVerbs(ws.ID)()

	// Act, Assert: a wait here would never return, since nothing releases it.
	if _, ok := f.fleet.Keepalives(ws.ID); !ok {
		t.Fatal("Keepalives = none, want the shim still held")
	}
}

func TestAStaleReleaseLeavesTheNextHoldStanding(t *testing.T) {
	// Arrange
	f, ws, _ := moving(t)
	first := f.fleet.HoldVerbs(ws.ID)
	first()
	second := f.fleet.HoldVerbs(ws.ID)
	defer second()

	// Act
	first()

	// Assert
	f.fleet.mu.RLock()
	defer f.fleet.mu.RUnlock()
	if _, held := f.fleet.moving[ws.ID]; !held {
		t.Fatal("releasing an ended hold released the one standing now")
	}
}
