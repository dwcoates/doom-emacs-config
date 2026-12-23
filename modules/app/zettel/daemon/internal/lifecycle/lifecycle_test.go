package lifecycle

import (
	"context"
	"errors"
	"fmt"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycle/ordinary"
	"zettel/daemon/internal/lifecycle/remote"
	"zettel/daemon/internal/wsm"
)

type fakeStandings struct {
	standing wsm.Standing
	err      error
}

func (f *fakeStandings) Standing(context.Context, wsm.WorkspaceID) (wsm.Standing, error) {
	return f.standing, f.err
}

type noGates struct{}

func (noGates) RaiseProjectedGate(context.Context, *ordinary.Lifecycle, *conversationv1.SessionCold) (bool, error) {
	return false, nil
}

type noSession struct{}

func (noSession) KeepAlive(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	return nil, nil
}

func newTestRegistry(standings *fakeStandings) (*Registry, *dlog.TestLogger) {
	log := dlog.NewTestLogger()
	return NewRegistry(standings,
		func(ws ids.WorkspaceID) *ordinary.Lifecycle { return ordinary.New(ws, noGates{}) },
		func(ws ids.WorkspaceID) *remote.Lifecycle { return remote.New(ws, noSession{}, log) },
		log), log
}

func TestAWorkspaceHoldsTheLifecycleItsStandingNames(t *testing.T) {
	tests := []struct {
		name       string
		standing   wsm.Standing
		wantRemote bool
	}{
		{name: "live with remote control off is ordinary", standing: wsm.StandingLiveOrdinary{}},
		{name: "parked is ordinary", standing: wsm.StandingParked{}},
		{name: "live with remote control on is remote", standing: wsm.StandingLiveRemote{}, wantRemote: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			registry, _ := newTestRegistry(&fakeStandings{standing: tt.standing})

			// Act
			life, err := registry.Of(context.Background(), "ws-1")

			// Assert
			if err != nil {
				t.Fatalf("Of = %v", err)
			}
			_, isRemote := life.(*remote.Lifecycle)
			_, isOrdinary := life.(*ordinary.Lifecycle)
			if isRemote != tt.wantRemote || isOrdinary == tt.wantRemote {
				t.Fatalf("lifecycle = %T, want remote=%v", life, tt.wantRemote)
			}
			if life.Workspace() != "ws-1" {
				t.Fatalf("Workspace = %q, want ws-1", life.Workspace())
			}
		})
	}
}

func TestAWorkspaceKeepsItsOneLifecycleWhileItsStandingStands(t *testing.T) {
	// Arrange
	registry, _ := newTestRegistry(&fakeStandings{standing: wsm.StandingLiveOrdinary{}})

	// Act
	first, _ := registry.Of(context.Background(), "ws-1")
	second, _ := registry.Of(context.Background(), "ws-1")

	// Assert
	if first != second {
		t.Fatal("two reads of one standing minted two lifecycles, want the one")
	}
}

func TestTurningRemoteControlOnAndOffSwapsTheLifecycleAndRecordsIt(t *testing.T) {
	// Arrange
	standings := &fakeStandings{standing: wsm.StandingLiveOrdinary{}}
	registry, log := newTestRegistry(standings)
	before, _ := registry.Of(context.Background(), "ws-1")

	// Act
	standings.standing = wsm.StandingLiveRemote{}
	during, _ := registry.Of(context.Background(), "ws-1")
	standings.standing = wsm.StandingLiveOrdinary{}
	after, _ := registry.Of(context.Background(), "ws-1")

	// Assert
	if _, ok := during.(*remote.Lifecycle); !ok {
		t.Fatalf("lifecycle with remote control on = %T, want the remote one", during)
	}
	if after == before {
		t.Fatal("the ordinary lifecycle after the swap back is the stale one, want a fresh one")
	}
	if _, ok := after.(*ordinary.Lifecycle); !ok {
		t.Fatalf("lifecycle with remote control off again = %T, want the ordinary one", after)
	}
	swaps := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "info", Operation: OpRegistry, Message: "the workspace's remote-control mode swapped its lifecycle"})
	if len(swaps) != 2 || swaps[0].Context["lifecycle"] != "remote" || swaps[1].Context["lifecycle"] != "ordinary" {
		t.Fatalf("swap records = %+v, want one per swap, naming the lifecycle swapped in", swaps)
	}
}

func TestAStandingThatCannotBeReadDecidesNoLifecycleAndIsRecordedAtError(t *testing.T) {
	// Arrange
	boom := errors.New("store unreachable")
	registry, log := newTestRegistry(&fakeStandings{err: boom})

	// Act
	life, err := registry.Of(context.Background(), "ws-1")

	// Assert
	if life != nil || !errors.Is(err, boom) {
		t.Fatalf("Of = %v, %v; want the cause and no lifecycle", life, err)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: OpRegistry, Message: "could not read the workspace's standing, so its lifecycle is not decided"})
	if !ok || record.Context["workspace"] != "ws-1" || record.Context["cause"] != boom.Error() {
		t.Fatalf("records = %+v, want the failure at error with the workspace and cause", log.Records())
	}
}

// A READ ITS CALLER'S CONTEXT ENDED IS NO FAILURE: the daemon's orderly exit
// cancels a standing read under way, and records no error for it.
func TestAStandingReadItsContextEndedDecidesNoLifecycleAndIsRecordedAtInfo(t *testing.T) {
	// Arrange
	ended := fmt.Errorf("wsm: standing: %w", context.Canceled)
	registry, log := newTestRegistry(&fakeStandings{err: ended})

	// Act
	life, err := registry.Of(context.Background(), "ws-1")

	// Assert
	if life != nil || !errors.Is(err, context.Canceled) {
		t.Fatalf("Of = %v, %v; want the cancellation and no lifecycle", life, err)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: OpRegistry, Message: "the standing read ended with its caller's context, so the workspace's lifecycle is not decided"})
	if !ok || record.Context["workspace"] != "ws-1" || record.Context["cause"] != ended.Error() {
		t.Fatalf("records = %+v, want the ended read at info with the workspace and cause", log.Records())
	}
	if errs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "error"}); len(errs) != 0 {
		t.Fatalf("error records = %+v, want none for a cancelled read", errs)
	}
}

func TestOrdinaryAndRemoteNameTheirLifecycleOrReportTheOther(t *testing.T) {
	tests := []struct {
		name         string
		standing     wsm.Standing
		wantOrdinary bool
		wantRemote   bool
	}{
		{name: "ordinary", standing: wsm.StandingLiveOrdinary{}, wantOrdinary: true},
		{name: "remote", standing: wsm.StandingLiveRemote{}, wantRemote: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			registry, _ := newTestRegistry(&fakeStandings{standing: tt.standing})

			// Act
			ord, isOrdinary, err1 := registry.Ordinary(context.Background(), "ws-1")
			rem, isRemote, err2 := registry.Remote(context.Background(), "ws-1")

			// Assert
			if err1 != nil || err2 != nil || isOrdinary != tt.wantOrdinary || isRemote != tt.wantRemote || (ord != nil) != isOrdinary || (rem != nil) != isRemote {
				t.Fatalf("Ordinary = %v, %v, %v; Remote = %v, %v, %v", ord, isOrdinary, err1, rem, isRemote, err2)
			}
		})
	}
}

func TestOrdinaryAndRemoteAnswerTheFailureOfTheStandingRead(t *testing.T) {
	// Arrange
	registry, _ := newTestRegistry(&fakeStandings{err: errors.New("store unreachable")})

	// Act
	_, _, err1 := registry.Ordinary(context.Background(), "ws-1")
	_, _, err2 := registry.Remote(context.Background(), "ws-1")

	// Assert
	if err1 == nil || err2 == nil {
		t.Fatalf("Ordinary = %v, Remote = %v; want the failure from both", err1, err2)
	}
}

func TestForgottenWorkspaceGetsAFreshLifecycle(t *testing.T) {
	// Arrange
	registry, _ := newTestRegistry(&fakeStandings{standing: wsm.StandingLiveOrdinary{}})
	first, _ := registry.Of(context.Background(), "ws-1")

	// Act
	registry.Forget("ws-1")
	second, _ := registry.Of(context.Background(), "ws-1")

	// Assert
	if first == second {
		t.Fatal("a forgotten workspace kept its lifecycle")
	}
}

func TestARegistryIsNotBuiltWithoutItsCollaborators(t *testing.T) {
	log := dlog.NewTestLogger()
	ord := func(ws ids.WorkspaceID) *ordinary.Lifecycle { return ordinary.New(ws, noGates{}) }
	rem := func(ws ids.WorkspaceID) *remote.Lifecycle { return remote.New(ws, noSession{}, log) }
	tests := []struct {
		name  string
		build func()
	}{
		{name: "no standings", build: func() { NewRegistry(nil, ord, rem, log) }},
		{name: "no ordinary constructor", build: func() { NewRegistry(&fakeStandings{}, nil, rem, log) }},
		{name: "no remote constructor", build: func() { NewRegistry(&fakeStandings{}, ord, nil, log) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("NewRegistry returned, want a broken invariant to panic")
				}
			}()
			tt.build()
		})
	}
}
