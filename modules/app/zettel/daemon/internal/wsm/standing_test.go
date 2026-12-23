package wsm

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
)

func TestStandingIsOneOfTheThreeStates(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(*testing.T, *store) Workspace
		park    bool
		want    Standing
	}{
		{name: "a linked worktree with a live session is live with remote control off", arrange: testLinkedWorktree, want: StandingLiveOrdinary{}},
		{name: "a linked worktree with a parked session is parked", arrange: testLinkedWorktree, park: true, want: StandingParked{}},
		{name: "a main worktree with a live session is live with remote control on", arrange: testWorkspace, want: StandingLiveRemote{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := tt.arrange(t, s)
			putLiveSession(t, s, ws)
			if tt.park {
				if err := s.ParkSession(context.Background(), ws.ID, "idle", instant); err != nil {
					t.Fatalf("ParkSession: %v", err)
				}
			}

			// Act
			got, err := s.Standing(context.Background(), ws.ID)

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("Standing = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestStandingOfAWorkspaceWithNoSessionFollowsItsMode(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	linked := testLinkedWorktree(t, s)

	// Act
	got, err := s.Standing(context.Background(), linked.ID)

	// Assert
	if err != nil || got != (StandingLiveOrdinary{}) {
		t.Fatalf("Standing = %v, %v; want live with remote control off", got, err)
	}
}

func TestStandingOfAnUnknownWorkspaceIsRefused(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.Standing(context.Background(), "no-such-workspace")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Standing = %v, want ErrNotFound", err)
	}
}

func TestStandingNamesItsStates(t *testing.T) {
	tests := []struct {
		standing Standing
		want     string
	}{
		{StandingLiveOrdinary{}, "live_ordinary"},
		{StandingLiveRemote{}, "live_remote"},
		{StandingParked{}, "parked"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := tt.standing.String()

			// Assert
			if got != tt.want {
				t.Fatalf("String = %q, want %q", got, tt.want)
			}
		})
	}
}

// A STORE THAT HOLDS BOTH FACTS IS A BROKEN INVARIANT, answered loudly: no
// write of this build makes one, so the only way to hold one is an earlier
// build's row, here forged under the guard.
func TestStandingOfAParkedWorkspaceInRemoteControlIsAnErrorLoggedAtError(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testLinkedWorktree(t, s)
	putLiveSession(t, s, ws)
	if err := s.ParkSession(context.Background(), ws.ID, "idle", instant); err != nil {
		t.Fatalf("ParkSession: %v", err)
	}
	if _, err := s.db().ExecContext(context.Background(),
		`INSERT INTO workspace_remote_control (workspace_id, enabled) VALUES (?, 1)`, ws.ID); err != nil {
		t.Fatalf("forge a remote-control mode beside the park: %v", err)
	}

	// Act
	_, err := s.Standing(context.Background(), ws.ID)

	// Assert
	if !errors.Is(err, ErrRemoteControlOn) {
		t.Fatalf("Standing = %v, want the broken invariant surfaced", err)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.standing",
		Message: "the workspace's standing is both parked and in remote control"})
	if !ok || record.Context["invariant_violation"] == nil {
		t.Fatalf("records = %+v, want the invariant violation at error", log.Records())
	}
}
