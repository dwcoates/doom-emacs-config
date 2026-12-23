package wsm

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
)

// mustPutActivity records ACTIVITY for WS, failing the test on any error.
func mustPutActivity(t *testing.T, s *store, ws WorkspaceID, activity string) {
	t.Helper()
	if err := s.PutWorkspaceActivity(context.Background(), ws, activity); err != nil {
		t.Fatalf("PutWorkspaceActivity(%q): %v", activity, err)
	}
}

// activityOf reads WS's activity back, failing the test on an error.
func activityOf(t *testing.T, s *store, ws WorkspaceID) (string, bool) {
	t.Helper()
	activity, found, err := s.WorkspaceActivityOf(context.Background(), ws)
	if err != nil {
		t.Fatalf("WorkspaceActivityOf: %v", err)
	}
	return activity, found
}

func TestAWorkspaceActivityRoundTrips(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	mustPutActivity(t, s, ws.ID, "Fixed the footer.")

	// Assert
	if got, found := activityOf(t, s, ws.ID); !found || got != "Fixed the footer." {
		t.Fatalf("activity = %q (found=%v), want %q", got, found, "Fixed the footer.")
	}
}

func TestAWorkspaceWithNoActivityReadsNone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	_, found := activityOf(t, s, ws.ID)

	// Assert
	if found {
		t.Fatalf("a workspace that never set an activity read one")
	}
}

func TestPuttingAnActivityReplacesTheOneStanding(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	mustPutActivity(t, s, ws.ID, "Fixed the footer.")

	// Act
	mustPutActivity(t, s, ws.ID, "Fixed the topbar.")

	// Assert
	if got, _ := activityOf(t, s, ws.ID); got != "Fixed the topbar." {
		t.Fatalf("activity = %q, want the replacement", got)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspace_activities`); n != 1 {
		t.Fatalf("%d activity rows stand, want one", n)
	}
}

func TestAnActivityOfAnUnknownWorkspaceIsNotFound(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.PutWorkspaceActivity(context.Background(), "ws-gone", "Fixed the footer.")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("PutWorkspaceActivity = %v, want ErrNotFound", err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspace_activities`); n != 0 {
		t.Fatalf("%d activity rows stand, want none", n)
	}
}

func TestAnEmptyActivityIsRefused(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.PutWorkspaceActivity(context.Background(), ws.ID, "")

	// Assert
	if !errors.Is(err, errEmptyActivity) {
		t.Fatalf("PutWorkspaceActivity = %v, want errEmptyActivity", err)
	}
	if _, found := activityOf(t, s, ws.ID); found {
		t.Fatalf("a refused activity was stored")
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.put_workspace_activity"})
	if !ok || rec.Context["workspace"] != string(ws.ID) {
		t.Fatalf("no error record naming the workspace: %+v", log.Records())
	}
}

func TestDroppingAnActivityDeletesIt(t *testing.T) {
	tests := []struct {
		name string
		seed bool
	}{
		{name: "one stands", seed: true},
		{name: "none stands", seed: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			if tt.seed {
				mustPutActivity(t, s, ws.ID, "Fixed the footer.")
			}

			// Act
			dropped, err := s.DropWorkspaceActivity(context.Background(), ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("DropWorkspaceActivity = %v, want nil", err)
			}
			if dropped != tt.seed {
				t.Fatalf("DropWorkspaceActivity reported dropped=%v, want %v", dropped, tt.seed)
			}
			if _, found := activityOf(t, s, ws.ID); found {
				t.Fatalf("a dropped activity still stands")
			}
		})
	}
}

func TestForgettingAWorkspaceDeletesItsActivity(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	mustPutActivity(t, s, ws.ID, "Fixed the footer.")

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	if n := scalar[int](t, s, `SELECT count(*) FROM workspace_activities`); n != 0 {
		t.Fatalf("%d activity rows outlived their workspace, want none", n)
	}
}

func TestAnEmptyStoredActivityIsRefusedByTheTable(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	mustPutActivity(t, s, ws.ID, "Fixed the footer.")

	// Act
	_, err := s.db().ExecContext(context.Background(), `UPDATE workspace_activities SET activity = ''`)

	// Assert
	if err == nil {
		t.Fatalf("the table stored an empty activity; no activity is no row")
	}
}
