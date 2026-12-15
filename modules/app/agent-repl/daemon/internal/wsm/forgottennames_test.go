package wsm

import (
	"context"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
)

// nameOf reads WS's display name, failing the test on an error.
func nameOf(t *testing.T, s DB, ws WorkspaceID) string {
	t.Helper()
	name, err := s.WorkspaceName(context.Background(), ws)
	if err != nil {
		t.Fatalf("WorkspaceName(%s): %v", ws, err)
	}
	return name
}

func TestAWorkspacesNameIsReadWhileAndAfterItsRecordStands(t *testing.T) {
	tests := []struct {
		name string
		// act changes the registry after the workspace was registered as
		// "sample".
		act  func(t *testing.T, s *store, ws Workspace)
		want string
	}{
		{
			name: "an open workspace reads its record's name",
			act:  func(*testing.T, *store, Workspace) {},
			want: "sample",
		},
		{
			name: "a forgotten workspace reads the name its record carried",
			act: func(t *testing.T, s *store, ws Workspace) {
				if _, err := s.Forget(context.Background(), ws.ID); err != nil {
					t.Fatalf("Forget: %v", err)
				}
			},
			want: "sample",
		},
		{
			name: "a workspace renamed before it was forgotten reads its last name",
			act: func(t *testing.T, s *store, ws Workspace) {
				if err := s.SetName(context.Background(), ws.ID, "renamed"); err != nil {
					t.Fatalf("SetName: %v", err)
				}
				if _, err := s.Forget(context.Background(), ws.ID); err != nil {
					t.Fatalf("Forget: %v", err)
				}
			},
			want: "renamed",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			tt.act(t, s, ws)

			// Act
			got := nameOf(t, s, ws.ID)

			// Assert
			if got != tt.want {
				t.Fatalf("WorkspaceName = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestARetiredRepositorysWorkspaceKeepsItsName(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := closedUnder(t, s, t.TempDir())

	// Act
	if _, err := s.RetireRepository(context.Background(), ws.Repo); err != nil {
		t.Fatalf("RetireRepository: %v", err)
	}

	// Assert
	if got := nameOf(t, s, ws.ID); got != ws.Name {
		t.Fatalf("WorkspaceName = %q, want %q", got, ws.Name)
	}
}

func TestAnIdNoRecordCarriedIsNotFound(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.WorkspaceName(context.Background(), "ws-never")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("WorkspaceName = %v, want ErrNotFound", err)
	}
}

func TestAFileMigratedToForgottenNamesKeepsTheNameOfAWorkspaceForgottenLater(t *testing.T) {
	// Arrange
	path := fixtureAt(t, stepNamed(t, "forgotten_workspace_names")-1)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
		VALUES ('ws-main', 'repo-1', '/tmp/repo', 'main', 'master', 'master', 0, 0, 0, 1, 'repository')`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at)
		VALUES ('ws-child', 'repo-1', '/tmp/ws-child', 'standard-row-stage-5', 'standard-row-stage-5', 'master', 'ws-main', 1, 0, 0, 1)`)
	db, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	defer db.Close()

	// Act
	if _, err := db.Forget(context.Background(), "ws-child"); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	if got := nameOf(t, db, "ws-child"); got != "standard-row-stage-5" {
		t.Fatalf("WorkspaceName = %q, want %q", got, "standard-row-stage-5")
	}
}
