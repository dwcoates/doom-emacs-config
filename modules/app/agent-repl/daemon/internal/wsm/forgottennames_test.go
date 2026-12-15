package wsm

import (
	"context"
	"errors"
	"fmt"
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

// forgottenLandedNamesFixture is a file at the layout before the
// forgotten_landed_names repair, with the main workspace "ws-main" standing,
// and ROWS run against it, then opened (and so migrated) by the current build.
func forgottenLandedNamesFixture(t *testing.T, rows ...string) DB {
	t.Helper()
	db, _ := forgottenLandedNamesFile(t, rows...)
	return db
}

// forgottenLandedNamesFile is forgottenLandedNamesFixture's file and its path.
func forgottenLandedNamesFile(t *testing.T, rows ...string) (DB, string) {
	t.Helper()
	path := fixtureAt(t, stepNamed(t, "forgotten_landed_names")-1)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
		VALUES ('ws-main', 'repo-1', '/tmp/repo', 'main', 'master', 'master', 0, 0, 0, 1, 'repository')`)
	for _, row := range rows {
		execRaw(t, path, row)
	}
	db, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	t.Cleanup(func() { db.Close() })
	return db, path
}

// landingRow is a merge_landings row of workspace WS landed as NAME at AT.
func landingRow(head, ws, name string, at int) string {
	return fmt.Sprintf(`INSERT INTO merge_landings (repo_key, head, path, branch, workspace_id, workspace_name, landed_at)
		VALUES ('/tmp/repo/.git', '%s', 'queue', '%s', '%s', '%s', %d)`, head, name, ws, name, at)
}

func TestTheForgottenLandedNamesRepairNamesWorkspacesPurgedBeforeNamesWereKept(t *testing.T) {
	tests := []struct {
		name string
		rows []string
		ws   WorkspaceID
		want string
	}{
		{
			name: "a purged workspace that landed reads the name it landed as",
			rows: []string{landingRow("h1", "ws-purged", "standard-row-stage-5", 1)},
			ws:   "ws-purged",
			want: "standard-row-stage-5",
		},
		{
			name: "a purged workspace that landed twice reads the name of its latest landing",
			rows: []string{landingRow("h1", "ws-purged", "first-name", 1), landingRow("h2", "ws-purged", "last-name", 2)},
			ws:   "ws-purged",
			want: "last-name",
		},
		{
			name: "a landing with no name names no one",
			rows: []string{landingRow("h1", "ws-purged", "named", 1), landingRow("h2", "ws-purged", "", 2)},
			ws:   "ws-purged",
			want: "named",
		},
		{
			name: "a standing workspace reads its record's name over its landing's",
			rows: []string{landingRow("h1", "ws-main", "landed-as", 1)},
			ws:   "ws-main",
			want: "main",
		},
		{
			name: "a name the trigger kept is never overwritten",
			rows: []string{
				`INSERT INTO forgotten_workspace_names (workspace_id, name) VALUES ('ws-purged', 'kept')`,
				landingRow("h1", "ws-purged", "landed-as", 1),
			},
			ws:   "ws-purged",
			want: "kept",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			db := forgottenLandedNamesFixture(t, tt.rows...)

			// Act
			got := nameOf(t, db, tt.ws)

			// Assert
			if got != tt.want {
				t.Fatalf("WorkspaceName(%s) = %q, want %q", tt.ws, got, tt.want)
			}
		})
	}
}

func TestTheForgottenLandedNamesRepairLeavesAStandingWorkspaceOutOfTheForgottenNames(t *testing.T) {
	// Arrange
	db, path := forgottenLandedNamesFile(t, landingRow("h1", "ws-main", "landed-as", 1))
	db.Close()

	// Act
	got := rawScalar[int](t, path, `SELECT COUNT(*) FROM forgotten_workspace_names WHERE workspace_id = 'ws-main'`)

	// Assert
	if got != 0 {
		t.Fatalf("forgotten names of ws-main = %d, want 0: its record stands", got)
	}
}

func TestAWorkspacePurgedBeforeNamesWereKeptThatNeverLandedIsNotFound(t *testing.T) {
	// Arrange
	db := forgottenLandedNamesFixture(t, landingRow("h1", "ws-other", "other", 1))

	// Act
	_, err := db.WorkspaceName(context.Background(), "ws-never-landed")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("WorkspaceName = %v, want ErrNotFound: nothing in the state holds its name", err)
	}
}

func TestTheForgottenLandedNamesStepIsAdditive(t *testing.T) {
	// Act
	m := migrationTo(t, stepNamed(t, "forgotten_landed_names"))

	// Assert
	if m.Kind != MigrationAdditive {
		t.Fatalf("the forgotten_landed_names step is %v, want additive: its rows read as the trigger's", m.Kind)
	}
}
