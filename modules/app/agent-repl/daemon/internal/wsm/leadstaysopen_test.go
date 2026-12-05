package wsm

import (
	"context"
	"database/sql"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
)

func TestARepositoryLeadIsNeverBackloggedOrClosed(t *testing.T) {
	tests := []struct {
		name  string
		write func(s *store, lead WorkspaceID) error
	}{
		{name: "a backlog", write: func(s *store, lead WorkspaceID) error {
			return s.SetBacklogged(context.Background(), lead, true, instant)
		}},
		{name: "a family hide", write: func(s *store, lead WorkspaceID) error {
			_, err := s.HideFamily(context.Background(), lead, instant)
			return err
		}},
		{name: "the user's close", write: func(s *store, lead WorkspaceID) error {
			return s.MarkClosed(context.Background(), lead, Closure{At: instant, By: CloseByUser})
		}},
		{name: "the daemon's own close", write: func(s *store, lead WorkspaceID) error {
			return s.MarkClosed(context.Background(), lead, Closure{At: instant, By: CloseByDaemon})
		}},
		{name: "a standing close request", write: func(s *store, lead WorkspaceID) error {
			return s.RequestClose(context.Background(), lead, CloseRequest{At: instant, By: CloseByAgent})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			lead := testWorkspace(t, s)

			// Act
			err := tt.write(s, lead.ID)

			// Assert
			if !errors.Is(err, ErrRepositoryLeadStaysOpen) || !IsFamilyRefusal(err) {
				t.Fatalf("write = %v, want ErrRepositoryLeadStaysOpen, a family refusal", err)
			}
			if got := scalar[string](t, s, `SELECT backlogged || ':' || closed || ':' || (close_requested_at IS NULL) FROM workspaces WHERE id = ?`, lead.ID); got != "0:0:1" {
				t.Fatalf("lead = %q (backlogged:closed:no request), want nothing written", got)
			}
			if !hasRecord(log, "debug", "", "a family rule refused the write; nothing was written") {
				t.Fatalf("records = %v, want the refusal recorded as a family rule's", log.Records())
			}
		})
	}
}

func TestTheDatabaseRefusesABackloggedOrClosedRepositoryLead(t *testing.T) {
	tests := []struct {
		name  string
		query string
	}{
		{name: "backlogged", query: `UPDATE workspaces SET backlogged = 1 WHERE id = ?`},
		{name: "closed", query: `UPDATE workspaces SET closed = 1 WHERE id = ?`},
		{name: "asked to close", query: `UPDATE workspaces SET close_requested_at = 1, close_requested_by = 'agent' WHERE id = ?`},
		{name: "a lead inserted closed", query: `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
			VALUES ('ws-born-closed', 'repo-new', '/tmp/born-closed', 'born closed', 'master', 'master', 1, 0, 0, 1, 'repository')`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the lead, and a repository with none yet for the insert.
			s, _ := testStore(t)
			lead := testWorkspace(t, s).ID
			corrupt(t, s, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-new', '/tmp/born-closed', 'new', 'master', (SELECT max(place) + 1 FROM repositories))`)
			args := []any{lead}
			if tt.name == "a lead inserted closed" {
				args = nil
			}

			// Act
			_, err := s.db().ExecContext(context.Background(), tt.query, args...)

			// Assert
			if err == nil {
				t.Fatal("the schema stored a repository's lead out of the Open section")
			}
		})
	}
}

func TestTheDatabaseKeepsBackloggingAndClosingEveryOtherWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)

	// Act
	_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET backlogged = 1, closed = 1 WHERE id = ?`, ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("closing a linked workspace by hand = %v, want it stored", err)
	}
}

func TestTheLeadsAreRestoredBesideTheIncumbentAndRefusedOnceItHasEnded(t *testing.T) {
	// Arrange: a layout-249 file whose leads are backlogged, closed and asked
	// to close, beside an ordinary workspace that is backlogged.
	path := fixtureAt(t, 249)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-a', '/tmp/r1', 'r1', 'master', 101), ('repo-b', '/tmp/r2', 'r2', 'master', 102), ('repo-c', '/tmp/r3', 'r3', 'master', 103)`)
	for _, row := range [][2]string{{"ws-hidden", "repo-a"}, {"ws-closed", "repo-b"}, {"ws-asked", "repo-c"}} {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
			VALUES (?, ?, '/tmp/' || ?, ?, 'master', 'master', 0, 0, 0, 1, 'repository')`, row[0], row[1], row[0], row[0])
	}
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at)
		VALUES ('ws-member', 'repo-a', '/tmp/member', 'member', 'member', 'master', 'ws-hidden', 0, 0, 0, 1)`)
	execRaw(t, path, `UPDATE workspaces SET backlogged = 1, backlogged_at = 5 WHERE id IN ('ws-hidden', 'ws-member')`)
	execRaw(t, path, `UPDATE workspaces SET closed = 1, closure_at = 5, closure_by = 'user', closure_how = 'closed' WHERE id = 'ws-closed'`)
	execRaw(t, path, `UPDATE workspaces SET close_requested_at = 5, close_requested_by = 'agent' WHERE id = 'ws-asked'`)
	state := func(id string) string {
		return rawScalar[string](t, path, `SELECT backlogged || ':' || closed || ':' || (close_requested_at IS NULL) FROM workspaces WHERE id = ?`, id)
	}

	// Act: the joining daemon runs the additive step while its incumbent
	// serves, and the incumbent then closes a lead, as its build may.
	joined, err := OpenJoining(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("OpenJoining on a layout-249 database: %v", err)
	}
	joined.Close()
	for id, want := range map[string]string{"ws-hidden": "0:0:1", "ws-closed": "0:0:1", "ws-asked": "0:0:1", "ws-member": "1:0:1"} {
		if got := state(id); got != want {
			t.Errorf("after the join, %s = %q (backlogged:closed:no request), want %q", id, got, want)
		}
	}
	if got := rawScalar[int](t, path, `SELECT count(*) FROM workspaces WHERE id = 'ws-closed' AND closure_at IS NULL AND closure_by IS NULL AND closure_how IS NULL`); got != 1 {
		t.Errorf("the restored lead keeps its close record")
	}
	execRaw(t, path, `UPDATE workspaces SET closed = 1 WHERE id = 'ws-closed'`)

	// Act: the daemon serves alone.
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open once the incumbent has ended: %v", err)
	}
	handle.Close()

	// Assert: the lead the incumbent closed is restored, and refused from now on.
	if got := state("ws-closed"); got != "0:0:1" {
		t.Errorf("after the constraint, ws-closed = %q, want it restored", got)
	}
	db, err := sql.Open("sqlite", path)
	if err != nil {
		t.Fatal(err)
	}
	defer db.Close()
	if _, err := db.Exec(`UPDATE workspaces SET closed = 1 WHERE id = 'ws-closed'`); err == nil {
		t.Fatal("after the constraint, the database stored a closed repository lead")
	}
	if restored, constraint := migrationTo(t, 250), migrationTo(t, 251); restored.Kind != MigrationAdditive || constraint.Kind != MigrationConstraint {
		t.Fatalf("migrations 250 and 251 are %v and %v, want additive then a constraint", restored.Kind, constraint.Kind)
	}
}
