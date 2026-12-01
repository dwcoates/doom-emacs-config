package wsm

import (
	"context"
	"testing"
)

// coldGateBackloggedFixture is a file at the layout before the cold-gate
// backlog's column is dropped, holding one workspace the daemon moved into
// the backlog at its cold gate and one shown workspace.
func coldGateBackloggedFixture(t *testing.T) string {
	t.Helper()
	path := fixtureAt(t, stepNamed(t, "retired_cold_gate_backlog")-1)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, backlogged, backlogged_at, cold_gate_backlogged_at)
		VALUES ('ws-moved', 'repo-1', '/tmp/ws-moved', 'moved', 'moved', 'master', 0, 0, 0, 1, 1, 5, 3)`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at)
		VALUES ('ws-shown', 'repo-1', '/tmp/ws-shown', 'shown', 'shown', 'master', 0, 0, 0, 1)`)
	return path
}

func TestTheColdGateBacklogRetirementKeepsEveryBacklog(t *testing.T) {
	tests := []struct {
		name  string
		query string
		want  string
	}{
		{name: "the gate's column is retired", query: `SELECT count(*) FROM pragma_table_info('workspaces') WHERE name = 'cold_gate_backlogged_at'`, want: "0"},
		{name: "a workspace moved at its gate stays backlogged", query: `SELECT backlogged || ',' || backlogged_at FROM workspaces WHERE id = 'ws-moved'`, want: "1,5"},
		{name: "a shown workspace stays shown", query: `SELECT backlogged || ',' || coalesce(backlogged_at, 'null') FROM workspaces WHERE id = 'ws-shown'`, want: "0,null"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := coldGateBackloggedFixture(t)

			// Act
			handle, err := Open(context.Background(), path, WithUnsyncedWrites())
			if err != nil {
				t.Fatalf("Open: %v", err)
			}
			handle.Close()

			// Assert
			if got := rawScalar[string](t, path, tt.query); got != tt.want {
				t.Fatalf("%s = %q, want %q", tt.query, got, tt.want)
			}
		})
	}
}

func TestAFreshFileHasNoColdGateBacklogColumn(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	got := scalar[int](t, s, `SELECT count(*) FROM pragma_table_info('workspaces') WHERE name = 'cold_gate_backlogged_at'`)

	// Assert
	if got != 0 {
		t.Fatalf("workspaces.cold_gate_backlogged_at exists %d times on a fresh file, want 0", got)
	}
}
