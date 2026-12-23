package wsm

import (
	"context"
	"testing"

	"zettel/daemon/internal/dlog"
)

// backloggedChildrenFixture is a layout-233 file holding a shown parent, a
// child of it backlogged, a child of it shown, and a top-level workspace
// backlogged.
func backloggedChildrenFixture(t *testing.T) string {
	t.Helper()
	path := fixtureAt(t, 233)
	for _, row := range [][4]any{
		{"ws-parent", nil, 0, nil},
		{"ws-backlogged-child", "ws-parent", 1, 7},
		{"ws-shown-child", "ws-parent", 0, nil},
		{"ws-backlogged-top", nil, 1, 9},
	} {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at, backlogged, backlogged_at)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', ?, 0, 0, 0, 1, ?, ?)`, row[0], row[0], row[0], row[0], row[1], row[2], row[3])
	}
	return path
}

// openedPast233 opens PATH, so layout 234 runs over it.
func openedPast233(t *testing.T, path string, log dlog.Logger) {
	t.Helper()
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(log))
	if err != nil {
		t.Fatalf("Open on a layout-233 database: %v", err)
	}
	handle.Close()
}

func TestTheUnparentBackloggedChildrenStepIsAdditiveWithARowRepair(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 234)

	// Assert
	if step.Name != "unparent_backlogged_children" || step.Kind != MigrationAdditive || step.Rewrite == nil || step.DDL != "" {
		t.Fatalf("migration 234 = %s (%v), want unparent_backlogged_children, additive, a row repair alone", step.Name, step.Kind)
	}
}

func TestTheUnparentBackloggedChildrenStepClearsOnlyABackloggedChildsParent(t *testing.T) {
	tests := []struct {
		name, workspace, wantParent string
	}{
		{name: "a backlogged child is unparented", workspace: "ws-backlogged-child", wantParent: "none"},
		{name: "a shown child keeps its parent", workspace: "ws-shown-child", wantParent: "ws-parent"},
		{name: "a backlogged top-level workspace stays top-level", workspace: "ws-backlogged-top", wantParent: "none"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := backloggedChildrenFixture(t)

			// Act
			openedPast233(t, path, dlog.NewTestLogger())

			// Assert
			if got := rawScalar[string](t, path, `SELECT coalesce(parent_id, 'none') FROM workspaces WHERE id = ?`, tt.workspace); got != tt.wantParent {
				t.Fatalf("parent of %s = %s, want %s", tt.workspace, got, tt.wantParent)
			}
			if got := rawScalar[int](t, path, `SELECT backlogged FROM workspaces WHERE id = ?`, tt.workspace); (got == 1) != (tt.workspace != "ws-shown-child") {
				t.Fatalf("backlogged of %s = %d, want it as it was", tt.workspace, got)
			}
		})
	}
}

func TestTheUnparentBackloggedChildrenStepRecordsEachUnparenting(t *testing.T) {
	// Arrange
	path := backloggedChildrenFixture(t)
	log := dlog.NewTestLogger()

	// Act
	openedPast233(t, path, log)

	// Assert
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.wsm.open",
		Message: "unparented a workspace backlogged before a backlogged workspace had no parent",
		Match: func(r dlog.Record) bool {
			return r.Context["workspace"] == "ws-backlogged-child" && r.Context["former_parent"] == "ws-parent"
		}}); !ok {
		t.Fatalf("records = %v, want the child's unparenting recorded with its former parent", log.Records())
	}
	if record, ok := recordFor(log, "daemon.wsm.open", "info", "unparented every workspace backlogged under a parent"); !ok || record.Context["unparented"] != 1 {
		t.Fatalf("records = %v, want the repair recorded with its 1 row", log.Records())
	}
}
