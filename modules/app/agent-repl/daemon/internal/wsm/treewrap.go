package wsm

import (
	"context"
	"database/sql"
	"fmt"

	"agent-repld/internal/dlog"
)

// THE COLUMN WIDTH A WORKSPACE'S NUMBERED RESPONSE TREES WRAP TO
// (agentrepl.v1.UpdateTreeWrapColumns). The webapp wraps each tree to the
// smaller of the bubble's measured room and this width, so a workspace
// remote-controlled from a phone can have trees drawn for the phone's narrow
// view. UNSET is the default and means the bubble's own measured width.

// The columns the daemon accepts. The floor is the narrowest a tree line
// stays legible at (a label, its connectors and a word); the ceiling is wider
// than any bubble draws, so a width above it is never a ceiling in effect.
const (
	// MinTreeWrapColumns is the fewest columns a width may name, inclusive.
	MinTreeWrapColumns = 20
	// MaxTreeWrapColumns is the most columns a width may name, inclusive.
	MaxTreeWrapColumns = 200
)

// TreeWrapPresets are the widths the topbar's selector offers, narrowest
// first. 40 is a phone held upright, 60 a phone held sideways, and 80 and
// 105 the editor's classic and the wrapper's former fixed width.
var TreeWrapPresets = []uint32{40, 60, 80, 105}

// treeWrapColumnsDDL is the layout-225 addition: tree_wrap_columns, the width a
// workspace's trees wrap to, NULL when none is set. IT IS ADDITIVE: the
// previous build names no such column. The fresh-file schema appends this
// same text (schema.go).
const treeWrapColumnsDDL = `
ALTER TABLE workspaces ADD COLUMN tree_wrap_columns INTEGER;
`

// TreeWrapRangeError is a width outside [MinTreeWrapColumns, MaxTreeWrapColumns].
type TreeWrapRangeError struct {
	Requested uint32
}

func (e *TreeWrapRangeError) Error() string {
	return fmt.Sprintf("wsm: %d tree-wrap columns is outside %d..%d", e.Requested, MinTreeWrapColumns, MaxTreeWrapColumns)
}

// TreeWrapColumns answers workspace ID's tree-wrap width, false when none is
// set. A workspace the registry does not hold is ErrNotFound.
func (s *store) TreeWrapColumns(ctx context.Context, id WorkspaceID) (uint32, bool, error) {
	var columns sql.NullInt64
	err := s.read(ctx, "daemon.wsm.tree_wrap_columns", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		return scanWorkspaceRow(ctx, s.q(ctx), id, "tree_wrap_columns", &columns)
	})
	if err != nil {
		return 0, false, err
	}
	return uint32(columns.Int64), columns.Valid, nil
}

// SetTreeWrapColumns records COLUMNS as workspace ID's tree-wrap width, or
// clears the setting when COLUMNS is nil. A width outside the accepted range
// is a *TreeWrapRangeError, logged here, and leaves the setting as it was.
func (s *store) SetTreeWrapColumns(ctx context.Context, id WorkspaceID, columns *uint32) error {
	const op = "daemon.wsm.set_tree_wrap_columns"
	fields := dlog.Context{"workspace": string(id), "min": MinTreeWrapColumns, "max": MaxTreeWrapColumns}
	var value any
	if columns != nil {
		fields["columns"] = *columns
		if *columns < MinTreeWrapColumns || *columns > MaxTreeWrapColumns {
			err := &TreeWrapRangeError{Requested: *columns}
			s.log.Error(op, "refused a tree-wrap width outside the accepted range", withError(fields, err))
			return err
		}
		value = int64(*columns)
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET tree_wrap_columns = ? WHERE id = ?`, value, id)
		if err != nil {
			return err
		}
		return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
	})
}
