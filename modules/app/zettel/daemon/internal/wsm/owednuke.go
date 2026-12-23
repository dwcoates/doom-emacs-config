package wsm

import (
	"context"
	"database/sql"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// owedNukeDDL is the layout-142 addition: when a PURGE of the workspace began
// (workspaces.nuke_owed_at, named for the nuke the purge replaced), NULL while
// none is under way. A purge stamps it before it deletes anything, and
// Forget, its last step, removes the row with it, so a row that carries it is
// a purge that stopped part way: a removal that failed after `git worktree
// move` set the tree aside, with the record left behind (2026-11-11). The boot
// finishes every owed purge, and nothing restores the worktree of a row that
// owes one.
//
// IT IS ADDITIVE: the build before it names no such column.
const owedNukeDDL = `
ALTER TABLE workspaces ADD COLUMN nuke_owed_at INTEGER;
`

// OwePurge records that a purge of workspace ID began AT. It is stamped before
// the purge deletes anything, so a purge that stops part way leaves the mark
// the boot finishes it from.
//
// ONLY A FINISHED WORKSPACE OWES A PURGE: the mark is written in the same
// transaction that reads the row finished, and a row reopened since the
// purger read it is refused with ErrNotFinished, nothing written. A reopen
// refuses a row that owes a purge (Reopen, ErrPurgeOwed), so the two can never
// both go ahead.
func (s *store) OwePurge(ctx context.Context, id WorkspaceID, at time.Time) error {
	const op = "daemon.wsm.owe_purge"
	fields := dlog.Context{"workspace": string(id), "at": at}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var finished bool
		if err := scanWorkspaceRow(ctx, tx, id, "closed", &finished); err != nil {
			return err
		}
		if !finished {
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFinished)
		}
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET nuke_owed_at = ? WHERE id = ?`, sqlrows.Nanos(at), id)
		if err != nil {
			return err
		}
		return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
	})
}
