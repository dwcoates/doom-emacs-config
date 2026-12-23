package wsm

import (
	"context"
	"database/sql"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// A LEAD'S WORKTREE MAY BE OWED (stage 1 of the spaces plan,
// docs/PLAN-sidebar-spaces-and-leads.md). A space's lead is written in the
// same transaction as its space, at its planned directory under
// `<repository>-worktrees`, before the daemon has made that worktree through
// its ordinary create machinery. Until it has, the row OWES its worktree
// (workspaces.worktree_owed_at), and that stored fact, read through
// WorktreeOwed alone, is the only way any site learns it: none infers it from
// a missing directory.
//
//   - The missing-directory settle leaves an owed workspace for its owed
//     create (it neither restores nor closes it).
//   - No session starts in an owed workspace.
//   - The keep-alive never warms one.

// WorktreeOwed reports whether the workspace still owes its worktree: its
// row was written before the daemon made its directory.
func (w Workspace) WorktreeOwed() bool { return w.WorktreeOwedAt != nil }

// worktreeOwedFailureDDL is the layout-241 addition: why the daemon could not
// make the worktree a lead owes. IT IS ADDITIVE: a nullable column the
// previous build never names.
const worktreeOwedFailureDDL = `
ALTER TABLE workspaces ADD COLUMN worktree_owed_failure TEXT;
`

// OwedWorktrees loads every open workspace that owes its worktree and has
// not failed to have it made, oldest first: the worktrees the daemon still
// has to make.
func (s *store) OwedWorktrees(ctx context.Context) ([]Workspace, error) {
	var out []Workspace
	err := s.read(ctx, "daemon.wsm.owed_worktrees", dlog.Context{}, func(ctx context.Context) error {
		loaded, err := sqlrows.ListRows(ctx, s.q(ctx), `SELECT `+workspaceColumns+` FROM workspaces
			WHERE worktree_owed_at IS NOT NULL AND worktree_owed_failure IS NULL AND NOT closed ORDER BY worktree_owed_at, place`, scanWorkspace)
		out = loaded
		return err
	})
	return out, err
}

// SettleOwedWorktree records how making workspace ID's owed worktree ended:
// made (an empty FAILURE), which clears the debt, or failed, which records
// why and leaves the debt standing, never to be made again unasked. A
// workspace that owes no worktree is refused: only an owed one is settled.
func (s *store) SettleOwedWorktree(ctx context.Context, id WorkspaceID, failure string) error {
	const op = "daemon.wsm.settle_owed_worktree"
	fields := dlog.Context{"workspace": string(id), "failure": failure}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var (
			res sql.Result
			err error
		)
		if failure == "" {
			res, err = tx.ExecContext(ctx, `UPDATE workspaces SET worktree_owed_at = NULL, worktree_owed_failure = NULL WHERE id = ? AND worktree_owed_at IS NOT NULL`, id)
		} else {
			res, err = tx.ExecContext(ctx, `UPDATE workspaces SET worktree_owed_failure = ? WHERE id = ? AND worktree_owed_at IS NOT NULL`, failure, id)
		}
		if err != nil {
			return err
		}
		return requireOneRow(res, fmt.Sprintf("wsm: workspace %s owing its worktree", id))
	})
}
