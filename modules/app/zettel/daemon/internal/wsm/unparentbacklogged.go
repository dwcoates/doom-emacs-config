package wsm

import (
	"context"
	"database/sql"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// LAYOUT 234 UNPARENTS EVERY BACKLOGGED WORKSPACE THAT STILL HAS A PARENT. A
// move into the backlog clears the workspace's parent now (backlogRow, owner
// ruling 2026-12-01), but every row backlogged before kept its parent: listed
// only under Backlog, it was neither nested nor counted by its parent's row,
// yet the family rules still counted it and refused the parent's close
// (eval-cache-torch-human, held open by its backlogged child
// eval-cache-sacrifice-positions). This step clears each such parent once,
// the way the hide now does (writeParent), and records each.
//
// IT IS ADDITIVE: the previous build reads a top-level backlogged row as any
// other.

// unparentBackloggedChildren is layout 234's row repair.
func unparentBackloggedChildren(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	children, err := sqlrows.ListRows(ctx, tx, `SELECT id, parent_id FROM workspaces WHERE backlogged = 1 AND parent_id IS NOT NULL ORDER BY place`,
		func(row interface{ Scan(...any) error }) (unparenting, error) {
			var u unparenting
			return u, row.Scan(&u.workspace, &u.formerParent)
		})
	if err != nil {
		return err
	}
	for _, u := range children {
		if err := clearParentAtLayout234(ctx, tx, u.workspace); err != nil {
			return err
		}
		log.Info("daemon.wsm.open", "unparented a workspace backlogged before a backlogged workspace had no parent", dlog.Context{
			"workspace": string(u.workspace), "former_parent": string(u.formerParent)})
	}
	log.Info("daemon.wsm.open", "unparented every workspace backlogged under a parent", dlog.Context{"unparented": len(children)})
	return nil
}

// clearParentAtLayout234 is the parent clear as layout 234 stood, FROZEN ON
// PURPOSE: a migration step runs against the schema of its own layout, so it
// must name no column a later layout adds (parent_follows is layout 239's,
// which writeParent writes). The subsection the workspace keeps is the one
// writeParent gives a workspace that goes top-level.
func clearParentAtLayout234(ctx context.Context, tx *sql.Tx, id WorkspaceID) error {
	res, err := tx.ExecContext(ctx, `UPDATE workspaces SET parent_id = NULL,
		subsection_id = `+ownRepoRootSubsectionAtLayout234+`
		WHERE id = ?`, id)
	if err != nil {
		return err
	}
	return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
}

// ownRepoRootSubsectionAtLayout234 is ownRepoRootSubsectionColumn as layout
// 234 stood, FROZEN with clearParentAtLayout234: the subsection a family's
// root stores (storedRootSubsectionColumn), kept only when it is of the row's
// own repository.
const ownRepoRootSubsectionAtLayout234 = `(SELECT inherited.id FROM subsections AS inherited
  WHERE inherited.id = ` + storedRootSubsectionColumn + ` AND inherited.repo_id = workspaces.repo_id)`
