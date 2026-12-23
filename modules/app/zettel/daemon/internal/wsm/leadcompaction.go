package wsm

import (
	"context"
	"database/sql"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// A WORKSPACE'S AUTO-COMPACTION (ruling B33). Every workspace's session
// compacts itself when its context fills, as the vendor does by default,
// except a repository's lead whose production checks are paused: the user's
// prompt to it pauses them, and the pause turns its auto-compaction off so
// the user's conversation is never summarized under them; their resume turns
// it back on (merge.PauseProduction, merge.ResumeProduction). The setting is
// workspaces.auto_compaction_off, read with the workspace
// (Workspace.AutoCompactionOff), and every session start puts it in force.

// SetAutoCompactionOff records whether workspace WS's session never compacts
// itself, answering whether that changed anything. An unknown workspace is
// ErrNotFound.
func (s *store) SetAutoCompactionOff(ctx context.Context, ws WorkspaceID, off bool) (bool, error) {
	const op = "daemon.wsm.set_auto_compaction_off"
	var changed bool
	err := s.write(ctx, op, dlog.Context{"workspace": string(ws), "off": off}, func(ctx context.Context, tx *sql.Tx) error {
		var current bool
		if err := scanWorkspaceRow(ctx, tx, ws, "auto_compaction_off", &current); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET auto_compaction_off = ? WHERE id = ? AND auto_compaction_off <> ?`, off, string(ws), off)
		if err != nil {
			return err
		}
		changed, err = sqlrows.TouchedRow(res)
		return err
	})
	return changed, err
}
