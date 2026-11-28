package wsm

import (
	"context"
	"database/sql"

	"agent-repld/internal/dlog"
)

// inRemoteControlPredicate selects the workspaces whose remote control is on,
// the ONE spelling of that set in SQL: the layout-227 repair and the two retires
// below are each built from it, so none of them can drift from the others.
//
// THE MODE IS THE ONE readRemoteControl DERIVES, spelled in SQL: a held queue
// bypass lift turns it on over everything, a recorded mode is the mode, and
// with none recorded the repository's main worktree is on.
const inRemoteControlPredicate = `workspace_id IN (
    SELECT w.id
    FROM workspaces AS w
    JOIN repositories AS r ON r.id = w.repo_id
    LEFT JOIN workspace_remote_control AS rc ON rc.workspace_id = w.id
    LEFT JOIN queue_bypass_holders AS h ON h.workspace_id = w.id
    WHERE COALESCE(h.lifted_remote_control, 0) = 1
       OR COALESCE(rc.enabled, w.dir = r.dir) = 1
  )`

// parkedInRemoteControlWhere is the WHERE clause every retire of a park in
// remote control shares.
const parkedInRemoteControlWhere = `
WHERE terminal_kind = 'parked'
  AND ` + inRemoteControlPredicate

// retireParksInRemoteControlDDL is the layout-227 repair (owner ruling,
// 2026-11-27): a workspace whose remote control is on never parks, so every
// park an earlier build recorded for one is retired, and the boot starts the
// shim it stood for (bringup.WasUpFacts). Without it the workspace's standing
// would read both parked and in remote control, which Store.Standing answers
// as a broken invariant.
//
// The repair covers only what was written before this build opened the store.
// The predecessor build writes to the shared store until it exits, and its
// drain may park a workspace in remote control after the repair ran; those
// parks are retired where this build takes the record over
// (RetireParkInRemoteControl at a session start, RetireParksInRemoteControl at
// the takeover).
const retireParksInRemoteControlDDL = `
UPDATE sessions
SET terminal_kind = NULL, terminal_detail = NULL, terminal_at = NULL` + parkedInRemoteControlWhere + `;
`

// selectParksInRemoteControlSQL answers the workspaces the repair would retire.
const selectParksInRemoteControlSQL = `SELECT workspace_id FROM sessions` + parkedInRemoteControlWhere + `
ORDER BY workspace_id`

// retireParkInRemoteControlSQL retires one workspace's park in remote control.
const retireParkInRemoteControlSQL = `
UPDATE sessions
SET terminal_kind = NULL, terminal_detail = NULL, terminal_at = NULL` + parkedInRemoteControlWhere + `
  AND workspace_id = ?`

const opRetireParkInRemoteControl = "daemon.wsm.retire_park_in_remote_control"

// RetireParksInRemoteControl retires, in one write transaction, every park
// recorded for a workspace whose remote control is on, answering the
// workspaces retired (none is an empty answer, not an error).
//
// It exists because the layout-227 repair runs once, when this build opens the
// store, while the predecessor build keeps writing until it exits: an older
// build's drain may park a workspace in remote control after the repair. The
// takeover, where this build serves every workspace and the predecessor's
// writes are over, retires those parks through here.
func (s *store) RetireParksInRemoteControl(ctx context.Context) ([]WorkspaceID, error) {
	var retired []WorkspaceID
	err := s.write(ctx, opRetireParkInRemoteControl, dlog.Context{}, func(ctx context.Context, tx *sql.Tx) error {
		ids, err := listRows(ctx, tx, selectParksInRemoteControlSQL, func(row interface{ Scan(...any) error }) (WorkspaceID, error) {
			var id WorkspaceID
			err := row.Scan(&id)
			return id, err
		})
		if err != nil {
			return err
		}
		retired = ids
		if len(retired) == 0 {
			return nil
		}
		_, err = tx.ExecContext(ctx, retireParksInRemoteControlDDL)
		return err
	})
	if err != nil {
		return nil, err
	}
	for _, id := range retired {
		s.log.Info(opRetireParkInRemoteControl, "retired the park an earlier build recorded for a workspace in remote control; a workspace in remote control never parks", dlog.Context{"workspace": string(id)})
	}
	if retired == nil {
		retired = []WorkspaceID{}
	}
	return retired, nil
}

// RetireParkInRemoteControl retires workspace ID's park when its remote
// control is on, answering whether a park was retired.
//
// It exists for the same reason as RetireParksInRemoteControl: the
// predecessor build writes until it exits, so a park it records after the
// layout-227 repair is retired where this build takes the record over, here
// at the start of the workspace's session.
func (s *store) RetireParkInRemoteControl(ctx context.Context, id WorkspaceID) (bool, error) {
	fields := dlog.Context{"workspace": string(id)}
	var retired bool
	err := s.write(ctx, opRetireParkInRemoteControl, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, retireParkInRemoteControlSQL, id)
		if err != nil {
			return err
		}
		n, err := res.RowsAffected()
		if err != nil {
			return err
		}
		retired = n > 0
		return nil
	})
	if err != nil {
		return false, err
	}
	if retired {
		s.log.Info(opRetireParkInRemoteControl, "retired the park an earlier build recorded for a workspace in remote control; a workspace in remote control never parks", fields)
	}
	return retired, nil
}
