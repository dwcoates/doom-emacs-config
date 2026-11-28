package wsm

import (
	"context"
	"database/sql"
	"errors"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// THE WORKSPACE ACTIVITY its parent's footer draws: the one short sentence
// the workspace's own agent set to say what its last turn did
// (agentrepl.v1.SetWorkspaceActivity). It is kept here so a daemon restart
// draws every child's activity at once.
//
// NO ROW IS NO ACTIVITY. A new workspace has none, and a /clear drops the one
// that stood (DropWorkspaceActivity), because the conversation whose turn it
// described is gone.

// workspaceActivitiesDDL is the layout-232 step and the table a fresh file
// creates (schema.go). IT IS ADDITIVE: one new table the previous build
// never names.
const workspaceActivitiesDDL = `
CREATE TABLE workspace_activities (
  workspace_id TEXT PRIMARY KEY REFERENCES workspaces(id) ON DELETE CASCADE,
  activity     TEXT NOT NULL CHECK (activity <> '')
);
`

// errEmptyActivity refuses an empty activity: no activity is the absence of
// a row, never an empty one.
var errEmptyActivity = errors.New("an activity is never empty; no activity is no row")

// PutWorkspaceActivity records a workspace's activity, replacing any it had.
// An unknown workspace is ErrNotFound. The activity's FORMAT is the caller's
// to validate (the workspace verbs); an empty activity is a defect in the
// caller and is refused rather than stored.
func (s *store) PutWorkspaceActivity(ctx context.Context, id WorkspaceID, activity string) error {
	const op = "daemon.wsm.put_workspace_activity"
	fields := dlog.Context{"workspace": string(id), "activity": activity}
	if activity == "" {
		s.log.Error(op, "refused an empty workspace activity", withError(fields, errEmptyActivity))
		return errEmptyActivity
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var existing string
		if err := scanWorkspaceRow(ctx, tx, id, "id", &existing); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx,
			`INSERT INTO workspace_activities (workspace_id, activity) VALUES (?, ?)
			 ON CONFLICT(workspace_id) DO UPDATE SET activity = excluded.activity`,
			id, activity)
		return err
	})
}

// DropWorkspaceActivity deletes a workspace's activity, reporting whether one
// stood. A workspace with no activity is not an error.
func (s *store) DropWorkspaceActivity(ctx context.Context, id WorkspaceID) (bool, error) {
	var dropped bool
	err := s.write(ctx, "daemon.wsm.drop_workspace_activity", dlog.Context{"workspace": string(id)}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `DELETE FROM workspace_activities WHERE workspace_id = ?`, id)
		if err != nil {
			return err
		}
		dropped, err = sqlrows.TouchedRow(res)
		return err
	})
	return dropped, err
}

// WorkspaceActivityOf loads a workspace's activity; the bool is false when
// none stands.
func (s *store) WorkspaceActivityOf(ctx context.Context, id WorkspaceID) (string, bool, error) {
	var (
		out   string
		found bool
	)
	err := s.read(ctx, "daemon.wsm.workspace_activity", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		err := s.q(ctx).QueryRowContext(ctx, `SELECT activity FROM workspace_activities WHERE workspace_id = ?`, id).Scan(&out)
		if errors.Is(err, sql.ErrNoRows) {
			out, found = "", false
			return nil
		}
		if err != nil {
			return err
		}
		found = true
		return nil
	})
	if err != nil {
		return "", false, err
	}
	return out, found, nil
}
