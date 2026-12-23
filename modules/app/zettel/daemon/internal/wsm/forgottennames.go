package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// forgottenNamesDDL is the layout-259 addition: the display name of every
// workspace whose record was deleted, kept after it goes.
//
// A FORGOTTEN WORKSPACE IS STILL NAMED by the rows of the workspaces it spoke
// with: an agent-to-agent message's other end, the sender of an agent-sent
// prompt, a fork's source. The purge deletes a finished workspace's record
// three days after its finish, and before this layout every such row drew its
// end unresolved from then on (2026-12-14: a child purged at 19:51 left its
// parent's feed failing to name it on every draw).
//
// THE NAME IS KEPT BY A TRIGGER on the record's delete, not by the verbs that
// delete it, so every path that deletes a record (Forget, a repository's
// retirement and its cascade, the space tree's repair) keeps its name with no
// path able to skip it. A record deleted again under the same id (never: ids
// are minted fresh) keeps the latest name.
//
// IT IS ADDITIVE: a new table and a trigger the previous build never names;
// the previous build's deletes fill it too.
const forgottenNamesDDL = `
CREATE TABLE forgotten_workspace_names (
  workspace_id TEXT PRIMARY KEY,
  name         TEXT NOT NULL
);
CREATE TRIGGER workspaces_keep_forgotten_name AFTER DELETE ON workspaces
BEGIN
  INSERT INTO forgotten_workspace_names (workspace_id, name) VALUES (OLD.id, OLD.name)
    ON CONFLICT (workspace_id) DO UPDATE SET name = excluded.name;
END;
`

// forgottenLandedNamesDDL is the layout-261 repair: the names of the
// workspaces deleted before layout 259 kept them, as far as the state still
// holds them.
//
// A WORKSPACE PURGED BEFORE THE TRIGGER LEFT NO NAME in forgotten_workspace_names,
// so the rows of the workspaces it spoke with failed to name it on every draw
// (2026-12-14: standard-row-stage-5, purged at 00:51 UTC, an hour before
// layout 259 migrated). Every workspace that landed through the queue left its
// id and name in merge_landings, which outlives the record, so the name of its
// latest landing is kept for it here, once. A workspace that never landed left
// its name nowhere and stays unnamed.
//
// A record still standing, or a name the trigger already kept, is never
// overwritten.
//
// IT IS ADDITIVE: rows in a table the previous build reads only through
// WorkspaceName, which answers them as it answers the trigger's.
const forgottenLandedNamesDDL = `
INSERT INTO forgotten_workspace_names (workspace_id, name)
SELECT m.workspace_id, m.workspace_name FROM merge_landings m
WHERE m.workspace_id != '' AND m.workspace_name != ''
  AND m.landed_at = (SELECT MAX(l.landed_at) FROM merge_landings l
                     WHERE l.workspace_id = m.workspace_id AND l.workspace_name != '')
  AND NOT EXISTS (SELECT 1 FROM workspaces w WHERE w.id = m.workspace_id)
ON CONFLICT (workspace_id) DO NOTHING;
`

// WorkspaceName answers workspace ID's display name: its record's, or the one
// it carried when its record was deleted (forgottenNamesDDL,
// forgottenLandedNamesDDL). An id no record ever carried, or one deleted
// before layout 259 that never landed, is ErrNotFound.
func (s *store) WorkspaceName(ctx context.Context, id WorkspaceID) (string, error) {
	var name string
	err := s.read(ctx, "daemon.wsm.workspace_name", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		err := s.q(ctx).QueryRowContext(ctx, `SELECT name FROM (
			SELECT name, 0 AS standing FROM workspaces WHERE id = ?
			UNION ALL
			SELECT name, 1 AS standing FROM forgotten_workspace_names WHERE workspace_id = ?
		) ORDER BY standing LIMIT 1`, id, id).Scan(&name)
		if errors.Is(err, sql.ErrNoRows) {
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
		}
		return err
	})
	return name, err
}
