package wsm

// retireParksInRemoteControlDDL is the layout-226 repair (owner ruling,
// 2026-11-27): a workspace whose remote control is on never parks, so every
// park an earlier build recorded for one is retired, and the boot starts the
// shim it stood for (bringup.WasUpFacts). Without it the workspace's standing
// would read both parked and in remote control, which Store.Standing answers
// as a broken invariant.
//
// THE MODE IS THE ONE readRemoteControl DERIVES, spelled in SQL: a held queue
// bypass lift turns it on over everything, a recorded mode is the mode, and
// with none recorded the repository's main worktree is on.
const retireParksInRemoteControlDDL = `
UPDATE sessions
SET terminal_kind = NULL, terminal_detail = NULL, terminal_at = NULL
WHERE terminal_kind = 'parked'
  AND workspace_id IN (
    SELECT w.id
    FROM workspaces AS w
    JOIN repositories AS r ON r.id = w.repo_id
    LEFT JOIN workspace_remote_control AS rc ON rc.workspace_id = w.id
    LEFT JOIN queue_bypass_holders AS h ON h.workspace_id = w.id
    WHERE COALESCE(h.lifted_remote_control, 0) = 1
       OR COALESCE(rc.enabled, w.dir = r.dir) = 1
  );
`
