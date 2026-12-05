package wsm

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
