# Forgetting a repository

Use it when agent-repl must stop knowing a repository: its records, and every
workspace's records under it, are deleted. Nothing on disk is touched.

- `agent-repld repository forget here|PATH`: PATH is any path inside the
  repository (relative paths count from the cwd), resolved to its main
  worktree as `repository register` resolves it.
- `agent-repld repository forget -under DIR`: every registered repository
  whose main worktree is DIR or lies beneath it. A directory holding none
  answers an empty list.
- Every session of every workspace in the repository is stood down first,
  open workspaces included. Then the repository and all its workspace records
  are deleted in one transaction: links, summaries, held prompts,
  subscriptions, sidebar subsections. The records are deleted, not hidden.
  Re-registering the directory mints fresh ones.
- No file is touched: no worktree is removed, no branch deleted. The editor
  and the webapp drop the rows when the next roster arrives.
- Each repository goes all or nothing. With `-under`, every refusal is judged
  before any session is stood down, so a refused forget changes nothing.
- Output is protojson listing each forgotten repository and its workspaces.
  Refusals print an arm and exit 6: `not_in_a_repository`,
  `unreadable_path`, `unknown_repository`, `merge_pending` (take the merge off
  its queue first), `transferring_away`, `not_yet_adopted`.
- A workspace that runs under a repository it forgets loses its own session.
  So it forgets its own repository last, or has another workspace do it.
- `-dry-run` prints the request without sending it.
