# Closing a workspace over its unfinished work

`SPC j d` and `SPC TAB d` refused to close a workspace with unfinished work.
The owner ruled (2026-12-22) that an open workspace can always be closed: the
refusal becomes a y/n question, and a yes closes over the work.

## Landed changes

### `force` on the delivered and abandoned arms

- WHAT: `agentrepl.v1.FinishWorkspaceDelivered.force` and
  `agentrepl.v1.FinishWorkspaceAbandoned.force`, both `bool`, tag 3.
- WHY: the daemon's refusals stay as they are, so an agent's or a first ask
  still loses nothing; only the user's confirmed resend destroys work.
- A bool beside `deparent_children`, since it selects no other data. FALSE is
  the finish every earlier build makes.
- Consequences:
  - Only the user may force, and never with `stand`.
  - The turn is interrupted, live work ends with the session, the workspace's
    merge leaves its queue (`merge.CauseForcedFinish`, which tells nobody and
    restarts no session), and the worktree is removed with what it holds.
  - With `deparent_children`, merges landing into the workspace are taken off
    and discarded.
  - A held lease (a shim relaunch, a stand-down, the drain) and a merge
    already deploying still refuse: finishing under either removes a worktree
    something else is using. The family rule still asks its own question.
