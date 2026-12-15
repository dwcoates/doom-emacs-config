# Waiting on another repository's change

- **WAITING ON ANOTHER REPOSITORY'S CHANGE.** When this workspace's work
  must wait until another workspace's change (often in another repository)
  has landed. Never poll for any of these.
  - The pull request is known: `workspace pr-subscribe here -pr URL -events
    state,merge_queue`. Act when the `state` notice says it merged.
  - The pull request is not opened yet: `workspace subscribe OTHER -events
    finished`, naming OTHER by its workspace name, in any repository. The
    daemon follows the merge of every pull request OTHER owns or comes to
    own for this workspace (`subscribe.md`), so its merge is told without a
    `pr-subscribe`; add `merge_queue` progress by `pr-subscribe` only when
    the work needs it. `workspace status OTHER` shows the pull requests it
    already owns under `links`.
  - A change landing through agent-repl's own merge queue (no pull request)
    is told by `workspace subscribe OTHER` (the default lifecycle bundle
    tells deployed (the change is done: in agent-repl's own repository once the
    merge queue lead approves its deploy, after any remediations, and
    elsewhere when its merge lands), or evicted with a reason; there is no
    notice that a branch merely landed).
    OTHER need not have a merge in line yet. The queue as a whole is told by
    `/agent-repl-merge-queue`'s `merge-queue subscribe -repository DIR`, which
    tells only depleted, paused and resumed.
