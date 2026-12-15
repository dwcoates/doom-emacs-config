# A conflict resolution declares its branch already landed

A merge whose branch duplicated work already on master (2026-12-14:
purge-unregistered-worktree's one commit, 76d23bb031, duplicated 774e33bd4b)
conflicted on rebase. Its conflict resolution, correctly judging the work
redundant, resolved to master's side, so the rebase dropped every commit. The
daemon's lost-work guard (keptCommits) cannot tell that drop from a resolution
that threw work away by mistake, so the merge failed at ERROR instead of ending
as nothing left to land. The resolving agent had no way to say what it had
judged. This change gives it one.

Design mode: autonomous.

## Assumptions

- ASSUMPTION: only the resolving agent can tell a deliberate drop from a lost
  one. Evidence tier: observed. The two commits are different patches (216
  vs 246 lines changed), so no patch-id or tree comparison identifies the
  duplication mechanically.
- ASSUMPTION: the declaration is branch-wide, not per commit. A branch with
  some redundant and some new commits needs no declaration: its kept commits
  pass keptCommits normally.
- Involved systems: the daemon (wsm, merge, server, the `agent-repld` command
  line) and the conflict brief. No frontend component.
- Non-additive changes: none to the contract. keptCommits's ERROR records were
  merged into one put-back site serving both refusal kinds.

## Iteration sequence

One increment: the request arm and its message, reusing the existing
`no_repair_turn` error arm.

## Landed changes

### `already_landed` action on UpdateMergeQueueRequest (tag 20)

- WHAT: a new action arm `UpdateMergeQueueAlreadyLanded already_landed = 20`,
  carrying the workspace and a required reason, mirroring `give_up`. The
  `no_repair_turn` error arm now also refuses an already-landed declaration
  from a workspace running no conflict resolution.
- WHY: the resolving agent's judgment must reach the daemon as a recorded
  fact, so the lost-work guard can tell a declared drop from an accidental one.
- WHY NOT a flag on `give_up`: giving up abandons the merge and hands the
  workspace back; a declared landing concludes the merge as merged with
  nothing to land, which finishes a workspace that asked to land. The two end
  the merge in opposite ways.
- WHY NOT a new error arm: the refusal is the same fact as give-up's (no
  repair turn of the right kind runs), and the caller knows its own turn.
- Consequences:
  - The declaration is persisted on the merge_queue row
    (`resolved_already_landed`, wsm layout 259) beside the resolved rebase,
    so it outlives the restart this very case crossed. Each new resolved
    rebase clears it; ClearResolvedRebase clears it.
  - A declared rebase that drops every commit leaves the branch on the tip
    (where the declaration says its work is). The merge at the front
    concludes `alreadyOn`; a waiting merge's background rebase concludes
    nothing and the front's landedOn check concludes it later.
  - A declared rebase that keeps a commit fails loudly, the branch put back:
    the declaration was contradicted.
  - An undeclared all-dropped rebase still fails at ERROR, unchanged.
