# Finishing and opening

Finishing is the ONLY way a workspace ends. There is no closed workspace, only
a finished one.

- `workspace finished WS [-outcome landed|delivered|abandoned]
  [-placement back|front|behind=MERGE] [-version-part minor|patch
  -changelog-line TEXT] [-profile-gate] [-deparent-children] [-as-user]`
  finishes WS. `workspace finished WS -cancel [-as-user]` withdraws a finish
  that stands.
  - **`-outcome landed`** (the default) says WS's work is done and runs its
    repository's finish hooks once the turn ends, then queues its DEPLOY (the
    repository's deploy on WS's branch); its repository's lifecycle config
    decides both (`lifecycle-config.md`). WS finishes as landed once its
    deploy succeeds. Run it on `here` when this workspace is done (see
    `/agent-repl-merge-queue` for when, and for the version increment a deploy
    onto a versioned main branch carries), or on a child whose owner you are,
    after reviewing its work against yours.
    - A deploy remediation or escalation names no `-placement`: its finish
      lands directly, never in the queue, and its brief gives the command.
    - `-placement`, `-version-part`, `-changelog-line` and `-profile-gate`
      are landing-only flags, refused with `delivered` and `abandoned`.
  - **`-outcome delivered`** is work that ended with nothing for agent-repl to
    land: an answered investigation, or a change landed by other means such as
    a merged pull request. Refused `uncommitted_changes` while the worktree
    holds uncommitted or untracked changes.
  - **`-outcome abandoned`** is work given up. Its uncommitted changes are
    removed with its worktree.
  - **Every finish ends the session and removes the linked worktree.** The
    branch and the transcripts stay.
  - **A delivered or abandoned finish needs quiet:** no turn in flight (other
    than the asking turn of a finish of `here`), no live detached work, no
    queued merge, and no open children or workspaces landing into it.
  - **An undelivered held prompt never blocks a finish.** It stays held on the
    finished workspace: reopening delivers it, and the purge drops it.
  - **`-deparent-children`** finishes a delivered or abandoned WS ALONE over
    its open children: in the same write as the finish, each open child (and
    each open workspace beneath a finished child) loses its parent and stands
    in its repository's own space, with no parent, no owner and followed by
    nobody, as a peer does. Open children then never block the finish.
    - Where each lands is NOT changed. A workspace landing into WS keeps that
      landing, and its own landing is refused `parent_not_open` (its target
      finished) until it is retargeted with `workspace set CHILD -lands-into
      main` (or `-lands-into WS2`), or WS is reopened.
    - A workspace landing into WS whose merge already stands in its queue
      (in line, off it, or deploying) still refuses the finish
      (`has_open_children`, naming it in `landing_into`); land or discard
      that merge first.
    - A finish that stands records the choice and applies it when it is
      carried out. Refused with a landing.
  - **A finish something still blocks STANDS.** From the CLI, a delivered or
    abandoned finish blocked by something that clears on its own is
    registered as the workspace's standing finish request and answers `stands`
    with what it waits on (also said on stderr); a finish of `here` whose only
    blocker is its own asking turn answers `finishes_when_turn_ends`.
    agent-repl finishes the workspace the moment nothing blocks it any more,
    judging it again on every edge that can clear a blocker, and across a
    daemon restart. So a workspace never promises to "finish again once the
    child finishes"; its finish already stands.
  - The request is withdrawn by `workspace finished WS -cancel`, by any prompt
    the user sends the workspace, and by the user releasing one of its held
    prompts. A notice or another agent's prompt does not withdraw it: the
    finish waits for that turn to end.
  - While it stands, the footer reads `waiting to finish` with what it waits
    on, and `workspace status WS` reports it as `finishRequest` with its
    outcome.
  - The editor's finish gesture never stands: it is refused at once in the
    footer instead.
  - Refusal arms beyond the landing's own: `blocked`, `has_open_children`,
    `repository_lead`, `uncommitted_changes`, `worktree_removal_failed`. A
    landing whose target workspace is finished is refused `parent_not_open`.
  - **A repository's lead never finishes** (owner ruling, 2026-12-05): a
    finish or a standing finish of it is refused `repository_lead`, and
    nothing is interrupted. A repository is put away by folding its section;
    its lead leaves only with the repository (`agent-repld repository
    forget`).
- `workspace open WS` brings a finished workspace back, checking its branch
  out again. Reopening is also how rework reaches a finished workspace whose
  change needs it (the metaprompt's "Rework" section).
- **The daemon purges a finished workspace three days after its finish:** its
  transcripts, thread storage and record are deleted and its branch is kept. A
  purged workspace is gone from `workspace find` and cannot be reopened
  (`workspace open` is refused `purging` while a purge runs).
- **A workspace finishes, without asking, a workspace it created once that
  workspace has fulfilled its goal.** When this workspace has judged (from the
  child's reply, its status, or its landing) that the created workspace did
  what it was asked, it runs `workspace finished WS -outcome delivered` at once
  (`landed` when its branch must still deploy), never `workspace kill`, and
  needs no permission from the user. It then tells the user in the same
  response which workspace it finished and why. A workspace whose goal is not
  yet met, or whose work this workspace has not reviewed, stays open.
  A child that landed through `workspace finished` finishes itself, so this
  covers the children that do not.
