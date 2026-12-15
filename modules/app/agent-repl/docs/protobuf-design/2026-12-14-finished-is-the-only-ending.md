# Finished is the only way a workspace ends

A workspace used to end in five half-overlapping ways: `CloseWorkspace` (a view
act that deleted nothing), `KillWorkspace` (forced session death, which also
closed it), `NukeWorkspace` (session killed, worktree and branch deleted, record
forgotten), `ForgetWorkspace` (record forgotten, files kept) and
`FinishWorkspace` (deploy the branch, then close). Closed workspaces kept their
worktrees, transcripts and records forever, so they piled up on disk. The owner
ruled (2026-12-14) that finishing is the ONLY way a workspace ends: there is no
"closed" workspace any more, only finished ones, and a finished workspace is
purged automatically three days later.

## Core design principles

### P1. Finishing is the only way a workspace ends

- In the owner's terms: "finished should SEMANTICALLY be the only way to close a
  workspace; there's no longer a closed workspace, there's just finished
  workspaces."
- Consequences for the contract:
  - `CloseWorkspace`, `NukeWorkspace` and `ForgetWorkspace` are deleted.
    `FinishWorkspace` is the one verb that ends a workspace.
  - Every "closed" state, arm and field that means "the workspace ended" is
    renamed "finished".
  - `KillWorkspace` no longer ends a workspace. It is a forced stop of the
    session, and the workspace stays open.
- Decisions it reopens: the kill and nuke contracts
  (`docs/protobuf-design/workspace-teardown-immediate-ack.md`), the forget
  contract, the standing close request (`WithdrawWorkspaceClose`), and the
  roster's close record (`docs/protobuf-design/roster-closure.md`).
- What it does not claim: it does not end the backlog. A backlogged workspace
  is still open, only out of sight.

### P2. A finish records its outcome

- In the owner's terms: finished carries an outcome, landed, delivered or
  abandoned (owner answer "sure", 2026-12-14).
  - Landed: the workspace's work landed through its repository's deploy
    (its merge).
  - Delivered: the work ended with nothing for agent-repl to land, such as an
    answered question, a finished investigation, or a change landed by other
    means (every pull request the workspace owns merged).
  - Abandoned: the work was given up.
- Consequences: `FinishWorkspaceRequest` carries a oneof of the three, and the
  land-only fields (placement, version increment, gate profiling) move into the
  land arm. A finish read back from before outcomes were recorded has none
  (unset, never a dedicated "unknown" arm).
- What it does not claim: the outcome does not decide whether the branch
  survives. Every finish keeps the branch (a landed branch is still retired by
  the landing, as before).

### P3. A finished workspace keeps its branch and transcripts, and loses its worktree

- In the owner's terms: "finished workspaces might keep all their transcripts
  but delete their worktrees (but keep their branch)."
- Consequences:
  - Finishing stops the workspace's session and removes its linked worktree.
    A repository's lead (its main worktree) never finishes, so a main
    worktree is never removed.
  - A delivered finish of a worktree with uncommitted changes is refused
    (`uncommitted_changes`): delivered work leaves nothing behind
    uncommitted. An abandoned finish removes the worktree with its
    uncommitted changes, because abandoning is the intent to throw them away.
    Committed work survives on the branch either way.
  - Reopening a finished workspace checks its worktree out again from the
    branch (the restore path `OpenWorkspace` already had for a vanished
    directory), and its transcripts let the conversation resume.
  - A zettel chat thread has no worktree, so finishing one deletes nothing.

### P4. A finished workspace is purged three days after it finishes

- In the owner's terms: "we don't want to monotonically accumulate finished
  workspaces"; the age is three days; "let's not worry about disk space cap".
- Consequences:
  - The daemon purges every finished workspace whose finish is three days
    old: its transcripts (the vendor project directory for its directory,
    under every config root), a thread's graph and directory, any worktree
    still on disk, and its registry record. The branch is kept.
  - A purged workspace is gone: `workspace find` no longer answers it, and it
    cannot be reopened.
  - Purge is the daemon's own act. No rpc asks for one.
- What it does not claim: there is no disk-space trigger.

## Iteration sequence

Autonomous mode. Stages walked in order:

1. The ending verbs: `FinishWorkspace` (outcome), deleting `CloseWorkspace`,
   `NukeWorkspace` and `ForgetWorkspace`, renaming `WithdrawWorkspaceClose`,
   and `KillWorkspace` without the close.
2. The renames of every "closed" workspace state, arm and field to
   "finished", package by package.

## Assumptions

- A1 (code, read): `OpenWorkspace` already checks a missing worktree out again
  from its branch (`OpenWorkspaceError.worktree_unrestorable` names the case
  it cannot), so reopening a finished workspace needs no new restore path.
- A2 (store, observed 2026-12-14): the live store held 1649 closed workspaces,
  1450 of them closed over three days ago, and only 2 still had their
  directory on disk. The first purge after the deploy therefore deletes about
  1450 workspaces' transcripts and records at once. This is the owner's rule
  applied to what had already piled up, and it is accepted.
- A3 (schema, read): `workspaces.dir` is UNIQUE, so while a finished row
  stands no other workspace has its directory. Deleting the vendor project
  directory for a finished workspace's directory therefore deletes only that
  workspace's transcripts.

## Landed changes

### L1. FinishWorkspace is the one ending, with an outcome

- What changed:
  - `FinishWorkspaceRequest` gained `oneof outcome { land, delivered, abandoned }`.
    The land-only fields (version increment, placement, gate profiling) moved
    into `FinishWorkspaceLand`; tags 3 to 5 are reserved.
  - `FinishWorkspaceDelivered` and `FinishWorkspaceAbandoned` each carry
    `stand`, the standing-request ask that `CloseWorkspaceRequest.stand` was.
    It sits in each arm, not on the request, because it means nothing for a
    landing (a landing always waits in its queue).
  - `FinishWorkspaceSuccess`'s oneof is now `outcome` with five arms: the two
    landing arms it had, plus `finished`, `finishes_when_turn_ends` and
    `stands` (the close's three outcomes).
  - `FinishWorkspaceError` gained `blocked`, `repository_lead`,
    `uncommitted_changes` and `worktree_removal_failed`.
  - `workspace_close.proto` became `workspace_finish.proto`
    (`WorkspaceFinishBlocked`, `WorkspaceFinishWaits`).
  - `WithdrawWorkspaceClose` became `WithdrawWorkspaceFinish`.
  - `WorkspaceStatus.close_request` became `finish_request`
    (`WorkspaceStatusFinishRequest`), which also records the standing
    request's outcome (delivered or abandoned).
  - Deleted: `CloseWorkspace`, `NukeWorkspace`, `ForgetWorkspace`, and the
    nuke's mutation progress (`WorkspaceMutationProgress.nuke`, tag 5
    reserved).
  - `KillWorkspace` ends the session only. Its `has_open_children` and
    `repository_lead` arms are reserved, because neither refuses a kill that
    leaves the workspace open.
- Why: P1, P2, P3.
- Consequences:
  - The editor's close key and the agent API's `workspace close` both become
    a delivered or abandoned finish. The user's close now deletes the
    worktree, which it never did before.
  - Nuke's destruction of the branch has no replacement. Branches are cheap,
    and P3 keeps every branch, so an abandoned branch stays in the repository
    until someone deletes it by hand. This cost is accepted.
  - Forget's case (a registration to undo) is served by finishing the
    workspace: its record is purged three days later. A hand-registered
    directory that is not a linked worktree is never removed by a finish
    (only linked worktrees are), so finishing one deletes no files.
  - A killed workspace now keeps its tab, and its next prompt resumes the
    session.

### L2. Every "closed" workspace state, arm and field is renamed "finished"

- What changed (identifiers): `RosterRowClosure` became `RosterRowFinish`
  (and gained the outcome oneof: landed, delivered, abandoned, unassigned for
  a finish recorded before outcomes were), `RosterRowClosed` became
  `RosterRowFinished`, `RosterClosedRows` and `RosterClosedRow` became
  `RosterFinishedRows` and `RosterFinishedRow`, `FoundWorkspaceStandingClosed`
  became `FoundWorkspaceStandingFinished`, `FindWorkspacesStandingClosed`
  became `FindWorkspacesStandingFinished`, and every refusal arm named for a
  closed workspace (`*Closed`, `subscriber_closed`, `workspace_closed`,
  `caller_closed`, `clearing_closed`) became `*Finished`. The roster's
  `closure` field became `finish`. `WORKSPACE_NOTICE_EVENT_CLOSED` became
  `WORKSPACE_NOTICE_EVENT_FINISHED`.
- `FoundWorkspaceClosedHow` (closed, killed, folded, unrecorded, nuked)
  became `FoundWorkspaceFinishOutcome` (delivered, abandoned, folded), held in
  an optional field whose absence is a finish recorded before outcomes were.
  The dedicated `unrecorded` arm is gone, per the rule that an unknown is
  never an arm. Killed and nuked are gone, because neither ends a workspace
  any more.
- Not renamed, because they do not mean a workspace ended: a pull request's
  `closed` state, a subscription stream's close, the lid-closed persistent
  wifi standing, a login terminal's close, a turn's close.
- Consequences: every client that reads the roster's `closed` and `closure`
  JSON keys (the editor's tab set, the webapp's receded rows, the switcher)
  reads `finished` and `finish`. The feed and topbar child badge word
  "closed" becomes "finished".

### L3. The footer's finish states, a reopen during a purge, and the parent's finishing arm

- What changed: the footer's `FooterStatusClosing` family became
  `FooterStatusFinishing` (`finishing = 10`, `FooterSubStatusFinishBlocked`,
  `FooterSubStatusFinishWaiting`, `FooterStatusFinishingActivity`,
  `FooterStatusFinishingSalient`, and `FooterStatusActivityFinishBlocked` at
  `finish_blocked = 2`). `WorkspaceParentNotOpenClosing` became
  `WorkspaceParentNotOpenFinishing` (`finishing = 4`). `OpenWorkspaceError`
  gained `purging = 14` (`OpenWorkspacePurging`).
- Why: P1 (the footer draws a delivered or abandoned finish that is blocked or
  stands), and P4 (a reopen asked while a purge runs is an ordinary answer).
- Consequences:
  - The purge and a reopen can never both go ahead: the purge's owed mark is
    written in the transaction that reads the row finished
    (`wsm.OwePurge`, `ErrNotFinished`), and a reopen refuses a row that owes a
    purge (`wsm.Reopen`, `ErrPurgeOwed`, mapped onto `purging`).
  - A purge runs only in the serving daemon: the purger is one of the daemon's
    background loops, which run only while it serves.
