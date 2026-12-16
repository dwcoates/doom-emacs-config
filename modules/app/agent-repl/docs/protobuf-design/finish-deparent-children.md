# Finishing a workspace over its open children by de-parenting them

The user finishing a workspace that has open children (`SPC j d`) was asked
only whether to finish the children too. The owner ruled (2026-12-15) that the
question becomes a three-way choice: cancel, close all, or close the workspace
and de-parent its children. De-parenting is a new daemon capability: the
workspace finishes alone, and its open children stay open as ordinary
workspaces of their repository's own space, in one transaction with the
finish, never by the editor sending several requests.

## Assumptions (autonomous design)

- Objective: one finish request finishes a workspace and de-parents its open
  children atomically; a request without the new field behaves exactly as
  before.
- Systems: the daemon (wire, verbs, store), the editor's finish verb, and the
  agent API's `workspace finished` verb. The webapp does not send finishes.
- Non-additive changes: none on the wire or in storage. Both proto changes are
  new fields on existing messages; the store gains one nullable column.

## Iteration sequence

Settled autonomously: the request field first (the capability), then the
refusal the capability's consequence needs (a landing into a finished
workspace). No transport, inventory or convention stage applies: the rpc and
its outcome oneof exist and are kept.

## Landed changes

### `deparent_children` on the delivered and abandoned arms

- WHAT: `agentrepl.v1.FinishWorkspaceDelivered.deparent_children` and
  `agentrepl.v1.FinishWorkspaceAbandoned.deparent_children`, both `bool`, tag 2.
- WHY: the owner's "close and de-parent children" choice. It sits on the two
  arms that finish now rather than on the request, because a landing's finish
  is a merge, and a merge that would finish a parent over open children is
  refused at the queue; putting it on the request would make a meaningless
  landing-with-de-parent representable.
- A bool, not a oneof: it selects no interpretation of adjacent data, and
  FALSE is exactly the finish every earlier build makes, so a request from the
  previous build (field absent) behaves as before.
- Consequences:
  - The open "frontier" is de-parented: every open child, and every open
    workspace beneath a finished child (a legacy family), at any depth with no
    open workspace between it and the finishing one. Their own children stay
    under them.
  - Each is filed with its parent set to its repository's lead and
    `parent_follows` false (`wsm.writeRepositorySpaceEdge`), NOT into the
    subsection its family sat in, as the ruling names the repository's own
    space.
  - A workspace landing into the finished one keeps its landing target. The
    finish is still refused (`has_open_children`, `landing_into` only) while
    such a workspace's merge already stands in its queue, off it, or
    deploying: that merge would deploy into a removed worktree. Accepted cost:
    the user lands or discards that merge first.
  - A standing finish records the choice in a new column
    (`workspaces.finish_requested_deparent_at`, layout 263) holding the
    request's own instant; it applies only while equal to
    `close_requested_at`, so a value the previous build's withdraw or
    re-request leaves behind never reads as that build's request.

### `parent_not_open` on `FinishWorkspaceError`

- WHAT: `agentrepl.v1.FinishWorkspaceError.parent_not_open`
  (`agentrepl.v1.WorkspaceParentNotOpen`, tag 25), set with its `finished` arm
  when the workspace a landing lands into is finished.
- WHY: the ruling requires a typed refusal for such a landing, reusing an
  existing one if it fits. `WorkspaceParentNotOpen` already names a landing
  target that is not open (`SetWorkspaceParent` refuses a retarget into one
  with it), so it is reused rather than a new message.
- Consequences: the store refuses it in the merge request's own transaction
  (`wsm.refuseFinishedLandingTarget` in `requestMerge`), and the merge
  orchestrator reads it ahead of flushing held prompts. FinishWorkspace is the
  only rpc that enqueues a merge, so no other rpc's error oneof needs the arm.

## Sweep

Nothing obviated: both changes are additive and every existing declaration
keeps its readers.
