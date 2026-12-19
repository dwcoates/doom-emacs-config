# A space header's count names only the workspaces it hides

A subsection's, the one-shots' and the merge queue's header drew "(N)", N being
every member of the space, folded or not. The owner asked that the
parenthetical count only the workspaces the sidebar does not draw: a folded
space with two members still drawn (unread, working) and three hidden draws
"(3)", not "(5)", and a hidden descendant of any member counts too.

## Landed changes

### `members` becomes `hidden` on the three Open space counts

- WHAT: `frontend.v1.RosterOpenRowSpaceSubsectionCount.members`,
  `RosterOpenRowSpaceOneShotsCount.members` and
  `RosterOpenRowSpaceMergeQueueCount.members` are renamed `hidden` (field
  number 1 kept). The value is now how many workspaces under the space, at
  every depth, carry a folded tab (`RosterOpenRowTabFolded`).
- WHY: the owner's ruling that a container's parenthetical shows only what is
  not visible in it.
- ASSUMPTION (autonomous mode): the count is taken whether the space is
  folded or not, so an expanded space whose folded member hides children
  counts those children. This is the literal reading of "workspaces that are
  NOT visible in the container".
- CONSEQUENCES:
  - 0 means nothing is hidden, and the page draws no "(N)" then; the count
    message stays always set so an older page meeting a newer daemon never
    finds a merge queue header without its required count.
  - The count differs from `frontend.v1.RosterFoldHides`, which only a folded
    box carries and which drives the strike-through: an expanded space never
    strikes its name, though its count may be non-zero.
  - The daemon computes both from one subtraction,
    `agent-repld.internal.resolve.sidebar.hiddenOf()`, over the row family the
    resolver already builds; the space header is therefore stated after the
    family is composed (`openRow` in `daemon/internal/resolve/sidebar/sections.go`).
  - `frontend.v1.RosterBacklogSubsectionCount.members` is unchanged: a
    Backlog group's rows are all drawn, and the group keeps its row count.
