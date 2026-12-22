# Creating a workspace: a member of a space, or a child of a workspace

- A WORKSPACE HAS ONE PARENT. A create is EITHER a child of a workspace (its
  owner, told of it) OR a member of a space (quiet). It can no longer be the
  creator's child and also sit in a subsection: choose which the work needs.
  - `-relationship child -parent WS` (an ordinary workspace) makes it WS's
    child, told and landing into WS by default
    (`create-relationship-landing`).
  - `-relationship child -parent SPACE` (a space's name, see
    `spaces-filing`) creates it as a member of that space. It is quiet: the
    space's lead is told of it only when the lead itself created it. It lands
    on the main branch by default, since a lead has no branch.
  - `-relationship child -parent NAME -new-subsection` creates it as the
    first member of a new subsection NAME of its repository.
- SEVERAL WORKSPACES CREATED AT ONCE FOR PARTS OF ONE TASK GO IN ONE NEW
  SUBSECTION named for that shared task.
  - The first create passes `-parent NAME -new-subsection`.
  - Every later create passes `-relationship child -parent NAME`, the
    subsection's name, so all of them are its members.
  - Skip it only when the parts need this workspace to be their owner (told,
    landing into it): then they are its children instead.
- AN INTAKE FILES THE WORKSPACE IT CREATES: it decides where the new
  workspace belongs and names that space in the create, so the workspace is
  born there and is never asked to file itself.
- A create into the merge queue's space is refused (`merge_queue_space`):
  land through `/agent-repl-merge-queue` instead.
