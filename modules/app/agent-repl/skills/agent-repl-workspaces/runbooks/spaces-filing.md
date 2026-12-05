# Spaces: reading them and filing a workspace into one

- A SPACE is a repository's own space, one of its subsections, the merge
  queue, or the one-shots. Each space has a LEAD, one ordinary workspace that
  belongs to it: the repository's lead is the workspace on the main checkout
  (`main (REPO)`), the merge queue's is stored as `deploy-mediator`. A space's MEMBERS
  are its lead's children.
- `workspace spaces WS` prints the arrangement of WS's repository: its spaces,
  each with the workspaces in it, in drawn order.
- `workspace set WS -parent SPACE` is the ONE filing verb: it files, moves and
  adopts. SPACE is a space's name (the repository's name, a subsection's,
  `merge queue`, or the one-shots' name, e.g. `One-shots`); naming a
  workspace instead makes WS that workspace's child (`adopt`).
  - Filed into a space, WS leaves any family it was in and joins the space's
    members last, its own children with it. Where its merge lands is kept
    (`-lands-into` beside `-parent` changes it). Nobody is told, the space's
    lead included.
  - `-parent NAME -new-subsection` makes a new subsection NAME of WS's
    repository with WS as its first member, in one write. A subsection an
    agent makes is removed on its own once none of its workspaces is open;
    one the user makes stays.
  - A lead is never filed, and the merge queue's space is joined only by
    joining the queue (`/agent-repl-merge-queue`), never by a filing. Read the
    printed arm of any refusal.
- NAMES: every name an `agent-repld` verb takes may be a space's name, which
  reaches its lead: a repository's name from any repository; `merge queue`,
  the one-shots' name and a subsection's name within the calling workspace's
  repository (within the filed or created workspace's repository for
  `set -parent` and `create -parent`). A lead other than the repository's is
  reached ONLY by its space's name (`merge queue`, never `deploy-mediator`).
  A name that is both a space's and a workspace's is refused as ambiguous:
  name the workspace by its directory.
- A new workspace sitting in its repository's own space is told at the end of
  its first message to file itself when there is somewhere to file it. Do it
  once, without asking, as that message says.
