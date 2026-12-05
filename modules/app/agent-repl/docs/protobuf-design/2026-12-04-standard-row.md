# One standard workspace row

The owner ruled (2026-12-04, `docs/PLAN-sidebar-spaces-and-leads.md`, rulings
S1, S2, A1 and A2) that a workspace is drawn ONE way in the sidebar's Open,
Recently Merged and Backlog lists, as the Open section draws it, and that the
consolidation reaches the code at every layer, not only the picture. This is
stage 5 of that plan.

Before this change the webapp's one row drawer was told which list it drew
for and branched on it about a dozen times: the Recently Merged and Backlog
lists drew no status mark, no tab number slot, a grey name, and none of the
row's markers, and each list had its own click.

## Core design principles

- **A row is drawn from what it carries, never from where it sits** (owner
  rulings A1 and A2, 2026-12-04).
  - Consequence: every difference between two rows on screen is a difference
    in their `frontend.v1.RosterRow` messages. The drawer takes no list.
  - Consequence: where a list's workspaces have less to show, the daemon says
    so by leaving the marker off the row. The drawer draws every marker a row
    carries, in every list.
  - Reopens: the comments on `frontend.v1.RosterRowOpenOwnedPullRequest` and
    `frontend.v1.RosterRowContextHeat`, which said the two markers are drawn
    in the Open section only.
  - Does not claim: that the lists are one list. Which list a workspace is in
    stays the list's own fact (below). Spaces, leads, folds, the number keys,
    the merge queue's lines and the section heading are later stages.
- **The lists are the states** (the standing principle on
  `frontend.v1.RosterRepositoryView`). A row carries no state that could
  disagree with the list it is in. This change keeps it.

## Assumptions (autonomous design)

- The one thing a row needs that only its list knew is what a CLICK on it
  does. An open workspace is selected. A backlogged one is shown again and
  then selected. A merged one offers "Reopen" and "Reopen and revert the
  merge". That is a gesture, and under the component-tree rule a component's
  events are stated by the server, so the row states it
  (`frontend.v1.RosterRowClick`). It is not the workspace's state: the arm
  names what the click does.
  - Evidence (code): `webapp/src/sidebar/row.ts`, `BAND_RETURNS`, held the
    three clicks keyed by the list.
- A double click renames a workspace only where the click selects it in
  place (`RosterRowClick.select`): the two clicks of a double click each run
  the row's click, and a click that moves the row to another list would take
  the row away under the rename.
- A closed workspace that never merged is drawn by no sidebar list, but its
  row is built by the same function, so it states a click too: reopen, with
  nothing to revert.
- Every other per-list difference was a difference in DRAWING, and is removed
  with no contract change: the tab number slot, the recency gutter, the
  status mark, the name's ink, the breath, the viewed grey, the attention
  marker, the reviving shimmer, the unread turn end, the pull request and
  context inks of the when-column, and the memory block of the detail panel.
- The daemon builds one row for every list already
  (`daemon/internal/resolve/sidebar/rows.go`, `row`), and strips nothing per
  list, so no marker needs moving.
- `frontend.v1.RosterBacklogRow.children` is dead: a move into the backlog
  clears the workspace's parent (owner ruling, 2026-12-01), and the daemon's
  `backlogSection` sets no children.
  - Evidence (code): `daemon/internal/resolve/sidebar/sections.go`,
    `backlogSection`.

- No status is added for a list. The approved mock drew a merged row with a
  check mark and a backlogged row with a hollow circle; the owner ruled
  (2026-12-04, through `container-sidebar-overhaul`) that the lists draw
  nothing special: a merged row is drawn closed with its `merged` status's
  mark, and a backlogged row with its own status's mark. The mock's two marks
  are superseded.

## Iteration sequence

Autonomous default. No rpc is added. One file, `frontend/v1/sidebar.proto`,
one concern, the roster row:

1. The row's click (`RosterRowClick`).
2. The per-list row wrappers, swept for what the change obviates.

## Landed changes

### 1. `frontend.v1.RosterRow.click`

- What: a new required element on the row, `RosterRowClick`, a oneof of
  `select`, `show` and `reopen`. `reopen` carries an optional
  `RosterRowClickReopenRevert`, present for a workspace whose merge landed.
- Why: it is the only fact the drawer took from its list that is not drawing.
- Consequences:
  - The Emacs codec refuses unknown fields, so `lisp/wire-roster.el` decodes
    the element, though Emacs does nothing with it.
  - A row that offers one way back runs it on the click; a row that offers
    two (`reopen` with `revert`) drops the choice list, as a merged row did.
  - Accepted cost: the click's arm follows the workspace's state one for one
    today, so it could be read as a state. Its comment says it is not, and
    the daemon derives it beside the partition that sorts the lists
    (`clickOf`, `partitionOf`), so the two cannot disagree in one render.
  - Rejected: a state on the row (`open`, `backlogged`, `merged`, `closed`).
    It contradicts "the lists are the states", and it would have the drawer
    derive the gesture, which the component-tree rule forbids.
  - Rejected: replacing the three wrappers with `RosterOpenRow`. The tree is
    redesigned in the plan's stage 2 (one recursive row with a decoration),
    and a backlogged or merged row has no tab or fold cover to state today.

### 2. `frontend.v1.RosterBacklogRow.children` removed

- What: field 2 is reserved. A backlogged row is flat, as a merged and a
  closed row are.
- Why: the sweep found nothing sets it (see the assumptions).
- Consequences: `proto/helpers/go/rosterwalk`, `lisp/wire-roster.el` and the
  webapp's keyed backlog rows no longer walk a backlogged row's children.
  The Backlog's count comment loses "nested family rows included".
- Sweep of the rest of the concern: `RosterMergedRow` and `RosterClosedRow`
  are a row alone already. Nothing else is obviated.

### 3. Comments restated, no shape changed

- `RosterRow`, `RosterRowOpenOwnedPullRequest`, `RosterRowContextHeat`: the
  sentences that said a list draws a row differently now say every list draws
  what the row carries.

## Replacement coverage

- Webapp, unit (`webapp/test/sidebar/row.test.ts`): a row draws the same in
  every list; each click arm runs its gesture; `reopen` with `revert` offers
  the two choices; a double click renames only under `select`.
- Daemon, unit (`daemon/internal/resolve/sidebar`): the click each kind of
  workspace's row states.
- Elisp, unit (`lisp/test-wire-roster.el`): the click decodes, and an
  unknown arm is refused.
