# The Backlog grouped by repository and space, and the space counts

Stage 10 compared the live sidebar against the mocks
(`docs/mocks/sidebar-overhaul/merge-queue-options.html`). Two of its differences
need the wire: the Backlog is drawn as a flat list, where A1, A2 and A17 say it
is the Open section's list holding other workspaces, so grouped the same way;
and a subsection's and the one-shots space's headers draw no count while
unfolded, where the mock draws a bare member count after every subsection,
one-shots and queue header, folded or not. The coordinator
(`container-sidebar-overhaul`) approved both as additive changes on
2026-12-07, with the flat Backlog list kept populated for one release.

Designed autonomously.

## Assumptions

- Objective: the sidebar's Backlog and space headers match the mock and the
  A1, A2 and A17 rulings, with no break through a handover of any length.
- Frontend presence: yes, the webapp sidebar. Emacs reads the flat Backlog
  list only and draws no grouping.
- Systems: the daemon's sidebar resolver produces; the webapp draws; Emacs
  decodes `frontend.v1.WorkspaceRoster` strictly.
- Non-additive changes: none on the wire. Removing
  `frontend.v1.RosterBacklogSection.backlog_rows`, the fold indicator's use on
  space headers, and the `frontend.v1.RosterRowWhenBacklogged` arm is a
  later contraction landing, after this one has deployed.

## Iteration sequence

1. The space counts on `frontend.v1.RosterOpenRowSpaceSubsection` and
   `frontend.v1.RosterOpenRowSpaceOneShots`.
2. The Backlog tree on `frontend.v1.RosterBacklogSection`.
3. The comment on `frontend.v1.RosterRowWhenBacklogged`, whose arm the daemon
   stops sending.

## Landed changes

### 1. Subsection and one-shots counts

What: `frontend.v1.RosterOpenRowSpaceSubsection.count` and
`frontend.v1.RosterOpenRowSpaceOneShots.count`, each its own message holding
`members`, shaped as `frontend.v1.RosterOpenRowSpaceMergeQueue.count`.

Why: the mock draws "Release notes 2" and "One-shots 2" whatever the fold. The
existing fold indicator (`frontend.v1.RosterOpenRow.fold_hides`) counts only
the rows a fold hides, and only while folded, so it cannot serve; the
coordinator ruled that a page never falls back to it.

Consequences:

- A daemon of the previous build sends no count, and the page draws none
  through the handover.
- A subsection with no member counts 0 and still draws its header; the
  one-shots space is drawn only with a member, so its count is never 0.
- The page stops drawing the fold indicator's "(N)" on repository, subsection
  and one-shots headers. The strike-through those headers wear under
  `data-fold-hides` is the owner's open question and stays as it is, so the
  fold indicator is still read for it, and for a parent row's "(N)".
- Making both counts required follows the queue count's own follow-up, in a
  later landing.

### 2. The Backlog tree

What: `frontend.v1.RosterBacklogSection.spaces`, a
`frontend.v1.RosterBacklogSpaces`: one `frontend.v1.RosterBacklogRepository`
per repository holding a backlogged workspace, each a header, its loose rows,
then its subsections (`frontend.v1.RosterBacklogSubsection`, a header with a
subsection or one-shots kind and a count, over its rows). The rows are
`frontend.v1.RosterBacklogRow`, the same rows the flat list carries.

Why: A1, A2 and A17: the Backlog is the Open list holding other workspaces,
differing in nothing else.

Why not `frontend.v1.RosterOpenRow` leads, as the Open section's tree is:

- A backlog header is no lead's row. A space's lead is open and is drawn in
  the Open section; the Backlog's headers select nothing and fold nothing.
- `frontend.v1.RosterOpenRow` carries a tab, a fold cover and a recency
  gutter, all always set, none of which a backlogged row has.
- So the Backlog's headers are their own element messages (figma to idl: one
  fact in two views is two wrappers).

Consequences:

- Order: repositories in their stored order; in each, the loose rows first,
  then the subsections in the repository's subsection order with the
  one-shots space last; the latest hide first within each group. The rule
  that loose rows come before subsections is the Open section's too
  (coordinator ruling on fix 5, 2026-12-07).
- `backlog_rows` is now the tree's walk, flattened, so a page of the previous
  build and Emacs see the same order, and the key numbers
  (`frontend.v1.RosterBacklogRow.key_number`) count down that one order. The
  flat list was ordered by hide alone before; its order changes, its shape
  does not.
- A backlogged workspace whose subsection is gone, or that never had one, is
  a loose row of its repository.
- A backlogged workspace whose repository the registry does not hold is the
  invariant violation `assertRepositoryInvariant` already records, and is in
  neither list.
- The page reads `spaces` when set and `backlog_rows` when not, so a new page
  against an incumbent daemon still draws.

### 3. The backlogged when arm

What: the comment on `frontend.v1.RosterRowWhenBacklogged` says the daemon of
this build sends no row this arm.

Why: A17's standard row: a backlogged row's column is the turn clock. Its hide
count and its cache lapse countdown ("cold cache" in red) are drawn nowhere,
since no Open row draws either.

Consequences: the page draws the arm from an incumbent daemon as the hide's
bare age; the arm and `frontend.v1.RosterRowWhenBackloggedCache` are removed
in the contraction landing.
