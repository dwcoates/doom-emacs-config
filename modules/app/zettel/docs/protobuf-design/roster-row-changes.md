# Roster row changes

`zettel.v1.WatchWorkspaceRoster` sent the whole `frontend.v1.WorkspaceRoster`
tree, about 600 rows and 166 KB, for every one-field change: one row's
`contextHeat.windowFill` moving, one row's status arm, one section's
`divergence.behind`. Measured 2026-11-25 to 2026-11-27 (3074
`elisp.alloc.minute` records): `process-filter:WatchWorkspaceRoster` was 49.3%
of the 81.1 GB Emacs allocated, and the top stall culprit (1185 stalls, 211 s,
32.3% of stall time over 3861 `elisp.stall.culprit` records). One 600-row apply
in Emacs costs 1.80 MB and 29.3 ms. The daemon already drops identical renders
(`resolvePush`, `proto.Equal`), so the cost was the whole snapshot sent per
one-field change.

The owner ruled on 2026-11-27 (relayed by `deploy-optimization`) that a change
carries only the rows it changed, keyed by workspace, with row content apart
from the tree's structure. That reverses the 2026-11-16 ruling that every
stream is always whole (`sidebar-roster-streams.md`, "Never diffs", whose text
is kept there). Design ran autonomously.

## Assumptions (autonomous mode)

- **Objective**: the bytes and apply work of a roster change are proportional to
  what changed. Evidence tier: observed (the alloc and stall records above).
- **Systems**: daemon (`internal/server/streams.go`, the page mux that carries
  the same body, `internal/rostermirror`), the Go readers
  (`proto/helpers/go/rosterwalk`, `daemon/integration/harness/watch.go`,
  the sidecar's first-frame read), Emacs (`lisp/wire-roster.el`,
  `lisp/roster.el`), the webapp (`src/sidebar/roster-streams.ts`).
- **Closed, merge queue and recently merged streams stay whole when carried.**
  Not measured as costs; closed rows change rarely. Their rows are not in
  `rows`.
- **The tree's rows stay `frontend.v1.RosterRow`**, reduced on the wire to
  their identity (`RosterRow.workspace`). Accepted cost: on the wire a
  `RosterRow` inside the tree is not whole, documented on the message. Rejected
  alternatives: a second set of tree messages carrying identities (a respelling
  of eight messages that diverges silently), and changing `RosterOpenRow.row`
  to an identity message (every reader in three languages reads `.row`, and
  the joined form every reader holds would then be a third type).

## Landed changes

### `frontend.v1.RosterPush` states its basis and carries rows

- **What**: new `basis` oneof (`whole` | `change{base_revision}`) and
  `repeated RosterRow rows`. `workspaces` is the tree (identity-only rows) and
  is unset when structure did not change. A whole push carries every stream and
  every open and backlogged row; a change carries the streams that changed and
  only the rows added or whose content differs from what that subscription was
  last sent.
- **Why**: a row-only change sends that row alone. A structure change (tab
  numbers, folds, counts, order, section divergence) resends the tree, which is
  identities and structure only, never row content.
- **Row removal** is implied: a row the new tree does not list is dropped with
  its node. `rows` never names a removed row; a reader refuses one that names a
  row its tree does not list.
- **Joined form**: what the daemon's topic holds and what every reader holds
  after applying a push carries rows whole inside the tree, and neither `basis`
  nor `rows`.

### Revision chain: the first frame of every subscription is whole

Chosen: **the first frame of every subscription is whole, and a client that
sees a gap reopens the stream, which starts whole.** Never a periodic whole
resend.

Why a gap is unrepresentable or always recovered:

- The daemon diffs each frame against what it last sent *that subscription*
  (`rosterStreams.unsent`), never against what the topic last resolved, and
  names that frame's revision as `base_revision`. A subscription the topic
  coalesced past some resolves is still sent a change that applies to what it
  holds, so a gap cannot arise from coalescing.
- A subscription's state lives in its own stream handler, so a new subscription
  (a reconnect, a reopen, a page's new mux) has no state and its first frame is
  whole. A reconnect therefore cannot be handed a change.
- Over one ordered HTTP/2 stream frames arrive in the order sent, so base
  revisions chain. The check on the client (`base_revision` against the held
  revision) is the breach check for a daemon or transport defect, not a
  recovery a healthy stream takes. When it fires the client logs ERROR through
  its canonical helper (`elisp.roster.push: gap`, `sidebar.roster-gap`,
  `rosterwalk.ErrGap`), applies nothing, and opens the stream again.
- A subscription whose first frame is a change (nothing held) is a gap too.
- Rejected: revision-gap detection with an in-band resend request. It adds a
  client-to-daemon channel the stream does not have, and reopening is the same
  recovery with no new state.

### Accepted costs and rollout

- Every Go reader of the stream folds through `rosterwalk.Hold`, which now
  answers `(joined, error)` and joins rows to the tree. `Split`, `Join` and
  `Rows` are the one walk of a tree's rows.
- Emacs holds the joined tree, a node index (`:nodes` in
  `zettel-workspace-roster--streams`) and an entry index
  (`zettel-workspace-roster--entries-by-id`). A row-only change patches the node and
  entry in place and runs the status, finish and viewed edges for those entries
  alone, skipping the walk and the tab reconcile, **provided the row's tab facts
  are unchanged** (`closed`, name, visibility, availability, ref, visible-p).
  A row whose tab facts moved, or a push carrying the closed stream, takes the
  full apply. Structure frames cost O(roster), as before.
- The webapp's draw already compares sections and rows by `equals`, so its
  per-frame draw stays proportional to the roster; the intake no longer
  rebuilds the tree for a row it keeps (`mapAll` shares unchanged subtrees).
- **Rollout skew**: a deploy's incumbent daemon speaks the old form (no basis).
  The successor's `rostermirror` then refuses the incumbent's frames at ERROR
  once and the mirror ends; its rows are the successor's own from then on.
  Emacs and the webapp reload with the deploy.

### Retired ruling texts updated

`endpoint_watch_workspace_roster.proto`, `sidebar.proto` (`RosterPush`,
`WorkspaceRoster`, the file header), `service.proto`'s `WatchWorkspaceRoster`
comment, `sidebar-roster-streams.md` (reversal recorded, old text kept),
`skills/zettel-profile/SKILL.md`, `webapp/src/sidebar/sidebar.ts`,
`roster-streams.ts`, `lisp/roster.el`, `lisp/wire-roster.el`,
`daemon/internal/server/streams.go`.

## Verification owed after deploy

Before and after: the share of `elisp.alloc.minute` for
`process-filter:WatchWorkspaceRoster`; its `elisp.stall.culprit` count and
seconds per hour; `zettel_editor_allocated_bytes_total` per minute.
