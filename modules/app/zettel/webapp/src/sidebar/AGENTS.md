# The sidebar: folds, visibility and workspace resource allocation

The sidebar draws what the daemon decides. Every rule below is derived in the
daemon's roster (`daemon/internal/resolve/sidebar`) and carried on the wire;
the webapp and Emacs draw and carry it out, and derive none of it themselves.
The settled rulings and their reasons are in
`docs/protobuf-design/2026-11-24-sidebar-visibility-and-allocation.md`.

## Folds

- A fold means "what is under this is not pertinent right now". What folds
  is a SPACE: a repository, a subsection, the one-shots space, the merge
  queue's space, or a parent workspace (`docs/PLAN-sidebar-spaces-and-leads.md`,
  B1 and B18).
- THE OPEN SECTION IS ONE TREE (`frontend.v1.RosterRepositoryView.spaces`):
  each repository's LEAD at a root, a space's members its lead's children. A
  row carrying `RosterOpenRow.space` is drawn as that space's header in place
  of the standard row (`space-header.ts`: a repository's header, or a
  subsection's; the one-shots space adds the grey ring, `sb-space-ring`, and
  the one-shot mark before its name, drawn by `status-mark.ts`
  `drawOneShotIcon`); every other row is the standard row
  (`row.ts`). `entries.ts` is the one walk of the tree and holds where a space
  may stand; `roster.ts` is the one drawer.
- `WorkspaceRoster.section_menu` is always set by this build's daemon, and
  never by the incumbent of an earlier build a deploy hands over from.
  `mid-deploy.ts` `incumbentRoster` is the one reader of its absence: a roster
  with no `section_menu` comes from that incumbent, still serving mid-deploy,
  and the predicate runs on each push before anything reads the menu
  (`roster.ts` `drawCounted`, `sidebar.ts`'s merged pages). While in the
  state the Open section draws its plain heading with no menu and the
  mid-deploy line in place of its rows, draws none of the roster's spaces,
  and no fold or `show_section` is asked until a roster carries the menu
  again. The retired `RosterRepositoryView.sections` is read by no source
  (`rules/sidebar/mid-deploy.rules.test.ts`).
- THE MERGE QUEUE IS A SPACE (stage 6; `queue-space.ts`): a merge standing on
  its queue is the merge queue lead's member, drawn in that space alone with
  the standard row, in the order the daemon sends (the lead's own workspaces,
  then the merges at work, then the waiting ones by place, then the evicted
  ones). What the queue adds is on the row (`RosterRow.queue`: a waiting
  merge's place before its name, an active or evicted one's one word after
  it, an evicted one's re-enqueue control and its discard in the row menu)
  and on the header (`RosterOpenRowSpaceMergeQueue`: the glyph that pauses
  and resumes it, the paused look, a folded queue's head word); a drag of a
  waiting member reorders the real queue. The retired Merge Queue section's
  stream (`RosterPush.merge_queue`) is reserved and no longer sent. On the
  header's last merge words, a click on the duration selects the workspace
  that merged and a click on "N today" shows the Recently Merged section
  (`section-heading.ts` `showSection`); the rest is the header's own click.
- ONE INDENTATION RULE (B19): a child stands one step in from its parent along
  a guide, except a repository's members, which stand at the header's own
  depth, level with its subsections' headers.
- ONE FOLD (`fold.ts`): a space's fold is its lead's
  `RosterOpenRow.children_fold`, asked through `UpdateSidebarView`'s
  `fold_section.space` naming the lead. No collapse is refused: one over the
  selection selects the space's lead. The band sections (Open, Recently
  Merged, Backlog) fold through the same gesture, each by its own arm.
- ONE CLICK RULE (B8, B9, revised 2026-12-14; `row.ts` `selectOrFold`): A
  CLICK ON A CONTAINER THAT IS NOT THE SELECTION ONLY SELECTS IT, and never
  changes its fold. Only a click on a container already drawn as the
  selection (a space's header while its lead is the selection, or a parent
  workspace's row) asks for the other fold. A row leading nothing selects.
  The status mark is no control.
- A SPACE'S HEADER NAME WEARS ITS LEAD'S STATUS INK (owner request,
  2026-12-19; `space-header.ts` `paintLeadInk`): the tone class the lead
  row's own name draws in (`row.ts` `rowInkToneOf`, from `name-tint.ts`), folded
  or open, with no separate indicator. A lead whose name is resting or viewed
  leaves the header's own ink.
- A SHIFT-CLICK NARROWS THE NUMBER KEYS (B21, stage 8;
  `docs/protobuf-design/2026-12-05-narrowed-keys.md`): `selectOrFold` takes the
  modifier as an input, and a shift-click on a row or a header always selects,
  with `SelectInEditorRequest.narrow_keys` set, the selection included, never
  folding. The daemon decides the narrowing and states it in the tabs: the
  narrowed space's members are `numbered` from 1, every other drawn row
  `unnumbered` (its slot stands empty, and it counts as unfolded).
- A fold covers every row beneath it, at every depth, except a subsection's
  header, which is always drawn: an unfolded subsection inside a collapsed
  repository shows every one of its rows. The daemon states it
  (`RosterOpenRowFoldCover`), and the one statement is
  `daemon/internal/resolve/sidebar/taborder.go`; the tab bar, the visibility
  and the rows all read it.
- A covered row stays visible (surfaced) while it is selected, working,
  unread, starting, of priority P0.5 or P1, a standing lead or a
  queue-bypass holder. The rows above a surfaced row stay visible too.
- Each open row carries its standing as `frontend.v1.RosterOpenRow.fold_cover`
  (`uncovered`, `hidden`, `surfaced`). The stylesheet hides a row by its own
  `.covered` and `.surfaced` classes (`row.ts`, `styles.css`), never by
  selectors that walk the folds around it.
- A fold gesture paints those classes at once, from the daemon's per-row
  answer `frontend.v1.RosterOpenRowFoldCover.drawn_if_covered` (the row's
  `data-drawn-if-covered`), so the rows the daemon spares stay drawn through
  the click (`fold-cover.ts`). A push drawn while the ask is in flight is
  painted again by `SidebarView.repaintHeld`. The sidebar derives no rule of
  its own.
- A subsection with members always draws its header, whatever folds it: its
  header is how its hidden rows are unfolded again.

## The section heading

- Open, Recently Merged and Backlog are mutually exclusive (owner rulings A6,
  A14, B25; `docs/protobuf-design/2026-12-05-section-heading-menu.md`): the
  rail draws only the section `WorkspaceRoster.section_menu.shown` names,
  first in the pane where Open stands. The other
  two are not drawn (`roster.ts`), and Recently Merged loads its pages only
  while it is drawn (`merged-pages.ts`).
- The shown section's own header is the heading (`section-heading.ts`),
  wrapped in the rail's one title menu (`title-menu.ts`), the app switcher's
  too: a click drops the menu of `section_menu.options`, and a pick asks
  UpdateSidebarView `show_section`. The heading never folds. The daemon moves
  the shown section to the one the selected workspace is drawn in on every
  new selection and every standing change of the selected workspace
  (backlogged, landed, reopened), whatever made it
  (`daemon/internal/resolve/sidebar/followshown.go`), so the webapp never
  derives it: a hand pick is browsed until the next such move. The three
  sections' wire folds and heights are the build before this one's, and are
  not read.
- A backlogged or merged row's `key_number` is painted as given in the slot
  an open row's tab number takes (`tab-numbers.ts` `fillNumberSlot`).

## Visibility

- A VISIBLE workspace is one that gets a number in the sidebar's Open
  section (`frontend.v1.RosterOpenRowTab`, numbered by the daemon,
  `daemon/internal/resolve/sidebar/taborder.go`). So it is an open workspace
  that no fold has rendered invisible as inactive; a backlogged, closed or
  merged workspace is never visible. The daemon states it on every row
  (`frontend.v1.RosterRowVisibility`, derived by `wsm.Visibilities`).
- A space's lead, drawn as its header, takes no number, so its visibility
  decides only its allocations. It is visible while it is the selection,
  while it leads an unfolded repository's space or its merge queue's, and
  while its last result is unread or its ask waits on the user
  (`wsm.ReasonLeadAwaitsUser`), so a click on its desktop banner finds its
  page loaded.
- Visibility closely corresponds to whether a workspace's allocations are
  present: its page in the webapp, its shim, and Emacs's slot for it (its
  top bar, its composer, its perspective). The selection is the one
  workspace that holds them without being visible.
- `SPC p p` is not limited to visible workspaces: it is the way to select a
  workspace that is not visible, or not even open. A workspace it or the
  recency walk lands on is selected, so it holds its allocations while
  selected, and loses them when the user moves on unless it is visible.

## Workspace resource allocation

Workspace resource allocation is whether a workspace has its page loaded and
its shim unparked. NOT VISIBLE MEANS NO PAGE AND A PARKED SHIM, structurally:
both halves below read visibility first. Visible does not mean loaded.

- The page verdict (`frontend.v1.RosterRowPage`,
  `daemon/internal/resolve/sidebar/page.go`, `pageVerdict`), first rule that
  holds:
  - not visible: unloaded;
  - the selection: loaded;
  - a one-shot or a synchronous merge (an async merge is an ordinary
    workspace): loaded for one minute after the user switched away from it,
    or after it became one while not selected (`PageAwayGrace`), then
    unloaded;
  - working, starting or top priority: loaded;
  - an unread result: loaded for an hour after its turn ended
    (`PageUnreadHold`);
  - a workspace the user left: loaded for sixty seconds (`PageLeaveGrace`), or
    fifteen minutes when the visit being left first marked it viewed
    (`PageFirstViewGrace`);
  - otherwise unloaded.
  The roster arms one timer for the earliest of these clocks, so the verdict
  flips on time. The recent floor (`PageRecentFloor`, ten) then keeps the
  most recently loaded pages the rules let go, until ten pages are loaded;
  it never holds a page for a workspace not visible or at its cold gate.
  Emacs follows it (`lisp/page-unload.el`); the cold gate's
  hold-back is the only page rule Emacs keeps.
- The shim is NEVER parked while:
  - it is initializing: a session brought up for work (a prompt, a create, a
    fork, a thread, a merge step, a compaction) is held from its own durable
    row until a turn closes after the bring-up (`wsm.Session.Initializing`,
    `WorkBroughtUpAt`), so the hold passes from the bring-up to the turn with
    no instant between them;
  - it works: a turn, detached work, a question or permission ask, a clear or
    a compaction (the drain's gate, `drain` `sweep.go` `gate`, also refuses
    while a prompt is reviving or a start is under way);
  - a keep-alive beat awaits its answer;
  - it is selected (the selection holds a running shim up; selecting a parked
    one never brings it up, `wsm.Workspace.Runs`);
  - remote control is on, or it is a standing lead, a queue-bypass holder
    or a one-shot.
- Otherwise the shim hold (`wsm.ShimHold`, `shimHoldOf` in `page.go`, joined
  with the session's own `wsm.Session.BringUpHold`) says until when an idle
  shim stays up; the cache keeper parks by it
  (`daemon/internal/cachelapse/standdown.go`, `parkWaits`):
  - not visible: no hold;
  - a synchronous merge waiting in line: no hold (its enqueue parks it,
    `drain.Controller.MergeQueuedDown`); one awaiting its workspace's
    freedom or at an active step is held while that stands;
  - a start the user asked for that runs no turn (a restart, a relaunch, a
    rebind, a swap, a cold gate's answer, a merge leaving its line without
    landing): `wsm.ShimIdleHold` after that bring-up, unless a turn closes
    first (`UserBroughtUpAt`);
  - any other: `wsm.ShimIdleHold` (fifteen minutes) after the later of its
    last turn's end and the user's last interaction with it.
- A synchronous merge that leaves its line without landing (evicted,
  dequeued, or behind a merge that did not land) brings back up the session
  its wait parked (`merge.orchestrator.returnSession`, start cause
  `merge_left_line`); its active steps bring it up as they need it
  (`ensureSession`).
- A backlog or a close interrupts the running turn first
  (`workspace.verbs.interruptBeforeLeaving`). The workspace is no longer
  visible, so nothing holds its session: it parks, gets one last keep-alive
  beat (`cachelapse` schedule's `spent`), and is never brought up for a later
  one. A close ends the session as a kill does.
- A settings visit (a model, permission-mode or effort pick that started the
  shim) parks on the switch away when no turn ran
  (`drain.Controller.VisitDown`), and a session at its cold gate is parked.

## Viewed

- The daemon is the one source of the viewed marker
  (`frontend.v1.RosterRowViewed`).
- Only the user's interactions raise it: scrolling the feed, typing in the
  composer, moving through the feed, following a link.
- Scrolling raises it only once the reader has scrolled a full page of the
  feed (`feed/interaction-report.ts`), not on any movement.
- Switching away from a workspace with text still in its composer lowers it
  again (`UserInteractionLeftWithDraft`).
- Only a turn's start lowers it otherwise. A turn's end, a deploy, a daemon restart, a
  park, a revival, a link blip or a fold never does. It is durable: written to
  wsm's `viewed_status` on every change and seeded from it at boot.

## The recency walk

- `s-[` and `s-]` order workspaces by the user's last interaction, never by
  switches (`zettel-workspace-roster-selection-recency-order`).
- The walk reaches every open workspace, one a fold hides included
  (`zettel-workspace-roster-open-entries`); a step to a workspace Emacs holds no tab
  for selects it by its ref and keeps the walk.
- Every recorded interaction is logged at INFO (`daemon.workspace.interaction`),
  so a walk's order can be read off the logs.
