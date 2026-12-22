# A child bubble leads with its sidebar status mark

The owner asked that a child workspace's bubble in its parent's feed show the
child's status exactly as the sidebar does: the sidebar's own status mark
(glyph and color) on the left, in place of the fixed `⇄` kind glyph and the
colored border; a landing target that is always a workspace's name; and the
`⇄` glyph reserved for a workspace that is actively merging, in the sidebar as
on the bubble. The bubble and the sidebar must derive the mark from one table,
so they cannot diverge.

Designed autonomously (no co-design was asked for).

## Assumptions

- Objective: the bubble's status reads the same as the child's sidebar row,
  by construction.
- Frontend component: yes, the child bubble head (`frontend.v1.FeedChildHead`)
  under figma→idl.
- Systems: the proto contract, the daemon (roster resolver and children
  tracker), the webapp (sidebar row, feed child bubble, stylesheet), and the
  shared vocabulary with its Emacs reader (`lisp/status.el`).
- Non-additive changes: `FeedChild.border` and `FeedChildHead.glyph` are
  retired; `FeedChildTarget.text` changes meaning from a checkout path to a
  workspace name; the roster's arm sink becomes a mark sink.

## Iteration sequence

One increment: the `FeedChild` family in `frontend/v1/feed.proto`. No
transport, endpoint or convention stage applies; the message is a row of the
existing feed stream.

## Landed changes

### `FeedChildHead.mark` replaces the kind glyph and the border

- WHAT: `FeedChildHead` gains `optional FeedChildMark mark = 6`, carrying the
  child's status arm as its `roster_status` vocabulary key
  (`FeedChildMarkArm.name`) and three presence markers
  (`FeedChildMarkOneShot`, `FeedChildMarkMergeTurn`,
  `FeedChildMarkMergePaused`). `FeedChildHead.glyph` (tag 1) and
  `FeedChild.border` (tag 3) are reserved, and `FeedChildGlyph` and
  `FeedChildBorder` are deleted.
- WHY: the owner wants the bubble's icon and color to be the sidebar's, from
  one source of truth.
- WHY THESE FIELDS: the sidebar's mark is a function of exactly the row's
  status arm and its `one_shot`, `merge_turn` and `merge_paused` markers
  (`webapp/src/sidebar/tones.ts`, `rosterRowMark`). Carrying those inputs,
  and not a resolved glyph and color, is what lets the webapp draw both
  surfaces through one function (`webapp/src/status-mark.ts`,
  `drawStatusMark`), which the owner asked for explicitly.
- WHY A VOCABULARY NAME AND NOT A ONEOF: the arm set is `RosterRow.status`'s,
  forty-odd arms. Restating it as a oneof in `feed.proto` would be a second
  spelling of the vocabulary, and `feed.proto` cannot import `sidebar.proto`
  (which imports it). The feed already carries vocabulary names this way
  (the retired `FeedChildBorder.tone`, `FeedMergeGlyph.icon`), and the client
  refuses a name the schema does not spell (`tones.ts`,
  `rosterStatusCaseOf`). Extracting the status oneof into a shared file both
  rows import was rejected: it would move every `RosterRowStatus*` type, a
  respelling across Go, TypeScript and elisp, for no fact this change needs.
- PRESENCE: the mark is set exactly while the child's sidebar row draws one,
  that is while the child is open and not backlogged (the sidebar draws no
  mark in its merged and backlog bands), and once the roster has decided the
  child's status.
- CONSEQUENCES:
  - The roster's `sidebar.ArmSink` becomes `sidebar.MarkSink`, carrying a
    `sidebar.Mark` (arm, tone, markers) on the first mark and every move of
    it; the markers are derived once per row (`statusMarkersOf`) and shared
    by the row and the sink. Reporting the first mark also closes the gap
    where a child whose arm never moved after a daemon boot was never handed
    to the tracker.
  - The bubble chrome's frame-tone mechanism (`feed/bubble-frame.ts` and its
    `data-frame-tone` rules) had the child's border as its only user, and is
    deleted.
  - The sidebar's status mark rules in `styles.css` are scoped to the bubble
    head too (`:is(#ws-sidebar, .feed-child-head) .st…`).

### `FeedChildTarget.text` names a workspace

- WHAT: the text is the landing workspace's name, or, for a child landing
  into its repository's main branch, `wsm.MainWorkspaceName(repo.Name)`
  ("main (doom)"). Never a directory.
- WHY: the owner's request; the bubble is about workspaces, and a checkout
  path names none.
- CONSEQUENCE: `children.Deps.Home` is gone with the path abbreviation.

### The `merging` arm draws the `exchange` glyph

- WHAT: `render-colors.json#merge_glyphs.merging` is `exchange`, a new glyph
  name drawn from `images/glyphs/exchange.svg` (the `⇄` arrows) in the
  sidebar, and the character `⇄` in the Emacs table. The other merge arms keep
  the three-bar `merge` glyph. A merge turn (`merge_turn`) draws the
  `merging` arm's glyph, so it draws `exchange` too.
- WHY: the owner asked the sidebar to adopt `⇄` for an actively merging
  workspace, so the bubble's mark and the row's agree on it.
- CONSEQUENCE: the Emacs tab bar draws only `merge_failed`'s glyph, so its
  look does not change; its tables still map every name.

## Sweep

`FeedChildGlyph` and `FeedChildBorder` had no reference left once retired, and
are deleted. `vocab.MergeHeadGlyph` stays: the merge bubble's head still
carries it.
