# The merge queue as a space (stage 6 of the sidebar spaces plan)

The merge queue was drawn in a section of its own, out of credits naming
workspaces (`frontend.v1.RosterMergeQueueSection` and the messages under it),
by a drawer of its own (`webapp/src/sidebar/merge-queue-view.ts`). Stage 6
(`docs/PLAN-sidebar-spaces-and-leads.md`, rulings A3, A4, A5, A7 to A10, A12 to
A16, A18, B5, B15, B22, B27, B29, B30) makes it a repository's space like any
other: its lead is the merge queue lead, its members are the lead's children,
a queued workspace is drawn in the queue only, and every member is the one
standard row. The only things the queue has that other spaces lack are the
one purple word, the place beside a waiting member's name, the re-enqueue
control of an evicted member, its order, its ring and its pause. The design
was delegated and made autonomously.

## Assumptions

- ASSUMPTION: the frontends of the roster are the webapp's sidebar, Emacs's
  roster reader and the daemon's own readers, as stage 2's record verified.
- ASSUMPTION: Emacs never meets a daemon of another build (stage 2's record,
  entry 9), so only the webapp page needs the old queue stream through a
  handover.
- ASSUMPTION: the agentrepl.v1 requests the queue's controls send
  (`UpdateMergeQueueRequest` pause, resume and move_to, `RequeueMerge`,
  `DiscardMerge`) already name a repository or a workspace, so no request
  changes. Verified by reading their endpoint files.

## Iteration sequence

Autonomous default: the row's queue standing, then the merge queue header,
then the head's stages, then the old section's banner.

## Landed changes

### 1. A row's standing in a merge queue (`RosterRow.queue`)

- WHAT: `frontend.v1.RosterRow` gains `queue` (85), a `RosterRowQueue` whose
  arm is the standing: `waiting` (its place), `active` (its one word),
  `evicted` (the word "evicted", the re-enqueue control and the row menu's
  discard item), and `github` (the GitHub merge queue's "#3 of 5").
- WHY: A3 and A9 put the word and the control on the standard row; A18 puts a
  waiting member's place beside its name and none on an active member or one
  the lead made; A16 keeps an evicted member drawn.
- The words are one closed list the daemon owns: finishing, rebasing,
  building, testing, fixing, committing, deploying, checking, paused,
  evicted. The mock's list lacked "finishing" and "committing"; each is one
  word, names a step no other word names, and is drawn in its own word. Multi-word steps
  collapse: resolving conflicts and fixing tests are "fixing", pre-deploy is
  "building", post-deploy is "deploying", a merge held for its deploy check
  is "checking", the head of a paused queue is "paused". Every off-queue
  cause ("evicted", "failed", "restart failed") is drawn "evicted".
- The word is drawn text, not a oneof of states: the client draws it
  verbatim in one style, and the paused ink comes from the space's own
  paused arm.
- The GitHub arm: such a workspace never joins agent-repl's queue (B29 is
  about agent-repl's queue), so it is not the queue lead's child and stays
  where it is filed. Its place moved from the retired section onto its row,
  so nothing it showed is lost. Put to the coordinator as the default; the
  alternative (drawing it inside the queue's space without reparenting) would
  break "a member is its lead's child" (B18).
- Consequences:
  - Queue position now lives on the row, so a queue that moves resends the
    rows whose place changed, not one stream. Accepted: a move changes a
    handful of rows.
  - The order of the space's members is the daemon's (A15), so the client
    sorts nothing.

### 2. The merge queue space's header (`RosterOpenRowSpaceMergeQueue`)

- WHAT: the empty arm gains `key` (the repository a pause names), `run`
  (`running`, or `paused` with when, by whom and whether hard) and
  `head_word` (the first active member's word, drawn while folded; later
  retired and reserved for `last_merge`, when the repository's last merge landed,
  drawn "last merge D ago" folded or not).
- WHY: section 4 of the plan: the glyph on the queue's header is the pause
  control, the ring and label turn orange while paused, and a folded queue
  shows the head's word.
- The deploy check's purple label (`RosterMergeQueueMediation`) has no
  successor: the merge queue lead is the space's header, and its own status
  mark and feed say what it is doing (B3, B9). A merge held for the check
  draws the word "checking".
- `RosterMergeQueuePauser` is reused for `paused.by`: it is the pauser's
  vocabulary, not a drawing path, and survives the old section's retirement.

### 3. The head's stages in the detail panel

- WHAT: `RosterRowDetail.merge_stages` (6), each a `RosterRowDetailMergeStage`
  with its label, its round and its state arm.
- WHY: section 4 of the plan: "Its stage history moves to the row's detail
  panel". The stage is re-declared under the row rather than reusing
  `RosterMergeQueueStage`, because that message is the old section's and goes
  with it.

### 4. The old section, served for one release

- WHAT: `RosterPush.merge_queue` and every message it reads stay, under a
  banner naming them the previous build's shape. The daemon keeps filling
  the stream.
- WHY: the standing rule after the 2026-12-05 outage: every landing's
  incumbent keeps working through a handover of any length. A page of the
  previous build reads only this stream for the queue.
- Consequences:
  - A page of the previous build, served by this daemon, draws a queued
    workspace twice: in its Merge Queue section and under the merge queue's
    header, where the reparent files it. Accepted: the window closes at the
    page's reload.
  - A page of this build served by the incumbent draws no queue words and no
    Merge Queue section, and draws queued workspaces under their own parents.
    Accepted for the same window; it is degraded, never broken.
  - The landing after this one removes the stream, the section's messages,
    `RosterMergeQueueSection`'s fold and size arms of
    `agentrepl.v1.UpdateSidebarView`, and every reader of them.

### 5. A landed merge still deploying is the first member at work

- WHAT: a landed merge whose deploy's check is still owed is drawn in the
  merge queue's space as its first member at work, its word "deploying"
  while its deploy rolls out and "checking" once the lead checks it, and
  `head_word` is drawn only while the space is folded.
- WHY: the mock (A15, furthest along first). The workspace is still open:
  Recently Merged holds workspaces closed and merged
  (wsm.WorkspaceHead.MergeSettled), and a finishing workspace closes only
  once its deploy succeeds. The store keeps it a member through
  deploying_merges, which the teardown writes before the landing's queue row
  goes (merge.run.settleDeploying), until the check ends.
- RETRACTED: an earlier draft of this entry held that such a merge is in
  Recently Merged and gave the header its word instead. Root cause: the
  merged list was read as holding every merged workspace, without reading
  that it requires the workspace closed. The coordinator caught it.

### 6. The escalated check's release is on the queue's header

- WHAT: `RosterOpenRowSpaceMergeQueue.escalation` (5), set while the queue's
  lead escalated a deploy's check and the queue waits on the user, carrying
  `RosterOpenRowSpaceMergeQueueRelease`, the control a click on which sends
  `agentrepl.v1.UpdateMergeQueueRequest.release_escalation` for the header's
  repository.
- WHY: the coordinator's ruling (2026-12-05): the release the retired Merge
  Queue section drew beside "ZETTEL NEEDS YOU" belongs on the queue space's
  header, the lead's row, as the re-enqueue control sits on an evicted
  member. It corrects entry 2, which gave the deploy check's label no
  successor and so dropped its release with it. The label's other stages need
  none: the lead's own status says what it does.

### 7. The Merge Queue section's stream is retired (the second landing)

- WHAT: `RosterPush.merge_queue` (3) is reserved, and every message only it
  read is removed: `RosterMergeQueueSection` and its fold and height arms,
  `RosterMergeQueueRepoGroup`, `RosterRepoMergeQueue`, its head, waiting,
  repair, off-queue and GitHub lines, their subject, stages and clocks,
  `RosterMergeQueuePaused` and the `RosterMergeQueueMediation` family.
  `agentrepl.v1.SidebarViewFoldSection.merge_queue` (11) and
  `SidebarViewSectionSize.merge_queue` (1) are reserved, with
  `SidebarViewMergeQueue`. `RosterMergeQueuePauser` stays: the queue space's
  header names who paused it (`RosterOpenRowSpaceMergeQueuePaused.by`).
- WHY: entry 4's one release has passed: this landing's incumbent is the
  first landing, whose page draws no Merge Queue section, sends neither
  request arm, and accepts a whole push without the stream
  (`webapp/src/sidebar/roster-streams.ts`, landed with it for this purpose).
  Emacs never reads the stream and never meets a daemon of another build.
- Consequences: the daemon's queue reader (`merge.rosterLine`) hands the head's
  stages to the roster as `RosterRowDetailMergeStage`, so the conversion
  between the two stage shapes goes; the stored Merge Queue section's fold
  and height (`wsm.SidebarView`) are read by nothing and leave the view; their
  storage columns stay until a contract step.

### 8. The queue's header draws a bare count

- WHAT: `RosterOpenRowSpaceMergeQueue.count` (6), a
  `RosterOpenRowSpaceMergeQueueCount` holding how many members the space
  holds, drawn bare after the header's name ("Merge queue 6", folded
  "Merge queue 6 deploying").
- WHY: stage 10's comparison with the mocks: the mock draws the count, the
  first landing drew none. A message rather than a bare integer, so a daemon
  that sends none is told apart from an empty count.
- Consequences: a page of this build served by the first landing's daemon
  gets no count and draws none through the handover; the landing after this
  one requires it.

### 9. The merge queue's space is drawn members or not; its count is required

- WHAT: every repository with a merge queue lead draws its merge queue's
  space, and an empty queue draws its header alone: glyph, name, a count of
  0, its ring purple or orange, its pause glyph live.
  `RosterOpenRowSpaceMergeQueue.count` is required, and its `members` may be
  0.
- WHY: the owner's ruling (2026-12-07): an empty queue left no header and no
  pause control in the sidebar. Entry 8's one release has passed, so the
  count is required.
- Consequences:
  - A queue's pause reaches its header without any member:
    `sidebar.MergeQueue.Repository` names the registered repository whose
    queue it is (`merge.registeredRepositoryOf`), and a joining daemon tells
    the roster every registered repository's queue, empty ones included.
  - A page of the previous build served by this daemon draws the empty
    space as it draws any empty space (its header alone, greyed as an
    empty space's label is) with its count of 0. A page of this build served
    by the previous daemon sees no space while the queue is empty.

### 10. Only the head's word "paused" takes the paused ink

- WHAT: `RosterRowQueueWord`'s comment now says only "paused", the head's
  word while its queue is paused, is drawn in the paused ink; every other
  word keeps the queue's purple. No shape changed.
- WHY: stage 10's recheck (0.652.1): a paused queue turned every member's
  word orange, where the mock turns only the ring, the header and the
  head's word orange and changes no other row.
- Consequences: the webapp names each word on its element
  (`data-queue-word`) and the stylesheet inks only `paused` orange. The
  daemon still sends "paused" for every active member of a paused queue
  (`resolve/sidebar/queuespace.go` `activeStanding`); whether a repair
  running in a paused queue should keep its "fixing" word, as the mock
  draws it, is the coordinator's to rule on and is not changed here.

### 11. An active member carries its session's own status

- WHAT: `RosterRowQueueActive.session` (2), an optional
  `RosterRowQueueSessionStatus` naming the `roster_status` arm the
  member's session stands on beneath its merge.
- WHY: the coordinator's ruling on stage 10's recheck: an active member
  draws its session's own status under the merge, as the mock's green
  "deploying" dot does, since the ring already says the queue runs.
- Which arm wins: on the member's row in the queue's space, the session
  arm draws the mark and decides the name's ink; `RosterRow.status` decides
  everything else, and every other surface reads it alone. A merge running
  a turn ("fixing") has the turn's arm in both, so it takes the same path.
- Shape: the arm is a vocabulary name, as `FeedChildMarkArm` is, not a
  second copy of `RosterRow.status`'s oneof. A duplicated oneof of some
  thirty arms would drift from the row's as arms are added, and the arm
  is drawn from the vocabulary file in both places already.
- Consequences:
  - The footer resolves the session status with the merge removed from
    the ladder (`footer.SessionStatus`), publishes it beside the status,
    and tells the roster when it moves, so a turn ending under a running
    merge redraws its member.
  - Absent (an incumbent daemon): the page draws the merging purple dot
    as before. An incumbent page ignores the field and draws purple.
  - A waiting member carries none and draws grey, dot and name.

### 12. A row drawn in the one-shots space says so

- WHAT: `RosterRow.one_shots_member` (86), an empty
  `RosterRowOneShotsMember` present while the row is drawn inside its
  repository's one-shots space.
- WHY: owner ruling B22 puts the one-shot glyph on the one-shots space's
  header alone, and the recheck found a member drawing the glyph in
  place of its dot. Rulings A1 and A2 draw a row from what it carries, so
  the daemon says where the row is drawn rather than the page guessing.
- Alternatives rejected: dropping `RosterRow.one_shot` from members
  changes that marker's whole-life contract and the feed and footer that
  read it; the sidebar never drawing the glyph loses it on a one-shot
  placed outside the space.
- Consequences: the sidebar draws the glyph on a row carrying `one_shot`
  and not `one_shots_member`. A row from an incumbent daemon carries no
  marker and keeps the glyph. A kept row's key carries the marker, so a
  move into or out of the space rebuilds it.

### 13. A pause changes the head's word alone

- WHAT: no shape changed. The daemon now chooses each active member's word
  in one place (`resolve/sidebar/queuespace.go` `heldWord`): in a paused
  queue only the head (the landed merge still deploying, else the first
  merge admitted to the line) draws "paused", and every other member keeps
  its own word.
- WHY: the coordinator's ruling on the question entry 10 left open: the
  mock changes no row but the head's when the queue pauses.
- A repairing head keeps "fixing": a repair is a running turn the pause
  does not stop, so "paused" would misstate it, and the header alone says
  the queue is paused.
- Entry 10 said the daemon still sent "paused" for every active member;
  that was true until this change and is no longer.
- Unchanged: a deploy check's hold still draws every merge at work in line
  "checking" (A9); no ruling covers it.
