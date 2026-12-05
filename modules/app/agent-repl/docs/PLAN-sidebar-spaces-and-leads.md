# Plan: sidebar spaces and their leads

Status: design in progress (started 2026-12-04). Nothing here is built. Each
point is marked **settled** (the owner stated it), **proposed** (put forward
and not yet ruled on) or **open** (a question still to answer).

A "space" is what the sidebar calls a container today, and a workspace is
one too (B13). A "lead" is the one agent that belongs to a space; the word is
for the code and the harness only (B14).

## 0. The two workstreams, and everything settled so far

The project is two consolidations. Both reach every layer: the drawing and its
gestures, the webapp's code, the wire contract, the agent API, the daemon's
model and its storage. Neither is only visual (S1).

Every item below is the owner's ruling. The later sections give the detail,
the proposals built on these, and the open questions.

### Across both

- S2. This project is a consolidation and a unification. When in doubt,
  unify: a new case takes the existing behavior rather than an exception.
- S1. A consolidation is never only visual. Each abstraction has one model at
  every layer, so the overhaul is a code consolidation and refactor as well.

### Workstream A: one sidebar design

- A1. A workspace is drawn one way everywhere in the sidebar: as the Open
  section draws it today.
- A2. Recently Merged and the Backlog draw workspaces that same way. Only the
  decoration around a list differs between sections.
- A3. The standard row changes to make room for the merge queue: the purple
  text naming the merging workspace's current step, and the re-enter control
  of a workspace evicted from the queue.
- A4. The merge queue is part of the overhaul. It becomes a space in the
  sidebar: a special, repository-specific space of workspaces, the analogue
  of a subsection.
- A5. The merge queue keeps a look similar to today's, but lists its
  workspaces the way the rest of the Open section does. Nothing about how it
  draws a workspace is special, in the code or anywhere else.
- A6. Open, Recently Merged and Backlog are mutually exclusive: while one is
  shown the other two are not drawn at all. The section label is not a space
  and does not fold. A click on it drops a menu for choosing among the three,
  with the same look and behavior as the "Workspaces" label that switches to
  "Chats".
- A14. The sidebar does not return to Open on its own when focus leaves the
  page.
- A7. The merge queue's graphic form is chosen from mock options drawn in the
  browser (`docs/mocks/sidebar-overhaul/merge-queue-options.html`).

- A8. A merge queue member is ONE line, like every row. Nothing makes a
  workspace's entry taller: no second line, and no header line for the
  head's step.
- A9. The merge queue differs from Open only in these ways:
  - a purple annotation per member, always one word (for example "testing",
    "evicted", "fixing"), looking as the queue's labels look today
    (`.sb-mq-label`, `webapp/src/styles.css`);
  - a re-enqueue button on an evicted workspace;
  - a well-defined order;
  - its workspaces are not reachable with `M-<number>`.
- A10. Reordering a workspace in the queue reorders the real queue, as a drag
  in the Merge Queue section does today. Reordering in Open changes how
  `M-<number>` resolves.
- A11. The number beside a queue member looks exactly like an Open row's tab
  number, but it is the member's place in the queue.

- A12. A workspace in the merge queue is drawn in ONE place, the queue. A
  child workspace in the queue is not drawn under its parent in the sidebar,
  only in its parent's footer.
- A13. The final design of the queue in the sidebar is the one the owner
  settled with the workspace `merge-queue-row-mocks`.

- A15. The merge queue's order, top to bottom: the workspaces its lead
  created (B27); then the active members, the one furthest along its steps
  highest; then the waiting members, by their place in the queue; then the
  evicted members, at the bottom.
- A16. An evicted workspace stays drawn in the merge queue, at its bottom, as
  the approved mock shows.

### Workstream B: one space model

- B1. What constitutes a space, and how it behaves, is unified across
  repositories, subsections, parent workspaces and the merge queue: a
  foldable thing with a main agent.
- B2. Every space has a lead. A parent workspace is its own. A repository, a
  subsection, the merge queue and the one-shots each have one the daemon
  makes for them.
- B3. A lead is a NORMAL workspace, as the deploy and production mediators
  are today. Nothing about it is special but two things: it is built in (the
  daemon makes it automatically), and the sidebar draws it as its space, under
  the space's name, in place of a row under a name of its own. A repository's
  lead is drawn as the repository is drawn today. "Hidden" is the wrong word
  for it. `SPC p p` lists "Doom", marked as a repository, and never
  `main (doom)`.
- B4. The user talks to a space's main workspace through the composer, as
  with any workspace.
- B5. The merge queue's main workspace is the deploy mediator. The mediators
  come under this regime.
- B6. "Main agent" is one representation in the code, giving a structural
  invariant for how a space's agent is recorded.
- B7. The main workspaces share one consolidated prescription (one metaprompt
  and the rest), differing only in their webapp views.
- B8. A click on an unselected space selects it. A click on the selected space
  folds or unfolds it.
- B9. A selected space shows its lead's feed, whether it is folded or
  unfolded. There is one view, today's workspace view, for every kind.
- B10. Dedicated views per kind are a future project and out of this one.
  (This replaces the earlier ruling that a repository and a subsection show a
  dedicated view in place of a feed.)
- B11. A click outside the sidebar does nothing to the selection or the keys.
  Selecting a space and then clicking into the composer keeps the number keys
  on that space's members, which is the point of selecting it. A click in the
  sidebar, outside the selected space, lifts the confinement. (This replaces
  the earlier ruling that a click outside the sidebar deselects.)
- B12. While a space is selected and unfolded, `M-<number>` is confined to its
  members, whatever kind the space is.
- B13. The abstraction more general than "workspace" and "repository" is a
  "space", replacing "container": a repospace, the merge queue space, a
  subsection's space. A workspace is itself a space: one that is just an
  interface to a specific agent.
- B14. A lead gets no user-facing name of its own. To the user it is
  the space's agent. In the code and the harness it is the "lead".
- B15. The deploy mediator becomes the "merge queue lead" everywhere in the
  harness and the code.
- B16. The production mediator becomes the repository's lead, named
  "<repository> lead" everywhere. It supersedes today's main workspace, and
  the two behaviors are consolidated.
- B17. A lead is told only of the workspaces it dispatched itself. A member
  of its space that it did not dispatch never notifies the lead by default:
  only when the user asks for it, or a subscription is made by hand.
- B28. "The workspaces a lead dispatched" means the members it created. The
  model keeps one relationship (a member is its lead's child), and B17 and
  B26 read the record of who created each workspace.
- B29. Joining the merge queue changes a workspace's parent from its own
  parent to the merge queue lead. The original parent is persisted in the
  daemon's workspace store, and an evicted workspace regains it.
- B30. The merge queue lead is not told when a queued workspace lands, ends a
  turn or anything else: it did not create them, so B17 applies.
- B31. While the keys are narrowed to a space, the numbers drawn restart at 1
  at the space's first member. Narrowing exists so that workspaces numbered
  past 9, which no `M-<number>` reaches, become reachable.
- B32. A space is stored as its lead's workspace record. A member the lead
  did not create is still the lead's child, under a quiet subscription: the
  lead is not told when it resolves, lands or anything else. The one
  exception is the merge queue's lead, which is told when a workspace is
  evicted.
- B33. A prompt the user sends the repository's lead implicitly turns off its
  production remediation and its automatic compaction. The lead's
  prescription says that while they are off this way, the lead proposes
  turning them back on in each later response, once it judges the user's
  questions resolved or resolving.
- B34. The repository's lead works in the repository's main worktree. It is
  literally today's main workspace, consolidated with the production
  mediator. Every other lead (a subsection's, the merge queue's, the
  one-shots') works in an ordinary worktree under `<repository>-worktrees`.
- B26. The workspaces a space's lead dispatched are always drawn above the
  space's other members.
- B27. In the merge queue space, the workspaces its lead dispatched (its
  fixes) are inside the ring, at the top, intermingled with no mark of their
  own. Their ordinary status marks tell them from the merges.
- B18. A space's members ARE its lead's children. Being a member of a space
  is being a child of its lead, with no distinction in the code, the model
  or the drawing. Filing a workspace into a subsection makes it a child of
  that subsection's lead, a repository's workspaces are its lead's children,
  and a workspace a lead dispatches is a member of its space. A parent
  workspace is unique only in being its own lead. (This replaces the earlier
  ruling that the two sets are distinct, after the owner saw them drawn.)
- B19. A space therefore draws one set of rows, with one indentation rule.
- B21. Selecting a member of the selected space does not change the number
  keys. Narrowing the keys to a member that is itself a space takes a
  shift-click on it while its parent space is the one narrowed to.
- B22. One-shots get a per-repository space of their own. It is a normal
  subsection in every respect, its lead included, drawn with a grey border
  around it and a one-shot icon before its name. The merge queue space is
  drawn the same way: a border and its own icon.
- B23. When the merge queue space is the selected one, `M-<n>` reaches its
  members by their place in the queue, the number drawn beside each.
- B24. The Emacs tab bar is unchanged by narrowing: it shows every tab.
- B25. The number keys select the members of whichever section is shown.
  With Recently Merged or Backlog shown they select that section's rows, as
  they do in Open.
- B20. A space's lead is inherent: it is there for as long as its space is,
  from the moment the space is made. A subsection's lead is made with its
  subsection. (This replaces the earlier ruling that it starts at the first
  prompt to it.)

## 1. Where things stand today

- The sidebar has three things that hold workspaces and fold: repository
  sections, subsections, and parent workspaces
  (`webapp/src/sidebar/AGENTS.md`, "Folds").
  - They share one fold model in the daemon (`openRegion.fold` and
    `childrenFolded`, `daemon/internal/resolve/sidebar/taborder.go`).
  - Their gestures differ. A click anywhere on a repository or subsection
    header folds it (`webapp/src/sidebar/section-fold.ts`). A double click on
    a subsection's name renames it. A parent workspace's row selects its feed,
    and only its status mark folds its children
    (`webapp/src/sidebar/children-fold.ts`).
  - None of the three can be selected. Only a workspace can.
- A fold is not cosmetic. A covered row loses its tab number, its webapp page,
  its shim and its Emacs slot (`webapp/src/sidebar/AGENTS.md`, "Visibility").
- `M-1` to `M-9` address one global tab bar. The daemon numbers it
  (`frontend.v1.RosterOpenRowTab`), and the sidebar and the Emacs tab bar both
  paint those numbers (`lisp/keybindings.el`, `webapp/src/sidebar/tab-numbers.ts`).
- A workspace's row is already one message on the wire, `frontend.v1.RosterRow`
  ("one workspace as every list draws it"). Each list wraps it in its own row
  type for the family and state that list carries (`frontend.v1.RosterOpenRow`,
  `frontend.v1.RosterBacklogRow`, `frontend.v1.RosterMergedRow`,
  `frontend.v1.RosterClosedRow`).
  - The merge queue is the exception: its lines are not rows at all, but
    credits naming a workspace (`frontend.v1.RosterMergeQueueSubject`,
    `webapp/src/sidebar/merge-queue-view.ts`).
  - The webapp draws every list's rows with one drawer that branches on the
    list (section 5.1).
- The Open, Merge Queue, Recently Merged and Backlog sections are separate
  bands. Recently Merged and Backlog fold themselves when focus leaves the page.
- Two kinds of agent already belong to something larger than themselves, and
  the daemon represents them two different ways.
  - A repository's main workspace is recognized by sitting on the main
    checkout. It lands nothing itself and dispatches one-shot workspaces. The
    daemon refuses it one-shot marks and `place` calls.
  - The standing mediators (`wsm.MediatorRole`: `deploy` and `production`) are
    recorded per repository in one table per role
    (`daemon/internal/wsm/deploystanding.go`). One engine runs both
    (`daemon/internal/merge/standingchecks.go`, `mediatorRole`), and every way
    they differ is a field of that struct.

## 2. Proposals still standing

Put forward and not ruled on. Everything ruled on is in section 0.

- Every node of the sidebar's tree is a workspace, and two attributes carry
  every difference between kinds: a role (a lead directs and lands nothing; a
  worker has a branch and lands work) and a decoration (repospace,
  subsection, merge queue, one-shots, plain row).
- One record ties a space to its lead: the space's kind, the space, and the
  lead workspace. A space has at most one lead and a workspace leads at most
  one space, both enforced by the database. "Is a lead" is read from that
  record alone, replacing the main checkout test and the two mediator tables.
- The daemon creates a lead when it is first needed, briefs it, and replaces
  it when it is gone. Agents address a lead by its space's name.
- A lead is created the way any workspace is. Nothing in its creation, its
  directory or its session is particular to leads (B3).
- The leads' one prescription (B7) is a shared lead brief with a short
  section per kind, because the merge queue lead's and the repository lead's
  duties differ (section 3).
- The daemon owns which space the keys are narrowed to, and keeps numbering.
- The merge queue's lines become `frontend.v1.RosterRow` rows, and the
  per-list wrappers shrink to what truly differs between lists.

## 2a. How "members are the lead's children" (B18) lands

What parent and child carries today, and what each part means once every
member is its lead's child:

| today's parent and child | for a lead and its members |
|---|---|
| the child nests under its parent in the sidebar | this is membership itself |
| the landing target is a separate attribute; a retarget keeps it (`workspace set -parent`) | filing and moving never change where a workspace lands |
| at create, a child lands into its parent by default | a lead has no branch of its own, so a lead's child lands on main by default |
| the parent's footer lists its children, and its feed draws a bubble per child | the lead's feed and footer are the space's members panel, with nothing new built |
| the parent, or the user, may land the child | a lead may land its members |
| the parent cannot close, backlog or finish while a child is open | a lead never does any of these, so nothing changes |
| the parent is told of the child's questions, landing and close | proposed below |

Consequences, proposed:

- One tree. The repository's lead is the root. Subsection leads, the merge
  queue lead and the one-shots lead are its children, and so is every
  workspace filed in no subsection.
- "Top level" and "peer" stop being a separate relationship: a peer is a
  child of its repository's lead.
- Filing into a subsection, moving between subsections and adopting are one
  operation, retargeting the parent. `workspace place` and
  `workspace set -parent` become one verb, and a space is named as a parent
  by its own name.
- Deleting a subsection retargets its members to the repository's lead.
- The merge queue (B29). While a workspace is queued, its original parent
  still lists it in its footer (A12), is told when it lands, and may not
  close under it. Proposed: those three read the persisted original parent.
- Eviction (A16, B29). An evicted workspace stays drawn in the queue, and a
  workspace is drawn where its parent is (B18). Proposed: it stays the queue
  lead's child while it is evicted, and regains its original parent when it
  leaves the queue without landing, by a discard.
- The numbers (B31, B24). The daemon numbers the narrowed space's members
  from 1, and the sidebar and the tab bar paint that one numbering as they do
  today: the tab bar keeps every tab, and only the narrowed space's tabs
  carry a number.

## 2b. Design drafts

Drafted from the code on 2026-12-04, for the owner to rule on.

### 2b.1 The repository's lead (B16)

Today's main workspace is known only by sitting on the repository's main
checkout (`wsm.IsMainWorktree`), a test made at about twenty sites. What
hangs on it, and where each goes:

| today, by the main checkout test | under the repository's lead |
|---|---|
| named `main (<repository>)`, and may not be renamed | named by its space, the repository |
| may not be marked one-shot, closed or forgotten | a property of every lead |
| may not be filed into a subsection by an agent | gone: a lead is the root of its tree |
| remote control is on by default | kept, for the repository's lead |
| told in its session that it is the main workspace and lands nothing | the lead prescription (2b.2) |
| the workspace other workspaces' "lands into main" is drawn against | drawn against the repository's space |

What comes from the production mediator: its checks of each span between
landings, its `decide`, `dispatch` and `fold` verbs, its children, its notes
file, and being compacted and never cleared.

Proposed:

- The repository's lead is one workspace doing both jobs: it answers the
  user's prompts as the main workspace does, and takes the production checks
  the daemon starts.
- It works in the repository's main worktree: it is the workspace called
  "main" today, taking on the production mediator's duties (B34). The main
  checkout test stays as how the daemon finds it, in one place.
- One conversation holds the user's prompts and the checks. A prompt from the
  user turns the checks' remediation and the compaction off until the lead's
  proposal to turn them back on is accepted (B33).

### 2b.2 The one lead prescription (B7)

- One brief, the lead brief, given to every lead when its session starts:
  which space it leads; that it lands nothing itself and does its work
  through workspaces it creates; that its space's members are its children;
  that it is told only of the members it created (B17); how to read its
  members and prompt them.
- One short section per kind, appended to that brief:
  - repository: the production checks and their verbs;
  - merge queue: the deploy checks and their verbs, and that it holds the
    queue until it decides;
  - subsection and one-shots: nothing more.
- The occasion briefs (`prompts/deploy-intake.md`,
  `prompts/production-intake.md` and their siblings) stay as they are: each
  tells a lead of one event, and is no part of the prescription.
- The metaprompt's rules about a repository's main workspace become rules
  about a lead.

### 2b.3 Storing a space, and sending it

The tree is already what B18 makes it: a space is its lead, and a member is
its lead's child. So a space needs no record of its own.

Storage, proposed:

- A space is its lead's row in `workspaces`. One new column says what kind of
  space the workspace leads: none (an ordinary workspace), repository,
  subsection, merge queue, one-shots.
  - It replaces `wsm.Workspace.Mediator`, the main checkout test, the
    `subsections` table and the two mediator tables.
- Membership is `workspaces.parent_id` alone. `workspaces.subsection_id`
  goes away. Every workspace but a repository's lead has a parent, so "top
  level" is no longer a state.
- The fold is `workspaces.children_folded` alone. `repositories.folded` and
  `subsections.folded` go away.
- A space's name and its place among its siblings are its lead's.
- The database enforces: one repository lead per repository, with no parent;
  one merge queue lead and one one-shots lead per repository, each a child of
  the repository's lead; a subsection's lead is a child of the repository's
  lead.
- A subsection's lead exists from the moment the subsection is made, because
  its members are its children (B20). It is made as any workspace is made
  (B3).
- New columns: the original parent of a queued workspace (B29), and the space
  the keys are narrowed to, beside the current selection.

The wire, proposed:

- `frontend.v1.RosterOpenRow` is already a row with its children, their fold
  and its tab number. A space is that same message, with one added field for
  its decoration: repository header, subsection header, merge queue ring,
  one-shots ring, or none.
  - It replaces `frontend.v1.RosterRepoSection`, `frontend.v1.RosterSubsection`
    and `frontend.v1.RosterRepoMergeQueue`.
- A merge queue member is a `frontend.v1.RosterRow` with a queue annotation:
  its word, its place, and whether it offers re-enqueue.
- A fold request names a workspace, the space's lead. The other targets of
  `agentrepl.v1.SidebarViewFoldSection`, and `agentrepl.v1.FoldRepositoryRequest`,
  go away. Narrowing the keys is a new request of the same kind.

The agent API, proposed:

- One verb files, moves and adopts: `workspace set WS -parent SPACE`, where a
  space is named by its own name. `workspace place` and its subsection flags
  go away.

The webapp, proposed:

- One drawer draws a row and its children, with the decoration choosing the
  header and the ring. `section-fold.ts` and `children-fold.ts` become one
  fold, and `subsections.ts` and `merge-queue-view.ts` become decorations.

## 3. What the two mediators share

- Both are standing: one workspace per repository, kept across every check,
  made by the daemon when the repository has none and reopened when closed.
- Both are run by the one engine, configured per repository
  (`repoconfig.v1.MediatorAgent`).
- Both are told of an occasion by an intake brief, read the warning and error
  log sites of a window, and decide it with one verb: nothing to do, or
  dispatch.
- Both dispatch one-shot children that fix what they found.
- Both are always shown and run whatever folds them, hold a reserved name,
  are compacted and never cleared, and share one notes file and one ignore
  list.
- They differ in the occasion (each deploy, against the span between two
  landings), in whether the queue is held for the decision (deploy only), and
  in their verbs (`approve` against `decide`, and production's `fold`).

## 4. The approved sidebar design

The owner approved this design in the workspace `merge-queue-row-mocks`. The
reference is `docs/mocks/sidebar-overhaul/merge-queue-options.html`.

Where the mock and section 0 differ, section 0 holds: the mock's notes say a
click outside the sidebar deselects a space, which B11 replaced.

### Indentation

- A repository's own members (its workspaces in no subsection) stand at the
  left edge, level with its subsections' headers.
- A subsection's members stand one step in under its header, along a guide.
  The one-shots space and the merge queue space are subsections in this.
- A parent workspace's children stand one step in under it, along a guide,
  as today.

### Rows

- Every workspace is the one standard Open row on one line: tab number,
  status mark, name, when-column. Recently Merged and Backlog draw the same
  row.
- A merge queue member waiting in line has a grey dot, a grey name and no
  word. An active member has its normal status mark and one purple word,
  drawn as today's queue label.
- The words are: rebasing, building, testing, fixing, deploying, checking,
  paused, evicted. There is no "waiting" word.
- An evicted member has a re-enqueue control. Discard is in the row's menu.
- A queue member's number sits in the tab number's slot and looks like one,
  but is its place in the queue. Dragging a member reorders the real queue.
- No member draws the merge glyph. The glyph stays on the queue's header,
  where it is the pause control.
- The head's clock uses the when-column's merging arm
  (`frontend.v1.RosterRowWhenSyncMerging`). Its stage history moves to the
  row's detail panel.

### Spaces

- The merge queue is a subsection at the bottom of its repository, drawn only
  while it has members. A 0.5px ring surrounds it, the feed's
  selected-bubble outline: the canonical purple while it runs, the canonical
  orange while paused. While paused, its header label and the head's word
  turn orange too.
- The one-shots space is a subsection with the same ring in grey, just above
  the queue.
- A folded space shows its header and count only. A folded queue also shows
  the head's word.

### Section heading

- One heading names the section shown (Open, Recently Merged or Backlog), in
  normal capitals, with today's parenthetical: "Open (14/20)", "Recently
  Merged (2 today, last 2h ago)", "Backlog (3)".
- A click on the heading drops a menu of the three, with the caret and the
  checkmark, exactly as the Workspaces title at the top of the sidebar does.

## 5. How far each abstraction is one model today

Read from the code on 2026-12-04, layer by layer.

### 5.1 The workspace: one model nearly everywhere

| layer | today |
|---|---|
| storage | one type, `wsm.Workspace` |
| daemon's roster | one function builds every row (`daemon/internal/resolve/sidebar/rows.go`, `row`) |
| wire | one `frontend.v1.RosterRow`, wrapped per list |
| webapp | one drawer, `drawRosterRow` (`webapp/src/sidebar/row.ts`), told which list it draws for (`RowPlace`: `grouping`, `merged`, `backlog`) and branching on it about a dozen times |
| the merge queue | outside all of it: its own messages and its own drawer |

So the work is to remove the drawer's per-list branches and to bring the
queue's lines onto the row.

### 5.2 The space: one rule in the middle, split at both ends

| layer | today |
|---|---|
| storage of membership | three columns: a workspace's `repo_id`, `subsection_id` and `parent_id` |
| storage of the fold | three places: `repositories.folded`, `subsections.folded`, `workspaces.children_folded` |
| daemon's fold rule | one, for tabs and visibility (`daemon/internal/resolve/sidebar/taborder.go`) |
| wire, daemon to webapp | three messages: `frontend.v1.RosterRepoSection`, `frontend.v1.RosterSubsection`, `frontend.v1.RosterOpenRow.children_fold` |
| wire, fold request | one message naming its target, `agentrepl.v1.SidebarViewFoldSection`, beside a second repository-only endpoint, `agentrepl.v1.FoldRepositoryRequest` |
| webapp | repository and subsection share `webapp/src/sidebar/section-fold.ts`; a parent's children have their own `webapp/src/sidebar/children-fold.ts` |
| agent API | separate verbs per kind: `workspace subsections` and `place`, parent through `create` and `adopt`, `repository register` |
| selection | none at any layer |

### 5.3 The lead: two mechanisms, unrelated

| layer | main workspace | mediators |
|---|---|---|
| how the daemon knows it | it sits on the repository's main checkout | `wsm.Workspace.Mediator`, and one table per role |
| who makes it | the repository's registration | the daemon, when a check is first owed |
| its prescription | a notice ending its system prompt | intake briefs per occasion (`prompts/deploy-intake.md`, `prompts/production-intake.md`) |
| what runs it | the user's prompts | one engine for both roles (`daemon/internal/merge/standingchecks.go`) |
| in the sidebar | an ordinary row | ordinary rows, always shown |

## 6. Open questions

None stand with the owner as of 2026-12-04.

## 7. Sequencing

Ordered by what each stage needs to exist first. Each stage is a complete
change that lands on its own and regresses nothing. Stages with no arrow
between them may be built at the same time.

```text
1 space storage ──► 2 space on the wire ──► 6 merge queue space
       │                    │                     ▲   ▲
       │                    ├──► 7 one-shots ring │   │
       │                    └──► 8 narrowed keys  │   │
       ├──► 3 one agent API                       │   │
       └──► 4 leads consolidated ─────────────────┘   │
5 one standard row ───────────────────────────────────┤
       └──► 9 section heading menu                    
```

### Stage 1: the space in the daemon's storage

- A workspace record says what kind of space it leads (B32). The
  repository's lead is the main workspace's record; the deploy mediator's
  record becomes the merge queue's lead.
- Every subsection gets a lead record, its members become that lead's
  children, and workspaces in no subsection become children of the
  repository's lead (B18). The one-shots subsection becomes the one-shots
  space.
- One fold, the children fold. The `subsections` table, the mediator tables,
  `repositories.folded` and `workspaces.subsection_id` go away, with a
  migration of what they hold.
- The quiet subscription lands here, with the tree (B17, B28, B32): the
  footer's children panel, the child notices and the close rule read who
  created a workspace, so a lead is never told of members it did not create.
  Without it, the repository's lead would be told of every workspace.
- A subsection's lead is created with its subsection, as any workspace is
  created (B3, B20).
- The roster keeps sending today's messages, built from the new tree, so
  nothing changes on screen.

### Stage 2: the space on the wire and in the webapp

Needs stage 1.

- One recursive row with a decoration replaces the repository, subsection
  and children messages (2b.3). One fold request, naming a workspace.
- One drawer and one fold in the webapp.
- Leads are drawn as their spaces (B3): the main workspace and the mediators
  no longer have rows under names of their own, and are reached through
  their space's header.
- The click rule arrives with it, since a header is now its lead's row: a
  click selects the space and shows its lead's feed, a second click folds it
  (B8, B9).
- The approved indentation (section 4), and a lead's own workspaces drawn
  first (B26).

### Stage 3: one agent API

Needs stage 1.

- `workspace set WS -parent SPACE` files, moves and adopts. `workspace place`
  and its subsection flags go away, and the filing brief and the
  `agent-repl-workspaces` skill are rewritten for it.
- A space is addressed by its name, which reaches its lead. `SPC p p` lists
  the repository by its name with a kind mark (B3).

### Stage 4: the leads consolidated

Needs stage 1.

- The repository's lead takes the production mediator's checks, verbs and
  children, in the main worktree (B16, B34). The production mediator's
  workspace is retired.
- A prompt from the user turns the production remediation and the compaction
  off, and the lead proposes turning them back on (B33).
- The deploy mediator is renamed the merge queue lead throughout the code and
  the harness (B15).
- The one lead brief with its section per kind (B7, 2b.2), and the
  metaprompt's main workspace rules rewritten as lead rules.

### Stage 5: one standard row

Needs nothing.

- The row drawer's per-list differences are removed, so Recently Merged and
  the Backlog draw the Open row (A1, A2).
- The row gains its queue annotation: the word, the place and the re-enqueue
  control (A3), unused until stage 6.

### Stage 6: the merge queue as a space

Needs stages 2, 4 and 5.

- The queue's lines become standard rows in the merge queue space, at the
  bottom of its repository, with its ring, its order and its words
  (section 4, A8 to A16).
- Joining the queue moves a workspace under the queue's lead and persists its
  original parent; the footer, the landing notice and the close rule read it
  (B29). The queue's lead is told of an eviction only (B30, B32).
- The Merge Queue section and its drawer are removed.

### Stage 7: the one-shots ring

Needs stage 2.

- The one-shots space's grey ring and its icon (B22).

### Stage 8: narrowed keys

Needs stage 2.

- The daemon holds which space the keys are narrowed to, and numbers its
  members from 1 (B12, B31). The sidebar and the tab bar paint that
  numbering; the tab bar keeps every tab (B24).
- A click in the sidebar outside the space lifts it, a click outside the
  sidebar does nothing (B11), and a shift-click narrows to a member (B21).
- The merge queue's members are reached by place when it is the narrowed
  space (B23), once stage 6 has landed.

### Stage 9: the section heading menu

Needs stage 5.

- One heading with its menu of Open, Recently Merged and Backlog, drawn as
  the Workspaces title's menu is (A6), with no return to Open on its own
  (A14).
- The number keys select the rows of the section shown (B25).

### Stage 10: check the running sidebar against the mocks

Needs every other stage landed and deployed. Asked for by the owner on
2026-12-04.

- The coordinator takes screenshots of the running sidebar: Open with a
  repository, a subsection, a parent and its children, the one-shots ring,
  and the merge queue space running, paused, folded and holding an evicted
  member.
- It sends them to the workspace `merge-queue-row-mocks`, which made the
  approved mock (`docs/mocks/sidebar-overhaul/merge-queue-options.html`), and
  asks it to say where the running sidebar differs from the mock.
- Every difference is either fixed by the workspace whose stage drew it, or
  put to the owner when the mock and a later ruling disagree.

## 8. Progress

The workspace `container-sidebar-overhaul` coordinates. Each stage is built
by a child workspace of its own and landed piecemeal through the merge queue.

| stage | workspace | state |
|---|---|---|
| 1 space storage | `space-storage-stage-1` | started 2026-12-04, landing in three parts: the space kind, the quiet subscription, the tree |
| 5 one standard row | `standard-row-stage-5` | started 2026-12-04 |
| 2, 3, 4, 6, 7, 8, 9 | | waiting on the stages they need |
| 10 check against the mocks | `container-sidebar-overhaul` with `merge-queue-row-mocks` | waiting on every other stage's deploy |

The contract's shape (stage 2) and the single filing command (stage 3) are
the coordinator's to decide; the owner delegated them.
