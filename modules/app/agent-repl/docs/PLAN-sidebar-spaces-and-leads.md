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
  browser (`docs/mocks/sidebar-overhaul/merge-queue-options.html`, on the
  branch `merge-queue-row-mocks`).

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

Suggested and awaiting a ruling (sent to `merge-queue-row-mocks` to draw):
discard lives in the row's menu; a paused queue shows on the space's header
and as the head's word; the head's stage history moves to the row's detail
panel; the head's clock uses the when-column
(`frontend.v1.RosterRowWhenSyncMerging`); the word comes from a closed list
the daemon owns; the queue sits at the top of its repository and is drawn only
with members; when the queue space itself is selected, `M-<n>` selects the
member at place n (reconciling A9 with B12); the deploy mediator has no row.

### Workstream B: one space model

- B1. What constitutes a space, and how it behaves, is unified across
  repositories, subsections, parent workspaces and the merge queue: a
  foldable thing with a main agent.
- B2. Every space has a main workspace. A parent workspace is its own. A
  repository, a subsection and the merge queue each have a hidden one.
- B3. A hidden main workspace has no representation for the user at all. It is
  an implementation detail. `SPC p p` lists "Doom", marked as a repository,
  and never `main (doom)`.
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
- B14. The hidden main workspace gets no user-facing name. To the user it is
  the space's agent. In the code and the harness it is the "lead".
- B15. The deploy mediator becomes the "merge queue lead" everywhere in the
  harness and the code.
- B16. The production mediator becomes the repository's lead, named
  "<repository> lead" everywhere. It supersedes today's main workspace, and
  the two behaviors are consolidated.
- B17. A lead is told of its own children's events, and of a member that is
  not its child only when it subscribed to that member.
- B18. The children of a space's lead and the members of the space are
  distinct, in the code, the model and the drawing. For a parent workspace
  they are the same set, which is what makes a parent special.
- B19. A lead's children are drawn as children of the space.
- B21. Selecting a member of the selected space does not change the number
  keys. Narrowing the keys to a member that is itself a space takes a
  shift-click on it while its parent space is the one narrowed to.
- B22. One-shots get a special per-repository space of their own, set apart
  by a grey border around it as the merge queue's design is. Today it is an
  ordinary subsection.
- B20. A subsection's lead starts at the first prompt to it, never when the
  subsection is made.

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

## 2. The model

### 2.1 One tree of workspaces

- **Settled.** Repositories, subsections, parent workspaces and the merge
  queue are to be one consolidated abstraction, in the code and in what the
  user sees: a foldable space with a main agent.
- **Settled.** A parent workspace is a space that is itself a workspace: it is
  its own lead, and selecting it shows its feed.
- **Settled.** A repository and a subsection are workspace managers. Each has
  a lead the user talks to through the composer as usual.
- **Settled.** The merge queue is a per-repository space, the analogue of a
  subsection, with its own decoration.
- **Proposed.** Every node of the sidebar's tree is a workspace, and two
  attributes carry every difference between kinds:
  - role: a manager directs and lands nothing; a worker has a branch and
    lands work;
  - view: repository, subsection, merge queue, or the plain feed.
- **Proposed.** With that, there is one relationship (parent and child), one
  fold (the children fold), and selection, folding and key confinement are
  each written once, for "a workspace with children".

### 2.2 Leads

- **Settled.** The lead of a repository or subsection is hidden: it has no
  row and no name of its own, and is an implementation detail. `SPC p p`
  lists "Doom", marked as a repository, never `main (doom)`.
- **Settled.** Selecting a repository or subsection shows a dedicated view of
  it, not its lead's feed. Each kind has its own view.
- **Settled.** The leads share one consolidated prescription (one "main
  workspace" metaprompt), and differ only in their views.
  - **Proposed caveat.** The deploy mediator's brief holds duties of its own
    (judging a deploy's records, approving or holding the queue), so the
    prescription is one shared lead brief with a short section per kind.
- **Settled direction.** The merge queue's lead is the deploy mediator, and
  the "main agent" is one representation in the code.
- **Proposed.** One record ties a space to its lead: the space's kind, the
  space, and the lead workspace.
  - A space has at most one lead, and a workspace leads at most one space,
    both enforced by the database.
  - "Is a lead" is read from that record alone. It replaces the main checkout
    test and the two mediator tables.
  - The daemon creates a lead when it is first needed, briefs it, and
    replaces it when it is gone. A subsection nobody has prompted has no
    session.
  - Agents address a lead by its space's name.
- **Proposed.** A manager view carries a conversation pane beside its
  dedicated panel, because the composer's replies need somewhere to appear.
- **Proposed.** The members panel of a view is where orchestration lives: each
  member's status, short summary, last turn's activity and open pull
  requests; one prompt sent to every member (`workspace gather`); a new
  workspace filed into the space; backlog, close and priority for all members.

### 2.3 What the two mediators share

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

## 3. Interaction

### 3.1 Clicks

- **Proposed (the owner's second version).** A click on an unselected space
  selects it and shows its view. A click on the selected space toggles its
  fold. Folded or unfolded, a selected space shows its view.
  - Known cost: two quick clicks on an unselected space select and then fold
    it, which closes its members' pages.
  - Alternative: the mark folds and the rest of the header selects, as parent
    workspaces already work.
  - The owner's first version (a double click folds, a single click opens the
    view) collides with the double click that renames a subsection.
- **Settled.** A click outside the sidebar deselects the space.
  - **Open.** What deselecting means, since the space's view is itself outside
    the sidebar. Proposed: the view stays, a click in it keeps the selection,
    and `Escape` or a click on empty sidebar space returns to the workspace
    shown before.

### 3.2 Keys

- **Settled.** When a space is selected and unfolded, `M-<number>` is confined
  to its members, whatever the space's kind.
- **Proposed.** The rule is "`M-1` to `M-9` address the members of the
  selected space, and the global bar when none is selected". The daemon owns
  the selection and keeps numbering, and the Emacs tab bar draws only those
  members, so the bar, the sidebar's numbers and the keys still agree.
- **Proposed.** The keys move down the tree (`M-3` on a subsection selects
  it), one new key moves up, and a leaf workspace keeps its space's numbering
  so `M-n` flips between siblings.
- **Open.** Whether a folded selected space still answers `M-n`.

## 4. One workspace row, and one section at a time

- **Settled.** A workspace is drawn one way everywhere in the sidebar: as the
  Open section draws it today. The merge queue, Recently Merged and the
  Backlog differ only in the decoration around their lists, in the code and
  everywhere else.
- **Settled.** The standard row changes to make room for what the queue shows:
  the purple text naming the merging workspace's step, and the re-enter
  control of a merge that left the queue.
- **Settled.** Only one of Open, Recently Merged and Backlog is shown at a
  time. A click on the label switches between them and no longer folds.
- **Settled.** The merge queue lists its workspaces inside its repository the
  way the rest of the Open section lists rows, with a look similar to today's.
- **Proposed.** The merge queue's lines become `frontend.v1.RosterRow` rows
  like every other list's, and the per-list wrappers shrink to what truly
  differs between lists.
- **Proposed.** While Recently Merged or Backlog is shown, the Open label
  shows when an open workspace needs the user, and the sidebar returns to Open
  when focus leaves the page.
- **Proposed.** `M-n` keeps addressing open workspaces whichever of the three
  is shown.
- Mock options for the queue on the standard row are drawn in
  `docs/mocks/sidebar-overhaul/merge-queue-options.html`, on the branch
  `merge-queue-row-mocks`, awaiting the owner's pick.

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

1. Whether "space" and "lead" replace "container" and "main workspace".
2. While a workspace merges, whether its row moves into the queue (leaving
   its subsection and parent) or is listed in both places. The roster forbids
   two rows for one workspace today. Proposed: the queue lists rows by
   reference, with the same drawing and tab number.
3. Which space the production mediator leads. A queue can have one lead, and
   there are two mediators.
4. Whether a subsection's lead is told when a member lands or asks, or acts
   only when prompted. A child's landing notifies its parent today, which
   would wake a lead on every landing. Proposed: opt-in, by subscription.
5. Where a subsection's lead runs. The natural directory is the repository's
   main checkout, shared with the repository's lead, and the daemon's
   workspace identity carries a directory. Not yet checked.
6. What deselecting does (3.1), and whether confined keys survive a click
   into a feed (3.2).
7. Whether the two-quick-clicks fold (3.1) is acceptable.
8. How far down each consolidation reaches. The owner's ruling is that a
   consolidation is never only visual: each abstraction (the workspace, the
   space, the lead) has ONE model at every layer, so this is a code
   consolidation and refactor as well. The layers are the drawing and its
   gestures, the webapp's code, the wire contract, the agent API, the daemon's
   model and its storage. To be audited next, per abstraction: where one model
   already holds, and where it splits today.

## 7. Sequencing (deferred)

The owner's ruling: nothing is sequenced until every open question (section
6) is answered. The stages below are a first draft only, to be redone then.

### Stage 0: decisions and designs

- Rule on the open questions (section 6).
- Pick the merge queue's form from the mocks (A7), which fixes the standard
  row (A3).
- Design the repository view and the subsection view (B10), and the merge
  queue's view, as mocks.

### Stage 1: one model underneath, nothing visible changes

- The daemon's space model (B1): one way to store membership and the fold
  for every kind, and the tree built on it.
- The space-to-main-agent record (B2, B6), with the main workspace and both
  mediators moved onto it.
- In parallel, the standard row (A1, A2): the drawer's per-list differences
  removed, and the row given its queue slots (A3).

### Stage 2: one space on the wire and in the webapp

- One space message and one space drawing and fold in the webapp, replacing
  the per-kind ones. Still nothing visible changes.
- One space API for agents and clicks.

### Stage 3: the merge queue as a space of rows

- The queue's lines become standard rows, and the queue becomes a space in
  its repository (A4, A5), led by the deploy mediator (B5).
- Needs stages 1 and 2, so the queue is built once, on the final space model.

### Stage 4: one section at a time

- The Open, Recently Merged and Backlog switch (A6).
- Needs only the standard row from stage 1, so it may move earlier.

### Stage 5: selecting a space

- The selection, owned by the daemon; the click rule (B8); deselecting (B11).
- The views (B9, B10), with the composer reaching the space's main workspace
  (B4).

### Stage 6: hidden main workspaces

- The main workspace and the mediators lose their rows and names (B3).
- Subsections gain main workspaces.
- The one prescription (B7).
- Needs stage 5: a hidden workspace is reachable only through its space's view.

### Stage 7: confined keys

- `M-<number>` and the Emacs tab bar follow the selected space (B12).
- Needs stage 5.
