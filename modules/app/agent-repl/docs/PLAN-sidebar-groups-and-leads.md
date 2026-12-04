# Plan: sidebar groups and their lead agents

Status: design in progress (started 2026-12-04). Nothing here is built. Each
point is marked **settled** (the owner stated it), **proposed** (put forward
and not yet ruled on) or **open** (a question still to answer).

"Group" and "lead" are working words, not yet ruled on (see "Open questions").
A group is what the sidebar calls a container today. A lead is the one agent
that belongs to a group.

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
  - How far the webapp's drawing differs between the lists is not yet audited.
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
  user sees: a foldable group with a main agent.
- **Settled.** A parent workspace is a group that is itself a workspace: it is
  its own lead, and selecting it shows its feed.
- **Settled.** A repository and a subsection are workspace managers. Each has
  a lead the user talks to through the composer as usual.
- **Settled.** The merge queue is a per-repository group, the analogue of a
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
- **Proposed.** One record ties a group to its lead: the group's kind, the
  group, and the lead workspace.
  - A group has at most one lead, and a workspace leads at most one group,
    both enforced by the database.
  - "Is a lead" is read from that record alone. It replaces the main checkout
    test and the two mediator tables.
  - The daemon creates a lead when it is first needed, briefs it, and
    replaces it when it is gone. A subsection nobody has prompted has no
    session.
  - Agents address a lead by its group's name.
- **Proposed.** A manager view carries a conversation pane beside its
  dedicated panel, because the composer's replies need somewhere to appear.
- **Proposed.** The members panel of a view is where orchestration lives: each
  member's status, short summary, last turn's activity and open pull
  requests; one prompt sent to every member (`workspace gather`); a new
  workspace filed into the group; backlog, close and priority for all members.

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

- **Proposed (the owner's second version).** A click on an unselected group
  selects it and shows its view. A click on the selected group toggles its
  fold. Folded or unfolded, a selected group shows its view.
  - Known cost: two quick clicks on an unselected group select and then fold
    it, which closes its members' pages.
  - Alternative: the mark folds and the rest of the header selects, as parent
    workspaces already work.
  - The owner's first version (a double click folds, a single click opens the
    view) collides with the double click that renames a subsection.
- **Settled.** A click outside the sidebar deselects the group.
  - **Open.** What deselecting means, since the group's view is itself outside
    the sidebar. Proposed: the view stays, a click in it keeps the selection,
    and `Escape` or a click on empty sidebar space returns to the workspace
    shown before.

### 3.2 Keys

- **Settled.** When a group is selected and unfolded, `M-<number>` is confined
  to its members, whatever the group's kind.
- **Proposed.** The rule is "`M-1` to `M-9` address the members of the
  selected group, and the global bar when none is selected". The daemon owns
  the selection and keeps numbering, and the Emacs tab bar draws only those
  members, so the bar, the sidebar's numbers and the keys still agree.
- **Proposed.** The keys move down the tree (`M-3` on a subsection selects
  it), one new key moves up, and a leaf workspace keeps its group's numbering
  so `M-n` flips between siblings.
- **Open.** Whether a folded selected group still answers `M-n`.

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

### 5.2 The group: one rule in the middle, split at both ends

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

1. Whether "group" and "lead" replace "container" and "main workspace".
2. While a workspace merges, whether its row moves into the queue (leaving
   its subsection and parent) or is listed in both places. The roster forbids
   two rows for one workspace today. Proposed: the queue lists rows by
   reference, with the same drawing and tab number.
3. Which group the production mediator leads. A queue can have one lead, and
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
   group, the lead) has ONE model at every layer, so this is a code
   consolidation and refactor as well. The layers are the drawing and its
   gestures, the webapp's code, the wire contract, the agent API, the daemon's
   model and its storage. To be audited next, per abstraction: where one model
   already holds, and where it splits today.
