# The space on the wire (stage 2 of the sidebar spaces plan)

The sidebar drew three things that hold workspaces and fold (a repository
section, a subsection, a parent workspace's children) with three wire
messages, two fold requests and two webapp fold modules. Stage 1 stored them
as one tree: every space is its lead's workspace row and its members are the
lead's children (`docs/PLAN-sidebar-spaces-and-leads.md`, rulings B1, B3,
B13, B18, B19, B32). This change carries that one tree on the wire, so a
space is drawn, folded and selected one way whatever its kind. The contract's
shape was delegated by the owner to the coordinator (`container-sidebar-overhaul`),
who delegated it to this workspace; it was designed autonomously.

## Assumptions

- ASSUMPTION: the only frontends of the Open tree are the daemon's own
  readers (the resolver, `rosterwalk`, the roster mirror), the webapp's
  sidebar and Emacs's roster reader and tab bar. Verified by grep over
  `daemon`, `webapp/src`, `lisp` and `testservice` for every retired message.
- ASSUMPTION: Emacs sends no repository, subsection or children fold. Verified:
  `lisp/wire-verbs.el` encodes only the backlog, open and recently merged arms.
- ASSUMPTION: no client calls `agentrepl.v1.FoldRepository` (its own file said
  so). Verified by grep.

## Iteration sequence

Autonomous default: the Open tree's message (`frontend.v1.RosterOpenRow` and
the view holding it), then the fold request, then the obviated-declaration
sweep.

## Landed changes

### 1. A space is its lead's row

- WHAT: `frontend.v1.RosterRepositoryView.sections` is retired for `spaces`,
  one `frontend.v1.RosterOpenRow` per repository (the repository's lead). Every
  `frontend.v1.RosterOpenRow` gains an optional `space`, the header
  decoration: the space's name and its kind (repository, subsection,
  one-shots, merge queue). A row with `space` set is drawn as that space's
  header in place of the standard row. Removed: `RosterRepoSection` and its
  fold arms, `RosterRepoEntry`, `RosterSubsection` and its fold and kind arms,
  `RosterOpenRows`, `RosterOpenHeader`.
- WHY: B3 and B14 (a lead is drawn as its space, under the space's name), B18
  and B19 (a space draws one set of rows, its lead's children, with one
  indentation rule), and S1/S2 (one model at every layer).
- The repository arm carries what the repository section's header carried:
  the repository key (the join key drags, the new-workspace control and the
  merge queue groups hand back) and the divergence hover. The subsection and
  one-shots arms carry the `RosterSubsectionKey` that
  `agentrepl.v1.ArrangeSidebar` echoes back as `SubsectionRef` (stage 3 replaces
  that verb; until then the key is the lead's id, as stage 1 stores it).
- Indentation is the decoration's to choose, and the contract states the one
  rule: a child stands one step in from its parent along a guide, except a
  repository's members, which stand at the left edge (section 4 of the plan).
- B26: the daemon orders a space's members, the ones its lead created first.
  The order is the wire's; no field marks them.
- Consequences:
  - The header is the lead's whole `RosterRow`, so `RosterRow.current` says
    whether the space is selected (B8, B9); no new selection field exists.
  - `RosterOpenCount` no longer has a per-header use; it stays only as the Open
    heading's count, which now excludes untabbed headers.
  - The repository lead must be open for its repository to be drawn. Stage 1
    makes a repository's lead unclosable; a closed one is an invariant
    violation the resolver fails on.

### 2. The fold cover rule across the tree

- WHAT: a row's children fold covers every row beneath it, except a
  subsection's header (subsection, one-shots and merge queue kinds), which is
  always drawn and whose rows answer only to its own fold and the folds below
  it.
- WHY: this is exactly today's "nearest container" rule restated over one
  tree, so no fold changes behavior with the reshape.

### 3. A lead's tab is one daemon predicate

- WHAT: `frontend.v1.RosterOpenRowTab` gains `untabbed`: a header whose lead
  takes no tab.
- WHY: the approved mock draws no number on a header. Whether a lead takes a
  tab (and so whether the repository's main workspace leaves the Emacs tab
  bar) is put to the owner by the coordinator; the daemon answers it in one
  predicate, and a header whose lead takes a tab carries `numbered` or
  `folded` and draws its number, so the other ruling changes no contract.

### 4. One fold, never refused

- WHAT: `frontend.v1.RosterOpenRowChildrenFold` is the space's fold for every
  kind. `RosterOpenRowChildrenExpanded.collapse` (`collapsible`,
  `holds_current`) is retired: no collapse is refused, and one that covers the
  selection selects the space's lead as it folds.
- WHY: B8 makes the fold gesture a click on the selected space, whose lead is
  then the selection, so the gesture can never fold the selection away; the
  children fold already took a collapse over a current child by selecting the
  parent, and the one semantics is that one.
- Consequence: a repository or subsection collapse over the current workspace
  no longer lands on the workspace selected before, nor is it refused; it
  selects the space's lead.

### 5. One fold request, naming the lead

- WHAT: `agentrepl.v1.SidebarViewFoldSection`'s `repository` and `subsection`
  arms are retired, and its `workspace` arm (field 12) is renamed `space`, the
  lead's `workspace.v1.WorkspaceRef`. `UpdateSidebarViewError` keeps only
  `unknown_workspace`. `agentrepl.v1.FoldRepository` and its endpoint file are
  removed.
- WHY: 2b.3 of the plan, and S2. Field 12 keeps its number, so the binary wire
  of a children fold is unchanged.

### 6. Sweep

- `agentrepl/v1/subsection.proto` is still imported by
  `endpoint_arrange_sidebar.proto` (stage 3's), so it stays.
- `RosterRepoKey`, `RosterRepoDivergence`, `RosterSubsectionKey`,
  `RosterFoldHides`, `RosterOpenCount` and `RosterLabel` are each still named
  by a surviving field.
- `RosterRepoMergeQueue` and the Merge Queue section stay for stage 6.

### 7. What the daemon draws as a space (implementation consequences)

- The repository's lead is drawn as its header whatever its own backlogged or
  closed state, and is in no other list (`resolve/sidebar/taborder.go`,
  `leadAlwaysListed`), because the live store holds a backlogged repository
  lead (`main (vivian)`). What backlogging or closing a lead should mean is
  put to the owner by the coordinator; the enforcement, if any, belongs to
  stage 1's tree or stage 4. A subsection's lead is not covered by the rule:
  closing it is how its subsection ends (`wsm.closeLead`).
- The merge queue's lead (today the deploy mediator) is drawn as a
  `merge_queue` header at the bottom of its repository, holding its open
  children, and only while it holds one (coordinator-approved). It is found
  wherever its record files it, a subsection included: the live store files
  the deploy mediator in a subsection named "Deploy mediators".
- The leads of the subsections and the one-shots are read apart from the
  listing (`wsm.Arrangement.SpaceLeads`) and joined into the roster's
  workspaces only (`wsm.Arrangement.RosterWorkspaces`), so every reader of the
  plain listing (registration's walk, placement notes, the agents'
  arrangement read) sees exactly what it saw before.
- A lead that takes no tab is no visible workspace: its visibility input is
  not open, so it holds its page and its shim only while it is the
  selection, and the mediators keep their standing holds. Consequence
  surfaced to the coordinator: the daemon's integration fixtures register a
  repository's main checkout as their test workspace, which is now a lead.
- A fold over the selection selects the space's lead under the selection
  lock (`workspace.recordFold`); the land-off-to-the-workspace-selected-before
  path (`landOffFold`) and the `holds_current` refusal are gone.
- Test fixtures complete the leads the store always holds through one helper,
  `wsm/wsmtest.SpaceLeads`, pinned by
  `reposcans/daemonrules/internal_wsm_wsmtest_rules_test.go`.
