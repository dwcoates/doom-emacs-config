# Narrowed number keys (stage 8 of the sidebar spaces plan)

`M-<number>` reaches only the first nine numbered tabs. Stage 8 narrows the
keys to a selected space, numbering its members from 1, so every member of
it is reachable (`docs/PLAN-sidebar-spaces-and-leads.md`: B11, B12, B13, B21,
B24, B31, B36, A18). Designed autonomously; the contract's shape is the
coordinator's call, delegated to this workspace.

## Core design principles

- THE NARROWING IS A FUNCTION OF THE SELECTION, one rule for every way the
  selection moves (coordinator ruling, 2026-12-05, on this workspace's
  recommendation; the owner may overrule):
  - a selection inside the narrowed space keeps the narrowing (B21);
  - any other selection narrows the keys to the selected workspace, which
    numbers its members while it is an unfolded space with members (B12,
    B13) and lifts the narrowing otherwise;
  - a shift-click narrows to the clicked space whatever the narrowing is
    (B21);
  - a click outside the sidebar changes no selection, so it changes nothing
    (B11).
  - Does not claim: that folding the narrowed space forgets it. A folded
    narrowed space narrows nothing while folded, and narrows again when it
    unfolds while the selection is still inside it.

## Assumptions

- ASSUMPTION: a page and Emacs never read the roster of a daemon of another
  build than their own for longer than a handover, and Emacs never at all
  (`deploy.Deployer.ElispVerdict`, entry 9 of
  `2026-12-05-space-on-the-wire.md`). So the new tab arm needs no fallback,
  and a page's `narrow_keys` sent to an incumbent is ignored as an unknown
  field, selecting plainly.

## Iteration sequence

Autonomous default: the roster's numbering (`frontend.v1.RosterOpenRowTab`),
then the select path's ask (`agentrepl.v1.NarrowKeysToSelection` on the three
messages a click travels through), then the sweep.

## Landed changes

### 1. An unnumbered tab

- WHAT: `frontend.v1.RosterOpenRowTab` gains `unnumbered`: a drawn row
  outside the narrowed space. Its tab stays on the tab bar (B24) and carries
  no number, in the bar or the sidebar. `numbered` counts from 1 at the
  narrowed space's first member while the keys are narrowed, at every depth
  beneath it, in drawn order (B31); folded rows inside it stay `folded`.
- WHY: the daemon numbers every tab, so the narrowing is a numbering the
  daemon states; Emacs's `M-<number>` and the sidebar's painted numbers
  already read `numbered`, so neither derives the narrowing.
- Rejected: a roster field naming the narrowed space for clients to number
  from. It would put the numbering in two clients and let them disagree.
- Consequence: the build before spaces' projection
  (`resolve/sidebar/legacy_sections.go`) numbers `unnumbered` rows in its own
  walk, as it numbers every drawn row.

### 2. The shift-click's ask

- WHAT: `agentrepl.v1.NarrowKeysToSelection`, an empty message in its own
  file, on `SelectInEditorRequest.narrow_keys` (the page's click),
  `DaemonWorkspaceSelectRequested.narrow_keys` (the daemon's relay to Emacs)
  and `SelectWorkspaceRequest.narrow_keys` (Emacs's switch).
- WHY: B21's shift-click is the one ask the selection's rule cannot infer.
  The click travels page, daemon, Emacs, daemon, so the ask rides each hop as
  the same type, and the daemon decides the narrowing in the select's own
  write.

### 3. Where the narrowing is held (implementation consequence)

- The store holds the narrowed space beside the sidebar's view
  (`sidebar_view`, a nullable workspace id, an additive column the build
  before it ignores), written in the select's own transaction, so a handover
  of any length carries it and the roster numbers from the decision that
  made the workspace current.
- The rule's inputs (is the selection inside the narrowed space) are the
  Open tree's, so the rule is one pure function of the sidebar package over
  the tree the resolver holds, called by the select verb under the selection
  lock.
- The roster applies a stored narrowing only while the selection is inside
  that space and the space is unfolded with members, so a narrowing an
  incumbent left stale by selecting elsewhere narrows nothing.

### 4. Sweep

- Nothing obviated: every existing arm and field is still read.
