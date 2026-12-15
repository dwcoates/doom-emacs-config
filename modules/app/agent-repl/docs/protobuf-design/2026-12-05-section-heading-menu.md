# The section heading's menu (stage 9 of the sidebar spaces plan)

Open, Recently Merged and Backlog become mutually exclusive under one
heading whose menu picks the one shown (`docs/PLAN-sidebar-spaces-and-leads.md`:
A6, A14, A17, B24, B25; section 4, "Section heading"). Designed autonomously.

## Assumptions

- ASSUMPTION: the heading's text is each section's header as drawn today
  (the Open label with its count, the Recently Merged and Backlog headers),
  so the menu carries no title of its own. Verified against section 4's
  "Section heading" text.
- ASSUMPTION: a number key on a backlogged or merged row does what a click on
  it does, by the same select path (B25 says the keys "select" the rows).

## Landed changes

### 1. The menu and the shown section

- WHAT: `frontend.v1.WorkspaceRoster.section_menu` (`RosterSectionMenu`):
  the shown section (`RosterShownSection`, a oneof of open, recently merged,
  backlog) and the three options, each with its label, its section token and
  the check mark on the one shown. `agentrepl.v1.UpdateSidebarView` gains
  `show_section` (`SidebarViewShowSection`), echoing the option's token.
- WHY: A6 draws the menu as the app switcher's (`RosterAppSwitcher`), so the
  shape mirrors it; the shown section is daemon-held so every page draws the
  same one and Emacs's number keys know which rows they select (B25), and
  nothing returns the rail to Open on its own (A14).
- Rejected: a title on the menu. It would duplicate each section's header,
  which lives on its own stream (Recently Merged is pushed apart from the
  workspaces), and go stale between pushes.
- Consequence: the three sections' fold arms and heights stay served for the
  builds before this one, and this build's webapp asks neither for these
  three sections (the heading does not fold, A6).

### 2. Numbers on the shown section's rows

- WHAT: `RosterBacklogRow.key_number` and `RosterMergedRow.key_number`, set
  from 1 in each list's order while that section is shown; while either is
  shown every drawn open row is `unnumbered` (`RosterOpenRowTab`), so the
  tab bar keeps every tab (B24) and `M-<number>` reaches the shown rows only.
- WHY: B25. The daemon numbers, as it numbers every tab, so the sidebar and
  Emacs read one numbering.

### 3. Where the shown section is held (implementation consequence)

- `sidebar_view.shown_section`, an additive column defaulting to Open,
  written by `show_section`.
- Amended 2026-12-15: the shown section follows the selection. The resolver
  (`followshown.go`) moves it to the selected workspace's section on every new
  selection and every standing change of that workspace, and a hand pick
  (`show_section`) is browsed until the next such move. The stored value is
  the pick, and the roster draws the resolver's settled section. This
  supersedes A14's "nothing returns the rail to Open on its own".

### 4. Sweep

- Nothing obviated in this landing; the band sections' fold and height arms
  are retired once no build before this one can be an incumbent.

### 5. The merged numbers' targets

- WHAT: `RosterMergedSection.key_targets`, the merged workspaces numbered 1
  to 9 while Recently Merged is shown, and `RosterMergedRow.key_number` is
  each row's place in the section's canonical order (newest merge first,
  every repository).
- WHY: merged rows are paged (`ListMergedWorkspaces`) and never ride the
  push, so the editor has no rows to number; the push states its targets.
  The canonical order keeps one numbering whatever order or repository
  filter a page draws its rows under.
- Accepted cost: a page drawing merged rows by creation, or filtered to one
  repository, shows numbers out of sequence or with gaps, since the number
  is the row's place in the canonical order.
