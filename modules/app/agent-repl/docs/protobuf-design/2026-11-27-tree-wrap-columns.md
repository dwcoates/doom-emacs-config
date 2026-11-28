# Tree-wrap columns

The owner remote-controls workspaces from a phone through claude.ai and wants
the numbered response trees drawn for the phone's narrow view. Autonomous
design, 2026-11-27.

## Findings (evidence tier: code read)

- The trees are wrapped in the WEBAPP only (`webapp/src/metaprompt-tree.ts`).
  The daemon's former wrapper (`treefmt`) was deleted; the daemon's feed
  resolver parses trees (`daemon/internal/prose`) and never wraps. The
  tree-sitter-tldr grammar only parses.
- The wrap budget is the bubble's pixel cap (`measureTreeWidth`, `body.ts`),
  never a column count. The metaprompt tells agents NOT to wrap lines.

## Assumptions (autonomous mode)

- Per workspace, not machine-wide: remote control is per workspace, so one
  workspace is read on a phone while another is read at the desk.
- A set width is a ceiling: effective room is min(bubble's measured room, set
  columns). Unset keeps today's behavior exactly.
- The webapp page serves one workspace, so the page-level setting is the
  topbar view's `tree_wrap`.
- Range 20..200 columns, validated by the daemon.

## Landed changes

- `agentrepl.v1.UpdateTreeWrapColumns` (new endpoint file, `service.proto`).
  `set` carries columns, `clear` returns to automatic. The outcome oneof
  follows the package convention, with `invalid_columns` carrying the range.
- `frontend.v1.TopbarView.tree_wrap` (field 19, `frontend.v1.TopbarTreeWrap`):
  the setting as an auto/columns oneof, the preset options, and a tooltip.
  Always set. Costs accepted: the topbar publishes a new element on every
  workspace.
- Agent visibility needs no wire change: the daemon appends a note to the
  prompts that carry a workspace note while a width is set.

## Rework: the topbar selector removed (owner ruling, 2026-11-27)

- `frontend.v1.TopbarView.tree_wrap` (field 19) and its messages
  (`TopbarTreeWrap`, `TopbarTreeWrapAuto`, `TopbarTreeWrapColumns`,
  `TopbarTreeWrapOption`, `TopbarTreeWrapTooltip`) are removed; field 19 and the
  name `tree_wrap` are reserved. The setting stays settable only through
  `agentrepl.v1.UpdateTreeWrapColumns`. The webapp therefore has no channel for
  the width, so its ceiling on the bubble's budget is removed with the selector.
