# Tree-wrap width

The numbered MECE response trees agents write (the metaprompt's TLDR spec) are
wrapped for display in the webapp, at the width the bubble can draw. A
workspace may narrow that width to a column count, such as 40 for a phone
reading the workspace through claude.ai's remote control.

## Where trees are wrapped

- ONLY in the webapp: `webapp/src/metaprompt-tree.ts` (the wrap engine) and
  `webapp/src/bubble/body.ts` (the budget it wraps to).
- The daemon's feed resolver parses trees (`daemon/internal/prose`) and never
  wraps them. Its former wrapper (`treefmt`) was deleted.
- The tree-sitter grammar (`tree-sitter-tldr`) only parses.
- Trees reach the webapp unwrapped, one physical line per branch, and the wrap
  engine keeps connectors and continuation alignment correct at any budget.

## The setting

- Per workspace, kept by the daemon in `workspaces.tree_wrap_columns`
  (`daemon/internal/wsm/treewrap.go`, layout 225). Unset is the default and
  means the bubble's own measured width, exactly as before the setting existed.
- Range 20 to 200 columns (`wsm.MinTreeWrapColumns`, `wsm.MaxTreeWrapColumns`).
  A width outside it answers `invalid_columns` carrying the range.
- Set by `agentrepl.v1.UpdateTreeWrapColumns` (`set` or `clear`), which the
  topbar's selector and `agent-repld workspace set WS -tree-wrap auto|COLUMNS`
  both send.
- Published on `frontend.v1.TopbarView.tree_wrap` through the topbar's naming
  (`daemon/internal/resolve/topbar/treewrap.go`).

## How the width is honored

- The topbar draws the selector (`webapp/src/topbar/tree-wrap.ts`) and states
  the width to the page (`webapp/src/tree-wrap.ts`).
- Each bubble body wraps to the smaller of its measured room and the columns
  (`treeBudgetPx`), measuring a column as the rails' monospace face draws it
  (`columnsPx`), and re-wraps when the setting moves. A width wider than the
  bubble changes nothing.

## How the agent sees it

While a width is set, every prompt that carries a workspace note opens with the
`prompts/tree-wrap-width.md` note (`prompthandler.openWithTreeWrap`), read from
the standing setting and never owed, so it neither outlives the setting nor
misses a prompt. The metaprompt's TLDR spec tells the agent what to do with it.
