# Footer child rows in the agents panel's column table

The footer's ⇄ panel drew each open child as one loose line (glyph, name,
status word, summary). The owner asked for child rows to read like the agents
panel's subagent rows: the same column grid and styling, the same token,
duration and model columns filled with the child's own figures, a status
column of the same look right of the summary, and the summary in the
left-most column.

## Assumptions (autonomous design)

- Frontend presence: yes, `frontend.v1.FooterChildRow` in `footer.proto`, so
  figma→idl governs; every new element is its own message.
- Systems: the daemon (children tracker, topbar resolver, footer resolver)
  produces; the webapp's footer renders. No other system reads the row.
- Non-additive changes: none. Three fields are added.
- "The child's session's tokens" is the topbar's session total for the child
  (`topbar.sessionTotalTokens`: banked context across cuts plus the live
  context). The subagent row's figure is its vendor-reported running total,
  which is also a context measure, so the two columns mean the same kind of
  figure.
- "How long it has run" is ticked from the child's creation instant, the same
  instant the child's feed bubble ticks from (`children.bubbleLocked`).
  The panel lists only open children, so the clock always runs.

## Landed changes

### `FooterChildRow` gains tokens, runtime and model

- WHAT: `tokens` (optional `FooterChildRowTokens`), `runtime`
  (`FooterChildRowRuntime`, a start instant) and `model` (optional
  `FooterChildRowModel`). Each is its own element message, mirroring
  `FooterAgentRowTokens`, `FooterAgentRowRuntime` and `FooterAgentRowModel`
  rather than reusing them: two views drawing one kind of fact each get their
  own wrapper.
- WHY: the owner wants child rows laid out like subagent rows, with the
  child's own figures in the shared columns.
- Consequences:
  - `tokens` is optional so a child whose session has stated no context
    reading draws an empty cell instead of a fabricated `0`.
  - The figures originate in the topbar resolver, not in the children
    tracker, so the daemon needs a new path from the topbar to the tracker.
    The topbar states facts under its own lock and the tracker calls back
    into the topbar (`SetClosedChildren`), so that path must not run on the
    topbar's goroutine; it is delivered through a `latestwrite.Writer`.

## 2026-12-02: the status column is dropped

The owner asked for the status word's column to go, with the workspace
column carrying the status instead: the icon beside the name is the child's
sidebar status mark, and the name wears the sidebar's name color.

- `FooterChildRow.status` (tag 2, `FooterChildRowStatus` with `text` and
  `tone`) is retired, and tag 9 `mark` is the existing
  `frontend.v1.FeedChildMark` (arm plus the one-shot, merge-turn and
  paused-merge markers), so the footer draws through the one mark table the
  sidebar row and the feed bubble use.
- `mark` is unset exactly for a followed workspace that has merged or
  closed: no icon, and the name in the muted grey. The daemon states this
  with `footer.OpenChild.Settled`, so a missing mark on an open workspace
  stays a hard failure.
- The merge step's word and the cold gate's grey no longer reach the footer:
  the merge package no longer tells the children tracker the merge facts.
