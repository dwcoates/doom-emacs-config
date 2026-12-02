# The vendor-wait hold's drawn arm moves into the daemon

The footer's expanded child and subscription rows flashed blue (waiting) and
red (thinking) during a turn, while the sidebar did not. The daemon decided the
vendor-wait hold (`render-colors.json#vendor_wait_grace`) and copied it onto the
roster's `submitting` and `awaiting_response` arms as `within_grace`, but each
client mapped that flag onto the thinking color itself, and
`frontend.v1.FeedChildMark`, which the child and subscription rows draw from,
carried no flag at all. The owner approved moving the decision into the daemon,
contract change included, so every surface draws the arm it is handed.

Mode: autonomous.

## Assumptions

- Objective: every surface that draws a workspace's status draws the same arm,
  doing no work of its own.
- Systems involved: the daemon (sidebar resolver, children tracker), the
  webapp (sidebar rows, status marks), Emacs (roster decode, tab marks).
- Non-additive change: the roster's two `within_grace` fields are retired, and
  the clients' mapping is removed.
- The footer strip's own `within_grace`
  (`frontend.v1.FooterSubStatusWorkingSubmitting.within_grace`,
  `frontend.v1.FooterSubStatusWorkingWaitingAwaitingResponse.within_grace`)
  stays: the strip labels the "waiting" step with it.

## Iteration sequence

One increment: the roster's wait arms and the child mark's arm comment.

## Landed changes

### `frontend.v1.RosterRowStatusSubmitting.within_grace` and `frontend.v1.RosterRowStatusAwaitingResponse.within_grace` are retired

- WHAT: both fields are removed, their tag 1 and name reserved, so both arms
  are empty again like every other roster status arm. The comments on
  `frontend.v1.RosterRow.status`'s `submitting`, `thinking` and
  `awaiting_response` arms, and on `frontend.v1.FeedChildMark.arm`, now state
  that the arm carried is the drawn arm with the hold applied.
- WHY: the flag asked each client to derive the drawn arm, which is the
  client-side derivation figma→idl forbids, and one consumer
  (`frontend.v1.FeedChildMark`) never received it.
- WHY NOT a drawn-arm field beside the arm: the row's status oneof would then
  carry two arms that could disagree, and every consumer would need to know
  which to read. The arm the daemon sets is the drawn arm, so there is one.
- CONSEQUENCES:
  - The daemon resolves the drawn arm in one function,
    `agent-repld.internal.resolve.sidebar.drawnArm()`
    (`daemon/internal/resolve/sidebar/status.go`), which every status output
    is built from: the row's status (`setStatus`) and the mark handed to the
    children tracker (`markOf` → `MarkSink` → `frontend.v1.FeedChildMark`).
    `TestOnlyDrawnArmProjectsTheFootersStep` pins `projectArm` to that one
    caller.
  - The hold's end needs no new timer: the footer's grace timer
    (`vendorWaitGraceElapsed`) already moves the footer status (its substatus
    key carries `+grace`), which tells the sidebar's status edge, which
    redraws the row and notes the mark move.
  - The roster's arm-change records, agent status reads and status-change
    sinks now see `thinking` during the hold, the same arm the user sees.
  - Emacs's `agent-repl-roster-row-drawn-status` and the webapp's
    `statusWithinGrace` and the `withinGrace` parameters of `rosterArmMark`
    and `rosterRowMark` are deleted. A wait arm arriving with `withinGrace` is
    an unknown field to the Emacs decoder and is refused.
  - The sidebar test harness's footer now holds no wait by default (a zero
    grace), so existing tests see the wait's own arm at once; tests of the hold
    drive the footer's clock by hand (`clocktest.Manual`).

## Obviated-declaration sweep

Nothing else became unreferenced: `vendorWaitGraceColor` (webapp) and
`ladder.WithinGrace` (daemon) still serve the footer strip and the drawn arm.
