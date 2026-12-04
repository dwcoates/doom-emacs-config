# Production checks: an auto row and an on-demand run

The topbar's production-checks chip only paused or resumed the automatic
checks. The owner asked for it to open a menu like the topbar's other chips,
with two rows: `auto`, which is exactly the old toggle (pause or resume), and
`run`, which starts a production-mediator run at once. A run is not limited to
one span between landings, and it proposes its dispatches to the user rather
than making them; its response lists one top-level tree entry per production
issue.

Design ran autonomously.

## Assumptions

- The run reads everything the log-site tally keeps: its window starts at the
  zero instant, which the tally answers as PARTIAL from its oldest kept row.
- Approval is a conversation fact the daemon cannot check, so the approved
  dispatch is not gated on a run record; the mediator's metaprompt restricts
  its use to children the user approved.
- `auto` off is the existing pause, unchanged. A pause still interrupts the
  mediator's running turn, which may be a run's; the workspace verbs offer no
  interrupt of one named turn.

## Iteration sequence

1. The topbar chip's menu (frontend.v1).
2. The new rpc RunProductionCheck (agentrepl.v1).
3. The approved-dispatch arm of UpdateProductionMediation (agentrepl.v1).

## Landed changes

### `frontend.v1.TopbarProductionChecks.menu`

- WHAT: a menu message with an auto row (its standing restated as an on/off
  arm, a label, a detail line) and a run row (a label, a detail line).
- WHY: figma→idl; each row is a drawn box, and the auto row's selected mark is
  resolved by the daemon rather than derived from the chip's disc standing.
- Consequences: the daemon's topbar resolver composes the rows' words
  (`daemon/internal/resolve/topbar/productionchecks.go`); the webapp chip opens
  a reveal instead of toggling on click.

### `agentrepl.v1.RunProductionCheck`

- WHAT: a request naming a repository; success names the mediator told;
  refusals `unknown_repository` and `checks_off`, the arm names the merge
  orchestrator already refuses with.
- WHY: a run is its own action, not an arm of the pause, since it changes no
  standing.
- Consequences: a run is offered while paused. It owes nothing durable; a
  daemon restart before the brief is delivered loses nothing the prompt
  queue does not already keep.

### `agentrepl.v1.UpdateProductionMediationRequest.dispatch_approved`

- WHAT: a summary and a `ProductionMediationDispatch`; success reuses the
  `dispatched` outcome.
- WHY: `dispatch` ends a told span (`no_check_owed` otherwise), so the
  children a run proposes had no way to be made.
- Consequences: the children are stored in `production_children` with
  `span_until` set to the dispatch instant, since no span made them; the
  minted names use that instant too. Never refused `paused`.

## Sweep

Nothing became obviated: every declaration the change touched is still
referenced.
