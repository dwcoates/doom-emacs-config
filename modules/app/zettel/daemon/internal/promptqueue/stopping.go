package promptqueue

import (
	"context"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// A RUNNING TURN WHOSE KILL THE SHIM CONFIRMED IS STOPPING (2026-12-14,
// container-sidebar-overhaul: a prompt submitted three seconds after the user
// stopped a turn the vendor never answered was judged after_tool_call, sent to
// join the killed turn, ran as its own turn, and ended while the killed one
// still stood in flight). The workspace verbs tell the queue the moment the
// shim confirms a kill (OnTurnStopping), and from then until that turn closes:
//
//   - no prompt is classified against it: a submission, an edit's commit, or a
//     verdict still being reached is held for its end, unjudged (stoppingVerdict);
//   - no prompt is sent to join it (joinBlocked, joinArrivalLocked);
//   - it is never interrupted again (registerInterjection, sendInterrupt,
//     releaseByInterrupt).
//
// Its end delivers what is held, in order, as the next turn. The mark is
// cleared by the turn-close door (turnClosed), which every close of a turn
// passes, so it never outlives the turn it names. A mark set for a turn that
// had already closed (the terminal raced the kill's confirmation) names a turn
// that never runs again, so it holds nothing back; the next stop replaces it.

// opStopping is the operation a stopping turn's records are filed under.
const opStopping = "daemon.promptqueue.turn_stopping"

// stoppingReason is the verdict reason of a prompt held behind a stopping turn.
const stoppingReason = "the running turn is stopping; the prompt waits to run next"

// OnTurnStopping implements TurnStops: the shim confirmed the kill of TURN,
// so the queue no longer classifies a prompt against it, sends one to join
// it, or interrupts it.
func (q *queue) OnTurnStopping(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) {
	q.mu.Lock()
	state := q.stateLocked(ws)
	previous := state.stopping
	state.stopping = turn
	q.mu.Unlock()
	log, err := q.logger(ctx, ws)
	if err != nil {
		// q.logger recorded the workspace it could not resolve; the mark
		// stands either way, so nothing joins the stopping turn.
		return
	}
	fields := dlog.Context{"turn": string(turn)}
	if previous != "" && previous != turn {
		fields["replaced_stopping_turn"] = string(previous)
	}
	log.Info(opStopping, "the shim confirmed the kill; the running turn is stopping, and no prompt joins it, is judged against it, or interrupts it", fields)
}

// stoppingTurn answers the turn of WS whose kill the shim confirmed and which
// has not closed yet.
func (q *queue) stoppingTurn(ws ids.WorkspaceID) (ids.TurnID, bool) {
	q.mu.Lock()
	defer q.mu.Unlock()
	state, ok := q.states[ws]
	if !ok || state.stopping == "" {
		return "", false
	}
	return state.stopping, true
}

// isStopping reports whether RUNNING is WS's stopping turn.
func (q *queue) isStopping(ws ids.WorkspaceID, running ids.TurnID) bool {
	stopping, ok := q.stoppingTurn(ws)
	return ok && running != "" && stopping == running
}

// runningStopping answers the stopping turn when it is the turn in flight on
// WS: the one reading of "the running turn is stopping" every seam shares.
func (q *queue) runningStopping(ws ids.WorkspaceID) (ids.TurnID, bool) {
	running, ok := q.turnInFlight(ws)
	if !ok || !q.isStopping(ws, running) {
		return "", false
	}
	return running, true
}

// stoppingVerdict is the verdict a prompt earns while the running turn is
// stopping: it waits for that turn's end and is never classified.
func (q *queue) stoppingVerdict() wsm.Classification {
	return wsm.Classification{Arm: wsm.ArmHoldForTurnEnd, Reason: stoppingReason, At: q.deps.Now()}
}

// heldBehindStopping records, at INFO, a prompt held unjudged behind the
// stopping turn.
func heldBehindStopping(log dlog.Logger, held, stopping ids.TurnID) {
	log.Info(opHold, stoppingReason, dlog.Context{"turn": string(held), "stopping_turn": string(stopping)})
}

// retireStoppingIf clears WS's stopping mark when it names TURN, which has
// just closed. The turn-close door calls it on every close.
func (q *queue) retireStoppingIf(ws ids.WorkspaceID, turn ids.TurnID, log func() (dlog.Logger, bool)) {
	q.mu.Lock()
	state, ok := q.states[ws]
	if !ok || state.stopping == "" || state.stopping != turn {
		q.mu.Unlock()
		return
	}
	state.stopping = ""
	q.mu.Unlock()
	logger, ok := log()
	if !ok {
		return
	}
	logger.Info(opStopping, "the stopping turn closed; prompts are judged and joined again", dlog.Context{"stopping_turn": string(turn)})
}
