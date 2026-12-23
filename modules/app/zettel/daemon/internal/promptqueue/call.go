package promptqueue

import (
	"context"
	"fmt"
	"slices"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// NO QUEUE LOCK IS EVER HELD ACROSS A CALL TO THE SHIM.
//
// The delivery lock (wsState.drain) serializes the decisions that deliver: a
// submission, a turn end, a lease change, a release, a bounce. Those decisions
// used to make their shim call -- StartTurn above all -- with the lock held, so
// the lock stood for as long as the shim took to answer. A shim that could not
// reach its store answered only when the store came back, and the lock stood
// for the whole outage: every other decision on the workspace waited behind
// it, and the stall watchdog recorded the wedge (TestDegradedDuringRealStoreOutage,
// 2026-10-02).
//
// So a decision now CLAIMS the call under the lock, RELEASES the lock, makes
// the call, RE-TAKES the lock and SETTLES the outcome (delivery.outside). The
// claim (wsState.call) is what keeps the queue's guarantees while the lock is
// free:
//
//   - ONE CALL AT A TIME per workspace. Every decision that would deliver, or
//     would start a bounce, finds the claim standing and DEFERS: it records
//     that the call's settle owes a re-decision (wsState.redrive) and returns.
//     A submission is parked as a hold rather than delivered beside the call.
//     Deliveries therefore leave in the order they were decided, as before.
//   - EXACTLY ONCE. The holds a call claims (shimCall.holds) are refused to
//     every step that would act on them while it stands -- a release, a drop,
//     an edit, a fold, a coalescence -- and no pop runs while it stands, so no
//     claimed hold can be delivered twice or retired under the call.
//   - NOTHING DEFERRED IS LOST. The delivery lock is released only through
//     delivery.unlock, which first runs every re-decision a call's settle
//     owes (redrive), so whichever entry point made the call is the one that
//     re-decides once it has settled its own outcome.

// shimCall is a call to the shim a decision made with the delivery lock
// released.
type shimCall struct {
	// what names the call for the record: "start_turn", "context_cut",
	// "session_act", "agent_prompt", "join", "revival", "rollback".
	what string
	// turn is the turn the call delivers, empty when it delivers none.
	turn ids.TurnID
	// opensTurn reports that the call opens turn as the session's turn: while
	// it stands, that turn is the one a new prompt waits behind.
	opensTurn bool
	// holds are the standing holds the call delivers or retires; nothing else
	// may act on them while it stands.
	holds []ids.TurnID
	// settled closes once the call has returned and its claim is cleared:
	// what a caller that must not run beside the call waits on. outside
	// makes it.
	settled chan struct{}
}

// delivery is a workspace's delivery lock, HELD. It is taken only by
// lockDelivery and released only by unlock, so every release runs the
// re-decisions the shim calls made under it deferred. A function that needs
// the lock held takes a *delivery, which is the proof that it is.
type delivery struct {
	q     *queue
	ws    ids.WorkspaceID
	state *wsState
	// after are the calls a decision taken under the lock sends once it is
	// released (afterUnlock), in the order they were registered.
	after []func()
}

// afterUnlock registers FN to run once the lock is released: a call a
// decision took under the lock, such as the interrupt a release registered,
// whose effect (the running turn's end) takes the lock again.
func (d *delivery) afterUnlock(fn func()) {
	d.after = append(d.after, fn)
}

// lockDelivery takes ws's delivery lock.
func (q *queue) lockDelivery(ws ids.WorkspaceID) *delivery {
	state := q.state(ws)
	state.drain.Lock()
	return &delivery{q: q, ws: ws, state: state}
}

// unlock runs every re-decision a settled call owes, then releases the lock.
// A re-decision can make a call of its own, which can owe another; each is
// run until none is owed.
//
// A "Send now" waiting on a blocker is taken again last (replaySentNow),
// because every blocker a waiting press names clears under this lock: the
// release goes the moment the decision that cleared it lets the lock go.
func (d *delivery) unlock() {
	for {
		for d.q.takeRedrive(d.state) {
			d.q.redrive(d)
		}
		d.q.replaySentNow(d)
		if !d.q.redriveOwed(d.state) {
			break
		}
	}
	d.state.drain.Unlock()
	after := d.after
	d.after = nil
	for _, fn := range after {
		fn()
	}
}

// outside makes CALL with the delivery lock released. The caller holds the
// lock (d), has taken every decision the call rests on, and settles the
// outcome once outside returns, with the lock held again.
//
// A SECOND CALL WHILE ONE STANDS IS A DEFECT: every decision that could make
// one defers while a call stands, so reaching here with one standing means a
// caller skipped that check. It fails hard rather than letting two calls race
// for the same holds.
func (d *delivery) outside(call shimCall, log dlog.Logger, fn func()) {
	q := d.q
	q.mu.Lock()
	if standing := d.state.call; standing != nil {
		q.mu.Unlock()
		log.Error(opCall, "a second shim call was made while one stands", dlog.Context{
			"call": call.what, "turn": string(call.turn), "standing_call": standing.what, "standing_turn": string(standing.turn),
			"invariant_violation": "one shim call at a time per workspace",
			"remediation":         "defer the decision to the standing call (deferToCall) before calling the shim",
		})
		panic(fmt.Sprintf("promptqueue: a %s call on %s while a %s call stands", call.what, d.ws, standing.what))
	}
	call.settled = make(chan struct{})
	d.state.call = &call
	q.mu.Unlock()
	log.Debug(opCall, "the delivery lock is released for the shim call", dlog.Context{
		"call": call.what, "turn": string(call.turn), "holds": len(call.holds),
	})
	d.state.drain.Unlock()
	defer func() {
		d.state.drain.Lock()
		q.mu.Lock()
		d.state.call = nil
		close(call.settled)
		q.mu.Unlock()
		log.Debug(opCall, "the shim call returned; its outcome is settled under the delivery lock", dlog.Context{
			"call": call.what, "turn": string(call.turn),
		})
	}()
	fn()
}

// lockDeliveryIdle takes ws's delivery lock with NO shim call standing, for a
// decision that makes a call of its own and cannot defer to a standing one (a
// rollback, which a person is waiting on). A call standing when the lock is
// taken is waited out, and the lock taken again, until none stands or ctx
// ends; a call is never made beside another (outside).
func (q *queue) lockDeliveryIdle(ctx context.Context, ws ids.WorkspaceID, log dlog.Logger, what string) (*delivery, error) {
	for {
		d := q.lockDelivery(ws)
		call, standing := q.standingCall(ws)
		if !standing {
			return d, nil
		}
		d.unlock()
		log.Info(opCall, "a shim call is in flight on the workspace; the decision waits for it to settle", dlog.Context{
			"waiting": what, "call": call.what, "call_turn": string(call.turn),
		})
		select {
		case <-call.settled:
		case <-ctx.Done():
			log.Info(opCall, "the decision stopped waiting for the shim call to settle", dlog.Context{
				"waiting": what, "call": call.what, "call_turn": string(call.turn), "cause": ctx.Err().Error(),
			})
			return nil, ctx.Err()
		}
	}
}

// standingCall answers the shim call standing on ws, if one does.
func (q *queue) standingCall(ws ids.WorkspaceID) (shimCall, bool) {
	q.mu.Lock()
	defer q.mu.Unlock()
	state, ok := q.states[ws]
	if !ok || state.call == nil {
		return shimCall{}, false
	}
	return *state.call, true
}

// claimedByCall reports whether the shim call standing on ws claims the hold
// TURN.
func (q *queue) claimedByCall(ws ids.WorkspaceID, turn ids.TurnID) bool {
	call, ok := q.standingCall(ws)
	return ok && slices.Contains(call.holds, turn)
}

// deferToCall reports whether a shim call stands on the workspace and, when
// one does, records that its settle owes a re-decision of WHAT. The caller
// holds the delivery lock and returns without deciding.
func (q *queue) deferToCall(d *delivery, log dlog.Logger, what string) bool {
	q.mu.Lock()
	call := d.state.call
	if call != nil {
		d.state.redrive = true
	}
	q.mu.Unlock()
	if call == nil {
		return false
	}
	log.Info(opCall, "a shim call is in flight on the workspace; the decision is taken again once it settles", dlog.Context{
		"deferred": what, "call": call.what, "call_turn": string(call.turn),
	})
	return true
}

// takeRedrive answers and clears whether a re-decision is owed and may run
// now. WHILE A CALL STANDS NONE MAY: the re-decision is owed to the call's
// settle, and an entry point that ran beside the call (and deferred to it)
// releases the lock with the call still standing. The entry point that made
// the call runs it, at its own unlock, once the call has settled.
func (q *queue) takeRedrive(state *wsState) bool {
	q.mu.Lock()
	defer q.mu.Unlock()
	if state.call != nil {
		return false
	}
	owed := state.redrive
	state.redrive = false
	return owed
}

// redriveOwed reports whether a re-decision is owed and may run now, without
// clearing it (takeRedrive takes it).
func (q *queue) redriveOwed(state *wsState) bool {
	q.mu.Lock()
	defer q.mu.Unlock()
	return state.call == nil && state.redrive
}

// takeAll answers and clears the ledger at LEDGER, under q.mu: what a call's
// settle owes is taken exactly once, by the one redrive that settles it.
func takeAll[T any](q *queue, ledger *[]T) []T {
	q.mu.Lock()
	defer q.mu.Unlock()
	taken := *ledger
	*ledger = nil
	return taken
}

// deferredJoin is a join a standing shim call deferred: SUB, judged to join
// RUNNING.
type deferredJoin struct {
	sub     Submission
	running ids.TurnID
	cause   joinCause
}

// redriveJoins takes again every join deferred behind the settled call. Each
// is judged against the turn it was to join as at its verdict: the join goes
// if that turn still runs and nothing else keeps it, and otherwise the prompt
// is recorded waiting with the reason (joinLocked). The caller holds the
// delivery lock.
func (q *queue) redriveJoins(ctx context.Context, d *delivery, log dlog.Logger) {
	for _, join := range takeAll(q, &d.state.deferredJoins) {
		log.Debug(opCall, "taking again a join deferred behind the shim call", dlog.Context{
			"turn": string(join.sub.Turn), "running_turn": string(join.running),
		})
		q.joinLocked(ctx, d, join.sub, join.running, join.cause, log)
	}
}

// holdBehindCall parks a submission that arrived while CALL stands. A call
// opening a turn is a running turn to the prompt, which is held and judged
// behind it as it would be behind any; any other call parks the prompt as a
// plain hold, which the call's settle delivers or judges (redrive). The
// caller holds the delivery lock.
func (q *queue) holdBehindCall(ctx context.Context, d *delivery, sub Submission, call shimCall, log dlog.Logger) (Disposition, error) {
	if call.turn == sub.Turn {
		q.logRepeatedStart(log, "submit", sub.Turn)
		return Disposition{Delivered: true}, nil
	}
	q.deferToCall(d, log, "submission")
	running := ids.TurnID("")
	if call.opensTurn && sub.Target == nil {
		running = call.turn
	}
	disposition, err := q.hold(ctx, sub, running, nil, log)
	if err != nil {
		return Disposition{}, err
	}
	if running == "" {
		q.mu.Lock()
		d.state.parked = append(d.state.parked, sub)
		q.mu.Unlock()
	}
	return disposition, nil
}

// redrive re-takes the decisions deferred while a shim call stood, in the
// order a turn end takes them: a registered bounce first, then the joins
// deferred behind the call, then the prompts parked behind it, then the next
// held prompt. The caller holds the delivery lock.
func (q *queue) redrive(d *delivery) {
	ctx := context.Background()
	parked := takeAll(q, &d.state.parked)
	log, err := q.logger(ctx, d.ws)
	if err != nil {
		// q.logger recorded the failure. The parked prompts are durable holds
		// and stay held; the next turn end or lease change delivers them.
		return
	}
	log.Debug(opCall, "re-deciding what was deferred while a shim call stood", dlog.Context{"parked": len(parked)})
	q.mu.Lock()
	releaseOwed := d.state.releaseOwed
	d.state.releaseOwed = false
	q.mu.Unlock()
	bounced := q.decideBounceLocked(d, log)
	// A deferred join is settled either way: under a bounce it is recorded
	// waiting for the new session (joinBlocked), so none is left standing.
	q.redriveJoins(ctx, d, log)
	if bounced {
		log.Info(opCall, "a bounce deferred behind the shim call was taken; what is held waits for it", nil)
		return
	}
	// THE SESSION CAME UP WHILE THE CALL STOOD (releaseReconnectHoldsLocked):
	// the release runs now, over whatever the call's outcome stamped. A bounce
	// taken above brings its own session up, and that edge releases instead.
	if releaseOwed {
		q.releaseReconnectHoldsLocked(ctx, d, log)
	}
	// THE SETTLE ENDS THE ARRIVAL WAITS ON THE CALL (arrival.go).
	q.driveArrivalsLocked(ctx, d, arrivalCallSettled, log)
	// A PROMPT ADDRESSED TO AN AGENT IS NOT THE SESSION'S TURN: it goes now
	// whatever the session is running, as it would have gone at submission.
	for _, sub := range parked {
		if sub.Target == nil {
			continue
		}
		held, err := q.standingHold(ctx, d.ws, sub.Turn)
		if err != nil {
			log.Info(opCall, "a prompt parked behind the shim call no longer stands; nothing to deliver", dlog.Context{
				"turn": string(sub.Turn), "cause": err.Error(),
			})
			continue
		}
		if _, err := q.deliverHeld(ctx, d, held, log); err != nil {
			log.Error(opCall, "a prompt parked behind the shim call was not delivered to its agent; it stays held", dlog.Context{
				"turn": string(sub.Turn), "cause": err.Error(),
			})
		}
	}
	if running, ok := q.runningTurn(d.ws); ok {
		// A TURN RUNS NOW (the call opened it, or the vendor did): the parked
		// prompts are held behind it, so they are judged against it exactly as
		// a prompt submitted behind it is.
		for _, sub := range parked {
			if sub.Target != nil {
				continue
			}
			held, err := q.standingHold(ctx, d.ws, sub.Turn)
			if err != nil || held.Classification != nil {
				continue
			}
			q.classifyHeld(ctx, sub, running, log)
		}
		log.Debug(opCall, "a turn runs; what is held waits for its end", dlog.Context{"turn_in_flight": string(running)})
		return
	}
	if _, err := q.popAndDeliver(ctx, d, log); err != nil {
		log.Error(opCall, "the hold deferred behind the shim call was not delivered", dlog.Context{"cause": err.Error()})
	}
}

// runningTurn answers the session's running turn: the watcher's turn in
// flight, else a context cut the queue recorded before the watcher learned of
// it.
func (q *queue) runningTurn(ws ids.WorkspaceID) (ids.TurnID, bool) {
	if watcher, ok := q.deps.Watcher(ws); ok {
		if running := watcher.TurnInFlight(); running != nil {
			return *running, true
		}
	}
	if cut, ok := q.runningCut(ws); ok {
		return cut.turn, true
	}
	return "", false
}

// unclaimed refuses, with ErrBeingDelivered, a hold a call in flight claims:
// the call may yet fail and return the hold to the tray, so the hold is
// neither held nor delivered while it stands.
func (q *queue) unclaimed(ws ids.WorkspaceID, held wsm.HeldPrompt, log dlog.Logger, op string) error {
	if !q.claimedByCall(ws, held.Turn) {
		return nil
	}
	log.Info(op, "the step is refused: the held prompt is being delivered to the shim", dlog.Context{"turn": string(held.Turn)})
	return ErrBeingDelivered
}
