package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"io/fs"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/startslots"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// opBounce is the bounce registry's operation. Every decision the registry
// takes — registered, bounced now, forced, drained, finished — is recorded
// under it with the workspace and the reason.
const opBounce = "daemon.promptqueue.bounce"

// THE BOUNCE REGISTRY (owner design, 2026-09-23).
//
// A rollout that must replace what serves a workspace asks HERE, because this
// queue is what dispatches the workspace's turns: "the workspace is free" and
// "bounce it now" are decided under the SAME per-workspace delivery lock that
// every dispatch takes (wsState.drain), so a queued prompt cannot start a turn
// between the two. A decided bounce moves the workspace to DRAINING, where
// nothing is dispatched — a submission is held, a turn end pops nothing, a
// release is refused — until the bounce has finished and the queue delivers
// what it held to whatever now serves the workspace.
//
// A workspace with work in flight is REGISTERED instead, and the registry is
// checked on the daemon's own freeness edges: a turn's end (OnTurnEnded, which
// checks it BEFORE popping the next prompt), the last detached item's end
// (OnFree), and the shim's DEPARTURE (OnDeparted) -- a shim that dies with
// work recorded in flight produces neither of the first two, and its death is
// itself the end of all that work. Nothing polls and no goroutine waits per
// registered workspace.

// pendingBounce is one workspace's standing bounce.
//
// A BOUNCE IS UP TO TWO STAGES, AND A REQUEST OF ONE KIND NEVER REPLACES THE
// OTHER. A shim REPLACEMENT (a stale build, the restart verb, a log at its
// ceiling) swaps what serves the workspace here; a MOVE (a handover transfer,
// a layout restart's stand-down: `KeepDraining`) takes the workspace off this
// daemon. Two requests of the same kind coalesce and the newest wins, because
// a later deploy's action is the one that knows the build to bounce onto. Two
// requests of DIFFERENT kinds both run: the replacement first, then the move.
//
// Regression, 2026-09-27: a handover's transfer was registered behind a busy
// workspace and the restart verb then joined it; the newest action won, the
// restart ran on the outgoing daemon, the transfer's requester was told it had
// finished, and the daemon exited without ever pushing the transfer notice --
// the workspace's host stream died under Emacs with no end frame, and Emacs
// kept calling the dead daemon.
type pendingBounce struct {
	// replace is the shim-replacement stage, nil when none was asked. It runs
	// FIRST.
	replace *bounceStage
	// move is the stage that moves the workspace off this daemon, nil when
	// none was asked. It runs LAST, after any replacement, and a successful
	// `KeepDraining` move leaves the workspace drained.
	move *bounceStage
	// draining reports that the bounce was decided and is running (or, when
	// kept, has run): nothing is dispatched to the workspace.
	draining bool
	// kept reports that every stage has run and the last one's KeepDraining
	// holds the workspace drained for its new owner.
	kept bool
	// waitsOn is the watcher whose work the registered bounce waits on, so a
	// departure edge is matched to the shim it names: a late edge from a shim
	// already replaced must not be taken as the end of the new one's work.
	waitsOn Watcher
	// across are the shim replacements a DISPATCH-QUIET move is carrying to
	// the daemon it takes the workspace to: one it overtook (registered
	// behind work the move does not wait for), and every one that joined
	// while the move ran. They never run here; the move's seal hands them to
	// its caller (SealMove), and a move that fails before sealing leaves them
	// registered here again.
	across []*bounceStage
	// sealed reports that the running move has taken what it carries
	// (SealMove). From then on nothing asked of this daemon can reach the
	// next one, so a request is refused with bounce.ErrMovedAway.
	sealed bool
	// swallowed is every edge (a turn's end, the last detached item's end, the
	// awaited shim's departure, a lease change) that arrived while the bounce
	// was DRAINING, when an edge decides nothing. A replacement that is then
	// DEFERRED is re-judged at once only on an edge that can end what it was
	// deferred behind (rejudges), so an edge the run swallowed is not lost --
	// and a shim that says `live` while the watcher reads it free cannot spin
	// the bounce in a loop.
	swallowed edgeSet
	// drainEnded is closed the moment this bounce stops draining the
	// workspace -- it finished, it was given back unperformed, or its move
	// keeps the workspace drained for its new owner -- so work that must not
	// run on a shim being stood down (Exclusively) waits on it rather than on
	// a guess at how long a bounce takes. It is made each time the bounce
	// starts draining (startDrainingLocked) and closed once
	// (endDrainingLocked).
	drainEnded chan struct{}
	// restartSlot is the vendor-start slot a shim REPLACEMENT holds from the
	// moment it is admitted until its stage ends (startslots: a restart waits
	// in line to restart, not to start), nil while it holds none.
	restartSlot startslots.Release
	// inLineForSlot reports that the replacement waits in line for a restart
	// slot: it is decided, and runs once the pool hands it one.
	inLineForSlot bool
	// shimGone reports that the shim the replacement would stand down has
	// already departed: nothing serves the workspace, so there is no old shim
	// to keep serving while in line, and the replacement is taken at once.
	// Its resume's own vendor start still waits for a slot (startslots).
	shimGone bool
}

// startDrainingLocked marks the bounce DRAINING and arms the latch its end
// closes. The caller holds q.mu.
func (p *pendingBounce) startDrainingLocked() {
	p.draining = true
	p.drainEnded = make(chan struct{})
}

// endDrainingLocked releases every waiter on the bounce's drain. A kept
// bounce stays draining -- the workspace is its new owner's -- but its run is
// over, so its waiters are released too, and find it kept. The caller holds
// q.mu.
func (p *pendingBounce) endDrainingLocked(keep bool) {
	if !keep {
		p.draining = false
	}
	if p.drainEnded == nil {
		panic("promptqueue: a bounce ended a drain it never started")
	}
	close(p.drainEnded)
	p.drainEnded = nil
}

// quietMove reports whether the bounce's MOVE waits only for the delivery
// lock rather than for freeness: a handover transfer, which ends nothing.
func (p *pendingBounce) quietMove() bool {
	return p.move != nil && p.move.req.WaitFor == bounce.GateDispatchQuiet
}

// moveNeedsFreeness reports whether an unstarted move of this bounce waits for
// the workspace's work to end.
func (p *pendingBounce) moveNeedsFreeness() bool {
	return p.move != nil && !p.move.started && p.move.req.WaitFor == bounce.GateFreeness && !p.move.req.Force
}

// overtake hands an unstarted replacement across: the dispatch-quiet move
// runs now, without waiting for the freeness the replacement waits for, and
// the replacement runs on the daemon the move takes the workspace to. It
// reports whether there was one.
func (p *pendingBounce) overtake() bool {
	if p.replace == nil || p.replace.started {
		return false
	}
	p.across = append(p.across, p.replace)
	p.replace = nil
	return true
}

// bounceStage is one kind's request and every requester that joined it.
type bounceStage struct {
	req bounce.Request
	// dones are every requester's completion callbacks: a request that joins
	// a stage is told how that stage ended.
	dones []func(error)
	// started reports that the stage has been handed to the bounce's
	// goroutine; a request of its kind then joins it rather than replacing
	// its action.
	started bool
	// mustBeFree reports that this stage's run already found the session's
	// work cannot be carried to a fresh shim, so it waits for freeness though
	// its request carries work. A newer request asks again: its action knows
	// another build.
	mustBeFree bool
}

// startsOverWork reports whether the bounce may start while the workspace has
// work in flight without ending it: its one unstarted stage is a replacement
// that carries that work (bounce.Request.CarriesWork). A move behind it waits
// for a freeness of its own, so the two then wait together.
func (p *pendingBounce) startsOverWork() bool {
	s := p.replace
	return s != nil && !s.started && s.req.CarriesWork && !s.mustBeFree && p.move == nil
}

// isMove reports whether req moves the workspace off this daemon rather than
// replacing its shim.
func isMove(req bounce.Request) bool { return req.KeepDraining }

// slot answers the stage field req's kind lives in.
func (p *pendingBounce) slot(req bounce.Request) **bounceStage {
	if isMove(req) {
		return &p.move
	}
	return &p.replace
}

// stages answers the stages that stand, in the order they run.
func (p *pendingBounce) stages() []*bounceStage {
	var out []*bounceStage
	for _, s := range []*bounceStage{p.replace, p.move} {
		if s != nil {
			out = append(out, s)
		}
	}
	return out
}

// force reports whether any stage was asked to bounce over work in flight.
func (p *pendingBounce) force() bool {
	for _, s := range p.stages() {
		if s.req.Force {
			return true
		}
	}
	return false
}

// reason names every stage's reason, in run order, for the records.
func (p *pendingBounce) reason() string {
	var out string
	for _, s := range p.stages() {
		if out != "" {
			out += "+"
		}
		out += s.req.Reason
	}
	return out
}

// newStage answers a stage holding req and its requester.
func newStage(req bounce.Request) *bounceStage {
	stage := &bounceStage{req: req}
	if req.Done != nil {
		stage.dones = []func(error){req.Done}
	}
	return stage
}

// register adds a request to a bounce that has NOT started: a stage of its
// kind takes the newest action (a force upgrades it), a stage of the other
// kind is kept beside it. It reports whether a stage of the request's kind
// was already registered.
func (p *pendingBounce) register(req bounce.Request) bool {
	slot := p.slot(req)
	existing := *slot
	if existing == nil {
		*slot = newStage(req)
		return false
	}
	force := existing.req.Force || req.Force
	existing.req = req
	existing.req.Force = force
	existing.mustBeFree = false
	if req.Done != nil {
		existing.dones = append(existing.dones, req.Done)
	}
	return true
}

// joined is how a request joined a running bounce.
type joined int

// The ways a request joins a running bounce.
const (
	// joinedStage is a request that joined a stage of its own kind, or the
	// running stage when its kind has none.
	joinedStage joined = iota
	// queuedMove is a move the bounce had not got, queued behind the running
	// stage.
	queuedMove
	// handedAcross is a replacement joining a running dispatch-quiet move: it
	// is carried to the daemon the move takes the workspace to, and runs
	// there after the adoption. Ruling 2 (owner, 2026-09-27): it is never
	// folded into the move and never told the move's outcome.
	handedAcross
)

// joinRunning adds a request to a bounce that is RUNNING. A MOVE the bounce
// has not got is queued behind the running stage, so a transfer asked while a
// replacement runs is still made; a REPLACEMENT asked while a dispatch-quiet
// move runs is carried across with it; anything else joins a stage of its own
// kind (the newest action wins while that stage has not started), or the
// running stage when its kind has none.
func (p *pendingBounce) joinRunning(req bounce.Request) joined {
	slot := p.slot(req)
	switch {
	case *slot == nil && isMove(req):
		*slot = newStage(req)
		return queuedMove
	case !isMove(req) && p.quietMove() && p.move.started:
		p.across = append(p.across, newStage(req))
		return handedAcross
	case *slot == nil:
		if running := p.running(); running != nil && req.Done != nil {
			running.dones = append(running.dones, req.Done)
		}
		return joinedStage
	case !(*slot).started:
		p.register(req)
		return joinedStage
	default:
		if req.Done != nil {
			(*slot).dones = append((*slot).dones, req.Done)
		}
		return joinedStage
	}
}

// running answers the stage the bounce's goroutine is running, nil when none.
func (p *pendingBounce) running() *bounceStage {
	var last *bounceStage
	for _, s := range p.stages() {
		if s.started {
			last = s
		}
	}
	return last
}

// next marks and answers the next stage to run, nil when every stage ran.
func (p *pendingBounce) next() *bounceStage {
	for _, s := range p.stages() {
		if !s.started {
			s.started = true
			return s
		}
	}
	return nil
}

// ErrBounceMalformed refuses a request missing its reason or its action, or a
// replacement asking for the dispatch-quiet gate that only a move may take.
var ErrBounceMalformed = errors.New("promptqueue: a bounce request needs a reason and an action, and only a move may skip freeness")

// RequestBounce implements Queue.
func (q *queue) RequestBounce(ctx context.Context, ws ids.WorkspaceID, req bounce.Request) (bounce.Decision, error) {
	// ONLY A MOVE MAY ASK FOR THE DISPATCH-QUIET GATE. A replacement that
	// starts over work says that it carries it (bounce.Request.CarriesWork),
	// because its run may still find that it cannot.
	quietReplacement := req.WaitFor != bounce.GateFreeness && !isMove(req)
	if req.Reason == "" || req.Run == nil || quietReplacement {
		q.deps.Log.Global().Error(opBounce, "refused a malformed bounce request", dlog.Context{
			"workspace": string(ws), "reason": req.Reason, "has_action": req.Run != nil,
			"gate": req.WaitFor.String(), "move": isMove(req),
		})
		return bounce.Decision{}, fmt.Errorf("bounce %q: %w", ws, ErrBounceMalformed)
	}
	log, err := q.logger(ctx, ws)
	if err != nil {
		return bounce.Decision{}, err
	}
	log = log.With(dlog.Context{"reason": req.Reason, "force": req.Force, "gate": req.WaitFor.String()})

	// A requester told at once is told AFTER the delivery lock is released
	// (registered before the unlock, so it runs after it), exactly as a
	// finished bounce's requesters are: its callback may call back in.
	var tellNow func()
	defer func() {
		if tellNow != nil {
			tellNow()
		}
	}()
	d := q.lockDelivery(ws)
	defer d.unlock()
	state := d.state

	turn, detached, free := q.inFlight(ws)
	decision := bounce.Decision{TurnInFlight: turn, DetachedWork: detached}
	current, _ := q.deps.Watcher(ws)

	q.mu.Lock()
	existing := state.bounce
	switch {
	case existing != nil && existing.kept:
		// THE WORKSPACE IS NO LONGER THIS DAEMON'S: a move ran and keeps it
		// drained for its new owner, so nothing asked of it here can run.
		// Joining the finished bounce would leave the requester waiting on a
		// callback that was already made.
		q.mu.Unlock()
		decision.AlreadyPending = true
		log.Info(opBounce, "the workspace was moved off this daemon by the bounce that keeps it drained; the request is unregistered", nil)
		if req.Done != nil {
			tellNow = func() { req.Done(bounce.ErrUnregistered) }
		}
		return decision, nil
	case existing != nil && existing.sealed:
		// THE MOVE HAS SEALED WHAT IT CARRIES. Nothing asked of this daemon
		// from here can reach the daemon the workspace is moving to, and
		// running it here would act on a workspace this daemon is letting go
		// of: the caller asks the next daemon, which the transport names.
		q.mu.Unlock()
		log.Info(opBounce, "the workspace's move has sealed what it carries; the request is refused so it is asked of the daemon the workspace moves to", nil)
		return bounce.Decision{}, fmt.Errorf("bounce %q: %w", ws, bounce.ErrMovedAway)
	case existing != nil && existing.draining:
		how := existing.joinRunning(req)
		q.mu.Unlock()
		decision.AlreadyPending, decision.Now = true, true
		switch how {
		case queuedMove:
			log.Info(opBounce, "a bounce is already running for the workspace; the request's move runs after it", nil)
		case handedAcross:
			log.Info(opBounce, "a dispatch-quiet move is running for the workspace; the replacement is carried with it and runs on the daemon it moves to", nil)
		default:
			log.Info(opBounce, "a bounce is already running for the workspace; the request joins it", nil)
		}
		return decision, nil
	case existing != nil:
		// THE NEWEST REQUEST OF A KIND WINS and a force upgrades the pending
		// bounce: a later deploy's action is the one that knows the build to
		// bounce onto. A request of the OTHER kind is kept beside it.
		existing.register(req)
		existing.waitsOn = current
		decision.AlreadyPending = true
	default:
		existing = &pendingBounce{waitsOn: current}
		existing.register(req)
		state.bounce = existing
	}
	q.mu.Unlock()
	// A SHIM CALL IN FLIGHT IS WORK IN FLIGHT the bounce cannot be decided
	// past: the request stays registered, and the call's settle decides it
	// (decideBounceLocked), dispatch-quiet and forced alike.
	if q.deferToCall(d, log, "bounce") {
		return decision, nil
	}
	q.mu.Lock()
	force := existing.force()
	// A DISPATCH-QUIET MOVE IS DECIDED NOW, under the delivery lock this
	// function holds: no shim call is mid-flight (one standing deferred the
	// decision above), and none can start once the workspace drains. The work in flight runs on through the move, on the
	// shim the move detaches and never stops. A replacement registered behind
	// that work is not waited for: it is carried across and runs on the next
	// daemon at its freeness.
	quiet := !free && existing.quietMove()
	overtook := quiet && existing.overtake()
	carries := !free && !force && existing.startsOverWork()
	q.mu.Unlock()

	if quiet {
		decision.Now = true
		log.Info(opBounce, "a dispatch-quiet move: moving the workspace now; the work in flight runs on through the move", dlog.Context{
			"turn_in_flight": turn, "detached_work": detached, "overtook_replacement": overtook,
		})
		decision.Now = q.startBounceLocked(d, log)
		return decision, nil
	}
	if !free && !force && !carries {
		log.Info(opBounce, "the workspace has work in flight; registered the bounce for when it ends", dlog.Context{
			"turn_in_flight": turn, "detached_work": detached, "already_registered": decision.AlreadyPending,
		})
		return decision, nil
	}
	if q.heldBehindLeaseLocked(ctx, d, existing, log) {
		return decision, nil
	}
	decision.Now = true
	decision.Forced = !free && force
	switch {
	case decision.Forced:
		// A FORCED BOUNCE IS THE CALLER'S ORDER, not a fault: it is recorded
		// at INFO, naming the work it ends.
		log.Info(opBounce, "a FORCED bounce: bouncing now over the work in flight, which ends with it", dlog.Context{
			"turn_in_flight": turn, "detached_work": detached,
		})
	case carries:
		log.Info(opBounce, "bouncing now over the work in flight, which the fresh shim takes over", dlog.Context{
			"turn_in_flight": turn, "detached_work": detached,
		})
	default:
		log.Info(opBounce, "the workspace is free; bouncing it now", nil)
	}
	decision.Now = q.startBounceLocked(d, log)
	return decision, nil
}

// OnFree implements Queue: the watcher's freeness edge, told off its lock the
// moment the last turn or detached item ends. It is where a bounce registered
// on a busy workspace is taken.
func (q *queue) OnFree(ws ids.WorkspaceID) {
	ctx := context.Background()
	log, err := q.logger(ctx, ws)
	if err != nil {
		return
	}
	d := q.lockDelivery(ws)
	defer d.unlock()
	if !q.checkRegistryLocked(d, edgeWork, log) {
		log.Debug(opBounce, "the workspace fell free with no bounce to take", nil)
	}
}

// OnDeparted implements Queue: the watcher's departure edge. It is told
// INLINE from the watcher's Close, which can run under this very workspace's
// delivery lock (a held prompt's revival retires the dead session it
// replaces), so the decision runs on a goroutine of its own and Drain joins
// it.
func (q *queue) OnDeparted(ws ids.WorkspaceID, departed Watcher, departure sessionwatcher.Departure) {
	// THE ADD HAPPENS UNDER mu, AGAINST DRAIN'S FLAG, so it can never race
	// the join: a WaitGroup Add from zero concurrent with its Wait is a misuse,
	// and a decision started behind the join would read a closed state client.
	q.mu.Lock()
	if q.exiting {
		q.mu.Unlock()
		q.deps.Log.Global().Debug(opBounce, "the daemon is exiting; a shim departure at the exit decides nothing", dlog.Context{
			"workspace": string(ws), "ordered": departure.Ordered, "cause": string(departure.Cause),
		})
		return
	}
	q.departing.Add(1)
	q.mu.Unlock()
	inflight.ForWorkspace(string(ws)).Go(func() {
		defer q.departing.Done()
		q.decideDeparture(ws, departed, departure)
	})
}

// decideDeparture is the ONE decision a departure owes a registered bounce,
// taken under the workspace's delivery lock like every other bounce decision:
// whichever of it and a concurrent OnFree gets the lock first decides, and
// the other finds the workspace draining or the bounce gone.
func (q *queue) decideDeparture(ws ids.WorkspaceID, departed Watcher, departure sessionwatcher.Departure) {
	ctx := context.Background()
	fields := dlog.Context{"ordered": departure.Ordered, "cause": string(departure.Cause)}
	record, recordErr := q.deps.DB.Workspace(ctx, ws)
	log := q.deps.Log.Global().With(dlog.Context{"workspace": string(ws)})
	if recordErr == nil {
		log = q.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{"workspace": string(ws)})
	}

	d := q.lockDelivery(ws)
	state := d.state
	q.mu.Lock()
	pending := state.bounce
	q.mu.Unlock()
	// THE DEBT IS RECORDED UNDER THE DELIVERY LOCK, before anything below
	// brings a session up: the next session-up's release claims under the same
	// lock, so it finds the debt whichever revival or bounce serves it.
	q.oweRetry(ctx, ws, departed, departure, pending != nil, log)
	switch {
	case pending == nil:
		d.unlock()
		log.Debug(opBounce, "the shim departed with no bounce registered", fields)
		if !departure.Ordered {
			q.reviveAfterDeath(ws, state, record, recordErr, log)
		}
		return
	case pending.draining:
		q.mu.Lock()
		pending.swallowed.add(edgeWork)
		q.mu.Unlock()
		d.unlock()
		log.Debug(opBounce, "the shim departed inside the bounce that is replacing it", fields)
		return
	case pending.waitsOn != departed:
		// NOT THE SHIM THE BOUNCE WAITS ON. The workspace is served by
		// another shim now, so its OWN work is what the bounce waits on, and
		// the ordinary judgement decides.
		log.Debug(opBounce, "the departed shim is not the one the registered bounce waits on; judging the workspace's current shim", fields)
		q.checkRegistryLocked(d, edgeWork, log)
		d.unlock()
		return
	}
	fields["reason"] = pending.reason()

	// A NEWER SHIM MAY ALREADY SERVE THE WORKSPACE: a held prompt's revival
	// can bring one up between the death and this decision. The departed
	// shim's work is still over, but the workspace's work is now the newer
	// shim's, and a bounce taken here would stand down a shim that may be
	// mid-turn.
	current, served := q.deps.Watcher(ws)
	replaced := false
	if served && current != departed {
		_, currentDeparted := current.Departed()
		replaced = !currentDeparted
	}

	if pending.replace != nil && pending.replace.req.ReplacesShim {
		var unregister error
		switch {
		case replaced:
			// Every spawn runs the INSTALLED build, so the replacement the
			// bounce existed to make has already been made.
			fields["why"] = "a newer shim, spawned from the installed build, already serves the workspace"
			unregister = bounce.ErrUnregistered
		case departure.Ordered:
			fields["why"] = "this daemon ended the session itself; the next bring-up spawns the installed build"
			unregister = bounce.ErrUnregistered
		case errors.Is(recordErr, wsm.ErrNotFound):
			fields["why"] = "the workspace is no longer registered"
			unregister = bounce.ErrUnregistered
		case recordErr != nil:
			// NOTHING CAN BE DECIDED ABOUT A WORKSPACE THAT CANNOT BE READ, and
			// a bounce left registered here would wait on a shim that no longer
			// exists: it is failed, loudly, so its requester hears it.
			log.Error(opBounce, "the shim departed under a registered bounce and its workspace could not be read; the bounce is failed rather than left waiting",
				dlog.Merge(fields, dlog.Context{"cause": recordErr.Error()}))
			unregister = fmt.Errorf("bounce %q: read the workspace after its shim departed: %w", ws, recordErr)
		case record.Finished:
			fields["why"] = "the workspace is closed"
			unregister = bounce.ErrUnregistered
		}
		if unregister != nil {
			dones, moveStands := q.unregisterReplacementLocked(state)
			if errors.Is(unregister, bounce.ErrUnregistered) {
				log.Info(opBounce, "the shim departed under a registered bounce with nothing left to replace; unregistered it", fields)
			}
			if moveStands {
				// THE MOVE STILL RUNS: the replacement was dropped, but the
				// workspace still has to leave this daemon, and the work it
				// waited on ended with the shim.
				log.Info(opBounce, "the shim departed under a registered bounce; its move is taken now without the replacement", fields)
				if !q.deferToCall(d, log, "bounce") {
					q.startBounceLocked(d, log)
				}
			}
			d.unlock()
			for _, done := range dones {
				done(unregister)
			}
			return
		}
		log.Info(opBounce, "the shim died with work recorded in flight; that work ended with it, so its registered bounce relaunches it now", fields)
	} else if replaced {
		log.Debug(opBounce, "the shim departed and a newer one already serves the workspace; judging the newer shim's work", fields)
		q.checkRegistryLocked(d, edgeWork, log)
		d.unlock()
		return
	} else {
		log.Info(opBounce, "the shim departed; the work its registered bounce waited on ended with it, so the bounce is taken now", fields)
	}
	q.mu.Lock()
	pending.shimGone = true
	q.mu.Unlock()
	if !q.deferToCall(d, log, "bounce") {
		q.startBounceLocked(d, log)
	}
	d.unlock()
}

// reviveAfterDeath brings back the session of a shim that DIED ON ITS OWN.
//
// AN OPEN WORKSPACE IS NEVER SESSION-LESS (owner ruling, 2026-09-13): the
// boot brings every open workspace's session up, and a live death is the same
// condition met while serving. Waiting for the user's next prompt left the
// workspace drawn dead on the roster and the footer until they typed. The
// revival is the one a prompt runs (reviveInBackground), so a prompt sent
// during it joins it and is delivered once the session is up, and the new
// shim resumes the same conversation.
//
// ONE UNATTENDED REVIVAL UNTIL A TURN ENDS. A shim that dies again before any
// turn has ended since the last one cannot hold a session; respawning it would
// loop. That second death is left down, loudly, and the next prompt revives it.
func (q *queue) reviveAfterDeath(ws ids.WorkspaceID, state *wsState, record wsm.Workspace, recordErr error, log dlog.Logger) {
	switch {
	case errors.Is(recordErr, wsm.ErrNotFound):
		log.Debug(opRevive, "the shim died with its workspace no longer registered; nothing is brought back", nil)
		return
	case recordErr != nil:
		log.Error(opRevive, "the shim died and its workspace could not be read; its session is not brought back", dlog.Context{"cause": recordErr.Error()})
		return
	case record.Finished:
		log.Debug(opRevive, "the shim of a closed workspace died; nothing is brought back", nil)
		return
	}
	// A DIRECTORY THAT IS GONE HAS NOTHING TO SERVE, which is also why the
	// boot closes such a workspace. A stat that does not say "not exist" is
	// never read as gone: the revival runs, and fails loudly if it must.
	if _, err := q.deps.Stat(record.Dir); errors.Is(err, fs.ErrNotExist) {
		log.Info(opRevive, "the shim died with its workspace directory gone; nothing is brought back", dlog.Context{"cause": err.Error()})
		return
	}
	q.mu.Lock()
	again := state.unattendedRevival
	state.unattendedRevival = true
	q.mu.Unlock()
	if again {
		log.Warn(opRevive, "the shim died again before any turn ended since the daemon last brought it back; it is left down until the next prompt", nil)
		return
	}
	log.Info(opRevive, "the shim died on its own; its session is brought back now", nil)
	q.reviveInBackground(q.life, ws, revivalRelaunch, log)
}

// unregisterReplacementLocked drops the registered bounce's REPLACEMENT stage
// unrun and answers its requesters' callbacks, which the caller tells once
// the delivery lock is released. A move registered beside it stays, and
// moveStands says so; with none, the whole bounce is dropped. The caller
// holds the delivery lock.
func (q *queue) unregisterReplacementLocked(state *wsState) (dones []func(error), moveStands bool) {
	q.mu.Lock()
	defer q.mu.Unlock()
	dones = state.bounce.replace.dones
	state.bounce.replace = nil
	if state.bounce.move == nil {
		state.bounce = nil
		return dones, false
	}
	return dones, true
}

// checkRegistryLocked takes a registered bounce the moment the workspace is
// free, and reports whether the workspace is DRAINING when it returns — just
// decided, or already. The caller holds the workspace's delivery lock (d),
// which is what makes "free" and "bounce" one decision. A shim call in flight
// is work the decision waits for: its settle takes it (call.go). EDGE names
// what occasioned the check, which a bounce draining now records as swallowed.
func (q *queue) checkRegistryLocked(d *delivery, edge freenessEdge, log dlog.Logger) bool {
	ws, state := d.ws, d.state
	q.mu.Lock()
	pending := state.bounce
	q.mu.Unlock()
	if pending == nil {
		return false
	}
	if pending.draining {
		q.mu.Lock()
		pending.swallowed.add(edge)
		q.mu.Unlock()
		return true
	}
	if q.deferToCall(d, log, "bounce") {
		return false
	}
	turn, detached, free := q.inFlight(ws)
	q.mu.Lock()
	carries := !free && pending.startsOverWork()
	q.mu.Unlock()
	if !free && !carries {
		log.Debug(opBounce, "a registered bounce is still waiting on the workspace's work", dlog.Context{
			"reason": pending.reason(), "turn_in_flight": turn, "detached_work": detached,
		})
		return false
	}
	if q.heldBehindLeaseLocked(context.Background(), d, pending, log) {
		return false
	}
	if carries {
		log.Info(opBounce, "some of the workspace's work ended; taking its registered bounce now, and the fresh shim takes the rest over", dlog.Context{
			"reason": pending.reason(), "turn_in_flight": turn, "detached_work": detached,
		})
	} else {
		log.Info(opBounce, "the workspace's work ended; taking its registered bounce now", dlog.Context{
			"reason": pending.reason(),
		})
	}
	return q.startBounceLocked(d, log)
}

// heldBehindLeaseLocked reports whether PENDING may not be taken now because
// a lease holds the workspace that its run would collide with: a merge's
// (heldBehindMergeLocked), or a stand-down's or a finish's
// (heldBehindOccupantLocked).
// EVERY bounce decision asks it, so no site takes a bounce one of them holds.
// The caller holds the delivery lock (d).
func (q *queue) heldBehindLeaseLocked(ctx context.Context, d *delivery, pending *pendingBounce, log dlog.Logger) bool {
	return q.heldBehindMergeLocked(ctx, d, pending, log) || q.heldBehindOccupantLocked(ctx, d, pending, log)
}

// heldBehindOccupantLocked reports whether PENDING may not be taken now
// because a stand-down's or a finish's lease holds the workspace.
//
// A STAND-DOWN'S HIBERNATION LEASE: the idle sweep took the free workspace
// first. Such a bounce stays registered, the workspace is never drained for
// it, and the lease's release takes it (OnLeaseChanged's lease edge) on the
// session the stand-down left. Taken under the lease, its relaunch could not
// take its restart hold and failed (2026-11-16 13:42:27,
// merge-view-one-source). The park reads Bouncing under the same delivery
// lock, so the two never both act.
//
// A FINISH'S LEASE: the finish judged the same free workspace first, and holds
// it until its record is written. The bounce stays registered: a finish that
// goes through leaves a finished workspace, whose relaunch drops the bounce
// (rollout: a closed workspace's session is never brought back), and one that
// is refused releases the lease, whose edge takes the bounce. Taken beside
// the finish, the relaunch started a replacement shim in the worktree the
// finish was removing, and its vendor spawn failed with ENOENT on the backoff
// for 35 minutes (2026-12-14 22:27:28, landed-record-gone-compaction).
//
// A lease that cannot be read takes nothing: the bounce stays registered, the
// failure is recorded at ERROR, and the next edge judges it again. The caller
// holds the delivery lock (d).
func (q *queue) heldBehindOccupantLocked(ctx context.Context, d *delivery, pending *pendingBounce, log dlog.Logger) bool {
	q.mu.Lock()
	reason := pending.reason()
	q.mu.Unlock()
	lease, held, err := q.deps.DB.Lease(ctx, d.ws)
	if err != nil {
		log.Error(opBounce, "could not read the occupancy lease before taking a bounce; it stays registered for the next edge", dlog.Context{
			"reason": reason, "cause": err.Error(),
		})
		return true
	}
	if !held {
		return false
	}
	fields := dlog.Context{"reason": reason, "lease": string(lease.ID)}
	switch lease.Holder {
	case wsm.HolderHibernate:
		log.Info(opBounce, "a stand-down's lease holds the workspace; the bounce stays registered, the workspace is not drained, and the lease's release takes it", fields)
		return true
	case wsm.HolderFinish:
		log.Info(opBounce, "a finish's lease holds the workspace; the bounce stays registered, the workspace is not drained, and the finish's record drops it or its refusal's release takes it", fields)
		return true
	}
	return false
}

// heldBehindMergeLocked reports whether PENDING may not be taken now because
// the stage it would run first is a replacement that waits behind a merge
// (bounce.Request.WaitsBehindMerge) and a merge's lease holds the workspace.
// Such a bounce stays registered, the workspace is never drained for it, and
// the lease's release takes it (OnLeaseChanged's lease edge): what the merge
// drives the session with -- its own turns, delivered past its holding lease
// -- never waits on a bounce that waits on the merge. A dispatch-quiet move
// registered beside the replacement is never held: it overtakes it.
//
// A lease that cannot be read takes nothing: the bounce stays registered, the
// failure is recorded at ERROR, and the next edge judges it again. The caller
// holds the delivery lock (d).
func (q *queue) heldBehindMergeLocked(ctx context.Context, d *delivery, pending *pendingBounce, log dlog.Logger) bool {
	q.mu.Lock()
	stage := pending.replace
	waits := stage != nil && !stage.started && stage.req.WaitsBehindMerge && !stage.req.Force
	reason := pending.reason()
	q.mu.Unlock()
	if !waits {
		return false
	}
	lease, held, err := q.deps.DB.Lease(ctx, d.ws)
	if err != nil {
		log.Error(opBounce, "could not read the occupancy lease before taking a bounce that waits behind a merge; it stays registered for the next edge", dlog.Context{
			"reason": reason, "cause": err.Error(),
		})
		return true
	}
	if !held || lease.Holder != wsm.HolderMerge {
		return false
	}
	// A DISPATCH-QUIET MOVE NEVER WAITS BEHIND A MERGE: the handover it runs
	// for suspends the merge at its step, and the merge keeps its lease until
	// the daemon the move takes the workspace to resumes it. Held here, the
	// move waited on the lease and the merge on the move, and the deploy
	// never finished (2026-11-15 21:36: two merges' workspaces kept 0.444.10's
	// rollout from settling). The move overtakes the replacement, which runs
	// on the next daemon behind the merge there.
	q.mu.Lock()
	overtook := pending.quietMove() && pending.overtake()
	q.mu.Unlock()
	if overtook {
		log.Info(opBounce, "a merge's lease holds the workspace; the dispatch-quiet move runs now and carries the replacement waiting behind the merge to the daemon it moves to", dlog.Context{
			"reason": reason, "lease": string(lease.ID),
		})
		return false
	}
	log.Info(opBounce, "a merge's lease holds the workspace; the bounce stays registered, the workspace is not drained, and the lease's release takes it", dlog.Context{
		"reason": reason, "lease": string(lease.ID),
	})
	return true
}

// decideBounceLocked takes a registered bounce whose decision a shim call
// deferred (call.go), as RequestBounce would have taken it with no call in
// flight: a dispatch-quiet move while work runs, a forced bounce over it, any
// bounce once the workspace is free. It reports whether the workspace is
// DRAINING when it returns. The caller holds the delivery lock (d).
func (q *queue) decideBounceLocked(d *delivery, log dlog.Logger) bool {
	state := d.state
	q.mu.Lock()
	pending := state.bounce
	q.mu.Unlock()
	if pending == nil || pending.kept {
		return pending != nil
	}
	if pending.draining {
		return true
	}
	turn, detached, free := q.inFlight(d.ws)
	q.mu.Lock()
	quiet := !free && pending.quietMove()
	overtook := quiet && pending.overtake()
	force := pending.force()
	carries := !free && !force && pending.startsOverWork()
	q.mu.Unlock()
	switch {
	case quiet:
		log.Info(opBounce, "a dispatch-quiet move deferred behind a shim call: moving the workspace now; the work in flight runs on through the move", dlog.Context{
			"turn_in_flight": turn, "detached_work": detached, "overtook_replacement": overtook,
		})
	case (free || carries) && q.heldBehindLeaseLocked(context.Background(), d, pending, log):
		return false
	case free:
		log.Info(opBounce, "a bounce deferred behind a shim call: the workspace is free; bouncing it now", dlog.Context{"reason": pending.reason()})
	case carries:
		log.Info(opBounce, "a bounce deferred behind a shim call: bouncing now over the work in flight, which the fresh shim takes over", dlog.Context{
			"reason": pending.reason(), "turn_in_flight": turn, "detached_work": detached,
		})
	case force:
		log.Info(opBounce, "a FORCED bounce deferred behind a shim call: bouncing now over the work in flight, which ends with it", dlog.Context{
			"turn_in_flight": turn, "detached_work": detached,
		})
	default:
		log.Debug(opBounce, "a bounce deferred behind a shim call still waits on the workspace's work", dlog.Context{
			"reason": pending.reason(), "turn_in_flight": turn, "detached_work": detached,
		})
		return false
	}
	return q.startBounceLocked(d, log)
}

// startBounceLocked moves the workspace to DRAINING and runs the bounce's
// stages on its own goroutine, one after the other, joinable through Drain,
// and answers whether it did.
//
// A SHIM REPLACEMENT WAITS IN LINE TO RESTART (owner ruling, 2026-10-17). One
// whose first stage replaces the shim takes its vendor-start slot FIRST
// (Deps.RestartSlots), before anything drains or stands down, and holds it
// for the whole replacement; with no slot free it is put in line and the
// workspace keeps serving on its old shim, undrained, until the pool hands it
// one (restartSlotGranted). A deploy then replaces a few shims at a time
// instead of standing every one down at once and starting them all together.
// The caller holds the delivery lock (d) and has deferred to any shim call in
// flight: a bounce never starts beside one, so no delivery runs on a shim the
// bounce is standing down.
func (q *queue) startBounceLocked(d *delivery, log dlog.Logger) bool {
	ws, state := d.ws, d.state
	if !q.admitRestartLocked(d, log) {
		return false
	}
	q.mu.Lock()
	if call := state.call; call != nil {
		q.mu.Unlock()
		log.Error(opBounce, "a bounce was started while a shim call stands", dlog.Context{
			"call": call.what, "call_turn": string(call.turn),
			"invariant_violation": "a bounce never starts beside a shim call",
			"remediation":         "defer the bounce decision to the call (deferToCall)",
		})
		panic(fmt.Sprintf("promptqueue: a bounce started on %s while a %s call stands", ws, call.what))
	}
	pending := state.bounce
	pending.startDrainingLocked()
	// Only an edge that arrives WHILE this run decides is one it can swallow.
	pending.swallowed = edgeSet{}
	reason := pending.reason()
	first := pending.next()
	q.mu.Unlock()
	log.Info(opBounce, "the workspace is draining: nothing is dispatched until the bounce has finished", dlog.Context{
		"reason": reason, "state": "draining", "before": false, "after": true,
	})
	q.bouncing.Add(1)
	inflight.ForWorkspace(string(d.ws)).Go(func() {
		defer q.bouncing.Done()
		for stage := first; stage != nil; {
			err := stage.req.Run(q.life, ws)
			stage = q.finishStage(ws, stage, err, log)
		}
	})
	return true
}

// admitRestartLocked answers whether the bounce about to start may: a bounce
// that replaces no shim, or one whose replacement holds its restart slot now.
// One that cannot take a slot is put in line for one and answers false; the
// workspace is left undrained. The caller holds the delivery lock (d).
func (q *queue) admitRestartLocked(d *delivery, log dlog.Logger) bool {
	slots := q.deps.RestartSlots
	if slots == nil {
		return true
	}
	ws, state := d.ws, d.state
	q.mu.Lock()
	pending := state.bounce
	replaces := pending != nil && pending.replace != nil && pending.replace.req.ReplacesShim &&
		!pending.replace.started && !pending.shimGone
	held := replaces && pending.restartSlot != nil
	q.mu.Unlock()
	if !replaces || held {
		return true
	}
	if release, ok := slots.TryAcquire(ws); ok {
		q.mu.Lock()
		pending.restartSlot, pending.inLineForSlot = release, false
		q.mu.Unlock()
		return true
	}
	q.mu.Lock()
	already := pending.inLineForSlot
	pending.inLineForSlot = true
	q.mu.Unlock()
	if !already {
		slots.Notify(ws, func(release startslots.Release) { q.restartSlotGranted(ws, release) })
	}
	log.Info(opBounce, "the shim replacement waits in line for a restart slot; the workspace keeps serving on its shim until its turn", dlog.Context{
		"reason": pending.reason(), "slots": slots.Size(), "waiting": slots.Waiting(), "already_in_line": already,
	})
	return false
}

// restartSlotGranted takes the restart slot the pool handed a replacement
// waiting in line, and decides the bounce again as it would have been decided
// with a slot free. A bounce that no longer wants the slot -- gone, already
// running, or waiting on work again -- gives it straight back, so no slot is
// held by a restart that is not running.
func (q *queue) restartSlotGranted(ws ids.WorkspaceID, release startslots.Release) {
	if q.onSlotHandled != nil {
		defer q.onSlotHandled()
	}
	ctx := context.Background()
	log, err := q.logger(ctx, ws)
	if err != nil {
		release()
		return
	}
	d := q.lockDelivery(ws)
	defer d.unlock()
	q.mu.Lock()
	pending := d.state.bounce
	wanted := pending != nil && pending.inLineForSlot && !pending.draining && pending.replace != nil && !pending.replace.started
	if wanted {
		pending.restartSlot, pending.inLineForSlot = release, false
	}
	q.mu.Unlock()
	if !wanted {
		log.Debug(opBounce, "a restart slot came to a workspace whose replacement no longer waits for one; it is given back", nil)
		release()
		return
	}
	log.Info(opBounce, "the shim replacement's turn came; it holds a restart slot", dlog.Context{"reason": pending.reason()})
	if q.deferToCall(d, log, "bounce") {
		// THE CALL'S SETTLE DECIDES the bounce (decideBounceLocked), and the
		// slot is held for it; a call is short.
		return
	}
	if !q.decideBounceLocked(d, log) {
		q.giveBackRestartSlotLocked(pending)
		log.Info(opBounce, "the shim replacement waits on the workspace's work again; its restart slot is given back until the work ends", nil)
	}
}

// giveBackRestartSlotLocked releases the restart slot pending holds, if any.
// The caller holds the delivery lock.
func (q *queue) giveBackRestartSlotLocked(pending *pendingBounce) {
	q.mu.Lock()
	release := pending.restartSlot
	pending.restartSlot = nil
	q.mu.Unlock()
	if release != nil {
		release()
	}
}

// finishStage ends one stage of a bounce and answers the next one to run, nil
// when the bounce is over. A stage with another behind it keeps the workspace
// draining; the last one ends the bounce: the workspace leaves draining
// (unless that stage keeps it drained), the acts and prompts it held are
// delivered to what now serves it, and every requester is told.
func (q *queue) finishStage(ws ids.WorkspaceID, stage *bounceStage, runErr error, log dlog.Logger) *bounceStage {
	ctx := context.Background()
	req := stage.req
	d := q.lockDelivery(ws)
	state := d.state

	// THE REPLACEMENT'S STAGE IS OVER, however it ended: its restart slot goes
	// to the next workspace in line.
	if pending := state.bounce; pending != nil && stage == pending.replace {
		q.giveBackRestartSlotLocked(pending)
	}
	_, _, free := q.inFlight(ws)
	serving, _ := q.deps.Watcher(ws)
	q.mu.Lock()
	pending := state.bounce
	if pending != nil && stage == pending.replace && bounce.OutcomeOf(runErr) == bounce.OutcomeDeferred {
		// THE REPLACEMENT GAVE ITSELF BACK UNPERFORMED: the shim refused to
		// stand down over live work, and keeps serving. The stage is
		// registered again, its requesters kept for the rerun.
		stage.started = false
		// WORK THAT CANNOT BE CARRIED IS WAITED OUT. A lease or a session in
		// the middle of an exchange says nothing about whether it can be.
		if !errors.Is(runErr, bounce.ErrCarryBusy) && !errors.Is(runErr, bounce.ErrDeferredBehindLease) {
			stage.mustBeFree = true
		}
		pending.endDrainingLocked(false)
		edge := pending.swallowed.rejudges(runErr)
		pending.swallowed = edgeSet{}
		q.mu.Unlock()
		q.deferReplacementLocked(d, pending, edge, runErr, log)
		d.unlock()
		q.deps.BounceEnded(ws)
		return nil
	}
	dones := stage.dones
	stage.dones = nil
	var next *bounceStage
	// A MOVE THAT WAITS FOR FREENESS WAITS FOR IT HERE TOO, behind a
	// replacement that may have carried work to the fresh shim: what is still
	// running there is the move's to wait for. Any other replacement (a forced
	// one ends the work, bounce.Request.Force) leaves nothing to wait for, so
	// the move runs right behind it.
	mayHaveCarried := req.CarriesWork && !req.Force
	moveWaits := pending != nil && stage == pending.replace && mayHaveCarried && pending.moveNeedsFreeness() && !free
	if pending != nil && !moveWaits {
		next = pending.next()
	}
	keep := runErr == nil && req.KeepDraining
	// THE REPLACEMENTS A MOVE WAS CARRYING are its to seal. A move that
	// failed before it sealed leaves them registered HERE again, where the
	// workspace is still served; a move that finished without sealing them
	// broke the carry, and they are failed loudly below.
	var unsealed []*bounceStage
	registeredAgain := false
	if next == nil {
		if pending != nil {
			unsealed = pending.across
			pending.across = nil
			pending.endDrainingLocked(keep)
		}
		if keep && pending != nil {
			pending.kept = true
		} else {
			state.bounce = nil
			if moveWaits {
				state.bounce = &pendingBounce{waitsOn: serving, move: pending.move}
			}
			if len(unsealed) > 0 {
				again := &pendingBounce{waitsOn: pending.waitsOn}
				for _, s := range unsealed {
					again.registerStage(s)
				}
				state.bounce = again
				unsealed, registeredAgain = nil, true
			}
		}
	}
	q.mu.Unlock()

	if next != nil {
		// THE WORKSPACE STAYS DRAINING for the stage behind this one, whether
		// this one finished or failed: a move asked of the workspace (a
		// handover's transfer) is owed whatever became of its replacement.
		if bounce.OutcomeOf(runErr) == bounce.OutcomeFailed {
			log.Error(opBounce, "a stage of the bounce failed; the workspace stays draining for the stage after it", dlog.Context{
				"reason": req.Reason, "next": next.req.Reason, "cause": runErr.Error(),
			})
		} else if runErr != nil {
			log.Info(opBounce, "a stage of the bounce ended unperformed; the workspace stays draining for the stage after it", dlog.Context{
				"reason": req.Reason, "next": next.req.Reason, "outcome": runErr.Error(),
			})
		} else {
			log.Info(opBounce, "a stage of the bounce finished; the workspace stays draining for the stage after it", dlog.Context{
				"reason": req.Reason, "next": next.req.Reason,
			})
		}
		d.unlock()
		for _, done := range dones {
			done(runErr)
		}
		return next
	}

	switch {
	case runErr != nil && bounce.OutcomeOf(runErr) != bounce.OutcomeFailed:
		// AN OUTCOME, NOT A FAILURE (bounce.OutcomeOf): the bounce was dropped
		// unrun because nothing is left to replace -- the workspace closed, or
		// its shim departed -- or a move carried it to the next daemon.
		log.Info(opBounce, "the bounce ended unperformed; dispatch resumes on what serves the workspace", dlog.Context{
			"reason": req.Reason, "outcome": runErr.Error(), "state": "draining", "before": true, "after": false,
		})
	case runErr != nil:
		// THE WORKSPACE IS SERVED AS IT WAS. A bounce that failed replaced
		// nothing it could not put back, so dispatch resumes on whatever serves
		// the workspace, and the failure is the rollout's loud record too.
		log.Error(opBounce, "the bounce failed; dispatch resumes on what serves the workspace", dlog.Context{
			"reason": req.Reason, "cause": runErr.Error(), "state": "draining", "before": true, "after": false,
		})
	case keep:
		log.Info(opBounce, "the bounce finished and the workspace stays drained; its intake is its new owner's", dlog.Context{
			"reason": req.Reason,
		})
	default:
		log.Info(opBounce, "the bounce finished; dispatch resumes on the new shim", dlog.Context{
			"reason": req.Reason, "state": "draining", "before": true, "after": false,
		})
	}

	var lost []func(error)
	for _, s := range unsealed {
		lost = append(lost, s.dones...)
	}
	if len(unsealed) > 0 {
		log.Error(opBounce, "the move finished without sealing the replacements it carried; they were not handed to the next daemon", dlog.Context{
			"reason": req.Reason, "carried": len(unsealed),
		})
	}

	switch {
	case keep:
	case registeredAgain && q.checkRegistryLocked(d, edgeWork, log):
		// THE REPLACEMENT THE FAILED MOVE WAS CARRYING RUNS HERE NOW, the
		// workspace being free: it drains the workspace, and its own finish
		// delivers what is held.
	default:
		if moveWaits {
			log.Info(opBounce, "the replacement carried the workspace's work to the new shim; the move behind it stays registered until that work ends", nil)
		}
		if registeredAgain {
			log.Info(opBounce, "the failed move left the replacements it was carrying registered here, behind the workspace's work", nil)
		}
		q.resumeDispatchLocked(ctx, d, log)
	}
	d.unlock()

	for _, done := range dones {
		done(runErr)
	}
	for _, done := range lost {
		done(fmt.Errorf("bounce %q: %w", ws, errMoveNeverSealed))
	}
	// THE BOUNCE NO LONGER OWNS THE WORKSPACE: a stand-down it deferred is
	// asked again now, since nothing else may happen to the workspace after.
	// A workspace kept drained is its new owner's, and owes no such edge.
	if !keep {
		q.deps.BounceEnded(ws)
	}
	return nil
}

// deferReplacementLocked re-registers a shim REPLACEMENT its run DEFERRED
// (bounce.ErrDeferred) behind the work in flight it could neither carry to the
// fresh shim nor stand down over.
//
// AN UNFORCED SHIM REPLACEMENT NEVER ENDS LIVE WORK. The registry's freeness is
// a reading the vendor can overtake -- it starts a turn on its own the moment
// a subagent concludes -- but the shim's refusal is atomic and authoritative,
// so the refusal wins: the workspace leaves draining, dispatch resumes on the
// shim that keeps serving, and the replacement waits for the next freeness
// edge. Its requesters are NOT told: they hear the rerun's outcome. A freeness
// edge that arrived while the run decided is re-judged now; a dispatch-quiet
// move standing behind the replacement runs now and carries it across, as it
// would have had the workspace been busy when the move was asked. The caller
// holds the delivery lock and has already reset the stage.
func (q *queue) deferReplacementLocked(d *delivery, pending *pendingBounce, edge bool, runErr error, log dlog.Logger) {
	ws := d.ws
	current, served := q.deps.Watcher(ws)
	q.mu.Lock()
	pending.waitsOn = current
	// THE SHIM THAT REFUSED SERVES THE WORKSPACE: a rerun waits in line again.
	pending.shimGone = false
	reason := pending.reason()
	quiet := pending.quietMove()
	overtook := quiet && pending.overtake()
	q.mu.Unlock()
	// THE DAEMON'S OWN READING BESIDE THE SHIM'S REFUSAL, read before the
	// refusal is handed over: a refusal the watcher reads as free is the two
	// ledgers disagreeing, and this record is where that shows.
	turn, detached, free := q.inFlight(ws)
	fields := dlog.Context{
		"reason": reason, "cause": runErr.Error(), "edge_while_running": edge,
		"watcher_turn_in_flight": turn, "watcher_detached_work": detached, "watcher_free": free,
		"state": "draining", "before": true, "after": false,
	}
	// THE SHIM'S REFUSAL BECOMES THE WATCHER'S FACT before anything below
	// re-judges freeness: the shim just contradicted the watcher's reading, so
	// neither the swallowed edge re-judged here nor any later edge may take the
	// bounce on that reading until the shim states a change. Regression,
	// 2026-12-01 (cee-triage-skill): a refusal over a turn the watcher had
	// closed was re-taken every ~170ms, spawning and killing ~900 shims.
	var refusal standDownLiveRefusal
	if errors.As(runErr, &refusal) {
		live := refusal.RefusedLive()
		fields["shim_turn_in_flight"] = live.GetTurnInFlight().GetValue()
		fields["shim_live_work"] = len(live.GetLiveWork())
		fields["shim_vendor_busy"] = live.GetVendorActivity() != nil && live.GetVendorActivity().GetIdle() == nil
		if served {
			current.OnStandDownRefusedLive(live)
		} else {
			log.Error(opBounce, "the shim refused a stand-down as live but the workspace has no watcher to hold its statement", dlog.Context{
				"invariant_violation": "live_refusal_without_watcher", "reason": reason, "cause": runErr.Error(),
			})
		}
	}
	message := logsite.Msg("the shim refused to stand down over live work; the bounce is re-registered behind that work and dispatch resumes on the shim that keeps serving")
	switch {
	case errors.Is(runErr, bounce.ErrCarryBusy):
		message = logsite.Msg("the session was mid-exchange, so its work could not be carried now; the bounce is re-registered for that work's next edge and dispatch resumes on the shim that keeps serving")
	case errors.Is(runErr, bounce.ErrDeferredBehindLease):
		message = logsite.Msg("another holder's lease holds the workspace; the bounce is re-registered behind it and dispatch resumes on the shim that keeps serving")
	}
	log.Log(dlog.LevelInfo, opBounce, message, fields)
	switch {
	case quiet:
		log.Info(opBounce, "a dispatch-quiet move stands behind the deferred replacement; moving the workspace now and carrying the replacement with it", dlog.Context{
			"overtook_replacement": overtook,
		})
		q.startBounceLocked(d, log)
	case edge && q.checkRegistryLocked(d, edgeWork, log):
		// A FREENESS EDGE THE RUN SWALLOWED left the workspace free: the
		// re-registered bounce is taken now, and its own finish delivers.
	default:
		q.resumeDispatchLocked(context.Background(), d, log)
	}
}

// standDownLiveRefusal is a run error carrying the shim's own statement of
// what is live in it, from its refusal of an unforced stand-down
// (rollout.StandDownLiveError), matched structurally as the queue matches
// every refusal it reads.
type standDownLiveRefusal interface {
	error
	RefusedLive() *conversationv1.SessionLive
}

// errMoveNeverSealed is what a replacement's requester is told when the
// dispatch-quiet move carrying it finished without sealing it: a broken carry,
// never an outcome.
var errMoveNeverSealed = errors.New("promptqueue: the move carrying this replacement finished without sealing it, so no daemon runs it")

// registerStage merges a carried stage into the replacement slot of a bounce
// that has not started, exactly as register merges a request: the newest
// action wins, a force upgrades it, and every requester is kept.
func (p *pendingBounce) registerStage(s *bounceStage) {
	if p.replace == nil {
		p.replace = &bounceStage{req: s.req, dones: s.dones}
		return
	}
	force := p.replace.req.Force || s.req.Force
	p.replace.req = s.req
	p.replace.req.Force = force
	p.replace.dones = append(p.replace.dones, s.dones...)
}

// EndKeptDrain implements Queue.
//
// A KEPT DRAIN IS THE HANDOVER'S: the workspace's intake became its new
// owner's the moment the transfer ran. When the new owner never took it and
// this daemon took the workspace back, the drain would otherwise stand for the
// rest of this process's life -- nothing dispatched, every prompt queued
// behind a bounce that finished long ago.
func (q *queue) EndKeptDrain(ws ids.WorkspaceID) {
	log := q.deps.Log.Global().With(dlog.Context{"workspace": string(ws)})
	d := q.lockDelivery(ws)
	defer d.unlock()
	state := d.state
	q.mu.Lock()
	pending := state.bounce
	kept := pending != nil && pending.kept
	if kept {
		state.bounce = nil
	}
	q.mu.Unlock()
	if !kept {
		log.Debug(opBounce, "no kept drain stands on the workspace; nothing to end", nil)
		return
	}
	log.Info(opBounce, "ended the handover's kept drain; the workspace was taken back and dispatch resumes here", dlog.Context{
		"reason": pending.reason(), "state": "draining", "before": true, "after": false,
	})
	q.resumeDispatchLocked(context.Background(), d, log)
}

// resumeDispatchLocked delivers what the drain held, in order, exactly as a
// turn end would. The caller holds the delivery
// lock.
func (q *queue) resumeDispatchLocked(ctx context.Context, d *delivery, log dlog.Logger) {
	ws := d.ws
	if !q.releaseDrainHoldsLocked(ctx, ws, log) {
		return
	}
	// THE REPLACEMENT TAKING OVER ENDS THE ARRIVAL WAITS ON THE BOUNCE
	// (arrival.go), driven once what was held through it has gone.
	defer q.driveArrivalsLocked(ctx, d, arrivalBounceEnded, log)
	if _, running := q.turnInFlight(ws); running {
		log.Debug(opBounce, "a turn is already in flight on the new shim; the held prompts wait for its end", nil)
		return
	}
	delivered, err := q.popAndDeliver(ctx, d, log)
	if err != nil {
		log.Error(opBounce, "a prompt held through the bounce was not delivered", dlog.Context{"cause": err.Error()})
		return
	}
	if delivered {
		log.Info(opBounce, "delivered a prompt held through the bounce to the new shim", nil)
	}
}

// releaseDrainHoldsLocked un-stamps the build-refresh holds the drain put on
// submissions that arrived while the bounce ran, so the resumed dispatch can
// deliver them. A holding lease that still stands keeps every one it does not
// exempt: it is that lease's release that lets them go. It reports whether
// dispatch may resume.
//
// DISPATCH RESUMES UNDER A HOLDING LEASE TOO. The pop decides from the lease
// itself (nextDeliverable), so it delivers only what the lease exempts -- the
// lease holder's own turns. A drain that ended under a merge's lease and
// popped nothing left the merge's own held turn undelivered on an idle
// workspace, and the merge waited on it for hours (2026-11-14, doom).
func (q *queue) releaseDrainHoldsLocked(ctx context.Context, ws ids.WorkspaceID, log dlog.Logger) bool {
	lease, held, err := q.deps.DB.Lease(ctx, ws)
	if err != nil {
		log.Error(opBounce, "could not read the occupancy lease before resuming dispatch", dlog.Context{"cause": err.Error()})
		return false
	}
	holding := held && lease.Policy == wsm.PolicyHold
	standing, err := q.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		log.Error(opBounce, "could not read the holds the drain stamped", dlog.Context{"cause": err.Error()})
		return false
	}
	released, kept := 0, 0
	for _, h := range standing {
		if h.Tombstone != nil || h.Hold == nil || *h.Hold != wsm.HoldBuildRefresh {
			continue
		}
		if holding && !exemptFromLease(lease, submissionOf(h).Origin) {
			kept++
			continue
		}
		if err := q.deps.DB.UpdateHeldPromptHold(ctx, h.Turn, nil, ""); err != nil {
			log.Error(opBounce, "could not release a hold the drain stamped",
				dlog.Context{"turn": string(h.Turn), "cause": err.Error()})
			continue
		}
		released++
	}
	if released > 0 {
		log.Info(opBounce, "released the prompts held through the bounce", dlog.Context{"released": released})
		if err := q.pushTray(ctx, ws, log); err != nil {
			return false
		}
	}
	if kept > 0 {
		log.Debug(opBounce, "a holding lease still stands; its release delivers what the drain held that it does not exempt",
			dlog.Context{"lease": string(lease.ID), "holder": lease.Holder.String(), "kept": kept})
	}
	return true
}

// movedAway reports whether the workspace was moved off this daemon: a move
// has sealed what its queue carries (SealMove), or a move finished and keeps
// the workspace drained for its new owner (kept). Either way nothing asked of
// this daemon can reach the workspace, so every intake -- a prompt, a session
// act, a bounce, an exclusive call -- is refused with bounce.ErrMovedAway and
// asked of the daemon it moved to. EndKeptDrain (the workspace taken back)
// makes it false again.
func (q *queue) movedAway(ws ids.WorkspaceID) bool {
	q.mu.Lock()
	defer q.mu.Unlock()
	state, ok := q.states[ws]
	return ok && state.bounce != nil && (state.bounce.sealed || state.bounce.kept)
}

// isDraining reports whether a workspace's dispatch is suspended by a bounce.
func (q *queue) isDraining(ws ids.WorkspaceID) bool {
	q.mu.Lock()
	defer q.mu.Unlock()
	state, ok := q.states[ws]
	return ok && state.bounce != nil && state.bounce.draining
}

// inFlight answers what a bounce would have to wait on: the turn in flight
// and the live detached items. free is the watcher's own judgement, which is
// their conjunction once the session's facts are in and false before. A prompt the shim is
// holding behind its own keep-alive is a StartTurn still in flight: every
// bounce decision defers to a shim call standing (deferToCall) before it
// reads this, so it can never be judged free past one.
//
// A SHIM KNOWN TO HOLD NO SESSION HAS NOTHING IN FLIGHT EITHER (Deps.SessionAbsent).
//
// A DEPARTED WATCHER HAS NOTHING IN FLIGHT. The fleet keeps a dead shim's
// session until the next bring-up retires it, and the turn and live work its
// watcher last recorded ended with the shim: read as in flight, they would
// hold a bounce until a revival nobody may ever ask for.
func (q *queue) inFlight(ws ids.WorkspaceID) (turn bool, detached int, free bool) {
	if watcher, ok := q.deps.Watcher(ws); ok {
		if _, departed := watcher.Departed(); departed {
			return false, 0, true
		}
		// A SHIM KNOWN TO HOLD NO SESSION HAS NOTHING IN FLIGHT, and its
		// watcher can never say so: a pure attach to a shim whose session
		// never started gets no facts, so its own judgement stays "unknown"
		// forever and an unforced bounce registered behind it never ran
		// (2026-10-02: a relaunched shim whose vendor start failed, and every
		// later stale-build bounce of it). Only a KNOWN absence is free; an
		// adopted shim awaiting its facts stays unknown and waits below.
		if q.deps.SessionAbsent(ws) {
			return false, 0, true
		}
		if watcher.TurnInFlight() != nil {
			turn = true
		}
		// THE SHIM'S OWN STATEMENT NAMES A TURN the watcher may not hold: the
		// shim refused a stand-down over it, and it is in flight until the shim
		// states its end (sessionwatcher shimlive.go).
		if stated, ok := watcher.ShimLive(); ok && stated.Turn != nil {
			turn = true
		}
		live := watcher.LiveWork()
		detached = len(live.Agents) + len(live.Shells) + len(live.Monitors)
		// THE WATCHER'S OWN JUDGEMENT DECIDES: an adopted shim whose facts
		// have not arrived answers no turn for a turn it may be running.
		return turn, detached, watcher.Free()
	}
	return turn, detached, !turn && detached == 0
}
