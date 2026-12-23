package merge

import (
	"context"
	"errors"
	"fmt"
	"sync"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/logging/logsite"
)

// deployCheckLife is the lifetime of the deploy check's work in this
// process: the pass that finds the deploy checks owed (Check) and every round
// it starts. Each enters it, and the daemon's exit stops it (stopDeployCheck)
// before the state client closes: no pass or round starts after the stop,
// the context every one runs under is cancelled, and the drain waits for
// each to return (2026-11-14: a pass running through an exit read a closed
// database, failing TestALandedMergesLedgerRecordsEachStepsInterval).
//
// A ROUND CUT HERE LOSES NOTHING. Its turn lives on in the lead's
// session, and the deploy check records that its lead was told
// (wsm.DeployCheck.Prompted), so the next boot's pass reattaches the turn.
type deployCheckLife struct {
	mu sync.Mutex
	// stopped is set by the daemon's exit; nothing enters after it.
	stopped bool
	// ctx is what every pass and round runs under, cancelled by the stop;
	// built at the first entry.
	ctx    context.Context
	cancel context.CancelFunc
	// running counts the passes and rounds entered and not yet left.
	running int
	// idle is closed when running falls to zero after a stop; nil otherwise.
	idle chan struct{}
	// handedOver is set when a handover cut a round (deployCheckFailed), or a
	// round was not run for a lead handed away (leadNotServed): the
	// successor runs it, and should the handover end with this daemon
	// serving again, this daemon runs it again (resumeHandedOver).
	handedOver bool
}

// enterDeployCheck enters a pass or a round, answering the context it runs
// under and the leave it calls once it returns; false once the daemon's exit
// stopped the deploy check, entering nothing.
func (o *orchestrator) enterDeployCheck() (context.Context, func(), bool) {
	l := &o.deployCheckLife
	l.mu.Lock()
	defer l.mu.Unlock()
	if l.stopped {
		return nil, nil, false
	}
	if l.ctx == nil {
		l.ctx, l.cancel = context.WithCancel(context.Background())
	}
	l.running++
	var once sync.Once
	return l.ctx, func() { once.Do(o.leaveDeployCheck) }, true
}

// leaveDeployCheck leaves one pass or round, closing idle when it was the last.
func (o *orchestrator) leaveDeployCheck() {
	l := &o.deployCheckLife
	l.mu.Lock()
	defer l.mu.Unlock()
	l.running--
	if l.running < 0 {
		panic("merge: a deploy check left more often than it entered")
	}
	if l.running == 0 && l.idle != nil {
		close(l.idle)
		l.idle = nil
	}
}

// stopDeployCheck stops the deploy check for the daemon's exit: nothing enters
// after it, and every pass and round running is cut. It answers what closes
// once the last of them returns, nil when none runs.
func (o *orchestrator) stopDeployCheck() <-chan struct{} {
	l := &o.deployCheckLife
	l.mu.Lock()
	defer l.mu.Unlock()
	l.stopped = true
	if l.cancel != nil {
		l.cancel()
	}
	if l.running == 0 {
		return nil
	}
	if l.idle == nil {
		l.idle = make(chan struct{})
	}
	return l.idle
}

// deployCheckNotRun is the record of a pass or round the daemon's exit kept
// from running.
const deployCheckNotRun = "the deploy checks were not run: this daemon is stopping; the daemon that serves the queues next runs them"

// deployCheckFailed records a pass's or a round's failure ERR and answers
// whether it was a cut: at INFO when the daemon's exit (or the caller) cut
// CTX under it, since the next boot's pass runs it again, when a handover
// took the lead's session away (cutByHandover), since the daemon that
// serves the queues next runs it again, or when a workspace verb refused on
// the lead's serving standing (leadNotServed); and at ERROR as
// MESSAGE otherwise.
func (o *orchestrator) deployCheckFailed(ctx context.Context, fields dlog.Context, message logsite.Message, err error) bool {
	return o.deployCheckFailedUnder(ctx, opDeployCheck, fields, message, err)
}

// deployCheckFailedUnder is deployCheckFailed recording under operation OP, for
// a deploy check whose records are its own operation's (the production checks').
func (o *orchestrator) deployCheckFailedUnder(ctx context.Context, op string, fields dlog.Context, message logsite.Message, err error) bool {
	if o.deployCheckCutUnder(ctx, op, fields, message.Template(), err) {
		return true
	}
	o.deps.Log.Global().Log(dlog.LevelError, op, message, withField(fields, "error", err.Error()))
	return false
}

// deployCheckCut is deployCheckFailed's cut half: it answers whether ERR, the
// failure of what WHAT says, was the daemon's exit (or the caller) cutting
// CTX, a handover taking the lead's session away (cutByHandover), or a
// workspace verb's refusal on the serving standing (Deps.StandingRefusal),
// and records such a cut at INFO. Any other failure is left to the caller to
// record.
func (o *orchestrator) deployCheckCut(ctx context.Context, fields dlog.Context, what string, err error) bool {
	return o.deployCheckCutUnder(ctx, opDeployCheck, fields, what, err)
}

// deployCheckCutUnder is deployCheckCut recording under operation OP.
func (o *orchestrator) deployCheckCutUnder(ctx context.Context, op string, fields dlog.Context, what string, err error) bool {
	if cutUnder(ctx, err) {
		o.deps.Log.Global().Info(op, "the deploy check was cut by the daemon's exit; the next boot's pass runs it again", withField(withField(fields, "cut", what), "cause", err.Error()))
		return true
	}
	if o.cutByHandover(err) {
		o.deps.Log.Global().Info(op, deployCheckHandedOver, withField(withField(fields, "cut", what), "cause", err.Error()))
		return true
	}
	return o.refusedOnStanding(fields, what, err)
}

// refusedOnStanding answers whether ERR, the failure of what WHAT says, is a
// workspace verb's refusal on the serving standing (Deps.StandingRefusal),
// recording it as leadNotServed does. A VERB REFUSED SO AFTER THE PASS'S
// GATE LET THE MEDIATION RUN (Check) is the gate's own outcome: the
// outgoing daemon can hand the lead away between the two, and a refusal
// then is no failure.
func (o *orchestrator) refusedOnStanding(fields dlog.Context, what string, err error) bool {
	standing, refused := o.deps.StandingRefusal(err)
	if !refused {
		return false
	}
	o.leadNotServed(withField(withField(fields, "cut", what), "cause", err.Error()), standing)
	return true
}

// deployCheckHandedOver is the record of a round a handover cut.
const deployCheckHandedOver = "the deploy check was cut by a handover; the daemon that serves the queues next runs it again"

// The records of a deploy check that ends because this daemon does not serve
// the merge queue lead's workspace now, one per standing, each naming the
// edge that runs it.
const (
	leadNotYetAdopted   = "this daemon has not adopted the merge queue lead yet; the deploy check ends here deciding nothing and escalating nothing, and this daemon's adoption of the lead runs it"
	leadTransferredAway = "the merge queue lead is handed to a successor daemon; the deploy check ends here deciding nothing and escalating nothing, and the successor runs it"
)

// leadNotServed records, with FIELDS, a deploy check that ends because this
// daemon does not serve the merge queue lead now (STANDING): its check stays
// owed and its queue held exactly as before, and the edge on which a daemon
// comes to serve the lead runs it (checkAdopted, ServingWidened).
//
// A MEDIATOR HANDED AWAY MARKS THE MEDIATION OWED A RERUN HERE, as a
// handover's cut does (cutByHandover): should the handover end with this
// daemon serving again, resumeHandedOver runs it.
func (o *orchestrator) leadNotServed(fields dlog.Context, standing ServingStanding) {
	fields = withField(fields, "standing", standing.String())
	switch standing {
	case NotYetAdopted:
		o.deps.Log.Global().Info(opDeployCheck, leadNotYetAdopted, fields)
	case TransferringAway:
		l := &o.deployCheckLife
		l.mu.Lock()
		l.handedOver = true
		l.mu.Unlock()
		o.deps.Log.Global().Info(opDeployCheck, leadTransferredAway, fields)
	default:
		panic(fmt.Sprintf("merge: a deploy check not served here at standing %v", standing))
	}
}

// cutByHandover answers whether ERR is a handover's cut, marking the round
// owed a rerun here should this daemon serve again: the lead's session
// watcher closed while this daemon does not serve the queues. A WORKSPACE
// TRANSFERS ONLY INSIDE A HANDOVER, and a standing handover never serves the
// queues (rollout's servesQueueLocked), so the session a transfer takes away
// is always read as this cut (2026-11-14: the lead's transfer under a
// round awaiting its turn was recorded at ERROR). A watcher closed while this
// daemon serves is no handover's, and stays an error.
func (o *orchestrator) cutByHandover(err error) bool {
	if !errors.Is(err, sessionwatcher.ErrWatcherClosed) || o.deps.Standing.ServesQueue() {
		return false
	}
	l := &o.deployCheckLife
	l.mu.Lock()
	defer l.mu.Unlock()
	l.handedOver = true
	return true
}

// resumeHandedOver runs the deploy check pass again when a handover cut a round
// and this daemon serves the queues again: the handover ended without a
// successor taking them, so nobody else runs the round.
func (o *orchestrator) resumeHandedOver(ctx context.Context) {
	l := &o.deployCheckLife
	l.mu.Lock()
	owed := l.handedOver
	l.handedOver = false
	l.mu.Unlock()
	if !owed {
		return
	}
	o.deps.Log.Global().Info(opDeployCheck, "this daemon serves the queues again after a handover cut a deploy check round; the round runs again", nil)
	if !o.async {
		o.Check(ctx)
		return
	}
	inflight.Go(func() { o.Check(ctx) })
}
