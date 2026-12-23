package merge

import (
	"context"
	"fmt"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// This file is a merge RESUMED across a daemon restart: the run rebuilt from
// its progress record, and the reattachment to an agent turn the dead run had
// submitted.
//
// THE RESUMED RUN IS THE SAME MERGE. It holds the same lease (adopted at
// boot), so it draws into the same bubble, continues the same tab rounds, and
// releases the lease at its end like any run. The steps it resumes at read
// their own state out of git and out of the turn store -- never a guess from
// what the tree happens to hold.

// register makes a run the slot's holder and its workspace's run. A run
// registered once the daemon's exit has begun is suspended at once: the drain
// has already taken its snapshot, so nothing waits for this run's work and it
// must not start any.
func (o *orchestrator) register(r *run) {
	o.mu.Lock()
	defer o.mu.Unlock()
	if !r.speculative {
		o.takeHeadLocked(r)
	}
	// THE HEAD STANDS FIRST IN ITS CHAIN. A speculative run joined its chain
	// when the chain made it (extendChain); a head admitted fresh or resumed
	// joins at the chain's front, ahead of any speculative run a restart put
	// behind it.
	if !r.joined {
		r.joined = true
		o.chains[r.repo] = append([]*run{r}, o.chains[r.repo]...)
		o.signalChainLocked(r.repo)
	}
	o.runsByWorkspace[r.ws] = r
	if o.draining {
		r.suspendLocked(suspendExit)
		r.git.stop()
	}
}

// startResumed rebuilds a merge a restart interrupted from its progress
// record and runs it on from the step the record names.
//
// EVERY FAILURE FROM HERE ENDS THE RUN THROUGH ITS ONE CLASSIFICATION (end).
// The lease is still held from before the restart, so a resumed merge that
// failed to come back before it had a run would refuse its workspace's every
// prompt with nothing to release it.
func (o *orchestrator) startResumed(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID, doc progressDoc) (*run, error) {
	runCtx, cancel := context.WithCancelCause(ctx)
	r := o.newRun(runCtx, cancel, repo, ws, doc.QueuedMS)
	return r, o.resumeInto(runCtx, r, doc)
}

// resumeInto rebuilds the run r from its progress record and runs it on: the
// one resume a head and a speculative run share.
func (o *orchestrator) resumeInto(runCtx context.Context, r *run, doc progressDoc) error {
	lease, held, leaseErr := o.deps.DB.Lease(runCtx, r.ws)
	r.mu.Lock()
	r.lease, r.resume = lease, &doc
	if doc.StoppedTurn != "" && doc.StoppedTurn == doc.Turn {
		r.stoppedTurn = doc.StoppedTurn
	}
	r.mu.Unlock()
	r.startedMS = doc.StartedMS
	r.restoreFrom(doc)
	o.register(r)
	switch {
	case leaseErr != nil:
		err := fmt.Errorf("could not read the lease the merge resumes under: %w", leaseErr)
		r.end(runCtx, err)
		return err
	case !held || lease.Holder != wsm.HolderMerge:
		err := fmt.Errorf("the merge lease it was recorded under is no longer held")
		r.end(runCtx, err)
		return err
	}
	// THE HOLD ENDS AS THE RESUME RUNS (holdRound).
	o.holdRound(runCtx, r.repo, r.ws, lease.ID, false)
	return r.resumeRun(runCtx)
}

// resumeRun is startResumed's body once the run exists.
func (r *run) resumeRun(ctx context.Context) error {
	const op = "daemon.merge.resume"
	o, ws := r.o, r.ws
	entry, err := o.entryOf(ctx, r.repo, ws)
	if err != nil {
		r.end(ctx, fmt.Errorf("could not read what the resumed merge lands: %w", err))
		return err
	}
	r.source = entry.Source
	job, _, err := o.deps.DB.CreationJob(ctx, ws)
	if err != nil {
		r.end(ctx, fmt.Errorf("could not read the requester's creation job: %w", err))
		return err
	}
	r.job = job
	if err := r.takeSession(ctx); err != nil {
		r.end(ctx, err)
		return err
	}
	// THE MERGES A RESTART LEFT BEHIND THIS ONE resume behind it in its chain.
	o.extendChain(context.WithoutCancel(ctx), r.repo)
	// THE BUBBLE IS THE ONE THE MERGE ALREADY HAD, drawn live again and still
	// pinned, and the footer shows the step the merge stands on before that
	// step speaks.
	r.head(headMerging)
	o.publish(r.repo, ws, r.factsNow())
	if err := o.republishQueue(ctx, r.repo); err != nil {
		r.end(ctx, fmt.Errorf("could not publish the queue: %w", err))
		return err
	}
	o.log(ctx, ws).Info(op, "resumed a merge a restart interrupted, at the step it recorded", dlog.Context{
		"workspace": string(ws), "repo": string(r.repo), "lease": string(r.lease.ID), "step": r.resume.Step,
		"round": r.resume.Active.N, "turn": r.resume.Turn, "branch": r.subject.branch, "target": r.subject.targetDir})
	if r.resume.Step == TabQueue {
		// THE MERGE HAD NOT LEFT THE QUEUE: it waits for its workspaces to
		// fall free exactly as a fresh admission does.
		if err := r.awaitWorkspacesFree(ctx); err != nil {
			r.end(ctx, err)
			return err
		}
		if err := r.place(ctx); err != nil {
			r.end(ctx, err)
			return err
		}
	}
	return r.execute(ctx)
}

// factsNow is the run's standing footer facts.
func (r *run) factsNow() footer.MergeFacts {
	r.mu.Lock()
	defer r.mu.Unlock()
	return r.facts
}

// reattachTurn answers how an agent turn the dead run submitted ended,
// waiting for it when it still runs.
//
// THE TURN STORE SAYS WHERE THE TURN IS. A turn with a recorded close ended
// while the daemon was down; a recorded open turn runs in the shim that
// outlived the daemon, and is waited for; a turn still HELD in the prompt
// queue is delivered by the queue and waited for the same way. A turn no store
// knows never reached the queue before the restart -- the record was written,
// the submission was not -- and is submitted now, under the same turn id.
func (r *run) reattachTurn(ctx context.Context, turn ids.TurnID, text string, origin conversationv1.PromptOrigin) (wsm.TurnClose, error) {
	return r.o.reattachTurn(ctx, r.ws, dlog.Context{"lease": string(r.lease.ID)}, turn, text, origin)
}

// reattachTurn answers how a merge turn of WS that a dead daemon submitted
// ended, by the rule run.reattachTurn states; FIELDS name the merge in each
// record.
func (o *orchestrator) reattachTurn(ctx context.Context, ws ids.WorkspaceID, fields dlog.Context, turn ids.TurnID, text string, origin conversationv1.PromptOrigin) (wsm.TurnClose, error) {
	place, closed, err := o.bringTurnOn(ctx, ws, fields, turn, text, origin)
	if err != nil {
		return wsm.CloseFailed, err
	}
	if place == turnEnded {
		return closed, nil
	}
	return o.deps.AwaitTurnEnd(ctx, ws, turn)
}

// turnPlace is where a submitted turn stands once bringTurnOn found it.
type turnPlace int

const (
	// turnEnded is a turn with a recorded close.
	turnEnded turnPlace = iota + 1
	// turnUnderWay is a turn running in the session, or delivered or
	// submitted on its way there.
	turnUnderWay
)

// bringTurnOn finds where TURN of WS stands, by the rule run.reattachTurn
// states, and brings one that is not under way on: a turn HELD in the prompt
// queue is delivered, and one no store knows is submitted with TEXT under the
// same id. It answers turnEnded with the turn's close, or turnUnderWay. It
// never waits for the turn: reattachTurn waits, and the deploy fixer's watch
// is told of the turn's end by its edge (watchFixer).
func (o *orchestrator) bringTurnOn(ctx context.Context, ws ids.WorkspaceID, fields dlog.Context, turn ids.TurnID, text string, origin conversationv1.PromptOrigin) (turnPlace, wsm.TurnClose, error) {
	const op = "daemon.merge.resume"
	fields = withField(withField(fields, "workspace", string(ws)), "turn", string(turn))
	if turn == "" {
		return 0, wsm.CloseFailed, fmt.Errorf("merge: the progress record names no turn to reattach to")
	}
	closes, err := o.deps.DB.TurnCloses(ctx, ws, []ids.TurnID{turn})
	if err != nil {
		return 0, wsm.CloseFailed, fmt.Errorf("merge: reading whether the merge's turn ended: %w", err)
	}
	if closed, ok := closes[turn]; ok {
		o.log(ctx, ws).Info(op, "the merge's turn ended while the daemon was down; the merge goes on from its end",
			withField(fields, "close", closed.How.String()))
		return turnEnded, closed.How, nil
	}
	recorded, err := o.deps.DB.RecordedTurns(ctx, ws, []ids.TurnID{turn})
	if err != nil {
		return 0, wsm.CloseFailed, fmt.Errorf("merge: reading whether the merge's turn was delivered: %w", err)
	}
	if recorded[turn] {
		o.log(ctx, ws).Info(op, "reattached to the merge's turn, still running in the session", fields)
		return turnUnderWay, 0, nil
	}
	held, found, err := o.deps.DB.HeldPromptByTurn(ctx, turn)
	if err != nil {
		return 0, wsm.CloseFailed, fmt.Errorf("merge: reading whether the merge's turn is held: %w", err)
	}
	if found && held.Tombstone == nil {
		o.log(ctx, ws).Info(op, "the merge's turn is still held in the prompt queue; the merge waits for it", fields)
		if err := o.ensureSession(ctx, ws); err != nil {
			return 0, wsm.CloseFailed, fmt.Errorf("merge: starting a session for the merge's held turn: %w", err)
		}
		// A HELD TURN IS DELIVERED PAST THE GATE TOO (passColdGate): a gate
		// standing would keep it held, and the merge waiting on it forever.
		if err := o.passColdGate(ctx, ws, turn, origin); err != nil {
			return 0, wsm.CloseFailed, err
		}
		// THE QUEUE IS ASKED TO DELIVER IT NOW: the edge that would have
		// delivered it (a turn's end, a drain's end) may have come and gone
		// while no run of this merge stood, and an idle workspace has no
		// edge left to come (2026-11-15 05:56:36: the head waited on its held
		// turn until it was evicted).
		if err := o.deps.Queue.DeliverHeld(ctx, ws); err != nil {
			return 0, wsm.CloseFailed, fmt.Errorf("merge: delivering the merge's held turn: %w", err)
		}
		return turnUnderWay, 0, nil
	}
	// A TURN NEVER DELIVERED IS SUBMITTED WITH THE TEXT ITS RECORD CARRIES; a
	// record with none (an earlier build's step aside, whose run delivered
	// its brief itself) has nothing to submit, and says so.
	if text == "" {
		return 0, wsm.CloseFailed, fmt.Errorf("merge: the merge's turn %s never reached the session and its record carries no text to submit", turn)
	}
	o.log(ctx, ws).Info(op, "the merge's turn never reached the session before the restart; it is submitted now", fields)
	if err := o.ensureSession(ctx, ws); err != nil {
		return 0, wsm.CloseFailed, fmt.Errorf("merge: starting a session for the merge's turn: %w", err)
	}
	if err := o.handOff(ctx, ws, turn, text, origin); err != nil {
		return 0, wsm.CloseFailed, err
	}
	return turnUnderWay, 0, nil
}

// suspend lets go of what a run holds IN THIS PROCESS when a suspension took
// it away -- the daemon's exit, its workspace's transfer or restart, or its
// queue's pause -- and leaves its lease, its queue entry and its progress
// record to whoever resumes it. It writes nothing durable: the state client
// may be closing.
//
// THE RECORD NAMES THE SUSPENSION, never the step's error. The step that was
// cut answers whatever its cancelled command did (a killed test runner's
// "context canceled"), which says how the step ended, not why; that error is
// kept beside the cause as step_error.
func (r *run) suspend(ctx context.Context, stepErr error) {
	why, suspended := r.suspendedFor()
	if !suspended {
		panic(fmt.Sprintf("merge: suspend(%s) on a run no suspension took", r.ws))
	}
	fields := dlog.Context{"workspace": string(r.ws), "lease": string(r.lease.ID), "step": r.progressStep(),
		"by": why.by, "cause": why.cause.Error()}
	if stepErr != nil {
		fields["step_error"] = stepErr.Error()
	}
	r.o.deps.Log.Global().With(fields).Info("daemon.merge.suspend",
		"a merge stopped at a stopping point for {by}; {resumes}", dlog.Context{"by": why.by, "resumes": why.resumes})
	r.releaseInProcess(ctx)
}

// progressStep is the step the run's record last named.
func (r *run) progressStep() string {
	r.mu.Lock()
	defer r.mu.Unlock()
	return r.prog.Step
}

// contradiction is a resume that found the tree contradicting the merge's own
// record. It fails the merge, naming exactly what contradicted what.
func (r *run) contradiction(ctx context.Context, what string) *outcome {
	summary := "the merge could not resume after the restart: " + what
	r.o.log(ctx, r.ws).Error("daemon.merge.resume", "the tree contradicts the merge's progress record; the merge fails", dlog.Context{
		"workspace": string(r.ws), "lease": string(r.lease.ID), "step": r.progressStep(), "contradiction": what})
	out := failedIn(footer.FailedOther, summary)
	return &out
}
