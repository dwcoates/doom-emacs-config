package merge

import (
	"context"
	"errors"
	"fmt"
	"time"

	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// THE PRODUCTION PAUSE (agentrepl.v1.UpdateProductionPause; the store's half
// is wsm's productionpause.go). Pausing records the pause and drops every
// undecided span in one write, retires a span brief still held in the
// mediator's prompt queue, then interrupts the mediator's running turn.
//
// NO BRIEF REACHES THE MEDIATOR AFTER A PAUSE, STRUCTURALLY. Every brief of a
// span is marked told and submitted under the repository's production lock
// (underProductionLock), and the pause takes the same lock to drop the spans
// and retire any held brief. A round that marks after the pause finds its
// span gone and submits nothing; one that submitted before it has its brief
// retired, or, already delivered, its turn interrupted.

const (
	opPauseProduction  = "daemon.merge.pause_production"
	opResumeProduction = "daemon.merge.resume_production"
)

// The refusal arms UpdateProductionPause answers beyond the queue's shared
// ArmAlreadyPaused, ArmNotPaused and ArmUnknownRepository.
const (
	// ArmProductionChecksOff refuses a pause or a resume of a repository
	// whose lifecycle config turns no production checks on
	// (UpdateProductionPauseError.checks_off).
	ArmProductionChecksOff = "checks_off"
	// ArmProductionPaused refuses a production mediator's decision or fold
	// while its repository's checks are paused
	// (UpdateProductionMediationError.paused).
	ArmProductionPaused = "paused"
)

// ProductionPaused is what a pause stopped.
type ProductionPaused struct {
	// Interrupted is the production mediator whose running turn the pause
	// interrupted, empty when it ran none or there is no mediator yet.
	Interrupted ids.WorkspaceID
	// Dropped is how many undecided spans the pause dropped.
	Dropped int
}

// underProductionLock runs PERFORM holding REPO's production lock, which
// serializes its span briefs with its pause: every step that tells the
// mediator a span, and the pause.
func (o *orchestrator) underProductionLock(repo wsm.RepoKey, perform func()) {
	defer o.productionLocks.Lock(repo)()
	perform()
}

// productionQueueOf answers the production-checked queue SCOPE names: an
// unknown repository, or one that checks no production, is refused.
func (o *orchestrator) productionQueueOf(ctx context.Context, op, what string, scope RepositoryScope) (checkedQueue, dlog.Context, error) {
	repository, key, err := o.scopedRepository(ctx, op, what, scope)
	if err != nil {
		return checkedQueue{}, nil, err
	}
	fields := dlog.Context{"repo": string(key), "repository": repository.Dir}
	queues, err := o.productionQueues(ctx, op)
	if err != nil {
		o.deps.Log.Global().Error(op, "could not list the repositories that check their production", withField(fields, "error", err.Error()))
		return checkedQueue{}, nil, err
	}
	q, found := queueKeyed(queues, key)
	if !found {
		o.deps.Log.Global().Info(op, "refused {what} of a repository that checks no production", dlog.Context{
			"repo": string(key), "repository": repository.Dir, "what": what, "arm": ArmProductionChecksOff,
		})
		return checkedQueue{}, nil, refuse(ArmProductionChecksOff, "", "the repository %s turns no production checks on", repository.Dir)
	}
	return q, fields, nil
}

// PauseProduction implements Orchestrator.
func (o *orchestrator) PauseProduction(ctx context.Context, scope RepositoryScope) (ProductionPaused, error) {
	log := o.deps.Log.Global()
	q, fields, err := o.productionQueueOf(ctx, opPauseProduction, "a production pause", scope)
	if err != nil {
		return ProductionPaused{}, err
	}
	mediator, hasMediator, err := o.deps.DB.LeadOf(ctx, wsm.SpaceRepository, q.repository.ID)
	if err != nil {
		log.Error(opPauseProduction, "could not read the repository's production mediator; nothing is paused", withField(fields, "error", err.Error()))
		return ProductionPaused{}, err
	}
	var (
		dropped []wsm.ProductionCheck
		retired []error
	)
	o.underProductionLock(q.key, func() {
		dropped, err = o.deps.DB.PauseProduction(ctx, q.key, o.deps.Now())
		if err != nil || !hasMediator {
			return
		}
		retired = o.retireHeldBriefs(ctx, mediator.Workspace, dropped, fields)
	})
	if errors.Is(err, wsm.ErrProductionPaused) {
		log.Info(opPauseProduction, "refused a pause of production checks already paused", fields)
		return ProductionPaused{}, refuse(ArmAlreadyPaused, "", "the repository's production checks are already paused")
	}
	if err != nil {
		log.Error(opPauseProduction, "could not pause the repository's production checks; nothing is paused", withField(fields, "error", err.Error()))
		return ProductionPaused{}, err
	}
	for range dropped {
		o.deps.Meter.ObserveProductionCheck(ProductionCheckPaused, 0)
	}
	out := ProductionPaused{Dropped: len(dropped)}
	fields = withField(fields, "dropped_spans", len(dropped))
	if hasMediator {
		fields = withField(fields, "mediator", string(mediator.Workspace))
		// ONLY A DROPPED SPAN'S OWN TURN IS ENDED: the repository's lead also
		// runs the user's turns, and the user's prompt is what paused it
		// (ruling B33).
		running := false
		for _, c := range dropped {
			if c.Turn == "" {
				continue
			}
			ended, err := o.deps.InterruptTurnOf(ctx, mediator.Workspace, c.Turn)
			if err != nil {
				o.mediationFailedUnder(ctx, opPauseProduction, withField(fields, "turn", string(c.Turn)), logsite.Msg("the production checks are paused, but the production mediator's running turn could not be interrupted"), err)
				return out, fmt.Errorf("merge: the production checks are paused, but the production mediator's turn could not be interrupted: %w", err)
			}
			running = running || ended
		}
		if running {
			out.Interrupted = mediator.Workspace
		}
		fields = withField(fields, "interrupted", running)
		// THE PAUSE TURNS THE LEAD'S OWN COMPACTION OFF, and the resume back on
		// (ruling B33), so the user's conversation with it is never
		// summarized under them.
		if err := o.deps.DeployChecks.SetAutoCompaction(ctx, mediator.Workspace, true); err != nil {
			o.mediationFailedUnder(ctx, opPauseProduction, fields, logsite.Msg("the production checks are paused, but the lead's auto-compaction could not be turned off"), err)
			return out, fmt.Errorf("merge: the production checks are paused, but the lead's auto-compaction could not be turned off: %w", err)
		}
	}
	if err := errors.Join(retired...); err != nil {
		return out, fmt.Errorf("merge: the production checks are paused, but a span brief held for the mediator could not be retired: %w", err)
	}
	log.Info(opPauseProduction, "paused the repository's production checks: its undecided spans are dropped and its mediator is told none", fields)
	return out, nil
}

// retireHeldBriefs retires every brief of DROPPED still held in mediator
// WS's prompt queue, so none starts a turn after the pause. A brief already
// delivered is left to the interrupt. It answers each failure, recorded at
// ERROR.
func (o *orchestrator) retireHeldBriefs(ctx context.Context, ws ids.WorkspaceID, dropped []wsm.ProductionCheck, fields dlog.Context) []error {
	var errs []error
	for _, c := range dropped {
		if c.Turn == "" {
			continue
		}
		span := withField(withField(fields, "turn", string(c.Turn)), "span_until", c.Until.UTC().Format(time.RFC3339Nano))
		retired, err := o.deps.Queue.Supersede(ctx, ws, c.Turn)
		if err != nil {
			o.mediationFailedUnder(ctx, opPauseProduction, span, logsite.Msg("a span brief held for the production mediator could not be retired at the pause; it may still start a turn, whose decisions are refused"), err)
			errs = append(errs, err)
			continue
		}
		o.deps.Log.Global().Info(opPauseProduction, "settled the brief of a span the pause dropped", withField(span, "retired_unsent", retired))
	}
	return errs
}

// ResumeProduction implements Orchestrator.
func (o *orchestrator) ResumeProduction(ctx context.Context, scope RepositoryScope) error {
	log := o.deps.Log.Global()
	q, fields, err := o.productionQueueOf(ctx, opResumeProduction, "a production resume", scope)
	if err != nil {
		return err
	}
	err = o.deps.DB.ResumeProduction(ctx, q.key, o.deps.Now())
	if errors.Is(err, wsm.ErrProductionNotPaused) {
		log.Info(opResumeProduction, "refused a resume of production checks that are not paused", fields)
		return refuse(ArmNotPaused, "", "the repository's production checks are not paused")
	}
	if err != nil {
		log.Error(opResumeProduction, "could not resume the repository's production checks; they stay paused", withField(fields, "error", err.Error()))
		return err
	}
	lead, hasLead, err := o.deps.DB.LeadOf(ctx, wsm.SpaceRepository, q.repository.ID)
	if err != nil {
		log.Error(opResumeProduction, "resumed the repository's production checks, but could not read its lead to turn its auto-compaction back on", withField(fields, "error", err.Error()))
		return err
	}
	if hasLead {
		if err := o.deps.DeployChecks.SetAutoCompaction(ctx, lead.Workspace, false); err != nil {
			log.Error(opResumeProduction, "resumed the repository's production checks, but could not turn its lead's auto-compaction back on", withField(withField(fields, "lead", string(lead.Workspace)), "error", err.Error()))
			return err
		}
	}
	log.Info(opResumeProduction, "resumed the repository's production checks: they start again at the first landing after now", fields)
	return nil
}

// refuseWhilePaused refuses production mediator WS's ACTION while REPO's
// checks are paused, answering nil while they run.
func (o *orchestrator) refuseWhilePaused(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID, action string, fields dlog.Context) error {
	pause, err := o.deps.DB.ProductionPauseOf(ctx, repo)
	if err != nil {
		o.deps.Log.Global().Error(opProduction, "could not read whether the production checks are paused", withField(withField(fields, "action", action), "error", err.Error()))
		return err
	}
	if !pause.Paused {
		return nil
	}
	o.deps.Log.Global().Info(opProduction, "refused a production mediator's action while its repository's production checks are paused", withField(withField(fields, "action", action), "paused_since", pause.Since.UTC().Format(time.RFC3339Nano)))
	return refuse(ArmProductionPaused, ws, "the repository's production checks are paused: decide and fold nothing until they are resumed")
}

// ProductionStanding is one repository's production checks as the topbar's
// production-checks chip draws them.
type ProductionStanding struct {
	// On reports that the repository's lifecycle config turns production
	// checks on; nothing else is set when it is false.
	On bool
	// Paused reports that the checks are paused.
	Paused bool
	// Mediator is the repository's production mediator, empty while none is
	// made yet.
	Mediator ids.WorkspaceID
	// Dir is the repository's main checkout, which the chip's click names.
	Dir string
}

// ProductionStandings implements Orchestrator: the standing of every
// registered repository that checks its production, by repository, in one
// pass over the registered queues. A repository absent from the answer checks
// no production.
func (o *orchestrator) ProductionStandings(ctx context.Context) (map[ids.RepoID]ProductionStanding, error) {
	const op = "daemon.merge.production_standing"
	queues, err := o.productionQueues(ctx, op)
	if err != nil {
		o.deps.Log.Global().Error(op, "could not list the repositories that check their production", dlog.Context{"error": err.Error()})
		return nil, err
	}
	out := make(map[ids.RepoID]ProductionStanding, len(queues))
	for _, q := range queues {
		fields := dlog.Context{"repo": string(q.key), "repository": q.repository.Dir}
		pause, err := o.deps.DB.ProductionPauseOf(ctx, q.key)
		if err != nil {
			o.deps.Log.Global().Error(op, "could not read whether the repository's production checks are paused", withField(fields, "error", err.Error()))
			return nil, err
		}
		mediator, _, err := o.deps.DB.LeadOf(ctx, wsm.SpaceRepository, q.repository.ID)
		if err != nil {
			o.deps.Log.Global().Error(op, "could not read the repository's production mediator", withField(fields, "error", err.Error()))
			return nil, err
		}
		out[q.repository.ID] = ProductionStanding{On: true, Paused: pause.Paused, Mediator: mediator.Workspace, Dir: q.repository.Dir}
	}
	return out, nil
}

// opPauseForUser is the operation of the pause the user's prompt to a
// repository's lead runs.
const opPauseForUser = "daemon.merge.pause_production_for_user"

// PauseProductionForUser implements Orchestrator: the user's prompt to WS,
// when WS is its repository's lead, pauses that repository's production
// checks, and the pause turns the lead's auto-compaction off (ruling B33), so
// a production check never briefs, and its compaction never summarizes, the
// conversation the user holds with it. A workspace that leads no repository
// pauses nothing. Checks already paused, and a repository whose config turns
// them off, are answered as done: nothing is owed to pause. Any other failure
// is answered.
func (o *orchestrator) PauseProductionForUser(ctx context.Context, ws ids.WorkspaceID) error {
	repo, isLead, err := o.deps.DB.LeadRepoOf(ctx, wsm.SpaceRepository, ws)
	if err != nil || !isLead {
		return err
	}
	paused, err := o.PauseProduction(ctx, RepositoryScope{ID: repo})
	if refusal, ok := Refused(err); ok && (refusal.Arm == ArmAlreadyPaused || refusal.Arm == ArmProductionChecksOff) {
		o.deps.Log.Global().Debug(opPauseForUser, "the user's prompt to the repository's lead found its production checks paused or off; nothing more is paused", dlog.Context{"repository": string(repo), "lead": string(ws), "arm": refusal.Arm})
		return nil
	}
	if err != nil {
		return err
	}
	o.deps.Log.Global().Info(opPauseForUser, "the user's prompt to the repository's lead paused its production checks and its auto-compaction", dlog.Context{
		"repository": string(repo), "lead": string(ws), "dropped_spans": paused.Dropped, "interrupted": string(paused.Interrupted)})
	return nil
}

// ProductionPauseOfLead implements Orchestrator: the production checks' pause
// of the repository WS leads, that repository's queue key, and whether WS
// leads its repository.
func (o *orchestrator) ProductionPauseOfLead(ctx context.Context, ws ids.WorkspaceID) (wsm.ProductionPause, wsm.RepoKey, bool, error) {
	key, isLead, err := o.queueOfLead(ctx, wsm.SpaceRepository, ws)
	if err != nil || !isLead {
		return wsm.ProductionPause{}, "", false, err
	}
	pause, err := o.deps.DB.ProductionPauseOf(ctx, key)
	return pause, key, true, err
}
