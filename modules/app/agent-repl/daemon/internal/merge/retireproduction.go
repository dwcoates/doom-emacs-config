package merge

import (
	"context"
	"errors"

	"agent-repld/internal/dlog"
	"agent-repld/internal/standdown"
	"agent-repld/internal/wsm"
)

// opRetireProduction is the operation every record of the production
// mediators' retirement carries.
const opRetireProduction = "daemon.merge.retire_production_mediators"

// RetireProductionMediators implements Orchestrator. Each recorded production
// mediator is retired in one store write (its children filed under the
// repository's lead, its record dropped) and then closed through the close
// every workspace takes, at its running turn's end when one runs. A failure
// is recorded at ERROR and the next mediator is retired; a mediator whose
// record stands is retired again whole by the next daemon's run.
func (o *orchestrator) RetireProductionMediators(ctx context.Context) {
	log := o.deps.Log.Global()
	recorded, err := o.deps.DB.RecordedProductionMediators(ctx)
	if standdown.CutShort(ctx, err) {
		log.Info(opRetireProduction, "the daemon stood down while reading the production mediators to retire; the next daemon retires them", dlog.Context{"cause": err.Error()})
		return
	}
	if err != nil {
		log.Error(opRetireProduction, "could not read the production mediators to retire; they stand until the next daemon retires them", dlog.Context{"error": err.Error()})
		return
	}
	for _, m := range recorded {
		o.retireProductionMediator(ctx, m)
	}
}

// retireProductionMediator retires one recorded production mediator.
func (o *orchestrator) retireProductionMediator(ctx context.Context, m wsm.RecordedProductionMediator) {
	log := o.deps.Log.Global()
	fields := dlog.Context{"repo": string(m.Repo), "mediator": string(m.Workspace)}
	lead, err := o.deps.DB.RetireProductionMediator(ctx, m.Workspace)
	if err != nil {
		log.Error(opRetireProduction, "could not retire the production mediator; it stands until the next daemon retires it", withField(fields, "error", err.Error()))
		return
	}
	fields = withField(fields, "lead", string(lead))
	if lead == m.Workspace {
		log.Info(opRetireProduction, "the production mediator was its repository's lead already; only its record is retired", fields)
		return
	}
	record, err := o.deps.DB.Workspace(ctx, m.Workspace)
	switch {
	case errors.Is(err, wsm.ErrNotFound):
		log.Info(opRetireProduction, "retired the production mediator's record; its workspace is gone from the registry", fields)
		return
	case err != nil:
		log.Error(opRetireProduction, "retired the production mediator's record and filed its children under the repository's lead, but could not read its workspace to close it", withField(fields, "error", err.Error()))
		return
	case record.Closed:
		log.Info(opRetireProduction, "retired the production mediator and filed its children under the repository's lead; its workspace was closed already", fields)
		return
	}
	waits, err := o.deps.DeployChecks.CloseSelf(ctx, m.Workspace)
	if err != nil {
		log.Error(opRetireProduction, "retired the production mediator and filed its children under the repository's lead, but could not close its workspace", withField(fields, "error", err.Error()))
		return
	}
	log.Info(opRetireProduction, "retired the production mediator: its children are the repository lead's, and its workspace closes", withField(fields, "waits_for_turn", waits))
}
