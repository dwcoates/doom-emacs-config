package merge

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"time"

	"agentrepl/logging/logsite"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/logsites"
	"agent-repld/internal/wsm"
)

// THE ON-DEMAND PRODUCTION RUN (agentrepl.v1.RunProductionCheck). A run tells
// a repository's production mediator, at once, everything production logged
// that the log-site tally still keeps, with no span before it to compare
// against, so every site that fired is listed. The mediator proposes its
// dispatches to the user and makes only those the user approves
// (DispatchApprovedProduction). A run owes no decision and changes no span,
// so nothing awaits its turn, and the pause, which stops only the span
// briefs, never refuses it.

const opRunProduction = "daemon.merge.run_production"

// BriefProductionRun tells the production mediator of an on-demand run.
const BriefProductionRun = "production-run"

// ProductionRunSitePath is where the site file of the run told at AT is
// written, in the queue's logs directory DIR, pruned with its other logs.
func ProductionRunSitePath(dir string, at time.Time) string {
	return filepath.Join(dir, fmt.Sprintf("production_run-%d.log", at.Unix()))
}

// RunProduction implements Orchestrator: the production mediator of the
// repository SCOPE names is made ready (made first when the repository has
// none) and handed the run's brief, behind any turn it is running. It
// answers the mediator told. A repository unknown, or one that checks no
// production, is refused.
func (o *orchestrator) RunProduction(ctx context.Context, scope RepositoryScope) (ids.WorkspaceID, error) {
	log := o.deps.Log.Global()
	q, fields, err := o.productionQueueOf(ctx, opRunProduction, "an on-demand production run", scope)
	if err != nil {
		return "", err
	}
	at := o.deps.Now()
	fields = withField(fields, "run_at", at.UTC().Format(time.RFC3339Nano))
	brief, err := o.productionRunBrief(ctx, q, at, fields)
	if err != nil {
		o.mediationFailedUnder(ctx, opRunProduction, fields, logsite.Msg("the on-demand production run's brief could not be composed; no run was started"), err)
		return "", err
	}
	mediator, err := o.readyMediator(ctx, productionRole, q, fields)
	if err != nil {
		return "", fmt.Errorf("merge: ready the production mediator for an on-demand run: %w", err)
	}
	fields = withField(fields, "mediator", string(mediator.ws))
	turn := wsm.NewTurnID()
	if _, err := o.submitCheckPrompt(ctx, mediator.ws, turn, brief, conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION); err != nil {
		o.mediationFailedUnder(ctx, opRunProduction, fields, logsite.Msg("the on-demand production run's brief could not be submitted; no run was started"), err)
		return "", err
	}
	if !mediator.briefed {
		o.markBriefed(ctx, productionRole, q, fields)
	}
	o.deps.Meter.ObserveProductionCheck(ProductionCheckRun, 0)
	log.Info(opRunProduction, "the production mediator was told of an on-demand run", withField(fields, "turn", string(turn)))
	return mediator.ws, nil
}

// productionRunBrief composes the brief of the run told at AT: the site file
// of everything the tally keeps up to AT, and the mediator's open children.
func (o *orchestrator) productionRunBrief(ctx context.Context, q checkedQueue, at time.Time, fields dlog.Context) (string, error) {
	sites, err := o.productionRunSites(ctx, q, at, fields)
	if err != nil {
		return "", err
	}
	path := ProductionRunSitePath(LogsDir(o.deps.StateDir), at)
	if err := writeLog(path, RenderProductionSites(sites, wsm.ProductionCheck{Since: sites.From, Until: at})); err != nil {
		return "", fmt.Errorf("merge: write the production run's site file: %w", err)
	}
	children, err := o.deps.DB.ProductionChildrenOf(ctx, q.key)
	if err != nil {
		return "", fmt.Errorf("merge: read the production children open at the run: %w", err)
	}
	nameRule, err := o.deps.Briefs(BriefNameRule, nil)
	if err != nil {
		return "", err
	}
	since := sites.From.UTC().Format(time.RFC3339)
	return o.deps.Briefs(BriefProductionRun, map[string]string{
		"name_rule":     nameRule,
		"window_since":  since,
		"window_until":  at.UTC().Format(time.RFC3339),
		"sites":         fmt.Sprint(len(sites.New)),
		"refired_sites": fmt.Sprint(len(sites.Refired)),
		"site_file":     path,
		"open_children": renderSpanChildren(o.childNames(ctx, children), children),
	})
}

// productionRunSites reads every warning and error site the tally keeps up
// to AT, with no span to compare against: every site that fired is listed
// as new, save those an open child owns, those of an ignored kind, and those
// whose fix landed after it last fired. A tally holding no row up to AT is
// told with no sites and the loss declared, recorded at WARN.
func (o *orchestrator) productionRunSites(ctx context.Context, q checkedQueue, at time.Time, fields dlog.Context) (ProductionSites, error) {
	baseline := "nothing: an on-demand run lists every site the tally keeps"
	window, err := o.deps.LogSites.Window(ctx, time.Time{}, at, "warn")
	if unrecorded := (*logsites.UnrecordedWindowError)(nil); errors.As(err, &unrecorded) {
		o.deps.Log.Global().Warn(opRunProduction, "the log-site tally keeps no row before the run; it is told to read the raw logs", withField(fields, "oldest_kept", unrecorded.Oldest.UTC().Format(time.RFC3339Nano)))
		return ProductionSites{Baseline: baseline, Unrecorded: true, OldestKept: unrecorded.Oldest, From: unrecorded.Oldest}, nil
	}
	if err != nil {
		return ProductionSites{}, fmt.Errorf("merge: read the log sites the tally keeps: %w", err)
	}
	out, err := o.diffQueueSites(ctx, q, window, at, nil)
	if err != nil {
		return ProductionSites{}, err
	}
	fixed, err := o.deps.DB.FixedSites(ctx, q.key)
	if err != nil {
		return ProductionSites{}, fmt.Errorf("merge: read the sites children fixed: %w", err)
	}
	out = leaveOutFixed(out, fixed)
	out.Baseline = baseline
	return out, nil
}

// leaveOutFixed moves out of SITES' new sites every one a child's fix (of
// FIXED) landed for after it last fired, counting it Fixed. A span's check
// reads such a site against the span before it; a run has none, so without
// this every site ever fixed would be listed as new.
func leaveOutFixed(sites ProductionSites, fixed []wsm.FixedSite) ProductionSites {
	landed := map[string]time.Time{}
	for _, f := range fixed {
		landed[f.Site] = f.LandedAt
	}
	kept := sites.New[:0:0]
	for _, site := range sites.New {
		if at, isFixed := landed[site.Key]; isFixed && !site.LastSeen.After(at) {
			sites.Fixed++
			continue
		}
		kept = append(kept, site)
	}
	sites.New = kept
	return sites
}
