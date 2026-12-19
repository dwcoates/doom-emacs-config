package merge

import (
	"context"
	"fmt"
	"time"

	"agentrepl/logging/logsite"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/ctxend"
	"agent-repld/internal/dlog"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"
)

// THE MERGE'S DEPLOYING STAGE SPANS ITS DEPLOY'S CHECK (owner request,
// 2026-11-24). A landing whose deploy a deploy check is owed of leaves its
// run as its deploy starts (selfReload), but the queue shows it as deploying,
// at its front, from its deploying step's start until the check ends: the
// merge queue lead's approval, an escalation, a dispatch of what the deploy
// broke, or a release without the lead's word (a deploy that changed
// nothing, a quiet window, a repository that checks no deploys now). Its
// record is durable (wsm.DeployingMerge), since the deploy replaces the
// daemon that wrote it.
//
// THE RECORD HOLDS THE QUEUE'S HEAD (deployHold), TAKEN IN THE TEARDOWN'S
// OWN STEP. The teardown records it in the very write that takes its run's
// entry off the line (wsm.LeaveQueueDeploying), before it kicks the queue's
// pump, so no admission can come between the landing and its hold, and no
// reader ever meets the landing both in line and deploying. The check its deploy owes is owed only at the
// deploy's Building edge, asynchronously after the kick (2026-11-24: the pump
// admitted the next merge in that instant, and the sidebar kept it as the
// head while the landed merge's check ran). The record's stage
// (wsm.DeployingStage) ties it to the deploy that carries it, so only that
// deploy's check ends it, and its release ends it in the same write: the
// head is held at every instant from the teardown to that check's end.
//
// A LANDING WHOSE DEPLOY NEVER OWED ITS CHECK is deployed again once a daemon
// serves (DeployUncheckedLandings): the deploy its predecessor was asked for
// is not carried across a restart, and nothing else would end the hold. A
// remediation finish's hold is tied to its covering deploy the same way
// (wsm.RemediationFinish.Covered).
//
// THE STEP IS MEASURED ONCE (agentrepl_merge_step_seconds{step="deploying"}):
// at the check's end when the deploy is checked (closeDeploying), at the
// run's teardown otherwise (deployingExit.settle).

// deployingSpan is a run's stretch on its deploying step: when it began and
// when the run left it. Zero while the run never stood on the step.
type deployingSpan struct {
	began, left time.Time
}

// observeDeploying measures SPAN as the deploying step's, when the run stood
// on it.
func (o *orchestrator) observeDeploying(repository string, span deployingSpan) {
	if span.began.IsZero() {
		return
	}
	o.deps.Meter.ObserveMergeStep(repository, string(footer.StepDeploying), span.left.Sub(span.began))
}

// deployingExit is how a run's teardown settles its deploying step as the
// run leaves its line: a landing whose deploy its queue checks leaves its
// line recorded as still deploying (merge), in the one write that takes its
// entry off (wsm.LeaveQueueDeploying); any other run's step is measured
// once its exit is written (span).
type deployingExit struct {
	span  deployingSpan
	merge *wsm.DeployingMerge
}

// deployingExitOf takes the run's deploying step for its teardown, deciding
// whether it leaves its line still deploying. A record that cannot be made is
// recorded at ERROR, and the step is measured at the exit: the queue stops
// drawing the merge as its run ends, as before. It is read before the run
// leaves its line, while its queue entry still stands.
func (r *run) deployingExitOf(ctx context.Context, out outcome) deployingExit {
	const op = "daemon.merge.deploying"
	r.mu.Lock()
	span := r.deploying
	r.deploying = deployingSpan{}
	r.mu.Unlock()
	exit := deployingExit{span: span}
	if r.landingDeploy(ctx, out) != LandingDeployOwed || r.target.cfg.GetDeployChecks() == nil {
		return exit
	}
	m, err := r.deployingMerge(ctx, span)
	if err != nil {
		r.o.log(ctx, r.ws).Error(op, "could not read the landed merge to draw it deploying until its check ends; its deploying step is measured to its run's end", dlog.Context{
			"workspace": string(r.ws), "repo": string(r.repo), "lease": string(r.lease.ID), "error": err.Error()})
		return exit
	}
	exit.merge = &m
	return exit
}

// leave is the exit's write of the run's entry off its line with CAUSE: the
// one that records it deploying when it leaves still deploying, the plain
// removal otherwise.
func (e deployingExit) leave(ctx context.Context, r *run, cause string) error {
	if e.merge == nil {
		return r.o.deps.DB.RemoveMergeQueueEntry(ctx, r.repo, r.ws, cause)
	}
	replaced, err := r.o.deps.DB.LeaveQueueDeploying(ctx, *e.merge, cause)
	if err != nil {
		return err
	}
	// A LANDED MERGE STILL DEPLOYING HOLDS THE HEAD (deployHold), so no
	// later landing tears down beside it: one replaced is a broken
	// invariant, recorded at ERROR, and its stage is measured as superseded.
	fields := dlog.Context{"workspace": string(r.ws), "repo": string(r.repo), "lease": string(r.lease.ID)}
	if replaced != nil {
		r.o.log(ctx, r.ws).Error("daemon.merge.deploying", "a landing tore down while an earlier landed merge still deploying held its queue's head; the hold was broken", withField(withField(fields, "replaced", string(replaced.Workspace)), "replaced_stage", replaced.Stage.String()))
		r.o.closeDeploying(ctx, *replaced, DeployCheckSuperseded)
	}
	r.o.log(ctx, r.ws).Info("daemon.merge.deploying", "the landed merge left its line drawn deploying until its deploy's check ends", withField(withField(fields, "timed", e.merge.Timed), "deploying_since", e.merge.DeployingSince.UTC().Format(time.RFC3339Nano)))
	return nil
}

// settle ends the run's deploying step once its exit was written (LEFT): a
// merge that left still deploying is measured when its check ends
// (closeDeploying), any other step now. An exit that failed recorded no
// deploying merge, so its step is measured now too; the teardown records the
// failed exit.
func (e deployingExit) settle(r *run, left error) {
	if e.merge != nil && left == nil {
		return
	}
	r.o.observeDeploying(r.repoName, e.span)
}

// deployingMerge is the run's landing as its queue's merge still deploying:
// SPAN's start, or its teardown, untimed, when the run never saw the step
// begin. Its queue entry still stands (the teardown reads it before the run
// leaves its line), and an admitted head's clock is active; one that is not
// is a broken invariant, answered.
func (r *run) deployingMerge(ctx context.Context, span deployingSpan) (wsm.DeployingMerge, error) {
	entry, err := r.o.entryOf(ctx, r.repo, r.ws)
	if err != nil {
		return wsm.DeployingMerge{}, err
	}
	if entry.Clock.Phase != wsm.MergeClockActive {
		return wsm.DeployingMerge{}, fmt.Errorf("merge: the landing merge %s in %s stands on a %s clock, not an active one", r.ws, r.repo, entry.Clock.Phase)
	}
	record, err := r.o.deps.DB.Workspace(ctx, r.ws)
	if err != nil {
		return wsm.DeployingMerge{}, err
	}
	since, timed := span.began, true
	if since.IsZero() {
		since, timed = r.o.deps.Now(), false
	}
	return wsm.DeployingMerge{
		Repo: r.repo, Workspace: r.ws, Lease: r.lease.ID, Name: record.Name,
		Branch: r.subject.branch, TargetDir: r.subject.targetDir,
		ActiveSince: entry.Clock.Since, DeployingSince: since, Timed: timed,
	}, nil
}

// endDeployingMerge ends REPO's landed merge still deploying whose deploy
// owes the check that ended OUTCOME without being released (an escalation, a
// dispatch): its deploying step is measured to now. A merge a later deploy
// carries is left holding the head (wsm.DeployingChecked). A failure is
// recorded at ERROR: the merge holds the head until the check's release ends
// it in the release's own write (wsm.ReleaseDeployCheck).
func (o *orchestrator) endDeployingMerge(ctx context.Context, repo wsm.RepoKey, outcome string) {
	m, err := o.deps.DB.EndDeployingMerge(ctx, repo, wsm.DeployingChecked)
	if err != nil {
		o.deps.Log.Global().Error("daemon.merge.deploying", "could not end the landed merge's deploying stage as its check ended; it holds the head until the check is released", dlog.Context{
			"repo": string(repo), "outcome": outcome, "error": err.Error()})
		return
	}
	if m != nil {
		o.closeDeploying(ctx, *m, outcome)
	}
}

// endUncheckedDeploying ends REPO's landed merge still deploying once a
// deploy covered it, REPO checking no deploys now: that deploy owes it no
// check (OweDeployChecks), so nothing else would end its hold. One no deploy
// covered yet holds on: its deploy is still to commit. A queue whose merge
// ended is republished and kicked.
func (o *orchestrator) endUncheckedDeploying(ctx context.Context, repo wsm.RepoKey) error {
	m, err := o.deps.DB.EndDeployingMerge(ctx, repo, wsm.DeployingCovered)
	if err != nil || m == nil {
		return err
	}
	o.closeDeploying(ctx, *m, DeployCheckUnchecked)
	o.republishDeployCheck(ctx, repo)
	o.kick(repo)
	return nil
}

// DeployUncheckedLandings implements Orchestrator: every landing still
// waiting for a deploy that owes its check, read once this daemon serves --
// a landed merge still deploying not yet checked, or a remediation finish
// still deploying -- is deployed again (Trigger.Landed). The deploy a
// predecessor was asked for lives in that daemon only, so a restart between a
// landing and its deploy's check would leave the landing holding its queue's
// head with no deploy coming to cover and check it. A landing deployed
// already makes the deploy change nothing, which releases its check
// (ReleaseUnchangedDeploy). A read that fails is recorded at ERROR and
// answered: the landings hold their queues.
//
// IT RUNS INSIDE THE MEDIATION'S LIFETIME, as a pass does: the daemon's exit
// cuts it and waits for it before the state client closes, a cut read is
// recorded at INFO as a cut, never as a failure, and a daemon already
// stopping runs nothing (the daemon that serves next asks again).
func (o *orchestrator) DeployUncheckedLandings(ctx context.Context) error {
	const op = "daemon.merge.deploying"
	life, leave, entered := o.enterDeployCheck()
	if !entered {
		o.deps.Log.Global().Info(op, deployCheckNotRun, nil)
		return nil
	}
	defer leave()
	ctx, release := ctxend.WithLife(ctx, life)
	defer release()
	unchecked, err := o.deps.DB.UncheckedDeployingMerges(ctx)
	if err != nil {
		o.deployCheckFailedUnder(ctx, op, nil, logsite.Msg("could not read the landed merges whose deploy owes no check; they hold their queues' heads until a deploy checks them"), err)
		return err
	}
	finishes, err := o.deps.DB.RemediationFinishes(ctx)
	if err != nil {
		o.deployCheckFailedUnder(ctx, op, nil, logsite.Msg("could not read the remediation finishes whose deploy owes no check; they hold their queues until a deploy checks them"), err)
		return err
	}
	var landings []string
	for _, m := range unchecked {
		landings = append(landings, fmt.Sprintf("merge %s:%s:%s", m.Repo, m.Workspace, m.Stage))
	}
	for _, f := range finishes {
		if f.Step == wsm.RemediationDeploying {
			landings = append(landings, fmt.Sprintf("remediation %s:%s:covered=%v", f.Repo, f.Workspace, f.Covered))
		}
	}
	if len(landings) == 0 {
		return nil
	}
	o.deps.Log.Global().Info(op, "landings still deploying owe no check from a deploy; they are deployed again", dlog.Context{"landings": landings})
	o.deps.Rollout.Landed(ctx, nil)
	return nil
}

// closeDeploying measures M's deploying step, when its record is timed, to
// now, its check having ended OUTCOME.
func (o *orchestrator) closeDeploying(ctx context.Context, m wsm.DeployingMerge, outcome string) {
	took := o.deps.Now().Sub(m.DeployingSince)
	if m.Timed {
		o.deps.Meter.ObserveMergeStep(o.repositoryName(ctx, m.Repo), string(footer.StepDeploying), took)
	}
	o.deps.Log.Global().Info("daemon.merge.deploying", "the landed merge's deploying stage ended with its deploy's check", dlog.Context{
		"repo": string(m.Repo), "workspace": string(m.Workspace), "name": m.Name, "outcome": outcome, "timed": m.Timed, "seconds": took.Seconds()})
}

// deployingMember is M as the queue's status lists it: running, on its
// deploying step.
func deployingMember(m wsm.DeployingMerge) QueueMember {
	return QueueMember{Workspace: m.Workspace, Name: m.Name, Branch: m.Branch, Started: true, Step: footer.StepDeploying}
}

// rosterDeploying is M as the roster's queue draws it: its head, being worked
// on, its stages read from its ledger with its deploy stage live.
func (o *orchestrator) rosterDeploying(ctx context.Context, m wsm.DeployingMerge) (*sidebar.QueueEntry, error) {
	ledgers, err := o.deps.DB.MergeLedger(ctx, m.Workspace)
	if err != nil {
		return nil, err
	}
	var intervals []wsm.TabInterval
	for _, ledger := range ledgers {
		if ledger.Lease == m.Lease {
			intervals = ledger.Intervals
		}
	}
	stages, err := stagesOf(intervals, false, true)
	if err != nil {
		return nil, err
	}
	out := &sidebar.QueueEntry{
		Workspace: m.Workspace,
		Admitted:  true,
		Stages:    stages,
	}
	return out, nil
}

// deployingView is VIEW with its last deploy stage live again: the stage
// stands until the deploy's check ends.
func deployingView(view mergeView) mergeView {
	stages := append([]viewStage(nil), view.stages...)
	for i := len(stages) - 1; i >= 0; i-- {
		if stages[i].kind == TabDeploy {
			stages[i].state, stages[i].endedMS = stageLive, 0
			break
		}
	}
	return mergeView{stages: stages}
}

// deployingTabEntry is M as every merge's queue tab draws it, ahead of the
// line: merging, on its deploy tab since its deploying step began.
func (o *orchestrator) deployingTabEntry(ctx context.Context, m wsm.DeployingMerge) (*frontendv1.FeedMergeQueueEntry, error) {
	record, err := o.deps.DB.Workspace(ctx, m.Workspace)
	if err != nil {
		return nil, err
	}
	out := &frontendv1.FeedMergeQueueEntry{
		Workspace: &frontendv1.FeedMergeQueueWorkspace{Ref: &workspacev1.WorkspaceRef{Id: string(m.Workspace), Dir: record.Dir}},
		Label:     &frontendv1.FeedMergeQueueLabel{Text: m.Name},
		Status: &frontendv1.FeedMergeQueueEntry_Merging{Merging: &frontendv1.FeedMergeQueueMerging{
			ActiveTab: tabLabel(TabDeploy, 1), StageEnteredAtMs: m.DeployingSince.UnixMilli()}},
		Target: queueTarget(m.TargetDir),
	}
	return out, nil
}
