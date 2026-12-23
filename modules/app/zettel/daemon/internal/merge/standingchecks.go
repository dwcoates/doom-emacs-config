package merge

import (
	"context"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
	repoconfigv1 "zettel/proto/repoconfig/v1"
)

// THE STANDING MEDIATORS. The merge queue lead (owner rulings, 2026-11-17):
// a repository
// whose queue checks its deploys keeps ONE workspace across every deploy,
// never one per check: it checks each deploy, backlogged; fixes what it
// dispatches itself, in sight in its repository's section; and settles an
// escalation with the user. Its conversation carries what the earlier checks
// found, fixed and settled, and is never cleared, only compacted: when a
// remediation's deploy starts, the compaction is owed to its session's next
// start and the session ended (compactLeadAfterRemediation); after a
// quiet check, only past QuietCheckCompactionTokens, it is compacted at once
// (compactLead). It stays open and warm
// (wsm.Workspace.Lead). The daemon makes it only for a queue
// that has none, and reopens it when the user closed it.

// leadRole is what tells one checking lead from the other: the one
// engine checks and briefs both (docs/investigations/
// 2026-11-23-production-mediator-plan.md), and every way they differ is a
// field here, never a branch on the lead's kind.
type leadRole struct {
	// role is the kind of space the checking lead leads (wsm.Workspace.Leads):
	// the merge queue, or the repository itself (ruling B16).
	role wsm.SpaceKind
	// agent is the section of a repository's lifecycle config that says how
	// the role's lead runs, nil when the role's checks are off.
	agent func(*repoconfigv1.LifecycleConfig) (*repoconfigv1.LeadAgent, bool)
	// made is whether the checks make the lead when the repository has none:
	// the merge queue's lead. The repository's lead is registered with its
	// repository, so a repository with none is a broken store, never a lead
	// to make.
	made bool
	// ownWorktree is whether the lead works in a worktree of its own, brought
	// to the main branch's tip before each brief (Refresh). The repository's
	// lead works in the main checkout itself (ruling B34), which the queue's
	// landings move.
	ownWorktree bool
	// configured is whether the repository's lifecycle config picks the
	// lead's model and effort before each brief. The repository's lead is the
	// workspace the user talks to, so the model and effort the user picked for
	// it stand.
	configured bool
	// keptInSight is whether the lead is shown for every brief and whenever
	// it is backlogged (owner ruling, 2026-11-19): the merge queue's. Whether
	// the repository's lead may be backlogged is the owner's to rule, so the
	// checks never show it.
	keptInSight bool
}

// deployRole is the merge queue lead's: it checks each landing and holds the
// queue until it decides.
var deployRole = leadRole{
	role: wsm.SpaceMergeQueue,
	agent: func(cfg *repoconfigv1.LifecycleConfig) (*repoconfigv1.LeadAgent, bool) {
		return cfg.GetDeployChecks().GetAgent(), cfg.GetDeployChecks() != nil
	},
	made:        true,
	ownWorktree: true,
	configured:  true,
	keptInSight: true,
}

// productionRole is the repository's lead's: it reviews the span between
// landings and dispatches children, holding nothing (ruling B16).
var productionRole = leadRole{
	role: wsm.SpaceRepository,
	agent: func(cfg *repoconfigv1.LifecycleConfig) (*repoconfigv1.LeadAgent, bool) {
		return cfg.GetProductionChecks().GetAgent(), cfg.GetProductionChecks() != nil
	},
}

// standingRoles is every standing lead's role.
var standingRoles = []leadRole{deployRole, productionRole}

// roleFields is FIELDS naming R's role.
func (r leadRole) roleFields(fields dlog.Context) dlog.Context {
	return withField(fields, "role", string(r.role))
}

// queueLeadKey names one queue's standing lead in one role, the key its
// finding or making is serialized under.
type queueLeadKey struct {
	role wsm.SpaceKind
	repo wsm.RepoKey
}

// standing is a queue's lead, as a check finds it.
type standing struct {
	ws ids.WorkspaceID
	// briefed is whether it was prompted as the lead before.
	briefed bool
}

// THE MEDIATOR IS SERVED WHERE ITS ROUND RUNS. A round of a queue's check,
// and the pass's keeping its lead shown and taking up its remediation
// finish, touch the recorded lead only on the daemon that serves its
// workspace now: the workspace verbs refuse it anywhere else
// (not_yet_adopted on a successor still adopting it, transferring_away on the
// daemon that handed it on). The edge on which a daemon comes to serve the
// lead runs the pass again (checkAdopted, ServingWidened), so no wait,
// retry or timer stands between a handover and the round (2026-11-24 03:34Z:
// a successor serving the queues from its first adoption ran a round on a
// lead it was still adopting, the refresh was refused not_yet_adopted,
// and the check was escalated to the user as one that could not run).

// leadStanding answers queue REPO's recorded lead in role R and this
// daemon's serving standing of it; a queue with none recorded answers no
// lead, served, since one made here (makeLead) is owned from its
// creation. A failed read is answered.
func (o *orchestrator) leadStanding(ctx context.Context, r leadRole, repo wsm.RepoKey) (ids.WorkspaceID, ServingStanding, error) {
	recorded, found, err := o.leadOfQueue(ctx, r.role, repo)
	if err != nil || !found {
		return "", ServedHere, err
	}
	standing, err := o.deps.Standing.ServingStanding(recorded.Workspace)
	if err != nil {
		return recorded.Workspace, ServedHere, fmt.Errorf("merge: the serving standing of the %s lead %s: %w", r.role, recorded.Workspace, err)
	}
	return recorded.Workspace, standing, nil
}

// checkAdopted runs the deploy check pass when WS, a workspace this daemon has
// just come to serve (AdoptWorkspace, called after its standing turned
// owned), is a queue's recorded merge queue lead or a remediation finish's
// workspace: the pass then runs the rounds and takes up the finish it passed
// over while WS was not served here (Check's gate). Any other workspace's
// adoption runs no pass. A failed read is recorded, and the round waits for
// the queue's next pass.
//
// THE PASS OUTLIVES THE ADOPTION'S CALLER: the rpc an adoption answers may
// end before the pass does, and the pass is bounded by the deploy check's
// lifetime (enterDeployCheck), which the daemon's exit cuts.
func (o *orchestrator) checkAdopted(ctx context.Context, ws ids.WorkspaceID) {
	fields := dlog.Context{"workspace": string(ws)}
	var (
		repo   wsm.RepoKey
		isLead bool
	)
	for _, r := range standingRoles {
		var err error
		repo, isLead, err = o.queueOfLead(ctx, r.role, ws)
		if err != nil {
			o.deployCheckFailed(ctx, r.roleFields(fields), logsite.Msg("could not read whether the adopted workspace is a lead; a round its adoption owes waits for the queue's next pass"), err)
			return
		}
		if isLead {
			fields = r.roleFields(fields)
			break
		}
	}
	if !isLead {
		finish, err := o.deps.DB.RemediationFinishOf(ctx, ws)
		if err != nil {
			o.deployCheckFailed(ctx, fields, logsite.Msg("could not read whether the adopted workspace has a remediation finish; a finish its adoption owes waits for the queue's next pass"), err)
			return
		}
		if finish == nil {
			return
		}
		repo = finish.Repo
		// A remediation finish is the merge queue lead's work.
		fields = deployRole.roleFields(fields)
	}
	o.deps.Log.Global().Info(opDeployCheck, "this daemon adopted a lead; the deploy check pass runs what it passed over while the lead was not served here", withField(fields, "repo", string(repo)))
	o.checkAgain(context.WithoutCancel(ctx))
}

// ServingWidened implements Orchestrator: this daemon came to serve
// workspaces no adoption of its own told it of (rollout.MergeMover), so the
// deploy check pass runs again for every round it passed over while their
// leads were not served here (Check's gate).
func (o *orchestrator) ServingWidened(ctx context.Context) {
	o.deps.Log.Global().Info(opDeployCheck, "this daemon serves workspaces it did not adopt one by one; the deploy check pass runs what it passed over while their leads were not served here", nil)
	o.checkAgain(context.WithoutCancel(ctx))
}

// leadOf answers queue Q's standing lead in role R: the one
// recorded, reopened when it was closed, or one made and recorded when the
// queue has none (or the one recorded is gone from the registry).
func (o *orchestrator) leadOf(ctx context.Context, r leadRole, q checkedQueue, fields dlog.Context) (standing, error) {
	defer o.leadLocks.Lock(queueLeadKey{role: r.role, repo: q.key})()
	fields = r.roleFields(fields)
	recorded, found, err := o.deps.DB.LeadOf(ctx, r.role, q.repository.ID)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the queue's lead", withField(fields, "error", err.Error()))
		return standing{}, err
	}
	if found {
		record, err := o.deps.DB.Workspace(ctx, recorded.Workspace)
		switch {
		case errors.Is(err, wsm.ErrNotFound):
			o.deps.Log.Global().Info(opDeployCheck, "the lead is gone from the registry; a new one is made", withField(fields, "gone", string(recorded.Workspace)))
		case err != nil:
			o.deps.Log.Global().Error(opDeployCheck, "could not read the lead", withField(withField(fields, "workspace", string(recorded.Workspace)), "error", err.Error()))
			return standing{}, err
		case record.Finished:
			if err := o.deps.DeployChecks.Reopen(ctx, recorded.Workspace); err != nil {
				o.deps.Log.Global().Error(opDeployCheck, "the lead could not be reopened", withField(withField(fields, "workspace", string(recorded.Workspace)), "error", err.Error()))
				return standing{}, fmt.Errorf("merge: reopen the %s lead %s: %w", r.role, recorded.Workspace, err)
			}
			o.deps.Log.Global().Info(opDeployCheck, "reopened the lead", withField(fields, "workspace", string(recorded.Workspace)))
			return standing{ws: recorded.Workspace, briefed: recorded.Briefed}, nil
		default:
			return standing{ws: recorded.Workspace, briefed: recorded.Briefed}, nil
		}
	}
	made, err := o.makeLead(ctx, r, q, fields)
	if err != nil {
		return standing{}, err
	}
	return standing{ws: made}, nil
}

// makeLead makes queue Q's lead in role R and records it, which its
// session's landing reads and which makes its finish the daemon's to land,
// whichever brief it works.
func (o *orchestrator) makeLead(ctx context.Context, r leadRole, q checkedQueue, fields dlog.Context) (ids.WorkspaceID, error) {
	fields = r.roleFields(fields)
	if !r.made {
		err := fmt.Errorf("merge: repository %s has no %s lead: %w", q.key, r.role, wsm.ErrNoRepositoryLead)
		o.deps.Log.Global().Error(opDeployCheck, "the repository has no lead of its own space, which its registration makes; its checks wait", withField(fields, "error", err.Error()))
		return "", err
	}
	fields = withField(fields, "name", wsm.MergeQueueLeadName)
	agent, _ := r.agent(q.config)
	made, err := o.deps.DeployChecks.CreateLead(ctx, q.repository.Dir, agent)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "the lead could not be made", withField(fields, "error", err.Error()))
		return "", fmt.Errorf("merge: make the %s lead %s: %w", r.role, wsm.MergeQueueLeadName, err)
	}
	fields = withField(fields, "workspace", string(made.ID))
	if err := o.deps.DB.RecordMergeQueueLead(ctx, q.key, made.ID); err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "the lead was made but could not be recorded", withField(fields, "error", err.Error()))
		return "", fmt.Errorf("merge: record the %s lead %s: %w", r.role, made.ID, err)
	}
	o.deps.Log.Global().Info(opDeployCheck, "made the queue's lead", fields)
	return made.ID, nil
}

// readyLead answers queue Q's lead in role R ready to be briefed: its
// worktree at the main branch's tip (Refresh), on the model and effort its
// repository configures, and shown, since it stands in sight for good (owner
// ruling, 2026-11-19).
func (o *orchestrator) readyLead(ctx context.Context, r leadRole, q checkedQueue, fields dlog.Context) (standing, error) {
	lead, err := o.leadOf(ctx, r, q, fields)
	if err != nil {
		return standing{}, err
	}
	fields = withField(r.roleFields(fields), "lead", string(lead.ws))
	if r.ownWorktree {
		if err := o.deps.DeployChecks.Refresh(ctx, lead.ws); err != nil {
			o.deployCheckFailed(ctx, fields, logsite.Msg("the lead's worktree could not be brought to the main branch's tip; it is not briefed"), err)
			return standing{}, fmt.Errorf("merge: refresh the %s lead %s: %w", r.role, lead.ws, err)
		}
	}
	// THE MEDIATOR IS RECORDED BEFORE ITS MODEL AND EFFORT ARE PICKED, and so
	// before the brief's delivery brings its session up at the pick: the
	// session's landing reads the record.
	if r.configured {
		agent, _ := r.agent(q.config)
		if err := o.deps.DeployChecks.SetLeadAgent(ctx, lead.ws, agent); err != nil {
			o.deployCheckFailed(ctx, fields, logsite.Msg("the lead's model and effort could not be set; it is not briefed"), err)
			return standing{}, fmt.Errorf("merge: set the %s lead %s's model and effort: %w", r.role, lead.ws, err)
		}
	}
	if err := o.show(ctx, r, lead, fields); err != nil {
		return standing{}, err
	}
	return lead, nil
}

// showLead answers queue Q's lead in role R shown and nothing else
// readied: the lead that escalated in its own turn is mid-turn, so its
// worktree holds its work and its effort is set (escalate).
func (o *orchestrator) showLead(ctx context.Context, r leadRole, q checkedQueue, fields dlog.Context) (standing, error) {
	lead, err := o.leadOf(ctx, r, q, fields)
	if err != nil {
		return standing{}, err
	}
	if err := o.show(ctx, r, lead, withField(r.roleFields(fields), "lead", string(lead.ws))); err != nil {
		return standing{}, err
	}
	return lead, nil
}

// show puts MEDIATOR, of role R, in sight for its brief, recording a failure
// at ERROR.
func (o *orchestrator) show(ctx context.Context, r leadRole, lead standing, fields dlog.Context) error {
	if !r.keptInSight {
		return nil
	}
	if err := o.deps.DeployChecks.Resume(ctx, lead.ws); err != nil {
		o.deployCheckFailed(ctx, r.roleFields(fields), logsite.Msg("the lead could not be shown for its brief; it is not briefed"), err)
		return fmt.Errorf("merge: show the %s lead %s: %w", r.role, lead.ws, err)
	}
	return nil
}

// keepLeadShown shows queue Q's lead in role R whenever it is
// backlogged: it stands in its repository's section for good (owner ruling,
// 2026-11-19, replacing 2026-11-17's sight only while at work), so a lead
// an earlier build hid, or the user hid, is shown again by the next pass.
func (o *orchestrator) keepLeadShown(ctx context.Context, r leadRole, q checkedQueue) {
	if !r.keptInSight {
		return
	}
	fields := r.roleFields(dlog.Context{"repo": string(q.key)})
	recorded, found, err := o.deps.DB.LeadOf(ctx, r.role, q.repository.ID)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the lead to keep it shown", withField(fields, "error", err.Error()))
		return
	}
	if !found {
		return
	}
	lead := recorded.Workspace
	fields = withField(fields, "lead", string(lead))
	record, err := o.deps.DB.Workspace(ctx, lead)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the lead's workspace to keep it shown", withField(fields, "error", err.Error()))
		return
	}
	if !record.Backlogged {
		return
	}
	if err := o.deps.DeployChecks.Resume(ctx, lead); err != nil {
		// THE GATE PASSED (Check), BUT THE MEDIATOR MAY BE HANDED AWAY
		// SINCE: a refusal on its standing is the daemon that serves it next
		// to keep it shown.
		if o.refusedOnStanding(fields, "keeping the backlogged lead shown", err) {
			return
		}
		o.deps.Log.Global().Error(opDeployCheck, "the backlogged lead could not be shown", withField(fields, "error", err.Error()))
		return
	}
	o.deps.Log.Global().Info(opDeployCheck, "showed the backlogged lead; it stands in its repository's section for good", fields)
}

// markBriefed records queue Q's lead in role R briefed, once its first
// brief is submitted. A failure is recorded and left: the next brief states
// its work in full again, which is no harm.
func (o *orchestrator) markBriefed(ctx context.Context, r leadRole, q checkedQueue, fields dlog.Context) {
	if err := o.deps.DB.MarkLeadBriefed(ctx, r.role, q.repository.ID); err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "the lead was briefed but could not be recorded so; its next brief states its work in full again", withField(r.roleFields(fields), "error", err.Error()))
	}
}

// QuietCheckCompactionTokens is the context, in tokens, past which a check
// that approved a deploy with nothing to fix compacts the lead (owner
// ruling, 2026-11-20). A check that fixed or escalated something compacts it
// whatever its context (compactLeadAfterRemediation).
const QuietCheckCompactionTokens = 200_000

// noteQuietCheck compacts queue Q's lead after a check that ended with no
// dispatch and no escalation only when its context passed
// QuietCheckCompactionTokens: an approval that changed nothing leaves the
// conversation warm for the next brief.
func (o *orchestrator) noteQuietCheck(ctx context.Context, q wsm.RepoKey, fields dlog.Context) {
	recorded, found, err := o.leadOfQueue(ctx, wsm.SpaceMergeQueue, q)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the merge queue lead to size its context; it is not compacted", withField(fields, "error", err.Error()))
		return
	}
	if !found {
		return
	}
	tokens, err := o.deps.DeployChecks.ContextTokens(recorded.Workspace)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the merge queue lead's context; it is not compacted", withField(fields, "error", err.Error()))
		return
	}
	fields = withField(withField(fields, "context_tokens", tokens), "bound", QuietCheckCompactionTokens)
	if tokens <= QuietCheckCompactionTokens {
		o.deps.Log.Global().Info(opDeployCheck, "the quiet check left the lead's context within its bound; it is not compacted", fields)
		return
	}
	o.compactLead(ctx, q, "the lead's context passed its bound after a quiet check", fields)
}

// compactLeadAfterRemediation owes queue Q's lead's compaction to
// its session's next start as a remediation or an escalation's fix deploys
// (owner ruling, 2026-11-20): its work is concluded, so its conversation is
// carried over as a summary. Its session is ended and none started
// (DeployChecks.OweCompaction): the rollout beside it hands the lead to
// a successor about 30s in, which cut every compacting start (the summarizer
// takes about 70s) and logged three false errors (2026-11-22 17:30:34). The
// next start compacts it: the successor's bring-up after a handover, or the
// next brief's when the deploy replaces no daemon. It runs inline, since it
// runs no summarizer, and its caller tells the rollout of the landing only
// after it, on CTX, the deploy check's lifetime.
func (o *orchestrator) compactLeadAfterRemediation(ctx context.Context, q wsm.RepoKey, fields dlog.Context) {
	recorded, found, err := o.leadOfQueue(ctx, wsm.SpaceMergeQueue, q)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the merge queue lead to compact; it is not compacted", withField(fields, "error", err.Error()))
		return
	}
	if !found {
		return
	}
	fields = withField(withField(fields, "workspace", string(recorded.Workspace)), "why", "the lead's remediation concluded and its deploy starts")
	started := o.deps.Now()
	owed, err := o.deps.DeployChecks.OweCompaction(ctx, recorded.Workspace)
	o.deps.Meter.ObserveLeadCompaction(leadOwedCompactionOutcome(owed, err), o.deps.Now().Sub(started))
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "the merge queue lead's compaction could not be owed to its next start", withField(fields, "error", err.Error()))
		return
	}
	o.deps.Log.Global().Info(opDeployCheck, "owed the merge queue lead's compaction to its next start", withField(fields, "owed", owed))
}

// compactLead compacts queue Q's lead by Haiku NOW (owner ruling,
// 2026-11-17): a conversation is never cleared, only compacted, and never left for
// a later check to wait on. WHY says what called for it. It serves a quiet
// check past its bound, beside which no rollout runs to hand the lead to
// a successor mid-start (compactLeadAfterRemediation owes it instead). A quiet
// check's approving turn may still be ending: a turn under way is never cut,
// and its next start compacts it (workspace.CompactDeployCheck). The
// compaction runs off the decision's path, under the deploy check's lifetime,
// since it takes a summarizer's run.
func (o *orchestrator) compactLead(ctx context.Context, q wsm.RepoKey, why string, fields dlog.Context) {
	recorded, found, err := o.leadOfQueue(ctx, wsm.SpaceMergeQueue, q)
	if err != nil {
		o.deps.Log.Global().Error(opDeployCheck, "could not read the merge queue lead to compact; it is not compacted", withField(fields, "error", err.Error()))
		return
	}
	if !found {
		return
	}
	fields = withField(withField(fields, "workspace", string(recorded.Workspace)), "why", why)
	compact := func(ctx context.Context) {
		started := o.deps.Now()
		compacted, err := o.deps.DeployChecks.Compact(ctx, recorded.Workspace)
		o.deps.Meter.ObserveLeadCompaction(leadCompactionOutcome(compacted, err), o.deps.Now().Sub(started))
		if err != nil {
			o.deps.Log.Global().Error(opDeployCheck, "the merge queue lead could not be compacted", withField(fields, "error", err.Error()))
			return
		}
		o.deps.Log.Global().Info(opDeployCheck, "compacted the merge queue lead", withField(fields, "compacted", compacted))
	}
	life, leave, entered := o.enterDeployCheck()
	if !entered {
		o.deps.Log.Global().Info(opDeployCheck, deployCheckNotRun, fields)
		return
	}
	if !o.async {
		defer leave()
		compact(life)
		return
	}
	inflight.Go(func() {
		defer leave()
		compact(life)
	})
}

// A LEAD IS KEYED BY ITS REPOSITORY'S ID, the key of its stored kind, and a
// queue by its git common directory, which nothing stores a map of: the
// registered queues (registeredQueues) are the one map between the two.

// leadOfQueue answers the lead of KIND of the repository whose queue is keyed
// KEY, and whether it has one. A key no registered repository's queue has
// answers none.
func (o *orchestrator) leadOfQueue(ctx context.Context, kind wsm.SpaceKind, key wsm.RepoKey) (wsm.Lead, bool, error) {
	queues, err := o.registeredQueues(ctx, opDeployCheck)
	if err != nil {
		return wsm.Lead{}, false, err
	}
	q, found := queueKeyed(queues, key)
	if !found {
		return wsm.Lead{}, false, nil
	}
	return o.deps.DB.LeadOf(ctx, kind, q.repository.ID)
}

// queueOfLead answers the queue key of the repository WS leads as KIND, and
// whether WS leads one. A lead whose repository's queue is not registered is
// a failure, answered.
func (o *orchestrator) queueOfLead(ctx context.Context, kind wsm.SpaceKind, ws ids.WorkspaceID) (wsm.RepoKey, bool, error) {
	repo, isLead, err := o.deps.DB.LeadRepoOf(ctx, kind, ws)
	if err != nil || !isLead {
		return "", false, err
	}
	queues, err := o.registeredQueues(ctx, opDeployCheck)
	if err != nil {
		return "", false, err
	}
	for _, q := range queues {
		if q.repository.ID == repo {
			return q.key, true, nil
		}
	}
	return "", false, fmt.Errorf("merge: the repository %s workspace %s leads as its %s has no registered queue", repo, ws, kind)
}
