package merge

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"agentrepl/logging/logsite"
	conversationv1 "agentrepl/proto/conversation/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/wsm"
)

// THE REMEDIATION'S FINISH (agentrepl.v1.FinishWorkspaceSuccess
// .landing_directly; owner ruling, 2026-11-14). A deploy mediator's
// `workspace finished` never joins the queue: THE FINISH HOLDS THE QUEUE
// ITSELF (owner ruling, 2026-11-22; deployHold), from its record until its
// deploy owes the chain's next check, whether or not a check is owed when it
// begins and whatever the mediator decides of that check meanwhile, and every
// merge running in the queue is suspended for it (holdForFinish). The
// daemon:
//
//  1. GATES: the full suite runs in the workspace's worktree, as the queue's
//     gate runs it, on a branch that holds the main branch's tip. A branch
//     behind the tip, or a failing suite, resumes the workspace to rebase or
//     fix and finish again, up to MaxFixAttempts failed gates; past it, the
//     chain is escalated to the user.
//  2. LANDS directly on the main branch: the merge, changelog line and
//     version tag bin/land-direct.sh makes.
//  3. DEPLOYS: the workspace is closed as a landed merge closes it, and the
//     rollout starts. Only the deploy that covers the finish's landing (at
//     its commit, wsm.CoverDeployingLandings) takes the hold on: the write
//     that owes its check moves the finish to deployed (wsm.OweMediation),
//     so the hold passes from the finish to that check with no instant
//     between, and a deploy that did not carry the fix leaves the finish
//     holding the queue; only the mediator's approval of the check releases
//     the queue.
//
// A FINISH NOTHING FINISHES ANY MORE IS ENDED (abandonFinish), never left
// holding the queue for nobody: a gate given up past MaxFixAttempts, and a
// mediator whose failed gate sent it back to fix and that stopped without
// finishing again (settleStoppedFix). An owed check is escalated to the user
// first, and holds the queue for them; with none owed the queue advances. A
// closed mediator's finish not yet deploying ends too (remediationClosed),
// and so does a finish deploying in a repository that checks no deploys,
// whose deploy owes no check there (endUncheckedDeploys). A CHAIN'S END NEVER
// ENDS A FINISH UNDER WAY (wsm.EndRemediationFinishesOf forgets only deployed
// ones): an approval of an earlier deploy leaves the fix's finish holding the
// queue.
//
// EACH STEP IS RECORDED BEFORE IT STARTS (wsm.RemediationFinish): the deploy
// restarts the daemon, and the one that serves after it carries on where the
// finish stood (resumeRemediationFinishes). A STEP THAT FAILS WITHOUT A CUT
// GOES BACK TO THE MEDIATOR (remediationStepFailed), never parks: nothing
// but a deploy restarts the daemon, and the deploy is what the finish owes.

// opRemediationFinish is the operation every remediation finish record is
// filed under.
const opRemediationFinish = "daemon.merge.deploy_remediation"

// The briefs a remediation finish resumes its workspace with.
const (
	// BriefRemediationGateFailed: the gate failed; fix and finish again.
	BriefRemediationGateFailed = "deploy-remediation-gate-failed"
	// BriefRemediationBehind: the branch does not hold the main branch's
	// tip, or did not merge cleanly; rebase and finish again.
	BriefRemediationBehind = "deploy-remediation-behind"
	// BriefRemediationFailed: a step of the finish failed (the landing
	// outlived its bound, git failed); bring the branch to the main
	// branch's tip and finish again.
	BriefRemediationFailed = "deploy-remediation-failed"
)

// The gate-round outcomes a remediation finish records
// (Meter.ObserveRemediationGateRounds).
const (
	RemediationGateLanded  = "landed"
	RemediationGateGivenUp = "given_up"
)

// landDirectScript is the direct landing's script, relative to agent-repl's
// module root.
const landDirectScript = "bin/land-direct.sh"

// landDirectBoundSeconds bounds one direct landing: a --no-ff merge, the
// changelog commit, the landing's report to the daemon (lib-land-record.sh)
// and the version tag, in the main worktree. Healthy landings measured on the
// owner's machine on 2026-11-27, from the gate's pass to the landing, took
// 1.0s (17:32), 1.1s (17:52) and 5.3s (20:44, the host loaded); 16s is three
// times that 5.3s worst case. The 8s bound before it, sized on a 2s
// measurement of an idle host, cut a landing at 22:36 the same day after its
// merge, under the load of its own gate's run winding down.
const landDirectBoundSeconds = 16

// landDirectUnrecorded is land-direct.sh's exit for a landing the daemon did
// not record (lib-land-record.sh's LAND_RECORD_UNRECORDED): the branch HAS
// landed, and the finish records it itself.
const landDirectUnrecorded = 5

// landDirectRefused is land-direct.sh's exit for a landing its gate refused
// (lib-land-gate.sh's LAND_GATE_REFUSED): the branch is not rebased onto the
// main branch's head (the main branch moved while the gate ran), is dirty or
// checked out nowhere, or is not the commit gated. Every such refusal is the
// mediator's to fix, so none parks the finish.
const landDirectRefused = 4

// LandsDirectly implements Orchestrator: WS is a deploy mediator, whose
// finish lands directly whichever work it finishes.
func (o *orchestrator) LandsDirectly(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	repo, err := o.directLandingRepo(ctx, ws)
	return repo != "", err
}

// directLandingRepo answers the queue WS is the deploy mediator of, empty
// when its finish goes through the queue.
func (o *orchestrator) directLandingRepo(ctx context.Context, ws ids.WorkspaceID) (wsm.RepoKey, error) {
	repo, isMediator, err := o.queueOfLead(ctx, wsm.SpaceMergeQueue, ws)
	if err != nil || !isMediator {
		return "", err
	}
	return repo, nil
}

// FinishRemediation implements Orchestrator: records WS's finish at its gate
// and runs it, refusing a finish already running and a version increment
// that does not match the repository.
func (o *orchestrator) FinishRemediation(ctx context.Context, ws ids.WorkspaceID, version *wsm.VersionIncrement) error {
	fields := dlog.Context{"workspace": string(ws)}
	repo, err := o.directLandingRepo(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read the role of the workspace finishing", withField(fields, "error", err.Error()))
		return err
	}
	if repo == "" {
		err := fmt.Errorf("merge: workspace %s is no repository's deploy mediator", ws)
		o.deps.Log.Global().Error(opRemediationFinish, "a direct finish reached a workspace that lands through the queue", withField(fields, "error", err.Error()))
		return err
	}
	fields["repo"] = string(repo)
	target, err := o.remediationTarget(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read where the remediation lands", withField(fields, "error", err.Error()))
		return err
	}
	versioned := target.localMerge().GetVersionTag() != nil
	switch {
	case version == nil && versioned:
		return refuse(ArmVersionIncrementRequired, ws, "a remediation lands on the main branch of a versioned repository, so its finish names how it moves the version (minor or patch) and its changelog line")
	case version != nil && !versioned:
		return unexpectedVersion(ws, reasonUnversionedRepository, "the repository's deploy config %s versions nothing", target.repoRoot)
	}
	// THE FINISH SERVES WHAT THE CHECK HOLDS THE MEDIATOR FOR: a fix it
	// dispatched, kept until its chain ends, or anything else (an escalation
	// the user settles with it), kept until its own deploy
	// (RemediationFinish.ServesEscalation).
	m, err := o.deps.DB.MediationOf(ctx, repo)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read the check the finish serves", withField(fields, "error", err.Error()))
		return err
	}
	servesEscalation := m == nil || !m.Dispatched
	if err := o.endLeakedGivenUpFinish(ctx, ws, fields); err != nil {
		return err
	}
	// A FINISH SENT BACK TO FIX stood at fixing since its workspace was sent
	// back: its fixing ends as the workspace finishes again.
	prior, err := o.deps.DB.RemediationFinishOf(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read the finish recorded for the workspace finishing", withField(fields, "error", err.Error()))
		return err
	}
	f, err := o.deps.DB.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: ws, Repo: repo, StartedAt: o.deps.Now(), Version: version, ServesEscalation: servesEscalation})
	if errors.Is(err, wsm.ErrRemediationFinishing) {
		o.deps.Log.Global().Info(opRemediationFinish, "refused a remediation finish while its finish runs", fields)
		return refuse(ArmAlreadyMerging, ws, "this remediation's finish is already running")
	}
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not record the remediation's finish", withField(fields, "error", err.Error()))
		return err
	}
	if prior != nil && prior.Step == wsm.RemediationFixing {
		o.observeActivity(MediatorActivityFixing, ActivityRefinished, prior.StepAt)
	}
	o.deps.Log.Global().Info(opRemediationFinish, "the remediation finished; its gate runs, and the finish holds the queue until its deploy is approved", withField(fields, "gate_rounds", f.GateRounds))
	o.holdForFinish(context.WithoutCancel(ctx), repo, fields)
	o.startRemediationFinish(f, true)
	return nil
}

// endLeakedGivenUpFinish ends WS's recorded finish when it is one a fix was
// given up on and nothing ended: it stands at gating with its rounds spent
// (MaxFixAttempts) and no run of it goes in this daemon. Giving a fix up ends
// its finish (giveUpRemediation), so such a row was left by a daemon that did
// not, and it would refuse every later finish of WS.
func (o *orchestrator) endLeakedGivenUpFinish(ctx context.Context, ws ids.WorkspaceID, fields dlog.Context) error {
	f, err := o.deps.DB.RemediationFinishOf(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read the finish recorded for the workspace finishing", withField(fields, "error", err.Error()))
		return err
	}
	if f == nil || f.Step != wsm.RemediationGating || f.GateRounds < MaxFixAttempts {
		return nil
	}
	o.mu.Lock()
	running := o.remediationRuns[ws]
	o.mu.Unlock()
	if running {
		return nil
	}
	return o.endGivenUpFinish(ctx, *f, withField(fields, "leaked", true))
}

// endGivenUpFinish ends F's finish, whose fix was given up: nothing finishes
// it now. It is recorded once, at INFO.
func (o *orchestrator) endGivenUpFinish(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context) error {
	ended, err := o.deps.DB.EndRemediationFinish(ctx, f.Workspace)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "the finish of a given-up fix could not be ended", withField(fields, "error", err.Error()))
		return err
	}
	if ended {
		o.deps.Log.Global().Info(opRemediationFinish, "the finish of a given-up fix was ended", withField(withField(withField(fields, "workspace", string(f.Workspace)), "repo", string(f.Repo)), "gate_rounds", f.GateRounds))
	}
	return nil
}

// holdForFinish has REPO's queue take the hold its mediator's finish, just
// recorded, puts on it, as a pause takes its own: every merge running in it
// is suspended at its step and taken straight back, waiting there until the
// mediator approves a deploy (suspendDeployCheck), so no merge's tests run
// beside the fix's gate. The roster draws the hold at once. A merge that
// could not be suspended is recorded; it runs on to its next step, which
// reads the hold.
func (o *orchestrator) holdForFinish(ctx context.Context, repo wsm.RepoKey, fields dlog.Context) {
	if err := o.suspendHeld(ctx, []wsm.RepoKey{repo}, suspendDeployCheck); err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not suspend every merge running in the queue the finish holds; one that runs on stops at its next step", withField(fields, "error", err.Error()))
	}
	o.republishMediation(ctx, repo)
}

// remediationTarget is the deploy config of the repository remediation WS
// lands in: its main worktree's.
func (o *orchestrator) remediationTarget(ctx context.Context, ws ids.WorkspaceID) (deployTarget, error) {
	record, err := o.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return deployTarget{}, err
	}
	main, err := o.deps.Git.MainWorktree(ctx, record.Dir)
	if err != nil {
		return deployTarget{}, err
	}
	return o.deployTargetFor(ctx, ws, main)
}

// resumeRemediationFinishes takes up every remediation finish recorded: the
// daemon that serves the queues after a restart carries each on from the
// step it stood at.
func (o *orchestrator) resumeRemediationFinishes(ctx context.Context) {
	finishes, err := o.deps.DB.RemediationFinishes(ctx)
	if err != nil {
		o.mediationFailed(ctx, nil, logsite.Msg("could not read the remediation finishes to take up"), err)
		return
	}
	for _, f := range finishes {
		fields := dlog.Context{"workspace": string(f.Workspace), "repo": string(f.Repo)}
		// A FINISH IS TAKEN UP ONLY WHERE ITS MEDIATOR IS SERVED, as a round
		// is (Mediate): it shows and briefs the mediator, and settling one it
		// stopped escalates through it. The mediator's adoption here takes it
		// up (mediateAdopted).
		standing, err := o.deps.Standing.ServingStanding(f.Workspace)
		if err != nil {
			o.mediationFailed(ctx, fields, logsite.Msg("could not read whether this daemon serves the remediation's workspace; its finish is not taken up, and the next pass takes it up"), err)
			continue
		}
		if standing != ServedHere {
			o.mediatorNotServed(withField(fields, "finish_step", string(f.Step)), standing)
			continue
		}
		// A FINISH SENT BACK TO FIX WHOSE MEDIATOR STOPPED while no daemon
		// served the queues has no turn's end left to settle it.
		if f.Step == wsm.RemediationFixing {
			o.settleStoppedFix(ctx, f.Repo, f.Workspace, fields)
			continue
		}
		o.startRemediationFinish(f, false)
	}
}

// startRemediationFinish runs finish F from the step it stands at, inside
// the mediation's lifetime, unless a run of it is already going here. A
// finish just accepted (ACCEPTED) first waits for the turn that finished.
func (o *orchestrator) startRemediationFinish(f wsm.RemediationFinish, accepted bool) {
	life, leave, entered := o.enterMediation()
	if !entered {
		o.deps.Log.Global().Info(opRemediationFinish, mediationNotRun, dlog.Context{"workspace": string(f.Workspace)})
		return
	}
	o.mu.Lock()
	if o.remediationRuns == nil {
		o.remediationRuns = map[ids.WorkspaceID]bool{}
	}
	if o.remediationRuns[f.Workspace] {
		o.mu.Unlock()
		leave()
		return
	}
	o.remediationRuns[f.Workspace] = true
	o.mu.Unlock()
	run := func() {
		defer leave()
		defer func() {
			o.mu.Lock()
			delete(o.remediationRuns, f.Workspace)
			o.mu.Unlock()
		}()
		if accepted {
			o.awaitFinishingTurn(life, f)
		}
		o.runRemediationFinish(life, f)
	}
	if !o.async {
		run()
		return
	}
	inflight.Go(run)
}

// awaitFinishingTurn waits for the turn that finished F to end before its
// gate runs, then republishes its queue: the gate reads the worktree the
// turn worked in. THE TURN IS NEVER CUT (owner ruling, 2026-11-17): a finish
// command cut mid-run is saved in the transcript as "User rejected tool use",
// which the mediator then read as the user's rejection of its own finish.
// ITS SESSION RUNS ON (owner ruling, 2026-11-20): the mediator stands in
// remote control for good, and ending its session after a finish severed the
// user's connection to it. CTX IS THE MEDIATION'S LIFETIME, NEVER THE FINISH
// REQUEST'S. An await that fails is recorded and the finish goes on: the fix
// still lands.
func (o *orchestrator) awaitFinishingTurn(ctx context.Context, f wsm.RemediationFinish) {
	defer o.republishMediation(ctx, f.Repo)
	fields := dlog.Context{"workspace": string(f.Workspace), "repo": string(f.Repo)}
	open, err := o.deps.DB.OpenTurns(ctx, f.Workspace)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "the finished workspace's open turns could not be read; its gate runs without waiting for them", withField(fields, "error", err.Error()))
		return
	}
	for _, turn := range open {
		if _, err := o.deps.AwaitTurnEnd(ctx, f.Workspace, turn.ID); err != nil {
			o.deps.Log.Global().Error(opRemediationFinish, "the finished workspace's turn could not be awaited; its gate runs without waiting for it", withField(withField(fields, "turn", string(turn.ID)), "error", err.Error()))
			return
		}
	}
}

// runRemediationFinish carries finish F on from its step to the deploy.
func (o *orchestrator) runRemediationFinish(ctx context.Context, f wsm.RemediationFinish) {
	fields := dlog.Context{"workspace": string(f.Workspace), "repo": string(f.Repo), "step": string(f.Step), "gate_rounds": f.GateRounds}
	var err error
	switch f.Step {
	case wsm.RemediationGating:
		err = o.remediationGate(ctx, f, fields)
	case wsm.RemediationLanding:
		err = o.remediationLand(ctx, f, fields)
	case wsm.RemediationDeploying:
		err = o.remediationDeploy(ctx, f, fields)
	case wsm.RemediationFixing, wsm.RemediationDeployed:
		// THE WORKSPACE'S NEXT FINISH TAKES IT ON, or the chain's end.
		return
	}
	if err == nil {
		return
	}
	// A CUT IS LEFT FOR THE NEXT DAEMON, which takes the finish up from the
	// step it stands at (resumeRemediationFinishes).
	if o.mediationCut(ctx, fields, "the remediation's finish", err) {
		return
	}
	o.remediationStepFailed(ctx, f, fields, err)
}

// remediationStepFailed sends the finish of F's workspace, whose step failed
// with ERR (no cut), back to its mediator to finish again, never leaving it
// parked (2026-11-27: a landing cut by its bound after its merge parked the
// finish at landing, and nothing restarts the daemon that would take it up,
// so the queue stayed held for two days). The send-back counts a round, so
// past MaxFixAttempts the chain goes to the user (resumeRemediation). A
// send-back that fails ends the finish and puts it before the user
// (abandonFinish), so the queue is not held for nobody; only when that fails
// too does the finish stand, recorded at ERROR.
func (o *orchestrator) remediationStepFailed(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context, err error) {
	o.deps.Log.Global().Error(opRemediationFinish, "the remediation's finish step failed; it goes back to its mediator to finish again", withField(fields, "error", err.Error()))
	resumeErr := o.sendFailedStepBack(ctx, &f, fields, err)
	if resumeErr == nil {
		return
	}
	if o.mediationCut(ctx, fields, "the send-back of the remediation's failed finish step", resumeErr) {
		return
	}
	summary := fmt.Sprintf("the deploy mediator's finish failed at its %s step and could not be sent back to it; the queue waits for you", f.Step)
	if abandonErr := o.abandonFinish(ctx, f, summary, withField(withField(fields, "resume_error", resumeErr.Error()), "failed_step", string(f.Step))); abandonErr != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "the remediation's failed finish could not be sent back to its mediator nor put before the user; it holds the queue until a daemon takes it up", withField(withField(fields, "resume_error", resumeErr.Error()), "error", abandonErr.Error()))
	}
}

// sendFailedStepBack resumes F's mediator with BriefRemediationFailed for
// the step that failed with ERR. F is read again first, into *F: the run
// moves the finish on in its own copy (a gate that passes lands in the same
// run), so the step that failed and the commit gated are the recorded ones.
// The brief says whether the gated commit is already on the main branch, so
// the mediator knows a landing cut after its merge is completed, not merged
// again (bin/land-direct.sh).
func (o *orchestrator) sendFailedStepBack(ctx context.Context, f *wsm.RemediationFinish, fields dlog.Context, err error) error {
	recorded, readErr := o.deps.DB.RemediationFinishOf(ctx, f.Workspace)
	if readErr != nil {
		return readErr
	}
	if recorded == nil {
		return fmt.Errorf("merge: the remediation finish of %s ended before its failed %s step could be sent back", f.Workspace, f.Step)
	}
	// ONLY A STEP UNDER WAY GOES BACK: a finish already fixing was sent back
	// by the step itself, whose brief then failed, and is not counted twice.
	switch recorded.Step {
	case wsm.RemediationGating, wsm.RemediationLanding, wsm.RemediationDeploying:
	default:
		return fmt.Errorf("merge: the remediation finish of %s stands at %s, which no failed step sends back", f.Workspace, recorded.Step)
	}
	*f = *recorded
	target, readErr := o.remediationTarget(ctx, f.Workspace)
	if readErr != nil {
		return readErr
	}
	mainBranch, readErr := o.deps.Git.CurrentBranch(ctx, target.repoRoot)
	if readErr != nil {
		return readErr
	}
	landed := "no: the finish failed before its gate passed, so no commit of yours was gated"
	if f.GatedHead != "" {
		onMain, readErr := o.deps.Git.IsAncestor(ctx, target.repoRoot, f.GatedHead, "HEAD")
		if readErr != nil {
			return readErr
		}
		landed = fmt.Sprintf("no: your gated commit %s is not on %s", shortSHA(f.GatedHead), mainBranch)
		if onMain {
			landed = fmt.Sprintf("yes: your gated commit %s is already on %s, so your next finish completes its landing (the changelog line, the version tag and the landing's record) without merging it again", shortSHA(f.GatedHead), mainBranch)
		}
	}
	values := map[string]string{"main_branch": mainBranch, "step": string(f.Step), "why": err.Error(), "landed": landed}
	return o.resumeRemediation(ctx, *f, BriefRemediationFailed, values, withField(fields, "failed_step", string(f.Step)))
}

// remediationGate runs the full gate on F's branch and moves the finish on:
// to the landing on a pass, back to its workspace to fix or rebase on a
// failure, to the user past MaxFixAttempts failed gates.
func (o *orchestrator) remediationGate(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context) error {
	record, err := o.deps.DB.Workspace(ctx, f.Workspace)
	if err != nil {
		return err
	}
	target, err := o.remediationTarget(ctx, f.Workspace)
	if err != nil {
		return err
	}
	mainBranch, err := o.deps.Git.CurrentBranch(ctx, target.repoRoot)
	if err != nil {
		return err
	}
	tip, err := o.deps.Git.ResolveRef(ctx, target.repoRoot, "HEAD")
	if err != nil {
		return err
	}
	holds, err := o.deps.Git.IsAncestor(ctx, record.Dir, tip, "HEAD")
	if err != nil {
		return err
	}
	if !holds {
		why := fmt.Sprintf("your branch does not hold %s's tip %s", mainBranch, shortSHA(tip))
		return o.resumeRemediation(ctx, f, BriefRemediationBehind, map[string]string{"main_branch": mainBranch, "why": why}, withField(fields, "main_tip", tip))
	}
	// THE COMMIT THE GATE TESTS is read before it runs and again after it
	// passes: what landed must be what passed, so the landing does not run
	// the suite a second time (bin/land-direct.sh --gated-at).
	gated, err := o.deps.Git.ResolveRef(ctx, target.repoRoot, record.Branch)
	if err != nil {
		return err
	}
	argv := o.deps.TestCommand(record.Dir, target.testScript(), record.Name)
	if len(argv) == 0 {
		return fmt.Errorf("merge: no test command is configured for the remediation's gate")
	}
	// THE ATTEMPT IS DRAWN IN THE MEDIATOR'S FEED AS IT RUNS (fixgate.go).
	card := o.newFixGateRun(f, fields)
	archive := card.log.path
	argv = gateArgv(append([]string(nil), argv...), o.deps.TestMetricsRoot, card.log.events)
	// THE RESULTS FILE'S DIRECTORY EXISTS BEFORE THE RUNNER OPENS IT: the
	// remediation's archive is written only after its run.
	if err := os.MkdirAll(filepath.Dir(card.log.events), 0o755); err != nil {
		card.failed("the gate could not run: " + err.Error())
		return fmt.Errorf("merge: make the remediation gate's log directory: %w", err)
	}
	o.deps.Log.Global().Info(opRemediationFinish, "the remediation's full gate started", withField(fields, "archive", archive))
	testing := o.deps.Now()
	result, err := o.runRemediationGate(ctx, record.Dir, argv, archive, card.line)
	if err != nil {
		o.observeActivity(MediatorActivityTesting, ActivityDidNotRun, testing)
		card.failed("the gate could not run: " + err.Error())
		return err
	}
	if why, broken := gateDidNotRun(result.ExitCode); broken {
		o.observeActivity(MediatorActivityTesting, ActivityDidNotRun, testing)
		card.failed("the gate did not run: " + why)
		return fmt.Errorf("merge: the remediation's gate did not run: %s; the whole run is archived at %s", why, archive)
	}
	// THE REMEDIATION'S GATE IS READ FOR RACES as a merge's is.
	o.observeGateRaces(ctx, f.Repo, record.Name, card.log.events, archive, o.deps.Now())
	if !result.Passed {
		o.observeActivity(MediatorActivityTesting, ActivityFailed, testing)
		found := readFailingTests(result.Tail, record.Dir)
		if err := o.recordFailingCases(ctx, f.Workspace, found, dlog.Merge(fields, dlog.Context{"archive": archive})); err != nil {
			card.failed("the suite failed, and its failing cases could not be recorded: " + err.Error())
			return err
		}
		failing := found.render(gateFailingIntro, archive)
		card.failed(fmt.Sprintf("the suite failed (exit %d); the fix goes back to work", result.ExitCode))
		o.deps.Log.Global().Info(opRemediationFinish, "the remediation's full gate failed", withField(withField(fields, "archive", archive), "exit_code", result.ExitCode))
		return o.resumeRemediation(ctx, f, BriefRemediationGateFailed, map[string]string{"archive_path": archive, "failing_tests": failing}, fields)
	}
	o.observeActivity(MediatorActivityTesting, ActivityPassed, testing)
	card.passed()
	after, err := o.deps.Git.ResolveRef(ctx, target.repoRoot, record.Branch)
	if err != nil {
		return err
	}
	if after != gated {
		why := fmt.Sprintf("your branch moved from %s to %s while its gate ran, so what passed is not what would land", shortSHA(gated), shortSHA(after))
		return o.resumeRemediation(ctx, f, BriefRemediationBehind, map[string]string{"main_branch": mainBranch, "why": why}, withField(fields, "gated", gated))
	}
	// THE SUITES PASSED, SO THE HANDOVER IS CHECKED (handovergate.go): a
	// remediation lands and deploys as a queued merge does.
	handover, err := o.checkHandover(ctx, o.deps.Log.Global(), string(f.Workspace), record.Dir, tip, gated)
	if err != nil {
		return err
	}
	if handover.Failed != "" {
		failing := fmt.Sprintf("The handover check failed: %s\nIts whole output is %s.", handover.Failed, handover.Log)
		return o.resumeRemediation(ctx, f, BriefRemediationGateFailed, map[string]string{"archive_path": handover.Log, "failing_tests": failing}, withField(fields, "handover_log", handover.Log))
	}
	o.deps.Log.Global().Info(opRemediationFinish, "the remediation's full gate passed; it lands", withField(withField(fields, "archive", archive), "gated", gated))
	moved, err := o.deps.DB.PassRemediationGate(ctx, f.Workspace, gated, o.deps.Now())
	if err != nil || !moved {
		return finishMoved(err, moved, f, wsm.RemediationLanding)
	}
	f.Step, f.GatedHead = wsm.RemediationLanding, gated
	o.republishMediation(ctx, f.Repo)
	return o.remediationLand(ctx, f, withField(fields, "step", string(f.Step)))
}

// runRemediationGate runs ARGV in DIR, handing each line to ONLINE as it is
// written and writing every line to ARCHIVE, and answers the run.
func (o *orchestrator) runRemediationGate(ctx context.Context, dir string, argv []string, archive string, onLine func(string)) (GateResult, error) {
	measured, err := o.deps.TestRunner.RunLinesMeasured(ctx, dir, argv, onLine)
	if err != nil {
		return GateResult{}, fmt.Errorf("merge: run the remediation's gate: %w", err)
	}
	// THE ARCHIVE IS THE ONLY ACCOUNT OF A FAILURE THAT SURVIVES THE RUN, so
	// a gate whose log failed is an unrunnable gate rather than a lost log.
	if err := writeLog(archive, measured.Output); err != nil {
		return GateResult{}, fmt.Errorf("merge: write the remediation's gate log %s: %w", archive, err)
	}
	return GateResult{Passed: measured.ExitCode == 0, Tail: measured.Output, ArchivePath: archive, ExitCode: measured.ExitCode}, nil
}

// finishMoved is the error of a finish step that did not move as it should:
// ERR, or the finish having moved meanwhile (a second daemon's run, which
// is a defect: one daemon serves the queues).
func finishMoved(err error, moved bool, f wsm.RemediationFinish, to wsm.RemediationStep) error {
	if err != nil {
		return err
	}
	return fmt.Errorf("merge: the remediation finish of %s moved from %s before this run moved it to %s", f.Workspace, f.Step, to)
}

// resumeRemediation sends F's workspace back to work with BRIEF: its finish
// steps back to fixing, counting a failed gate, and its next finish gates
// again. Past MaxFixAttempts failed gates the chain is escalated to the user
// instead: the fix's approach is the problem, and the queue is let through.
func (o *orchestrator) resumeRemediation(ctx context.Context, f wsm.RemediationFinish, brief string, values map[string]string, fields dlog.Context) error {
	if f.GateRounds+1 > MaxFixAttempts {
		return o.giveUpRemediation(ctx, f, fields)
	}
	from := f.Step
	moved, err := o.deps.DB.AdvanceRemediationFinish(ctx, f.Workspace, from, wsm.RemediationFixing, o.deps.Now())
	if err != nil || !moved {
		return finishMoved(err, moved, f, wsm.RemediationFixing)
	}
	values["attempt"] = fmt.Sprint(f.GateRounds + 1)
	values["max_attempts"] = fmt.Sprint(MaxFixAttempts)
	text, err := o.deps.Briefs(brief, values)
	if err != nil {
		return err
	}
	// IT RETURNS ONLY WITH WORK: shown again for the brief, whose prompt
	// brings its session up.
	if err := o.deps.DeployChecks.Resume(ctx, f.Workspace); err != nil {
		return err
	}
	defer o.republishMediation(ctx, f.Repo)
	if err := o.briefFixer(ctx, f.Repo, f.Workspace, text, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR, fields); err != nil {
		return err
	}
	o.deps.Log.Global().Info(opRemediationFinish, "the remediation's gate sent it back to work; its next finish gates again", withField(withField(fields, "brief", brief), "attempt", f.GateRounds+1))
	return nil
}

// giveUpRemediation escalates F's chain to the user: its gate failed
// MaxFixAttempts times. The daemon escalates for the mediator, so the queue
// is never left held by a fix that cannot land (abandonFinish).
func (o *orchestrator) giveUpRemediation(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context) error {
	o.deps.Meter.ObserveRemediationGateRounds(RemediationGateGivenUp, f.GateRounds)
	// A MEDIATOR WHOSE FIX IS GIVEN UP IS SHOWN AGAIN, for the escalation
	// it is handed: nothing finishes the fix now.
	if err := o.deps.DeployChecks.Resume(ctx, f.Workspace); err != nil {
		return err
	}
	summary := fmt.Sprintf("the deploy mediator's fix could not pass its gate after %d fixing attempts; the queue waits for you", MaxFixAttempts)
	return o.abandonFinish(ctx, f, summary, withField(fields, "gave_up", true))
}

// fixStoppedSummary is what the user is told when the mediator, sent back to
// fix by its failed gate, stopped without finishing again.
const fixStoppedSummary = "the deploy mediator stopped without finishing the fix its failed gate sent it back to; the queue waits for you"

// abandonFinish ends finish F, which nothing finishes any more, and hands its
// queue to whoever decides it next, so no finish holds the queue for nobody.
// A check owed is escalated to the user for the mediator first
// (escalateForMediator), so it holds the queue across the finish's end, for
// the user. The finish is then ended whatever it served: a chain's end keeps
// a finish under way (wsm.EndRemediationFinishesOf), so one left standing
// would hold the queue past the user's release of the escalation. With no
// check owed nothing holds the queue any more, and it advances. The end is
// recorded once, by endGivenUpFinish.
func (o *orchestrator) abandonFinish(ctx context.Context, f wsm.RemediationFinish, summary string, fields dlog.Context) error {
	m, err := o.deps.DB.MediationOf(ctx, f.Repo)
	if err != nil {
		return err
	}
	if m != nil {
		if err := o.escalateForMediator(ctx, f.Repo, summary, fields); err != nil {
			return err
		}
	}
	if err := o.endGivenUpFinish(ctx, f, fields); err != nil {
		return err
	}
	o.republishMediation(ctx, f.Repo)
	o.kick(f.Repo)
	return nil
}

// settleStoppedFix settles the finish of deploy mediator WS of queue REPO
// that its failed gate sent back to fix, once WS has nothing more to do: no
// turn open and no prompt waiting. WS stopped without finishing again, so
// nothing would finish the fix, and it is abandoned (abandonFinish). A
// mediator still at work, or one whose finish is not fixing, is left.
func (o *orchestrator) settleStoppedFix(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID, fields dlog.Context) {
	f, err := o.deps.DB.RemediationFinishOf(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read the finish of the mediator whose turn ended; a finish it stopped fixing holds the queue until the next turn's end", withField(fields, "error", err.Error()))
		return
	}
	// A RUN OF THE FINISH HERE IS STILL MOVING IT: the run that sent it back
	// to fix briefs the mediator after the step is recorded.
	o.mu.Lock()
	running := o.remediationRuns[ws]
	o.mu.Unlock()
	if f == nil || f.Step != wsm.RemediationFixing || running {
		return
	}
	idle, err := o.mediatorIdle(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read whether the mediator sent back to fix has more to do; its finish holds the queue until the next turn's end", withField(fields, "error", err.Error()))
		return
	}
	if !idle {
		o.deps.Log.Global().Info(opRemediationFinish, "the mediator sent back to fix has more to do; its finish holds the queue for it", fields)
		return
	}
	o.deps.Log.Global().Info(opRemediationFinish, "the deploy mediator stopped without finishing the fix its failed gate sent it back to; the finish is abandoned", withField(fields, "gate_rounds", f.GateRounds))
	if err := o.abandonFinish(ctx, *f, fixStoppedSummary, withField(fields, "stopped", true)); err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "the finish the mediator stopped fixing could not be abandoned; it holds the queue until the next turn's end", withField(fields, "error", err.Error()))
	}
}

// mediatorIdle reports whether WS has nothing more to do: no turn open and no
// prompt waiting in its queue.
func (o *orchestrator) mediatorIdle(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	open, err := o.deps.DB.OpenTurns(ctx, ws)
	if err != nil || len(open) > 0 {
		return false, err
	}
	held, err := o.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		return false, err
	}
	for _, h := range held {
		if h.Tombstone == nil {
			return false, nil
		}
	}
	return true, nil
}

// escalateForMediator escalates the check REPO owes as the daemon's
// escalation for its deploy mediator, putting SUMMARY before the user.
func (o *orchestrator) escalateForMediator(ctx context.Context, repo wsm.RepoKey, summary string, fields dlog.Context) error {
	m, err := o.deps.DB.MediationOf(ctx, repo)
	if err != nil {
		return err
	}
	if m == nil {
		o.deps.Log.Global().Info(opRemediationFinish, "the chain the mediator's fix worked for ended already; nothing is escalated", fields)
		return nil
	}
	window, err := o.toldWindow(ctx, repo, fields)
	if err != nil {
		return err
	}
	o.deps.Log.Global().Error(opRemediationFinish, "the deploy mediator cannot land its fix; the chain is escalated to the user and the queue is held for them", withField(fields, "summary", summary))
	q, ok, err := o.checkedQueueOf(ctx, repo)
	if err != nil {
		return err
	}
	if !ok {
		o.deps.Log.Global().Error(opRemediationFinish, "the repository checks its deploys no more, so the given-up fix is put before nobody", fields)
		return nil
	}
	o.holdEscalated(ctx, q, *m, summary, nil, window, false, fields)
	return nil
}

// ReleaseEscalation releases the hold the escalation of SCOPE's queue puts on
// it: the user's own gesture on the mediator's row, or the command
// line (owner ruling, 2026-11-17). The mediator stays open. A
// queue no escalation holds is refused no_escalation_held.
func (o *orchestrator) ReleaseEscalation(ctx context.Context, scope RepositoryScope) error {
	life, leave, entered := o.enterMediation()
	if !entered {
		return errMediationStopped
	}
	defer leave()
	ctx = life
	repo, err := o.queueKeyOf(ctx, opMediation, "a release of an escalation's hold", scope)
	if err != nil {
		return err
	}
	fields := dlog.Context{"repo": string(repo)}
	m, err := o.deps.DB.MediationOf(ctx, repo)
	if err != nil {
		o.deps.Log.Global().Error(opMediation, "could not read whether an escalation holds the queue; its hold stands", withField(fields, "error", err.Error()))
		return err
	}
	if m == nil || !m.Escalated() {
		o.deps.Log.Global().Info(opMediation, "refused a release of an escalation's hold: no escalation holds the queue", fields)
		return refuse(ArmNoEscalationHeld, "", "no escalation holds the queue of %s", repo)
	}
	return o.releaseEscalated(ctx, repo, *m, userEscalationRelease, fields)
}

// userEscalationRelease words the user's release of an escalation's hold.
var userEscalationRelease = escalationRelease{
	released: checkRelease{
		unread:   logsite.Msg("the user released the escalation's hold; its check is released; what holds the queue after it could not be read, and the queue is kicked to read it again"),
		held:     logsite.Msg("the user released the escalation's hold; its check is released; the queue stays held for {holder}"),
		advances: logsite.Msg("the user released the escalation's hold; its check is released and the queue advances"),
	},
	unreleased: logsite.Msg("the user released the escalation's hold, but its check could not be released; the queue stays held"),
}

// escalationRelease words the records of one release of an escalated check,
// each its caller's whole sentence: the check RELEASED (releasedCheck's
// records), and the check that could not be (UNRELEASED).
type escalationRelease struct {
	released   checkRelease
	unreleased logsite.Message
}

// releaseEscalated releases escalated check M of queue REPO, as WHY words
// it, and moves the queue on.
func (o *orchestrator) releaseEscalated(ctx context.Context, repo wsm.RepoKey, m wsm.Mediation, why escalationRelease, fields dlog.Context) error {
	fields = withField(fields, "repo", string(repo))
	released, err := o.releaseCheck(ctx, repo, m, MediationEscalated)
	if err != nil {
		o.deps.Log.Global().Log(dlog.LevelError, opMediation, why.unreleased, withField(fields, "error", err.Error()))
		return err
	}
	if released {
		o.releasedCheck(ctx, repo, why.released, fields)
	}
	return nil
}

// remediationLand lands F's branch directly on the main branch
// (bin/land-direct.sh) and moves the finish to the deploy, recording what
// the landing made. A branch that did not merge cleanly goes back to its
// workspace to rebase.
func (o *orchestrator) remediationLand(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context) error {
	record, err := o.deps.DB.Workspace(ctx, f.Workspace)
	if err != nil {
		return err
	}
	target, err := o.remediationTarget(ctx, f.Workspace)
	if err != nil {
		return err
	}
	mainBranch, err := o.deps.Git.CurrentBranch(ctx, target.repoRoot)
	if err != nil {
		return err
	}
	before, err := o.deps.Git.ResolveRef(ctx, target.repoRoot, "HEAD")
	if err != nil {
		return err
	}
	// A LANDING CUT AFTER ITS MERGE (a restart, its bound) RUNS THE SCRIPT
	// AGAIN: land-direct.sh completes an already merged branch's changelog
	// line, version tag and record without merging it a second time.
	head, err := o.deps.Git.ResolveRef(ctx, target.repoRoot, record.Branch)
	if err != nil {
		return err
	}
	part, line := "none", record.Branch
	if f.Version != nil {
		part, line = f.Version.Part.String(), f.Version.ChangelogLine
	}
	script := &repoconfigv1.HookScript{Path: filepath.Join(filepath.Dir(o.deps.PromptsDir), landDirectScript), TimeoutSeconds: landDirectBoundSeconds}
	logPath := LifecycleLogPath(o.deps.StateDir, lifecycleconfig.StageFinish, o.deps.Now(), 0)
	// A LANDING IS OF THE COMMIT ITS GATE PASSED ON (GatedHead), which a
	// finish that reached this step always recorded.
	if f.GatedHead == "" {
		return fmt.Errorf("merge: the remediation %s reached its landing with no gated commit recorded", f.Workspace)
	}
	// A FINISH TAKEN UP AT ITS LANDING BY THE NEXT DAEMON lands only the
	// commit its gate passed on: a branch that moved since goes back to
	// its workspace, never to the landing.
	if head != f.GatedHead {
		why := fmt.Sprintf("your branch moved from %s, the commit its gate passed on, to %s before it landed, so what passed is not what would land", shortSHA(f.GatedHead), shortSHA(head))
		return o.resumeRemediation(ctx, f, BriefRemediationBehind, map[string]string{"main_branch": mainBranch, "why": why}, withField(fields, "gated", f.GatedHead))
	}
	landing := o.deps.Now()
	kept := RunKeptScript(ctx, o.deps.HookRunner, target.repoRoot, script, nil, logPath, "--gated-at", f.GatedHead, target.repoRoot, part, line, record.Branch)
	if kept.Err != nil {
		o.observeActivity(MediatorActivityLanding, ActivityFailed, landing)
		return fmt.Errorf("merge: run the remediation's direct landing: %w", kept.Err)
	}
	if kept.LogErr != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "the remediation's direct landing ran but its log could not be kept", withField(withField(fields, "log", logPath), "error", kept.LogErr.Error()))
	}
	run := kept.Run
	switch {
	case run.TimedOut:
		o.observeActivity(MediatorActivityLanding, ActivityFailed, landing)
		return fmt.Errorf("merge: the remediation's direct landing outlived its bound of %ds (three times the 5.3s healthy worst case measured 2026-11-27): %s", landDirectBoundSeconds, strings.TrimSpace(run.Output))
	case run.ExitCode == landDirectUnrecorded:
		// THE BRANCH LANDED; only the script's report of it was not
		// recorded, and the finish's own record below covers it.
		o.deps.Log.Global().Error(opRemediationFinish, "the remediation's direct landing landed but its report was not recorded; the finish records it", withField(fields, "output", strings.TrimSpace(run.Output)))
	// A REFUSED LANDING GOES BACK LIKE A BRANCH THAT DID NOT MERGE
	// (owner ruling, 2026-11-22): the main branch moving while the gate
	// ran refused the landing at exit 4 and parked the finish for every
	// daemon after, which retried the same unrebased landing. It counts a
	// failed gate round exactly as the other sent-back finishes do, so
	// the MaxFixAttempts bound still ends a chain that never lands.
	case run.ExitCode == 1 || run.ExitCode == landDirectRefused:
		o.observeActivity(MediatorActivityLanding, ActivityRefused, landing)
		return o.resumeRemediation(ctx, f, BriefRemediationBehind, map[string]string{"main_branch": mainBranch, "why": strings.TrimSpace(run.Output)}, fields)
	case run.ExitCode != 0:
		o.observeActivity(MediatorActivityLanding, ActivityFailed, landing)
		return fmt.Errorf("merge: the remediation's direct landing failed (exit %d): %s", run.ExitCode, strings.TrimSpace(run.Output))
	}
	o.observeActivity(MediatorActivityLanding, ActivityLanded, landing)
	after, err := o.deps.Git.ResolveRef(ctx, target.repoRoot, "HEAD")
	if err != nil {
		return err
	}
	// THE PATHS ARE INFORMATIONAL (the finish's record of what its landings
	// changed): a retake whose branch had already landed records only what
	// the retake itself made (its changelog commit), since its merge came
	// before BEFORE.
	paths, err := o.deps.Git.ChangedPaths(ctx, target.repoRoot, before+".."+after)
	if err != nil {
		return err
	}
	moved, err := o.deps.DB.RecordRemediationLanded(ctx, f.Workspace, after, paths, o.deps.Now())
	if err != nil || !moved {
		return finishMoved(err, moved, f, wsm.RemediationDeploying)
	}
	// THE LANDING'S RECORD (landings.go); a failed write was recorded there,
	// and the landing deploys all the same.
	_ = o.recordLanding(ctx, wsm.MergeLanding{
		Repo: f.Repo, Head: after, Path: wsm.LandingDeployMediator, Branch: record.Branch,
		Workspace: f.Workspace, WorkspaceName: record.Name, LandedAt: o.deps.Now()})
	o.deps.Meter.ObserveRemediationGateRounds(RemediationGateLanded, f.GateRounds)
	o.endMediatorRun(f.Repo, finishPhase(f), finishRunEnd(f))
	o.deps.Log.Global().Info(opRemediationFinish, "the remediation landed directly on the main branch; it deploys", withField(withField(fields, "head", after), "paths", len(paths)))
	f.Step, f.StepAt = wsm.RemediationDeploying, o.deps.Now()
	o.republishMediation(ctx, f.Repo)
	return o.remediationDeploy(ctx, f, withField(fields, "step", string(f.Step)))
}

// remediationDeploy closes F's workspace as a landed merge closes it and
// starts the rollout, whose deploy owes the chain's next check: the deploy
// that covers the finish's landing moves it on in the write that owes that
// check (wsm.OweMediation), so a finish still deploying here was carried by
// no deploy that owes a check yet, and its rollout is started (again, when a
// restart cut the first short).
func (o *orchestrator) remediationDeploy(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context) error {
	if err := o.closeRemediation(ctx, f, fields); err != nil {
		return err
	}
	o.deps.Log.Global().Info(opRemediationFinish, "the remediation's deploy starts; it owes the chain's next check", fields)
	// THE GATE PASSED AND THE LANDING IS DONE, SO THE MEDIATOR'S WORK IS
	// CONCLUDED (owner ruling, 2026-11-20): its compaction is owed to its
	// session's next start and the session ended, BEFORE the rollout is told
	// of the landing, so nothing is in flight for the rollout's handover to
	// cut (2026-11-22: a compacting start beside the rollout was cut 30s in,
	// every time).
	o.compactMediatorAfterRemediation(ctx, f.Repo, fields)
	o.deps.Rollout.Landed(ctx, nil)
	return nil
}

// remediationDeployed settles every finish of REPO's queue the deploy that
// began at AT carried: the write that owed its check moved each finish that
// deploy covered to deployed at AT (wsm.OweMediation), and here its problems
// are marked fixed, an escalation's finish ends, and the queue is redrawn. A
// finish that deploy did not cover still deploys, holding the queue.
func (o *orchestrator) remediationDeployed(ctx context.Context, repo wsm.RepoKey, at time.Time) error {
	finishes, err := o.deps.DB.RemediationFinishes(ctx)
	if err != nil {
		return err
	}
	var errs []error
	moved := false
	// EVERY STEP A FINISH MOVES IS REDRAWN: its deploy leaves the label to
	// the check it owes.
	defer func() {
		if moved {
			o.republishMediation(ctx, repo)
		}
	}()
	for _, f := range finishes {
		if !sameQueue(f.Repo, repo) || f.Step != wsm.RemediationDeployed || !f.StepAt.Equal(at) {
			continue
		}
		moved = true
		o.deps.Log.Global().Info(opRemediationFinish, "the deploy that carries the remediation began; it owes the chain's next check", dlog.Context{"workspace": string(f.Workspace), "repo": string(repo)})
		// ITS PROBLEMS ARE FIXED, NOT CLOSED: a later window that logs one
		// again finds it RECURRED, with the mediator's findings beside it.
		if _, err := o.deps.DB.FixDeployProblems(ctx, repo, at); err != nil {
			errs = append(errs, err)
		}
		// ITS RACE FINDINGS ARE FIXED THE SAME WAY: a later gate failure
		// promoted on the same inputs opens one again (wsm PromoteRaces).
		if _, err := o.deps.DB.FixRaceFindings(ctx, repo, at); err != nil {
			errs = append(errs, err)
		}
		// AN ESCALATION'S FINISH IS DONE AT ITS DEPLOY: no chain's end
		// forgets it (wsm.EndRemediationFinishesOf), so its deploy does.
		if f.ServesEscalation {
			if _, err := o.deps.DB.EndRemediationFinish(ctx, f.Workspace); err != nil {
				errs = append(errs, err)
			}
		}
	}
	return errors.Join(errs...)
}

// closeRemediation closes F's workspace as a landed merge closes its own: it
// is stamped merged and closed, its session stopped, its worktree removed and
// its landed branch retired. The repository's deploy mediator is the one
// workspace it leaves open, for the next brief.
func (o *orchestrator) closeRemediation(ctx context.Context, f wsm.RemediationFinish, fields dlog.Context) error {
	record, err := o.deps.DB.Workspace(ctx, f.Workspace)
	if err != nil {
		return err
	}
	if record.Closed {
		return nil
	}
	// THE DEPLOY MEDIATOR STAYS OPEN (owner ruling, 2026-11-17): warm, in
	// its repository's section, with its conversation and its worktree, for
	// the next brief, which brings its worktree to the main branch's tip.
	if record.Leads == wsm.SpaceMergeQueue {
		o.deps.Log.Global().Info(opRemediationFinish, "the landed fix deployed; the deploy mediator stays open for the next brief", fields)
		return nil
	}
	if err := o.deps.DB.SetMergedAt(ctx, f.Workspace, o.deps.Now(), nil); err != nil {
		return err
	}
	if err := o.deps.DB.MarkClosed(ctx, f.Workspace, wsm.Closure{At: o.deps.Now(), By: wsm.CloseByMerge}); err != nil {
		return err
	}
	main, err := o.deps.Git.MainWorktree(ctx, record.Dir)
	if err != nil {
		return err
	}
	// A RETRY AFTER THE WORKTREE WENT finds nothing left to tear down.
	if _, err := os.Stat(record.Dir); err == nil {
		if err := o.retireLandedWorktree(ctx, o.deps.Log.Global(), opRemediationFinish, o.deps.Git, f.Workspace, main, record.Dir, main, record.Branch); err != nil {
			return fmt.Errorf("merge: tear down the landed remediation: %w", err)
		}
	}
	o.republishRoster(ctx, o.deps.Log.Global(), opRemediationFinish, logsite.Msg("could not republish the roster after the remediation closed"), fields)
	o.deps.Log.Global().Info(opRemediationFinish, "closed the landed remediation and removed its worktree", withField(fields, "worktree", record.Dir))
	return nil
}

// remediationClosed settles the check deploy mediator WS's queue holds it
// for when the user closes it: a fix dispatched and not yet deploying is
// escalated for it, since nobody else fixes the deploy; an escalation is
// released, the close being the user's ruling that the queue moves on
// (owner ruling, 2026-11-16); and a finish not yet deploying ends, since
// nobody finishes it now and it would hold the queue for nobody. A finish
// deploying is left to its deploy, which owes the next check. Any other
// workspace's close is no check's.
func (o *orchestrator) remediationClosed(ctx context.Context, ws ids.WorkspaceID) {
	fields := dlog.Context{"workspace": string(ws)}
	repo, isMediator, err := o.queueOfLead(ctx, wsm.SpaceMergeQueue, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read whether a closed workspace was a deploy mediator", withField(fields, "error", err.Error()))
		return
	}
	if !isMediator {
		return
	}
	fields["repo"] = string(repo)
	m, err := o.deps.DB.MediationOf(ctx, repo)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read the check a closed deploy mediator held its queue for", withField(fields, "error", err.Error()))
		return
	}
	f, err := o.deps.DB.RemediationFinishOf(ctx, ws)
	if err != nil {
		o.deps.Log.Global().Error(opRemediationFinish, "could not read a closed deploy mediator's finish", withField(fields, "error", err.Error()))
		return
	}
	deploying := f != nil && (f.Step == wsm.RemediationDeploying || f.Step == wsm.RemediationDeployed)
	// A FIX DISPATCHED AND NOT DEPLOYING IS ESCALATED FIRST, so its check
	// holds the queue for the user across its finish's end.
	dispatched := m != nil && m.Dispatched && !deploying
	if dispatched {
		summary := "the deploy mediator was closed before its fix landed; the queue waits for you"
		if err := o.escalateForMediator(ctx, repo, summary, fields); err != nil {
			o.deps.Log.Global().Error(opRemediationFinish, "the deploy mediator closed before its fix landed, and its chain could not be escalated; the queue stays held", withField(fields, "error", err.Error()))
			return
		}
	}
	if f != nil && !deploying {
		ended, err := o.deps.DB.EndRemediationFinish(ctx, ws)
		if err != nil {
			o.deps.Log.Global().Error(opRemediationFinish, "a closed deploy mediator's finish could not be ended; it holds the queue", withField(fields, "error", err.Error()))
			return
		}
		if ended {
			// THE FINISH HELD THE QUEUE: with it gone the queue advances
			// unless a check holds it still.
			o.deps.Log.Global().Info(opRemediationFinish, "a closed deploy mediator's finish was ended", fields)
			o.republishMediation(ctx, repo)
			o.kick(repo)
		}
	}
	// AN ESCALATION IS RELEASED ONCE NO FINISH OF THE CLOSED MEDIATOR HOLDS
	// THE QUEUE, so its release's record names what holds the queue after it.
	if !dispatched && m != nil && m.Escalated() {
		_ = o.releaseEscalated(ctx, repo, *m, escalationRelease{
			released: checkRelease{
				unread:   logsite.Msg("the user closed the deploy mediator holding the escalation; its check is released; what holds the queue after it could not be read, and the queue is kicked to read it again"),
				held:     logsite.Msg("the user closed the deploy mediator holding the escalation; its check is released; the queue stays held for {holder}"),
				advances: logsite.Msg("the user closed the deploy mediator holding the escalation; its check is released and the queue advances"),
			},
			unreleased: logsite.Msg("the user closed the deploy mediator holding the escalation, but its check could not be released; the queue stays held"),
		}, fields)
	}
}
