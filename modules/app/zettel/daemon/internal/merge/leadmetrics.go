package merge

import (
	"context"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// THE DEPLOY MEDIATOR'S METRICS (owner request, 2026-11-20). A RUN of the
// lead starts at a deploy's hot reload and ends at its approval, or at
// the landing of the finish that settled an escalation or a remediation
// (CountLeadRun). Each turn the lead ran is metered by the tokens it
// spent, labeled by the phase of the run the turn ended in
// (LeadTurnSpent), and each compaction of its conversation by how long
// it took (compactLead), or, after a remediation, by how long owing it to
// the session's next start took (compactLeadAfterRemediation).

// The phases of a lead's run a turn's tokens are labeled by.
const (
	// LeadPhaseRollout: a deploy owes a check the lead is not told
	// of yet; its hot reload is still rolling out.
	LeadPhaseRollout = "rollout"
	// LeadPhaseAssessing: the lead is told of the deploy and judges
	// it.
	LeadPhaseAssessing = "assessing"
	// LeadPhaseFixing: the lead fixes the problems it dispatched,
	// through its finish's gate and landing.
	LeadPhaseFixing = "fixing"
	// LeadPhaseEscalation: the check is put before the user, and the
	// lead settles it with them, through its finish's gate and landing.
	LeadPhaseEscalation = "escalation"
	// LeadPhaseIdle: no run is under way.
	LeadPhaseIdle = "idle"
)

// The kinds of token a lead's turn is metered by.
const (
	// LeadTokensFreshInput is the input the prompt cache did not serve,
	// cache writes included.
	LeadTokensFreshInput = "fresh_input"
	// LeadTokensCacheRead is the input the prompt cache served.
	LeadTokensCacheRead = "cache_read"
	// LeadTokensOutput is every generated token, thinking included.
	LeadTokensOutput = "output"
)

// LeadTokenKinds are every kind a turn records, each once per turn.
var LeadTokenKinds = []string{LeadTokensFreshInput, LeadTokensCacheRead, LeadTokensOutput}

// The activities of a merge queue lead's remediation finish that are timed
// (Meter.ObserveLeadActivity), beside the spans the deploy check already
// times: its `rollout` and `assessment` spans (DeployCheckSpan*), and its
// compaction (LeadCompaction*).
const (
	// LeadActivityTesting is the finish's full gate run, from its start
	// until its result.
	LeadActivityTesting = "testing"
	// LeadActivityFixing is the workspace fixing what its gate or its
	// landing sent back, from being sent back until it finishes again.
	LeadActivityFixing = "fixing"
	// LeadActivityLanding is the direct landing's script, from its start
	// until its answer.
	LeadActivityLanding = "landing"
)

// The outcomes the activities end in.
const (
	// ActivityPassed ends a testing: the gate passed.
	ActivityPassed = "passed"
	// ActivityFailed ends a testing whose suite failed, or a landing that
	// failed (an error, its bound, an exit no step answers).
	ActivityFailed = "failed"
	// ActivityDidNotRun ends a testing whose gate did not run.
	ActivityDidNotRun = "did_not_run"
	// ActivityRefinished ends a fixing: the workspace finished again.
	ActivityRefinished = "refinished"
	// ActivityLanded ends a landing that landed.
	ActivityLanded = "landed"
	// ActivityRefused ends a landing the script refused, sent back to its
	// workspace.
	ActivityRefused = "refused"
)

// observeActivity records that ACTIVITY of a finish, begun at SINCE, ended
// OUTCOME.
func (o *orchestrator) observeActivity(activity, outcome string, since time.Time) {
	o.deps.Meter.ObserveLeadActivity(activity, outcome, o.deps.Now().Sub(since))
}

// The ways a lead's run ends.
const (
	// LeadRunApproved: the lead approved the deploy.
	LeadRunApproved = "approved"
	// LeadRunFinishedEscalation: the finish that settled an escalation
	// landed.
	LeadRunFinishedEscalation = "finished_escalation"
	// LeadRunFinishedRemediation: the finish of a fix the lead
	// dispatched landed.
	LeadRunFinishedRemediation = "finished_remediation"
)

// The ways a compaction of the lead ends.
const (
	// LeadCompactionCompacted: its conversation was compacted.
	LeadCompactionCompacted = "compacted"
	// LeadCompactionSkipped: it had no conversation to compact, or a turn
	// ran, so its next start compacts it.
	LeadCompactionSkipped = "skipped"
	// LeadCompactionFailed: the compaction, or owing it, failed.
	LeadCompactionFailed = "failed"
	// LeadCompactionOwed: the compaction was owed to the session's next
	// start and the session ended, after a remediation; no compaction ran,
	// and the duration is the owing's.
	LeadCompactionOwed = "owed"
)

// leadCompactionOutcome is how a compaction that answered COMPACTED and
// ERR ended.
func leadCompactionOutcome(compacted bool, err error) string {
	switch {
	case err != nil:
		return LeadCompactionFailed
	case compacted:
		return LeadCompactionCompacted
	}
	return LeadCompactionSkipped
}

// leadOwedCompactionOutcome is how owing a compaction that answered OWED
// and ERR ended: owed with the session ended, skipped (no conversation, or a
// turn ran, so its next start compacts it), or failed.
func leadOwedCompactionOutcome(owed bool, err error) string {
	switch {
	case err != nil:
		return LeadCompactionFailed
	case owed:
		return LeadCompactionOwed
	}
	return LeadCompactionSkipped
}

// spentOf is SPEND's tokens of KIND, one of LeadTokenKinds.
func spentOf(spend footer.TurnSpent, kind string) uint64 {
	switch kind {
	case LeadTokensFreshInput:
		return spend.FreshInput
	case LeadTokensCacheRead:
		return spend.CacheRead
	case LeadTokensOutput:
		return spend.Output
	}
	panic("merge: a lead token kind with no figure: " + kind)
}

// runEnd is the end of a queue's last lead run in this process: when it
// ended and the phase it ended in, which labels the turn that ended it.
type runEnd struct {
	at    time.Time
	phase string
}

// endLeadRun records that the lead's run of queue REPO ended as
// OUTCOME, in PHASE: it is counted, and the turn that ended it is labeled by
// PHASE when that turn ends after the run did (leadPhase).
func (o *orchestrator) endLeadRun(repo wsm.RepoKey, phase, outcome string) {
	o.deps.Meter.CountLeadRun(outcome)
	o.mu.Lock()
	defer o.mu.Unlock()
	if o.runEnds == nil {
		o.runEnds = map[string]runEnd{}
	}
	o.runEnds[canonicalKey(repo)] = runEnd{at: o.deps.Now(), phase: phase}
}

// escalatedPhase is the phase a run ends in: the escalation when the check
// was escalated, otherwise UNESCALATED.
func escalatedPhase(escalated bool, unescalated string) string {
	if escalated {
		return LeadPhaseEscalation
	}
	return unescalated
}

// finishPhase is the phase of the run finish F serves: the escalation's, or
// the fix's.
func finishPhase(f wsm.RemediationFinish) string {
	return escalatedPhase(f.ServesEscalation, LeadPhaseFixing)
}

// finishRunEnd is how the landing of finish F ends its run.
func finishRunEnd(f wsm.RemediationFinish) string {
	if f.ServesEscalation {
		return LeadRunFinishedEscalation
	}
	return LeadRunFinishedRemediation
}

// LeadTurnSpent implements Orchestrator: meters the tokens a turn of WS
// spent, by the phase of its run the turn ended in, when WS is a deploy
// lead. Any other workspace's turn is no lead's. A read that fails leaves
// the turn unmetered, recorded at the level its cause earns (recordFailed).
func (o *orchestrator) LeadTurnSpent(ctx context.Context, ws wsm.WorkspaceID, spend footer.TurnSpent) {
	fields := dlog.Context{"workspace": string(ws), "turn": string(spend.Turn)}
	repo, isLead, err := o.queueOfLead(ctx, wsm.SpaceMergeQueue, ws)
	if err != nil {
		recordFailed(o.deps.Log.Global(), opDeployCheck,
			logsite.Msg("could not read whether the workspace whose turn ended is a merge queue lead; its turn's tokens are not metered"),
			logsite.Msg("the read of whether the workspace whose turn ended is a merge queue lead was cut; its turn's tokens are not metered"), fields, err)
		return
	}
	if !isLead {
		return
	}
	fields["repo"] = string(repo)
	phase, err := o.leadPhase(ctx, repo, spend.StartedAt)
	if err != nil {
		recordFailed(o.deps.Log.Global(), opDeployCheck,
			logsite.Msg("could not read the phase the merge queue lead's turn ended in; its tokens are not metered"),
			logsite.Msg("the read of the phase the merge queue lead's turn ended in was cut; its tokens are not metered"), fields, err)
		return
	}
	for _, kind := range LeadTokenKinds {
		o.deps.Meter.ObserveLeadTurnTokens(phase, kind, spentOf(spend, kind))
	}
	o.deps.Log.Global().Info(opDeployCheck, "metered the merge queue lead's turn", withField(withField(withField(withField(fields,
		"phase", phase), "fresh_input", spend.FreshInput), "cache_read", spend.CacheRead), "output", spend.Output))
}

// leadPhase is the phase of the run of queue REPO a lead's turn that
// started at STARTED ended in: a finish under way is its own escalation's or
// fix's; an owed check stands where its lead took it; with neither, the
// turn ended the run when the run ended after it started, and is idle
// otherwise.
func (o *orchestrator) leadPhase(ctx context.Context, repo wsm.RepoKey, started time.Time) (string, error) {
	finish, err := o.finishUnderWay(ctx, repo)
	if err != nil {
		return "", err
	}
	if finish != nil {
		return finishPhase(*finish), nil
	}
	m, err := o.deps.DB.DeployCheckOf(ctx, repo)
	if err != nil {
		return "", err
	}
	switch {
	case m == nil:
	case m.Dispatched:
		return LeadPhaseFixing, nil
	case m.Escalated():
		return LeadPhaseEscalation, nil
	case m.Prompted():
		return LeadPhaseAssessing, nil
	default:
		return LeadPhaseRollout, nil
	}
	o.mu.Lock()
	end, ended := o.runEnds[canonicalKey(repo)]
	o.mu.Unlock()
	if ended && !end.at.Before(started) {
		return end.phase, nil
	}
	return LeadPhaseIdle, nil
}
