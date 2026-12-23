package merge

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	repoconfigv1 "zettel/proto/repoconfig/v1"

	"zettel/daemon/internal/desktopnotify"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// deployStarted is the instant the harness's deploys begin.
var deployStarted = time.Date(2026, 11, 13, 21, 0, 0, 0, time.UTC)

// theBound is the harness repository's bound on remediations in a row.
const theBound = 4

// checked is a harness whose repository checks its deploys, bounded at
// theBound remediations in a row, every deploy check brief registered.
func checked(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	h.config.DeployChecks = &repoconfigv1.DeployChecks{RemediationsBeforeEscalation: theBound}
	h.briefs[BriefDeployIntake] = []string{"occasion", "ending", "window_started", "gate_log", "digest"}
	h.briefs[BriefDeployEscalation] = []string{"repo_dir", "deploy_started", "summary", "problems", "old_problems"}
	h.briefs[BriefDeployCheckNotRun] = []string{"repo_dir", "deploy_started", "told_standing", "what", "cause"}
	h.briefs[BriefDeployIntakeResumed] = []string{"deploy_started", "version"}
	h.briefs[BriefDeployRemediationRestored] = []string{"repo_dir", "deploy_started", "problems"}
	h.briefs[BriefRemediationGateFailed] = []string{"archive_path", "failing_tests", "attempt", "max_attempts"}
	h.briefs[BriefRemediationBehind] = []string{"main_branch", "why", "attempt", "max_attempts"}
	h.briefs[BriefRemediationFailed] = []string{"main_branch", "step", "why", "landed", "attempt", "max_attempts"}
	// A CHECK IS TOLD AFTER ITS DEPLOY BEGAN, so its window runs forward from
	// the deploy's start to the clock (wsm.RecordDeployCheckWindow).
	h.now = deployStarted.Add(time.Minute)
	return h
}

// deployCheckKey is the queue key the harness's registered repository resolves
// to.
func deployCheckKey(h *harness) wsm.RepoKey { return scopedKey(h) }

// fixDeploysAt makes the deploy at AT the fix's: the lead's finish
// lands just before it and that deploy covers the landing, so its deploy
// replaces the dispatched check (wsm.OweDeployCheck ends a dispatch only at its
// fix's deploy).
func fixDeploysAt(t *testing.T, h *harness, at time.Time) {
	t.Helper()
	ctx := context.Background()
	if m := owedCheck(t, h); m == nil || !m.Dispatched {
		t.Fatalf("check %+v, want a dispatch whose fix deploys", m)
	}
	landed := at.Add(-time.Second)
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: landed}); err != nil {
		t.Fatalf("BeginRemediationFinish: %v", err)
	}
	if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationLanding, landed); err != nil {
		t.Fatalf("AdvanceRemediationFinish: %v", err)
	}
	if _, err := h.db.RecordRemediationLanded(ctx, "ws-fixer", "abc123", nil, landed); err != nil {
		t.Fatalf("RecordRemediationLanded: %v", err)
	}
	// THE FIX'S DEPLOY COMMITS OVER ITS LANDING before it owes its check.
	if _, err := h.db.CoverDeployingLandings(ctx); err != nil {
		t.Fatalf("CoverDeployingLandings: %v", err)
	}
	oweAt(t, h, at)
}

// owe makes the harness's repository owe a check of the deploy at AT.
func oweAt(t *testing.T, h *harness, at time.Time) {
	t.Helper()
	if err := h.o.OweDeployChecks(context.Background(), at); err != nil {
		t.Fatalf("OweDeployChecks: %v", err)
	}
}

// coverLandings covers every landing still deploying, as the commit of the
// deploy that carries them does (wsm.CoverDeployingLandings).
func coverLandings(t *testing.T, h *harness) {
	t.Helper()
	if _, err := h.db.CoverDeployingLandings(context.Background()); err != nil {
		t.Fatalf("CoverDeployingLandings: %v", err)
	}
}

// owe makes the harness's repository owe a check of the deploy at
// deployStarted.
func owe(t *testing.T, h *harness) { t.Helper(); oweAt(t, h, deployStarted) }

// owedCheck reads the check the harness's repository owes.
func owedCheck(t *testing.T, h *harness) *wsm.DeployCheck {
	t.Helper()
	m, err := h.db.DeployCheckOf(context.Background(), deployCheckKey(h))
	if err != nil {
		t.Fatalf("DeployCheckOf: %v", err)
	}
	return m
}

// withLead records ws-fixer as the harness queue's merge queue lead, when
// it has none. A test decides on the owed check through decideTold, which
// tells the check first.
func withLead(t *testing.T, h *harness) {
	t.Helper()
	h.db.mu.Lock()
	h.db.workspaces["ws-fixer"] = wsm.Workspace{ID: "ws-fixer", Name: wsm.MergeQueueLeadName, Repo: theRepository}
	h.db.mu.Unlock()
	if _, found, err := h.db.LeadOf(context.Background(), wsm.SpaceMergeQueue, theRepository); err != nil || !found {
		if err := h.db.RecordMergeQueueLead(context.Background(), deployCheckKey(h), "ws-fixer"); err != nil {
			t.Fatal(err)
		}
	}
}

// told marks the check owed at OWED told to its intake in TURN.
func told(t *testing.T, h *harness, owed time.Time, turn ids.TurnID) {
	t.Helper()
	if ok, err := h.db.MarkDeployCheckPrompted(context.Background(), deployCheckKey(h), owed, owed, turn); err != nil || !ok {
		t.Fatalf("MarkDeployCheckPrompted = (%v, %v)", ok, err)
	}
}

// decide has the intake decide D as its brief is delivered.
func decideInTurn(t *testing.T, h *harness, d Decision) {
	t.Helper()
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION && sub.WS == "ws-fixer" {
			if err := h.o.DecideDeployCheck(context.Background(), sub.WS, d); err != nil {
				t.Errorf("DecideDeployCheck: %v", err)
			}
		}
	}
}

// submissionsTo is every prompt the harness submitted to WS whose text
// opens with PREFIX, the brief's name, in order; an empty PREFIX takes
// every one.
func submissionsTo(h *harness, ws ids.WorkspaceID, prefix string) []promptqueue.Submission {
	var out []promptqueue.Submission
	for _, sub := range h.queue.submissions {
		if sub.WS == ws && strings.HasPrefix(submittedText(sub), prefix) {
			out = append(out, sub)
		}
	}
	return out
}

// intakeSubmissions is every prompt the harness submitted to the intake.
func intakeSubmissions(h *harness) []promptqueue.Submission {
	return submissionsTo(h, "ws-fixer", "")
}

// intakeTellings is every brief telling the intake of a deploy, the
// resuming briefs of its undecided turns left out.
func intakeTellings(h *harness) []promptqueue.Submission {
	return submissionsTo(h, "ws-fixer", BriefDeployIntake+" ")
}

// checkWorkspacesMade is every intake and remediation workspace made, the
// escalations an undecided round ends in left out.
func checkWorkspacesMade(h *harness) []string {
	var out []string
	for _, name := range h.checks.made {
		if name != "deploy-fixer" {
			out = append(out, name)
		}
	}
	return out
}

// aProblem is a dispatch's one problem.
var aProblem = []DeployProblem{{Statement: "the reaper errors on every pass", Evidence: []string{`{"level":"error","operation":"daemon.worktreereap.pass","message":"boom"}`}}}

func TestADeployOwesACheckOnlyWhereItsDeploysAreChecked(t *testing.T) {
	tests := []struct {
		name    string
		checked bool
	}{
		{name: "a repository that checks its deploys", checked: true},
		{name: "a repository that checks none"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if tt.checked {
				h.config.DeployChecks = &repoconfigv1.DeployChecks{RemediationsBeforeEscalation: theBound}
			}

			// Act
			owe(t, h)

			// Assert
			if m := owedCheck(t, h); (m != nil) != tt.checked {
				t.Fatalf("owed %+v, want owed %v", m, tt.checked)
			}
		})
	}
}

func TestARoundMakesTheQueuesLeadAndTellsItUncompacted(t *testing.T) {
	// Arrange: the queue's first deploy.
	h := checked(t)
	owe(t, h)

	// Act
	h.o.Check(context.Background())

	// Assert: one lead made, which the undecided check is escalated to.
	if made := checkWorkspacesMade(h); len(made) != 1 || made[0] != wsm.MergeQueueLeadName {
		t.Fatalf("made %v, want one lead for the queue", h.checks.made)
	}
	for _, sub := range intakeSubmissions(h) {
		if sub.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION {
			t.Fatalf("submitted %v to the intake, want no compaction", sub.Origin)
		}
	}
	if told := intakeTellings(h); len(told) != 1 {
		t.Fatalf("told the intake %d times, want one brief", len(told))
	}
}

func TestADeployThatIsNotTheFixsKeepsTheIntakeUntold(t *testing.T) {
	// Arrange: the intake dispatched the first deploy; another landing's
	// deploy replaces its check before the fix lands.
	h := checked(t)
	owe(t, h)
	decideInTurn(t, h, Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem})
	h.o.Check(context.Background())
	h.queue.onSubmit = nil
	told := len(h.queue.submissions)
	oweAt(t, h, deployStarted.Add(time.Minute))

	// Act
	h.o.Check(context.Background())

	// Assert: the fix is still dispatched, and the intake decides nothing
	// until its deploy.
	if m := owedCheck(t, h); m == nil || !m.Dispatched || m.ChainRedeploys != 0 {
		t.Fatalf("check %+v, want the dispatch carried and no remediation counted", m)
	}
	if len(h.queue.submissions) != told {
		t.Fatalf("submissions %v, want the intake left untold", h.queue.submissions[told:])
	}
}

func TestEachDeployOfTheChainIsToldToTheOneStandingIntake(t *testing.T) {
	// Arrange: the intake dispatches the first deploy; its fix deploys.
	h := checked(t)
	owe(t, h)
	decideInTurn(t, h, Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem})
	h.o.Check(context.Background())
	decideInTurn(t, h, Decision{Kind: DeployCheckApprove, Summary: "clean"})
	fixDeploysAt(t, h, deployStarted.Add(time.Minute))

	// Act
	h.o.Check(context.Background())

	// Assert: one lead made and told of each deploy, its session never
	// ended and nothing closed.
	made := h.checks.made
	if len(intakeTellings(h)) != 2 || !slices.Equal(made, []string{wsm.MergeQueueLeadName}) {
		t.Fatalf("lead told %d times, made %v; want the one lead told of each deploy", len(intakeTellings(h)), made)
	}
	if len(h.stoppedSessions) != 0 || len(h.checks.closed) != 0 {
		t.Fatalf("stopped %v, closed %v; want the lead's session left running, and nothing closed", h.stoppedSessions, h.checks.closed)
	}
}

// TestALeadThatCannotBeMadeLeavesTheQueueHeld pins the one failed round
// that cannot be escalated: no lead stands to hold the escalation
// (roundFailed), so the check stays owed and the failure is recorded.
func TestALeadThatCannotBeMadeLeavesTheQueueHeld(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	h.checks.createErr = errors.New("worktree gone")

	// Act
	h.o.Check(context.Background())

	// Assert
	if m := owedCheck(t, h); m == nil || m.Prompted() {
		t.Fatalf("check %+v, want it still owed and untold", m)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "the merge queue lead could not be found, made or readied for the check; no merge queue lead could be found or made to escalate the check to, and the queue stays held for it"}); !ok {
		t.Fatalf("records = %v, want the failure at ERROR", h.logs.Records())
	}
}

func TestATurnThatDecidesNothingTwiceEscalatesAndHoldsTheQueue(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)

	// Act
	h.o.Check(context.Background())

	// Assert
	if heldEscalation(t, h) != "ws-fixer" {
		t.Fatalf("check %+v, want the undecided check held by an escalation", owedCheck(t, h))
	}
	if !h.bannerRaised(desktopnotify.KindDeployChecked) {
		t.Fatal("the user was not told the intake decided nothing")
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "the intake's turn ended deciding nothing again after it was resumed to decide; the intake failed, and the check is escalated to the user"}); !ok {
		t.Fatalf("records = %v, want the undecided check at ERROR", h.logs.Records())
	}
	if len(h.stoppedSessions) != 0 {
		t.Fatalf("stopped %v, want the lead left to settle the escalation with the user", h.stoppedSessions)
	}
}

func TestATurnThatEscalatedKeepsTheQueueHeldAndResumesNothing(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	decideInTurn(t, h, Decision{Kind: DeployCheckEscalate, Summary: "yours"})

	// Act
	h.o.Check(context.Background())

	// Assert
	if heldEscalation(t, h) != "ws-fixer" || len(resumingBriefs(h)) != 0 {
		t.Fatalf("check %+v, resumed %d times; want it held by its escalation and the intake never resumed", owedCheck(t, h), len(resumingBriefs(h)))
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck,
		Message: "the lead's turn ended with the deploy escalated; the queue stays held for the user"}); !ok {
		t.Fatalf("records = %v, want the escalated turn's end recorded", h.logs.Records())
	}
}

func TestATurnThatDispatchedKeepsTheQueueHeld(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	decideInTurn(t, h, Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem})

	// Act
	h.o.Check(context.Background())

	// Assert
	m := owedCheck(t, h)
	if m == nil || !m.Dispatched {
		t.Fatalf("check %+v, want it dispatched and still owed", m)
	}
	if h.bannerRaised(desktopnotify.KindDeployChecked) || len(h.checks.closed) != 0 {
		t.Fatalf("banner %v, closed %v; want neither while the fix is at work", h.bannerRaised(desktopnotify.KindDeployChecked), h.checks.closed)
	}
}

func TestADispatchedCheckHasNoRound(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	told(t, h, deployStarted, "turn-told")
	if _, err := h.db.DispatchDeployCheck(context.Background(), deployCheckKey(h), deployStarted, deployStarted, aFixerTurn); err != nil {
		t.Fatal(err)
	}

	// Act
	h.o.Check(context.Background())

	// Assert
	if len(h.queue.submissions) != 0 || len(h.awaitedTurns) != 0 {
		t.Fatalf("submitted %d, awaited %v; want nothing while the remediation works", len(h.queue.submissions), h.awaitedTurns)
	}
}

// TestARoundWhoseTurnCannotBeAwaitedEscalatesTheCheck pins that a round
// that loses its await of the lead's turn escalates the check: no round
// awaits that turn now, so nothing would settle a turn that ends deciding
// nothing, and the check would hold the queue in silence.
func TestARoundWhoseTurnCannotBeAwaitedEscalatesTheCheck(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
	}{
		{name: "an intake told in this round"},
		{name: "an intake told before, its turn reattached", arrange: func(t *testing.T, h *harness) {
			withLead(t, h)
			told(t, h, deployStarted, "turn-told")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			if tt.arrange != nil {
				tt.arrange(t, h)
			}
			h.awaitErr = errors.New("the session watcher is gone")

			// Act
			h.o.Check(context.Background())

			// Assert
			assertRoundFailureEscalated(t, h, "the merge queue lead's turn on the check could not be awaited", "the session watcher is gone")
		})
	}
}

// assertRoundFailureEscalated asserts that a check whose round failed, WHAT
// failing with CAUSE, holds the queue as an escalation told to the lead,
// whose summary names WHAT and CAUSE; the user was notified; the failure is
// recorded at ERROR with its cause; and the lead was sent one brief that
// the check could not run, naming WHAT and CAUSE verbatim.
func assertRoundFailureEscalated(t *testing.T, h *harness, what, cause string) {
	t.Helper()
	if got := heldEscalation(t, h); got != "ws-fixer" {
		t.Fatalf("check %+v waits on %q, want its escalation told to the lead", owedCheck(t, h), got)
	}
	if brief := owedCheck(t, h).EscalationBrief; !strings.Contains(brief, "the deploy check could not run: "+what) || !strings.Contains(brief, cause) {
		t.Fatalf("the escalation says %q, want it to name %q and its cause %q", brief, what, cause)
	}
	if !h.bannerRaisedFor(desktopnotify.KindDeployChecked, "ws-fixer") {
		t.Fatal("the user was not told the check could not run")
	}
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck, Message: what + "; the check is escalated to the user"})
	if !ok || !strings.Contains(fmt.Sprint(record.Context["error"]), cause) || record.Context["repo"] != string(deployCheckKey(h)) {
		t.Fatalf("records = %v, want the failure at ERROR with its cause and its repository", h.logs.Records())
	}
	notRun := submissionsTo(h, "ws-fixer", BriefDeployCheckNotRun+" ")
	if len(notRun) != 1 || !strings.Contains(submittedText(notRun[0]), what) || !strings.Contains(submittedText(notRun[0]), cause) {
		t.Fatalf("the lead was sent %v, want one brief that the check could not run, naming %q and %q", h.queue.submissions, what, cause)
	}
}

func TestACheckAlreadyToldIsReattachedToItsTurn(t *testing.T) {
	tests := []struct {
		name          string
		delivered     bool
		wantSubmitted int
	}{
		{name: "a turn the session ran is awaited without telling again", delivered: true},
		{name: "a turn recorded but never queued is submitted then, with the brief", wantSubmitted: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			told(t, h, deployStarted, "turn-told")
			if tt.delivered {
				h.db.turns["ws-fixer"] = append(h.db.turns["ws-fixer"], wsm.Turn{ID: "turn-told", Workspace: "ws-fixer"})
			}

			// Act
			h.o.Check(context.Background())

			// Assert
			if len(intakeTellings(h)) != tt.wantSubmitted || len(checkWorkspacesMade(h)) != 0 || !slices.Contains(h.awaitedTurns, "turn-told") {
				t.Fatalf("submitted %d, made %v, awaited %v; want %d submitted and turn-told awaited", len(intakeTellings(h)), h.checks.made, h.awaitedTurns, tt.wantSubmitted)
			}
		})
	}
}

func TestADaemonThatDoesNotServeTheQueuesRunsNoRound(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	h.standing.serves = false

	// Act
	h.o.Check(context.Background())

	// Assert
	if len(h.queue.submissions) != 0 || len(h.checks.made) != 0 {
		t.Fatalf("submitted %d, made %v; want nothing", len(h.queue.submissions), h.checks.made)
	}
}

func TestDecideDeployCheck(t *testing.T) {
	tests := []struct {
		name       string
		from       ids.WorkspaceID
		dispatched bool
		decision   DeployCheckDecision
		wantArm    string
		wantBanner bool
		wantHeld   bool
		escalated  bool
		untold     bool
	}{
		{name: "an approval releases the deploy and ends the chain", from: "ws-fixer", decision: DeployCheckApprove},
		{name: "an escalation holds it and tells the user", from: "ws-fixer", decision: DeployCheckEscalate, wantBanner: true, wantHeld: true},
		{name: "a decision from any other workspace is refused", from: theWorkspace, decision: DeployCheckApprove, wantArm: ArmNotMergeQueueLead},
		{name: "a decision on a deploy a fix was dispatched for is refused", from: "ws-fixer", dispatched: true, decision: DeployCheckApprove, wantArm: ArmNoDeployCheckOwed},
		{name: "an approval of a deploy escalated already releases it, with no word from the user", from: "ws-fixer", escalated: true, decision: DeployCheckApprove},
		{name: "a dispatch on a deploy escalated already is refused", from: "ws-fixer", escalated: true, decision: DeployCheckDispatch, wantArm: ArmNoDeployCheckOwed},
		{name: "a second escalation of a deploy escalated already is refused", from: "ws-fixer", escalated: true, decision: DeployCheckEscalate, wantArm: ArmNoDeployCheckOwed},
		{name: "a decision on a deploy the lead was not told of is refused", from: "ws-fixer", untold: true, decision: DeployCheckApprove, wantArm: ArmNoDeployCheckOwed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			if !tt.untold {
				told(t, h, deployStarted, "turn-told")
			}
			if tt.dispatched {
				if _, err := h.db.DispatchDeployCheck(context.Background(), deployCheckKey(h), deployStarted, deployStarted, aFixerTurn); err != nil {
					t.Fatal(err)
				}
			}
			if tt.escalated {
				if _, err := h.db.EscalateDeployCheck(context.Background(), deployCheckKey(h), deployStarted, `{"summary":"s"}`); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			err := h.o.DecideDeployCheck(context.Background(), tt.from, Decision{Kind: tt.decision, Summary: "the summary"})

			// Assert
			var refused *RefusalError
			if tt.wantArm != "" {
				if !errors.As(err, &refused) || refused.Arm != tt.wantArm {
					t.Fatalf("DecideDeployCheck = %v, want the %s refusal", err, tt.wantArm)
				}
				if owedCheck(t, h) == nil {
					t.Fatal("a refused decision released the check")
				}
				return
			}
			if err != nil || (owedCheck(t, h) != nil) != tt.wantHeld || h.bannerRaised(desktopnotify.KindDeployChecked) != tt.wantBanner {
				t.Fatalf("DecideDeployCheck = %v, owed %+v, banner %v; want held %v, banner %v", err, owedCheck(t, h), h.bannerRaised(desktopnotify.KindDeployChecked), tt.wantHeld, tt.wantBanner)
			}
			if tt.wantHeld && heldEscalation(t, h) != "ws-fixer" {
				t.Fatalf("check %+v, want it held by the escalation", owedCheck(t, h))
			}
			if len(h.stoppedSessions) != 0 {
				t.Fatalf("stopped %v, want the lead's session left running", h.stoppedSessions)
			}
		})
	}
}

func TestADecisionFromARepositoryThatChecksNoMoreIsRefused(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	h.config.DeployChecks = nil

	// Act
	err := decideTold(h, Decision{Kind: DeployCheckApprove, Summary: "clean"})

	// Assert
	var refused *RefusalError
	if !errors.As(err, &refused) || refused.Arm != ArmNotMergeQueueLead {
		t.Fatalf("DecideDeployCheck = %v, want the not_merge_queue_lead refusal", err)
	}
}

func TestTheRosterDrawsWhereTheCheckStands(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		want    *sidebar.QueueDeployCheck
	}{
		{name: "a queue owing nothing draws nothing"},
		{name: "a repository's first deploy rolling out has no lead to select", arrange: func(t *testing.T, h *harness) { owe(t, h) },
			want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationWaiting}},
		{name: "a later deploy rolling out selects the lead", arrange: func(t *testing.T, h *harness) {
			owe(t, h)
			withLead(t, h)
		}, want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationWaiting, Lead: "ws-fixer"}},
		{name: "an assessed deploy selects the lead", arrange: func(t *testing.T, h *harness) {
			owe(t, h)
			withLead(t, h)
			told(t, h, deployStarted, "turn-1")
		}, want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationChecking, Lead: "ws-fixer"}},
		{name: "a dispatched deploy selects the lead", arrange: func(t *testing.T, h *harness) {
			owe(t, h)
			withLead(t, h)
			told(t, h, deployStarted, "turn-1")
			if _, err := h.db.DispatchDeployCheck(context.Background(), deployCheckKey(h), deployStarted, deployStarted, aFixerTurn); err != nil {
				t.Fatal(err)
			}
		}, want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationFixing, Lead: "ws-fixer"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			if tt.arrange != nil {
				tt.arrange(t, h)
			}

			// Act
			got, err := h.o.rosterDeployCheck(context.Background(), deployCheckKey(h))

			// Assert
			if err != nil || fmt.Sprint(got) != fmt.Sprint(tt.want) {
				t.Fatalf("rosterDeployCheck = (%+v, %v), want %+v", got, err, tt.want)
			}
		})
	}
}

func TestOwedFromRefusesACheckPastItsRolloutWithNoLead(t *testing.T) {
	at := deployStarted
	tests := []struct {
		name    string
		m       wsm.DeployCheck
		lead    ids.WorkspaceID
		want    *OwedDeployCheck
		wantErr bool
	}{
		{name: "rolling out counts the chain's remediations", m: wsm.DeployCheck{OwedAt: at, ChainRedeploys: 2}, lead: "m",
			want: &OwedDeployCheck{Repository: theRepository, Stage: CheckRollingOut, Lead: "m", InARow: 2}},
		{name: "a repository's first deploy rolling out has no lead", m: wsm.DeployCheck{OwedAt: at},
			want: &OwedDeployCheck{Repository: theRepository, Stage: CheckRollingOut}},
		{name: "a told check is assessing", m: wsm.DeployCheck{OwedAt: at, PromptedAt: &at}, lead: "m",
			want: &OwedDeployCheck{Repository: theRepository, Stage: CheckAssessing, Lead: "m"}},
		{name: "a dispatched check is fixing", m: wsm.DeployCheck{OwedAt: at, ChainRedeploys: 2, Dispatched: true}, lead: "m",
			want: &OwedDeployCheck{Repository: theRepository, Stage: CheckFixing, Lead: "m", InARow: 2}},
		{name: "an escalated check is escalated", m: wsm.DeployCheck{OwedAt: at, EscalationBrief: "{}"}, lead: "m",
			want: &OwedDeployCheck{Repository: theRepository, Stage: CheckEscalated, Lead: "m"}},
		{name: "a told check with no lead is a broken store", m: wsm.DeployCheck{OwedAt: at, PromptedAt: &at}, wantErr: true},
		{name: "a dispatched check with no lead is a broken store", m: wsm.DeployCheck{OwedAt: at, Dispatched: true}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := owedFrom(theRepository, tt.m, tt.lead)

			// Assert
			if (err != nil) != tt.wantErr || fmt.Sprint(got) != fmt.Sprint(tt.want) {
				t.Fatalf("owedFrom = (%+v, %v), want %+v (error %v)", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestCheckOnAStoppingDaemon(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(h *harness)
		cancelled bool
		wantLevel string
	}{
		{name: "a registry read the daemon's stop cut is withdrawn", cancelled: true, wantLevel: "info",
			arrange: func(h *harness) { h.db.reposErr = context.Canceled }},
		{name: "a repository's resolve the daemon's stop cut is withdrawn, not passed over", cancelled: true, wantLevel: "info",
			arrange: func(h *harness) { h.git.commonDirErr = context.Canceled }},
		{name: "a check's read the daemon's stop cut is withdrawn", cancelled: true, wantLevel: "info",
			arrange: func(h *harness) { h.db.deployCheckErr = context.Canceled }},
		{name: "a registry read that fails while the daemon runs is an error", wantLevel: "error",
			arrange: func(h *harness) { h.db.reposErr = errors.New("disk gone") }},
		{name: "a check's read that fails while the daemon runs is an error", wantLevel: "error",
			arrange: func(h *harness) { h.db.deployCheckErr = errors.New("disk gone") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			tt.arrange(h)
			ctx, cancel := context.WithCancel(context.Background())
			if tt.cancelled {
				cancel()
			} else {
				defer cancel()
			}

			// Act
			h.o.Check(ctx)

			// Assert
			if len(h.queue.submissions) != 0 {
				t.Fatalf("submitted %d prompts, want none", len(h.queue.submissions))
			}
			_, errored := h.recordFor("error", opDeployCheck)
			_, withdrawn := h.recordFor("info", opDeployCheck)
			_, warned := h.recordFor("warn", opDeployCheck)
			if tt.wantLevel == "info" && (errored || warned || !withdrawn) {
				t.Fatalf("error recorded %v, withdrawal recorded %v; want only the withdrawal at INFO", errored, withdrawn)
			}
			if tt.wantLevel == "error" && !errored {
				t.Fatal("no ERROR record of the failed read")
			}
		})
	}
}

func TestACheckNoIntakeDecidesIsReleased(t *testing.T) {
	tests := []struct {
		name         string
		dropChecks   func(h *harness)
		wantReleased bool
	}{
		{name: "a config that checks no deploys now releases it", wantReleased: true,
			dropChecks: func(h *harness) { h.config.DeployChecks = nil }},
		{name: "a repository with no lifecycle config releases it", wantReleased: true,
			dropChecks: func(h *harness) { h.configErr = &lifecycleconfig.MissingError{Path: "/r/.zettel/lifecycle.yaml"} }},
		{name: "a config that cannot be read leaves it owed",
			dropChecks: func(h *harness) { h.configErr = errors.New("yaml: broken") }},
		{name: "a config still checking its deploys leaves it to the intake",
			dropChecks: func(h *harness) {}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			tt.dropChecks(h)
			checkedNow, err := h.o.checkedQueues(context.Background(), opDeployCheck)
			if err != nil {
				t.Fatal(err)
			}

			// Act
			h.o.releaseUnchecked(context.Background(), checkedNow)

			// Assert
			if m := owedCheck(t, h); (m == nil) != tt.wantReleased {
				t.Fatalf("still owed %+v, want released %v", m, tt.wantReleased)
			}
			if len(h.stoppedSessions) != 0 {
				t.Fatalf("stopped %v, want the lead's session never ended", h.stoppedSessions)
			}
		})
	}
}

func TestAChainThatEndsForgetsWhatItsRemediationsLanded(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	standFinish(t, h, deployCheckKey(h), wsm.RemediationDeployed, false)

	// Act
	err := decideTold(h, Decision{Kind: DeployCheckApprove, Summary: "clean"})

	// Assert
	finishes, readErr := h.db.RemediationFinishes(context.Background())
	if err != nil || readErr != nil || len(finishes) != 0 {
		t.Fatalf("DecideDeployCheck = %v, finishes (%+v, %v); want none left", err, finishes, readErr)
	}
}

// TestNoDecisionEndsTheLeadsSessionWhenItsTurnEnds covers the owner's
// 2026-11-20 ruling: the lead stands in remote control for good, so the
// daemon never ends its session, whatever its turn decided.
func TestNoDecisionEndsTheLeadsSessionWhenItsTurnEnds(t *testing.T) {
	tests := []struct {
		name     string
		decision Decision
	}{
		{name: "an approval", decision: Decision{Kind: DeployCheckApprove, Summary: "clean"}},
		{name: "a dispatch", decision: Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem}},
		{name: "an escalation", decision: Decision{Kind: DeployCheckEscalate, Summary: "yours"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			decideInTurn(t, h, tt.decision)

			// Act
			h.o.Check(context.Background())

			// Assert
			if len(h.stoppedSessions) != 0 || len(h.checks.closed) != 0 {
				t.Fatalf("stopped %v, closed %v; want the lead's session left running and the workspace open", h.stoppedSessions, h.checks.closed)
			}
		})
	}
}

// TestEveryCheckEndIsTimedOnceByHowItEnded covers the check spans: the
// rollout span when the intake is told, then one assessment span (when it
// was told) and one total, by how the check ended.
func TestEveryCheckEndIsTimedOnceByHowItEnded(t *testing.T) {
	brief := conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION
	toldSpan := "deploy check:" + DeployCheckSpanRollout + ":" + DeployCheckTold
	assessed := func(outcome string) string { return "deploy check:" + DeployCheckSpanAssessment + ":" + outcome }
	total := func(outcome string) string { return "deploy check:" + DeployCheckSpanTotal + ":" + outcome }
	decide := func(d Decision) func(t *testing.T, h *harness, ws ids.WorkspaceID) {
		return func(t *testing.T, h *harness, ws ids.WorkspaceID) {
			if err := h.o.DecideDeployCheck(context.Background(), ws, d); err != nil {
				t.Errorf("DecideDeployCheck: %v", err)
			}
		}
	}
	tests := []struct {
		name   string
		inTurn func(t *testing.T, h *harness, ws ids.WorkspaceID)
		after  func(t *testing.T, h *harness)
		act    func(t *testing.T, h *harness)
		want   []string
	}{
		{name: "an approval", inTurn: decide(Decision{Kind: DeployCheckApprove, Summary: "clean"}),
			want: []string{toldSpan, assessed(DeployCheckApproved), total(DeployCheckApproved)}},
		{name: "an escalation holds the check, so it ends untimed", inTurn: decide(Decision{Kind: DeployCheckEscalate, Summary: "yours"}),
			want: []string{toldSpan}},
		{name: "a dispatch whose fix deploys", inTurn: decide(Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem}),
			after: func(t *testing.T, h *harness) { fixDeploysAt(t, h, deployStarted.Add(time.Minute)) },
			want:  []string{toldSpan, assessed(DeployCheckDispatched), total(DeployCheckDispatched)}},
		{name: "a dispatch a deploy not its fix's replaces", inTurn: decide(Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem}),
			after: func(t *testing.T, h *harness) { oweAt(t, h, deployStarted.Add(time.Minute)) },
			want:  []string{toldSpan, assessed(DeployCheckDispatched), total(DeployCheckSuperseded)}},
		{name: "a turn that decides nothing escalates, holding the check untimed", want: []string{toldSpan}},
		{name: "a newer deploy before the intake is told", want: []string{total(DeployCheckSuperseded)},
			act: func(t *testing.T, h *harness) { oweAt(t, h, deployStarted.Add(time.Minute)) }},
		{name: "a repository that checks its deploys no more", want: []string{total(DeployCheckUnchecked)},
			act: func(t *testing.T, h *harness) {
				h.config.DeployChecks = nil
				h.o.releaseUnchecked(context.Background(), nil)
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			h.queue.onSubmit = func(sub promptqueue.Submission) {
				if sub.Origin == brief && sub.WS == "ws-fixer" && tt.inTurn != nil {
					tt.inTurn(t, h, sub.WS)
				}
			}

			// Act
			if tt.act != nil {
				tt.act(t, h)
			} else {
				h.o.Check(context.Background())
			}
			if tt.after != nil {
				tt.after(t, h)
			}

			// Assert
			var got []string
			for _, timed := range h.meter.all() {
				if strings.HasPrefix(timed, "deploy check:") {
					got = append(got, timed)
				}
			}
			if !slices.Equal(got, tt.want) {
				t.Fatalf("timed %v, want %v", got, tt.want)
			}
		})
	}
}

// TestAChainOfRemediationsIsRecordedWhenTheQueueAdvances covers the chain:
// each remediation deployed in a row is counted, the count stated while the
// chain is owed, and the chain and its last remediation recorded, by how
// they ended, once the queue advances past it.
func TestAChainOfRemediationsIsRecordedWhenTheQueueAdvances(t *testing.T) {
	// Arrange: the intake dispatches the first deploy, then approves its
	// fix's deploy.
	h := checked(t)
	owe(t, h)
	brief := conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION
	rounds := 0
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin != brief || sub.WS != "ws-fixer" {
			return
		}
		rounds++
		d := Decision{Kind: DeployCheckApprove, Summary: "clean"}
		if rounds == 1 {
			d = Decision{Kind: DeployCheckDispatch, Summary: "broken", Problems: aProblem}
		}
		if err := h.o.DecideDeployCheck(context.Background(), sub.WS, d); err != nil {
			t.Errorf("DecideDeployCheck: %v", err)
		}
	}

	// Act: the first deploy's round, its fix's deploy, then its round.
	h.o.Check(context.Background())
	fixDeploysAt(t, h, deployStarted.Add(time.Minute))
	h.o.Check(context.Background())

	// Assert
	var got []string
	for _, m := range h.meter.all() {
		if strings.HasPrefix(m, "chain:") || strings.HasPrefix(m, "in_a_row:") || strings.HasPrefix(m, "remediation:") {
			got = append(got, m)
		}
	}
	want := []string{"in_a_row:0", "in_a_row:1", "chain:" + DeployCheckApproved + ":1", "in_a_row:0", "remediation:" + RemediationLanded}
	if !slices.Equal(got, want) {
		t.Fatalf("recorded %v, want %v", got, want)
	}
	var named []string
	for _, m := range h.meter.recordedFor(string(theRepository)) {
		if strings.HasPrefix(m, "chain:") || strings.HasPrefix(m, "in_a_row:") || strings.HasPrefix(m, "remediation:") {
			named = append(named, m)
		}
	}
	if !slices.Equal(named, want) {
		t.Fatalf("recorded for %s = %v, want every one named for the check's repository, %v", theRepository, named, want)
	}
	// The chain is held from the FIRST deploy: its duration reaches back to
	// deployStarted, not to its fix's deploy a minute later.
	h.mu.Lock()
	now := h.now
	h.mu.Unlock()
	took := h.meter.chainTook
	if len(took) != 1 || deployStarted.Add(took[0]).After(now) || now.Sub(deployStarted.Add(took[0])) > time.Second {
		t.Fatalf("chain took %v, want it measured from the first deploy at %v (now %v)", took, deployStarted, now)
	}
}

func TestARoundForAReplacedCheckNeverBlocksTheNewerChecksRound(t *testing.T) {
	// Arrange: the first check's round still holds its claim, awaiting its
	// turn, when a newer deploy replaces the check.
	h := checked(t)
	owe(t, h)
	if !h.o.claimDeployCheck(deployCheckKey(h), deployStarted) {
		t.Fatal("the first check's claim was refused")
	}
	newer := deployStarted.Add(time.Minute)
	oweAt(t, h, newer)

	// Act
	h.o.Check(context.Background())

	// Assert: the newer check's round ran, and told the intake.
	if subs := intakeTellings(h); len(subs) != 1 {
		t.Fatalf("submitted %+v, want the newer check told to the intake", h.queue.submissions)
	}
}

func TestASecondPassForACheckWhoseRoundRunsIsRecorded(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	if !h.o.claimDeployCheck(deployCheckKey(h), deployStarted) {
		t.Fatal("the claim was refused")
	}

	// Act
	h.o.Check(context.Background())

	// Assert
	if len(h.queue.submissions) != 0 {
		t.Fatalf("submitted %+v, want the running round left alone", h.queue.submissions)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck,
		Message: "a round for this check runs already; this pass leaves it to that round"}); !ok {
		t.Fatalf("records = %v, want the skip recorded", h.logs.Records())
	}
}

func TestTheLeadsStandingIsRecordedBeforeItsEffortStartsItsSession(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)

	// Act
	h.o.Check(context.Background())

	// Assert
	if len(h.checks.efforts) == 0 || h.checks.efforts[0] != "lead:ws-fixer:standing=true" {
		t.Fatalf("efforts %v, want the lead's set once its standing was recorded", h.checks.efforts)
	}
}

// TestAnIntakeWhoseEffortCannotBeSetIsToldTheCheckCouldNotRun pins the
// 2026-11-21 incident's round with a real failure of the effort (a level
// the selector never offered): the lead is never told of the deploy as
// a check, but the check is escalated and the lead told what failed.
func TestAnIntakeWhoseEffortCannotBeSetIsToldTheCheckCouldNotRun(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	h.checks.effortErr = errors.New("no catalog")

	// Act
	h.o.Check(context.Background())

	// Assert
	if len(intakeTellings(h)) != 0 {
		t.Fatalf("told the intake of the deploy %d times, want never", len(intakeTellings(h)))
	}
	assertRoundFailureEscalated(t, h, "the merge queue lead could not be found, made or readied for the check", "no catalog")
}

// resumingBriefs is every resuming brief the harness submitted to the intake.
func resumingBriefs(h *harness) []promptqueue.Submission {
	return submissionsTo(h, "ws-fixer", BriefDeployIntakeResumed)
}

func TestAnUndecidedIntakeIsResumedOnceBeforeTheQueueIsLetThrough(t *testing.T) {
	tests := []struct {
		name         string
		decide       bool
		wantReleased bool
		wantEscalate bool
		wantFault    bool
	}{
		{name: "the resumed turn decides", decide: true, wantReleased: true},
		{name: "the resumed turn ends undecided again", wantEscalate: true, wantFault: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			if tt.decide {
				h.queue.onSubmit = func(sub promptqueue.Submission) {
					if sub.WS == "ws-fixer" && strings.HasPrefix(submittedText(sub), BriefDeployIntakeResumed) {
						if err := h.o.DecideDeployCheck(context.Background(), sub.WS, Decision{Kind: DeployCheckApprove, Summary: "nothing new"}); err != nil {
							t.Errorf("DecideDeployCheck: %v", err)
						}
					}
				}
			}

			// Act
			h.o.Check(context.Background())

			// Assert
			if subs := resumingBriefs(h); len(subs) != 1 {
				t.Fatalf("resumed the intake %d times, want once", len(subs))
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "warn", Operation: opDeployCheck,
				Message: "the intake's turn ended deciding nothing about the deploy; it is resumed once to decide it, the queue still held"}); !ok {
				t.Fatalf("records = %v, want the resume at WARN", h.logs.Records())
			}
			if released := owedCheck(t, h) == nil; released != tt.wantReleased {
				t.Fatalf("released %v, want %v", released, tt.wantReleased)
			}
			escalated := owedCheck(t, h) != nil && owedCheck(t, h).Escalated()
			if escalated != tt.wantEscalate {
				t.Fatalf("check %+v, want an escalation %v", owedCheck(t, h), tt.wantEscalate)
			}
			_, fault := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
				Message: "the intake's turn ended deciding nothing again after it was resumed to decide; the intake failed, and the check is escalated to the user"})
			if fault != tt.wantFault {
				t.Fatalf("records = %v, want the intake's fault at ERROR %v", h.logs.Records(), tt.wantFault)
			}
		})
	}
}

func TestAnUndecidedIntakeThatCannotBeResumedEscalatesTheCheck(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		what    string
		cause   string
	}{
		{name: "a resume that cannot be recorded", what: "could not record that the undecided merge queue lead is resumed", cause: "database is locked",
			arrange: func(h *harness) {
				h.db.mu.Lock()
				h.db.resumeMarkErr = errors.New("database is locked")
				h.db.mu.Unlock()
			}},
		{name: "a resuming brief that cannot be submitted", what: "the undecided merge queue lead's resuming brief could not be submitted", cause: "queue closed",
			arrange: func(h *harness) {
				h.queue.onSubmit = func(sub promptqueue.Submission) {
					if !strings.HasPrefix(submittedText(sub), BriefDeployIntakeResumed) {
						return
					}
					// THE QUEUE TAKES PROMPTS AGAIN once the resuming brief
					// was refused, so the escalation's brief is taken.
					h.queue.mu.Lock()
					h.queue.err = errors.New("queue closed")
					h.queue.onSubmit = func(promptqueue.Submission) {
						h.queue.mu.Lock()
						h.queue.err = nil
						h.queue.mu.Unlock()
					}
					h.queue.mu.Unlock()
				}
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			tt.arrange(h)

			// Act
			h.o.Check(context.Background())

			// Assert
			assertRoundFailureEscalated(t, h, tt.what, tt.cause)
		})
	}
}

// A BRIEF THAT CANNOT BE COMPOSED ESCALATES ITS CHECK (owner ruling,
// 2026-11-19): nothing runs the round again, so a check left owed and only
// logged held its queue with nothing shown.
func TestAResumingBriefThatCannotBeComposedEscalatesTheCheck(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
	}{
		{name: "as the undecided intake is resumed", arrange: func(t *testing.T, h *harness) {}},
		{name: "as a resumed intake's turn is reattached", arrange: func(t *testing.T, h *harness) {
			withLead(t, h)
			told(t, h, deployStarted, "turn-told")
			if ok, err := h.db.MarkDeployCheckResumed(context.Background(), deployCheckKey(h), deployStarted, "turn-resumed"); err != nil || !ok {
				t.Fatalf("MarkDeployCheckResumed = (%v, %v)", ok, err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			tt.arrange(t, h)
			delete(h.briefs, BriefDeployIntakeResumed)

			// Act
			h.o.Check(context.Background())

			// Assert
			const what = "the undecided lead's resuming brief could not be composed"
			if heldEscalation(t, h) == "" {
				t.Fatalf("check %+v, want its escalation told", owedCheck(t, h))
			}
			if brief := owedCheck(t, h).EscalationBrief; !strings.Contains(brief, "the deploy check could not run: "+what) {
				t.Fatalf("the escalation says %q, want it to name the brief that could not be composed", brief)
			}
			if !h.bannerRaised(desktopnotify.KindDeployChecked) {
				t.Fatal("the user was not told the check could not run")
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck, Message: what + "; the check is escalated to the user"}); !ok {
				t.Fatalf("records = %v, want the failed brief at ERROR", h.logs.Records())
			}
			// THE MEDIATOR IS TOLD WHAT FAILED though it was told of the
			// check already (owner ruling, 2026-11-21): the brief is queued
			// behind any turn it runs, and no resuming brief is sent.
			if notRun := submissionsTo(h, "ws-fixer", BriefDeployCheckNotRun+" "); len(notRun) != 1 || !strings.Contains(submittedText(notRun[0]), what) {
				t.Fatalf("submitted %v, want one brief that the check could not run naming %q", h.queue.submissions, what)
			}
			if len(escalationBriefs(h)) != 0 || len(resumingBriefs(h)) != 0 {
				t.Fatalf("submitted %d escalation and %d resuming briefs, want neither", len(escalationBriefs(h)), len(resumingBriefs(h)))
			}
		})
	}
}

func TestABriefCutByTheDaemonsExitIsNotEscalated(t *testing.T) {
	// Arrange: the daemon's exit stops the deploy check, cutting the round
	// while it reads the logs.
	h := checked(t)
	owe(t, h)
	h.logRecords = func(time.Time, time.Time) ([]LogRecord, error) {
		h.o.stopDeployCheck()
		return nil, context.Canceled
	}

	// Act
	h.o.Check(context.Background())

	// Assert
	if m := owedCheck(t, h); m == nil || m.Escalated() {
		t.Fatalf("check %+v, want it still owed and not escalated", m)
	}
	if h.bannerRaised(desktopnotify.KindDeployChecked) {
		t.Fatal("the user was told of a round the daemon's exit cut")
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck,
		Message: "the deploy check was cut by the daemon's exit; the next boot's pass runs it again"}); !ok {
		t.Fatalf("records = %v, want the cut round recorded at INFO", h.logs.Records())
	}
}

func TestAResumedIntakesTurnIsReattachedWithItsResumingBrief(t *testing.T) {
	// Arrange: the intake was told, then resumed, and the daemon restarted
	// before the resuming turn reached its session.
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	told(t, h, deployStarted, "turn-told")
	if ok, err := h.db.MarkDeployCheckResumed(context.Background(), deployCheckKey(h), deployStarted, "turn-resumed"); err != nil || !ok {
		t.Fatalf("MarkDeployCheckResumed = (%v, %v)", ok, err)
	}

	// Act
	h.o.Check(context.Background())

	// Assert
	subs := intakeSubmissions(h)
	if len(subs) == 0 || subs[0].Turn != "turn-resumed" || !strings.HasPrefix(submittedText(subs[0]), BriefDeployIntakeResumed) {
		t.Fatalf("submitted %+v, want the resuming brief resubmitted in its recorded turn", subs)
	}
	if len(resumingBriefs(h)) != 1 {
		t.Fatalf("resumed the intake %d times, want the recorded resume only", len(resumingBriefs(h)))
	}
}

func TestSubmissionsToTakesOnlyTheNamedWorkspacesPromptsOfTheNamedBrief(t *testing.T) {
	tests := []struct {
		name   string
		ws     ids.WorkspaceID
		prefix string
		want   []ids.TurnID
	}{
		{name: "every prompt to the workspace", ws: "ws-a", want: []ids.TurnID{"t1", "t3"}},
		{name: "only the named brief's", ws: "ws-a", prefix: "brief-b", want: []ids.TurnID{"t3"}},
		{name: "a workspace sent nothing", ws: "ws-c"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			for _, sub := range []promptqueue.Submission{
				{WS: "ws-a", Turn: "t1", Said: saidText("brief-a one")},
				{WS: "ws-b", Turn: "t2", Said: saidText("brief-b two")},
				{WS: "ws-a", Turn: "t3", Said: saidText("brief-b three")},
			} {
				if _, err := h.queue.Submit(context.Background(), sub); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			got := submissionsTo(h, tt.ws, tt.prefix)

			// Assert
			var turns []ids.TurnID
			for _, sub := range got {
				turns = append(turns, sub.Turn)
			}
			if !slices.Equal(turns, tt.want) {
				t.Fatalf("submissionsTo = %v, want %v", turns, tt.want)
			}
		})
	}
}

func TestADeployThatChangedNothingIsReleasedUnchecked(t *testing.T) {
	later := deployStarted.Add(time.Minute)
	tests := []struct {
		name         string
		arrange      func(t *testing.T, h *harness)
		release      time.Time
		wantReleased bool
		wantMessage  string
	}{
		{name: "a check that began its own chain", release: deployStarted, wantReleased: true,
			wantMessage: "the deploy changed nothing; its check is released unchecked and the queue advances"},
		{name: "a check carrying an earlier check's chain", release: later,
			arrange: func(t *testing.T, h *harness) {
				withLead(t, h)
				oweAt(t, h, later)
			},
			wantMessage: "the deploy changed nothing, but its check carries an earlier chain; the chain's intake checks it"},
		{name: "another deploy's check", release: later},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			if tt.arrange != nil {
				tt.arrange(t, h)
			}

			// Act
			err := h.o.ReleaseUnchangedDeploy(context.Background(), tt.release)

			// Assert
			if err != nil {
				t.Fatalf("ReleaseUnchangedDeploy: %v", err)
			}
			if released := owedCheck(t, h) == nil; released != tt.wantReleased {
				t.Fatalf("released %v, want %v", released, tt.wantReleased)
			}
			if tt.wantMessage != "" {
				if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck, Message: tt.wantMessage}); !ok {
					t.Fatalf("records = %v, want %q", h.logs.Records(), tt.wantMessage)
				}
			}
			if len(h.queue.submissions) != 0 || len(h.checks.made) != 0 {
				t.Fatalf("submitted %v, made %v; want no intake told or made", h.queue.submissions, h.checks.made)
			}
		})
	}
}

func TestAnUnchangedDeploysCheckThatCannotBeReadStaysOwed(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	h.db.mu.Lock()
	h.db.deployCheckErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	err := h.o.ReleaseUnchangedDeploy(context.Background(), deployStarted)

	// Assert
	h.db.mu.Lock()
	h.db.deployCheckErr = nil
	h.db.mu.Unlock()
	if err == nil || owedCheck(t, h) == nil {
		t.Fatalf("ReleaseUnchangedDeploy = %v, want the failure answered and the check still owed", err)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "could not read the check an unchanged deploy owes; it stays owed"}); !ok {
		t.Fatalf("records = %v, want the failed read at ERROR", h.logs.Records())
	}
}

func TestReleaseCheckEndsTheChainOfOnlyACheckItReleased(t *testing.T) {
	tests := []struct {
		name         string
		owed         time.Time
		wantReleased bool
	}{
		{name: "the check owed", owed: deployStarted, wantReleased: true},
		{name: "a check a newer deploy replaced", owed: deployStarted.Add(-time.Minute)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			m := *owedCheck(t, h)
			m.OwedAt = tt.owed

			// Act
			released, err := h.o.releaseCheck(context.Background(), deployCheckKey(h), m, DeployCheckApproved)

			// Assert
			if err != nil || released != tt.wantReleased {
				t.Fatalf("releaseCheck = (%v, %v), want %v", released, err, tt.wantReleased)
			}
			if len(h.stoppedSessions) != 0 {
				t.Fatalf("stopped %v, want the lead's session never ended", h.stoppedSessions)
			}
			if stillOwed := owedCheck(t, h) != nil; stillOwed == tt.wantReleased {
				t.Fatalf("still owed %v, want %v", stillOwed, !tt.wantReleased)
			}
		})
	}
}

func TestAnAwaitCutByTheIntakesOwnDecisionIsNoFailure(t *testing.T) {
	tests := []struct {
		name      string
		decide    bool
		wantLevel string
		message   string
	}{
		{name: "a decision released the check before the await failed", decide: true, wantLevel: "info",
			message: "the intake's turn could not be awaited after its check was decided; the check is decided"},
		{name: "the session ended with the check still owed", wantLevel: "error",
			message: "the merge queue lead's turn on the check could not be awaited; the check is escalated to the user"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the await fails as a stopped session's does, after
			// the intake decided or not.
			h := checked(t)
			owe(t, h)
			if tt.decide {
				decideInTurn(t, h, Decision{Kind: DeployCheckApprove, Summary: "nothing new"})
			}
			h.mu.Lock()
			h.awaitErr = errors.New("workspace has no live session to await the turn on")
			h.mu.Unlock()

			// Act
			h.o.Check(context.Background())

			// Assert
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: opDeployCheck, Message: tt.message}); !ok {
				t.Fatalf("records = %v, want %q at %s", h.logs.Records(), tt.message, tt.wantLevel)
			}
			if released := owedCheck(t, h) == nil; released != tt.decide {
				t.Fatalf("released %v, want %v", released, tt.decide)
			}
		})
	}
}

func TestOwesIsTheCheckOfTheDeployThatBeganThen(t *testing.T) {
	tests := []struct {
		name string
		m    *wsm.DeployCheck
		want bool
	}{
		{name: "the deploy's check", m: &wsm.DeployCheck{OwedAt: deployStarted}, want: true},
		{name: "a newer deploy's check", m: &wsm.DeployCheck{OwedAt: deployStarted.Add(time.Minute)}},
		{name: "no check owed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := owes(tt.m, deployStarted)

			// Assert
			if got != tt.want {
				t.Fatalf("owes = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAnUnchangedDeploysReleaseCutByTheDaemonsExitIsNoFailure(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness) context.Context
		message string
	}{
		{name: "a release cut mid-read", message: "the deploy check was cut by the daemon's exit; the next boot's pass runs it again",
			arrange: func(h *harness) context.Context {
				ctx, cancel := context.WithCancel(context.Background())
				cancel()
				h.db.mu.Lock()
				h.db.deployCheckErr = context.Canceled
				h.db.mu.Unlock()
				return ctx
			}},
		{name: "a release after the deploy check stopped", message: deployCheckNotRun,
			arrange: func(h *harness) context.Context {
				if idle := h.o.stopDeployCheck(); idle != nil {
					<-idle
				}
				return context.Background()
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			ctx := tt.arrange(h)

			// Act
			_ = h.o.ReleaseUnchangedDeploy(ctx, deployStarted)

			// Assert
			h.db.mu.Lock()
			h.db.deployCheckErr = nil
			h.db.mu.Unlock()
			if owedCheck(t, h) == nil {
				t.Fatal("the cut release let the check go")
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck, Message: tt.message}); !ok {
				t.Fatalf("records = %v, want %q at INFO", h.logs.Records(), tt.message)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error"}); ok {
				t.Fatalf("records = %v, want no error", h.logs.Records())
			}
		})
	}
}

func TestAnIntakeTurnTheUserInterruptedIsNeitherResumedNorEscalated(t *testing.T) {
	// Arrange: the user interrupted the intake's turn.
	h := checked(t)
	owe(t, h)
	h.turnCloses = []wsm.TurnClose{wsm.CloseKilled}

	// Act
	h.o.Check(context.Background())

	// Assert
	if subs := resumingBriefs(h); len(subs) != 0 {
		t.Fatalf("resumed the intake %d times, want never", len(subs))
	}
	if m := owedCheck(t, h); m == nil || m.Escalated() {
		t.Fatalf("check %+v, want it still owed and not escalated", m)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck,
		Message: "the user interrupted the intake's turn; the check is left to the user's turns with the lead, and no brief is sent"}); !ok {
		t.Fatalf("records = %v, want the interrupt recorded", h.logs.Records())
	}
}

// TestARoundFailureWithNoLeadToEscalateToLeavesTheCheckOwed pins that a
// failed round escalates only to a lead that stands: a check held past
// its rollout names its lead (owedFrom), so one that cannot be made is
// left owed, recorded at ERROR with both causes, for the next pass.
func TestARoundFailureWithNoLeadToEscalateToLeavesTheCheckOwed(t *testing.T) {
	// Arrange: no lead stands, and none can be made.
	h := checked(t)
	owe(t, h)
	h.checks.createErr = errors.New("worktree gone")
	const what = "the deploy check's brief could not be composed"

	// Act
	h.o.roundFailed(context.Background(), queueOf(t, h), *owedCheck(t, h), what, errors.New("logs.sh exited 2"), dlog.Context{"repo": string(deployCheckKey(h))})

	// Assert
	if m := owedCheck(t, h); m == nil || m.Escalated() || m.Prompted() {
		t.Fatalf("check %+v, want it owed, unescalated and untold", m)
	}
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: what + "; no merge queue lead could be found or made to escalate the check to, and the queue stays held for it"})
	if !ok || !strings.Contains(fmt.Sprint(record.Context["error"]), "logs.sh exited 2") || !strings.Contains(fmt.Sprint(record.Context["lead_error"]), "worktree gone") {
		t.Fatalf("records = %v, want the failure at ERROR with both causes", h.logs.Records())
	}
	if _, err := h.o.owedDeployCheck(context.Background(), deployCheckKey(h)); err != nil {
		t.Fatalf("owedDeployCheck = %v, want the queue's status still readable", err)
	}
}

// onBriefThenNext runs RUN as the first prompt opening with PREFIX is
// submitted, before the queue answers it, and THEN as each later prompt is.
func onBriefThenNext(h *harness, prefix string, run, then func()) {
	h.queue.mu.Lock()
	defer h.queue.mu.Unlock()
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if !strings.HasPrefix(submittedText(sub), prefix) {
			return
		}
		run()
		h.queue.mu.Lock()
		h.queue.onSubmit = func(promptqueue.Submission) { then() }
		h.queue.mu.Unlock()
	}
}

// setDB sets one of the fake store's knobs under its lock.
func setDB(h *harness, set func(db *fakeDB)) func() {
	return func() {
		h.db.mu.Lock()
		defer h.db.mu.Unlock()
		set(h.db)
	}
}

// setQueueErr sets the fake queue's answer to ERR under its lock.
func setQueueErr(h *harness, err error) func() {
	return func() {
		h.queue.mu.Lock()
		defer h.queue.mu.Unlock()
		h.queue.err = err
	}
}

// TestEveryRoundFailureShortOfTellingEscalatesTheCheck pins invariant 2 of
// the 2026-11-21 incident: after any round, the check is told to the
// lead, escalated to the user, or its round was cut. Each site that only
// logged "the queue stays held" left a hold nothing reran; each now escalates
// the check and tells the lead what failed (roundFailed).
func TestEveryRoundFailureShortOfTellingEscalatesTheCheck(t *testing.T) {
	quiet := func(h *harness) {
		h.logRecords = func(time.Time, time.Time) ([]LogRecord, error) { return nil, nil }
	}
	tests := []struct {
		name         string
		arrange      func(h *harness)
		what         string
		cause        string
		wantPrompted bool
	}{
		{name: "a telling that cannot be recorded", what: "could not record that the merge queue lead is told of the deploy", cause: "database is locked",
			arrange: func(h *harness) { setDB(h, func(db *fakeDB) { db.promptMarkErr = errors.New("database is locked") })() }},
		{name: "a told window that cannot be recorded", what: "could not record the window the merge queue lead is told", cause: "disk gone", wantPrompted: true,
			arrange: func(h *harness) { setDB(h, func(db *fakeDB) { db.windowErr = errors.New("disk gone") })() }},
		{name: "a brief that cannot be submitted", what: "the merge queue lead's brief of the check could not be submitted", cause: "queue closed", wantPrompted: true,
			arrange: func(h *harness) {
				onBriefThenNext(h, BriefDeployIntake+" ", setQueueErr(h, errors.New("queue closed")), setQueueErr(h, nil))
			}},
		{name: "a check that cannot be read as the lead's turn ends", what: "could not read the check the merge queue lead's turn ended on", cause: "database is locked", wantPrompted: true,
			arrange: func(h *harness) {
				onBriefThenNext(h, BriefDeployIntake+" ",
					setDB(h, func(db *fakeDB) { db.deployCheckErr = errors.New("database is locked") }),
					setDB(h, func(db *fakeDB) { db.deployCheckErr = nil }))
			}},
		{name: "a told window that cannot be read as the resumed turn ends", what: "could not read the window of the check the merge queue lead's turn ended on", cause: "database is locked", wantPrompted: true,
			arrange: func(h *harness) {
				onBriefThenNext(h, BriefDeployIntakeResumed,
					setDB(h, func(db *fakeDB) { db.windowReadErr = errors.New("database is locked") }),
					setDB(h, func(db *fakeDB) { db.windowReadErr = nil }))
			}},
		{name: "a quiet window that cannot be recorded as read", what: "the quiet check's window could not be recorded as read", cause: "disk gone",
			arrange: func(h *harness) {
				quiet(h)
				setDB(h, func(db *fakeDB) { db.windowErr = errors.New("disk gone") })()
			}},
		{name: "a quiet check that cannot be released", what: "the quiet check could not be released", cause: "database is locked",
			arrange: func(h *harness) {
				quiet(h)
				setDB(h, func(db *fakeDB) { db.deployCheckReleaseErr = errors.New("database is locked") })()
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			tt.arrange(h)

			// Act
			h.o.Check(context.Background())

			// Assert
			assertRoundFailureEscalated(t, h, tt.what, tt.cause)
			if m := owedCheck(t, h); m.Prompted() != tt.wantPrompted || m.Dispatched {
				t.Fatalf("check %+v, want it told as a check %v and nothing dispatched", m, tt.wantPrompted)
			}
		})
	}
}

func TestARoundFailureTheDaemonsExitCutIsNotEscalated(t *testing.T) {
	// Arrange: the daemon's exit stops the deploy check as the brief is
	// submitted, and the submission comes back cut.
	h := checked(t)
	owe(t, h)
	onBriefThenNext(h, BriefDeployIntake+" ", func() {
		h.o.stopDeployCheck()
		setQueueErr(h, context.Canceled)()
	}, func() {})

	// Act
	h.o.Check(context.Background())

	// Assert
	if m := owedCheck(t, h); m == nil || m.Escalated() {
		t.Fatalf("check %+v, want it still owed and not escalated", m)
	}
	if h.bannerRaised(desktopnotify.KindDeployChecked) || len(submissionsTo(h, "ws-fixer", BriefDeployCheckNotRun+" ")) != 0 {
		t.Fatal("the user or the lead was told of a round the daemon's exit cut")
	}
	if records := dlog.FilterRecords(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck}); len(records) != 0 {
		t.Fatalf("error records = %v, want the cut recorded at INFO only", records)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck,
		Message: "the deploy check was cut by the daemon's exit; the next boot's pass runs it again"}); !ok {
		t.Fatalf("records = %v, want the cut round recorded at INFO", h.logs.Records())
	}
}

// TestARoundFailureWithARecordedLeadThatCannotBeReopenedNotifiesTheUser
// pins that a recorded lead is enough to escalate to: the user is
// notified through it though it cannot be reopened now, and the check stays
// escalated and untold for the next pass to tell it.
func TestARoundFailureWithARecordedLeadThatCannotBeReopenedNotifiesTheUser(t *testing.T) {
	// Arrange: the recorded lead was closed, and cannot be reopened.
	h := checked(t)
	owe(t, h)
	leadIn(t, h, "ws-fixer", true)
	h.checks.reopenErr = errors.New("worktree gone")

	// Act
	h.o.Check(context.Background())

	// Assert
	if got := heldEscalation(t, h); got != "" {
		t.Fatalf("the escalation was told to %q, want it untold for the next pass", got)
	}
	if !h.bannerRaisedFor(desktopnotify.KindDeployChecked, "ws-fixer") {
		t.Fatal("the user was not notified through the recorded lead")
	}
	const what = "the merge queue lead could not be found, made or readied for the check"
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck, Message: what + "; the check is escalated to the user"})
	if !ok || !strings.Contains(fmt.Sprint(record.Context["error"]), "worktree gone") || record.Context["repo"] != string(deployCheckKey(h)) {
		t.Fatalf("records = %v, want the failure at ERROR with its cause and repository", h.logs.Records())
	}
	if brief := owedCheck(t, h).EscalationBrief; !strings.Contains(brief, what) || !strings.Contains(brief, "worktree gone") {
		t.Fatalf("the escalation says %q, want it to name what failed and its cause", brief)
	}
}

func TestAReleaseWhileTheLeadsFinishStandsLeavesTheQueueHeldAndSaysSo(t *testing.T) {
	approve := func(t *testing.T, h *harness) {
		if err := h.o.DecideDeployCheck(context.Background(), "ws-fixer", Decision{Kind: DeployCheckApprove, Summary: "clean"}); err != nil {
			t.Fatalf("DecideDeployCheck: %v", err)
		}
	}
	quiet := func(t *testing.T, h *harness) {
		q, ok, err := h.o.checkedQueueOf(context.Background(), deployCheckKey(h))
		if err != nil || !ok {
			t.Fatalf("checkedQueueOf = (%v, %v)", ok, err)
		}
		h.o.releaseQuiet(context.Background(), q, *owedCheck(t, h), wsm.CheckWindow{Start: deployStarted, Through: h.now}, dlog.Context{})
	}
	tests := []struct {
		name        string
		release     func(*testing.T, *harness)
		finish      bool
		wantHeld    bool
		wantMessage string
	}{
		{name: "an approval with a finish standing releases the check and the finish holds the queue", release: approve, finish: true, wantHeld: true,
			wantMessage: "the lead approved the deploy; the queue stays held for the merge queue lead's remediation finish under way, until the lead approves its deploy"},
		{name: "an approval with no finish standing releases the queue", release: approve,
			wantMessage: "the lead approved the deploy; the queue advances"},
		{name: "a quiet check's release with a finish standing leaves the queue held", release: quiet, finish: true, wantHeld: true,
			wantMessage: "the deploy is released and the lead is not run; the queue stays held for the merge queue lead's remediation finish"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			told(t, h, deployStarted, "turn-told")
			if tt.finish {
				standFinishAt(t, h, deployCheckKey(h), wsm.RemediationGating)
			}
			var kicked []wsm.RepoKey
			h.o.onKick = func(repo wsm.RepoKey) { kicked = append(kicked, repo) }

			// Act
			tt.release(t, h)

			// Assert
			if owedCheck(t, h) != nil {
				t.Fatalf("check %+v, want it released", owedCheck(t, h))
			}
			held, err := h.o.queueHeld(context.Background(), deployCheckKey(h))
			if err != nil || held != tt.wantHeld {
				t.Fatalf("queueHeld = (%v, %v), want %v", held, err, tt.wantHeld)
			}
			if len(kicked) == 0 {
				t.Fatal("the queue was not kicked after the release")
			}
			want := logLike{level: "info", op: opDeployCheck, text: tt.wantMessage}
			if tt.wantHeld {
				want.context = map[string]string{"held_by": heldByRemediationFinish, "check_released": "true"}
			}
			rec, ok := recordLike(h, want)
			if !ok {
				t.Fatalf("records = %v, want %q", h.logs.Records(), tt.wantMessage)
			}
			// A HELD QUEUE'S RECORD NEVER SAYS IT WAS RELEASED: only the check was.
			if _, said := rec.Context["released"]; tt.wantHeld && said {
				t.Fatalf("record %+v says released, want only check_released while the queue stays held", rec)
			}
		})
	}
}

func TestAChainsEndLeavesAFixsFinishUnderWayHoldingTheQueue(t *testing.T) {
	tests := []struct {
		name       string
		step       wsm.RemediationStep
		wantFinish bool
		wantHeld   bool
	}{
		{name: "a finish gating holds the queue past its chain's end", step: wsm.RemediationGating, wantFinish: true, wantHeld: true},
		{name: "a finish sent back to fix holds the queue past its chain's end", step: wsm.RemediationFixing, wantFinish: true, wantHeld: true},
		{name: "a finish landing holds the queue past its chain's end", step: wsm.RemediationLanding, wantFinish: true, wantHeld: true},
		{name: "a finish starting its deploy holds the queue past its chain's end", step: wsm.RemediationDeploying, wantFinish: true, wantHeld: true},
		{name: "a finish deployed is forgotten with its chain", step: wsm.RemediationDeployed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a fix's finish of the chain, serving no escalation.
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			told(t, h, deployStarted, "turn-told")
			standFinish(t, h, deployCheckKey(h), tt.step, false)
			ctx := context.Background()

			// Act: the chain's check is released, ending the chain.
			released, err := h.o.releaseCheck(ctx, deployCheckKey(h), *owedCheck(t, h), DeployCheckApproved)

			// Assert
			if err != nil || !released {
				t.Fatalf("releaseCheck = (%v, %v), want the check released", released, err)
			}
			if f := finishOf(t, h); (f != nil) != tt.wantFinish {
				t.Fatalf("finish %+v, want it kept %v", f, tt.wantFinish)
			}
			held, err := h.o.queueHeld(ctx, deployCheckKey(h))
			if err != nil || held != tt.wantHeld {
				t.Fatalf("queueHeld = (%v, %v), want %v", held, err, tt.wantHeld)
			}
		})
	}
}

func TestAFinishDeployingInARepositoryThatChecksNoDeploysIsEnded(t *testing.T) {
	tests := []struct {
		name       string
		step       wsm.RemediationStep
		dropChecks bool
		finishErr  error
		wantFinish bool
		wantKicked bool
		wantRecord logLike
	}{
		{name: "a finish deploying where no deploy owes a check is ended and the queue kicked", step: wsm.RemediationDeploying, dropChecks: true, wantKicked: true,
			wantRecord: logLike{level: "info", op: opRemediationFinish, text: "its finish is ended and holds the queue no more"}},
		{name: "a finish gating there is left to reach its deploy", step: wsm.RemediationGating, dropChecks: true, wantFinish: true},
		{name: "a finish deploying where deploys are checked is left to its deploy's check", step: wsm.RemediationDeploying, wantFinish: true},
		{name: "an unreadable list of finishes is recorded and leaves the finish holding", step: wsm.RemediationDeploying, dropChecks: true, finishErr: errors.New("database is locked"), wantFinish: true,
			wantRecord: logLike{level: "error", op: opDeployCheck, text: "could not end the remediation finishes deploying in a repository that checks no deploys"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			standFinish(t, h, deployCheckKey(h), tt.step, true)
			// A FINISH DEPLOYING STANDS COVERED: its deploy committed over its
			// landing (TestARepositoryCheckingNoDeploysEndsOnlyAFinishItsDeployCovered
			// covers one no deploy covered yet).
			coverLandings(t, h)
			if tt.dropChecks {
				h.config.DeployChecks = nil
			}
			ctx := context.Background()
			checkedNow, err := h.o.checkedQueues(ctx, opDeployCheck)
			if err != nil {
				t.Fatal(err)
			}
			h.db.mu.Lock()
			h.db.remediationFinishesErr = tt.finishErr
			h.db.mu.Unlock()
			var kicked []wsm.RepoKey
			h.o.onKick = func(repo wsm.RepoKey) { kicked = append(kicked, repo) }

			// Act
			h.o.releaseUnchecked(ctx, checkedNow)

			// Assert
			if f := finishOf(t, h); (f != nil) != tt.wantFinish {
				t.Fatalf("finish %+v, want it standing %v", f, tt.wantFinish)
			}
			if (len(kicked) > 0) != tt.wantKicked {
				t.Fatalf("kicked %v, want kicked %v", kicked, tt.wantKicked)
			}
			if tt.wantRecord.text != "" && !loggedLike(h, tt.wantRecord) {
				t.Fatalf("records = %v, want %+v", h.logs.Records(), tt.wantRecord)
			}
		})
	}
}

func TestQueueFinishesAtAnswersTheQueuesFinishesStandingAtTheSteps(t *testing.T) {
	tests := []struct {
		name      string
		elsewhere bool
		steps     []wsm.RemediationStep
		readErr   error
		want      int
		wantErr   bool
	}{
		{name: "a finish at one of the steps is answered", steps: []wsm.RemediationStep{wsm.RemediationGating, wsm.RemediationFixing}, want: 1},
		{name: "a finish at none of the steps is not", steps: []wsm.RemediationStep{wsm.RemediationDeploying}},
		{name: "another queue's finish is not", elsewhere: true, steps: []wsm.RemediationStep{wsm.RemediationFixing}},
		{name: "a failed read is answered", steps: []wsm.RemediationStep{wsm.RemediationFixing}, readErr: errors.New("database is locked"), wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			repo := deployCheckKey(h)
			if tt.elsewhere {
				repo = wsm.RepoKey(t.TempDir())
			}
			standFinish(t, h, repo, wsm.RemediationFixing, true)
			h.db.mu.Lock()
			h.db.remediationFinishesErr = tt.readErr
			h.db.mu.Unlock()

			// Act
			got, err := h.o.queueFinishesAt(context.Background(), deployCheckKey(h), tt.steps...)
			first, firstErr := h.o.queueFinishAt(context.Background(), deployCheckKey(h), tt.steps...)

			// Assert
			if (err != nil) != tt.wantErr || (firstErr != nil) != tt.wantErr {
				t.Fatalf("errors (%v, %v), want failed %v", err, firstErr, tt.wantErr)
			}
			if len(got) != tt.want || (first != nil) != (tt.want > 0) {
				t.Fatalf("queueFinishesAt = %+v, queueFinishAt = %+v; want %d", got, first, tt.want)
			}
		})
	}
}

func TestTheRosterLabelOfAQueueWhoseLeadWasSentBackToFix(t *testing.T) {
	tests := []struct {
		name      string
		readErr   error
		wantStage sidebar.MediationStage
		wantErr   bool
	}{
		{name: "a finish sent back to fix with no check owed is labelled fixing", wantStage: sidebar.MediationFixing},
		{name: "finishes that cannot be read are answered", readErr: errors.New("database is locked"), wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			standFinishAt(t, h, deployCheckKey(h), wsm.RemediationFixing)
			h.db.mu.Lock()
			h.db.remediationFinishesErr = tt.readErr
			h.db.mu.Unlock()

			// Act
			got, err := h.o.rosterDeployCheck(context.Background(), deployCheckKey(h))

			// Assert
			if tt.wantErr {
				if err == nil || got != nil {
					t.Fatalf("rosterDeployCheck = (%+v, %v), want the read's failure", got, err)
				}
				return
			}
			if err != nil || got == nil || got.Stage != tt.wantStage || got.Lead != "ws-fixer" {
				t.Fatalf("rosterDeployCheck = (%+v, %v), want the fixing label selecting the lead", got, err)
			}
		})
	}
}

func TestARoundWhoseLeadIsNotServedHereEndsDecidingNothing(t *testing.T) {
	tests := []struct {
		name     string
		standing ServingStanding
	}{
		{name: "a lead this daemon has not adopted yet", standing: NotYetAdopted},
		{name: "a lead this daemon handed to a successor", standing: TransferringAway},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			h.standing.stand("ws-fixer", tt.standing)

			// Act
			h.o.Check(context.Background())

			// Assert: nothing touched the lead.
			if len(h.checks.refreshed) != 0 || len(h.checks.resumed) != 0 || len(h.checks.reopened) != 0 || len(h.queue.submissions) != 0 {
				t.Fatalf("refreshed %v, shown %v, reopened %v, submitted %d; want the lead untouched",
					h.checks.refreshed, h.checks.resumed, h.checks.reopened, len(h.queue.submissions))
			}
			assertNotServedHere(t, h, tt.standing)
			if got := dlog.FilterRecords(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck, Message: notServedMessage(tt.standing)}); len(got) != 1 {
				t.Fatalf("records %v, want the round's end recorded once", got)
			}
		})
	}
}

func TestARoundWhoseServedLeadCannotBeRefreshedIsStillEscalated(t *testing.T) {
	// Arrange: the lead is served here, and its refresh fails for a
	// reason that is no standing.
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	h.checks.refreshErr = errors.New("rebase conflicts")

	// Act
	h.o.Check(context.Background())

	// Assert
	assertRoundFailureEscalated(t, h, "the merge queue lead could not be found, made or readied for the check", "rebase conflicts")
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "the lead's worktree could not be brought to the main branch's tip; it is not briefed"}); !ok {
		t.Fatalf("records = %v, want the refresh's failure at ERROR", h.logs.Records())
	}
}

func TestAQueueWithNoRecordedLeadIsNotGated(t *testing.T) {
	// Arrange: no lead is recorded, and no standing can be read: the
	// gate never asks one.
	h := checked(t)
	owe(t, h)
	h.standing.standingErr = errors.New("no standing is read for a queue with no lead")

	// Act
	h.o.Check(context.Background())

	// Assert
	if made := checkWorkspacesMade(h); !slices.Equal(made, []string{wsm.MergeQueueLeadName}) || len(intakeTellings(h)) != 1 {
		t.Fatalf("made %v, told %d; want the lead made and told", made, len(intakeTellings(h)))
	}
}

func TestALeadWhoseStandingCannotBeReadRunsNoRound(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	h.standing.standingErr = errors.New("unrecognized standing")

	// Act
	h.o.Check(context.Background())

	// Assert
	if len(h.checks.refreshed) != 0 || len(h.queue.submissions) != 0 {
		t.Fatalf("refreshed %v, submitted %d; want no round", h.checks.refreshed, len(h.queue.submissions))
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "could not read whether this daemon serves the queue's merge queue lead; its check's round is not run, and the next pass runs it"}); !ok {
		t.Fatalf("records = %v, want the unread standing at ERROR", h.logs.Records())
	}
}

func TestQueueKeyedFindsAListedQueueByItsKey(t *testing.T) {
	a := checkedQueue{registeredQueue: registeredQueue{key: wsm.RepoKey(t.TempDir())}}
	b := checkedQueue{registeredQueue: registeredQueue{key: wsm.RepoKey(t.TempDir())}}
	cases := []struct {
		name      string
		repo      wsm.RepoKey
		wantFound bool
		want      checkedQueue
	}{
		{name: "a listed key finds its queue", repo: b.key, wantFound: true, want: b},
		{name: "a key no queue has finds none", repo: wsm.RepoKey(t.TempDir())},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, found := queueKeyed([]checkedQueue{a, b}, tc.repo)

			// Assert
			if found != tc.wantFound || got.key != tc.want.key {
				t.Fatalf("queueKeyed = (%v, %v), want (%v, %v)", got.key, found, tc.want.key, tc.wantFound)
			}
		})
	}
}

func TestQueueKeyedFindsARegisteredQueueByItsKey(t *testing.T) {
	a := registeredQueue{key: wsm.RepoKey(t.TempDir()), repository: wsm.Repository{ID: "repo-a"}}
	b := registeredQueue{key: wsm.RepoKey(t.TempDir()), repository: wsm.Repository{ID: "repo-b"}}
	cases := []struct {
		name      string
		repo      wsm.RepoKey
		wantFound bool
		want      wsm.RepoID
	}{
		{name: "a registered key finds its queue", repo: b.key, wantFound: true, want: "repo-b"},
		{name: "a key no queue has finds none", repo: wsm.RepoKey(t.TempDir())},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, found := queueKeyed([]registeredQueue{a, b}, tc.repo)

			// Assert
			if found != tc.wantFound || got.repository.ID != tc.want {
				t.Fatalf("queueKeyed = (%v, %v), want (%v, %v)", got.repository.ID, found, tc.want, tc.wantFound)
			}
		})
	}
}

func TestHeldByWordsNamesEachHolder(t *testing.T) {
	tests := []struct {
		by   string
		want string
	}{
		{by: heldByRemediationFinish, want: "the merge queue lead's remediation finish under way, until the lead approves its deploy"},
		{by: heldByDeployingMerge, want: "a landed merge whose deploy owes its check next"},
		{by: heldByDeployCheck, want: "the check a newer deploy owes"},
	}
	for _, tt := range tests {
		t.Run(tt.by, func(t *testing.T) {
			// Act
			got := heldByWords(tt.by)

			// Assert
			if got != tt.want {
				t.Fatalf("heldByWords(%q) = %q, want %q", tt.by, got, tt.want)
			}
		})
	}
}

func TestATakenOverDeploysEndingIsRecordedOnItsOwedCheck(t *testing.T) {
	cases := []struct {
		name string
		// owes is whether the repository owes the taken-over deploy's check.
		owes bool
		// ended is the ending already recorded on that check, if any.
		ended       wsm.DeployEnding
		wantEnding  wsm.DeployEnding
		wantMessage string
	}{
		{name: "the owed check takes the ending, named by its start", owes: true, wantEnding: wsm.DeployStoppedShort,
			wantMessage: "recorded how the taken-over deploy ended on its check"},
		{name: "a repository that owes no check records nothing", wantMessage: "no check awaited the taken-over deploy's ending"},
		{name: "a check whose deploy already ended keeps its ending", owes: true, ended: wsm.DeployFinished, wantEnding: wsm.DeployFinished,
			wantMessage: "no check awaited the taken-over deploy's ending"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			if tc.owes {
				owe(t, h)
			}
			if tc.ended != "" {
				if err := h.o.NoteDeployEnding(context.Background(), deployStarted, tc.ended); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			err := h.o.NoteTakenOverDeployEnding(context.Background(), wsm.DeployStoppedShort)

			// Assert
			m := owedCheck(t, h)
			if err != nil || (m == nil) == tc.owes || (m != nil && m.DeployEnding != tc.wantEnding) {
				t.Fatalf("NoteTakenOverDeployEnding = %v, check %+v; want ending %q", err, m, tc.wantEnding)
			}
			rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck, Message: tc.wantMessage})
			if !ok {
				t.Fatalf("records = %v, want %q at info", h.logs.Records(), tc.wantMessage)
			}
			if tc.owes && tc.ended == "" && rec.Context["deploy_started"] != deployStarted.Format(time.RFC3339Nano) {
				t.Fatalf("record context = %v, want deploy_started %s", rec.Context, deployStarted.Format(time.RFC3339Nano))
			}
		})
	}
}

func TestATakenOverDeployMakesItsProductionChecksDue(t *testing.T) {
	// Arrange
	h := production(t)
	owe(t, h)

	// Act
	err := h.o.NoteTakenOverDeployEnding(context.Background(), wsm.DeployFinished)

	// Assert
	c, readErr := h.db.ProductionCheckOf(context.Background(), deployCheckKey(h))
	if err != nil || readErr != nil || c == nil || !c.Since.Equal(priorDeploy) || !c.Until.Equal(deployStarted) {
		t.Fatalf("NoteTakenOverDeployEnding = %v, ProductionCheckOf = (%+v, %v); want the span %v to %v due", err, c, readErr, priorDeploy, deployStarted)
	}
	rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opProduction, Message: "the deploy ended; its production checks are due"})
	if !ok || rec.Context["taken_over"] != true {
		t.Fatalf("records = %v, want the due spans recorded as taken over", h.logs.Records())
	}
}

func TestATakenOverDeploysStartThatCannotBeReadIsAnsweredAndRecorded(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	h.db.mu.Lock()
	h.db.owedStartErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	err := h.o.NoteTakenOverDeployEnding(context.Background(), wsm.DeployFinished)

	// Assert
	if err == nil {
		t.Fatal("NoteTakenOverDeployEnding = nil, want the failure answered")
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "could not read the start of the check the taken-over deploy owes; the intake is told without its ending"}); !ok {
		t.Fatalf("records = %v, want the failure at ERROR", h.logs.Records())
	}
}

func TestATakenOverCrashIsRecordedAndPanics(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("NoteTakenOverDeployEnding(DaemonCrashed) returned; want a panic")
		}
		if _, ok := h.recordFor("error", opDeployCheck); !ok {
			t.Fatalf("records = %v, want the violation at ERROR", h.logs.Records())
		}
	}()

	// Act
	_ = h.o.NoteTakenOverDeployEnding(context.Background(), wsm.DaemonCrashed)
}
