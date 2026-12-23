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

	"zettel/daemon/internal/desktopnotify"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/handovercheck"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/semver"
	"zettel/daemon/internal/wsm"
)

// The main branch's tip before and after the remediation lands.
const (
	tipBefore = "1111111111111111111111111111111111111111"
	tipAfter  = "2222222222222222222222222222222222222222"
)

// aRemediationPatch is a remediation finish's version increment.
var aRemediationPatch = &wsm.VersionIncrement{Part: semver.Patch, ChangelogLine: "fix the reaper"}

// finishing is a checked harness whose chain's intake dispatched a fix to
// remediation workspace "ws-fixer", whose branch "feature" holds the main
// branch's tip tipBefore and lands at tipAfter.
func finishing(t *testing.T) *harness {
	t.Helper()
	h := checked(t)
	// A REMEDIATION LANDS WHERE A LOCAL MERGE TESTS AND VERSIONS.
	checks := h.config.DeployChecks
	h.config = localMergeConfig()
	h.config.DeployChecks = checks
	// THE CLOCK READS AFTER THE DEPLOY THE FIX IS DISPATCHED FOR.
	h.mu.Lock()
	h.now = deployStarted.Add(time.Minute)
	h.mu.Unlock()
	owe(t, h)
	withLead(t, h)
	h.register("ws-fixer", "deploy-remediation-x")
	if _, err := h.db.DispatchDeployCheck(context.Background(), deployCheckKey(h), deployStarted, deployStarted, aFixerTurn); err != nil {
		t.Fatal(err)
	}
	h.git.mu.Lock()
	if h.git.mainWorktrees == nil {
		h.git.mainWorktrees = map[string]string{}
	}
	h.git.mainWorktrees[h.sourceD] = h.targetD
	h.git.refSeqs["HEAD"] = []string{tipBefore, tipBefore, tipAfter}
	h.git.ancestry[tipBefore+">HEAD"] = true
	h.git.mu.Unlock()
	return h
}

// finishOf reads ws-fixer's finish.
func finishOf(t *testing.T, h *harness) *wsm.RemediationFinish {
	t.Helper()
	f, err := h.db.RemediationFinishOf(context.Background(), "ws-fixer")
	if err != nil {
		t.Fatalf("RemediationFinishOf: %v", err)
	}
	return f
}

func TestLandsDirectlyAnswersTheWorkspaceAFixIsDispatchedTo(t *testing.T) {
	tests := []struct {
		name string
		ws   ids.WorkspaceID
		want bool
	}{
		{name: "the merge queue lead", ws: "ws-fixer", want: true},
		{name: "any other workspace", ws: theWorkspace},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)

			// Act
			got, err := h.o.LandsDirectly(context.Background(), tt.ws)

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("LandsDirectly = (%v, %v), want %v", got, err, tt.want)
			}
		})
	}
}

func TestARemediationFinishGatesLandsDirectlyAndDeploys(t *testing.T) {
	// Arrange
	h := finishing(t)

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	f := finishOf(t, h)
	if f == nil || f.Step != wsm.RemediationDeploying || f.LandedHead != tipAfter {
		t.Fatalf("finish %+v, want it deploying having landed %s", f, tipAfter)
	}
	// The landing lands the commit its gate passed on, without a second
	// suite: land-direct.sh --gated-at COMMIT REPO PART LINE BRANCH.
	if len(h.runner.argv) != 1 || len(h.hooks.runs) != 1 || h.hooks.runs[0].argv[2] != "--gated-at" || h.hooks.runs[0].argv[3] == "" ||
		h.hooks.runs[0].argv[5] != "patch" || h.hooks.runs[0].argv[6] != "fix the reaper" {
		t.Fatalf("gate runs %v, landing runs %+v; want one full gate and one direct landing of a patch at its gated commit", h.runner.argv, h.hooks.runs)
	}
	h.db.mu.Lock()
	closed, closure, merged := h.db.closed["ws-fixer"], h.db.closures["ws-fixer"], !h.db.mergedAt["ws-fixer"].IsZero()
	h.db.mu.Unlock()
	if !closed || closure.By != wsm.FinishByMerge || !merged {
		t.Fatalf("closed %v by %q, merged %v; want it closed as a landed merge", closed, closure.By, merged)
	}
	if h.rollout.fired != 1 {
		t.Fatalf("rollout fired %d, want once", h.rollout.fired)
	}
	if m := owedCheck(t, h); m == nil || !m.Dispatched {
		t.Fatalf("check %+v, want the queue still held for the fix's deploy", m)
	}
	if !slices.Contains(h.meter.recordedFor(string(theRepository)), "remediation_gates:"+RemediationGateLanded+":0") {
		t.Fatalf("recorded %v, want the landing's gate rounds named for %s", h.meter.byRepository, theRepository)
	}

	// Act: the deploy that carries the fix commits and begins.
	coverLandings(t, h)
	oweAt(t, h, h.now.Add(time.Minute))

	// Assert
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeployed {
		t.Fatalf("finish %+v, want it deployed once its deploy began", f)
	}
	if m := owedCheck(t, h); m == nil || m.Dispatched || m.ChainRedeploys != 1 {
		t.Fatalf("check %+v, want the fix's deploy owing the chain's next check", m)
	}
}

func TestARemediationsDeployOwesTheLeadsCompactionBeforeTheRollout(t *testing.T) {
	tests := []struct {
		name    string
		notOwed bool
		oweErr  error
		level   string
		message string
		context dlog.Context
	}{
		{name: "an owed compaction is recorded at INFO", level: "info",
			message: "owed the merge queue lead's compaction to its next start",
			context: dlog.Context{"workspace": "ws-fixer", "owed": true}},
		{name: "a lead with nothing to compact is recorded at INFO", notOwed: true, level: "info",
			message: "owed the merge queue lead's compaction to its next start",
			context: dlog.Context{"workspace": "ws-fixer", "owed": false}},
		{name: "a compaction that cannot be owed is recorded at ERROR and the rollout still starts", oweErr: errors.New("database is locked"), level: "error",
			message: "the merge queue lead's compaction could not be owed to its next start",
			context: dlog.Context{"workspace": "ws-fixer", "error": "database is locked"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a context far under the quiet check's bound.
			h := finishing(t)
			h.checks.contextTokens = 1
			h.checks.notOwed, h.checks.oweErr = tt.notOwed, tt.oweErr

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if err != nil {
				t.Fatalf("FinishRemediation: %v", err)
			}
			if !slices.Equal(h.checks.owed, []ids.WorkspaceID{"ws-fixer"}) || !slices.Equal(h.checks.firedAtOwe, []int{0}) {
				t.Fatalf("owed %v with the rollout told %v times, want the lead owed once before the rollout is told", h.checks.owed, h.checks.firedAtOwe)
			}
			if h.rollout.fired != 1 {
				t.Fatalf("rollout fired %d, want once", h.rollout.fired)
			}
			if len(h.checks.compacted) != 0 {
				t.Fatalf("compacted %v, want no compacting start beside the rollout", h.checks.compacted)
			}
			record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: tt.level, Operation: opDeployCheck, Message: tt.message})
			if !ok {
				t.Fatalf("records = %v, want %q at %s", h.logs.Records(), tt.message, tt.level)
			}
			for key, want := range tt.context {
				if record.Context[key] != want {
					t.Fatalf("record context %v, want %s=%v", record.Context, key, want)
				}
			}
		})
	}
}

func TestARemediationThatDoesNotDeployCompactsNothing(t *testing.T) {
	// Arrange: the gate fails, so nothing lands or deploys.
	h := finishing(t)
	h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	if len(h.checks.compacted) != 0 || len(h.checks.owed) != 0 {
		t.Fatalf("compacted %v, owed %v; want none before a deploy starts", h.checks.compacted, h.checks.owed)
	}
}

func TestARemediationFinishSendsTheWorkspaceBackToWork(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(h *harness)
		wantBrief  string
		wantOrigin conversationv1.PromptOrigin
		wantGates  int
	}{
		{name: "a branch that does not hold the main branch's tip rebases first", wantBrief: BriefRemediationBehind,
			arrange: func(h *harness) { h.git.ancestry[tipBefore+">HEAD"] = false }},
		{name: "a failing gate is fixed", wantBrief: BriefRemediationGateFailed, wantGates: 1,
			arrange: func(h *harness) { h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}} }},
		{name: "a branch whose build cannot hand over to the tip's is fixed", wantBrief: BriefRemediationGateFailed, wantGates: 1,
			arrange: func(h *harness) {
				h.git.changed = []string{"modules/app/zettel/daemon/internal/wsm/x.go"}
				h.handover.answer(handovercheck.Verdict{Failed: "the tip's incumbent could not read the joined file"}, nil)
			}},
		{name: "a branch that does not merge cleanly rebases first", wantBrief: BriefRemediationBehind, wantGates: 1,
			arrange: func(h *harness) { h.hooks.exits["feature"] = 1 }},
		{name: "a landing refused because the main branch moved during the gate rebases first", wantBrief: BriefRemediationBehind, wantGates: 1,
			arrange: func(h *harness) { h.hooks.exits["feature"] = landDirectRefused }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			h.git.mu.Lock()
			tt.arrange(h)
			h.git.mu.Unlock()

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if err != nil {
				t.Fatalf("FinishRemediation: %v", err)
			}
			f := finishOf(t, h)
			if f == nil || f.Step != wsm.RemediationFixing || f.GateRounds != 1 {
				t.Fatalf("finish %+v, want it fixing after one round", f)
			}
			subs := h.queue.submissions
			if len(subs) != 1 || subs[0].WS != "ws-fixer" || subs[0].Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR {
				t.Fatalf("submitted %+v, want the remediation resumed once", subs)
			}
			if got := h.briefValues[len(h.briefValues)-1]; got["attempt"] != "1" || len(h.runner.argv) != tt.wantGates || h.rollout.fired != 0 {
				t.Fatalf("brief values %v, gates %d, rollouts %d; want attempt 1, %d gates and no deploy", got, len(h.runner.argv), h.rollout.fired, tt.wantGates)
			}
			// THE NEXT FINISH GATES AGAIN.
			h.git.mu.Lock()
			h.git.ancestry[tipBefore+">HEAD"] = true
			h.git.ancestry[tipAfter+">HEAD"] = true
			h.git.mu.Unlock()
			h.hooks.exits["feature"] = 0
			h.handover.answer(handovercheck.Verdict{}, nil)
			if err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch); err != nil {
				t.Fatalf("FinishRemediation again: %v", err)
			}
			if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeploying {
				t.Fatalf("finish %+v, want the second finish landed", f)
			}
		})
	}
}

func TestARemediationPastItsFixingBoundIsEscalatedForTheIntake(t *testing.T) {
	// Arrange: MaxFixAttempts failed gates already.
	h := finishing(t)
	ctx := context.Background()
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
		t.Fatal(err)
	}
	for i := 0; i < MaxFixAttempts; i++ {
		if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationFixing, deployStarted); err != nil {
			t.Fatal(err)
		}
		if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
			t.Fatal(err)
		}
	}
	h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}
	f := finishOf(t, h)

	// Act
	h.o.runRemediationFinish(ctx, *f)

	// Assert
	if heldEscalation(t, h) != "ws-fixer" || !h.bannerRaised(desktopnotify.KindDeployChecked) {
		t.Fatalf("check %+v, banner %v; want the chain escalated and the queue held for the user", owedCheck(t, h), h.bannerRaised(desktopnotify.KindDeployChecked))
	}
	if !slices.Contains(h.meter.all(), "remediation_gates:"+RemediationGateGivenUp+":4") {
		t.Fatalf("recorded %v; want the rounds given up", h.meter.all())
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish,
		Message: "the merge queue lead cannot land its fix; the chain is escalated to the user and the queue is held for them"}); !ok {
		t.Fatalf("records = %v, want the escalation at ERROR", h.logs.Records())
	}
}

func TestARemediationFinishIsRefusedWhereItCannotRun(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		version *wsm.VersionIncrement
		wantArm string
	}{
		{name: "a versioned repository's finish names its increment", wantArm: ArmVersionIncrementRequired},
		{name: "an unversioned repository's finish names none", version: aRemediationPatch, wantArm: ArmVersionIncrementUnexpected,
			arrange: func(t *testing.T, h *harness) { h.config.PreDeploy.LocalMerge.VersionTag = nil }},
		{name: "a finish already running", version: aRemediationPatch, wantArm: ArmAlreadyMerging,
			arrange: func(t *testing.T, h *harness) {
				if _, err := h.db.BeginRemediationFinish(context.Background(), wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
					t.Fatal(err)
				}
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			if tt.arrange != nil {
				tt.arrange(t, h)
			}

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", tt.version)

			// Assert
			var refused *RefusalError
			if !errors.As(err, &refused) || refused.Arm != tt.wantArm {
				t.Fatalf("FinishRemediation = %v, want the %s refusal", err, tt.wantArm)
			}
			if len(h.runner.argv) != 0 {
				t.Fatalf("gate runs %v, want none", h.runner.argv)
			}
			if tt.wantArm == ArmAlreadyMerging {
				if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opRemediationFinish, Message: "refused a remediation finish while its finish runs"}); !ok {
					t.Fatalf("records = %v, want the refusal at INFO: the caller is answered", h.logs.Records())
				}
			}
		})
	}
}

func TestAFinishOfAWorkspaceNoFixIsDispatchedToFailsLoudly(t *testing.T) {
	// Arrange
	h := finishing(t)

	// Act
	err := h.o.FinishRemediation(context.Background(), theWorkspace, aRemediationPatch)

	// Assert
	if err == nil {
		t.Fatal("FinishRemediation finished a workspace no fix is dispatched to")
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish,
		Message: "a direct finish reached a workspace that lands through the queue"}); !ok {
		t.Fatalf("records = %v, want the failure at ERROR", h.logs.Records())
	}
}

// unscriptedHead is what the fake git resolves an unscripted ref to: the
// commit finishing(t)'s gate passes on.
const unscriptedHead = "0000000000000000000000000000000000000000"

// stepFailedRecord is the record of a finish step that failed without a cut.
const stepFailedRecord = "the remediation's finish step failed; it goes back to its lead to finish again"

// landingFinish records ws-fixer's finish at its landing, its gate passed on
// unscriptedHead, as a daemon taking it up finds it.
func landingFinish(t *testing.T, h *harness) wsm.RemediationFinish {
	t.Helper()
	ctx := context.Background()
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted, Version: aRemediationPatch}); err != nil {
		t.Fatal(err)
	}
	if moved, err := h.db.PassRemediationGate(ctx, "ws-fixer", unscriptedHead, deployStarted); err != nil || !moved {
		t.Fatalf("PassRemediationGate = (%v, %v)", moved, err)
	}
	return *finishOf(t, h)
}

func TestALandingThatFailsGoesBackToItsLead(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(h *harness)
		onMain     bool
		wantWhy    string
		wantLanded string
	}{
		{name: "a landing that exits with an operational error",
			arrange: func(h *harness) {
				h.hooks.exits["feature"] = 2
				h.hooks.outputs["feature"] = "land-direct: could not commit the changelog line"
			},
			wantWhy: "failed (exit 2): land-direct: could not commit the changelog line", wantLanded: "no: your gated commit"},
		{name: "a landing cut by its bound after its merge",
			arrange: func(h *harness) {
				h.hooks.timeouts["feature"] = true
				h.hooks.outputs["feature"] = "[land-direct] merged feature into master"
			},
			onMain:  true,
			wantWhy: "outlived its bound of 16s", wantLanded: "yes: your gated commit"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			tt.arrange(h)
			h.git.mu.Lock()
			h.git.ancestry[unscriptedHead+">HEAD"] = tt.onMain
			h.git.mu.Unlock()

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if err != nil {
				t.Fatalf("FinishRemediation: %v", err)
			}
			if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationFixing || f.GateRounds != 1 {
				t.Fatalf("finish %+v, want it sent back to fixing after one round", f)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish, Message: stepFailedRecord}); !ok {
				t.Fatalf("records = %v, want the failed step at ERROR", h.logs.Records())
			}
			h.mu.Lock()
			name, values := h.briefNames[len(h.briefNames)-1], h.briefValues[len(h.briefValues)-1]
			h.mu.Unlock()
			if name != BriefRemediationFailed || values["step"] != string(wsm.RemediationLanding) || !strings.Contains(values["why"], tt.wantWhy) ||
				!strings.HasPrefix(values["landed"], tt.wantLanded) || values["main_branch"] != "master" || values["attempt"] != "1" {
				t.Fatalf("brief %s with %v, want %s naming the landing step, why %q and landed %q", name, values, BriefRemediationFailed, tt.wantWhy, tt.wantLanded)
			}
			subs := h.queue.submissions
			if len(subs) != 1 || subs[0].WS != "ws-fixer" || subs[0].Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR {
				t.Fatalf("submitted %+v, want the lead briefed once", subs)
			}
		})
	}
}

func TestALandingCutByTheDaemonsExitIsLeftForTheNextDaemon(t *testing.T) {
	// Arrange: the landing parks until the daemon's exit cuts it.
	h := finishing(t)
	f := landingFinish(t, h)
	entered, _ := h.hooks.hold("feature", "")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	done := make(chan struct{})

	// Act
	go func() {
		defer close(done)
		h.o.runRemediationFinish(ctx, f)
	}()
	<-entered
	cancel()
	<-done

	// Assert
	if got := finishOf(t, h); got == nil || got.Step != wsm.RemediationLanding || got.GateRounds != 0 {
		t.Fatalf("finish %+v, want it still landing for the next daemon", got)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck,
		Message: "the deploy check was cut by the daemon's exit; the next boot's pass runs it again"}); !ok {
		t.Fatalf("records = %v, want the cut at INFO", h.logs.Records())
	}
	if _, failed := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error"}); failed {
		t.Fatalf("records = %v, want no ERROR for a cut", h.logs.Records())
	}
	if len(h.briefNames) != 0 || len(h.queue.submissions) != 0 {
		t.Fatalf("briefs %v, submissions %+v; want the lead not briefed", h.briefNames, h.queue.submissions)
	}
}

func TestAFailedLandingPastTheLastAttemptIsEscalated(t *testing.T) {
	// Arrange: MaxFixAttempts rounds spent, and the last gate's landing fails.
	h := finishing(t)
	f := exhaustedGatingFinish(t, h)
	h.hooks.exits["feature"] = 2

	// Act
	h.o.runRemediationFinish(context.Background(), f)

	// Assert
	if got := finishOf(t, h); got != nil {
		t.Fatalf("finish %+v, want it ended", got)
	}
	if heldEscalation(t, h) != "ws-fixer" {
		t.Fatalf("check %+v, want the chain escalated for the lead", owedCheck(t, h))
	}
	if !slices.Contains(h.meter.all(), "remediation_gates:"+RemediationGateGivenUp+":4") {
		t.Fatalf("recorded %v; want the rounds given up", h.meter.all())
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish, Message: stepFailedRecord}); !ok {
		t.Fatalf("records = %v, want the failed step at ERROR", h.logs.Records())
	}
	if slices.Contains(h.briefNames, BriefRemediationFailed) {
		t.Fatalf("briefs %v, want no brief past the last attempt", h.briefNames)
	}
}

func TestAFailedFinishStepThatCannotBeSentBackIsAbandonedToTheUser(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness) wsm.RemediationFinish
	}{
		{name: "its brief cannot be composed",
			arrange: func(t *testing.T, h *harness) wsm.RemediationFinish {
				delete(h.briefs, BriefRemediationFailed)
				return landingFinish(t, h)
			}},
		{name: "whether its gated commit is on the main branch cannot be read",
			arrange: func(t *testing.T, h *harness) wsm.RemediationFinish {
				h.git.mu.Lock()
				h.git.ancestryErrs = map[string]error{unscriptedHead + ">HEAD": errors.New("git: object store unreadable")}
				h.git.mu.Unlock()
				return landingFinish(t, h)
			}},
		{name: "its step's own send-back failed, so it already stands at fixing",
			arrange: func(t *testing.T, h *harness) wsm.RemediationFinish {
				delete(h.briefs, BriefRemediationBehind)
				h.hooks.exits["feature"] = 1
				return landingFinish(t, h)
			}},
		{name: "its finish is no longer recorded",
			arrange: func(t *testing.T, h *harness) wsm.RemediationFinish {
				f := landingFinish(t, h)
				if _, err := h.db.EndRemediationFinish(context.Background(), "ws-fixer"); err != nil {
					t.Fatal(err)
				}
				return f
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			h.hooks.exits["feature"] = 2
			f := tt.arrange(t, h)

			// Act
			h.o.runRemediationFinish(context.Background(), f)

			// Assert
			if got := finishOf(t, h); got != nil {
				t.Fatalf("finish %+v, want it ended", got)
			}
			if heldEscalation(t, h) != "ws-fixer" {
				t.Fatalf("check %+v, want the chain escalated and the queue held for the user", owedCheck(t, h))
			}
			rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish,
				Message: "the merge queue lead cannot land its fix; the chain is escalated to the user and the queue is held for them"})
			if !ok || !strings.Contains(fmt.Sprint(rec.Context["summary"]), "failed at its landing step and could not be sent back to it") {
				t.Fatalf("records = %v, want the escalation naming the failed step", h.logs.Records())
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish, Message: stepFailedRecord}); !ok {
				t.Fatalf("records = %v, want the failed step at ERROR", h.logs.Records())
			}
			for _, sub := range h.queue.submissions {
				if sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR {
					t.Fatalf("submitted %+v, want no brief to fix: only the escalation", h.queue.submissions)
				}
			}
		})
	}
}

func TestAFailedFinishStepThatCanBeNeitherSentBackNorAbandonedIsRecorded(t *testing.T) {
	// Arrange: the check the brief is for and the abandonment reads cannot
	// be read.
	h := finishing(t)
	f := landingFinish(t, h)
	h.hooks.exits["feature"] = 2
	h.db.mu.Lock()
	h.db.deployCheckErr = errors.New("wsm: database is locked")
	h.db.mu.Unlock()

	// Act
	h.o.runRemediationFinish(context.Background(), f)

	// Assert
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish,
		Message: "the remediation's failed finish could not be sent back to its lead nor put before the user; it holds the queue until a daemon takes it up"}); !ok {
		t.Fatalf("records = %v, want the last resort at ERROR", h.logs.Records())
	}
	if got := finishOf(t, h); got == nil {
		t.Fatal("finish ended, want it standing: nothing could end it")
	}
}

func TestAnAlreadyLandedBranchStillRunsTheLandingScript(t *testing.T) {
	// Arrange: the main branch already holds the branch's head, as a landing
	// cut after its merge leaves it.
	h := finishing(t)
	h.git.mu.Lock()
	h.git.ancestry[unscriptedHead+">"+tipBefore] = true
	h.git.mu.Unlock()

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	if runs := h.hooks.ran(); len(runs) != 1 || runs[0].argv[2] != "--gated-at" || runs[0].argv[3] != unscriptedHead {
		t.Fatalf("landing runs %+v, want the script run once to complete the landing", runs)
	}
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeploying || h.rollout.fired != 1 {
		t.Fatalf("finish %+v, rollouts %d; want it deploying", f, h.rollout.fired)
	}
}

func TestALandingRefusedForTheMainBranchMovingIsNotParked(t *testing.T) {
	// Arrange
	h := finishing(t)
	h.hooks.exits["feature"] = landDirectRefused

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	if _, failed := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish, Message: stepFailedRecord}); failed {
		t.Fatalf("records = %v, want the refusal sent back as a branch behind, not as a failed step", h.logs.Records())
	}
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationFixing || f.GateRounds != 1 {
		t.Fatalf("finish %+v, want it fixing after one counted round", f)
	}
}

func TestAResumedFinishNeverLandsAnUngatedHead(t *testing.T) {
	// Arrange: the branch reads the gated commit through the gate, then
	// another when the landing reads it.
	h := finishing(t)
	record, err := h.db.Workspace(context.Background(), "ws-fixer")
	if err != nil {
		t.Fatal(err)
	}
	const ungated = "3333333333333333333333333333333333333333"
	h.git.mu.Lock()
	h.git.refSeqs[record.Branch] = []string{tipBefore, tipBefore, ungated}
	h.git.mu.Unlock()

	// Act
	err = h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	f := finishOf(t, h)
	if err != nil || f == nil || f.Step != wsm.RemediationFixing || len(h.hooks.runs) != 0 {
		t.Fatalf("FinishRemediation = %v, finish %+v, landings %d; want it sent back to work, nothing landed", err, f, len(h.hooks.runs))
	}
}

func TestATakenUpFinishWhoseDeployBeganIsDeployed(t *testing.T) {
	// Arrange: a finish recorded deploying before a restart, its deploy
	// begun since.
	h := finishing(t)
	ctx := context.Background()
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationLanding, deployStarted); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.RecordRemediationLanded(ctx, "ws-fixer", tipAfter, nil, deployStarted.Add(time.Second)); err != nil {
		t.Fatal(err)
	}
	coverLandings(t, h)
	if _, err := h.db.OweDeployCheck(ctx, deployCheckKey(h), deployStarted.Add(time.Minute), ""); err != nil {
		t.Fatal(err)
	}

	// Act
	h.o.resumeRemediationFinishes(ctx)

	// Assert
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeployed || h.rollout.fired != 0 {
		t.Fatalf("finish %+v, rollouts %d; want it deployed and no second deploy", f, h.rollout.fired)
	}
}

func TestADeployedEscalationsFinishIsEnded(t *testing.T) {
	// Arrange: the lead's finish for an escalation stands deploying.
	h := finishing(t)
	ctx := context.Background()
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted, ServesEscalation: true}); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationDeploying, deployStarted); err != nil {
		t.Fatal(err)
	}
	coverLandings(t, h)

	// Act: its deploy begins.
	err := h.o.OweDeployChecks(ctx, deployStarted.Add(time.Minute))

	// Assert
	f, readErr := h.db.RemediationFinishOf(ctx, "ws-fixer")
	if err != nil || readErr != nil || f != nil {
		t.Fatalf("OweDeployChecks = %v; finish %+v (%v), want the escalation's finish ended at its deploy", err, f, readErr)
	}
}

// TestTheRemediationsResumeBriefsTakeTheValuesTheResumeSupplies composes each
// brief a remediation is resumed with from the checked-in prompts, with
// exactly the values resumeRemediation passes: the behind brief once lacked
// the attempt placeholders the resume adds, and stranded the finish
// (2026-11-15 18:56, deploy-escalation-20261115-174608).
func TestTheRemediationsResumeBriefsTakeTheValuesTheResumeSupplies(t *testing.T) {
	tests := []struct {
		brief  string
		values map[string]string
	}{
		{brief: BriefRemediationGateFailed, values: map[string]string{"archive_path": "/a", "failing_tests": "TestX"}},
		{brief: BriefRemediationBehind, values: map[string]string{"main_branch": "master", "why": "behind"}},
		{brief: BriefRemediationFailed, values: map[string]string{"main_branch": "master", "step": "landing", "why": "outlived its bound", "landed": "yes"}},
	}
	for _, tt := range tests {
		t.Run(tt.brief, func(t *testing.T) {
			// Arrange: the values resumeRemediation adds to every brief.
			tt.values["attempt"], tt.values["max_attempts"] = "1", fmt.Sprint(MaxFixAttempts)

			// Act
			_, err := BriefsFrom("../../../prompts")(tt.brief, tt.values)

			// Assert
			if err != nil {
				t.Fatalf("compose %s: %v", tt.brief, err)
			}
		})
	}
}

func TestABranchThatMovedWhileItsGateRanIsSentBackNotLanded(t *testing.T) {
	// Arrange: the branch's head reads one commit before the gate and
	// another after it passes.
	h := finishing(t)
	record, err := h.db.Workspace(context.Background(), "ws-fixer")
	if err != nil {
		t.Fatal(err)
	}
	h.git.mu.Lock()
	h.git.refSeqs[record.Branch] = []string{"1111111111111111111111111111111111111111", "3333333333333333333333333333333333333333"}
	h.git.mu.Unlock()

	// Act
	err = h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	f := finishOf(t, h)
	if err != nil || f == nil || f.Step != wsm.RemediationFixing || len(h.hooks.runs) != 0 {
		t.Fatalf("FinishRemediation = %v, finish %+v, landings %d; want it sent back to work, nothing landed", err, f, len(h.hooks.runs))
	}
}

// TestAFinishedRemediationKeepsItsSessionAndReturnsOnlyWithWork covers the
// owner's 2026-11-20 ruling: the lead stands in remote control for good,
// so its finish never ends its session.
func TestAFinishedRemediationKeepsItsSessionAndReturnsOnlyWithWork(t *testing.T) {
	tests := []struct {
		name        string
		arrange     func(h *harness)
		wantResumed []ids.WorkspaceID
	}{
		{name: "a finish that lands keeps its session"},
		{name: "a gate that fails brings it back for its brief", wantResumed: []ids.WorkspaceID{"ws-fixer"},
			arrange: func(h *harness) { h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}} }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			asMergeQueueLead(h, "ws-fixer")
			if tt.arrange != nil {
				h.git.mu.Lock()
				tt.arrange(h)
				h.git.mu.Unlock()
			}

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if err != nil || len(h.stoppedSessions) != 0 || !slices.Equal(h.checks.resumed, tt.wantResumed) {
				t.Fatalf("FinishRemediation = %v, stopped %v, resumed %v; want its session left running and resumed %v", err, h.stoppedSessions, h.checks.resumed, tt.wantResumed)
			}
		})
	}
}

// TestAFinishedWorkspacesGateWaitsForItsTurnToEnd covers the owner's
// 2026-11-17 ruling: the finish command is never cut mid-run, so the gate
// awaits the turn that finished; a wait that fails is recorded and the
// finish still lands.
func TestAFinishedWorkspacesGateWaitsForItsTurnToEnd(t *testing.T) {
	tests := []struct {
		name         string
		awaitErr     error
		openTurnsErr error
		wantAwaited  bool
		wantRecord   string
	}{
		{name: "the turn that finished ends, then the gate runs", wantAwaited: true},
		{name: "a turn that cannot be awaited is recorded", awaitErr: errors.New("watcher gone"), wantAwaited: true,
			wantRecord: "the finished workspace's turn could not be awaited; its gate runs without waiting for it"},
		{name: "open turns that cannot be read are recorded", openTurnsErr: errors.New("database is locked"),
			wantRecord: "the finished workspace's open turns could not be read; its gate runs without waiting for them"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			h.db.mu.Lock()
			h.db.turns["ws-fixer"] = []wsm.Turn{{ID: "t-finish", Workspace: "ws-fixer"}}
			h.db.openTurnsErr = tt.openTurnsErr
			h.db.mu.Unlock()
			awaited := make(chan ids.TurnID, 1)
			h.mu.Lock()
			h.awaitStarted, h.awaitErr = awaited, tt.awaitErr
			h.mu.Unlock()

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			select {
			case turn := <-awaited:
				if !tt.wantAwaited || turn != "t-finish" {
					t.Fatalf("awaited %q, want awaited %v the turn that finished", turn, tt.wantAwaited)
				}
			default:
				if tt.wantAwaited {
					t.Fatal("the turn that finished was never awaited")
				}
			}
			h.db.mu.Lock()
			h.db.openTurnsErr = nil
			h.db.mu.Unlock()
			if f := finishOf(t, h); err != nil || f == nil || f.Step != wsm.RemediationDeploying {
				t.Fatalf("FinishRemediation = %v, finish %+v; want it landed", err, f)
			}
			if tt.wantRecord != "" {
				if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish, Message: tt.wantRecord}); !ok {
					t.Fatalf("records = %v, want %q at ERROR", h.logs.Records(), tt.wantRecord)
				}
			}
		})
	}
}

// asMergeQueueLead records WS as its repository's merge queue lead, as
// production always records the workspace a finish lands directly for.
func asMergeQueueLead(h *harness, ws ids.WorkspaceID) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	record := h.db.workspaces[ws]
	record.Leads = wsm.SpaceMergeQueue
	h.db.workspaces[ws] = record
}

func TestTheFinishingTurnIsAwaitedOnTheDeployChecksLifetimeNotTheRequests(t *testing.T) {
	// Arrange: the finish request's context is cut while its turn is awaited.
	h := finishing(t)
	h.db.mu.Lock()
	h.db.turns["ws-fixer"] = []wsm.Turn{{ID: "t-finish", Workspace: "ws-fixer"}}
	h.db.mu.Unlock()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	started, gate := make(chan ids.TurnID), make(chan struct{})
	h.mu.Lock()
	h.awaitStarted, h.awaitGate = started, gate
	h.mu.Unlock()
	go func() {
		<-started
		cancel()
		close(gate)
	}()

	// Act
	err := h.o.FinishRemediation(ctx, "ws-fixer", aRemediationPatch)

	// Assert
	if f := finishOf(t, h); err != nil || f == nil || f.Step != wsm.RemediationDeploying {
		t.Fatalf("FinishRemediation = %v, finish %+v; want it landed", err, f)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish}); ok {
		t.Fatalf("records = %v, want the turn awaited on a live context", h.logs.Records())
	}
}

func TestTheDeployCheckLabelDrawsEachStepOfAFinish(t *testing.T) {
	tests := []struct {
		name    string
		path    []wsm.RemediationStep
		chained bool
		want    *sidebar.QueueDeployCheck
	}{
		{name: "a gating finish tests its fix", path: nil,
			want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationTesting, Lead: "ws-fixer"}},
		{name: "a landing finish still tests its fix", path: []wsm.RemediationStep{wsm.RemediationLanding},
			want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationTesting, Lead: "ws-fixer"}},
		{name: "a finish its gate sent back fixes again", path: []wsm.RemediationStep{wsm.RemediationFixing},
			want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationFixing, Lead: "ws-fixer"}},
		{name: "a deploying finish hot-loads, selecting the lead", path: []wsm.RemediationStep{wsm.RemediationLanding, wsm.RemediationDeploying},
			want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationWaiting, Lead: "ws-fixer"}},
		{name: "a finish deploying after its chain ended hot-loads, selecting nothing", path: []wsm.RemediationStep{wsm.RemediationLanding, wsm.RemediationDeploying}, chained: true,
			want: &sidebar.QueueDeployCheck{Repo: theRepository, Stage: sidebar.MediationWaiting}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			ctx := context.Background()
			if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
				t.Fatal(err)
			}
			from := wsm.RemediationGating
			for _, to := range tt.path {
				if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", from, to, deployStarted); err != nil {
					t.Fatal(err)
				}
				from = to
			}
			if tt.chained {
				if _, err := h.db.ReleaseDeployCheck(ctx, deployCheckKey(h), deployStarted); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			got, err := h.o.rosterDeployCheck(ctx, deployCheckKey(h))

			// Assert
			if err != nil || fmt.Sprint(got) != fmt.Sprint(tt.want) {
				t.Fatalf("rosterDeployCheck = (%+v, %v), want %+v", got, err, tt.want)
			}
		})
	}
}

// toldStages is every deploy check label REPO's queue was told since the
// SINCE'th queue told, as STAGE:MEDIATOR.
func toldStages(h *harness, since int) []string {
	h.sidebar.mu.Lock()
	defer h.sidebar.mu.Unlock()
	var out []string
	for _, q := range h.sidebar.told[since:] {
		m := q.Mediation
		if m == nil {
			out = append(out, "none")
			continue
		}
		out = append(out, fmt.Sprintf("%d:%s", m.Stage, m.Lead))
	}
	return out
}

func TestEveryStepOfAFinishRedrawsTheDeployCheckLabel(t *testing.T) {
	testing_ := fmt.Sprintf("%d:ws-fixer", sidebar.MediationTesting)
	fixing := fmt.Sprintf("%d:ws-fixer", sidebar.MediationFixing)
	hotLoading := fmt.Sprintf("%d:ws-fixer", sidebar.MediationWaiting)
	// EVERY FINISH'S RECORD IS DRAWN AT ONCE, as the hold it takes of the
	// queue (holdForFinish), before its turn's end draws its gate.
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    []string
	}{
		{name: "a passing gate is tested, landed and hot-loaded",
			want: []string{testing_, testing_, testing_, hotLoading, hotLoading, hotLoading}},
		{name: "a failing gate is fixed, then tested, landed and hot-loaded",
			arrange: func(h *harness) { h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}} },
			want:    []string{testing_, testing_, fixing, testing_, testing_, testing_, hotLoading, hotLoading, hotLoading}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			if tt.arrange != nil {
				tt.arrange(h)
			}
			since := h.sidebar.toldCount()
			ctx := context.Background()

			// Act: finish, again once the gate sent the workspace back, then
			// the fix's deploy begins.
			if err := h.o.FinishRemediation(ctx, "ws-fixer", aRemediationPatch); err != nil {
				t.Fatalf("FinishRemediation: %v", err)
			}
			if f := finishOf(t, h); f != nil && f.Step == wsm.RemediationFixing {
				if err := h.o.FinishRemediation(ctx, "ws-fixer", aRemediationPatch); err != nil {
					t.Fatalf("FinishRemediation again: %v", err)
				}
			}
			coverLandings(t, h)
			oweAt(t, h, h.now.Add(time.Minute))

			// Assert
			if got := toldStages(h, since); !slices.Equal(got, tt.want) {
				t.Fatalf("labels told %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAFinishServesWhatItsCheckHoldsItFor(t *testing.T) {
	tests := []struct {
		name      string
		escalated bool
		want      bool
	}{
		{name: "a fix dispatched to it is its chain's"},
		{name: "an escalation it settles is served", escalated: true, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			if tt.escalated {
				if _, err := h.db.EscalateDeployCheck(context.Background(), deployCheckKey(h), deployStarted, "{}"); err != nil {
					t.Fatal(err)
				}
			}
			h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if f := finishOf(t, h); err != nil || f == nil || f.ServesEscalation != tt.want {
				t.Fatalf("FinishRemediation = %v, finish %+v; want serves escalation %v", err, f, tt.want)
			}
		})
	}
}

func TestARemediationWhoseLandingWentUnrecordedStillDeploysAndIsRecorded(t *testing.T) {
	// Arrange: land-direct.sh landed the branch, but its report did not
	// reach the daemon's record.
	h := finishing(t)
	h.git.mu.Lock()
	h.hooks.exits["feature"] = landDirectUnrecorded
	h.git.mu.Unlock()

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeploying || f.LandedHead != tipAfter {
		t.Fatalf("finish %+v, want it deploying having landed %s", f, tipAfter)
	}
	if landings := landingsOf(t, h, deployCheckKey(h)); len(landings) != 1 || landings[0].Path != wsm.LandingMergeQueueLead || landings[0].Head != tipAfter {
		t.Fatalf("landings %+v, want the lead's landing of %s recorded by the finish", landings, tipAfter)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish,
		Message: "the remediation's direct landing landed but its report was not recorded; the finish records it"}); !ok {
		t.Fatalf("no ERROR naming the unrecorded report in %+v", h.logs.Records())
	}
}

func TestARestartOfTheTestServiceLeavesARemediationsGateRunning(t *testing.T) {
	// Arrange: the test service restarts while the remediation's full gate
	// runs. The gate runs as the daemon's own child, never on the service, so
	// the restart's hold takes nothing of it off.
	h := finishing(t)
	held := make(chan error, 1)
	h.runner.mu.Lock()
	h.runner.before = func() {
		release, err := h.o.TakeTestRunsOff(context.Background())
		if err == nil {
			release(nil)
		}
		held <- err
	}
	h.runner.mu.Unlock()

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert
	if holdErr := <-held; holdErr != nil {
		t.Fatalf("TakeTestRunsOff = %v, want the restart held through", holdErr)
	}
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeploying || len(h.runner.argv) != 1 {
		t.Fatalf("finish %+v after %d gate runs, want its one gate passed and the fix landed", f, len(h.runner.argv))
	}
	if rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opTestService,
		Message: "the test service is restarting: every gate's run is taken off it, and no gate runs on it until it answers again"}); !ok || rec.Context["gates"] != 0 {
		t.Fatalf("record = %+v (%v), want no gate taken off the service", rec, ok)
	}
}

// exhaustedGatingFinish records ws-fixer's finish at gating with its fixing
// rounds spent (MaxFixAttempts), as the finish a last failing gate gives up.
func exhaustedGatingFinish(t *testing.T, h *harness) wsm.RemediationFinish {
	t.Helper()
	ctx := context.Background()
	begin := wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}
	if _, err := h.db.BeginRemediationFinish(ctx, begin); err != nil {
		t.Fatal(err)
	}
	for i := 0; i < MaxFixAttempts; i++ {
		if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationFixing, deployStarted); err != nil {
			t.Fatal(err)
		}
		if _, err := h.db.BeginRemediationFinish(ctx, begin); err != nil {
			t.Fatal(err)
		}
	}
	return *finishOf(t, h)
}

func TestAGivenUpRemediationsFinishEndsAndTheNextFinishBegins(t *testing.T) {
	tests := []struct {
		name          string
		endChain      bool
		wantEscalated bool
	}{
		{name: "its chain ended already", endChain: true},
		{name: "its chain is live and escalated", wantEscalated: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			ctx := context.Background()
			f := exhaustedGatingFinish(t, h)
			if tt.endChain {
				if _, err := h.db.ReleaseDeployCheck(ctx, deployCheckKey(h), deployStarted); err != nil {
					t.Fatal(err)
				}
			}
			h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}

			// Act
			h.o.runRemediationFinish(ctx, f)

			// Assert
			if got := finishOf(t, h); got != nil {
				t.Fatalf("finish %+v, want it ended", got)
			}
			if m := owedCheck(t, h); (m != nil && m.Escalated()) != tt.wantEscalated {
				t.Fatalf("check %+v, want escalated %v", m, tt.wantEscalated)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opRemediationFinish,
				Message: "the finish of a given-up fix was ended"}); !ok {
				t.Fatalf("records = %v, want the end at INFO", h.logs.Records())
			}
			if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
				t.Fatalf("a new finish after the give-up: %v", err)
			}
		})
	}
}

func TestAFinishsDeployPassesTheHoldToItsCheckWithNoInstantBetween(t *testing.T) {
	tests := []struct {
		name string
		// arrange stands ws-fixer's finish deploying, with whatever check
		// it serves.
		arrange func(t *testing.T) *harness
	}{
		{name: "a finish begun with no check owed", arrange: func(t *testing.T) *harness {
			h := checked(t)
			withLead(t, h)
			standFinish(t, h, deployCheckKey(h), wsm.RemediationDeploying, true)
			return h
		}},
		{name: "the finish of a fix dispatched for the check", arrange: func(t *testing.T) *harness {
			h := finishing(t)
			standFinish(t, h, deployCheckKey(h), wsm.RemediationDeploying, false)
			return h
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the hold is read after every write the deploy makes.
			h := tt.arrange(t)
			ctx := context.Background()
			var reads []bool
			h.db.mu.Lock()
			h.db.afterHoldWrite = func() {
				held, err := h.o.queueHeld(ctx, deployCheckKey(h))
				if err != nil {
					t.Errorf("queueHeld: %v", err)
				}
				reads = append(reads, held)
			}
			h.db.mu.Unlock()
			coverLandings(t, h)

			// Act: the deploy that carries the fix begins. Its check is owed
			// and the finish moved to deployed in one write (wsm.OweDeployCheck).
			if err := h.o.OweDeployChecks(ctx, deployStarted.Add(time.Hour)); err != nil {
				t.Fatalf("OweDeployChecks: %v", err)
			}

			// Assert
			if len(reads) == 0 || slices.Contains(reads, false) {
				t.Fatalf("held after each write = %v, want the queue held after every one", reads)
			}
			if f := finishOf(t, h); f != nil && finishHolds(f.Step) {
				t.Fatalf("finish %+v, want it holding nothing once its deploy began", f)
			}
			if m := owedCheck(t, h); m == nil || !m.OwedAt.Equal(deployStarted.Add(time.Hour)) {
				t.Fatalf("check %+v, want the deploy's check holding the queue", m)
			}
		})
	}
}

func TestAnAlreadyLeakedGivenUpFinishHealsAtTheNextFinish(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		wantArm string
	}{
		{name: "a gating finish with spent rounds and no run heals", arrange: func(t *testing.T, h *harness) { exhaustedGatingFinish(t, h) }},
		{name: "one whose run goes in this daemon is refused", wantArm: ArmAlreadyMerging, arrange: func(t *testing.T, h *harness) {
			exhaustedGatingFinish(t, h)
			h.o.mu.Lock()
			h.o.remediationRuns = map[ids.WorkspaceID]bool{"ws-fixer": true}
			h.o.mu.Unlock()
		}},
		{name: "a gating finish with rounds left is refused", wantArm: ArmAlreadyMerging, arrange: func(t *testing.T, h *harness) {
			if _, err := h.db.BeginRemediationFinish(context.Background(), wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
				t.Fatal(err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}
			tt.arrange(t, h)

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if tt.wantArm == "" {
				if err != nil {
					t.Fatalf("FinishRemediation: %v", err)
				}
				return
			}
			var refusal *RefusalError
			if !errors.As(err, &refusal) || refusal.Arm != tt.wantArm {
				t.Fatalf("err = %v, want refusal %s", err, tt.wantArm)
			}
		})
	}
}

func TestAFinishNothingFinishesAnyMoreHandsTheQueueOn(t *testing.T) {
	// givenUp stands ws-fixer's finish gating with MaxFixAttempts failed
	// rounds behind it, and its next gate failing.
	givenUp := func(t *testing.T, h *harness) {
		ctx := context.Background()
		standFinish(t, h, deployCheckKey(h), wsm.RemediationGating, true)
		for i := 0; i < MaxFixAttempts; i++ {
			if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationFixing, epochPause); err != nil {
				t.Fatal(err)
			}
			if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: epochPause, ServesEscalation: true}); err != nil {
				t.Fatal(err)
			}
		}
		h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}
		h.o.runRemediationFinish(ctx, *finishOf(t, h))
	}
	// stopped stands ws-fixer's finish sent back to fix, and the lead's
	// turn ends with nothing more for it to do.
	stopped := func(t *testing.T, h *harness) {
		standFinish(t, h, deployCheckKey(h), wsm.RemediationFixing, true)
		h.o.FixerTurnEnded(context.Background(), "ws-fixer")
	}
	tests := []struct {
		name          string
		owe           bool
		busy          bool
		act           func(*testing.T, *harness)
		wantFinish    bool
		wantHeld      bool
		wantEscalated bool
		wantRecord    logLike
	}{
		{name: "a gate given up with no check owed releases the queue", act: givenUp,
			wantRecord: logLike{level: "info", op: opRemediationFinish, text: "the finish of a given-up fix was ended"}},
		{name: "a gate given up with a check owed escalates it, and the check holds the queue for the user", owe: true, act: givenUp, wantHeld: true, wantEscalated: true,
			wantRecord: logLike{level: "error", op: opRemediationFinish, text: "the chain is escalated to the user and the queue is held for them"}},
		{name: "a lead that stopped fixing with no check owed releases the queue", act: stopped,
			wantRecord: logLike{level: "info", op: opRemediationFinish, text: "stopped without finishing the fix its failed gate sent it back to"}},
		{name: "a lead that stopped fixing with a check owed has it escalated", owe: true, act: stopped, wantHeld: true, wantEscalated: true,
			wantRecord: logLike{level: "error", op: opRemediationFinish, text: "the chain is escalated to the user and the queue is held for them"}},
		{name: "a lead with a prompt still waiting keeps its finish holding the queue", busy: true, act: stopped, wantFinish: true, wantHeld: true,
			wantRecord: logLike{level: "info", op: opRemediationFinish, text: "the lead sent back to fix has more to do"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the dispatched check finishing() owes is released, and
			// a later deploy's, undispatched, owed when the case owes one.
			h := finishing(t)
			if _, err := h.db.ReleaseDeployCheck(context.Background(), deployCheckKey(h), deployStarted); err != nil {
				t.Fatal(err)
			}
			if tt.owe {
				later := deployStarted.Add(time.Second)
				oweAt(t, h, later)
				told(t, h, later, "turn-told")
			}
			if tt.busy {
				h.db.mu.Lock()
				h.db.heldPrompts = map[ids.WorkspaceID][]wsm.HeldPrompt{"ws-fixer": {{Turn: "turn-waiting"}}}
				h.db.mu.Unlock()
			}
			var kicked []wsm.RepoKey
			h.o.onKick = func(repo wsm.RepoKey) { kicked = append(kicked, repo) }

			// Act
			tt.act(t, h)

			// Assert
			if f := finishOf(t, h); (f != nil) != tt.wantFinish {
				t.Fatalf("finish %+v, want it standing %v", f, tt.wantFinish)
			}
			held, err := h.o.queueHeld(context.Background(), deployCheckKey(h))
			if err != nil || held != tt.wantHeld {
				t.Fatalf("queueHeld = (%v, %v), want %v", held, err, tt.wantHeld)
			}
			if tt.wantEscalated && heldEscalation(t, h) != "ws-fixer" {
				t.Fatalf("check %+v, want it escalated for the user", owedCheck(t, h))
			}
			if !tt.wantHeld && len(kicked) == 0 {
				t.Fatal("the released queue was not kicked")
			}
			if !loggedLike(h, tt.wantRecord) {
				t.Fatalf("records = %v, want %+v", h.logs.Records(), tt.wantRecord)
			}
		})
	}
}

func TestAFinishOnARunningQueueSuspendsItsHead(t *testing.T) {
	// Arrange: the head holds in its gate on a queue nothing holds.
	c, done, release := headHeldInGate(t)
	ctx := context.Background()
	standFinishAt(t, c.h, c.h.repoKey(), wsm.RemediationGating)

	// Act
	c.h.o.holdForFinish(ctx, c.h.repoKey(), dlog.Context{})
	<-done

	// Assert
	if !c.recorded("info", opRemediationFinish, "suspended for the merge queue lead's remediation finish") {
		t.Fatalf("records = %v, want the head suspended for the finish", c.h.logs.Records())
	}
	queued, err := c.h.db.MergeQueue(ctx, c.h.repoKey())
	if err != nil || len(queued) != 1 || queued[0].State != wsm.MergeAdmitted {
		t.Fatalf("queue %v (%v), want the merge still admitted in line", queued, err)
	}
	if got := c.git.landedOwn(); len(got) != 0 {
		t.Fatalf("landed %v while the finish holds the queue, want nothing", got)
	}

	// Act: the finish ends, and the queue takes its merge on at its step.
	if _, err := c.h.db.EndRemediationFinish(ctx, "ws-fixer"); err != nil {
		t.Fatal(err)
	}
	close(release)
	c.promote(t)

	// Assert
	if got := c.git.landedOwn(); len(got) != 1 {
		t.Fatalf("landings after the finish ended %v, want the merge landed once", got)
	}
}

func TestAGivenUpFixOfADispatchedCheckEndsItsFinishSoTheUsersReleaseFreesTheQueue(t *testing.T) {
	// Arrange: the fix dispatched for the owed check gates with
	// MaxFixAttempts failed rounds behind it, and its next gate fails.
	h := finishing(t)
	ctx := context.Background()
	standFinish(t, h, deployCheckKey(h), wsm.RemediationGating, false)
	for i := 0; i < MaxFixAttempts; i++ {
		if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationFixing, epochPause); err != nil {
			t.Fatal(err)
		}
		if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: epochPause}); err != nil {
			t.Fatal(err)
		}
	}
	h.runner.runs = []scriptedRun{{Output: "FAIL", Code: 1}}

	// Act: the gate is given up.
	h.o.runRemediationFinish(ctx, *finishOf(t, h))

	// Assert: the finish is ended, and the escalated check holds the queue.
	if f := finishOf(t, h); f != nil {
		t.Fatalf("finish %+v, want it ended", f)
	}
	if m := owedCheck(t, h); m == nil || !m.Escalated() {
		t.Fatalf("check %+v, want it escalated for the user", m)
	}
	if held, err := h.o.queueHeld(ctx, deployCheckKey(h)); err != nil || !held {
		t.Fatalf("queueHeld = (%v, %v), want the escalation holding it", held, err)
	}

	// Act: the user releases the escalation.
	if err := h.o.releaseEscalated(ctx, deployCheckKey(h), *owedCheck(t, h), userEscalationRelease, dlog.Context{}); err != nil {
		t.Fatalf("releaseEscalated: %v", err)
	}

	// Assert: nothing is left holding the queue.
	if held, err := h.o.queueHeld(ctx, deployCheckKey(h)); err != nil || held {
		t.Fatalf("queueHeld = (%v, %v), want the queue released", held, err)
	}
}

// landedFinish records ws-fixer's finish landed before a restart, no deploy
// that owes a check having carried it since: the finish a pass takes up
// starts its deploy again.
func landedFinish(t *testing.T, h *harness) {
	t.Helper()
	ctx := context.Background()
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationLanding, deployStarted); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.RecordRemediationLanded(ctx, "ws-fixer", tipAfter, nil, deployStarted.Add(time.Second)); err != nil {
		t.Fatal(err)
	}
}

func TestAFinishIsTakenUpOnlyWhereItsWorkspaceIsServed(t *testing.T) {
	tests := []struct {
		name     string
		standing ServingStanding
	}{
		{name: "a finish whose workspace this daemon has not adopted yet", standing: NotYetAdopted},
		{name: "a finish whose workspace this daemon handed to a successor", standing: TransferringAway},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			landedFinish(t, h)
			h.standing.stand("ws-fixer", tt.standing)

			// Act
			h.o.resumeRemediationFinishes(context.Background())

			// Assert
			if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeploying {
				t.Fatalf("finish %+v, want it left deploying, where it stood", f)
			}
			rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck, Message: notServedMessage(tt.standing)})
			if !ok || rec.Context["workspace"] != "ws-fixer" || rec.Context["standing"] != tt.standing.String() || rec.Context["finish_step"] != string(wsm.RemediationDeploying) {
				t.Fatalf("records = %v, want the finish passed over at INFO, naming its workspace, standing and step", h.logs.Records())
			}
		})
	}
}

func TestAFinishPassedOverIsTakenUpByItsWorkspacesAdoption(t *testing.T) {
	// Arrange
	h := finishing(t)
	landedFinish(t, h)
	h.standing.stand("ws-fixer", NotYetAdopted)
	h.o.resumeRemediationFinishes(context.Background())
	h.standing.stand("ws-fixer", ServedHere)

	// Act
	if err := h.o.AdoptWorkspace(context.Background(), "ws-fixer"); err != nil {
		t.Fatalf("AdoptWorkspace: %v", err)
	}

	// Assert
	h.rollout.mu.Lock()
	fired := h.rollout.fired
	h.rollout.mu.Unlock()
	if f := finishOf(t, h); f == nil || f.Step != wsm.RemediationDeploying || fired != 1 {
		t.Fatalf("finish %+v, rollouts %d; want it taken up and its deploy started once", f, fired)
	}
}

func TestADeployThatDidNotCarryTheFixLeavesItsFinishHoldingTheQueue(t *testing.T) {
	// Arrange: the fix landed and its finish deploys, but the deploy that
	// owes the next check committed before the fix landed.
	h := checked(t)
	ctx := context.Background()
	landed := deployStarted.Add(-time.Second)
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: landed}); err != nil {
		t.Fatalf("BeginRemediationFinish: %v", err)
	}
	if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationLanding, landed); err != nil {
		t.Fatalf("AdvanceRemediationFinish: %v", err)
	}
	if _, err := h.db.RecordRemediationLanded(ctx, "ws-fixer", "abc123", nil, landed); err != nil {
		t.Fatalf("RecordRemediationLanded: %v", err)
	}

	// Act
	owe(t, h)

	// Assert
	finishes, err := h.db.RemediationFinishes(ctx)
	if err != nil || len(finishes) != 1 || finishes[0].Step != wsm.RemediationDeploying {
		t.Fatalf("finishes = (%+v, %v), want the fix's finish still deploying, holding the queue for its own deploy", finishes, err)
	}
}

func TestARepositoryCheckingNoDeploysEndsOnlyAFinishItsDeployCovered(t *testing.T) {
	tests := []struct {
		name      string
		covered   bool
		wantEnded bool
	}{
		{name: "a finish its deploy covered ends", covered: true, wantEnded: true},
		{name: "a finish no deploy covered yet holds on"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			landedFinish(t, h)
			if tt.covered {
				coverLandings(t, h)
			}
			h.mu.Lock()
			h.config.DeployChecks = nil
			h.mu.Unlock()

			// Act
			h.o.Check(context.Background())

			// Assert
			if ended := finishOf(t, h) == nil; ended != tt.wantEnded {
				t.Fatalf("finish ended = %v, want %v", ended, tt.wantEnded)
			}
		})
	}
}

func TestARemediationFinishedBeforeItsFixDeploysHandsTheHoldBack(t *testing.T) {
	tests := []struct {
		name         string
		step         wsm.RemediationStep
		wantEscalate bool
	}{
		{name: "closed with no finish", wantEscalate: true},
		{name: "closed while fixing", step: wsm.RemediationFixing, wantEscalate: true},
		{name: "closed by its own deploy", step: wsm.RemediationDeploying},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			ctx := context.Background()
			if tt.step != "" {
				if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted}); err != nil {
					t.Fatal(err)
				}
				if tt.step == wsm.RemediationDeploying {
					if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, wsm.RemediationLanding, deployStarted); err != nil {
						t.Fatal(err)
					}
					if _, err := h.db.RecordRemediationLanded(ctx, "ws-fixer", tipAfter, nil, deployStarted); err != nil {
						t.Fatal(err)
					}
				} else if _, err := h.db.AdvanceRemediationFinish(ctx, "ws-fixer", wsm.RemediationGating, tt.step, deployStarted); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			h.o.OnWorkspaceFinished(ctx, "ws-fixer")

			// Assert
			if m := owedCheck(t, h); (m != nil && m.Escalated()) != tt.wantEscalate {
				t.Fatalf("check %+v, want escalated %v", m, tt.wantEscalate)
			}
			if h.bannerRaised(desktopnotify.KindDeployChecked) != tt.wantEscalate {
				t.Fatalf("banner %v, want %v", h.bannerRaised(desktopnotify.KindDeployChecked), tt.wantEscalate)
			}
		})
	}
}

func TestAFinishedLeadsEscalationFinishIsEnded(t *testing.T) {
	// Arrange: the check is escalated, and the lead's finish for it
	// stands at fixing.
	h := finishing(t)
	ctx := context.Background()
	if _, err := h.db.EscalateDeployCheck(ctx, deployCheckKey(h), deployStarted, "{}"); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.BeginRemediationFinish(ctx, wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted, ServesEscalation: true}); err != nil {
		t.Fatal(err)
	}

	// Act
	h.o.OnWorkspaceFinished(ctx, "ws-fixer")

	// Assert
	f, err := h.db.RemediationFinishOf(ctx, "ws-fixer")
	if err != nil || f != nil || owedCheck(t, h) != nil {
		t.Fatalf("finish = %+v (%v), check %+v; want the escalation released and its finish ended", f, err, owedCheck(t, h))
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opRemediationFinish, Message: "a finished merge queue lead's finish was ended"}); !ok {
		t.Fatalf("records = %+v, want the end recorded", h.logs.Records())
	}
}

func TestAFinishedLeadsFinishLeavesTheQueueHeldOnlyByWhatOwesADecision(t *testing.T) {
	tests := []struct {
		name          string
		dispatched    bool
		step          wsm.RemediationStep
		wantFinish    bool
		wantHeld      bool
		wantEscalated bool
	}{
		{name: "a dispatched fix's finish gating is ended and its escalated check holds the queue", dispatched: true, step: wsm.RemediationGating, wantHeld: true, wantEscalated: true},
		{name: "a fix's finish gating with no check owed is ended and the queue advances", step: wsm.RemediationGating},
		{name: "a fix's finish sent back to fix with no check owed is ended and the queue advances", step: wsm.RemediationFixing},
		{name: "a finish deploying is left to its deploy, whose check takes the hold on", step: wsm.RemediationDeploying, wantFinish: true, wantHeld: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a fix's finish, serving no escalation, as one a chain's
			// end left standing.
			h := checked(t)
			withLead(t, h)
			ctx := context.Background()
			if tt.dispatched {
				owe(t, h)
				if _, err := h.db.DispatchDeployCheck(ctx, deployCheckKey(h), deployStarted, deployStarted, aFixerTurn); err != nil {
					t.Fatal(err)
				}
			}
			standFinish(t, h, deployCheckKey(h), tt.step, false)
			var kicked []wsm.RepoKey
			h.o.onKick = func(repo wsm.RepoKey) { kicked = append(kicked, repo) }

			// Act
			h.o.OnWorkspaceFinished(ctx, "ws-fixer")

			// Assert
			if f := finishOf(t, h); (f != nil) != tt.wantFinish {
				t.Fatalf("finish %+v, want it standing %v", f, tt.wantFinish)
			}
			held, err := h.o.queueHeld(ctx, deployCheckKey(h))
			if err != nil || held != tt.wantHeld {
				t.Fatalf("queueHeld = (%v, %v), want %v", held, err, tt.wantHeld)
			}
			if tt.wantEscalated {
				if m := owedCheck(t, h); m == nil || !m.Escalated() {
					t.Fatalf("check %+v, want it escalated for the user", m)
				}
			}
			if !tt.wantHeld && len(kicked) == 0 {
				t.Fatal("the released queue was not kicked")
			}
		})
	}
}
