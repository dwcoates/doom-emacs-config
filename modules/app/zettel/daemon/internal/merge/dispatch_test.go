package merge

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// dispatched has the lead dispatch D to itself on the check owed now,
// from the turn it was told the check in.
func dispatched(h *harness, d Decision) error {
	d.Kind, d.Summary = DeployCheckDispatch, "broken"
	if d.Problems == nil {
		d.Problems = aProblem
	}
	return decideTold(h, d)
}

// decideTold has the lead decide D on the check owed now, from the turn
// it was told the check in ("turn-told" when it was told in none yet): a
// decision always comes from that turn.
func decideTold(h *harness, d Decision) error {
	if m, err := h.db.DeployCheckOf(context.Background(), deployCheckKey(h)); err == nil && m != nil && m.Turn == "" {
		if _, err := h.db.MarkDeployCheckPrompted(context.Background(), deployCheckKey(h), m.OwedAt, m.OwedAt, "turn-told"); err != nil {
			return err
		}
	}
	return h.o.DecideDeployCheck(context.Background(), "ws-fixer", d)
}

// withRemediation records "ws-fixer" as the queue's standing remediation,
// briefed and closed by its landed fix: a fix dispatched to it for the check
// owed at deployStarted, whose deploy began a minute later and is told to
// the standing intake.
func withRemediation(t *testing.T, h *harness) {
	t.Helper()
	ctx := context.Background()
	h.db.mu.Lock()
	h.db.workspaces["ws-fixer"] = wsm.Workspace{ID: "ws-fixer", Name: "deploy-fixer", Repo: theRepository, Finished: true}
	h.db.mu.Unlock()
	if err := h.db.RecordMergeQueueLead(ctx, deployCheckKey(h), "ws-fixer"); err != nil {
		t.Fatal(err)
	}
	if err := h.db.MarkLeadBriefed(ctx, wsm.SpaceMergeQueue, theRepository); err != nil {
		t.Fatal(err)
	}
	if _, err := h.db.DispatchDeployCheck(ctx, deployCheckKey(h), deployStarted, deployStarted, aFixerTurn); err != nil {
		t.Fatal(err)
	}
	fixDeploysAt(t, h, deployStarted.Add(time.Minute))
	withLead(t, h)
}

func TestADispatchIsTheLeadsOwnFixOfItsTurnAndShowsIt(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)

	// Act
	err := dispatched(h, Decision{})

	// Assert: dispatched to the lead itself, its told turn the one the
	// check waits on, and nothing new made or briefed.
	m := owedCheck(t, h)
	if err != nil || m == nil || !m.Dispatched || m.LastDispatchedAt == nil {
		t.Fatalf("dispatch = %v, check %+v; want it dispatched to the lead", err, m)
	}
	if m.FixerTurn.ID != "turn-told" || m.FixerTurn.Origin != int32(conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION) {
		t.Fatalf("fixer turn %+v, want the turn the lead was told the check in", m.FixerTurn)
	}
	if len(h.checks.made) != 0 || len(h.queue.submissions) != 0 || !slices.Equal(h.checks.resumed, []ids.WorkspaceID{"ws-fixer"}) {
		t.Fatalf("made %v, submitted %d, resumed %v; want nothing made or briefed, and the lead shown", h.checks.made, len(h.queue.submissions), h.checks.resumed)
	}
	values := h.briefValues[len(h.briefValues)-1]
	if h.briefNames[len(h.briefNames)-1] != BriefDeployRemediationRestored || !strings.Contains(values["problems"], "1. the reaper errors on every pass") || !strings.Contains(values["problems"], `   > {"level":"error"`) {
		t.Fatalf("briefs %v, problems = %q; want the fix's standing brief with the statement and its verbatim evidence", h.briefNames, values["problems"])
	}
	if !slices.Contains(h.meter.all(), "deploy check:"+DeployCheckSpanAssessment+":"+DeployCheckDispatched) && m.PromptedAt != nil {
		t.Fatalf("timed %v, want the assessment ended dispatched", h.meter.all())
	}
	if !slices.Contains(h.meter.recordedFor(string(theRepository)), "deploy check:"+DeployCheckSpanAssessment+":"+DeployCheckDispatched) && m.PromptedAt != nil {
		t.Fatalf("recorded for %s = %v, want the check's spans named for its repository", theRepository, h.meter.recordedFor(string(theRepository)))
	}
}

func TestALaterDispatchEndsTheEarlierRemediationRedispatched(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	withRemediation(t, h)

	// Act
	err := dispatched(h, Decision{})

	// Assert
	if err != nil || len(h.checks.made) != 0 || len(h.queue.submissions) != 0 {
		t.Fatalf("dispatch = %v, made %v, submitted %d; want the lead to fix it itself", err, h.checks.made, len(h.queue.submissions))
	}
	if !slices.Contains(h.meter.recordedFor(string(theRepository)), "remediation:"+RemediationRedispatched) {
		t.Fatalf("recorded %v, want the earlier remediation ended redispatched, named for %s", h.meter.byRepository, theRepository)
	}
}

// TestADispatchIsNeverRefusedForHowManyRemediationsDeployed pins the owner
// ruling of 2026-11-20: a chain that deployed any number of remediations in a
// row still dispatches, where it was once refused at the repository's bound.
func TestADispatchIsNeverRefusedForHowManyRemediationsDeployed(t *testing.T) {
	tests := []struct {
		name     string
		deployed int
	}{
		{name: "a chain at the bound that once refused it", deployed: theBound},
		{name: "a chain past that bound", deployed: theBound + 2},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			for i := 1; i <= tt.deployed; i++ {
				at := deployStarted.Add(time.Duration(i-1) * time.Minute)
				if _, err := h.db.DispatchDeployCheck(context.Background(), deployCheckKey(h), at, at, aFixerTurn); err != nil {
					t.Fatal(err)
				}
				fixDeploysAt(t, h, deployStarted.Add(time.Duration(i)*time.Minute))
			}
			withLead(t, h)

			// Act
			err := dispatched(h, Decision{})

			// Assert
			if err != nil {
				t.Fatalf("dispatch = %v, want it accepted", err)
			}
			if m := owedCheck(t, h); m == nil || !m.Dispatched || m.ChainRedeploys != tt.deployed {
				t.Fatalf("check %+v, want it dispatched after %d remediations in a row", m, tt.deployed)
			}
		})
	}
}

func TestADispatchThatCannotBeMadeLeavesTheQueueHeldForTheLead(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		message string
	}{
		{name: "a brief that cannot be composed", message: "the dispatch's brief could not be composed; nothing is dispatched and the queue stays held for the lead",
			arrange: func(t *testing.T, h *harness) { delete(h.briefs, BriefDeployRemediationRestored) }},
		{name: "a dispatch that cannot be recorded", message: "the dispatch could not be recorded; the queue stays held for the lead",
			arrange: func(t *testing.T, h *harness) { h.db.dispatchErr = errors.New("disk gone") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			tt.arrange(t, h)

			// Act
			err := dispatched(h, Decision{})

			// Assert
			if err == nil {
				t.Fatal("dispatch = nil, want the failure answered")
			}
			if m := owedCheck(t, h); m == nil || m.Dispatched {
				t.Fatalf("check %+v, want it still owed and not dispatched", m)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck, Message: tt.message}); !ok {
				t.Fatalf("records = %v, want %q at ERROR", h.logs.Records(), tt.message)
			}
		})
	}
}

func TestADispatchWhoseLeadCannotBeShownStandsAndIsRecorded(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	h.checks.resumeErr = errors.New("parent backlogged")

	// Act
	err := dispatched(h, Decision{})

	// Assert
	if m := owedCheck(t, h); err != nil || m == nil || !m.Dispatched {
		t.Fatalf("dispatch = %v, check %+v; want the dispatch to stand", err, m)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opDeployCheck,
		Message: "the dispatch is recorded but the lead could not be shown while it fixes; the next pass shows it"}); !ok {
		t.Fatalf("records = %v, want the failed show at ERROR", h.logs.Records())
	}
}

func TestRenderProblemsNumbersEachWithItsEvidence(t *testing.T) {
	// Act
	got := renderProblems([]DeployProblem{
		{Statement: "first", Evidence: []string{"a", "b"}},
		{Statement: "second", Evidence: []string{"c"}},
	})

	// Assert
	want := "1. first\n   > a\n   > b\n\n2. second\n   > c"
	if got != want {
		t.Fatalf("renderProblems = %q, want %q", got, want)
	}
}
