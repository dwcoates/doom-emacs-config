package merge

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// aTurnSpend is a lead turn's spend, each kind its own figure.
var aTurnSpend = footer.TurnSpent{Turn: "turn-spent", StartedAt: deployStarted, FreshInput: 1200, CacheRead: 45000, Output: 800}

// leadTokens is what the meter recorded of the lead's turns.
func leadTokens(h *harness) []string {
	var out []string
	for _, m := range h.meter.all() {
		if strings.HasPrefix(m, "lead_tokens:") {
			out = append(out, m)
		}
	}
	return out
}

// spentIn is the meter's record of aTurnSpend ended in PHASE.
func spentIn(phase string) []string {
	return []string{
		"lead_tokens:" + phase + ":" + LeadTokensFreshInput + ":1200",
		"lead_tokens:" + phase + ":" + LeadTokensCacheRead + ":45000",
		"lead_tokens:" + phase + ":" + LeadTokensOutput + ":800",
	}
}

// beginFinish records the lead's finish under way at its gate, serving
// an escalation when ESCALATION is set.
func beginFinish(t *testing.T, h *harness, escalation bool) {
	t.Helper()
	if _, err := h.db.BeginRemediationFinish(context.Background(), wsm.RemediationFinish{Workspace: "ws-fixer", Repo: deployCheckKey(h), StartedAt: deployStarted, ServesEscalation: escalation}); err != nil {
		t.Fatalf("BeginRemediationFinish: %v", err)
	}
}

func TestALeadsTurnIsMeteredByThePhaseItEndedIn(t *testing.T) {
	later := deployStarted.Add(time.Hour)
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		started time.Time
		want    string
	}{
		{name: "a check its lead is not told of yet is rolling out", want: LeadPhaseRollout,
			arrange: func(t *testing.T, h *harness) { owe(t, h) }},
		{name: "a check its lead was told of is assessed", want: LeadPhaseAssessing,
			arrange: func(t *testing.T, h *harness) { owe(t, h); told(t, h, deployStarted, "turn-told") }},
		{name: "a check dispatched is fixed", want: LeadPhaseFixing,
			arrange: func(t *testing.T, h *harness) {
				owe(t, h)
				if err := dispatched(h, Decision{}); err != nil {
					t.Fatal(err)
				}
			}},
		{name: "a check escalated is the escalation's", want: LeadPhaseEscalation,
			arrange: func(t *testing.T, h *harness) {
				owe(t, h)
				if err := decideTold(h, Decision{Kind: DeployCheckEscalate, Summary: "yours", Problems: aProblem}); err != nil {
					t.Fatal(err)
				}
			}},
		{name: "a finish serving an escalation is the escalation's", want: LeadPhaseEscalation,
			arrange: func(t *testing.T, h *harness) { beginFinish(t, h, true) }},
		{name: "a finish of a dispatched fix is the fix's", want: LeadPhaseFixing,
			arrange: func(t *testing.T, h *harness) { beginFinish(t, h, false) }},
		{name: "a turn that approved its check ended the assessment", want: LeadPhaseAssessing,
			arrange: func(t *testing.T, h *harness) {
				owe(t, h)
				if err := decideTold(h, Decision{Kind: DeployCheckApprove, Summary: "clean"}); err != nil {
					t.Fatal(err)
				}
			}},
		{name: "a turn that approved an escalated check ended the escalation", want: LeadPhaseEscalation,
			arrange: func(t *testing.T, h *harness) {
				owe(t, h)
				if err := decideTold(h, Decision{Kind: DeployCheckEscalate, Summary: "yours", Problems: aProblem}); err != nil {
					t.Fatal(err)
				}
				if err := decideTold(h, Decision{Kind: DeployCheckApprove, Summary: "clean after all"}); err != nil {
					t.Fatal(err)
				}
			}},
		{name: "a turn that started after the run ended is idle", want: LeadPhaseIdle, started: later,
			arrange: func(t *testing.T, h *harness) {
				owe(t, h)
				if err := decideTold(h, Decision{Kind: DeployCheckApprove, Summary: "clean"}); err != nil {
					t.Fatal(err)
				}
			}},
		{name: "a turn with no run is idle", want: LeadPhaseIdle, arrange: func(*testing.T, *harness) {}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			tt.arrange(t, h)
			spend := aTurnSpend
			if !tt.started.IsZero() {
				spend.StartedAt = tt.started
			}

			// Act
			h.o.LeadTurnSpent(context.Background(), "ws-fixer", spend)

			// Assert
			if got := leadTokens(h); !slices.Equal(got, spentIn(tt.want)) {
				t.Fatalf("metered %v, want %v", got, spentIn(tt.want))
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opDeployCheck, Message: "metered the merge queue lead's turn"}); !ok {
				t.Fatalf("records = %v, want the metered turn recorded", h.logs.Records())
			}
		})
	}
}

func TestATurnOfAnyOtherWorkspaceIsNotMetered(t *testing.T) {
	// Arrange
	h := checked(t)
	withLead(t, h)
	owe(t, h)

	// Act
	h.o.LeadTurnSpent(context.Background(), theWorkspace, aTurnSpend)

	// Assert
	if got := leadTokens(h); len(got) != 0 {
		t.Fatalf("metered %v, want nothing", got)
	}
}

func TestALeadsTurnWhoseReadsFailIsRecordedAndUnmetered(t *testing.T) {
	const (
		leadFailed  = "could not read whether the workspace whose turn ended is a merge queue lead; its turn's tokens are not metered"
		leadCut     = "the read of whether the workspace whose turn ended is a merge queue lead was cut; its turn's tokens are not metered"
		phaseFailed = "could not read the phase the merge queue lead's turn ended in; its tokens are not metered"
		phaseCut    = "the read of the phase the merge queue lead's turn ended in was cut; its tokens are not metered"
	)
	locked := errors.New("database is locked")
	cut := fmt.Errorf("wsm: read: %w", context.Canceled)
	leadRead := func(h *harness, err error) { h.db.leadRepoErr = err }
	checkRead := func(h *harness, err error) { h.db.deployCheckErr = err }
	finishRead := func(h *harness, err error) { h.db.remediationFinishesErr = err }
	tests := []struct {
		name    string
		fail    func(h *harness, err error)
		err     error
		level   string
		message string
	}{
		{name: "whether it is a lead cannot be read", fail: leadRead, err: locked, level: "error", message: leadFailed},
		{name: "the read of whether it is a lead is cut", fail: leadRead, err: cut, level: "info", message: leadCut},
		{name: "its check cannot be read", fail: checkRead, err: locked, level: "error", message: phaseFailed},
		{name: "the read of its check is cut", fail: checkRead, err: cut, level: "info", message: phaseCut},
		{name: "its finishes cannot be read", fail: finishRead, err: locked, level: "error", message: phaseFailed},
		{name: "the read of its finishes is cut", fail: finishRead, err: cut, level: "info", message: phaseCut},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			owe(t, h)
			h.db.mu.Lock()
			tt.fail(h, tt.err)
			h.db.mu.Unlock()

			// Act
			h.o.LeadTurnSpent(context.Background(), "ws-fixer", aTurnSpend)

			// Assert
			if got := leadTokens(h); len(got) != 0 {
				t.Fatalf("metered %v, want nothing", got)
			}
			rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: tt.level, Operation: opDeployCheck, Message: tt.message})
			if !ok || rec.Context["workspace"] != "ws-fixer" || rec.Context["turn"] != string(aTurnSpend.Turn) || rec.Context["error"] != tt.err.Error() {
				t.Fatalf("record = %+v, %v; want %q at %s with its context", rec, ok, tt.message, tt.level)
			}
			if errs := dlog.FilterRecords(h.logs.Records(), dlog.RecordQuery{Level: "error"}); tt.level != "error" && len(errs) != 0 {
				t.Fatalf("error records = %+v, want none for a cut read", errs)
			}
		})
	}
}

// leadRuns is what the meter counted of the lead's runs.
func leadRuns(h *harness) []string {
	var out []string
	for _, m := range h.meter.all() {
		if strings.HasPrefix(m, "lead_run:") {
			out = append(out, m)
		}
	}
	return out
}

func TestAnApprovalCountsTheLeadsRunOnce(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		want    []string
	}{
		{name: "an approval that released its check", arrange: func(*testing.T, *harness) {},
			want: []string{"lead_run:" + LeadRunApproved}},
		{name: "an approval a newer deploy raced releases nothing and counts nothing",
			arrange: func(t *testing.T, h *harness) {
				// The check is replaced under the decision: its release
				// finds a newer deploy owed.
				h.db.mu.Lock()
				h.db.onRelease = func() {
					h.db.mu.Lock()
					h.db.onRelease = nil
					h.db.mu.Unlock()
					oweAt(t, h, deployStarted.Add(time.Minute))
				}
				h.db.mu.Unlock()
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			owe(t, h)
			tt.arrange(t, h)

			// Act
			err := decideTold(h, Decision{Kind: DeployCheckApprove, Summary: "clean"})

			// Assert
			if got := leadRuns(h); err != nil || !slices.Equal(got, tt.want) {
				t.Fatalf("DecideDeployCheck = %v, counted %v; want %v", err, got, tt.want)
			}
		})
	}
}

func TestALandedFinishCountsTheLeadsRunByWhatItServed(t *testing.T) {
	tests := []struct {
		name       string
		escalation bool
		want       string
	}{
		{name: "a dispatched fix", want: LeadRunFinishedRemediation},
		{name: "an escalation", escalation: true, want: LeadRunFinishedEscalation},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := finishing(t)
			// A finish no dispatched check holds serves an escalation the
			// user settles with the lead.
			if tt.escalation {
				if released, err := h.db.ReleaseDeployCheck(context.Background(), deployCheckKey(h), deployStarted); err != nil || !released.Released {
					t.Fatalf("ReleaseDeployCheck = (%v, %v)", released, err)
				}
			}

			// Act
			err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

			// Assert
			if got := leadRuns(h); err != nil || !slices.Equal(got, []string{"lead_run:" + tt.want}) {
				t.Fatalf("FinishRemediation = %v, counted %v; want one %s", err, got, tt.want)
			}
		})
	}
}

func TestEachCompactionOfTheLeadIsTimedByHowItEnded(t *testing.T) {
	tests := []struct {
		name       string
		compactErr error
		want       string
	}{
		{name: "a compaction that compacts", want: LeadCompactionCompacted},
		{name: "a compaction that fails", compactErr: errors.New("summarizer refused"), want: LeadCompactionFailed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			h.checks.compactErr = tt.compactErr

			// Act
			h.o.compactLead(context.Background(), deployCheckKey(h), "a test compacts it", dlog.Context{})

			// Assert
			var got []string
			for _, m := range h.meter.all() {
				if strings.HasPrefix(m, "lead_compaction:") {
					got = append(got, m)
				}
			}
			if !slices.Equal(got, []string{"lead_compaction:" + tt.want}) || len(h.meter.compactionTook) != 1 || h.meter.compactionTook[0] <= 0 {
				t.Fatalf("timed %v over %v, want one %s with its duration", got, h.meter.compactionTook, tt.want)
			}
		})
	}
}

func TestEachCompactionOwedAfterARemediationIsTimedByHowItEnded(t *testing.T) {
	tests := []struct {
		name    string
		notOwed bool
		oweErr  error
		want    string
	}{
		{name: "a compaction owed to the next start", want: LeadCompactionOwed},
		{name: "a lead with nothing to compact", notOwed: true, want: LeadCompactionSkipped},
		{name: "a compaction that cannot be owed", oweErr: errors.New("database is locked"), want: LeadCompactionFailed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			withLead(t, h)
			h.checks.notOwed, h.checks.oweErr = tt.notOwed, tt.oweErr

			// Act
			h.o.compactLeadAfterRemediation(context.Background(), deployCheckKey(h), dlog.Context{})

			// Assert
			var got []string
			for _, m := range h.meter.all() {
				if strings.HasPrefix(m, "lead_compaction:") {
					got = append(got, m)
				}
			}
			if !slices.Equal(got, []string{"lead_compaction:" + tt.want}) || len(h.meter.compactionTook) != 1 {
				t.Fatalf("timed %v over %v, want one %s with its duration", got, h.meter.compactionTook, tt.want)
			}
			if len(h.checks.compacted) != 0 {
				t.Fatalf("compacted %v, want no compaction run", h.checks.compacted)
			}
		})
	}
}

func TestLeadOwedCompactionOutcome(t *testing.T) {
	tests := []struct {
		name string
		owed bool
		err  error
		want string
	}{
		{name: "owed", owed: true, want: LeadCompactionOwed},
		{name: "nothing to compact", want: LeadCompactionSkipped},
		{name: "a failure", err: errors.New("boom"), want: LeadCompactionFailed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := leadOwedCompactionOutcome(tt.owed, tt.err)

			// Assert
			if got != tt.want {
				t.Fatalf("leadOwedCompactionOutcome = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestLeadCompactionOutcome(t *testing.T) {
	tests := []struct {
		name      string
		compacted bool
		err       error
		want      string
	}{
		{name: "compacted", compacted: true, want: LeadCompactionCompacted},
		{name: "nothing to compact", want: LeadCompactionSkipped},
		{name: "a failure", err: errors.New("boom"), want: LeadCompactionFailed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := leadCompactionOutcome(tt.compacted, tt.err)

			// Assert
			if got != tt.want {
				t.Fatalf("leadCompactionOutcome = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestATurnSpendAnswersEveryKindAndPanicsOnAnyOther(t *testing.T) {
	// Act / Assert
	for _, kind := range LeadTokenKinds {
		if spentOf(aTurnSpend, kind) == 0 {
			t.Fatalf("tokens(%q) = 0, want the kind's figure", kind)
		}
	}
	defer func() {
		if recover() == nil {
			t.Fatal("tokens of an unknown kind did not panic")
		}
	}()
	spentOf(aTurnSpend, "thinking")
}

func TestAFinishsPhaseAndRunEndFollowWhatItServes(t *testing.T) {
	tests := []struct {
		name      string
		f         wsm.RemediationFinish
		wantPhase string
		wantEnd   string
	}{
		{name: "a dispatched fix", wantPhase: LeadPhaseFixing, wantEnd: LeadRunFinishedRemediation},
		{name: "an escalation", f: wsm.RemediationFinish{ServesEscalation: true}, wantPhase: LeadPhaseEscalation, wantEnd: LeadRunFinishedEscalation},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			phase, end := finishPhase(tt.f), finishRunEnd(tt.f)

			// Assert
			if phase != tt.wantPhase || end != tt.wantEnd {
				t.Fatalf("finishPhase, finishRunEnd = %q, %q; want %q, %q", phase, end, tt.wantPhase, tt.wantEnd)
			}
		})
	}
}
