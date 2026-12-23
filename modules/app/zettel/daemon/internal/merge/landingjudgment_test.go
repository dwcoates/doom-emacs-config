package merge

import (
	"context"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// recordLandings records one queue landing per workspace, at the given
// seconds, in h's repository.
func recordLandings(t *testing.T, h *harness, landed map[ids.WorkspaceID]time.Time) {
	t.Helper()
	for ws, at := range landed {
		landing := wsm.MergeLanding{Repo: scopedKey(h), Head: "head-" + string(ws), Path: wsm.LandingThroughQueue,
			Branch: "branch-" + string(ws), Workspace: ws, WorkspaceName: string(ws), LandedAt: at}
		if _, err := h.db.checks.RecordMergeLanding(context.Background(), landing); err != nil {
			t.Fatal(err)
		}
	}
}

func TestReleasingACheckTellsItsVerdictToTheLandingsItCovers(t *testing.T) {
	tests := []struct {
		name         string
		outcome      string
		wantApproved bool
	}{
		{name: "an approval", outcome: DeployCheckApproved, wantApproved: true},
		{name: "a deploy that changed nothing", outcome: DeployCheckUnchanged, wantApproved: true},
		{name: "a quiet window", outcome: DeployCheckQuiet, wantApproved: true},
		{name: "the repository checking its deploys no more", outcome: DeployCheckUnchecked, wantApproved: true},
		{name: "an escalation released", outcome: DeployCheckEscalated},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := checked(t)
			owe(t, h)
			withLead(t, h)
			recordLandings(t, h, map[ids.WorkspaceID]time.Time{
				"ws-early":  deployStarted.Add(-time.Hour),
				"ws-latest": deployStarted.Add(-time.Minute),
				"ws-after":  deployStarted.Add(time.Minute),
			})

			// Act
			released, err := h.o.releaseCheck(context.Background(), deployCheckKey(h), *owedCheck(t, h), tt.outcome)

			// Assert
			if err != nil || !released {
				t.Fatalf("releaseCheck = (%v, %v), want released", released, err)
			}
			verdicts := h.judged.verdicts()
			if len(verdicts) != 1 {
				t.Fatalf("verdicts = %v, want one", verdicts)
			}
			got := verdicts[0]
			if got.Approved != tt.wantApproved || got.Outcome != tt.outcome || got.Repo != deployCheckKey(h) {
				t.Fatalf("verdict = %+v, want approved %v for %s", got, tt.wantApproved, tt.outcome)
			}
			if len(got.Landed) != 2 || (got.Landed[0] != "ws-early" && got.Landed[1] != "ws-early") ||
				(got.Landed[0] != "ws-latest" && got.Landed[1] != "ws-latest") {
				t.Fatalf("landed = %v, want the two landings before the checked deploy, never the one after", got.Landed)
			}
		})
	}
}

func TestACheckAReplacementReleasedNothingOfTellsNoVerdict(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	recordLandings(t, h, map[ids.WorkspaceID]time.Time{"ws-a": deployStarted.Add(-time.Minute)})
	m := *owedCheck(t, h)
	m.OwedAt = deployStarted.Add(-time.Minute)

	// Act
	released, err := h.o.releaseCheck(context.Background(), deployCheckKey(h), m, DeployCheckApproved)

	// Assert
	if err != nil || released {
		t.Fatalf("releaseCheck = (%v, %v), want nothing released", released, err)
	}
	if verdicts := h.judged.verdicts(); len(verdicts) != 0 {
		t.Fatalf("verdicts = %v, want none for a check that was not released", verdicts)
	}
}

func TestACheckCoveringNoLandingTellsNoVerdict(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)

	// Act
	_, err := h.o.releaseCheck(context.Background(), deployCheckKey(h), *owedCheck(t, h), DeployCheckApproved)

	// Assert
	if err != nil || len(h.judged.verdicts()) != 0 {
		t.Fatalf("releaseCheck = %v, verdicts = %v, want none", err, h.judged.verdicts())
	}
}

func TestReleasingACheckWithNoVerdictOutcomePanics(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	recordLandings(t, h, map[ids.WorkspaceID]time.Time{"ws-a": deployStarted.Add(-time.Minute)})

	// Act
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("releaseCheck as superseded did not panic: it is no verdict on a deploy")
		}
	}()
	_, _ = h.o.releaseCheck(context.Background(), deployCheckKey(h), *owedCheck(t, h), DeployCheckSuperseded)
}

func TestACheckWhoseLandingsCannotBeReadTellsNoVerdictAndRecordsIt(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	recordLandings(t, h, map[ids.WorkspaceID]time.Time{"ws-a": deployStarted.Add(-time.Minute)})
	m := *owedCheck(t, h)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	h.o.judgeLandings(ctx, deployCheckKey(h), m, DeployCheckApproved)

	// Assert
	if verdicts := h.judged.verdicts(); len(verdicts) != 0 {
		t.Fatalf("verdicts = %v, want none after a failed read", verdicts)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opJudgment}); !ok {
		t.Fatalf("records = %v, want the failed read at ERROR", h.logs.Records())
	}
}

func TestALandingAwaitsJudgmentOnlyInACheckedRepositoryWhereItLanded(t *testing.T) {
	tests := []struct {
		name    string
		checked bool
		landed  bool
		want    bool
	}{
		{name: "landed in a checked repository", checked: true, landed: true, want: true},
		{name: "landed in a repository checking no deploys"},
		{name: "recorded nowhere, as a merge into a parent's branch", checked: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if tt.checked {
				h = checked(t)
			}
			if tt.landed {
				recordLandings(t, h, map[ids.WorkspaceID]time.Time{theWorkspace: deployStarted})
			}

			// Act
			got, err := h.o.LandingAwaitsJudgment(context.Background(), theWorkspace)

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("LandingAwaitsJudgment = (%v, %v), want %v", got, err, tt.want)
			}
		})
	}
}

func TestASecondReleaseTellsNoVerdictToALandingAlreadyTold(t *testing.T) {
	// Arrange: one landing, told the verdict of a first release.
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	recordLandings(t, h, map[ids.WorkspaceID]time.Time{"ws-a": deployStarted.Add(-time.Minute)})
	h.o.judgeLandings(context.Background(), deployCheckKey(h), *owedCheck(t, h), DeployCheckApproved)
	if told := h.judged.verdicts(); len(told) != 1 {
		t.Fatalf("first verdicts = %v, want one", told)
	}

	// Act
	h.o.judgeLandings(context.Background(), deployCheckKey(h), *owedCheck(t, h), DeployCheckApproved)

	// Assert
	if verdicts := h.judged.verdicts(); len(verdicts) != 1 {
		t.Fatalf("verdicts = %v, want the first only: a landing hears one verdict", verdicts)
	}
}

func TestALandingToldItsVerdictAwaitsJudgmentNoMore(t *testing.T) {
	// Arrange
	h := checked(t)
	owe(t, h)
	withLead(t, h)
	recordLandings(t, h, map[ids.WorkspaceID]time.Time{theWorkspace: deployStarted.Add(-time.Minute)})
	before, beforeErr := h.o.LandingAwaitsJudgment(context.Background(), theWorkspace)

	// Act
	h.o.judgeLandings(context.Background(), deployCheckKey(h), *owedCheck(t, h), DeployCheckApproved)
	after, afterErr := h.o.LandingAwaitsJudgment(context.Background(), theWorkspace)

	// Assert
	if beforeErr != nil || afterErr != nil || !before || after {
		t.Fatalf("awaits before %v (%v), after %v (%v); want true then false", before, beforeErr, after, afterErr)
	}
}
