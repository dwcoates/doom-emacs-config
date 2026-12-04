package merge

import (
	"context"
	"errors"
	"os"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/logsites"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/wsm"
)

// runTellings are the on-demand run briefs submitted to the mediator.
func runTellings(h *harness) []promptqueue.Submission {
	return submissionsTo(h, "ws-fixer", BriefProductionRun+" ")
}

func TestAnOnDemandRunTellsTheMediatorEverythingTheTallyKeeps(t *testing.T) {
	// Arrange: a site the tally keeps from long before any span.
	h := production(t)
	h.sites.answers[time.Time{}] = logsites.Answer{From: priorDeploy.Add(-48 * time.Hour), To: h.now, Partial: true,
		Sites: []logsites.Site{site("aaaaaaaaaaaa", "error", priorDeploy.Add(-24*time.Hour))}}

	// Act
	mediator, err := h.o.RunProduction(context.Background(), theScope)

	// Assert
	told := runTellings(h)
	if err != nil || len(told) != 1 || told[0].Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION || told[0].WS != mediator {
		t.Fatalf("RunProduction = (%v, %v), run tellings %+v; want one brief to the mediator with the production origin", mediator, err, told)
	}
	if !slices.Equal(h.sites.asked, []time.Time{{}}) {
		t.Fatalf("tally windows asked from %v, want one from the zero instant", h.sites.asked)
	}
	path := ProductionRunSitePath(LogsDir(h.stateDir), h.now)
	file, err := os.ReadFile(path)
	if err != nil || !strings.Contains(string(file), "aaaaaaaaaaaa") || !strings.Contains(submittedText(told[0]), path) {
		t.Fatalf("site file %s = (%q, %v), brief %q; want the kept site listed and named", path, file, err, submittedText(told[0]))
	}
	if !slices.Contains(h.meter.got, "production_check:run:0") {
		t.Fatalf("metrics = %v, want the run counted", h.meter.got)
	}
}

func TestAnOnDemandRunIsStartedWhileTheAutomaticChecksArePaused(t *testing.T) {
	// Arrange
	h := production(t)
	pauseProduction(t, h)

	// Act
	_, err := h.o.RunProduction(context.Background(), theScope)

	// Assert
	if told := runTellings(h); err != nil || len(told) != 1 {
		t.Fatalf("RunProduction = %v, run tellings %+v; want the run told under the pause", err, told)
	}
}

func TestAnOnDemandRunLeavesTheOwedSpanAsItWas(t *testing.T) {
	// Arrange
	h := production(t)
	toldProduction(t, h)
	before, err := h.db.ProductionCheckOf(context.Background(), mediationKey(h))
	if err != nil {
		t.Fatal(err)
	}

	// Act
	_, err = h.o.RunProduction(context.Background(), theScope)

	// Assert
	after, err2 := h.db.ProductionCheckOf(context.Background(), mediationKey(h))
	if err != nil || err2 != nil || before == nil || after == nil || !after.Until.Equal(before.Until) || after.Turn != before.Turn {
		t.Fatalf("RunProduction = %v; owed check before %+v, after (%+v, %v); want it untouched", err, before, after, err2)
	}
}

func TestAnOnDemandRunOutOfTurnIsRefused(t *testing.T) {
	cases := []struct {
		name    string
		harness func(t *testing.T) *harness
		scope   RepositoryScope
		arm     string
	}{
		{name: "a repository that checks no production", harness: checked, scope: theScope, arm: ArmProductionChecksOff},
		{name: "a repository the registry does not hold", harness: production, scope: RepositoryScope{ID: "repo-unknown"}, arm: ArmUnknownRepository},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := tc.harness(t)

			// Act
			_, err := h.o.RunProduction(context.Background(), tc.scope)

			// Assert
			if refused, ok := Refused(err); !ok || refused.Arm != tc.arm || len(runTellings(h)) != 0 {
				t.Fatalf("RunProduction = %v, run tellings %+v; want the %s refusal and nothing told", err, runTellings(h), tc.arm)
			}
		})
	}
}

func TestAnOnDemandRunThatCannotBeToldSurfacesTheFailure(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(h *harness)
		// wantLogged is the ERROR record the failure leaves.
		wantLogged string
	}{
		{name: "a tally that cannot be read", wantLogged: "the on-demand production run's brief could not be composed; no run was started",
			arrange: func(h *harness) { h.sites.errs = map[time.Time]error{{}: errors.New("tally down")} }},
		{name: "a brief the prompt queue refuses", wantLogged: "the on-demand production run's brief could not be submitted; no run was started",
			arrange: func(h *harness) { h.queue.err = errors.New("queue down") }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := production(t)
			tc.arrange(h)

			// Act
			_, err := h.o.RunProduction(context.Background(), theScope)

			// Assert
			if _, refused := Refused(err); err == nil || refused || slices.Contains(h.meter.got, "production_check:run:0") {
				t.Fatalf("RunProduction = %v, metrics %v; want a failure, not a refusal, and no run counted", err, h.meter.got)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRunProduction, Message: tc.wantLogged}); !ok {
				t.Fatalf("records = %v, want the ERROR %q", h.logs.Records(), tc.wantLogged)
			}
		})
	}
}

func TestProductionRunSitesListEverySiteTheTallyKeeps(t *testing.T) {
	cases := []struct {
		name string
		// fixedAfter lands a child's fix for the site after it last fired.
		fixedAfter bool
		wantNew    int
	}{
		{name: "a site no fix covers is new", wantNew: 1},
		{name: "a site whose fix landed after it last fired is left out", fixedAfter: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := production(t)
			fired := priorDeploy.Add(-time.Hour)
			h.sites.answers[time.Time{}] = logsites.Answer{Sites: []logsites.Site{site("aaaaaaaaaaaa", "warn", fired)}}
			if tc.fixedAfter {
				if err := h.db.RecordApprovedProductionChildren(context.Background(), mediationKey(h), fired, []wsm.ProductionChild{{Workspace: "fixer", Kind: wsm.ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}}}); err != nil {
					t.Fatal(err)
				}
				if _, err := h.db.EndProductionChild(context.Background(), "fixer", wsm.ProductionChildLanded, fired.Add(time.Minute)); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			sites, err := h.o.productionRunSites(context.Background(), productionQueueOf(t, h), h.now, dlog.Context{})

			// Assert
			if err != nil || len(sites.New) != tc.wantNew || !strings.Contains(sites.Baseline, "on-demand run") {
				t.Fatalf("productionRunSites = (%+v, %v), want %d new against no span", sites, err, tc.wantNew)
			}
		})
	}
}

func TestAProductionRunSiteFileIsOneOfTheQueuesLogs(t *testing.T) {
	// Arrange
	dir := LogsDir("/state")

	// Act
	path := ProductionRunSitePath(dir, deployStarted)

	// Assert
	if !strings.HasPrefix(path, dir) || !strings.Contains(path, "production_run-") || path == ProductionSitePath(dir, deployStarted) {
		t.Fatalf("path = %q, want a run's own file in %s", path, dir)
	}
}

func TestAnApprovedDispatchMakesItsChildrenApartFromAnySpan(t *testing.T) {
	// Arrange: a span told and the automatic checks paused.
	h := production(t)
	toldProduction(t, h)
	pauseProduction(t, h)
	h.now = h.now.Add(time.Hour)

	// Act
	made, err := h.o.DispatchApprovedProduction(context.Background(), "ws-fixer", twoChildren())

	// Assert
	if err != nil || len(made) != 2 || !slices.Equal(h.children.made, []string{"fix-tail", "ask-footer"}) {
		t.Fatalf("DispatchApprovedProduction = (%v, %v), made %v; want both children", made, err, h.children.made)
	}
	if !strings.Contains(h.children.prompts[0], "ask-footer") {
		t.Fatalf("commissions = %q, want each naming its sibling", h.children.prompts)
	}
	children, err := h.db.ProductionChildrenOf(context.Background(), mediationKey(h))
	if err != nil || len(children) != 2 || !children[0].Check.Equal(h.now) {
		t.Fatalf("children = (%+v, %v), want both recorded at the dispatch", children, err)
	}
	if !slices.Contains(h.meter.got, "production_check:approved:2") {
		t.Fatalf("metrics = %v, want the approved dispatch counted", h.meter.got)
	}
}

func TestAnApprovedDispatchLeavesTheToldSpanOwed(t *testing.T) {
	// Arrange
	h := production(t)
	toldProduction(t, h)

	// Act
	_, err := h.o.DispatchApprovedProduction(context.Background(), "ws-fixer", twoChildren())

	// Assert
	owed, err2 := h.db.ProductionCheckOf(context.Background(), mediationKey(h))
	if err != nil || err2 != nil || owed == nil || !owed.Until.Equal(deployStarted) {
		t.Fatalf("DispatchApprovedProduction = %v; owed check (%+v, %v), want the told span still owed", err, owed, err2)
	}
}

func TestAnApprovedDispatchIsRefusedWholeAndUndone(t *testing.T) {
	cases := []struct {
		name    string
		ws      ids.WorkspaceID
		arrange func(t *testing.T, h *harness)
		arm     string
		// wantUndone is how many children were made and then undone.
		wantUndone int
	}{
		{name: "a workspace that is no production mediator", ws: "stranger", arm: ArmNotProductionMediator, arrange: func(*testing.T, *harness) {}},
		{name: "a site an open child owns refuses before anything is made", ws: "ws-fixer", arm: ArmSiteOwned, arrange: func(t *testing.T, h *harness) {
			if err := h.db.RecordApprovedProductionChildren(context.Background(), mediationKey(h), deployStarted, []wsm.ProductionChild{{Workspace: "holder", Kind: wsm.ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}}}); err != nil {
				t.Fatal(err)
			}
		}},
		{name: "a child that cannot be made undoes the ones made", ws: "ws-fixer", arm: ArmChildRefused, wantUndone: 1, arrange: func(_ *testing.T, h *harness) {
			h.children.createErrAt = 2
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := production(t)
			if _, err := h.o.mediatorOf(context.Background(), productionRole, productionQueueOf(t, h), dlog.Context{}); err != nil {
				t.Fatal(err)
			}
			tc.arrange(t, h)
			before, _ := h.db.ProductionChildrenOf(context.Background(), mediationKey(h))

			// Act
			_, err := h.o.DispatchApprovedProduction(context.Background(), tc.ws, twoChildren())

			// Assert
			refused, ok := Refused(err)
			after, _ := h.db.ProductionChildrenOf(context.Background(), mediationKey(h))
			if !ok || refused.Arm != tc.arm || len(h.children.undone) != tc.wantUndone || len(after) != len(before) {
				t.Fatalf("DispatchApprovedProduction = %v, undone %v, children %d (before %d); want %s, %d undone, nothing recorded", err, h.children.undone, len(after), len(before), tc.arm, tc.wantUndone)
			}
		})
	}
}

func TestAnApprovedDispatchOfNoChildPanics(t *testing.T) {
	// Arrange
	h := production(t)
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("DispatchApprovedProduction of no child did not panic")
		}
	}()

	// Act
	_, _ = h.o.DispatchApprovedProduction(context.Background(), "ws-fixer", ProductionDecisionRequest{Summary: "none"})
}

func TestLeaveOutFixedDropsOnlySitesFixedSinceTheyLastFired(t *testing.T) {
	fired := deployStarted
	cases := []struct {
		name      string
		landed    time.Time
		wantNew   int
		wantFixed int
	}{
		{name: "a fix that landed after the site last fired leaves it out", landed: fired.Add(time.Minute), wantFixed: 1},
		{name: "a fix the site fired after keeps it listed", landed: fired.Add(-time.Minute), wantNew: 1},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			sites := ProductionSites{New: []logsites.Site{site("aaaaaaaaaaaa", "warn", fired), site("bbbbbbbbbbbb", "warn", fired)}}
			fixed := []wsm.FixedSite{{Site: "aaaaaaaaaaaa", Workspace: "fixer", LandedAt: tc.landed}}

			// Act
			got := leaveOutFixed(sites, fixed)

			// Assert: the unfixed site always stays.
			if len(got.New) != tc.wantNew+1 || got.Fixed != tc.wantFixed || got.New[len(got.New)-1].Key != "bbbbbbbbbbbb" {
				t.Fatalf("leaveOutFixed = %+v, want %d of the fixed site kept and %d left out", got, tc.wantNew, tc.wantFixed)
			}
		})
	}
}

func TestRenderProductionSitesCountsTheSitesLeftOutAsFixed(t *testing.T) {
	cases := []struct {
		name  string
		fixed int
		want  bool
	}{
		{name: "fixed sites left out are counted", fixed: 2, want: true},
		{name: "no fixed site says nothing of them", fixed: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			file := RenderProductionSites(ProductionSites{Fixed: tc.fixed}, wsm.ProductionCheck{Since: priorDeploy, Until: deployStarted})

			// Assert
			if got := strings.Contains(file, "Left out as fixed: 2 sites whose fix landed after they last fired."); got != tc.want {
				t.Fatalf("site file %q holds the fixed count %v, want %v", file, got, tc.want)
			}
		})
	}
}
