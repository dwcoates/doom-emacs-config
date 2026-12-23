package server

import (
	"context"
	"math"
	"testing"

	"zettel/daemon/internal/runtimemetrics"

	"connectrpc.com/connect"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

const (
	switchRepeat = zettelv1.ReportedLatencyKind_REPORTED_LATENCY_KIND_SWITCH_REPEAT
	pageBoot     = zettelv1.ReportedLatencyKind_REPORTED_LATENCY_KIND_PAGE_BOOT
)

func latency(kind zettelv1.ReportedLatencyKind, ws *workspacev1.WorkspaceRef, seconds float64) *zettelv1.ReportedLatency {
	return &zettelv1.ReportedLatency{Kind: kind, Workspace: ws, Seconds: seconds}
}

func reportLatencies(t *testing.T, h *harness, latencies ...*zettelv1.ReportedLatency) (*zettelv1.ReportLatenciesResponse, error) {
	t.Helper()
	resp, err := h.Client.ReportLatencies(context.Background(), connect.NewRequest(&zettelv1.ReportLatenciesRequest{Latencies: latencies}))
	if err != nil {
		return nil, err
	}
	return resp.Msg, nil
}

func TestReportLatenciesRecordsEveryLatencyOfAKnownWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := reportLatencies(t, h, latency(switchRepeat, ref(), 0.08), latency(pageBoot, ref(), 0.4))

	// Assert
	if err != nil || resp.GetSuccess().GetRecorded().GetRecorded() != 2 {
		t.Fatalf("ReportLatencies = %v, %v; want both recorded", resp, err)
	}
	got := h.Latencies.all()
	if len(got) != 2 || got[0] != (observedLatency{testWorkspaceID, "switch_repeat", 0.08}) || got[1].kind != "page_boot" {
		t.Fatalf("observed = %+v", got)
	}
}

func TestReportLatenciesDropsAndCountsAWorkspaceTheRegistryNoLongerHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	gone := &workspacev1.WorkspaceRef{Id: "closed-and-forgotten"}

	// Act
	resp, err := reportLatencies(t, h, latency(switchRepeat, ref(), 0.08), latency(switchRepeat, gone, 0.09), latency(pageBoot, gone, 1))

	// Assert
	partly := resp.GetSuccess().GetPartlyRecorded()
	if err != nil || partly.GetRecorded() != 1 || partly.GetDroppedUnknownWorkspace() != 2 {
		t.Fatalf("ReportLatencies = %v, %v; want 1 recorded and 2 dropped", resp, err)
	}
	if got := h.Latencies.all(); len(got) != 1 || got[0].workspace != testWorkspaceID {
		t.Fatalf("observed = %+v, want only the known workspace's", got)
	}
}

func TestReportLatenciesRefusesTheWholeBatchOnARefWhoseDirDisagrees(t *testing.T) {
	// Arrange
	h := newHarness(t)
	wrong := &workspacev1.WorkspaceRef{Id: string(testWorkspaceID), Dir: "/elsewhere"}

	// Act
	resp, err := reportLatencies(t, h, latency(pageBoot, wrong, 0.4))

	// Assert
	mismatch := resp.GetError().GetWorkspaceRefMismatch()
	if err != nil || mismatch.GetRegistryDir() != testWorkspaceDir || mismatch.GetReportedDir() != "/elsewhere" || mismatch.GetWorkspaceId() != string(testWorkspaceID) {
		t.Fatalf("ReportLatencies = %v, %v; want the mismatch refusal with its evidence", resp, err)
	}
	if got := h.Latencies.all(); len(got) != 0 {
		t.Fatalf("a refused batch recorded %+v", got)
	}
}

func TestReportLatenciesSaysSoWhenTheMetricsSurfaceIsOff(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Latencies.enabled = false

	// Act
	resp, err := reportLatencies(t, h, latency(pageBoot, ref(), 0.4))

	// Assert
	if err != nil || resp.GetSuccess().GetMetricsOff() == nil {
		t.Fatalf("ReportLatencies = %v, %v; want metrics_off", resp, err)
	}
	if got := h.Latencies.all(); len(got) != 0 {
		t.Fatalf("the off surface recorded %+v", got)
	}
}

func TestReportLatenciesAcceptsAnEmptyBatch(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := reportLatencies(t, h)

	// Assert
	if err != nil || resp.GetSuccess().GetRecorded() == nil || resp.GetSuccess().GetRecorded().GetRecorded() != 0 {
		t.Fatalf("ReportLatencies = %v, %v; want an empty recorded answer", resp, err)
	}
}

func TestReportLatenciesRefusesAMalformedLatency(t *testing.T) {
	cases := []struct {
		name    string
		latency *zettelv1.ReportedLatency
	}{
		{name: "no workspace", latency: latency(pageBoot, nil, 0.4)},
		{name: "a blank workspace id", latency: latency(pageBoot, &workspacev1.WorkspaceRef{}, 0.4)},
		{name: "an unspecified kind", latency: latency(zettelv1.ReportedLatencyKind_REPORTED_LATENCY_KIND_UNSPECIFIED, ref(), 0.4)},
		{name: "a negative duration", latency: latency(pageBoot, ref(), -0.1)},
		{name: "a non-finite duration", latency: latency(pageBoot, ref(), math.Inf(1))},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := reportLatencies(t, h, latency(pageBoot, ref(), 0.2), tc.latency)

			// Assert
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
			if got := h.Latencies.all(); len(got) != 0 {
				t.Fatalf("a malformed batch recorded %+v", got)
			}
		})
	}
}

// startup is one editor startup milestone, reached from a spawned daemon.
func startup(milestone zettelv1.EditorStartupMilestone, seconds float64) *zettelv1.ReportedEditorStartup {
	return &zettelv1.ReportedEditorStartup{
		Milestone:                milestone,
		Daemon:                   &zettelv1.ReportedEditorStartup_Spawned{Spawned: &zettelv1.EditorStartupDaemonSpawned{}},
		SecondsSinceProcessStart: seconds,
	}
}

func reportBatch(t *testing.T, h *harness, req *zettelv1.ReportLatenciesRequest) (*zettelv1.ReportLatenciesResponse, error) {
	t.Helper()
	resp, err := h.Client.ReportLatencies(context.Background(), connect.NewRequest(req))
	if err != nil {
		return nil, err
	}
	return resp.Msg, nil
}

func TestReportLatenciesRecordsTheEditorsStartupMilestonesAsRestarts(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		Latencies: []*zettelv1.ReportedLatency{latency(pageBoot, ref(), 0.4)},
		EditorStartup: []*zettelv1.ReportedEditorStartup{
			startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_DAEMON_LINKED, 2.5),
			startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_ALL_TABS, 6),
		},
	})

	// Assert
	if err != nil || resp.GetSuccess().GetRecorded().GetRecorded() != 1 {
		t.Fatalf("ReportLatencies = %v, %v; want the one latency counted", resp, err)
	}
	if got := h.Latencies.startups(); len(got) != 2 || got[0] != "editor_start:daemon_linked/spawned/2.5" || got[1] != "editor_start:all_tabs/spawned/6" {
		t.Fatalf("restarts = %v, want both milestones as editor_start", got)
	}
}

func TestReportLatenciesRecordsTheEditorsMilestonesWhenEveryLatencyIsDropped(t *testing.T) {
	// Arrange
	h := newHarness(t)
	gone := &workspacev1.WorkspaceRef{Id: "closed-and-forgotten"}

	// Act
	_, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		Latencies:     []*zettelv1.ReportedLatency{latency(pageBoot, gone, 0.4)},
		EditorStartup: []*zettelv1.ReportedEditorStartup{startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, 1)},
	})

	// Assert
	if err != nil || len(h.Latencies.startups()) != 1 {
		t.Fatalf("err = %v, restarts = %v; want the milestone recorded", err, h.Latencies.startups())
	}
}

func TestReportLatenciesRecordsNoMilestoneOfARefusedBatch(t *testing.T) {
	// Arrange
	h := newHarness(t)
	wrong := &workspacev1.WorkspaceRef{Id: string(testWorkspaceID), Dir: "/elsewhere"}

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		Latencies:     []*zettelv1.ReportedLatency{latency(pageBoot, wrong, 0.4)},
		EditorStartup: []*zettelv1.ReportedEditorStartup{startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, 1)},
	})

	// Assert
	if err != nil || resp.GetError().GetWorkspaceRefMismatch() == nil || len(h.Latencies.startups()) != 0 {
		t.Fatalf("ReportLatencies = %v, %v, restarts = %v; want the refusal and nothing recorded", resp, err, h.Latencies.startups())
	}
}

func TestReportLatenciesRecordsNoMilestoneWhenTheMetricsSurfaceIsOff(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Latencies.enabled = false

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		EditorStartup: []*zettelv1.ReportedEditorStartup{startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, 1)},
	})

	// Assert
	if err != nil || resp.GetSuccess().GetMetricsOff() == nil || len(h.Latencies.startups()) != 0 {
		t.Fatalf("ReportLatencies = %v, %v; want metrics_off and nothing recorded", resp, err)
	}
}

func TestReportLatenciesRefusesAMalformedStartupMilestone(t *testing.T) {
	unset := startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, 1)
	unset.Daemon = nil
	cases := []struct {
		name      string
		milestone *zettelv1.ReportedEditorStartup
	}{
		{name: "an unspecified milestone", milestone: startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_UNSPECIFIED, 1)},
		{name: "no daemon arm", milestone: unset},
		{name: "a negative time", milestone: startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, -1)},
		{name: "a non-finite time", milestone: startup(zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, math.NaN())},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
				Latencies:     []*zettelv1.ReportedLatency{latency(pageBoot, ref(), 0.2)},
				EditorStartup: []*zettelv1.ReportedEditorStartup{tc.milestone},
			})

			// Assert
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
			if len(h.Latencies.all()) != 0 || len(h.Latencies.startups()) != 0 {
				t.Fatalf("a malformed batch recorded %+v and %v", h.Latencies.all(), h.Latencies.startups())
			}
		})
	}
}

func editorLatency(kind zettelv1.EditorLatencyKind, seconds float64) *zettelv1.ReportedEditorLatency {
	return &zettelv1.ReportedEditorLatency{Kind: kind, Seconds: seconds}
}

func TestReportLatenciesRecordsTheEditorsOwnLatencies(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		Latencies: []*zettelv1.ReportedLatency{latency(pageBoot, ref(), 0.4)},
		EditorLatencies: []*zettelv1.ReportedEditorLatency{
			editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_STALL, 0.25),
			editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_ELISP_RELOAD, 0.3),
		},
	})

	// Assert
	if err != nil || resp.GetSuccess().GetRecorded().GetRecorded() != 1 {
		t.Fatalf("ReportLatencies = %v, %v; want only the workspace latency counted", resp, err)
	}
	want := []observedLatency{{kind: "editor_stall", seconds: 0.25}, {kind: "elisp_reload", seconds: 0.3}}
	if got := h.Latencies.editorLatencies(); len(got) != 2 || got[0] != want[0] || got[1] != want[1] {
		t.Fatalf("editor latencies = %+v, want %+v", got, want)
	}
}

func TestReportLatenciesRecordsTheEditorsLatenciesWhenEveryLatencyIsDropped(t *testing.T) {
	// Arrange
	h := newHarness(t)
	gone := &workspacev1.WorkspaceRef{Id: "closed-and-forgotten"}

	// Act
	_, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		Latencies:       []*zettelv1.ReportedLatency{latency(pageBoot, gone, 0.4)},
		EditorLatencies: []*zettelv1.ReportedEditorLatency{editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_STALL, 0.1)},
	})

	// Assert
	if err != nil || len(h.Latencies.editorLatencies()) != 1 {
		t.Fatalf("err = %v, editor latencies = %v; want the editor latency recorded", err, h.Latencies.editorLatencies())
	}
}

func TestReportLatenciesRecordsNoEditorLatencyOfARefusedBatch(t *testing.T) {
	// Arrange
	h := newHarness(t)
	wrong := &workspacev1.WorkspaceRef{Id: string(testWorkspaceID), Dir: "/elsewhere"}

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		Latencies:       []*zettelv1.ReportedLatency{latency(pageBoot, wrong, 0.4)},
		EditorLatencies: []*zettelv1.ReportedEditorLatency{editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_STALL, 0.1)},
	})

	// Assert
	if err != nil || resp.GetError().GetWorkspaceRefMismatch() == nil || len(h.Latencies.editorLatencies()) != 0 {
		t.Fatalf("ReportLatencies = %v, %v, editor = %v; want the refusal and nothing recorded", resp, err, h.Latencies.editorLatencies())
	}
}

func TestReportLatenciesRecordsNoEditorLatencyWhenTheMetricsSurfaceIsOff(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Latencies.enabled = false

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		EditorLatencies: []*zettelv1.ReportedEditorLatency{editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_STALL, 0.1)},
	})

	// Assert
	if err != nil || resp.GetSuccess().GetMetricsOff() == nil || len(h.Latencies.editorLatencies()) != 0 {
		t.Fatalf("ReportLatencies = %v, %v; want metrics_off and nothing recorded", resp, err)
	}
}

func TestReportLatenciesRefusesAMalformedEditorLatency(t *testing.T) {
	cases := []struct {
		name    string
		latency *zettelv1.ReportedEditorLatency
	}{
		{name: "an unspecified kind", latency: editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_UNSPECIFIED, 0.1)},
		{name: "a negative duration", latency: editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_STALL, -1)},
		{name: "a non-finite duration", latency: editorLatency(zettelv1.EditorLatencyKind_EDITOR_LATENCY_KIND_STALL, math.Inf(1))},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
				Latencies:       []*zettelv1.ReportedLatency{latency(pageBoot, ref(), 0.2)},
				EditorLatencies: []*zettelv1.ReportedEditorLatency{tc.latency},
			})

			// Assert
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
			if len(h.Latencies.all()) != 0 || len(h.Latencies.editorLatencies()) != 0 {
				t.Fatalf("a malformed batch recorded %+v and %+v", h.Latencies.all(), h.Latencies.editorLatencies())
			}
		})
	}
}

// timerStall is a stall a named timer function held the loop for.
func timerStall(symbol string, seconds float64) *zettelv1.ReportedEditorStall {
	return &zettelv1.ReportedEditorStall{Seconds: seconds, Culprit: &zettelv1.EditorStallCulprit{
		Work: &zettelv1.EditorStallCulprit_Timer{Timer: &zettelv1.EditorStallTimer{Function: &zettelv1.EditorStallFunction{
			Function: &zettelv1.EditorStallFunction_Named{Named: &zettelv1.EditorStallFunctionNamed{Symbol: symbol}},
		}}},
	}}
}

func TestReportLatenciesRecordsTheEditorsStallsByCulprit(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		EditorStalls: []*zettelv1.ReportedEditorStall{timerStall("zettel-workspace-roster--reconcile", 0.2)},
	})

	// Assert
	if err != nil || resp.GetSuccess().GetRecorded() == nil {
		t.Fatalf("ReportLatencies = %v, %v; want recorded", resp, err)
	}
	want := observedEditorStall{kind: "editor_stall", culprit: runtimemetrics.StallCulprit{Source: "timer", Function: "zettel-workspace-roster--reconcile"}, seconds: 0.2}
	if got := h.Latencies.editorStalls(); len(got) != 1 || got[0] != want {
		t.Fatalf("editor stalls = %+v, want [%+v]", got, want)
	}
}

func TestReportLatenciesRecordsNoStallOfABatchWithAMalformedStall(t *testing.T) {
	// Arrange
	h := newHarness(t)
	noCulprit := &zettelv1.ReportedEditorStall{Seconds: 0.2}

	// Act
	_, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		EditorStalls: []*zettelv1.ReportedEditorStall{timerStall("zettel-x", 0.1), noCulprit},
	})

	// Assert
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
	if got := h.Latencies.editorStalls(); len(got) != 0 {
		t.Fatalf("a malformed batch recorded %+v", got)
	}
}

func TestReportLatenciesRecordsTheEditorsMemoryWindows(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		EditorMemory: []*zettelv1.ReportedEditorMemory{
			{Collections: 7, CollectionSeconds: 1.5, AllocatedBytes: 100 << 20},
			{Collections: 0, CollectionSeconds: 0, AllocatedBytes: 4096},
		},
	})

	// Assert
	if err != nil || resp.GetSuccess().GetRecorded() == nil {
		t.Fatalf("ReportLatencies = %v, %v; want recorded", resp, err)
	}
	want := []runtimemetrics.EditorMemory{
		{Collections: 7, CollectionSeconds: 1.5, AllocatedBytes: 100 << 20},
		{Collections: 0, CollectionSeconds: 0, AllocatedBytes: 4096},
	}
	if got := h.Latencies.editorMemory(); len(got) != 2 || got[0] != want[0] || got[1] != want[1] {
		t.Fatalf("editor memory = %+v, want %+v", got, want)
	}
}

func TestReportLatenciesRecordsNoMemoryOfABatchWithAMalformedWindow(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := reportBatch(t, h, &zettelv1.ReportLatenciesRequest{
		EditorMemory: []*zettelv1.ReportedEditorMemory{
			{Collections: 1, CollectionSeconds: 0.1},
			{Collections: 1, CollectionSeconds: -0.1},
		},
	})

	// Assert
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
	if got := h.Latencies.editorMemory(); len(got) != 0 {
		t.Fatalf("a malformed batch recorded %+v", got)
	}
}
