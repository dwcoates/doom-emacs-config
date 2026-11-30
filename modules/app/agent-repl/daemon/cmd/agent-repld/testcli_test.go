package main

import (
	"bytes"
	"context"
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	"agentrepl/proto/agentrepl/v1/agentreplv1connect"
	testrunv1 "agentrepl/proto/testrun/v1"

	"agent-repld/internal/testcases"
)

// testRunsDaemon streams FRAMES for any RunTests, recording the request.
type testRunsDaemon struct {
	agentreplv1connect.UnimplementedAgentReplHandler
	frames []*agentreplv1.RunTestsResponse
	got    *agentreplv1.RunTestsRequest
}

func (d *testRunsDaemon) RunTests(_ context.Context, req *connect.Request[agentreplv1.RunTestsRequest], stream *connect.ServerStream[agentreplv1.RunTestsResponse]) error {
	d.got = req.Msg
	for _, f := range d.frames {
		if err := stream.Send(f); err != nil {
			return err
		}
	}
	return nil
}

// runTestCLI runs `agent-repld test ARGS` against DAEMON from /wt/caller/src.
func runTestCLI(t *testing.T, daemon *testRunsDaemon, args ...string) (int, string, string) {
	t.Helper()
	_, handler := agentreplv1connect.NewAgentReplHandler(daemon)
	server := httptest.NewServer(handler)
	t.Cleanup(server.Close)
	var out, errOut bytes.Buffer
	deps := atCaller(cliDeps{
		address: func(string) (string, error) { return server.URL, nil },
		// The command's options are kept, so a dry run's interceptor stops
		// what it would stop against a real daemon.
		client: func(_ string, options ...connect.ClientOption) agentreplv1connect.AgentReplClient {
			return agentreplv1connect.NewAgentReplClient(http.DefaultClient, server.URL, options...)
		},
	})
	code := runNoun(context.Background(), testNoun, args, deps, &out, &errOut)
	return code, out.String(), errOut.String()
}

func eventFrame(ev *testrunv1.TestRunEvent) *agentreplv1.RunTestsResponse {
	return &agentreplv1.RunTestsResponse{Frame: &agentreplv1.RunTestsResponse_Event{Event: ev}}
}

func endedFrame(passed bool) *agentreplv1.RunTestsResponse {
	ended := &testrunv1.TestRunEnded{Outcome: &testrunv1.TestRunEnded_Passed{Passed: &testrunv1.TestRunEndedPassed{}}}
	if !passed {
		ended.Outcome = &testrunv1.TestRunEnded_Failed{Failed: &testrunv1.TestRunEndedFailed{FailedUnits: 1}}
	}
	return eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: ended}})
}

func TestTestRunExitsByHowTheRunEnded(t *testing.T) {
	cases := []struct {
		name   string
		frames []*agentreplv1.RunTestsResponse
		want   int
	}{
		{name: "a passing run", frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}, want: exitSuccess},
		{name: "a plan-only run that planned", frames: []*agentreplv1.RunTestsResponse{eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: &testrunv1.TestRunEnded{
			Outcome: &testrunv1.TestRunEnded_Planned{Planned: &testrunv1.TestRunEndedPlanned{PlannedUnits: 3}}}}})}, want: exitSuccess},
		{name: "a failing run", frames: []*agentreplv1.RunTestsResponse{endedFrame(false)}, want: exitTestsFailed},
		{name: "a refused selection", frames: []*agentreplv1.RunTestsResponse{eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Refused{Refused: &testrunv1.TestRunRefused{Detail: "no"}}})}, want: exitRefused},
		{name: "a daemon error", frames: []*agentreplv1.RunTestsResponse{{Frame: &agentreplv1.RunTestsResponse_Error{Error: &agentreplv1.RunTestsError{Cause: &agentreplv1.RunTestsError_NoSelection{NoSelection: &agentreplv1.RunTestsNoSelection{}}}}}}, want: exitRefused},
		{name: "a stream that ends without its end", frames: nil, want: exitFailure},
		{name: "a repeat whose first run failed and last passed", frames: []*agentreplv1.RunTestsResponse{endedFrame(false), endedFrame(true)}, want: exitTestsFailed},
		{name: "a run the runner stopped before it planned", frames: []*agentreplv1.RunTestsResponse{eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Aborted{Aborted: &testrunv1.TestRunAborted{Selection: "ERT file test-x.el", Detail: "no"}}})}, want: exitFailure},
		{name: "a run the runner never ended", frames: []*agentreplv1.RunTestsResponse{{Frame: &agentreplv1.RunTestsResponse_Error{Error: &agentreplv1.RunTestsError{Cause: &agentreplv1.RunTestsError_RunnerFailed{RunnerFailed: &agentreplv1.RunTestsRunnerFailed{ExitCode: 2}}}}}}, want: exitFailure},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			daemon := &testRunsDaemon{frames: tc.frames}

			// Act
			code, out, errOut := runTestCLI(t, daemon, "run", "-go", "../daemon/internal/merge")

			// Assert
			if code != tc.want {
				t.Fatalf("exit = %d, want %d; stdout %q stderr %q", code, tc.want, out, errOut)
			}
			if lines := strings.Count(out, "\n"); lines != len(tc.frames) {
				t.Fatalf("printed %d lines, want one per frame:\n%s", lines, out)
			}
		})
	}
}

// handedOverFrame is the incumbent's answer for a workspace it handed to the
// successor at ADDRESS.
func handedOverFrame(address string) *agentreplv1.RunTestsResponse {
	return &agentreplv1.RunTestsResponse{Frame: &agentreplv1.RunTestsResponse_Error{Error: &agentreplv1.RunTestsError{
		Cause: &agentreplv1.RunTestsError_TransferringAway{TransferringAway: &agentreplv1.RunTestsTransferringAway{Address: address}}}}}
}

// runTestCLIAcrossHandover runs `agent-repld test ARGS` with INCUMBENT as the
// advertised daemon and SUCCESSOR reachable at the address the incumbent's
// refusal names.
func runTestCLIAcrossHandover(t *testing.T, incumbent, successor *testRunsDaemon, args ...string) (int, string, string) {
	t.Helper()
	servers := map[string]*httptest.Server{}
	for name, daemon := range map[string]*testRunsDaemon{"incumbent": incumbent, "successor": successor} {
		_, handler := agentreplv1connect.NewAgentReplHandler(daemon)
		servers[name] = httptest.NewServer(handler)
		t.Cleanup(servers[name].Close)
	}
	incumbent.frames = []*agentreplv1.RunTestsResponse{handedOverFrame(servers["successor"].URL)}
	var out, errOut bytes.Buffer
	deps := atCaller(cliDeps{
		address: func(string) (string, error) { return servers["incumbent"].URL, nil },
		client: func(address string, _ ...connect.ClientOption) agentreplv1connect.AgentReplClient {
			return agentreplv1connect.NewAgentReplClient(http.DefaultClient, address)
		},
	})
	code := runNoun(context.Background(), testNoun, args, deps, &out, &errOut)
	return code, out.String(), errOut.String()
}

func TestTestRunRefusedAsHandedOverIsSentNowhereElse(t *testing.T) {
	cases := []struct {
		name   string
		assert func(t *testing.T, code int, out, errOut string, successor *testRunsDaemon)
	}{
		{
			name: "the run is answered as refused",
			assert: func(t *testing.T, code int, out, _ string, _ *testRunsDaemon) {
				if code != exitRefused || !strings.Contains(out, "transferringAway") {
					t.Fatalf("exit %d stdout %q, want the refusal printed as refused", code, out)
				}
			},
		},
		{
			name: "the address the refusal names is never dialed",
			assert: func(t *testing.T, _ int, _, _ string, successor *testRunsDaemon) {
				if successor.got != nil {
					t.Fatalf("successor request %v, want none: the shared address's daemon forwards a handed-over run itself", successor.got)
				}
			},
		},
		{
			name: "the refusal says what it means",
			assert: func(t *testing.T, _ int, _, errOut string, _ *testRunsDaemon) {
				if !strings.Contains(errOut, "run the tests again once the restart finishes") {
					t.Fatalf("stderr = %q, want the handed-over refusal said", errOut)
				}
			},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			incumbent := &testRunsDaemon{}
			successor := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

			// Act
			code, out, errOut := runTestCLIAcrossHandover(t, incumbent, successor, "run", "-go", "pkg=TestA")

			// Assert
			tc.assert(t, code, out, errOut, successor)
		})
	}
}

func TestTestRunSendsTheCallingWorkspaceAndItsSelection(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-go", "pkg=TestA")

	// Assert
	if code != exitSuccess || daemon.got.GetWorkspace().GetId() != "ws-caller" {
		t.Fatalf("exit %d, request %v, stderr %q; want the caller's workspace", code, daemon.got, errOut)
	}
	if got := daemon.got.GetRun().GetSelections()[0].GetGoPackage().GetPackageDir(); got != "src/pkg" {
		t.Fatalf("package dir = %q, want src/pkg: relative to the worktree", got)
	}
}

func TestTestRunRefusesARunNamingNoTest(t *testing.T) {
	// Act
	code, _, errOut := runTestCLI(t, &testRunsDaemon{}, "run")

	// Assert
	if code != exitFailure || !strings.Contains(errOut, "the full suite is the merge queue's to run") {
		t.Fatalf("exit %d, stderr %q; want the usage refusal", code, errOut)
	}
}

func TestBuildSelections(t *testing.T) {
	goAll := func(dir string) *testrunv1.TestSelection {
		return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_GoPackage{GoPackage: &testrunv1.TestSelectionGoPackage{PackageDir: dir,
			Tests: &testrunv1.TestSelectionGoPackage_All{All: &testrunv1.TestSelectionGoAllTests{}}}}}
	}
	cases := []struct {
		name string
		sel  testSelections
		want []*testrunv1.TestSelection
	}{
		{name: "a package relative to the working directory", sel: testSelections{goSel: []string{"../daemon/internal/merge"}}, want: []*testrunv1.TestSelection{goAll("daemon/internal/merge")}},
		{name: "an absolute package path", sel: testSelections{goSel: []string{"/wt/caller/x/y"}}, want: []*testrunv1.TestSelection{goAll("x/y")}},
		{name: "named tests and subtest paths of one test", sel: testSelections{goSel: []string{"p=TestA,TestB/case/inner,TestB/other"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_GoPackage{GoPackage: &testrunv1.TestSelectionGoPackage{
			PackageDir: "src/p", Tests: &testrunv1.TestSelectionGoPackage_Named{Named: &testrunv1.TestSelectionGoNamedTests{Tests: []*testrunv1.TestSelectionGoTest{
				{Name: "TestA", Scope: &testrunv1.TestSelectionGoTest_Whole{Whole: &testrunv1.TestSelectionGoWholeTest{}}},
				{Name: "TestB", Scope: &testrunv1.TestSelectionGoTest_Subtests{Subtests: &testrunv1.TestSelectionGoSubtests{Paths: []*testrunv1.TestSelectionGoSubtestPath{
					{Segments: []string{"case", "inner"}}, {Segments: []string{"other"}}}}}},
			}}}}}}}},
		{name: "a whole test and one of its subtests run it whole", sel: testSelections{goSel: []string{"p=TestB/x,TestB"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_GoPackage{GoPackage: &testrunv1.TestSelectionGoPackage{
			PackageDir: "src/p", Tests: &testrunv1.TestSelectionGoPackage_Named{Named: &testrunv1.TestSelectionGoNamedTests{Tests: []*testrunv1.TestSelectionGoTest{
				{Name: "TestB", Scope: &testrunv1.TestSelectionGoTest_Whole{Whole: &testrunv1.TestSelectionGoWholeTest{}}}}}}}}}}},
		{name: "a vitest file's names gather into one selection", sel: testSelections{vitest: []string{"a.test.ts=one, with a comma", "a.test.ts=two"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_VitestFile{VitestFile: &testrunv1.TestSelectionVitestFile{
			File: "src/a.test.ts", Tests: &testrunv1.TestSelectionVitestFile_Named{Named: &testrunv1.TestSelectionVitestNamedTests{FullNames: []string{"one, with a comma", "two"}}}}}}}},
		{name: "a whole vitest file outranks its names", sel: testSelections{vitest: []string{"a.test.ts=one", "a.test.ts"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_VitestFile{VitestFile: &testrunv1.TestSelectionVitestFile{
			File: "src/a.test.ts", Tests: &testrunv1.TestSelectionVitestFile_All{All: &testrunv1.TestSelectionVitestAllTests{}}}}}}},
		{name: "named ERT tests of a file named by its path", sel: testSelections{ert: []string{"./test-x.el=a-test,b-test"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_ErtFile{ErtFile: &testrunv1.TestSelectionErtFile{
			File: "src/test-x.el", Tests: &testrunv1.TestSelectionErtFile_Named{Named: &testrunv1.TestSelectionErtNamedTests{TestNames: []string{"a-test", "b-test"}}}}}}}},
		{name: "an ERT file named by an absolute path inside the worktree", sel: testSelections{ert: []string{"/wt/caller/lisp/test-x.el=a-test"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_ErtFile{ErtFile: &testrunv1.TestSelectionErtFile{
			File: "lisp/test-x.el", Tests: &testrunv1.TestSelectionErtFile_Named{Named: &testrunv1.TestSelectionErtNamedTests{TestNames: []string{"a-test"}}}}}}}},
		{name: "a bare ERT file name, which the runner finds in the ERT suite's directory", sel: testSelections{ert: []string{"test-x.el=a-test"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_ErtFile{ErtFile: &testrunv1.TestSelectionErtFile{
			File: "test-x.el", Tests: &testrunv1.TestSelectionErtFile_Named{Named: &testrunv1.TestSelectionErtNamedTests{TestNames: []string{"a-test"}}}}}}}},
		{name: "whole suites by name", sel: testSelections{suites: []string{"daemon", "ert"}}, want: []*testrunv1.TestSelection{
			{Target: &testrunv1.TestSelection_Suite{Suite: &testrunv1.TestSelectionSuite{Name: "daemon"}}},
			{Target: &testrunv1.TestSelection_Suite{Suite: &testrunv1.TestSelectionSuite{Name: "ert"}}}}},
		{name: "every suite", sel: testSelections{every: true}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_EverySuite{EverySuite: &testrunv1.TestSelectionEverySuite{}}}}},
		{name: "named harness groups", sel: testSelections{harness: []string{"t.sh=g1,g2"}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_Harness{Harness: &testrunv1.TestSelectionHarness{
			Script: "src/t.sh", Groups: &testrunv1.TestSelectionHarness_Named{Named: &testrunv1.TestSelectionHarnessNamedGroups{Names: []string{"g1", "g2"}}}}}}}},
		{name: "a Go subtest name with an escaped comma", sel: testSelections{goSel: []string{`p=TestA/x\,y`}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_GoPackage{GoPackage: &testrunv1.TestSelectionGoPackage{
			PackageDir: "src/p", Tests: &testrunv1.TestSelectionGoPackage_Named{Named: &testrunv1.TestSelectionGoNamedTests{Tests: []*testrunv1.TestSelectionGoTest{
				{Name: "TestA", Scope: &testrunv1.TestSelectionGoTest_Subtests{Subtests: &testrunv1.TestSelectionGoSubtests{Paths: []*testrunv1.TestSelectionGoSubtestPath{
					{Segments: []string{"x,y"}}}}}}}}}}}}}},
		{name: "an ERT name with an escaped comma", sel: testSelections{ert: []string{`test-x.el=a\,b`}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_ErtFile{ErtFile: &testrunv1.TestSelectionErtFile{
			File: "test-x.el", Tests: &testrunv1.TestSelectionErtFile_Named{Named: &testrunv1.TestSelectionErtNamedTests{TestNames: []string{"a,b"}}}}}}}},
		{name: "a harness group with an escaped comma", sel: testSelections{harness: []string{`t.sh=g\,1`}}, want: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_Harness{Harness: &testrunv1.TestSelectionHarness{
			Script: "src/t.sh", Groups: &testrunv1.TestSelectionHarness_Named{Named: &testrunv1.TestSelectionHarnessNamedGroups{Names: []string{"g,1"}}}}}}}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := buildSelections("/wt/caller", "/wt/caller/src", tc.sel)

			// Assert
			if err != nil || !proto.Equal(got, &testrunv1.TestRunRequest{Selections: tc.want}) {
				t.Fatalf("buildSelections = %v, %v; want %v", got, err, tc.want)
			}
		})
	}
}

func TestBuildSelectionsRefuses(t *testing.T) {
	cases := []struct {
		name string
		sel  testSelections
		want string
	}{
		{name: "a path outside the worktree", sel: testSelections{goSel: []string{"../../elsewhere"}}, want: "outside the workspace's worktree"},
		{name: "an empty Go test name", sel: testSelections{goSel: []string{"p=TestA,,TestB"}}, want: "an empty name in the list"},
		{name: "an empty vitest name", sel: testSelections{vitest: []string{"a.test.ts= "}}, want: "an empty test name"},
		{name: "an ERT file outside the worktree", sel: testSelections{ert: []string{"/elsewhere/lisp/test-x.el=a-test"}}, want: "outside the workspace's worktree"},
		{name: "an empty ERT name", sel: testSelections{ert: []string{"x.el=a,"}}, want: "an empty name in the list"},
		{name: "an empty harness group", sel: testSelections{harness: []string{"t.sh=,g"}}, want: "an empty name in the list"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			_, err := buildSelections("/wt/caller", "/wt/caller/src", tc.sel)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tc.want) {
				t.Fatalf("buildSelections = %v, want an error containing %q", err, tc.want)
			}
		})
	}
}

func TestTestRunSendsItsOptions(t *testing.T) {
	cases := []struct {
		name  string
		args  []string
		check func(*agentreplv1.RunTestsRequest) bool
	}{
		{name: "an agent's run names its workspace as the requester", args: []string{"-go", "pkg"},
			check: func(r *agentreplv1.RunTestsRequest) bool {
				return r.GetRequester().GetWorkspace().GetWorkspace().GetId() == "ws-caller" && r.GetCpuLoad() == nil && !r.GetRun().GetPlanOnly()
			}},
		{name: "a dry run is sent plan-only, past the dry run's interceptor", args: []string{"-go", "pkg=TestA", "-dry-run"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return r.GetRun().GetPlanOnly() }},
		{name: "coverage of a suite", args: []string{"-suite", "webapp", "-coverage"},
			check: func(r *agentreplv1.RunTestsRequest) bool {
				return r.GetRun().GetCoverage() && r.GetRun().GetSelections()[0].GetSuite().GetName() == "webapp"
			}},
		{name: "a record of every suite", args: []string{"-every-suite", "-record"},
			check: func(r *agentreplv1.RunTestsRequest) bool {
				return r.GetRun().GetRecord() && r.GetRun().GetSelections()[0].GetEverySuite() != nil
			}},
		{name: "a remeasuring run", args: []string{"-go", "pkg=TestA", "-remeasure"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return r.GetRun().GetRemeasure() }},
		{name: "a debug-info run", args: []string{"-go", "pkg=TestA", "-debug-info"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return r.GetRun().GetDebugInfo() }},
		{name: "a run without -debug-info drops debug info", args: []string{"-go", "pkg=TestA"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return !r.GetRun().GetDebugInfo() }},
		{name: "a profiling run", args: []string{"-go", "pkg=TestA", "-profile"},
			check: func(r *agentreplv1.RunTestsRequest) bool {
				return r.GetRun().GetProfile() && r.GetRequester().GetWorkspace() != nil
			}},
		{name: "a run that does not profile", args: []string{"-go", "pkg=TestA"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return !r.GetRun().GetProfile() }},
		{name: "the user's fresh run reusing nothing", args: []string{"-suite", "webapp", "-no-reuse", "-as-user"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return r.GetRun().GetNoReuse() && !r.GetUngoverned() }},
		{name: "the user's ungoverned run", args: []string{"-suite", "webapp", "-ungoverned", "-as-user"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return r.GetUngoverned() && !r.GetRun().GetNoReuse() }},
		{name: "a repeat stopping at the first failure", args: []string{"-go", "pkg=TestA", "-runs", "9", "-stop-at-first-failure"},
			check: func(r *agentreplv1.RunTestsRequest) bool { return r.GetRuns() == 9 && r.GetStopAtFirstFailure() }},
		{name: "the user's run under load", args: []string{"-go", "pkg", "-cpu-load", "8", "-as-user"},
			check: func(r *agentreplv1.RunTestsRequest) bool {
				return r.GetCpuLoad().GetLoops() == 8 && r.GetRequester().GetUser() != nil
			}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

			// Act
			code, _, errOut := runTestCLI(t, daemon, append([]string{"run"}, tc.args...)...)

			// Assert
			if code != exitSuccess || !tc.check(daemon.got) {
				t.Fatalf("exit %d, request %v, stderr %q", code, daemon.got, errOut)
			}
		})
	}
}

func TestTestRunRefusesAMeasuringOptionTheUserDidNotAskFor(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "a fresh run", args: []string{"run", "-suite", "webapp", "-no-reuse"}},
		{name: "an ungoverned run", args: []string{"run", "-suite", "webapp", "-ungoverned"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			daemon := &testRunsDaemon{}

			// Act
			code, _, errOut := runTestCLI(t, daemon, tt.args...)

			// Assert
			if code != exitFailure || daemon.got != nil || !strings.Contains(errOut, "-no-reuse and -ungoverned are the user's alone") {
				t.Fatalf("exit %d, request %v, stderr %q; want the refusal and nothing sent", code, daemon.got, errOut)
			}
		})
	}
}

func TestTestRunRefusesLoadTheUserDidNotAskFor(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-go", "pkg", "-cpu-load", "8")

	// Assert
	if code != exitFailure || daemon.got != nil || !strings.Contains(errOut, "-cpu-load is the user's alone") {
		t.Fatalf("exit %d, request %v, stderr %q; want the refusal and nothing sent", code, daemon.got, errOut)
	}
}

func TestTestRunNamesAHandCutWorktreeAndResolvesItsSelectionThere(t *testing.T) {
	// Arrange: the caller stands in the hand-cut worktree, outside its own.
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-worktree", "/wt/caller", "-go", "pkg=TestA")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, errOut)
	}
	if got := daemon.got.GetWorktree().GetDir(); got != "/wt/caller" {
		t.Fatalf("worktree = %q, want the directory -worktree named", got)
	}
	if got := daemon.got.GetRun().GetSelections()[0].GetGoPackage().GetPackageDir(); got != "src/pkg" {
		t.Fatalf("package dir = %q, want src/pkg: relative to the named worktree", got)
	}
}

func TestTestRunSendsABareERTFileNameAsWrittenFromOutsideTheNamedWorktree(t *testing.T) {
	// Arrange: the caller stands in /wt/caller/src, which is not in /wt/cut.
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-worktree", "/wt/cut", "-ert", "test-x.el=a-test")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, errOut)
	}
	if got := daemon.got.GetRun().GetSelections()[0].GetErtFile().GetFile(); got != "test-x.el" {
		t.Fatalf("ERT file = %q, want the bare name the runner resolves in the ERT suite's directory", got)
	}
}

func TestTestRunSaysWhatAnAbortedRunWasAskedToRunAndWhy(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Aborted{Aborted: &testrunv1.TestRunAborted{
		Selection: "ERT file test-x.el=a-test", Detail: "reuse: read lisp/test-x.el: no such file"}}})}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-ert", "test-x.el=a-test")

	// Assert
	want := "the run of ERT file test-x.el=a-test stopped before it planned: reuse: read lisp/test-x.el: no such file"
	if code != exitFailure || !strings.Contains(errOut, want) || strings.Contains(errOut, "did not report how it ended") {
		t.Fatalf("exit %d, stderr %q; want exit %d saying %q", code, errOut, exitFailure, want)
	}
}

func TestTestRunSaysWhyARunWhoseUnitsPassedFailed(t *testing.T) {
	// Arrange
	failure := "placement: 1 file(s) are read by no suite and listed nowhere (wifi-helper/main.go); place each in testrun/roster"
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: &testrunv1.TestRunEnded{
		Outcome: &testrunv1.TestRunEnded_Failed{Failed: &testrunv1.TestRunEndedFailed{PassedUnits: 3, RunFailures: []string{failure}}}}}})}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-every-suite")

	// Assert
	if code != exitTestsFailed || !strings.Contains(errOut, "the run failed: "+failure) {
		t.Fatalf("exit %d, stderr %q; want exit %d naming the run's failure", code, errOut, exitTestsFailed)
	}
}

func TestTestRunSaysWhereAProfilingRunsProfilesAre(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: &testrunv1.TestRunEnded{
		ProfileDir: "/logs/run-1.profiles", Outcome: &testrunv1.TestRunEnded_Passed{Passed: &testrunv1.TestRunEndedPassed{PassedUnits: 1}}}}})}}

	// Act
	code, out, errOut := runTestCLI(t, daemon, "run", "-go", "pkg=TestA", "-profile")

	// Assert
	if code != exitSuccess || !strings.Contains(errOut, "the run's profiles are in /logs/run-1.profiles") || !strings.Contains(out, `"profileDir":"/logs/run-1.profiles"`) {
		t.Fatalf("exit %d, stdout %q, stderr %q; want the profiles directory in the frame and said", code, out, errOut)
	}
}

func TestTestRunWithoutAWorktreeNamesNone(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

	// Act
	runTestCLI(t, daemon, "run", "-go", "pkg=TestA")

	// Assert
	if daemon.got.GetWorktree() != nil {
		t.Fatalf("worktree = %v, want none on a run in the workspace's own worktree", daemon.got.GetWorktree())
	}
}

func TestTestRunRefusesASelectionOutsideTheNamedWorktree(t *testing.T) {
	// Act: the caller stands in /wt/caller/src, which is not in /wt/cut.
	code, _, errOut := runTestCLI(t, &testRunsDaemon{}, "run", "-worktree", "/wt/cut", "-go", "pkg=TestA")

	// Assert
	if code != exitFailure || !strings.Contains(errOut, "outside the workspace's worktree") {
		t.Fatalf("exit %d, stderr %q; want the selection refused as outside the worktree", code, errOut)
	}
}

func TestSayRunRefused(t *testing.T) {
	cases := []struct {
		name    string
		refusal *agentreplv1.RunTestsError
		want    string
	}{
		{name: "an unknown workspace", refusal: &agentreplv1.RunTestsError{Cause: &agentreplv1.RunTestsError_UnknownWorkspace{UnknownWorkspace: &agentreplv1.RunTestsUnknownWorkspace{}}},
			want: sayNoWorkspace("ws-1")},
		{name: "a workspace handed to a successor", refusal: handedOverFrame("127.0.0.1:9").GetError(),
			want: sayHandedOver("ws-1", "127.0.0.1:9", "run the tests again once the restart finishes")},
		{name: "a refusal its frame already says", refusal: &agentreplv1.RunTestsError{Cause: &agentreplv1.RunTestsError_NoSelection{NoSelection: &agentreplv1.RunTestsNoSelection{}}}},
		{name: "a frame that is no refusal", refusal: nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := sayRunRefused("ws-1", tc.refusal)

			// Assert
			if got != tc.want {
				t.Fatalf("sayRunRefused = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestTestRunSaysAnUnknownWorkspaceRefusal(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{{Frame: &agentreplv1.RunTestsResponse_Error{Error: &agentreplv1.RunTestsError{
		Cause: &agentreplv1.RunTestsError_UnknownWorkspace{UnknownWorkspace: &agentreplv1.RunTestsUnknownWorkspace{}}}}}}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-go", "pkg=TestA")

	// Assert
	if want := sayNoWorkspace(daemon.got.GetWorkspace().GetId()); code != exitRefused || !strings.Contains(errOut, want) {
		t.Fatalf("exit %d, stderr %q; want exit %d saying %q", code, errOut, exitRefused, want)
	}
}

// THE COMMAND LINE AND THE RECORD READ ONE SHAPE: a selection the command
// line builds is spelled back by testcases.Flags as the flags that build it
// again, so a recorded case and the brief's commands select what the agent
// would have typed.
func TestTheCommandLineReadsBackTheFlagsTestcasesSpells(t *testing.T) {
	tests := []struct {
		name string
		sel  testSelections
	}{
		{name: "named Go tests and a subtest path", sel: testSelections{goSel: []string{"/wt/daemon/internal/merge=TestA,TestB/a_case"}}},
		{name: "a Go subtest name holding a comma", sel: testSelections{goSel: []string{`/wt/daemon/internal/merge=TestA/a\,b`}}},
		{name: "a whole Go package", sel: testSelections{goSel: []string{"/wt/daemon/internal/merge"}}},
		{name: "one vitest name", sel: testSelections{vitest: []string{"/wt/webapp/a.test.ts=a suite a test"}}},
		{name: "named ERT tests by path", sel: testSelections{ert: []string{"/wt/lisp/test-x.el=a-test,b-test"}}},
		{name: "a bare ERT file", sel: testSelections{ert: []string{"test-x.el"}}},
		{name: "harness groups", sel: testSelections{harness: []string{"/wt/bin/t.sh=g1,g2"}}},
		{name: "a suite", sel: testSelections{suites: []string{"daemon"}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			built, err := buildSelections("/wt", "/wt", tt.sel)
			if err != nil {
				t.Fatal(err)
			}

			// Act
			var again testSelections
			for _, flag := range testcases.Flags("/wt", built.GetSelections()[0]) {
				kind, value, _ := strings.Cut(flag, " ")
				value = strings.Trim(value, "'")
				switch kind {
				case "-go":
					again.goSel = append(again.goSel, value)
				case "-vitest":
					again.vitest = append(again.vitest, value)
				case "-ert":
					again.ert = append(again.ert, value)
				case "-harness":
					again.harness = append(again.harness, value)
				case "-suite":
					again.suites = append(again.suites, value)
				}
			}
			rebuilt, err := buildSelections("/wt", "/wt", again)

			// Assert
			if err != nil || !proto.Equal(rebuilt, built) {
				t.Fatalf("rebuilt %v (%v), want %v", rebuilt, err, built)
			}
		})
	}
}

func TestTestRunRerunAsksForTheRecordAndNamesNoSelection(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{endedFrame(true)}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-rerun", "-remeasure")

	// Assert
	if code != exitSuccess || daemon.got.GetRerun() == nil || len(daemon.got.GetRun().GetSelections()) != 0 || !daemon.got.GetRun().GetRemeasure() {
		t.Fatalf("exit %d, request %v, stderr %q; want a rerun with its options and no selection", code, daemon.got, errOut)
	}
}

func TestTestRunRefusesARerunBesideASelection(t *testing.T) {
	// Arrange
	daemon := &testRunsDaemon{}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-rerun", "-go", "pkg")

	// Assert
	if code != exitFailure || daemon.got != nil || !strings.Contains(errOut, "-rerun runs the workspace's recorded cases") {
		t.Fatalf("exit %d, request %v, stderr %q; want the usage refusal and no call", code, daemon.got, errOut)
	}
}

func TestTestRunSaysWhatARerunDropped(t *testing.T) {
	// Arrange
	gone := testcases.GoPackage("src/pkg", []string{"TestRenamed"})
	daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{
		eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Dropped{Dropped: &testrunv1.TestRunDropped{Cases: []*testrunv1.TestRunDroppedCase{
			{Selection: gone, Detail: "Go package src/pkg: it no longer defines TestRenamed"}}}}}),
		endedFrame(true),
	}}

	// Act
	code, _, errOut := runTestCLI(t, daemon, "run", "-rerun")

	// Assert
	want := "the rerun dropped -go 'src/pkg=TestRenamed', and forgets it: Go package src/pkg: it no longer defines TestRenamed"
	if code != exitSuccess || !strings.Contains(errOut, want) {
		t.Fatalf("exit %d, stderr %q; want the passing run saying %q", code, errOut, want)
	}
}

func TestTestRunSaysARerunThatRanNothing(t *testing.T) {
	tests := []struct {
		name  string
		frame *agentreplv1.RunTestsResponse
		want  string
	}{
		{name: "the record names no case", frame: &agentreplv1.RunTestsResponse{Frame: &agentreplv1.RunTestsResponse_Error{Error: &agentreplv1.RunTestsError{
			Cause: &agentreplv1.RunTestsError_NothingToRerun{NothingToRerun: &agentreplv1.RunTestsNothingToRerun{}}}}}, want: "the workspace's record names no case"},
		{name: "the tree holds none of the record", frame: eventFrame(&testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Refused{Refused: &testrunv1.TestRunRefused{
			Detail: "the tree holds none of the rerun's 2 cases any more", NothingLeft: &testrunv1.TestRunRefusedNothingLeft{}}}}), want: "the tree holds none of the workspace's recorded cases any more"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			daemon := &testRunsDaemon{frames: []*agentreplv1.RunTestsResponse{tt.frame}}

			// Act
			code, _, errOut := runTestCLI(t, daemon, "run", "-rerun")

			// Assert
			if code != exitRefused || !strings.Contains(errOut, tt.want) {
				t.Fatalf("exit %d, stderr %q; want exit %d saying %q", code, errOut, exitRefused, tt.want)
			}
		})
	}
}
