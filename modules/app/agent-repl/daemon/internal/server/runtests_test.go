package server

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"syscall"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/encoding/protodelim"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"
	testrunv1 "agentrepl/proto/testrun/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/merge"
	"agent-repld/internal/rollout"
	"agent-repld/internal/scriptrunner"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// fakeTests is the test script: it writes its scripted events to the events
// pipe it is handed, prints its lines, and answers its exit.
type fakeTests struct {
	mu       sync.Mutex
	argv     []string
	dir      string
	calls    int
	selected *testrunv1.TestRunRequest
	// request is the last --redundancy request handed over.
	request *testrunv1.RedundancyRequest
	events  []*testrunv1.TestRunEvent
	// runEvents, when set, are each call's events in turn, in place of events.
	runEvents [][]*testrunv1.TestRunEvent
	garbage   bool
	lines     []string
	exit      int
	err       error
	// running, when set, is closed once the run wrote its events; the run
	// then lasts until its context ends, as a script the daemon stops does.
	running chan struct{}
	// escaped, when set, receives a duplicate of the events pipe's write end
	// before the run writes, held as a process outside the script's group
	// holds it: open past the script's end until the test closes it.
	escaped chan *os.File
}

func (f *fakeTests) RunLinesWith(ctx context.Context, dir string, argv []string, opts scriptrunner.Options, onLine func(string)) (scriptrunner.Run, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.argv, f.dir = argv, dir
	f.calls++
	events := f.events
	if f.runEvents != nil {
		events = f.runEvents[f.calls-1]
	}
	for i, a := range argv {
		if a == "--selection" {
			data, err := os.ReadFile(argv[i+1])
			if err != nil {
				return scriptrunner.Run{}, err
			}
			f.selected = &testrunv1.TestRunRequest{}
			if err := proto.Unmarshal(data, f.selected); err != nil {
				return scriptrunner.Run{}, err
			}
		}
		if a == "--redundancy" {
			data, err := os.ReadFile(argv[i+1])
			if err != nil {
				return scriptrunner.Run{}, err
			}
			f.request = &testrunv1.RedundancyRequest{}
			if err := proto.Unmarshal(data, f.request); err != nil {
				return scriptrunner.Run{}, err
			}
		}
	}
	if f.err != nil {
		return scriptrunner.Run{}, f.err
	}
	if len(opts.ExtraFiles) == 0 {
		for _, l := range f.lines {
			onLine(l)
		}
		return scriptrunner.Run{ExitCode: f.exit}, nil
	}
	pipe := opts.ExtraFiles[0]
	if f.escaped != nil {
		fd, err := syscall.Dup(int(pipe.Fd()))
		if err != nil {
			return scriptrunner.Run{}, err
		}
		f.escaped <- os.NewFile(uintptr(fd), "escaped-events")
	}
	for _, ev := range events {
		if _, err := protodelim.MarshalTo(pipe, ev); err != nil {
			return scriptrunner.Run{}, err
		}
	}
	if f.running != nil {
		close(f.running)
		<-ctx.Done()
		return scriptrunner.Run{}, fmt.Errorf("scriptrunner: run %s: %w", argv[0], ctx.Err())
	}
	if f.garbage {
		if _, err := pipe.Write([]byte{0xff, 0xff, 0xff, 0xff, 0x0f, 1, 2}); err != nil {
			return scriptrunner.Run{}, err
		}
	}
	for _, l := range f.lines {
		onLine(l)
	}
	return scriptrunner.Run{ExitCode: f.exit}, nil
}

// testsWorkspace registers a workspace whose worktree holds a deploy config
// naming DEPLOY's text, and answers its ref.
func testsWorkspace(t *testing.T, h *harness, deploy string) *workspacev1.WorkspaceRef {
	t.Helper()
	dir := t.TempDir()
	if deploy != "" {
		if err := os.MkdirAll(filepath.Join(dir, ".agent-repl"), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(lifecycleconfig.Path(dir), []byte(deploy), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	id := ids.WorkspaceID("ws-tests")
	h.DB.workspaces[id] = wsm.Workspace{ID: id, Dir: dir, Name: "tests"}
	return &workspacev1.WorkspaceRef{Id: string(id), Dir: dir}
}

const testsDeploy = `pre_deploy:
  local_merge:
    tests:
      agent_repl_suites:
        script_path: bin/test-all.sh
deploy:
  user_or_workspace:
    hook:
      script:
        path: bin/deploy.sh
        timeout_seconds: 60
    runs_for:
      main: {}
`

// agent is a workspace's agent asking.
func agent() *agentreplv1.WorkspaceRequester {
	return &agentreplv1.WorkspaceRequester{Asker: &agentreplv1.WorkspaceRequester_Workspace{Workspace: &agentreplv1.WorkspaceRequesterWorkspace{
		Workspace: &workspacev1.WorkspaceRef{Id: "ws-asker"}}}}
}

func oneHarness() *testrunv1.TestRunRequest {
	return &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_Harness{Harness: &testrunv1.TestSelectionHarness{
		Script: "bin/test-x.sh", Groups: &testrunv1.TestSelectionHarness_All{All: &testrunv1.TestSelectionHarnessAllGroups{}}}}}}}
}

func endedPassed() *testrunv1.TestRunEvent {
	return &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: &testrunv1.TestRunEnded{Outcome: &testrunv1.TestRunEnded_Passed{Passed: &testrunv1.TestRunEndedPassed{PassedUnits: 1}}}}}
}

// runTests calls RunTests and answers every frame it streamed.
func runTests(t *testing.T, h *harness, req *agentreplv1.RunTestsRequest) []*agentreplv1.RunTestsResponse {
	t.Helper()
	stream, err := h.Client.RunTests(context.Background(), connect.NewRequest(req))
	if err != nil {
		t.Fatal(err)
	}
	defer stream.Close()
	var frames []*agentreplv1.RunTestsResponse
	for stream.Receive() {
		frames = append(frames, stream.Msg())
	}
	if err := stream.Err(); err != nil {
		t.Fatalf("stream: %v", err)
	}
	return frames
}

func TestRunTestsRelaysEveryEventTheRunWrites(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ref := testsWorkspace(t, h, testsDeploy)
	planned := &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Planned{Planned: &testrunv1.TestRunPlanned{Log: &testrunv1.TestRunLog{Path: "/tmp/run.log"}}}}
	unit := &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_UnitEnded{UnitEnded: &testrunv1.TestRunUnitEnded{UnitId: "u", Verdict: &testrunv1.TestRunUnitEnded_Passed{Passed: &testrunv1.TestRunUnitPassed{}}}}}
	h.Tests.events = []*testrunv1.TestRunEvent{planned, unit, endedPassed()}

	// Act
	frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()})

	// Assert
	if len(frames) != 3 || !proto.Equal(frames[0].GetEvent(), planned) || !proto.Equal(frames[1].GetEvent(), unit) || frames[2].GetEvent().GetEnded().GetPassed() == nil {
		t.Fatalf("frames = %v, want the run's three events in order", frames)
	}
	if h.Tests.dir != ref.GetDir() || !proto.Equal(h.Tests.selected, oneHarness()) {
		t.Fatalf("the runner ran in %s with %v, want the worktree and the request's selection", h.Tests.dir, h.Tests.selected)
	}
	argv := strings.Join(h.Tests.argv, " ")
	if !strings.Contains(argv, filepath.Join(ref.GetDir(), "bin/test-all.sh")) || !strings.Contains(argv, "--events-fd 3") {
		t.Fatalf("argv = %s, want the worktree's configured script with the events fd", argv)
	}
}

func TestRunTestsHandsEachRunsUnitVerdictsToTheQueuesRaceDetection(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ref := testsWorkspace(t, h, testsDeploy)
	digest := "d1"
	unit := &testrunv1.TestRunUnitEnded{UnitId: "daemon:x#00", Suite: "daemon", InputsDigest: &digest, Verdict: &testrunv1.TestRunUnitEnded_Passed{Passed: &testrunv1.TestRunUnitPassed{}}}
	h.Tests.events = []*testrunv1.TestRunEvent{{Event: &testrunv1.TestRunEvent_UnitEnded{UnitEnded: unit}}, endedPassed()}

	// Act
	runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()})

	// Assert
	runs := h.Merge.observedRuns
	if len(runs) != 1 || runs[0].dir != ref.GetDir() || string(runs[0].ws) != ref.GetId() || len(runs[0].units) != 1 || !proto.Equal(runs[0].units[0], unit) {
		t.Fatalf("observed runs = %+v, want the run's one unit verdict from its worktree and workspace", runs)
	}
}

func TestRunTestsReadsARunsPassesForRacesUnderTheDaemonsLifetime(t *testing.T) {
	tests := []struct {
		name string
		// end ends the run: the caller leaving, or the daemon exiting.
		end       func(h *harness, leave context.CancelFunc)
		wantEnded bool
	}{
		{name: "a caller that left still has its passes read", end: func(_ *harness, leave context.CancelFunc) { leave() }},
		{name: "the daemon's exit ends the read", wantEnded: true, end: func(h *harness, _ context.CancelFunc) {
			if err := h.Server.(*server).Close(); err != nil {
				t.Fatal(err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a run that passed a unit, then lasts until its context
			// ends.
			h := newHarness(t)
			ref := testsWorkspace(t, h, testsDeploy)
			digest := "d1"
			unit := &testrunv1.TestRunUnitEnded{UnitId: "daemon:x#00", Suite: "daemon", InputsDigest: &digest, Verdict: &testrunv1.TestRunUnitEnded_Passed{Passed: &testrunv1.TestRunUnitPassed{}}}
			h.Tests.events = []*testrunv1.TestRunEvent{{Event: &testrunv1.TestRunEvent_UnitEnded{UnitEnded: unit}}}
			h.Tests.running = make(chan struct{})
			h.Merge.observing = make(chan fakeObservedRun, 1)
			ctx, leave := context.WithCancel(context.Background())
			defer leave()
			stream, err := h.Client.RunTests(ctx, connect.NewRequest(&agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()}))
			if err != nil {
				t.Fatal(err)
			}
			defer stream.Close()
			if !stream.Receive() || stream.Msg().GetEvent().GetUnitEnded() == nil {
				t.Fatalf("first frame = %v (%v), want the run's passed unit", stream.Msg(), stream.Err())
			}

			// Act
			tt.end(h, leave)

			// Assert. Bound: the same 2s the caller's departure record is
			// awaited under (TestRunTestsWhoseCallerLeftIsStoppedWithoutAnError);
			// the fake run ends the instant its context does.
			select {
			case run := <-h.Merge.observing:
				if len(run.units) != 1 || !proto.Equal(run.units[0], unit) {
					t.Fatalf("observed %+v, want the run's passed unit", run)
				}
				if (run.ended != nil) != tt.wantEnded {
					t.Fatalf("the observation's context ended with %v, want ended: %v", run.ended, tt.wantEnded)
				}
			case <-time.After(2 * time.Second):
				t.Fatal("the run's passes were not read for races within 2s")
			}
		})
	}
}

func TestRunTestsRefuses(t *testing.T) {
	cases := []struct {
		name  string
		req   func(h *harness) *agentreplv1.RunTestsRequest
		check func(*agentreplv1.RunTestsError) bool
	}{
		{name: "a request naming no test", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: &testrunv1.TestRunRequest{}, Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool { return e.GetNoSelection() != nil }},
		{name: "a request naming no requester", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: oneHarness()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return strings.Contains(e.GetInvalid().GetDetail(), "names no requester")
		}},
		{name: "a recording run repeated", req: func(h *harness) *agentreplv1.RunTestsRequest {
			run := oneHarness()
			run.Record = true
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: run, Runs: 2, Requester: userRequester()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return strings.Contains(e.GetInvalid().GetDetail(), "a recording run runs once")
		}},
		{name: "CPU load of no loop", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: oneHarness(), CpuLoad: &agentreplv1.RunTestsCpuLoad{}, Requester: userRequester()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return strings.Contains(e.GetInvalid().GetDetail(), "names no busy loop")
		}},
		{name: "CPU load a workspace asks for", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: oneHarness(), CpuLoad: &agentreplv1.RunTestsCpuLoad{Loops: 4}, Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool { return e.GetCpuLoadRefused() != nil }},
		{name: "a fresh run a workspace asks for", req: func(h *harness) *agentreplv1.RunTestsRequest {
			run := oneHarness()
			run.NoReuse = true
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: run, Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return slices.Equal(e.GetUserOnlyRefused().GetOptions(), []string{"-no-reuse"})
		}},
		{name: "an ungoverned run a workspace asks for", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: oneHarness(), Ungoverned: true, Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return slices.Equal(e.GetUserOnlyRefused().GetOptions(), []string{"-ungoverned"})
		}},
		{name: "a fresh ungoverned run a workspace asks for", req: func(h *harness) *agentreplv1.RunTestsRequest {
			run := oneHarness()
			run.NoReuse = true
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, testsDeploy), Run: run, Ungoverned: true, Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return slices.Equal(e.GetUserOnlyRefused().GetOptions(), []string{"-no-reuse", "-ungoverned"})
		}},
		{name: "a workspace the daemon does not serve", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: &workspacev1.WorkspaceRef{Id: "ws-nope", Dir: "/nowhere"}, Run: oneHarness(), Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool { return e.GetUnknownWorkspace() != nil }},
		{name: "a worktree with no deploy config", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, ""), Run: oneHarness(), Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return e.GetRunnerFailed().GetExitCode() == -1 && strings.Contains(e.GetRunnerFailed().GetDetail(), "deploy config")
		}},
		{name: "a deploy config naming no test script", req: func(h *harness) *agentreplv1.RunTestsRequest {
			return &agentreplv1.RunTestsRequest{Workspace: testsWorkspace(t, h, "pre_deploy: {}\ndeploy:\n  user_or_workspace:\n    hook:\n      script:\n        path: bin/deploy.sh\n        timeout_seconds: 60\n    runs_for:\n      main: {}\n"), Run: oneHarness(), Requester: agent()}
		}, check: func(e *agentreplv1.RunTestsError) bool {
			return strings.Contains(e.GetRunnerFailed().GetDetail(), "names no agent_repl_suites test script")
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			req := tc.req(h)

			// Act
			frames := runTests(t, h, req)

			// Assert
			if len(frames) != 1 || !tc.check(frames[0].GetError()) || frames[0].GetRun() != 1 {
				t.Fatalf("frames = %v, want the one refusal, framed as run 1", frames)
			}
			if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Operation: opRunTests}); !found {
				t.Fatalf("records = %+v, want the refusal recorded", log.Records())
			}
			if h.Tests.argv != nil {
				t.Fatalf("the runner ran %v for a refused request", h.Tests.argv)
			}
		})
	}
}

// THE RELAYED END AGREES WITH THE SCRIPT'S EXIT: a script that exits non-zero
// after its runner ended passed (its git-state net, its timing record) is
// relayed as ended failed, naming the exit and the script's last output.
func TestRunTestsRelaysAnEndThatAgreesWithTheScriptsExit(t *testing.T) {
	endedFailed := &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: &testrunv1.TestRunEnded{
		Outcome: &testrunv1.TestRunEnded_Failed{Failed: &testrunv1.TestRunEndedFailed{FailedUnits: 1}}}}}
	cases := []struct {
		name        string
		ended       *testrunv1.TestRunEvent
		exit        int
		want        *testrunv1.TestRunEnded
		wantFailure string
		wantError   bool
	}{
		{name: "a passed end with a clean exit is relayed passed", ended: endedPassed(), want: endedPassed().GetEnded()},
		{
			name: "a passed end the script then fails is relayed failed", ended: endedPassed(), exit: 1,
			wantFailure: "the run's script exited 1 after its runner said every unit passed; its last output:\nDRIFT DETECTED", wantError: true,
		},
		{name: "a failed end is relayed as the runner said it", ended: endedFailed, exit: 1, want: endedFailed.GetEnded()},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			log := dlog.NewTestLogger()
			h.Surfaces.workspace, h.Surfaces.global = log, log
			ref := testsWorkspace(t, h, testsDeploy)
			h.Tests.events = []*testrunv1.TestRunEvent{tc.ended}
			h.Tests.exit, h.Tests.lines = tc.exit, []string{"DRIFT DETECTED"}

			// Act
			frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()})

			// Assert
			if len(frames) != 1 || frames[0].GetEvent().GetEnded() == nil {
				t.Fatalf("frames = %v, want the run's one end", frames)
			}
			got := frames[0].GetEvent().GetEnded()
			if tc.want != nil && !proto.Equal(got, tc.want) {
				t.Fatalf("ended = %v, want %v", got, tc.want)
			}
			if tc.wantFailure != "" {
				f := got.GetFailed()
				if f.GetPassedUnits() != 1 || !slices.Equal(f.GetRunFailures(), []string{tc.wantFailure}) {
					t.Fatalf("ended = %v, want failed with its passed unit and the run failure %q", got, tc.wantFailure)
				}
			}
			if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opRunTests}); found != tc.wantError {
				t.Fatalf("error record found = %v, want %v: %+v", found, tc.wantError, log.Records())
			}
		})
	}
}

// THE DAEMON'S EXIT STOPS A RUNNING TEST RUN AND HANDS IT ON: the surface's
// Close (the exit's end of every stream) stops the run, and the stream ends
// with transferring_away naming the successor, or runner_failed when none
// serves, never a connection cut at the exit's deadline (2026-11-14: a
// deploy cut two agents' full runs, "RunTests=2").
func TestRunTestsStoppedByTheDaemonsExitHandsTheRunOn(t *testing.T) {
	cases := []struct {
		name      string
		successor string
		check     func(*agentreplv1.RunTestsError) bool
	}{
		{name: "a handover names its successor", successor: "127.0.0.1:9999", check: func(e *agentreplv1.RunTestsError) bool {
			return e.GetTransferringAway().GetAddress() == "127.0.0.1:9999"
		}},
		{name: "a stop with no successor says the run must be run again", check: func(e *agentreplv1.RunTestsError) bool {
			return strings.Contains(e.GetRunnerFailed().GetDetail(), "the daemon stopped before the run ended")
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) {
				deps.Log = &fakeSurfaces{global: log, workspace: log}
				deps.SuccessorAddress = func() string { return tc.successor }
			})
			ref := testsWorkspace(t, h, testsDeploy)
			planned := &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Planned{Planned: &testrunv1.TestRunPlanned{}}}
			h.Tests.events = []*testrunv1.TestRunEvent{planned}
			h.Tests.running = make(chan struct{})
			stream, err := h.Client.RunTests(context.Background(), connect.NewRequest(&agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()}))
			if err != nil {
				t.Fatal(err)
			}
			defer stream.Close()
			if !stream.Receive() || stream.Msg().GetEvent().GetPlanned() == nil {
				t.Fatalf("first frame = %v (%v), want the run's plan", stream.Msg(), stream.Err())
			}

			// Act
			if err := h.Server.(*server).Close(); err != nil {
				t.Fatal(err)
			}

			// Assert
			var frames []*agentreplv1.RunTestsResponse
			for stream.Receive() {
				frames = append(frames, stream.Msg())
			}
			if err := stream.Err(); err != nil {
				t.Fatalf("stream: %v, want an ended stream", err)
			}
			if len(frames) != 1 || !tc.check(frames[0].GetError()) {
				t.Fatalf("frames after the exit = %v, want the one answer handing the run on", frames)
			}
			if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError}); found {
				t.Fatalf("records = %+v, want no error: the exit stopped the run on purpose", log.Records())
			}
		})
	}
}

func TestRunTestsStoppedByTheDaemonsExitEndsWhileAnotherProcessHoldsItsEvents(t *testing.T) {
	// Arrange: the run's events pipe is also held by a process outside the
	// script's group (testrun's runner, its own session), which outlives the
	// script the exit stops.
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) {
		deps.Log = &fakeSurfaces{global: log, workspace: log}
		deps.SuccessorAddress = func() string { return "127.0.0.1:9999" }
	})
	ref := testsWorkspace(t, h, testsDeploy)
	planned := &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Planned{Planned: &testrunv1.TestRunPlanned{}}}
	h.Tests.events = []*testrunv1.TestRunEvent{planned}
	h.Tests.running = make(chan struct{})
	h.Tests.escaped = make(chan *os.File, 1)
	stream, err := h.Client.RunTests(context.Background(), connect.NewRequest(&agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()}))
	if err != nil {
		t.Fatal(err)
	}
	defer stream.Close()
	held := <-h.Tests.escaped
	defer held.Close()
	if !stream.Receive() || stream.Msg().GetEvent().GetPlanned() == nil {
		t.Fatalf("first frame = %v (%v), want the run's plan", stream.Msg(), stream.Err())
	}

	// Act: the exit stops the run while the other holder keeps the pipe open.
	if err := h.Server.(*server).Close(); err != nil {
		t.Fatal(err)
	}

	// Assert: the stream ends with the run handed on, the pipe still held.
	var frames []*agentreplv1.RunTestsResponse
	for stream.Receive() {
		frames = append(frames, stream.Msg())
	}
	if err := stream.Err(); err != nil {
		t.Fatalf("stream: %v, want an ended stream", err)
	}
	if len(frames) != 1 || frames[0].GetError().GetTransferringAway().GetAddress() != "127.0.0.1:9999" {
		t.Fatalf("frames after the exit = %v, want the one answer handing the run on", frames)
	}
}

func TestRunTestsAnswersARunThatNeverSaidHowItEnded(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(f *fakeTests)
		want    string
		exit    int32
	}{
		{name: "the runner died before its end", arrange: func(f *fakeTests) { f.exit, f.lines = 2, []string{"panic: boom"} }, want: "panic: boom", exit: 2},
		{name: "the script could not run", arrange: func(f *fakeTests) { f.err = errors.New("exec: no such file") }, want: "exec: no such file", exit: -1},
		{name: "the events were not readable", arrange: func(f *fakeTests) { f.garbage = true }, want: "without reporting how its run ended", exit: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			log := dlog.NewTestLogger()
			h.Surfaces.workspace, h.Surfaces.global = log, log
			ref := testsWorkspace(t, h, testsDeploy)
			tc.arrange(h.Tests)

			// Act
			frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()})

			// Assert
			failed := frames[len(frames)-1].GetError().GetRunnerFailed()
			if failed == nil || failed.GetExitCode() != tc.exit || !strings.Contains(failed.GetDetail(), tc.want) {
				t.Fatalf("frames = %v, want runner_failed exiting %d naming %q", frames, tc.exit, tc.want)
			}
			if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opRunTests}); !found {
				t.Fatalf("records = %+v, want the failure recorded at error", log.Records())
			}
		})
	}
}

func TestNewRefusesAMissingTestRunner(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.withoutDep(func(d *Deps) { d.Tests = nil })

	// Act
	_, err := New(deps)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "a test runner") {
		t.Fatalf("New = %v, want the refusal naming the test runner", err)
	}
}

func endedFailed() *testrunv1.TestRunEvent {
	return &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Ended{Ended: &testrunv1.TestRunEnded{Outcome: &testrunv1.TestRunEnded_Failed{Failed: &testrunv1.TestRunEndedFailed{FailedUnits: 1}}}}}
}

func abortedEvent() *testrunv1.TestRunEvent {
	return &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Aborted{Aborted: &testrunv1.TestRunAborted{
		Selection: "ERT file test-x.el=a-test", Detail: "reuse: read lisp/test-x.el: no such file"}}}
}

func TestRunTestsRelaysARunThatStoppedBeforeItPlanned(t *testing.T) {
	// Arrange
	h := newHarness(t)
	log := dlog.NewTestLogger()
	h.Surfaces.workspace, h.Surfaces.global = log, log
	ref := testsWorkspace(t, h, testsDeploy)
	h.Tests.runEvents = [][]*testrunv1.TestRunEvent{{abortedEvent()}}
	h.Tests.exit = 1

	// Act
	frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()})

	// Assert
	if len(frames) != 1 || frames[0].GetEvent().GetAborted() == nil {
		t.Fatalf("frames = %v, want the aborted event alone, and no runner_failed", frames)
	}
	rec, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opRunTests, Message: "a test run stopped before it planned"})
	if !found || rec.Context["selection"] != "ERT file test-x.el=a-test" || rec.Context["cause"] != "reuse: read lisp/test-x.el: no such file" {
		t.Fatalf("records = %+v, want the abort recorded at error with its selection and cause", log.Records())
	}
}

func refusedEvent() *testrunv1.TestRunEvent {
	return &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_Refused{Refused: &testrunv1.TestRunRefused{Detail: "no"}}}
}

// runsOf answers the run index of every frame.
func runsOf(frames []*agentreplv1.RunTestsResponse) []uint32 {
	var out []uint32
	for _, f := range frames {
		out = append(out, f.GetRun())
	}
	return out
}

func TestRunTestsRepeatsTheRun(t *testing.T) {
	cases := []struct {
		name      string
		runs      uint32
		stop      bool
		runEvents [][]*testrunv1.TestRunEvent
		wantCalls int
		wantRuns  []uint32
	}{
		{name: "every run passing runs them all, each framed", runs: 3, runEvents: [][]*testrunv1.TestRunEvent{{endedPassed()}, {endedPassed()}, {endedPassed()}}, wantCalls: 3, wantRuns: []uint32{1, 2, 3}},
		{name: "a failing run is repeated past", runs: 3, runEvents: [][]*testrunv1.TestRunEvent{{endedFailed()}, {endedPassed()}, {endedFailed()}}, wantCalls: 3, wantRuns: []uint32{1, 2, 3}},
		{name: "stop at the first failure", runs: 3, stop: true, runEvents: [][]*testrunv1.TestRunEvent{{endedPassed()}, {endedFailed()}, {endedPassed()}}, wantCalls: 2, wantRuns: []uint32{1, 2}},
		{name: "a refused run is never repeated", runs: 3, runEvents: [][]*testrunv1.TestRunEvent{{refusedEvent()}}, wantCalls: 1, wantRuns: []uint32{1}},
		{name: "an aborted run is never repeated", runs: 3, runEvents: [][]*testrunv1.TestRunEvent{{abortedEvent()}}, wantCalls: 1, wantRuns: []uint32{1}},
		{name: "zero runs runs once", runs: 0, runEvents: [][]*testrunv1.TestRunEvent{{endedPassed()}}, wantCalls: 1, wantRuns: []uint32{1}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			ref := testsWorkspace(t, h, testsDeploy)
			h.Tests.runEvents = tc.runEvents

			// Act
			frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Runs: tc.runs, StopAtFirstFailure: tc.stop, Requester: agent()})

			// Assert
			if h.Tests.calls != tc.wantCalls || !slices.Equal(runsOf(frames), tc.wantRuns) {
				t.Fatalf("ran %d times, frames framed %v; want %d runs framed %v", h.Tests.calls, runsOf(frames), tc.wantCalls, tc.wantRuns)
			}
		})
	}
}

func TestRunTestsStopsRepeatingARunThatNeverSaidHowItEnded(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ref := testsWorkspace(t, h, testsDeploy)
	h.Tests.runEvents = [][]*testrunv1.TestRunEvent{{endedPassed()}, nil, {endedPassed()}}
	h.Tests.exit = 2

	// Act
	frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Runs: 3, Requester: agent()})

	// Assert
	last := frames[len(frames)-1]
	if h.Tests.calls != 2 || last.GetError().GetRunnerFailed() == nil || last.GetRun() != 2 {
		t.Fatalf("ran %d times, frames %v; want the second run's runner_failed, framed as run 2, and no third run", h.Tests.calls, frames)
	}
}

func TestRunTestsHoldsTheUsersRunUnderCPULoad(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ref := testsWorkspace(t, h, testsDeploy)
	h.Tests.events = []*testrunv1.TestRunEvent{endedPassed()}

	// Act
	frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), CpuLoad: &agentreplv1.RunTestsCpuLoad{Loops: 4}, Requester: userRequester()})

	// Assert
	bin := filepath.Join(ref.GetDir(), "bin")
	want := "env AGENT_REPL_TEST_RUN_BY_DAEMON=1 AGENT_REPL_TEST_WORKSPACE=tests bash " + filepath.Join(bin, "with-cpu-load.sh") + " 4 bash " + filepath.Join(bin, "test-all.sh") + " --selection "
	if got := strings.Join(h.Tests.argv, " "); !strings.HasPrefix(got, want) || frames[len(frames)-1].GetEvent().GetEnded().GetPassed() == nil {
		t.Fatalf("argv = %s, frames %v; want the run wrapped in the load script: %s...", got, frames, want)
	}
}

func TestRunTestsArgv(t *testing.T) {
	command := []string{"env", "M=1", "bash", "/w/bin/test-all.sh"}
	cases := []struct {
		name  string
		loops uint32
		want  []string
	}{
		{name: "no load", want: []string{"env", "M=1", "bash", "/w/bin/test-all.sh", "--selection", "/s.pb", "--events-fd", "3"}},
		{name: "under load", loops: 2, want: []string{"env", "M=1", "bash", "/w/bin/with-cpu-load.sh", "2", "bash", "/w/bin/test-all.sh", "--selection", "/s.pb", "--events-fd", "3"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := runTestsArgv(command, tc.loops, "/s.pb")

			// Assert
			if !slices.Equal(got, tc.want) || !slices.Equal(command, []string{"env", "M=1", "bash", "/w/bin/test-all.sh"}) {
				t.Fatalf("runTestsArgv = %q (command now %q), want %q and the command untouched", got, command, tc.want)
			}
		})
	}
}

// EVERY TEST RUN THE DAEMON STARTS CARRIES THE MARKER, through the one command
// TestCommandFor builds.
func TestRunTestsRunsTheMarkedTestCommand(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ref := testsWorkspace(t, h, testsDeploy)
	h.Tests.events = []*testrunv1.TestRunEvent{endedPassed()}

	// Act
	runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()})

	// Assert
	if want := merge.TestCommandFor(ref.GetDir(), "bin/test-all.sh", "tests"); !slices.Equal(h.Tests.argv[:len(want)], want) {
		t.Fatalf("argv = %q, want it to begin with the daemon's test command %q", h.Tests.argv, want)
	}
}

func TestTestWorktreeOf(t *testing.T) {
	cases := []struct {
		name    string
		ref     func(h *harness) *workspacev1.WorkspaceRef
		wantErr func(error) bool
	}{
		{name: "a served worktree naming its script", ref: func(h *harness) *workspacev1.WorkspaceRef { return testsWorkspace(t, h, testsDeploy) },
			wantErr: func(err error) bool { return err == nil }},
		{name: "a workspace the daemon does not serve", ref: func(*harness) *workspacev1.WorkspaceRef {
			return &workspacev1.WorkspaceRef{Id: "ws-nope", Dir: "/nowhere"}
		},
			wantErr: func(err error) bool { return errors.Is(err, errUnknownTestWorkspace) }},
		{name: "a worktree with no deploy config", ref: func(h *harness) *workspacev1.WorkspaceRef { return testsWorkspace(t, h, "") },
			wantErr: func(err error) bool { var e *noTestScriptError; return errors.As(err, &e) }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			ref := tc.ref(h)

			// Act
			w, err := h.Server.(*server).testWorktreeOf(context.Background(), "RunTests", opRunTests, ref)

			// Assert
			if !tc.wantErr(err) {
				t.Fatalf("testWorktreeOf = %+v, %v", w, err)
			}
			if err == nil && (w.dir != ref.GetDir() || w.script != "bin/test-all.sh") {
				t.Fatalf("testWorktreeOf = %+v, want the worktree and its configured script", w)
			}
			if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Operation: opRunTests}); err != nil && !found {
				t.Fatalf("records = %+v, want the refusal recorded", log.Records())
			}
		})
	}
}

func TestATestRunForAWorkspaceStillBeingAdoptedWaitsForTheAdoption(t *testing.T) {
	errNotAdopted := errors.New("not adopted within the bound")
	cases := []struct {
		name string
		// adopted is what the wait does: it adopts the workspace, or fails.
		adopted func(h *harness) error
		assert  func(t *testing.T, w testWorktree, err error, ref *workspacev1.WorkspaceRef, log *dlog.TestLogger)
	}{
		{name: "the run resolves its worktree once the workspace is adopted",
			adopted: func(h *harness) error { h.Ownership.standing = workspace.StandingOwned; return nil },
			assert: func(t *testing.T, w testWorktree, err error, ref *workspacev1.WorkspaceRef, _ *dlog.TestLogger) {
				if err != nil || w.dir != ref.GetDir() {
					t.Fatalf("testWorktreeOf = %+v, %v, want the adopted workspace's worktree", w, err)
				}
			}},
		{name: "an adopted workspace's run is no unlanded-arm warning",
			adopted: func(h *harness) error { h.Ownership.standing = workspace.StandingOwned; return nil },
			assert: func(t *testing.T, _ testWorktree, _ error, _ *workspacev1.WorkspaceRef, log *dlog.TestLogger) {
				if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelWarn}); ok {
					t.Fatalf("records = %+v, want no warning", log.Records())
				}
			}},
		{name: "a wait that ends without the adoption answers its error",
			adopted: func(*harness) error { return errNotAdopted },
			assert: func(t *testing.T, w testWorktree, err error, _ *workspacev1.WorkspaceRef, _ *dlog.TestLogger) {
				if !errors.Is(err, errNotAdopted) || w.dir != "" {
					t.Fatalf("testWorktreeOf = %+v, %v, want the wait's error and no worktree", w, err)
				}
			}},
		{name: "a wait that ends without the adoption is recorded",
			adopted: func(*harness) error { return errNotAdopted },
			assert: func(t *testing.T, _ testWorktree, _ error, _ *workspacev1.WorkspaceRef, log *dlog.TestLogger) {
				if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRunTests,
					Message: "a test run's wait for its workspace's adoption ended without it"}); !ok {
					t.Fatalf("records = %+v, want the ended wait recorded", log.Records())
				}
			}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			rollouts := &fakeRollout{}
			h := newHarness(t, func(deps *Deps) {
				deps.Log = &fakeSurfaces{global: log, workspace: log}
				deps.Rollout = rollouts
			})
			ref := testsWorkspace(t, h, testsDeploy)
			h.Ownership.standing = workspace.StandingNotYetAdopted
			rollouts.awaitAdopted = func(ids.WorkspaceID) (rollout.Standing, error) {
				if err := tc.adopted(h); err != nil {
					return rollout.StandingNotYetAdopted, err
				}
				return rollout.StandingOwned, nil
			}

			// Act
			w, err := h.Server.(*server).testWorktreeOf(context.Background(), "RunTests", opRunTests, ref)

			// Assert
			tc.assert(t, w, err, ref, log)
		})
	}
}

func TestATestRunForAWorkspaceHandedToTheSuccessorIsAnsweredAsHandedOver(t *testing.T) {
	cases := []struct {
		name   string
		assert func(t *testing.T, w testWorktree, err error, log *dlog.TestLogger)
	}{
		{name: "the refusal names the successor's address", assert: func(t *testing.T, _ testWorktree, err error, _ *dlog.TestLogger) {
			var transferred *transferredTestWorkspace
			if !errors.As(err, &transferred) || transferred.address != "127.0.0.1:9999" {
				t.Fatalf("testWorktreeOf = %v, want the transfer naming the successor", err)
			}
		}},
		{name: "the refusal is recorded at INFO", assert: func(t *testing.T, _ testWorktree, _ error, log *dlog.TestLogger) {
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRunTests,
				Message: "refused a test run for a workspace this daemon handed to its successor; the caller sends it there"}); !ok {
				t.Fatalf("records = %+v, want the INFO naming the successor", log.Records())
			}
		}},
		{name: "a typed arm is no unlanded-arm warning", assert: func(t *testing.T, _ testWorktree, _ error, log *dlog.TestLogger) {
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelWarn}); ok {
				t.Fatalf("records = %+v, want no warning", log.Records())
			}
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			ref := testsWorkspace(t, h, testsDeploy)
			h.Ownership.standing = workspace.StandingTransferringAway

			// Act
			w, err := h.Server.(*server).testWorktreeOf(context.Background(), "RunTests", opRunTests, ref)

			// Assert
			tc.assert(t, w, err, log)
		})
	}
}

// mainTestsWorkspace registers a repository's main workspace whose main
// checkout holds a deploy config and a `.git/worktrees` directory, and
// answers its ref.
func mainTestsWorkspace(t *testing.T, h *harness) *workspacev1.WorkspaceRef {
	t.Helper()
	ref := testsWorkspace(t, h, testsDeploy)
	if err := os.MkdirAll(filepath.Join(ref.GetDir(), ".git", "worktrees"), 0o755); err != nil {
		t.Fatal(err)
	}
	h.DB.repositories = append(h.DB.repositories, wsm.Repository{ID: "repo-tests", Dir: ref.GetDir()})
	record := h.DB.workspaces[ids.WorkspaceID(ref.GetId())]
	record.Leads = wsm.SpaceRepository
	h.DB.workspaces[record.ID] = record
	return ref
}

// cutWorktree makes a linked worktree of the repository at REPODIR, as
// git writes one, holding DEPLOY's text as its deploy config ("" for none).
func cutWorktree(t *testing.T, repoDir, deploy string) string {
	t.Helper()
	dir := t.TempDir()
	admin := filepath.Join(repoDir, ".git", "worktrees", "cut")
	if err := os.MkdirAll(admin, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, ".git"), []byte("gitdir: "+admin+"\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	if deploy != "" {
		if err := os.MkdirAll(filepath.Join(dir, ".agent-repl"), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(lifecycleconfig.Path(dir), []byte(deploy), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return dir
}

func TestRunTestsRunsAMainWorkspacesHandCutWorktree(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ref := mainTestsWorkspace(t, h)
	cut := cutWorktree(t, ref.GetDir(), testsDeploy)
	h.Tests.events = []*testrunv1.TestRunEvent{endedPassed()}

	// Act
	frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent(),
		Worktree: &agentreplv1.RunTestsWorktree{Dir: cut}})

	// Assert
	if len(frames) != 1 || frames[0].GetEvent().GetEnded().GetPassed() == nil {
		t.Fatalf("frames = %v, want the run's passing end", frames)
	}
	if h.Tests.dir != cut {
		t.Fatalf("ran in %q, want the hand-cut worktree %q", h.Tests.dir, cut)
	}
	if want := merge.TestCommandFor(cut, "bin/test-all.sh", filepath.Base(cut)); !slices.Equal(h.Tests.argv[:len(want)], want) {
		t.Fatalf("argv = %q, want the test command of the hand-cut worktree %q", h.Tests.argv, want)
	}
}

func TestRunTestsRefusesAWorktreeItsWorkspaceMayNotRunTestsIn(t *testing.T) {
	cases := []struct {
		name string
		// arrange answers the requesting workspace and the worktree it names.
		arrange func(t *testing.T, h *harness) (*workspacev1.WorkspaceRef, string)
		want    string
	}{
		{name: "a workspace that is not its repository's main workspace", arrange: func(t *testing.T, h *harness) (*workspacev1.WorkspaceRef, string) {
			return testsWorkspace(t, h, testsDeploy), t.TempDir()
		}, want: "not its repository's main workspace"},
		{name: "a relative directory", arrange: func(t *testing.T, h *harness) (*workspacev1.WorkspaceRef, string) {
			return mainTestsWorkspace(t, h), "cut"
		}, want: "not an absolute directory"},
		{name: "a directory that is no git worktree", arrange: func(t *testing.T, h *harness) (*workspacev1.WorkspaceRef, string) {
			return mainTestsWorkspace(t, h), t.TempDir()
		}, want: "no linked git worktree"},
		{name: "a worktree of another repository", arrange: func(t *testing.T, h *harness) (*workspacev1.WorkspaceRef, string) {
			other := t.TempDir()
			return mainTestsWorkspace(t, h), cutWorktree(t, other, testsDeploy)
		}, want: "a worktree of another repository"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			ref, dir := tc.arrange(t, h)

			// Act
			frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent(),
				Worktree: &agentreplv1.RunTestsWorktree{Dir: dir}})

			// Assert
			if len(frames) != 1 || !strings.Contains(frames[0].GetError().GetWorktreeRefused().GetDetail(), tc.want) {
				t.Fatalf("frames = %v, want one worktree_refused saying %q", frames, tc.want)
			}
			if h.Tests.calls != 0 {
				t.Fatalf("the test script ran %d times, want a refused run to run nothing", h.Tests.calls)
			}
			if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRunTests, Message: "refused a test run in a worktree its workspace may not run tests in"}); !found {
				t.Fatalf("records = %+v, want the refusal recorded", log.Records())
			}
		})
	}
}

func TestRunTestsAnswersAHandCutWorktreeWithNoTestScript(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	ref := mainTestsWorkspace(t, h)
	cut := cutWorktree(t, ref.GetDir(), "")

	// Act
	frames := runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent(),
		Worktree: &agentreplv1.RunTestsWorktree{Dir: cut}})

	// Assert
	if len(frames) != 1 || frames[0].GetError().GetRunnerFailed().GetExitCode() != -1 {
		t.Fatalf("frames = %v, want one runner_failed", frames)
	}
	if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRunTests}); !found {
		t.Fatalf("records = %+v, want the missing script recorded", log.Records())
	}
}

func TestRunTestsFailsWhenItsWorkspaceCannotBeRead(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	ref := mainTestsWorkspace(t, h)
	h.DB.rowErr = errors.New("disk I/O error")

	// Act
	stream, err := h.Client.RunTests(context.Background(), connect.NewRequest(&agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent(),
		Worktree: &agentreplv1.RunTestsWorktree{Dir: "/nowhere"}}))
	if err != nil {
		t.Fatal(err)
	}
	defer stream.Close()
	for stream.Receive() {
	}

	// Assert
	if connect.CodeOf(stream.Err()) != connect.CodeInternal {
		t.Fatalf("stream ended %v, want Internal", stream.Err())
	}
	if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRunTests}); !found {
		t.Fatalf("records = %+v, want the failed read recorded", log.Records())
	}
}

// EVERY RUN IS GOVERNED unless the user asks for an ungoverned one (owner
// ruling, 2026-11-13), a queue bypass holder's included.
func TestRunTestsGovernsEveryRunUnlessTheUserAsksForAnUngovernedOne(t *testing.T) {
	tests := []struct {
		name       string
		holds      bool
		ungoverned bool
		want       string
		record     string
	}{
		{name: "a bypass holder's run", holds: true, want: "env AGENT_REPL_TEST_RUN_BY_DAEMON=1 "},
		{name: "any other run", want: "env AGENT_REPL_TEST_RUN_BY_DAEMON=1 "},
		{name: "a run the user asked to be ungoverned", ungoverned: true,
			want:   "env AGENT_REPL_TEST_NICENESS=1 AGENT_REPL_TEST_UNGOVERNED=1 env AGENT_REPL_TEST_RUN_BY_DAEMON=1 ",
			record: "the user asked for an ungoverned run; it takes every core at the test runs' best priority"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			log := dlog.NewTestLogger()
			h.Surfaces.workspace, h.Surfaces.global = log, log
			ref := testsWorkspace(t, h, testsDeploy)
			h.DB.bypass = map[ids.WorkspaceID]wsm.QueueBypass{ids.WorkspaceID(ref.GetId()): {Holds: tt.holds}}
			h.Tests.events = []*testrunv1.TestRunEvent{endedPassed()}

			// Act
			runTests(t, h, &agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: userRequester(), Ungoverned: tt.ungoverned})

			// Assert
			if got := strings.Join(h.Tests.argv, " "); !strings.HasPrefix(got, tt.want) {
				t.Fatalf("argv = %s, want it to start %q", got, tt.want)
			}
			if tt.record != "" {
				if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Operation: opRunTests, Message: tt.record}); !found {
					t.Fatalf("records = %+v, want %q", log.Records(), tt.record)
				}
			}
		})
	}
}

// scriptConfig is a deploy config reader that answers one config naming
// SCRIPT for every directory, and records each directory it was asked.
type scriptConfig struct {
	script string
	asked  []string
}

func (c *scriptConfig) Load(dir string) (*repoconfigv1.LifecycleConfig, error) {
	c.asked = append(c.asked, dir)
	return &repoconfigv1.LifecycleConfig{PreDeploy: &repoconfigv1.DeployPreDeployStage{LocalMerge: &repoconfigv1.DeployLocalMerge{
		Tests: &repoconfigv1.DeployLocalMergeTests{Kind: &repoconfigv1.DeployLocalMergeTests_AgentReplSuites{
			AgentReplSuites: &repoconfigv1.DeployTestsAgentReplSuites{ScriptPath: c.script}}}}}}, nil
}

func TestATestRunReadsItsScriptThroughTheDeployConfigReader(t *testing.T) {
	// Arrange
	config := &scriptConfig{script: "bin/test-all.sh"}
	s := &server{deps: Deps{DeployConfig: config}}

	// Act
	script, err := s.testScriptOf("/w/worktree")

	// Assert
	if err != nil || script != "bin/test-all.sh" || len(config.asked) != 1 || config.asked[0] != "/w/worktree" {
		t.Fatalf("testScriptOf = (%q, %v), asked %v; want the reader's script for the worktree", script, err, config.asked)
	}
}

func TestRunTestsWhoseCallerLeftIsStoppedWithoutAnError(t *testing.T) {
	// Arrange: a run that lasts until its context ends.
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	ref := testsWorkspace(t, h, testsDeploy)
	h.Tests.events = []*testrunv1.TestRunEvent{{Event: &testrunv1.TestRunEvent_Planned{Planned: &testrunv1.TestRunPlanned{}}}}
	h.Tests.running = make(chan struct{})
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream, err := h.Client.RunTests(ctx, connect.NewRequest(&agentreplv1.RunTestsRequest{Workspace: ref, Run: oneHarness(), Requester: agent()}))
	if err != nil {
		t.Fatal(err)
	}
	defer stream.Close()
	if !stream.Receive() {
		t.Fatalf("first frame: %v, want the run's plan", stream.Err())
	}

	// Act: the caller leaves.
	cancel()

	// Assert: the stop is recorded at INFO once the server has seen it.
	query := dlog.RecordQuery{Level: "info", Operation: opRunTests, Message: "a test run's caller went away, so its run was stopped"}
	// Bound: the same 2s the page stream's departure record is awaited under
	// (page_test.go); the fake run ends the instant its context does.
	stopped, endWait := context.WithTimeout(context.Background(), 2*time.Second)
	defer endWait()
	if _, err := log.Await(stopped, query); err != nil {
		t.Fatalf("records = %+v, want the stop at INFO: %v", log.Records(), err)
	}
	if _, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError}); found {
		t.Fatalf("records = %+v, want no error for a caller that left", log.Records())
	}
}
