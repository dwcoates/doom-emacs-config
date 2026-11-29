package merge

import (
	"context"
	"errors"
	"os"
	"slices"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/testsclient"
	"agent-repld/internal/wsm"
)

// ruleSuitesOfTheTests are the rule suites the rule check tests name.
var ruleSuitesOfTheTests = []string{"repo-scans", "shellcheck"}

// ruleCheckHarness answers a harness whose repository's deploy runs
// agent-repl's suites (an unversioned local merge) and whose roster names rule
// suites, so an agent's merge runs them before it is admitted.
func ruleCheckHarness(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	config := localMergeConfig()
	config.GetPreDeploy().GetLocalMerge().VersionTag = nil
	h.mu.Lock()
	h.config = config
	h.ruleSuites = ruleSuitesOfTheTests
	h.mu.Unlock()
	return h
}

// agentFinish asks for the harness workspace's own deploy, as its agent.
func agentFinish(h *harness) error {
	return h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: ownBranch, By: RequestedByAgent, Asker: theWorkspace})
}

// ruleStarts answers every run the rule check started on the test service.
func (h *harness) ruleStarts() []testsclient.Spec {
	h.tests.mu.Lock()
	defer h.tests.mu.Unlock()
	var out []testsclient.Spec
	for _, spec := range h.tests.starts {
		if strings.HasSuffix(spec.Label, " rule checks") {
			out = append(out, spec)
		}
	}
	return out
}

// workspaceDir answers the harness workspace's worktree.
func (h *harness) workspaceDir() string {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	return h.db.workspaces[theWorkspace].Dir
}

func TestAnAgentsFinishRunsTheRuleSuitesInItsWorktreeBeforeItIsAdmitted(t *testing.T) {
	// Arrange
	h := ruleCheckHarness(t)

	// Act
	err := agentFinish(h)

	// Assert
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	starts := h.ruleStarts()
	if len(starts) != 1 || starts[0].Dir != h.workspaceDir() {
		t.Fatalf("rule check runs = %+v, want one in the workspace's worktree %s", starts, h.workspaceDir())
	}
	argv := starts[0].Argv
	if !slices.Equal(argv[len(argv)-2:], []string{"--suites", "repo-scans,shellcheck"}) {
		t.Fatalf("argv = %v, want the rule suites named last", argv)
	}
	if state, ok := h.entryState(); !ok || state != wsm.MergeRequested {
		t.Fatalf("queue entry = %v, %v; want the merge recorded once its rule suites passed", state, ok)
	}
	if passed := h.recordsFor("info", opRuleCheck, "the merge's rule suites passed; the merge goes on to be admitted"); len(passed) != 1 {
		t.Fatalf("pass records = %v, want one", passed)
	}
}

func TestAFinishWhoseRuleSuitesFailIsRefusedNamingTheFailingCases(t *testing.T) {
	// Arrange
	h := ruleCheckHarness(t)
	h.runner.runs = []scriptedRun{{Output: failedUnit("repo-scans:daemonrules#00", "repo-scans", "--- FAIL: TestEveryGoFileIsGofmtClean (0.01s)"), Code: 1}}

	// Act
	err := agentFinish(h)

	// Assert
	refusal, ok := Refused(err)
	if !ok || refusal.Arm != ArmRuleChecksFailed {
		t.Fatalf("Enqueue = %v, want the rule_checks_failed refusal", err)
	}
	if refusal.Fields["worktree"] != h.workspaceDir() || !slices.Equal(refusal.Fields["suites"].([]string), ruleSuitesOfTheTests) {
		t.Fatalf("refusal fields = %v, want the worktree and the rule suites", refusal.Fields)
	}
	if failing := refusal.Fields["failing_tests"].(string); !strings.Contains(failing, "TestEveryGoFileIsGofmtClean") || !strings.Contains(failing, "run on this branch before its merge was admitted") {
		t.Fatalf("failing tests = %q, want the failing case under the rule check's own intro", failing)
	}
	archived, readErr := os.ReadFile(refusal.Fields["log"].(string))
	if readErr != nil || !strings.Contains(string(archived), "TestEveryGoFileIsGofmtClean") {
		t.Fatalf("archived log = %q, %v; want the run's whole output", archived, readErr)
	}
	if _, ok := h.entryState(); ok {
		t.Fatal("a merge whose rule suites failed was recorded")
	}
	h.db.mu.Lock()
	recorded := len(h.db.testCases[theWorkspace])
	h.db.mu.Unlock()
	if recorded != 1 {
		t.Fatalf("recorded cases = %d, want the failing case kept for the maker's -rerun", recorded)
	}
	if refused := h.recordsFor("info", opRuleCheck, "refused a merge whose branch failed its rule suites"); len(refused) != 1 || refused[0].Context["archive"] != refusal.Fields["log"] {
		t.Fatalf("refusal records = %v, want one naming the archive", refused)
	}
}

func TestNoRuleCheckRunsWhereItIsNotAsked(t *testing.T) {
	tests := []struct {
		name   string
		suites []string
		by     Requester
	}{
		{name: "the user's own finish", suites: ruleSuitesOfTheTests, by: RequestedByUser},
		{name: "a roster naming no rule suite", suites: nil, by: RequestedByAgent},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := ruleCheckHarness(t)
			h.mu.Lock()
			h.ruleSuites = tt.suites
			h.mu.Unlock()

			// Act
			err := h.request(t, ownBranch, tt.by)

			// Assert
			if err != nil {
				t.Fatalf("Enqueue: %v", err)
			}
			if starts := h.ruleStarts(); len(starts) != 0 {
				t.Fatalf("rule check runs = %+v, want none", starts)
			}
		})
	}
}

func TestARuleCheckThatCannotRunAdmitsNothingAndSaysWhy(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		message string
	}{
		{name: "the run cannot start", arrange: func(h *harness) { h.tests.startErr = errors.New("the service is down") },
			message: "the rule check's run could not be started on the test service; the merge is not admitted"},
		{name: "the run cannot be watched", arrange: func(h *harness) { h.tests.watchErr = errors.New("the stream broke") },
			message: "could not watch the rule check's run; it was stopped and the merge is not admitted"},
		{name: "the service loses the run", arrange: func(h *harness) {
			h.tests.onStart = func(run string) { h.tests.lose(run, "the service restarted") }
		}, message: "the test service lost the rule check's run; the merge is not admitted"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := ruleCheckHarness(t)
			tt.arrange(h)

			// Act
			err := agentFinish(h)

			// Assert
			if _, refused := Refused(err); err == nil || refused {
				t.Fatalf("Enqueue = %v, want an error, not a refusal", err)
			}
			if _, ok := h.entryState(); ok {
				t.Fatal("a merge whose rule check could not run was recorded")
			}
			if errs := h.recordsFor("error", opRuleCheck, tt.message); len(errs) != 1 || errs[0].Context["worktree"] != h.workspaceDir() {
				t.Fatalf("error records = %v, want one naming the worktree", errs)
			}
		})
	}
}

func TestARuleCheckRunThatOutlivesItsBoundIsStoppedAndFails(t *testing.T) {
	// Arrange: the run is held, so it never ends on its own.
	h := ruleCheckHarness(t)
	entered, release := h.tests.holds.arm(h.ruleCheckLabel())
	defer close(release)
	go func() { <-entered }()

	// Act
	_, _, err := h.o.runRuleCheck(context.Background(), h.o.log(context.Background(), theWorkspace), "/w/t", []string{"bash", "x"}, "ws", time.Millisecond, dlog.Context{"worktree": "/w/t"})

	// Assert
	if !errors.Is(err, errRuleCheckTimedOut) {
		t.Fatalf("runRuleCheck = %v, want the bound's error", err)
	}
	h.tests.mu.Lock()
	stops := append([]string(nil), h.tests.stops...)
	h.tests.mu.Unlock()
	if len(stops) != 1 {
		t.Fatalf("stopped runs = %v, want the run the bound cut", stops)
	}
	if errs := h.recordsFor("error", opRuleCheck, "the rule check's run outlived its bound and was stopped; the merge is not admitted"); len(errs) != 1 {
		t.Fatalf("error records = %v, want one", errs)
	}
}

// ruleCheckLabel answers the label the harness workspace's rule check runs
// under on the test service.
func (h *harness) ruleCheckLabel() string {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	return h.db.workspaces[theWorkspace].Name + " rule checks"
}

// ruleCheckTakenOff runs an agent's finish into its rule check, its run held
// on the test service, and takes the runs off the service as its restart
// does, answering the hold's release and the finish's end.
func ruleCheckTakenOff(t *testing.T, h *harness) (func(error), <-chan error) {
	t.Helper()
	entered, held := h.tests.holds.arm(h.ruleCheckLabel())
	t.Cleanup(func() { close(held) })
	done := make(chan error, 1)
	go func() { done <- agentFinish(h) }()
	receiveWithin(t, entered, "the rule check's run on the test service")
	release, err := h.o.TakeTestRunsOff(context.Background())
	if err != nil {
		t.Fatalf("TakeTestRunsOff: %v", err)
	}
	return release, done
}

// takenOffRecord is the record of a rule check whose run a restart of the
// test service took off it.
const takenOffRecord = "the test service's restart took the rule check's run off it; the rule check runs again from its start once the service answers"

func TestARestartOfTheTestServiceTakesARunningRuleChecksRunOffBeforeItRuns(t *testing.T) {
	// Arrange
	h := ruleCheckHarness(t)

	// Act
	release, done := ruleCheckTakenOff(t, h)
	t.Cleanup(func() {
		release(nil)
		<-done
	})

	// Assert: the hold was granted with no stop of the cut run, and nothing
	// was recorded as the rule check's failure.
	if stops := h.tests.stopped(); slices.Contains(stops, "run-1") {
		t.Fatalf("stopped %v, want the cut run left to the service's successor", stops)
	}
	if errs := dlog.FilterRecords(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRuleCheck}); len(errs) != 0 {
		t.Fatalf("error records %v, want none", errs)
	}
}

func TestARuleCheckTheTestServicesRestartTookOffRunsAgainFromItsStartOnceItAnswers(t *testing.T) {
	// Arrange
	h := ruleCheckHarness(t)
	release, done := ruleCheckTakenOff(t, h)

	// Act
	release(nil)
	err := <-done

	// Assert
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	if starts := h.ruleStarts(); len(starts) != 2 || starts[1].Dir != h.workspaceDir() {
		t.Fatalf("rule check runs = %+v, want the cut run and its rerun in the workspace's worktree", starts)
	}
	if state, ok := h.entryState(); !ok || state != wsm.MergeRequested {
		t.Fatalf("queue entry = %v, %v; want the merge recorded once its rerun passed", state, ok)
	}
	if recs := h.recordsFor("info", opRuleCheck, takenOffRecord); len(recs) != 1 || recs[0].Context["run"] != "run-1" {
		t.Fatalf("take-off records = %v, want one naming the cut run", recs)
	}
}

func TestARuleCheckWhoseStartTheTestServicesRestartCutRunsAgainOnceItAnswers(t *testing.T) {
	// Arrange: the restart arrives while the rule check's start is in its
	// call, which then answers its cut.
	h := ruleCheckHarness(t)
	held := make(chan func(error), 1)
	h.tests.mu.Lock()
	h.tests.onStartCall = func(ctx context.Context) error {
		go func() {
			release, err := h.o.TakeTestRunsOff(context.Background())
			if err != nil {
				t.Errorf("TakeTestRunsOff: %v", err)
			}
			held <- release
		}()
		<-ctx.Done()
		return context.Cause(ctx)
	}
	h.tests.mu.Unlock()
	done := make(chan error, 1)
	go func() { done <- agentFinish(h) }()
	release := receiveWithin(t, held, "the restart's hold of the rule check")

	// Act
	release(nil)
	err := <-done

	// Assert
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	if starts := h.ruleStarts(); len(starts) != 1 {
		t.Fatalf("rule check runs = %+v, want the one started once the service answered", starts)
	}
	if recs := h.recordsFor("info", opRuleCheck, "the test service's restart cut the rule check's run as it started; the rule check runs again from its start once the service answers"); len(recs) != 1 {
		t.Fatalf("cut records = %v, want one", recs)
	}
	if errs := dlog.FilterRecords(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRuleCheck}); len(errs) != 0 {
		t.Fatalf("error records %v, want none", errs)
	}
}

func TestARuleCheckWaitsOutTheTestServicesRestartBeforeItsRunStarts(t *testing.T) {
	// Arrange: the hold stands before the finish is asked.
	h := ruleCheckHarness(t)
	release, waiting := heldServiceRestart(t, h)
	done := make(chan error, 1)
	go func() { done <- agentFinish(h) }()
	receiveWithin(t, waiting, "the rule check waiting out the hold")
	before := len(h.ruleStarts())

	// Act
	release(nil)
	err := <-done

	// Assert
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	if before != 0 {
		t.Fatalf("started %d rule check runs while the hold stood, want none", before)
	}
	if starts := h.ruleStarts(); len(starts) != 1 {
		t.Fatalf("rule check runs = %+v, want one once the service answered", starts)
	}
}

func TestARuleCheckWhoseAskerLeftIsStoppedAndRecordedAsTheAskersEnd(t *testing.T) {
	// Arrange: the run is held, and the asker's request ends once it starts.
	h := ruleCheckHarness(t)
	entered, release := h.tests.holds.arm("ws rule checks")
	defer close(release)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	go func() {
		<-entered
		cancel()
	}()

	// Act
	_, _, err := h.o.runRuleCheck(ctx, h.o.log(context.Background(), theWorkspace), "/w/t", []string{"bash", "x"}, "ws", time.Hour, dlog.Context{"worktree": "/w/t"})

	// Assert
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("runRuleCheck = %v, want the asker's cancel", err)
	}
	h.tests.mu.Lock()
	stops := append([]string(nil), h.tests.stops...)
	h.tests.mu.Unlock()
	if len(stops) != 1 {
		t.Fatalf("stopped runs = %v, want the run its asker left", stops)
	}
	if infos := h.recordsFor("info", opRuleCheck, "the merge's asker left before its rule check ended; the run was stopped and the merge is not admitted"); len(infos) != 1 || infos[0].Context["worktree"] != "/w/t" {
		t.Fatalf("info records = %v, want one naming the worktree", infos)
	}
	if errs := h.recordsFor("error", opRuleCheck, "could not watch the rule check's run; it was stopped and the merge is not admitted"); len(errs) != 0 {
		t.Fatalf("error records = %v, want none for an asker that left", errs)
	}
}
