package merge

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
	"testing"
	"time"

	"google.golang.org/protobuf/proto"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/testrun/roster"
	"agentrepl/testrun/seatwait"

	"agent-repld/internal/dlog"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/wsm"
)

// streamingGate scripts one passing gate run that announces each suite.
func (h *harness) streamingGate(suites ...string) {
	out := ""
	for _, suite := range suites {
		out += "[agent-repl-tests] " + suite + ": starting\n"
		out += "[agent-repl-tests] " + suite + ": passed in 2s\n"
	}
	h.runner.runs = append(h.runner.runs, scriptedRun{Output: out, Code: 0})
}

func TestTheTestsTabFollowsEachSuiteFromWaitingThroughRunningToPassed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.streamingGate("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	var states []string
	h.feed.mu.Lock()
	for _, row := range h.feed.rows {
		for _, suite := range row.Row.GetMergeTab().GetTestsRun().GetOutput().GetSuites() {
			if suite.GetName() != "daemon" {
				continue
			}
			name := suiteStanding(suite)
			if len(states) == 0 || states[len(states)-1] != name {
				states = append(states, name)
			}
		}
	}
	h.feed.mu.Unlock()
	if want := []string{"daemon=waiting", "daemon=running", "daemon=passed"}; !equal(states, want) {
		t.Fatalf("tab suite states = %v, want %v", states, want)
	}
}

func TestTheTestingLineIsEachSuitesEdge(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.streamingGate("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	var edges []string
	for _, f := range h.footer.all() {
		if suite := f.Line.GetTesting(); suite != nil {
			edge := "started"
			if suite.GetPassed() != nil {
				edge = "passed"
			}
			if len(edges) == 0 || edges[len(edges)-1] != edge {
				edges = append(edges, edge)
			}
		}
	}
	if want := []string{"started", "passed"}; !equal(edges, want) {
		t.Fatalf("testing lines = %v, want %v", edges, want)
	}
}

func TestAReusedSuiteSettlesItsRowAndDrawsNoFooterEdge(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = []scriptedRun{{Output: reusedLine + "\n[agent-repl-tests] e2e: starting\n[agent-repl-tests] e2e: passed in 2s\n", Code: 0}}

	// Act.
	admitted(t, h)

	// Assert.
	var reused bool
	h.feed.mu.Lock()
	for _, row := range h.feed.rows {
		for _, suite := range row.Row.GetMergeTab().GetTestsRun().GetOutput().GetSuites() {
			if suite.GetName() == "daemon" && suite.GetReused() != nil {
				reused = true
			}
		}
	}
	h.feed.mu.Unlock()
	if !reused {
		t.Fatal("the daemon suite's row never read reused")
	}
	for _, f := range h.footer.all() {
		if suite := f.Line.GetTesting(); suite != nil && suite.GetName() == "daemon" {
			t.Fatalf("a reused suite drew a footer edge %v", suite)
		}
	}
}

func TestTheTestsTabLinksTheRoundsLog(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)

	// Act.
	admitted(t, h)

	// Assert.
	link := h.feed.lastTabOfKind(rowTestsRun).GetTestsRun().GetOutput().GetLog()
	lease := h.db.ledger[theWorkspace][0].Lease
	if link.GetToken().GetValue() != string(lease)+"/1" {
		t.Fatalf("log token = %q, want the lease and round", link.GetToken().GetValue())
	}
	if !strings.HasSuffix(link.GetLabel().GetText(), string(lease)+"-tests-1.log") {
		t.Fatalf("log label = %q, want the log's path", link.GetLabel().GetText())
	}
}

func TestTheRoundsLogHoldsTheWholeRun(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.streamingGate("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	lease := h.db.ledger[theWorkspace][0].Lease
	body, err := os.ReadFile(h.o.testLog(lease, 1).path)
	if err != nil || !strings.Contains(string(body), "daemon: starting") || !strings.Contains(string(body), "daemon: passed in 2s") {
		t.Fatalf("log = (%q, %v), want the whole run", body, err)
	}
}

func TestABrokenGateFailsTheMergeWithNoFixingAttempt(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateBroken(1)

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "other" {
		t.Fatalf("facts = %+v, want merge failed in other", got)
	}
	for _, f := range h.footer.all() {
		if f.Step == "fixing" {
			t.Fatal("a broken gate had a fixing attempt")
		}
	}
}

func TestSuiteEdgeReadsTheScriptsLines(t *testing.T) {
	tests := []struct {
		line  string
		name  string
		state suiteState
		ok    bool
	}{
		{line: "[agent-repl-tests] daemon: starting", name: "daemon", state: suiteStateRunning, ok: true},
		{line: "[agent-repl-tests] daemon: passed in 3s", name: "daemon", state: suiteStatePassed, ok: true},
		{line: "[agent-repl-tests] ERROR: webapp failed after 4s with exit code 1", name: "webapp", state: suiteStateFailed, ok: true},
		{line: "[agent-repl-tests] proto: DECLINED after 0.125s — its precondition is not met (exit 77)", ok: false},
		{line: reusedLine, name: "daemon", state: suiteStateReused, ok: true},
		{line: "some output", ok: false},
	}
	for _, tt := range tests {
		t.Run(tt.line, func(t *testing.T) {
			// Act.
			name, state, ok := suiteEdge(tt.line)

			// Assert.
			if ok != tt.ok || (ok && (name != tt.name || state != tt.state)) {
				t.Fatalf("suiteEdge = (%q, %v, %v), want (%q, %v, %v)", name, state, ok, tt.name, tt.state, tt.ok)
			}
		})
	}
}

// docsOnlyMerge is a merge whose branch changes only documentation, so the
// gate selects no suite.
func docsOnlyMerge(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/docs/USER-GUIDE.md"}
	enqueue(t, h)
	return h
}

func TestAnEmptySelectionStartsNoRunner(t *testing.T) {
	// Arrange.
	h := docsOnlyMerge(t)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if len(h.runner.argv) != 0 {
		t.Fatalf("the runner was started %d times, want none", len(h.runner.argv))
	}
}

func TestAnEmptySelectionLands(t *testing.T) {
	// Arrange.
	h := docsOnlyMerge(t)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if got := h.footer.last(); got.State != StateMerged {
		t.Fatalf("facts = %+v, want the merge landed", got)
	}
}

func TestAnEmptySelectionDrawsASettledTestsTabWithNoSuites(t *testing.T) {
	// Arrange.
	h := docsOnlyMerge(t)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	tests := h.feed.lastTabOfKind(TabTests).GetTests()
	run := h.feed.lastTabOfKind(rowTestsRun).GetTestsRun()
	if tests.GetSettled().GetSucceeded() == nil || run.GetSettled().GetSucceeded() == nil || len(run.GetOutput().GetSuites()) != 0 {
		t.Fatalf("tests tab = %v, run = %v; want both settled succeeded with no suite rows", tests, run)
	}
}

func TestAnEmptySelectionsLogSaysNoSuiteWasSelected(t *testing.T) {
	// Arrange.
	h := docsOnlyMerge(t)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	lease := h.db.ledger[theWorkspace][0].Lease
	body, err := os.ReadFile(h.o.testLog(lease, 1).path)
	if err != nil || !strings.Contains(string(body), "no suite selected") || !strings.Contains(string(body), "docs/USER-GUIDE.md") {
		t.Fatalf("log = (%q, %v), want why no suite ran and the paths", body, err)
	}
}

func TestAnEmptySelectionIsRecordedAtInfoNamingThePaths(t *testing.T) {
	// Arrange.
	h := docsOnlyMerge(t)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	for _, rec := range h.logs.Records() {
		if rec.Level == "info" && strings.Contains(rec.Message, "no suite is selected") {
			if !strings.Contains(fmt.Sprint(rec.Context["paths"]), "docs/USER-GUIDE.md") {
				t.Fatalf("record context = %v, want the paths named", rec.Context)
			}
			return
		}
	}
	t.Fatal("no INFO record says no suite was selected")
}

func TestAnEmptyDiffStartsNoRunner(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{}
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if len(h.runner.argv) != 0 {
		t.Fatalf("the runner was started %d times for an empty diff, want none", len(h.runner.argv))
	}
}

func TestUnreadablePathsRunEverySuite(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changedErr = errors.New("git diff failed")
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if len(h.runner.argv) != 1 || strings.Contains(strings.Join(h.runner.argv[0], " "), "--suites") {
		t.Fatalf("runner argv = %v, want one unnarrowed run", h.runner.argv)
	}
}

func TestAGateWhosePathsReadIsCutByTheRunsEndRunsNothing(t *testing.T) {
	// Arrange: the run is abandoned, and its git diff answers the cut.
	h := newHarness(t)
	r := failingTestsRun(t, h)
	ctx, cancel := context.WithCancelCause(context.Background())
	r.ctx, r.cancel = ctx, cancel
	cancel(errors.New("abandoned"))
	h.git.changedErr = fmt.Errorf("git diff was cancelled: %w", context.Canceled)
	round := r.openTab(context.Background(), TabTests)
	h.o.mu.Lock()
	h.o.takeHeadLocked(r)
	h.o.mu.Unlock()

	// Act.
	_, err := r.gatePhases(ctx, round, "tip", "head", noCheckpoint)

	// Assert.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("gate err = %v, want the cut answered", err)
	}
	h.runner.mu.Lock()
	started := len(h.runner.argv)
	h.runner.mu.Unlock()
	if started != 0 {
		t.Fatalf("the runner was started %d times for an abandoned run, want none", started)
	}
	if rec, ok := h.recordFor(dlog.LevelWarn, "daemon.merge.tests"); ok {
		t.Fatalf("the cut was recorded as a warning: %+v", rec)
	}
}

// gateRecord answers the first INFO record of the gate whose message holds
// message.
func gateRecord(t *testing.T, h *harness, message string) map[string]any {
	t.Helper()
	for _, rec := range h.logs.Records() {
		if rec.Level == "info" && rec.Operation == "daemon.merge.tests" && strings.Contains(rec.Message, message) {
			return rec.Context
		}
	}
	t.Fatalf("no INFO daemon.merge.tests record says %q", message)
	return nil
}

// gateRecords counts the INFO records of the gate whose message holds message.
func gateRecords(h *harness, message string) int {
	n := 0
	for _, rec := range h.logs.Records() {
		if rec.Level == "info" && rec.Operation == "daemon.merge.tests" && strings.Contains(rec.Message, message) {
			n++
		}
	}
	return n
}

// gateRuns scripts one gate run with output and exit code, and runs the merge.
func gateRuns(t *testing.T, output string, code int) *harness {
	t.Helper()
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = []scriptedRun{{Output: output, Code: code}}
	admitted(t, h)
	return h
}

func TestAGatesStartIsRecordedWithItsSelection(t *testing.T) {
	// Act.
	h := gateRuns(t, "[agent-repl-tests] daemon: passed in 3s\n", 0)

	// Assert.
	got := gateRecord(t, h, "the merge's test gate started")
	if got["suites"] != "daemon,repo-scans,e2e-kit,e2e" {
		t.Fatalf("start = %v, want the daemon's selection", got)
	}
}

func TestAGatesRunnerStartIsRecorded(t *testing.T) {
	// Act.
	h := gateRuns(t, "[agent-repl-tests] daemon: passed in 3s\n", 0)

	// Assert.
	if got := gateRecord(t, h, "the merge's test runner began"); got["round"] == nil {
		t.Fatalf("runner start = %v, want it to name the round", got)
	}
}

func TestAGatesRunnerStartIsRecordedOnce(t *testing.T) {
	// Act.
	h := gateRuns(t, "[agent-repl-tests] daemon: starting\n[agent-repl-tests] daemon: passed in 3s\n", 0)

	// Assert.
	if got := gateRecords(h, "the merge's test runner began"); got != 1 {
		t.Fatalf("runner start records = %d, want one", got)
	}
}

func TestALineBeforeTheRunnerRecordsNoRunnerStart(t *testing.T) {
	// Act.
	h := gateRuns(t, "[safe-test-run] checkpoint taken\n", 0)

	// Assert.
	if got := gateRecords(h, "the merge's test runner began"); got != 0 {
		t.Fatalf("runner start records = %d, want none before the runner's first line", got)
	}
}

func TestAGatesRunnerEndIsRecordedWithItsExit(t *testing.T) {
	// Act.
	h := gateRuns(t, "[agent-repl-tests] ERROR: daemon failed after 4s with exit code 1\n", 1)

	// Assert.
	got := gateRecord(t, h, "test runner finished")
	if got["exit_code"] != 1 {
		t.Fatalf("runner end = %v, want exit 1", got)
	}
	if _, timed := got["run_seconds"]; !timed {
		t.Fatalf("runner end = %v, want its run seconds", got)
	}
}

func TestAPassingGatesVerdictIsRecordedWithItsTotal(t *testing.T) {
	// Act.
	h := gateRuns(t, "[agent-repl-tests] daemon: passed in 3s\n", 0)

	// Assert.
	got := gateRecord(t, h, "the merge's suites passed")
	if _, timed := got["total_seconds"]; !timed || got["verdict"] != "passed" {
		t.Fatalf("verdict = %v, want passed with its total", got)
	}
}

func TestAFailingGatesVerdictIsRecordedWithItsTotal(t *testing.T) {
	// Act.
	h := gateRuns(t, "[agent-repl-tests] ERROR: daemon failed after 4s with exit code 1\n", 1)

	// Assert.
	got := gateRecord(t, h, "the merge's suites failed")
	if _, timed := got["total_seconds"]; !timed || got["verdict"] != "failed" {
		t.Fatalf("verdict = %v, want failed with its total", got)
	}
}

func TestAnEmptySelectionsVerdictIsRecordedWithItsTotal(t *testing.T) {
	// Arrange.
	h := docsOnlyMerge(t)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	got := gateRecord(t, h, "no suite is selected")
	if _, timed := got["total_seconds"]; !timed || got["verdict"] != "no suite selected" {
		t.Fatalf("verdict = %v, want no suite selected with its total", got)
	}
}

func TestAGateTheDaemonsExitCutIsRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.landsCleanly("abc123def4567")

	// Act.
	heldInGate(t, h)

	// Assert.
	got := gateRecord(t, h, "test gate was cut before its verdict")
	if _, timed := got["since_gate_start_seconds"]; !timed {
		t.Fatalf("cut = %v, want how long the gate had run", got)
	}
}

func TestAGateTheDaemonsExitCutNamesTheExit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.landsCleanly("abc123def4567")

	// Act.
	heldInGate(t, h)

	// Assert.
	got := gateRecord(t, h, "test gate was cut before its verdict")
	if got["by"] != suspendExit.by {
		t.Fatalf("cut by = %v, want %q", got["by"], suspendExit.by)
	}
	if gateRecords(h, suspendExit.gateRerun) != 1 {
		t.Fatalf("the cut does not say %q", suspendExit.gateRerun)
	}
}

func TestAGateAnEvictionCutNamesTheAbandonment(t *testing.T) {
	// Arrange: the head holds in its gate.
	c, done := headInGate(t)

	// Act.
	if err := c.h.o.Evict(context.Background(), theWorkspace); err != nil {
		t.Fatalf("Evict: %v", err)
	}
	<-done

	// Assert.
	got := gateRecord(t, c.h, "test gate was cut before its verdict")
	if by, _ := got["by"].(string); !strings.HasPrefix(by, "the merge's abandonment") {
		t.Fatalf("cut by = %v, want the merge's abandonment", got["by"])
	}
	if gateRecords(c.h, "it does not run again") != 1 {
		t.Fatal("the cut does not say the gate does not run again")
	}
}

func TestSeatWaitView(t *testing.T) {
	reading := seatwait.Reading{
		Holders:      []seatwait.Holder{{Workspace: "fix-footer"}, {Pid: 4242}},
		AvailableMiB: 17408, WiredMiB: 8192, CeilingMiB: 20480, FloorMiB: 10240, Rank: 10,
	}
	holders := []*frontendv1.FeedMergeTestsRunSeatHolder{
		{Holder: &frontendv1.FeedMergeTestsRunSeatHolder_Workspace{Workspace: &frontendv1.FeedMergeTestsRunSeatHolderWorkspace{WorkspaceName: "fix-footer"}}},
		{Holder: &frontendv1.FeedMergeTestsRunSeatHolder_Outside{Outside: &frontendv1.FeedMergeTestsRunSeatHolderOutside{Pid: 4242}}},
	}
	cases := []struct {
		name   string
		reason seatwait.Reason
		want   *frontendv1.FeedMergeTestsRunSeatWait
	}{
		{name: "every seat held names the ceiling", reason: seatwait.Ceiling, want: &frontendv1.FeedMergeTestsRunSeatWait{StartedAtMs: 7, Holders: holders,
			Reason: &frontendv1.FeedMergeTestsRunSeatWait_Ceiling{Ceiling: &frontendv1.FeedMergeTestsRunSeatWaitCeiling{CeilingMib: 20480}}}},
		{name: "a memory wait names what is available and the floor", reason: seatwait.Memory, want: &frontendv1.FeedMergeTestsRunSeatWait{StartedAtMs: 7, Holders: holders,
			Reason: &frontendv1.FeedMergeTestsRunSeatWait_Memory{Memory: &frontendv1.FeedMergeTestsRunSeatWaitMemory{AvailableMib: 17408, FloorMib: 10240}}}},
		{name: "a wait behind a better rank", reason: seatwait.Outranked, want: &frontendv1.FeedMergeTestsRunSeatWait{StartedAtMs: 7, Holders: holders,
			Reason: &frontendv1.FeedMergeTestsRunSeatWait_Outranked{Outranked: &frontendv1.FeedMergeTestsRunSeatWaitOutranked{}}}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := seatWaitView(seatwait.Wait{Reason: tc.reason, Reading: reading}, 7)

			// Assert
			if !proto.Equal(got, tc.want) {
				t.Fatalf("seatWaitView = %v, want %v", got, tc.want)
			}
		})
	}
}

// seatWaitGate scripts one passing gate whose runner waits for a RAM disk
// seat (all held by fix-footer, then for memory behind fix-footer and a run
// started by hand), takes one, and runs the daemon suite.
func (h *harness) seatWaitGate() {
	full := seatwait.Wait{Reason: seatwait.Ceiling, Reading: seatwait.Reading{Holders: []seatwait.Holder{{Workspace: "fix-footer"}}, AvailableMiB: 30720, WiredMiB: 20480, CeilingMiB: 20480, FloorMiB: 10240, Rank: 10}}
	memory := seatwait.Wait{Reason: seatwait.Memory, Reading: seatwait.Reading{Holders: []seatwait.Holder{{Workspace: "fix-footer"}, {Pid: 99}}, AvailableMiB: 17408, WiredMiB: 8192, CeilingMiB: 20480, FloorMiB: 10240, Rank: 10}}
	out := "[agent-repl-tests] " + full.Line() + "\n" +
		"[agent-repl-tests] " + memory.Line() + "\n" +
		"[agent-repl-tests] " + seatwait.TookLine(1, 5, "1m40s", memory.Reading) + "\n" +
		"[agent-repl-tests] daemon: starting\n" +
		"[agent-repl-tests] daemon: passed in 2s\n"
	h.runner.runs = append(h.runner.runs, scriptedRun{Output: out, Code: 0})
}

func TestTheTestsTabDrawsTheRunnersSeatWaitUntilItTakesASeat(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.seatWaitGate()

	// Act
	admitted(t, h)

	// Assert: the waits drawn, in order, each run's live output once.
	type drawn struct {
		reason  string
		holders int
		started int64
	}
	var waits []drawn
	clearedAfterWait := false
	h.feed.mu.Lock()
	for _, row := range h.feed.rows {
		run := row.Row.GetMergeTab().GetTestsRun()
		if run == nil || run.GetLive() == nil {
			continue
		}
		w := run.GetOutput().GetSeatWait()
		if w == nil {
			clearedAfterWait = clearedAfterWait || len(waits) > 0
			continue
		}
		reason := "memory"
		if w.GetCeiling() != nil {
			reason = "ceiling"
		}
		d := drawn{reason: reason, holders: len(w.GetHolders()), started: w.GetStartedAtMs()}
		if len(waits) == 0 || waits[len(waits)-1] != d {
			waits = append(waits, d)
		}
	}
	h.feed.mu.Unlock()
	if len(waits) != 2 || waits[0].reason != "ceiling" || waits[0].holders != 1 || waits[1].reason != "memory" || waits[1].holders != 2 {
		t.Fatalf("drawn waits = %+v, want the ceiling wait behind one holder, then the memory wait behind two", waits)
	}
	if waits[0].started != waits[1].started || waits[0].started == 0 {
		t.Fatalf("the waits began at %d and %d; want one wait, one start", waits[0].started, waits[1].started)
	}
	if !clearedAfterWait {
		t.Fatal("the seat wait was never cleared once the runner took its seat")
	}
}

func TestAnUnreadableSeatWaitLineIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	g := &gateRun{r: &run{o: h.o, ws: theWorkspace}, tracker: newSuiteTracker(h.o.nowMS, nil)}
	line := "[agent-repl-tests] " + seatwait.Marker + "waiting, reason=gremlins (x); holders=[]; available=1MiB wired=0MiB ceiling=1MiB floor=1MiB rank=0"

	// Act
	g.edge(line)

	// Assert
	recorded := false
	for _, rec := range h.logs.Records() {
		if rec.Operation == "daemon.merge.tests" && rec.Level == "error" && strings.Contains(fmt.Sprint(rec.Context["error"]), "gremlins") {
			recorded = true
		}
	}
	if !recorded || g.tracker.seatWait != nil {
		t.Fatalf("recorded %v, seat wait %v; want the line recorded at ERROR and no wait drawn", recorded, g.tracker.seatWait)
	}
}

// THE GATE NAMES ITS REQUESTING WORKSPACE TO ITS RUNNER, which writes the name
// into the RAM disk seat it holds, so a run waiting behind it names it.
func TestAGatesCommandNamesTheRequestingWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 1)

	// Act
	admitted(t, h)

	// Assert
	h.mu.Lock()
	defer h.mu.Unlock()
	if len(h.gateWorkspaces) == 0 || h.gateWorkspaces[0] != "ws-one" {
		t.Fatalf("the gate's commands named %v, want the requesting workspace ws-one", h.gateWorkspaces)
	}
}

// runnerUnavailable scripts a gate whose runner could not be built
// (bin/test-all.sh RUNNER_UNAVAILABLE), as the 2026-11-14 20:47:31 run of
// resolved-vendor-notices-clear printed it.
var runnerUnavailable = scriptedRun{Code: gateRunnerUnavailable, Output: "" +
	"go/src/crypto/tls/handshake_client.go:14:2: open go/src/crypto/internal/fips140/tls13/cast.go: too many open files in system\n" +
	"[agent-repl-tests] ERROR: building the test runner in /w/modules/app/agent-repl/testrun failed\n"}

// hostFaulted runs the head's gate to a runner that could not be built, and
// answers once the hold's pause has let the run go.
func hostFaulted(t *testing.T) *chain {
	t.Helper()
	c := newChain(t)
	c.runner.script(c.dirs[theWorkspace], runnerUnavailable)
	enqueue(t, c.h)
	if err := <-admitAsync(c.h, context.Background()); err != nil {
		t.Fatalf("pumpOnce: %v", err)
	}
	return c
}

func TestAGateWhoseRunnerCannotBeBuiltHoldsTheQueueInTheHostsName(t *testing.T) {
	// Arrange, Act.
	c := hostFaulted(t)

	// Assert.
	c.h.db.mu.Lock()
	pause := c.h.db.pauses[c.h.repoKey()]
	c.h.db.mu.Unlock()
	if pause == nil || pause.By.Kind != wsm.MergeQueuePauserHost || !strings.Contains(pause.By.Cause, "too many open files in system") || pause.ToLand {
		t.Fatalf("pause = %+v, want the host's pause naming the cause", pause)
	}
}

func TestAGateWhoseRunnerCannotBeBuiltSpendsNoFixingAttempt(t *testing.T) {
	// Arrange, Act.
	c := hostFaulted(t)

	// Assert.
	for _, f := range c.h.footer.all() {
		if f.Step == "fixing" || f.State == StateFailed {
			t.Fatalf("facts %+v: the host's fault was taken as the branch's", f)
		}
	}
	queued, err := c.h.db.MergeQueue(context.Background(), c.h.repoKey())
	if err != nil || len(queued) != 1 || queued[0].State != wsm.MergeAdmitted {
		t.Fatalf("queue = (%v, %v), want the merge still admitted in line", queued, err)
	}
}

func TestAGateWhoseRunnerCannotBeBuiltIsRecordedAtErrorNamingTheCause(t *testing.T) {
	// Arrange, Act.
	c := hostFaulted(t)

	// Assert.
	rec, ok := c.h.recordFor("error", "daemon.merge.tests")
	if !ok || rec.Context["verdict"] != "host_fault" || !strings.Contains(rec.Context["cause"].(string), "too many open files in system") ||
		!strings.Contains(rec.Context["cause"].(string), "building the test runner") {
		t.Fatalf("ERROR record = %+v (%v), want the host's fault naming its cause", rec, ok)
	}
}

func TestAGateTheHostHeldRunsAgainFromItsStartOnceTheQueueIsResumed(t *testing.T) {
	// Arrange.
	c := hostFaulted(t)

	// Act.
	if err := c.h.o.Unpause(context.Background(), nil); err != nil {
		t.Fatalf("Unpause: %v", err)
	}
	c.promote(t)

	// Assert.
	if ran := c.runner.ran(c.dirs[theWorkspace]); ran != 2 {
		t.Fatalf("gate ran %d times, want the faulted run and its rerun", ran)
	}
	if got := c.git.landedOwn(); len(got) != 1 {
		t.Fatalf("landings %v, want the merge landed once", got)
	}
}

func TestAGateWhoseRunnerCannotBeStartedHoldsTheQueueInTheHostsName(t *testing.T) {
	// Arrange.
	c := newChain(t)
	c.runner.script(c.dirs[theWorkspace], scriptedRun{Err: errors.New("fork/exec bash: too many open files")})
	enqueue(t, c.h)

	// Act.
	if err := <-admitAsync(c.h, context.Background()); err != nil {
		t.Fatalf("pumpOnce: %v", err)
	}

	// Assert.
	c.h.db.mu.Lock()
	pause := c.h.db.pauses[c.h.repoKey()]
	c.h.db.mu.Unlock()
	if pause == nil || pause.By.Kind != wsm.MergeQueuePauserHost || !strings.Contains(pause.By.Cause, "could not be started") {
		t.Fatalf("pause = %+v, want the host's pause naming the start's failure", pause)
	}
}

func TestAHoldThatCannotBeWrittenFailsTheMergeLoudly(t *testing.T) {
	// Arrange.
	c := newChain(t)
	c.runner.script(c.dirs[theWorkspace], runnerUnavailable)
	c.h.db.mu.Lock()
	c.h.db.pauseWriteErr = errors.New("db gone")
	c.h.db.mu.Unlock()
	enqueue(t, c.h)

	// Act.
	<-admitAsync(c.h, context.Background())

	// Assert.
	if !c.recorded("error", "daemon.merge.tests", "could not hold the queue for the host's fault") {
		t.Fatal("the hold's failure was not recorded at ERROR")
	}
	c.h.db.mu.Lock()
	defer c.h.db.mu.Unlock()
	if c.h.db.paused[c.h.repoKey()] {
		t.Fatal("a hold that could not be written left the queue paused")
	}
}

func TestRunnerUnavailableCauseNamesWhatTheRunnerHit(t *testing.T) {
	tests := []struct {
		name string
		tail string
		want string
	}{
		{name: "the descriptor table full", tail: runnerUnavailable.Output,
			want: "go/src/crypto/tls/handshake_client.go:14:2: open go/src/crypto/internal/fips140/tls13/cast.go: too many open files in system; [agent-repl-tests] ERROR: building the test runner in /w/modules/app/agent-repl/testrun failed"},
		{name: "no go on PATH", tail: "[agent-repl-tests] ERROR: go is not on PATH; the test runner (testrun) is a Go program\n",
			want: "[agent-repl-tests] ERROR: go is not on PATH; the test runner (testrun) is a Go program"},
		{name: "a tail naming nothing", tail: "\n", want: "the test runner could not be built or started (exit 75)"},
		{name: "only the last three lines", tail: "ERROR a\nERROR b\nERROR c\nERROR d\n", want: "ERROR b; ERROR c; ERROR d"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := runnerUnavailableCause(tt.tail)

			// Assert.
			if got != tt.want {
				t.Fatalf("cause = %q, want %q", got, tt.want)
			}
		})
	}
}

// branchConfigFails arranges a landing whose rebased branch's lifecycle
// config fails its read with ERR, while its target's reads as configured.
func branchConfigFails(t *testing.T, err error) *harness {
	t.Helper()
	h := newHarness(t)
	landing(h, 1)
	h.mu.Lock()
	h.configErrAt = map[string]error{h.sourceD: err}
	h.mu.Unlock()
	return h
}

func TestABranchConfigThisDaemonCannotReadFailsTheMergeBeforeItsGate(t *testing.T) {
	tests := []struct {
		name       string
		err        error
		wantDetail string
	}{
		{name: "a field this build does not read", err: &lifecycleconfig.InvalidError{Path: "/ws/.agent-repl/lifecycle.yaml", Detail: `unknown field "new_field"`},
			wantDetail: "cannot read (unknown field \"new_field\"); land the support for a new field first"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := branchConfigFails(t, tt.err)

			// Act.
			admitted(t, h)

			// Assert.
			if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "other" || !strings.Contains(got.Detail, tt.wantDetail) {
				t.Fatalf("facts = %+v, want the merge failed in other naming %q", got, tt.wantDetail)
			}
		})
	}
}

func TestABranchCarryingNoLifecycleConfigIsGatedAsUsual(t *testing.T) {
	// Arrange: the repository's config lives in its main checkout alone.
	h := branchConfigFails(t, &lifecycleconfig.MissingError{Path: "/ws/.agent-repl/lifecycle.yaml"})

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateMerged {
		t.Fatalf("facts = %+v, want the merge landed", got)
	}
}

func TestABranchConfigThisDaemonCannotReadStartsNoRunner(t *testing.T) {
	// Arrange.
	h := branchConfigFails(t, &lifecycleconfig.InvalidError{Path: "/ws/.agent-repl/lifecycle.yaml", Detail: "bad"})

	// Act.
	admitted(t, h)

	// Assert.
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if len(h.runner.argv) != 0 {
		t.Fatalf("the runner was started %d times, want none", len(h.runner.argv))
	}
}

func TestABranchConfigThisDaemonCannotReadIsRecordedAtWarn(t *testing.T) {
	// Arrange.
	h := branchConfigFails(t, &lifecycleconfig.InvalidError{Path: "/ws/.agent-repl/lifecycle.yaml", Detail: "bad"})

	// Act.
	admitted(t, h)

	// Assert.
	for _, rec := range h.logs.Records() {
		if rec.Operation == "daemon.merge.branch_config" && rec.Level == "warn" {
			if rec.Context["dir"] != h.sourceD || !strings.Contains(fmt.Sprint(rec.Context["error"]), "bad") {
				t.Fatalf("record context = %v, want the branch's dir and the read's error", rec.Context)
			}
			return
		}
	}
	t.Fatalf("no daemon.merge.branch_config warning among %v", h.logs.Records())
}

func TestABranchConfigReadThatFailsOtherwiseEndsTheMergeOnTheError(t *testing.T) {
	// Arrange.
	h := branchConfigFails(t, errors.New("permission denied"))

	// Act.
	admitted(t, h)

	// Assert: the run aborts on the read's error.
	if got := h.footer.last(); got.State != StateFailed || !strings.Contains(got.Detail, "permission denied") {
		t.Fatalf("facts = %+v, want the merge failed on the read's error", got)
	}
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if len(h.runner.argv) != 0 {
		t.Fatalf("the runner was started %d times, want none", len(h.runner.argv))
	}
}

func TestAGateWhoseWorkspaceNameCannotBeReadRunsNothing(t *testing.T) {
	// Arrange: the merging workspace's record is gone, so the runner's RAM
	// disk seat has no name to be written under.
	h := newHarness(t)
	r := failingTestsRun(t, h)
	h.git.changedErr = errors.New("git diff failed")
	round := r.openTab(context.Background(), TabTests)
	h.o.mu.Lock()
	h.o.takeHeadLocked(r)
	h.o.mu.Unlock()
	h.db.mu.Lock()
	delete(h.db.workspaces, theWorkspace)
	h.db.mu.Unlock()

	// Act.
	_, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert.
	if !errors.Is(err, wsm.ErrNotFound) {
		t.Fatalf("gate err = %v, want the name's read failure", err)
	}
	h.runner.mu.Lock()
	started := len(h.runner.argv)
	h.runner.mu.Unlock()
	if started != 0 {
		t.Fatalf("the runner was started %d times with no name for its seat, want none", started)
	}
	if !loggedLike(h, logLike{level: "error", op: "daemon.merge.tests", text: "could not read a workspace's name", context: map[string]string{"workspace": string(theWorkspace)}}) {
		t.Fatalf("no ERROR record names the unreadable workspace: %+v", h.logs.Records())
	}
}

// A GATE PROFILES ONLY WHEN ITS MERGE ASKED (wsm.MergeSource.ProfileGate),
// and says so.
func TestAGateProfilesOnlyWhenItsMergeAsked(t *testing.T) {
	for _, asked := range []bool{true, false} {
		t.Run(map[bool]string{true: "a merge asking for its gate profiled", false: "an ordinary merge"}[asked], func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.emacsRepo()
			h.landsCleanly("abc123def4567")
			h.gatePasses("daemon")
			if err := h.request(t, wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch, ProfileGate: asked}, RequestedByUser); err != nil {
				t.Fatalf("request: %v", err)
			}

			// Act.
			if err := h.admit(context.Background()); err != nil {
				t.Fatalf("the merge failed: %v", err)
			}

			// Assert.
			h.runner.mu.Lock()
			defer h.runner.mu.Unlock()
			if len(h.runner.argv) != 1 || slices.Contains(h.runner.argv[0], "--profile") != asked {
				t.Fatalf("runner argv = %v, want --profile %v", h.runner.argv, asked)
			}
			if got := gateRecords(h, "the merge's test gate profiles its units"); (got == 1) != asked {
				t.Fatalf("%d records of the profiled gate, want one exactly when asked", got)
			}
		})
	}
}

// noCheckpoint is the checkpoint of a gate's later tests rounds, for a test
// that does not read the merge's record.
func noCheckpoint(int) error { return nil }

// shimChange is a change selecting rule suites (repo-scans, shellcheck) and
// others (the shim's).
var shimChange = []string{"modules/app/agent-repl/agent-shim/claude/shim/src/x.ts"}

// phasedGateRun answers a run heading its queue, whose roster names the rule
// suites repo-scans and shellcheck, and whose branch changes PATHS.
func phasedGateRun(t *testing.T, h *harness, paths []string) *run {
	t.Helper()
	r := failingTestsRun(t, h)
	r.target = deployTarget{cfg: localMergeConfig()}
	h.mu.Lock()
	h.ruleSuites = []string{"repo-scans", "shellcheck"}
	h.mu.Unlock()
	h.git.changed = paths
	h.o.mu.Lock()
	h.o.takeHeadLocked(r)
	h.o.mu.Unlock()
	return r
}

// suitesOf answers the --suites value of each runner invocation.
func (h *harness) suitesOf() []string {
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	var out []string
	for _, argv := range h.runner.argv {
		if i := slices.Index(argv, "--suites"); i >= 0 && i+1 < len(argv) {
			out = append(out, argv[i+1])
		} else {
			out = append(out, "")
		}
	}
	return out
}

func TestRulesFirstSplitsTheRuleSuitesIntoTheirOwnPhase(t *testing.T) {
	rules := []string{"repo-scans", "shellcheck"}
	tests := []struct {
		name   string
		suites []string
		want   [][]string
	}{
		{name: "rule suites and others", suites: []string{"daemon", "repo-scans", "shim", "shellcheck"},
			want: [][]string{{"repo-scans", "shellcheck"}, {"daemon", "shim"}}},
		{name: "only rule suites", suites: []string{"repo-scans", "shellcheck"}, want: [][]string{{"repo-scans", "shellcheck"}}},
		{name: "no rule suite", suites: []string{"daemon", "shim"}, want: [][]string{{"daemon", "shim"}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			selection := SuiteSelection{Suites: tt.suites, Reason: "paths select them"}

			// Act
			phases := rulesFirst(selection, rules)

			// Assert
			var got [][]string
			for _, phase := range phases {
				got = append(got, phase.Suites)
				if phase.Full {
					t.Fatalf("phase %v is full, want its suites named", phase.Suites)
				}
			}
			if !slices.EqualFunc(got, tt.want, slices.Equal) {
				t.Fatalf("phases = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestRulesFirstNamesTheSuitesOfAFullSelectionInEachPhase(t *testing.T) {
	// Arrange
	selection := FullSelection("every suite runs")

	// Act
	phases := rulesFirst(selection, []string{"repo-scans"})

	// Assert
	if len(phases) != 2 || !slices.Equal(phases[0].Suites, []string{"repo-scans"}) || phases[1].Full || slices.Contains(phases[1].Suites, "repo-scans") {
		t.Fatalf("phases = %+v, want repo-scans alone first, then every other suite named", phases)
	}
}

// runPushes answers every push of a run's subtab, in order.
func runPushes(h *harness) []*frontendv1.FeedMergeTabTestsRun {
	h.feed.mu.Lock()
	defer h.feed.mu.Unlock()
	var out []*frontendv1.FeedMergeTabTestsRun
	for _, row := range h.feed.rows {
		if run := row.Row.GetMergeTab().GetTestsRun(); run != nil {
			out = append(out, run)
		}
	}
	return out
}

// standings answers RUN's suites as "name=standing", by name.
func standings(run *frontendv1.FeedMergeTabTestsRun) map[string]string {
	out := map[string]string{}
	for _, suite := range run.GetOutput().GetSuites() {
		out[suite.GetName()] = strings.TrimPrefix(suiteStanding(suite), suite.GetName()+"=")
		if suite.GetNotRun() != nil {
			out[suite.GetName()] = "not_run"
		}
	}
	return out
}

// gatedOnce runs one gate of shimChange in a new tests round, scripted by
// SCRIPT, and answers the run and its verdict.
func gatedOnce(t *testing.T, h *harness, script func()) (*run, tabRound, gateVerdict) {
	t.Helper()
	r := phasedGateRun(t, h, shimChange)
	script()
	round := r.openTestsRound(context.Background())
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)
	if err != nil {
		t.Fatalf("gate: %v", err)
	}
	return r, round, verdict
}

func passingPhases(h *harness) func() {
	return func() {
		h.gatePasses("repo-scans", "shellcheck")
		h.gatePasses("shim")
	}
}

func TestAGateRunsItsRuleSuitesFirstThenTheRestInTheSameRound(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r := phasedGateRun(t, h, shimChange)
	passingPhases(h)()
	first := r.openTestsRound(context.Background())
	var checkpoints []int

	// Act
	verdict, err := r.gatePhases(context.Background(), first, "tip", "head", func(phase int) error { checkpoints = append(checkpoints, phase); return nil })

	// Assert
	if err != nil || !verdict.result.Passed {
		t.Fatalf("gate = %+v, %v; want a pass", verdict, err)
	}
	if got := h.suitesOf(); len(got) != 2 || got[0] != "repo-scans,shellcheck" || strings.Contains(got[1], "repo-scans") || !strings.Contains(got[1], "shim") {
		t.Fatalf("runs = %v, want the rule suites alone, then the rest", got)
	}
	if !slices.Equal(checkpoints, []int{1}) || verdict.round != first.n || r.testsRound() != 1 {
		t.Fatalf("checkpoints = %v, verdict round = %d, rounds = %d; want phase 1 recorded in the one round", checkpoints, verdict.round, r.testsRound())
	}
}

func TestAGatesOneRunListsEverySuiteOfBothPhasesFromItsStart(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	gatedOnce(t, h, passingPhases(h))

	// Assert
	first := standings(runPushes(h)[0])
	if first["repo-scans"] != "waiting" || first["shellcheck"] != "waiting" || first["shim"] != "waiting" {
		t.Fatalf("first push = %v, want both phases' suites waiting", first)
	}
}

func TestAGatesOneRunSettlesOnceWithBothPhasesSuites(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	gatedOnce(t, h, passingPhases(h))

	// Assert: one settled push, the last, holding every phase's verdict.
	var settled []*frontendv1.FeedMergeTabTestsRun
	for _, run := range runPushes(h) {
		if run.GetSettled() != nil {
			settled = append(settled, run)
		}
	}
	if len(settled) != 1 || settled[0].GetSettled().GetSucceeded() == nil {
		t.Fatalf("settled pushes = %v, want one pass, never one between the phases", settled)
	}
	got := standings(settled[0])
	if got["repo-scans"] != "passed" || got["shellcheck"] != "passed" || got["shim"] != "passed" {
		t.Fatalf("suites = %v, want both phases' suites passed", got)
	}
}

func TestAGatesOneLogHoldsBothPhases(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, _, verdict := gatedOnce(t, h, passingPhases(h))

	// Assert
	body, err := os.ReadFile(verdict.result.ArchivePath)
	if err != nil || !strings.Contains(string(body), "repo-scans: passed") || !strings.Contains(string(body), "shim: passed") {
		t.Fatalf("log = %q, %v; want both phases' output", body, err)
	}
}

func TestAGateWhoseRuleSuitesFailDrawsTheRestAsNotRun(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	gatedOnce(t, h, func() { h.gateFails("repo-scans") })

	// Assert
	runs := runPushes(h)
	last := runs[len(runs)-1]
	if got := standings(last); last.GetSettled().GetFailed() == nil || got["repo-scans"] != "failed" || got["shim"] != "not_run" {
		t.Fatalf("run = %v %v, want it failed with the rest not run", last.GetSettled(), got)
	}
}

func TestAGateWhoseSecondPhaseFailsFailsTheOneRun(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	r, round, verdict := gatedOnce(t, h, func() {
		h.gatePasses("repo-scans", "shellcheck")
		h.gateFails("shim")
	})

	// Assert
	runs := runPushes(h)
	got := standings(runs[len(runs)-1])
	if verdict.result.Passed || verdict.round != round.n || !r.testsFailed || got["repo-scans"] != "passed" || got["shim"] != "failed" {
		t.Fatalf("verdict = %+v, failed = %v, suites = %v; want the one run failed on shim", verdict, r.testsFailed, got)
	}
	if failed := failedSuites(verdict.result.Suites); !slices.Equal(failed, []string{"shim"}) {
		t.Fatalf("failed suites = %v, want shim alone", failed)
	}
}

func TestARerunAfterAFailedGateOpensTheNextRun(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r, _, _ := gatedOnce(t, h, func() { h.gateFails("repo-scans") })

	// Act
	next := r.openTestsRound(context.Background())

	// Assert
	if next.n != 2 || r.testsFailed || !next.since.IsZero() {
		t.Fatalf("round = %+v, failed = %v; want a new second run", next, r.testsFailed)
	}
}

func TestAGateThatStartsOverWithoutAFailureKeepsItsRun(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r, first, _ := gatedOnce(t, h, passingPhases(h))

	// Act
	again := r.openTestsRound(context.Background())

	// Assert: the same round, its start kept, live again in the ledger.
	if again.n != first.n || !again.started.Equal(first.started) || again.since.IsZero() {
		t.Fatalf("round = %+v, want %+v reopened", again, first)
	}
	intervals := ledgerIntervals(h)
	if len(intervals) != 1 || intervals[0].EndedAt != nil {
		t.Fatalf("intervals = %+v, want the one tests interval live", intervals)
	}
}

func TestAGateThatStartsOverAddsToItsRunsLog(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r, _, _ := gatedOnce(t, h, passingPhases(h))
	h.gatePasses("repo-scans", "shellcheck")
	h.gatePasses("shim")
	round := r.openTestsRound(context.Background())
	if err := r.beginGateLog(round); err != nil {
		t.Fatalf("begin log: %v", err)
	}
	r.prog.GatePhase = 0

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert
	body, readErr := os.ReadFile(verdict.result.ArchivePath)
	if err != nil || readErr != nil || strings.Count(string(body), "shim: passed") != 2 {
		t.Fatalf("log = %q, %v, %v; want both gates' output", body, err, readErr)
	}
}

// resumedAtPhaseOne answers a run resumed in its gate's second phase, whose
// log holds BEFORE as the first phase's output.
func resumedAtPhaseOne(t *testing.T, h *harness, before string) (*run, tabRound) {
	t.Helper()
	r := phasedGateRun(t, h, shimChange)
	h.gatePasses("shim")
	round := r.openTestsRound(context.Background())
	if err := writeLog(h.o.testLog(r.lease.ID, round.n).path, before); err != nil {
		t.Fatalf("seed log: %v", err)
	}
	r.mu.Lock()
	r.prog.GatePhase = 1
	r.prog.GateLog = &gateLogDoc{Phase: int64(len(before))}
	r.mu.Unlock()
	return r, round
}

func TestAGateResumedInItsSecondPhaseRunsOnlyTheRestInTheLiveRound(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r, round := resumedAtPhaseOne(t, h, "[agent-repl-tests] repo-scans: passed in 3s\n[agent-repl-tests] shellcheck: passed in 3s\n")
	checkpoints := 0

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", func(int) error { checkpoints++; return nil })

	// Assert: the earlier phase's suites are read back from the log.
	if err != nil || !verdict.result.Passed || verdict.round != round.n || checkpoints != 0 {
		t.Fatalf("gate = %+v, %v, checkpoints %d; want a pass in the live round", verdict, err, checkpoints)
	}
	if got := h.suitesOf(); len(got) != 1 || strings.Contains(got[0], "repo-scans") {
		t.Fatalf("runs = %v, want one run of the rest", got)
	}
	runs := runPushes(h)
	if first, last := standings(runs[0]), standings(runs[len(runs)-1]); first["repo-scans"] != "passed" || last["shellcheck"] != "passed" || last["shim"] != "passed" {
		t.Fatalf("suites = %v then %v, want the rule suites passed throughout", first, last)
	}
}

func TestAGateResumedInItsFirstPhaseRunsBothInTheLiveRound(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r := phasedGateRun(t, h, shimChange)
	passingPhases(h)()
	round := r.openTestsRound(context.Background())
	r.prog.GateLog = &gateLogDoc{}
	if err := writeLog(h.o.testLog(r.lease.ID, round.n).path, "cut output\n"); err != nil {
		t.Fatalf("seed log: %v", err)
	}

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert: the cut attempt's output is replaced.
	body, readErr := os.ReadFile(verdict.result.ArchivePath)
	if err != nil || readErr != nil || verdict.round != round.n || len(h.suitesOf()) != 2 || strings.Contains(string(body), "cut output") {
		t.Fatalf("gate = %+v, %v, log = %q; want both phases run afresh", verdict, err, body)
	}
}

func TestAGateResumedWithoutItsEarlierPhasesLogRunsFromItsStart(t *testing.T) {
	// Arrange: the record names phase 1, and the log is gone.
	h := newHarness(t)
	r := phasedGateRun(t, h, shimChange)
	passingPhases(h)()
	round := r.openTestsRound(context.Background())
	r.prog.GatePhase = 1
	r.prog.GateLog = &gateLogDoc{Phase: 40}
	var checkpoints []int

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", func(phase int) error { checkpoints = append(checkpoints, phase); return nil })

	// Assert
	if err != nil || !verdict.result.Passed || verdict.round != round.n || !slices.Equal(checkpoints, []int{0, 1}) {
		t.Fatalf("gate = %+v, %v, checkpoints %v; want both phases in the live round", verdict, err, checkpoints)
	}
	gateRecord(t, h, "no longer holds the gate's earlier phase")
}

func TestAnEmptySelectionInAContinuedRunAddsToItsLog(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r, _, _ := gatedOnce(t, h, passingPhases(h))
	h.git.changed = nil
	round := r.openTestsRound(context.Background())
	if err := r.beginGateLog(round); err != nil {
		t.Fatalf("begin log: %v", err)
	}

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert
	body, readErr := os.ReadFile(verdict.result.ArchivePath)
	if err != nil || readErr != nil || !strings.Contains(string(body), "shim: passed") || !strings.Contains(string(body), "no suite selected") {
		t.Fatalf("log = %q, %v, %v; want the earlier gate and this one", body, err, readErr)
	}
}

func TestAReopenedRunIsTimedForItsOwnStretch(t *testing.T) {
	// Arrange: the run's first stretch closed an hour ago.
	h := newHarness(t)
	meter := &fakeMeter{}
	h.o.deps.Meter = meter
	r := phasedGateRun(t, h, shimChange)
	r.closeTab(context.Background(), r.openTestsRound(context.Background()), "succeeded")
	h.mu.Lock()
	h.now = h.now.Add(time.Hour)
	h.mu.Unlock()

	// Act
	r.closeTab(context.Background(), r.openTestsRound(context.Background()), "succeeded")

	// Assert
	if got := meter.roundTook; len(got) != 2 || got[1] >= time.Hour {
		t.Fatalf("round times = %v, want the second stretch alone", got)
	}
}

func TestACutGateListsItsUnstartedSuitesAsNotRun(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r := phasedGateRun(t, h, shimChange)
	g := r.newGateRun(r.openTestsRound(context.Background()), h.clock(), []string{"shim"})

	// Act
	err := g.unrun(context.Background(), errors.New("boom"))

	// Assert
	runs := runPushes(h)
	if got := standings(runs[len(runs)-1]); err == nil || got["shim"] != "not_run" {
		t.Fatalf("suites = %v, %v; want shim not run", got, err)
	}
}

func TestTheRecordKeepsTheRunAGateGoesOnIn(t *testing.T) {
	tests := []struct {
		name   string
		failed bool
		want   int
	}{
		{name: "after a pass the run goes on", want: 1},
		{name: "after a failure a new run opens", failed: true, want: 2},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			r := phasedGateRun(t, h, shimChange)
			r.openTestsRound(context.Background())
			r.testsFailed = tt.failed
			if err := r.checkpoint(context.Background(), TabTests, nil); err != nil {
				t.Fatalf("checkpoint: %v", err)
			}
			resumed := ledgeredRun(t, h)
			resumed.restoreFrom(r.prog)

			// Act
			next := resumed.openTestsRound(context.Background())

			// Assert
			if next.n != tt.want {
				t.Fatalf("round = %+v, want run %d", next, tt.want)
			}
		})
	}
}

func TestAGateWhoseRuleSuitesFailRunsNoOtherSuite(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r := phasedGateRun(t, h, shimChange)
	h.gateFails("repo-scans")
	round := r.openTab(context.Background(), TabTests)

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert
	if err != nil || verdict.result.Passed || verdict.broken != "" || verdict.round != round.n {
		t.Fatalf("gate = %+v, %v; want the rule suites' failure in the first round", verdict, err)
	}
	if got := h.suitesOf(); len(got) != 1 || got[0] != "repo-scans,shellcheck" {
		t.Fatalf("runs = %v, want the rule suites alone", got)
	}
	rec := gateRecord(t, h, "the merge's rule suites did not pass")
	if rec["rule_suites"] != "repo-scans,shellcheck" || !strings.Contains(fmt.Sprint(rec["not_run"]), "shim") {
		t.Fatalf("record = %v, want the rule suites and the suites not run", rec)
	}
}

func TestAGateSelectingOnlyRuleSuitesRunsThemOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	r := phasedGateRun(t, h, []string{"modules/app/agent-repl/daemon/reposcans/scan_test.go"})
	h.gatePasses("repo-scans")
	round := r.openTab(context.Background(), TabTests)

	// Act
	verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert
	if err != nil || !verdict.result.Passed {
		t.Fatalf("gate = %+v, %v; want a pass", verdict, err)
	}
	if got := h.suitesOf(); len(got) != 1 || got[0] != "repo-scans" {
		t.Fatalf("runs = %v, want one run holding the selection", got)
	}
}

func TestAnAgentsMergeRequestStartsNoTestRun(t *testing.T) {
	// Arrange: the roster names rule suites, which the queued merge's gate
	// runs; asking for the merge runs nothing.
	h := newHarness(t)
	h.mu.Lock()
	h.config = localMergeConfig()
	h.config.GetPreDeploy().GetLocalMerge().VersionTag = nil
	h.ruleSuites = []string{"repo-scans", "shellcheck"}
	h.mu.Unlock()

	// Act
	err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: ownBranch, By: RequestedByAgent, Asker: theWorkspace})

	// Assert
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	h.tests.mu.Lock()
	starts := len(h.tests.starts)
	h.tests.mu.Unlock()
	if starts != 0 {
		t.Fatalf("test service runs = %d, want none before the merge is queued", starts)
	}
	if state, ok := h.entryState(); !ok || state != wsm.MergeRequested {
		t.Fatalf("queue entry = %v, %v; want the merge recorded at once", state, ok)
	}
}

// TestRulesFirstSplitsAFullSelectionIntoPhasesAFullRunRuns covers the gate's
// two phases of a full selection: the rule suites, then the rest, which the
// gate names with --suites. Neither phase may name a suite a full run does not
// run, because the runner refuses a named coverage-only suite outside a
// coverage run and the rest round then ran nothing.
func TestRulesFirstSplitsAFullSelectionIntoPhasesAFullRunRuns(t *testing.T) {
	// Arrange.
	rules := roster.RuleSuites()
	selection := FullSelection("the paths could not be read")

	// Act.
	phases := rulesFirst(selection, rules)

	// Assert.
	if len(phases) != 2 {
		t.Fatalf("phases = %d, want the rule suites then the rest", len(phases))
	}
	for i, phase := range phases {
		for _, suite := range phase.Suites {
			s, ok := roster.Lookup(suite)
			if !ok || s.Runs != roster.RunsAlways {
				t.Fatalf("phase %d names %q, which a full run does not run", i, suite)
			}
		}
	}
	for _, suite := range phases[0].Suites {
		if !slices.Contains(rules, suite) {
			t.Fatalf("the first phase names %q, which is no rule suite", suite)
		}
	}
	var rest []string
	for _, suite := range FullRunSuites {
		if !slices.Contains(rules, suite) {
			rest = append(rest, suite)
		}
	}
	if strings.Join(phases[1].Suites, ",") != strings.Join(rest, ",") {
		t.Fatalf("the rest phase = %v, want every full-run suite that is no rule %v", phases[1].Suites, rest)
	}
}

// metricsArgs answers the AGENT_REPL_TEST_METRICS_* settings of each runner
// invocation, in order, as KEY=value strings.
func (h *harness) metricsArgs() [][]string {
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	var out [][]string
	for _, argv := range h.runner.argv {
		var args []string
		for _, a := range argv {
			if strings.HasPrefix(a, "AGENT_REPL_TEST_METRICS_") {
				args = append(args, a)
			}
		}
		out = append(out, args)
	}
	return out
}

func TestAGatesRunsNameTheMergeEntryAndTheirKind(t *testing.T) {
	tests := []struct {
		name      string
		attempt   int
		wantGates []string
		wantRoot  bool
		noMetrics bool
	}{
		{name: "the rule suites run first and the main run follows", wantGates: []string{"rules", "main"}},
		{name: "every run after a fixing attempt is a rerun", attempt: 1, wantGates: []string{"rerun", "rerun"}},
		{name: "a daemon recording no metrics names no entry", noMetrics: true, wantGates: []string{"", ""}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			if !tt.noMetrics {
				h.metricsRoot = "/m"
			}
			h.o.deps.TestMetricsRoot = h.metricsRoot
			r := phasedGateRun(t, h, shimChange)
			h.gatePasses("repo-scans,shellcheck")
			h.gatePasses("shim")
			r.mu.Lock()
			r.prog.FixAttempt = tt.attempt
			r.mu.Unlock()
			round := r.openTab(context.Background(), TabTests)

			// Act.
			verdict, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

			// Assert.
			if err != nil || !verdict.result.Passed {
				t.Fatalf("gate = %+v, %v; want a pass", verdict, err)
			}
			got := h.metricsArgs()
			if len(got) != len(tt.wantGates) {
				t.Fatalf("runs = %v, want %d", got, len(tt.wantGates))
			}
			for i, args := range got {
				if tt.wantGates[i] == "" {
					if len(args) != 0 {
						t.Fatalf("run %d settings = %v, want none", i, args)
					}
					continue
				}
				want := []string{
					"AGENT_REPL_TEST_METRICS_ROOT=/m", "AGENT_REPL_TEST_METRICS_TRIGGER=merge_queue",
					"AGENT_REPL_TEST_METRICS_MERGE=" + string(r.lease.ID),
					"AGENT_REPL_TEST_METRICS_WORKSPACE=" + h.gateWorkspaces[0],
					"AGENT_REPL_TEST_METRICS_GATE=" + tt.wantGates[i],
				}
				if !slices.Equal(args, want) {
					t.Fatalf("run %d settings = %v, want %v", i, args, want)
				}
			}
		})
	}
}

func TestTheStartedGateRunsRecordNamesTheMergeEntry(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := phasedGateRun(t, h, shimChange)
	h.gatePasses("repo-scans,shellcheck")
	h.gatePasses("shim")
	round := r.openTab(context.Background(), TabTests)

	// Act.
	_, err := r.gatePhases(context.Background(), round, "tip", "head", noCheckpoint)

	// Assert.
	if err != nil {
		t.Fatalf("gate: %v", err)
	}
	rec, ok := serviceRecord(h, "info", "started the gate's run on the test service")
	if !ok || rec.Context["merge"] != string(r.lease.ID) || rec.Context["workspace_name"] != h.gateWorkspaces[0] || rec.Context["gate"] != GateRules {
		t.Fatalf("record = %+v (%v), want the first run's merge, workspace name and gate", rec, ok)
	}
}
