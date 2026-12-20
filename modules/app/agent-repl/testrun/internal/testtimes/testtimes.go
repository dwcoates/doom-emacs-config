// Package testtimes is every individual test's time in a run, read off the
// output of the runner that ran it, and pushed to the always-on metrics store
// when the run ends.
//
// Each test is as fine as its runner reports out of the box: every `go test`
// test and subtest (its -v result line), every ERT test (its batch result
// line), every vitest test (testrun/vitest/items-reporter.mjs's tests file),
// and every harness group (its TESTRUN-ITEM line). A test's outcome is its
// own where the runner says it (pass, fail, skip), and its unit's otherwise.
//
// THE PUSH IS THE MERGE QUEUE'S. A run pushes only when the environment names
// a metrics root and a trigger (EnvRoot, EnvTrigger), which only the merge
// queue's gate sets (daemon/internal/merge gateArgv). The runner takes both
// out of its own environment before any unit starts, so a test that runs the
// runner again never pushes into the owner's store.
package testtimes

import (
	"bytes"
	"context"
	"encoding/json"
	"fmt"
	"maps"
	"math"
	"net/http"
	"os"
	"regexp"
	"slices"
	"sort"
	"strconv"
	"strings"
	"time"

	"agentrepl/logging/metrics/storeimport"
	"agentrepl/testrun/internal/gotest"
)

// The environment the merge queue's gate names the push with.
const (
	EnvRoot    = "AGENT_REPL_TEST_METRICS_ROOT"
	EnvTrigger = "AGENT_REPL_TEST_METRICS_TRIGGER"
	// EnvMerge, EnvWorkspace and EnvGate name the merge a gate's run belongs
	// to: its lease ID, its workspace's name, and which of the merge's runs
	// this is. The merge queue's gate names all three or none.
	EnvMerge     = "AGENT_REPL_TEST_METRICS_MERGE"
	EnvWorkspace = "AGENT_REPL_TEST_METRICS_WORKSPACE"
	EnvGate      = "AGENT_REPL_TEST_METRICS_GATE"
)

// SeriesName is the gauge every test's time lands in, one sample per run.
const SeriesName = "agentrepl_test_seconds"

// CPUSeriesName is the gauge every test's CPU lands in, one sample per run,
// labeled as SeriesName (AttributeCPU says how a test's share is measured).
const CPUSeriesName = "agentrepl_test_cpu_seconds"

// ProcessesSeriesName is the gauge every test's share of the processes its
// unit started lands in, beside its CPU (AttributeCPU).
const ProcessesSeriesName = "agentrepl_test_processes_started"

// ProgramCPUSeriesName is the gauge every test's CPU by program lands in
// (Test.Programs), labeled as SeriesName and with the program (Program).
const ProgramCPUSeriesName = "agentrepl_test_program_cpu_seconds"

// LogRecordsSeriesName is the gauge every test's counted log records land in,
// for the tests whose harness counts them (Test.LogRecords).
const LogRecordsSeriesName = "agentrepl_test_log_records"

// SuiteSeriesName is the gauge every suite's slot time lands in, one sample
// per run.
const SuiteSeriesName = "agentrepl_test_suite_seconds"

// The gauges every unit's resource use lands in, one sample per run each: a
// unit is one process (a chunk of tests, a build, a harness group), the
// finest grain the kernel accounts resources at.
const (
	UnitWallSeriesName        = "agentrepl_test_unit_wall_seconds"
	UnitCPUSeriesName         = "agentrepl_test_unit_cpu_seconds"
	UnitMaxRSSSeriesName      = "agentrepl_test_unit_max_rss_bytes"
	UnitBlockReadsSeriesName  = "agentrepl_test_unit_block_reads"
	UnitBlockWritesSeriesName = "agentrepl_test_unit_block_writes"
	// UnitProgramCPUSeriesName is the unit's CPU by program (Unit.Programs),
	// one sample per program the unit's tree ran.
	UnitProgramCPUSeriesName = "agentrepl_test_unit_program_cpu_seconds"
	// UnitPhaseCPUSeriesName is the CPU the unit's harness told apart by
	// phase (Unit.Phases, testenv.PhasesOut), one sample per phase it
	// recorded.
	UnitPhaseCPUSeriesName = "agentrepl_test_unit_phase_cpu_seconds"
)

// CompletionToAdmissionSeriesName is the gauge the time from a unit's
// completion to the governor's next admission of any unit lands in, one
// sample per run for each unit that completed while a unit waited
// (Unit.CompletionGap), labeled as the unit series and with the admitted
// unit's suite (admitted_suite; AnotherRun for another run's unit).
const CompletionToAdmissionSeriesName = "agentrepl_test_completion_to_admission_seconds"

// AnotherRun is the admitted_suite of a unit another run on the host holds.
const AnotherRun = "(another run)"

// The gauges a unit's admission by the CPU governor lands in, one sample per
// run each (Unit.Admission; cores.Summarize measures them).
const (
	// UnitAdmissionWaitSeriesName is from the unit's ask for core seats to
	// its admission.
	UnitAdmissionWaitSeriesName = "agentrepl_test_unit_admission_wait_seconds"
	// UnitAdmissionIdleGapSeriesName is from the last unit end during the
	// wait to the admission; no sample when no unit ended during it.
	UnitAdmissionIdleGapSeriesName = "agentrepl_test_unit_admission_idle_gap_seconds"
	// UnitAdmissionHoldsSeriesName counts the governor's decisions that held
	// the waiting unit back, labeled with each reason (cores.HoldReason).
	UnitAdmissionHoldsSeriesName = "agentrepl_test_unit_admission_holds"
	// UnitAdmissionHeldSeriesName is how long each reason held it.
	UnitAdmissionHeldSeriesName = "agentrepl_test_unit_admission_held_seconds"
)

// The gauges every CPU governor decision over the run's window lands in, one
// sample per decision stamped at its beginning (Report.Decisions), and the
// count of the window's decisions by cause, one sample per run. Every label
// set is bounded: the cause, the limits' name, a load's part, a bound and a
// hold's reason.
const (
	// GovernorDecisionSeriesName is how long each decision took, its reads
	// included, labeled with its cause.
	GovernorDecisionSeriesName = "agentrepl_test_governor_decision_seconds"
	// GovernorIntervalSeriesName is the time since the decision before,
	// labeled with its cause; no sample for a governor's first.
	GovernorIntervalSeriesName = "agentrepl_test_governor_decision_interval_seconds"
	// GovernorLoadSeriesName is the load each measured decision decided on,
	// labeled with its part (LoadParts).
	GovernorLoadSeriesName = "agentrepl_test_governor_load_cores"
	// GovernorLimitSeriesName is the limits in force, labeled with the
	// bound (target or ceiling) and the limits' name.
	GovernorLimitSeriesName = "agentrepl_test_governor_limit_cores"
	// GovernorWaitingSeriesName is how many units waited at each decision.
	GovernorWaitingSeriesName = "agentrepl_test_governor_waiting_units"
	// GovernorAdmittedSeriesName is how many each decision admitted.
	GovernorAdmittedSeriesName = "agentrepl_test_governor_admitted_units"
	// GovernorHeldSeriesName is how many waiting units each decision held
	// back, labeled with the reason; no sample for a reason holding none.
	GovernorHeldSeriesName = "agentrepl_test_governor_held_units"
	// GovernorDecisionsSeriesName is how many decisions the run's window
	// held, labeled with their cause, one sample per run.
	GovernorDecisionsSeriesName = "agentrepl_test_governor_decisions"
)

// Decision is one CPU governor decision (cores.JournalEntry), in seconds and
// cores.
type Decision struct {
	At       time.Time
	Cause    string
	Took     float64
	Since    float64
	HasSince bool
	Measured bool
	// Host, Tests, Ramp and Other are the load's parts in cores.
	Host, Tests, Ramp, Other float64
	Limits                   string
	Target, Ceiling          float64
	Waiting, Admitted        int
	// Held is how many waiting units it held back, by reason.
	Held map[string]int
}

// RunIdleCapacitySeriesName is the gauge a run's idle capacity lands in: how
// long any of its units waited while the tests' measured cores were under
// their target (Run.IdleCapacitySeconds), labeled as RunSeriesName.
const RunIdleCapacitySeriesName = "agentrepl_test_run_idle_capacity_seconds"

// RunCPUSeriesName is the gauge a run's CPU lands in: the sum of its units'
// CPU, labeled as RunSeriesName.
const RunCPUSeriesName = "agentrepl_test_run_cpu_seconds"

// RunSeriesName is the gauge a whole run's wall time lands in, from its
// first unit's start to its last unit's end, one sample per run;
// RunPredictedSeriesName the plan's predicted makespan beside it.
const (
	RunSeriesName          = "agentrepl_test_run_seconds"
	RunPredictedSeriesName = "agentrepl_test_run_predicted_seconds"
)

// SuiteUnitsSeriesName is the gauge every suite's unit count lands in, one
// sample per run for each state: "run" (units that ran, each a process) and
// "reused" (units a pass record let the run skip). Batching trades these:
// larger batches start fewer processes and reuse less after a change.
const SuiteUnitsSeriesName = "agentrepl_test_suite_units"

// The unit states SuiteUnitsSeriesName is labeled with.
const (
	UnitsRun    = "run"
	UnitsReused = "reused"
)

// The outcomes a test is labeled with.
const (
	Pass = "pass"
	Fail = "fail"
	Skip = "skip"
)

// Test is one test's time in a run.
type Test struct {
	Suite   string
	Name    string
	Outcome string
	// File is the batch member the test is defined in, where its runner
	// says (a vitest or ERT batch), "" elsewhere.
	File    string
	Seconds float64
	// Start is when the test's own clock started, where its runner says
	// (zero where it does not); it ran from Start for Seconds.
	Start time.Time
	// CPU is the CPU seconds AttributeCPU gave the test, when HasCPU.
	CPU    float64
	HasCPU bool
	// Processes is the test's share of the processes its unit's tree started
	// (AttributeCPU), when HasCPU.
	Processes float64
	// Programs is the test's CPU by program label (Program), when HasCPU.
	Programs map[string]float64
	// LogRecords is the log records the test's harness counted its
	// production processes writing (testenv.CountLogRecords), when
	// HasLogRecords.
	LogRecords    int
	HasLogRecords bool
}

// Suite is one suite's time in a run.
type Suite struct {
	Name    string
	Outcome string
	Seconds float64
	// Batching names the suite's own file batching (roster.Batching.Label),
	// or Unbatched.
	Batching string
}

// Unbatched is the batching label of a suite whose files are not batched.
const Unbatched = "unbatched"

// Unit is one unit's resource use in a run.
type Unit struct {
	Suite   string
	ID      string
	Outcome string
	// Wall and CPU are seconds.
	Wall, CPU float64
	// MaxRSSBytes is the largest resident set of the unit's process or any
	// one descendant it reaped.
	MaxRSSBytes int64
	// BlockReads and BlockWrites are block I/O operations to storage.
	BlockReads, BlockWrites int64
	// Programs is the unit's CPU by program label (UnitPrograms); nil where
	// the run did not measure its tree.
	Programs map[string]float64
	// Phases is the CPU its harness told apart by phase (testenv.ReadPhases);
	// nil where it recorded none.
	Phases map[string]float64
	// Admission is how the CPU governor admitted the unit; nil for a unit
	// the run's core seats never admitted.
	Admission *Admission
	// CompletionGap is the time from the unit's completion to the next
	// admission; nil when nothing waited as it completed.
	CompletionGap *CompletionGap
}

// CompletionGap is the time from a unit's completion to the next admission,
// and the admitted unit's suite.
type CompletionGap struct {
	Seconds       float64
	AdmittedSuite string
}

// Admission is one unit's admission, in seconds (cores.UnitAdmission).
type Admission struct {
	Wait float64
	// IdleGap is set when HasIdleGap.
	IdleGap    float64
	HasIdleGap bool
	// Holds and Held are by reason.
	Holds map[string]int
	Held  map[string]float64
}

// Run is a whole run's time: its wall time, its plan's prediction, and
// whether every suite passed.
type Run struct {
	Seconds, PredictedSeconds float64
	Outcome                   string
	// IdleCapacitySeconds is how long any of the run's units waited while
	// the tests' measured cores were under their target.
	IdleCapacitySeconds float64
	// Merge, Workspace and Gate identify the merge entry whose gate ran the
	// run (Target's): the run-level series carry them as labels. All empty
	// for a run no merge's gate started.
	Merge, Workspace, Gate string
}

// SuiteUnits is how many of a suite's units a run ran and reused.
type SuiteUnits struct {
	Suite       string
	Run, Reused int
	// Batching is the suite's own, as Suite.Batching.
	Batching string
}

// Report is everything one run pushes. Batching names the file batching the
// run's suites were cut under (suites.BatchingLabel); it labels the run, suite
// and unit-count series so runs under different batch sizes compare.
type Report struct {
	// Decisions are the CPU governor's over the run's window.
	Decisions  []Decision
	Tests      []Test
	Suites     []Suite
	Units      []Unit
	Run        *Run
	SuiteUnits []SuiteUnits
	Batching   string
}

// Target is where a run pushes and what ran it.
type Target struct {
	Root    string
	Trigger string
	// Merge, Workspace and Gate identify the merge entry whose gate started
	// the run: its lease ID, its workspace's name, and the gate run's kind
	// (the daemon's merge.GateRules, GateMain or GateRerun). All empty for a
	// run no merge's gate started.
	Merge, Workspace, Gate string
}

// TakeTarget reads the push's target from the environment and removes both
// variables from it, so no unit inherits them. Neither set is no push (a
// zero Target); one without the other is a gate that broke its contract.
func TakeTarget() (Target, error) {
	root, hasRoot := os.LookupEnv(EnvRoot)
	trigger, hasTrigger := os.LookupEnv(EnvTrigger)
	merge, hasMerge := os.LookupEnv(EnvMerge)
	workspace, hasWorkspace := os.LookupEnv(EnvWorkspace)
	gate, hasGate := os.LookupEnv(EnvGate)
	for _, name := range []string{EnvRoot, EnvTrigger, EnvMerge, EnvWorkspace, EnvGate} {
		if err := os.Unsetenv(name); err != nil {
			return Target{}, fmt.Errorf("testtimes: unset %s: %w", name, err)
		}
	}
	if hasMerge || hasWorkspace || hasGate {
		if merge == "" || workspace == "" || gate == "" {
			return Target{}, fmt.Errorf("testtimes: %s=%q, %s=%q and %s=%q: a merge's identity names all three or none", EnvMerge, merge, EnvWorkspace, workspace, EnvGate, gate)
		}
		if !hasRoot {
			return Target{}, fmt.Errorf("testtimes: %s names a merge but %s names no push", EnvMerge, EnvRoot)
		}
	}
	switch {
	case !hasRoot && !hasTrigger:
		return Target{}, nil
	case root == "" || trigger == "":
		return Target{}, fmt.Errorf("testtimes: %s=%q and %s=%q: a push names both or neither", EnvRoot, root, EnvTrigger, trigger)
	}
	return Target{Root: root, Trigger: trigger, Merge: merge, Workspace: workspace, Gate: gate}, nil
}

// Enabled reports whether the run pushes.
func (t Target) Enabled() bool { return t.Root != "" }

// WithLogRecords gives each of a Go package PKG's tests the log records its
// harness counted (testenv.ReadLogRecords, by test name as `go test` names
// it). A count naming no test the unit reported is an error: the harness and
// the runner disagree about what ran.
func WithLogRecords(tests []Test, pkg string, counts map[string]int) error {
	byName := make(map[string]int, len(tests))
	for i, t := range tests {
		byName[t.Name] = i
	}
	var unknown []string
	for name, n := range counts {
		i, ok := byName[pkg+"."+name]
		if !ok {
			unknown = append(unknown, name)
			continue
		}
		tests[i].LogRecords, tests[i].HasLogRecords = n, true
	}
	if len(unknown) > 0 {
		sort.Strings(unknown)
		return fmt.Errorf("testtimes: log records were counted for tests the unit did not report: %s", strings.Join(unknown, ", "))
	}
	return nil
}

// goOutcomes maps a go result word to its outcome.
var goOutcomes = map[string]string{"PASS": Pass, "FAIL": Fail, "SKIP": Skip}

// StartMarker opens the line a unit's runner writes as each test's clock
// starts: "TESTRUN-TEST-START <unix seconds> <test name>". `testrun
// exec-test` writes one at each `=== RUN` and `=== CONT` of a Go test binary
// (gobuild.ExecTest), and the ERT driver one as each test starts
// (testrun/ert/driver.el); a test's latest one before its result is its Start.
const StartMarker = "TESTRUN-TEST-START"

// startLine is a StartMarker line: its unix seconds and test name.
var startLine = regexp.MustCompile(`^` + StartMarker + ` ([0-9]+(?:\.[0-9]+)?) (\S+)$`)

// StartLine is the StartMarker line saying NAME's clock started AT.
func StartLine(at time.Time, name string) string {
	return fmt.Sprintf("%s %d.%09d %s", StartMarker, at.Unix(), at.Nanosecond(), name)
}

// startOf reads LINE as a StartMarker line: its test's name and start.
func startOf(line string) (string, time.Time, bool, error) {
	m := startLine.FindStringSubmatch(strings.TrimRight(line, "\r"))
	if m == nil {
		return "", time.Time{}, false, nil
	}
	whole, frac, _ := strings.Cut(m[1], ".")
	sec, err := strconv.ParseInt(whole, 10, 64)
	if err != nil {
		return "", time.Time{}, false, fmt.Errorf("testtimes: unreadable start in %q: %w", line, err)
	}
	nanos := int64(0)
	if frac != "" {
		frac = (frac + "000000000")[:9]
		if nanos, err = strconv.ParseInt(frac, 10, 64); err != nil {
			return "", time.Time{}, false, fmt.Errorf("testtimes: unreadable start in %q: %w", line, err)
		}
	}
	return m[2], time.Unix(sec, nanos), true, nil
}

// ParseGo reads every test and subtest result line of a `go test -v` run of
// package PKG, each named "<PKG>.<TestName>[/<subtest>...]", and its Start
// from the StartMarker lines `testrun exec-test` wrote.
func ParseGo(suite, pkg string, out []byte) ([]Test, error) {
	var tests []Test
	starts := map[string]time.Time{}
	for line := range strings.SplitSeq(string(out), "\n") {
		name, at, ok, err := startOf(line)
		if err != nil {
			return nil, err
		}
		if ok {
			starts[name] = at
			continue
		}
		m := gotest.ResultLine.FindStringSubmatch(line)
		if m == nil {
			continue
		}
		secs, err := strconv.ParseFloat(m[3], 64)
		if err != nil {
			return nil, fmt.Errorf("testtimes: unreadable seconds in %q: %w", line, err)
		}
		tests = append(tests, Test{Suite: suite, Name: pkg + "." + m[2], Outcome: goOutcomes[m[1]], Seconds: secs, Start: starts[m[2]]})
	}
	return tests, nil
}

// ertResultLine is an ERT batch result line: its outcome word, name and
// seconds ("   passed  3/13  agent-repl-test-x (0.000231 sec)").
var ertResultLine = regexp.MustCompile(`^\s*(passed|FAILED|skipped)\s+\d+/\d+\s+(\S+)\s+\(([0-9.]+) sec\)`)

// ertOutcomes maps an ERT result word to its outcome.
var ertOutcomes = map[string]string{"passed": Pass, "FAILED": Fail, "skipped": Skip}

// ItemMarker opens the line a batch's runner writes as each of its files
// ends: "TESTRUN-ITEM <file> <seconds>" (suites.ParseItemLines).
const ItemMarker = "TESTRUN-ITEM"

// ParseERT reads every test result line of an ERT batch run, its Start from
// the StartMarker lines the driver wrote, and its File from the ItemMarker
// line that follows it: the driver runs the batch's files one at a time and
// ends each with that line (testrun/ert/driver.el). A result no ItemMarker
// line follows is of a file that never ended, and names no file.
func ParseERT(suite string, out []byte) ([]Test, error) {
	var tests []Test
	starts := map[string]time.Time{}
	fileless := 0
	for line := range strings.SplitSeq(string(out), "\n") {
		name, at, ok, err := startOf(line)
		if err != nil {
			return nil, err
		}
		if ok {
			starts[name] = at
			continue
		}
		if rest, ok := strings.CutPrefix(line, ItemMarker+" "); ok {
			file, _, _ := strings.Cut(rest, " ")
			for i := fileless; i < len(tests); i++ {
				tests[i].File = file
			}
			fileless = len(tests)
			continue
		}
		m := ertResultLine.FindStringSubmatch(line)
		if m == nil {
			continue
		}
		secs, err := strconv.ParseFloat(m[3], 64)
		if err != nil {
			return nil, fmt.Errorf("testtimes: unreadable seconds in %q: %w", line, err)
		}
		tests = append(tests, Test{Suite: suite, Name: m[2], Outcome: ertOutcomes[m[1]], Seconds: secs, Start: starts[m[2]]})
	}
	return tests, nil
}

// vitestTest is one entry of items-reporter.mjs's tests file.
type vitestTest struct {
	File    string  `json:"file"`
	Name    string  `json:"name"`
	State   string  `json:"state"`
	Seconds float64 `json:"seconds"`
	// Start is the unix seconds the test started at; absent for a test that
	// never ran (skipped, todo).
	Start float64 `json:"start"`
}

// vitestOutcomes maps a vitest task state to its outcome.
var vitestOutcomes = map[string]string{"pass": Pass, "fail": Fail, "skip": Skip, "todo": Skip}

// VitestTestsEnv names the tests file items-reporter.mjs writes.
const VitestTestsEnv = "AGENT_REPL_TESTRUN_TESTS"

// ParseVitest reads items-reporter.mjs's tests file at PATH, each test named
// "<file relative to DIR> > <its suites and name>".
func ParseVitest(suite, path, dir string) ([]Test, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, fmt.Errorf("testtimes: read the chunk's tests file: %w", err)
	}
	var raw []vitestTest
	if err := json.Unmarshal(data, &raw); err != nil {
		return nil, fmt.Errorf("testtimes: %s is not an items-reporter tests file: %w", path, err)
	}
	tests := make([]Test, 0, len(raw))
	for _, r := range raw {
		outcome, ok := vitestOutcomes[r.State]
		if !ok || r.Seconds < 0 {
			return nil, fmt.Errorf("testtimes: %s holds %q in state %q taking %v seconds", path, r.Name, r.State, r.Seconds)
		}
		file := strings.TrimPrefix(strings.TrimPrefix(r.File, dir), "/")
		var start time.Time
		if r.Start > 0 {
			// To the microsecond: vitest's own start is in milliseconds, and a
			// float's nanoseconds of a unix instant are not exact.
			start = time.UnixMicro(int64(math.Round(r.Start * 1e6)))
		}
		tests = append(tests, Test{Suite: suite, Name: file + " > " + r.Name, Outcome: outcome, File: file, Seconds: r.Seconds, Start: start})
	}
	return tests, nil
}

// OfItems turns a unit's item timings (a harness group's) into tests, each
// with the unit's OUTCOME.
func OfItems(suite string, items map[string]float64, outcome string) []Test {
	tests := make([]Test, 0, len(items))
	for name, secs := range items {
		tests = append(tests, Test{Suite: suite, Name: name, Outcome: outcome, Seconds: secs})
	}
	sort.Slice(tests, func(i, j int) bool { return tests[i].Name < tests[j].Name })
	return tests
}

// num formats V as a Prometheus text exposition sample value.
func num(v float64) string { return strconv.FormatFloat(v, 'g', -1, 64) }

// labelValue escapes V for a Prometheus text exposition label value.
func labelValue(v string) string {
	r := strings.NewReplacer(`\`, `\\`, `"`, `\"`, "\n", `\n`)
	return r.Replace(v)
}

// Encode writes REPORT as Prometheus text exposition, every sample labeled
// with TRIGGER and stamped AT.
func Encode(report Report, trigger string, at time.Time) []byte {
	var b bytes.Buffer
	ms := at.UnixMilli()
	for _, t := range report.Tests {
		labels := fmt.Sprintf("suite=\"%s\",test=\"%s\",outcome=\"%s\",trigger=\"%s\"",
			labelValue(t.Suite), labelValue(t.Name), t.Outcome, labelValue(trigger))
		fmt.Fprintf(&b, "%s{%s} %s %d\n", SeriesName, labels, num(t.Seconds), ms)
		if t.HasCPU {
			fmt.Fprintf(&b, "%s{%s} %s %d\n", CPUSeriesName, labels, num(t.CPU), ms)
			fmt.Fprintf(&b, "%s{%s} %s %d\n", ProcessesSeriesName, labels, num(t.Processes), ms)
			for _, prog := range slices.Sorted(maps.Keys(t.Programs)) {
				fmt.Fprintf(&b, "%s{%s,program=\"%s\"} %s %d\n", ProgramCPUSeriesName, labels, labelValue(prog), num(t.Programs[prog]), ms)
			}
		}
		if t.HasLogRecords {
			fmt.Fprintf(&b, "%s{%s} %d %d\n", LogRecordsSeriesName, labels, t.LogRecords, ms)
		}
	}
	batching := labelValue(report.Batching)
	for _, s := range report.Suites {
		fmt.Fprintf(&b, "%s{suite=\"%s\",outcome=\"%s\",trigger=\"%s\",batching=\"%s\"} %s %d\n",
			SuiteSeriesName, labelValue(s.Name), s.Outcome, labelValue(trigger), labelValue(s.Batching), num(s.Seconds), ms)
	}
	if r := report.Run; r != nil {
		var runCPU float64
		for _, u := range report.Units {
			runCPU += u.CPU
		}
		for _, v := range []struct {
			name  string
			value float64
		}{{RunSeriesName, r.Seconds}, {RunPredictedSeriesName, r.PredictedSeconds}, {RunIdleCapacitySeriesName, r.IdleCapacitySeconds}, {RunCPUSeriesName, runCPU}} {
			labels := fmt.Sprintf("outcome=\"%s\",trigger=\"%s\",batching=\"%s\"", r.Outcome, labelValue(trigger), batching)
			// ONLY THE SERIES THAT ARE ABOUT THE RUN'S COST CARRY THE MERGE:
			// the idle capacity series stays as it was.
			if r.Merge != "" && v.name != RunIdleCapacitySeriesName {
				labels += fmt.Sprintf(",merge=\"%s\",workspace=\"%s\",gate=\"%s\"", labelValue(r.Merge), labelValue(r.Workspace), labelValue(r.Gate))
			}
			fmt.Fprintf(&b, "%s{%s} %s %d\n", v.name, labels, num(v.value), ms)
		}
	}
	for _, su := range report.SuiteUnits {
		for _, v := range []struct {
			state string
			n     int
		}{{UnitsRun, su.Run}, {UnitsReused, su.Reused}} {
			fmt.Fprintf(&b, "%s{suite=\"%s\",state=\"%s\",trigger=\"%s\",batching=\"%s\"} %d %d\n",
				SuiteUnitsSeriesName, labelValue(su.Suite), v.state, labelValue(trigger), labelValue(su.Batching), v.n, ms)
		}
	}
	for _, u := range report.Units {
		labels := fmt.Sprintf("suite=\"%s\",unit=\"%s\",outcome=\"%s\",trigger=\"%s\"",
			labelValue(u.Suite), labelValue(u.ID), u.Outcome, labelValue(trigger))
		for _, v := range []struct {
			name  string
			value string
		}{
			{UnitWallSeriesName, num(u.Wall)},
			{UnitCPUSeriesName, num(u.CPU)},
			{UnitMaxRSSSeriesName, strconv.FormatInt(u.MaxRSSBytes, 10)},
			{UnitBlockReadsSeriesName, strconv.FormatInt(u.BlockReads, 10)},
			{UnitBlockWritesSeriesName, strconv.FormatInt(u.BlockWrites, 10)},
		} {
			fmt.Fprintf(&b, "%s{%s} %s %d\n", v.name, labels, v.value, ms)
		}
		for _, prog := range slices.Sorted(maps.Keys(u.Programs)) {
			fmt.Fprintf(&b, "%s{%s,program=\"%s\"} %s %d\n", UnitProgramCPUSeriesName, labels, labelValue(prog), num(u.Programs[prog]), ms)
		}
		for _, phase := range slices.Sorted(maps.Keys(u.Phases)) {
			fmt.Fprintf(&b, "%s{%s,phase=\"%s\"} %s %d\n", UnitPhaseCPUSeriesName, labels, labelValue(phase), num(u.Phases[phase]), ms)
		}
		if c := u.CompletionGap; c != nil {
			fmt.Fprintf(&b, "%s{%s,admitted_suite=\"%s\"} %s %d\n", CompletionToAdmissionSeriesName, labels, labelValue(c.AdmittedSuite), num(c.Seconds), ms)
		}
		if a := u.Admission; a != nil {
			fmt.Fprintf(&b, "%s{%s} %s %d\n", UnitAdmissionWaitSeriesName, labels, num(a.Wait), ms)
			if a.HasIdleGap {
				fmt.Fprintf(&b, "%s{%s} %s %d\n", UnitAdmissionIdleGapSeriesName, labels, num(a.IdleGap), ms)
			}
			for _, reason := range slices.Sorted(maps.Keys(a.Holds)) {
				fmt.Fprintf(&b, "%s{%s,reason=\"%s\"} %d %d\n", UnitAdmissionHoldsSeriesName, labels, labelValue(reason), a.Holds[reason], ms)
				fmt.Fprintf(&b, "%s{%s,reason=\"%s\"} %s %d\n", UnitAdmissionHeldSeriesName, labels, labelValue(reason), num(a.Held[reason]), ms)
			}
		}
	}
	encodeDecisions(&b, report.Decisions, labelValue(trigger), ms)
	return b.Bytes()
}

// encodeDecisions writes every decision's samples, each stamped at its
// beginning, and the count of DECISIONS by cause, stamped MS.
func encodeDecisions(b *bytes.Buffer, decisions []Decision, trigger string, ms int64) {
	counts := map[string]int{}
	for _, d := range decisions {
		counts[d.Cause]++
		at := d.At.UnixMilli()
		cause := fmt.Sprintf("cause=\"%s\",trigger=\"%s\"", labelValue(d.Cause), trigger)
		fmt.Fprintf(b, "%s{%s} %s %d\n", GovernorDecisionSeriesName, cause, num(d.Took), at)
		if d.HasSince {
			fmt.Fprintf(b, "%s{%s} %s %d\n", GovernorIntervalSeriesName, cause, num(d.Since), at)
		}
		if d.Measured {
			for _, p := range []struct {
				part  string
				cores float64
			}{{"host", d.Host}, {"tests", d.Tests}, {"ramp", d.Ramp}, {"other", d.Other}} {
				fmt.Fprintf(b, "%s{part=\"%s\",trigger=\"%s\"} %s %d\n", GovernorLoadSeriesName, p.part, trigger, num(p.cores), at)
			}
		}
		for _, l := range []struct {
			bound string
			cores float64
		}{{"target", d.Target}, {"ceiling", d.Ceiling}} {
			fmt.Fprintf(b, "%s{bound=\"%s\",limits=\"%s\",trigger=\"%s\"} %s %d\n", GovernorLimitSeriesName, l.bound, labelValue(d.Limits), trigger, num(l.cores), at)
		}
		fmt.Fprintf(b, "%s{trigger=\"%s\"} %d %d\n", GovernorWaitingSeriesName, trigger, d.Waiting, at)
		fmt.Fprintf(b, "%s{trigger=\"%s\"} %d %d\n", GovernorAdmittedSeriesName, trigger, d.Admitted, at)
		for _, reason := range slices.Sorted(maps.Keys(d.Held)) {
			fmt.Fprintf(b, "%s{reason=\"%s\",trigger=\"%s\"} %d %d\n", GovernorHeldSeriesName, labelValue(reason), trigger, d.Held[reason], at)
		}
	}
	for _, cause := range slices.Sorted(maps.Keys(counts)) {
		fmt.Fprintf(b, "%s{cause=\"%s\",trigger=\"%s\"} %d %d\n", GovernorDecisionsSeriesName, labelValue(cause), trigger, counts[cause], ms)
	}
}

// pushBound bounds the push, so a store that does not answer cannot hold the
// run's exit.
const pushBound = 10 * time.Second

// Push sends REPORT, stamped AT, to the store under the target's root,
// labeled as the test runner's.
func Push(ctx context.Context, client *http.Client, target Target, report Report, at time.Time) error {
	ctx, cancel := context.WithTimeout(ctx, pushBound)
	defer cancel()
	body := Encode(report, target.Trigger, at)
	if err := storeimport.Post(ctx, client, target.Root, body, "instance=testrun"); err != nil {
		return fmt.Errorf("testtimes: %d test, %d suite and %d unit records were not pushed: %w",
			len(report.Tests), len(report.Suites), len(report.Units), err)
	}
	return nil
}
