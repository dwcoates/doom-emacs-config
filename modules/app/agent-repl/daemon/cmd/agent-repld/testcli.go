package main

import (
	"errors"
	"fmt"
	"io"
	"path/filepath"
	"strings"

	"google.golang.org/protobuf/encoding/protojson"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	testrunv1 "agentrepl/proto/testrun/v1"

	"agent-repld/internal/testcases"
)

// testcli.go — `agent-repld test`: every test run on the host goes through
// the daemon, the one runner of tests (bin/background.sh refuses any other).
//
//	agent-repld test run [-workspace WS] [-worktree DIR] SELECTION... [OPTIONS]
//	agent-repld test run [-workspace WS] -rerun [OPTIONS]
//	agent-repld test redundancy go|vitest|report [-workspace WS] FLAGS...
//
// `run`'s selections are flags, each repeated as needed:
//
//	-go DIR                        every test of the Go package in DIR
//	-go DIR=TestA,TestB/case/sub   those tests; TestB/case/sub is one subtest path
//	-vitest FILE                   every test of the vitest file
//	-vitest 'FILE=a suite a test'  one test (or describe block) by its full name;
//	                               repeat the flag for more names of the file
//	-ert FILE                      every test of the ERT file
//	-ert FILE=test-a,test-b        those ert-deftests
//	-harness SCRIPT                the whole shell harness
//	-harness SCRIPT=group1,group2  those groups of a harness that lists groups
//	                               (in each list a comma inside a name is
//	                               written \, and a backslash \\)
//	-suite NAME                    one roster suite, whole
//	-every-suite                   the whole roster: the merge queue's gate, run
//	                               by an agent only with a stated reason
//
// or, in place of every selection,
//
//	-rerun                         the workspace's recorded cases: every case
//	                               any earlier run of it named, and every case
//	                               a merge gate failed on its branch, that the
//	                               tree still holds; a recorded case renamed,
//	                               moved or deleted since is dropped, said on
//	                               stderr, and forgotten
//
// and its options:
//
//	-coverage                instrument and report (whole suites only)
//	-record                  append the timings (-every-suite alone)
//	-remeasure               bound every unit as one never measured, so a
//	                         unit that got slower passes and records its peak
//	-debug-info              link test binaries and programs with their DWARF
//	                         debug information, for a debugger (temporary)
//	-runs N                  repeat the run N times, each its own run
//	-stop-at-first-failure   stop repeating at the first failing run
//	-cpu-load N              hold N busy loops for the run (with -as-user only)
//	-as-user                 the user asks, not the calling workspace
//	-worktree DIR            run in DIR, a worktree of the repository that
//	                         its main workspace cut by hand, in place of the
//	                         workspace's own (a main workspace only)
//
// A path is relative to the working directory (or absolute), and must lie in
// the worktree the run runs in. An -ert FILE with no directory (test-x.el) is
// the file of that name in the ERT suite's own directory, from any working
// directory. A run the runner stopped before it planned exits failed, naming
// what it was asked to run and why it stopped. Each frame of the run's stream is printed as one
// line of protojson as it arrives. The command exits 0 when every run passed,
// exitTestsFailed when one ran and failed, and exitRefused when the daemon or
// the runner refused it.
//
// `redundancy` takes `testrun redundancy`'s own flags (modules/app/agent-repl
// AGENTS.md, "Which tests are redundant") and prints the measurement's output
// as it comes; it exits 0 when the measurement succeeded.

// exitTestsFailed is a run that ran and failed, as `go test` reports one.
const exitTestsFailed = 1

// testNoun is the test commands' noun.
const testNoun = "test"

// testSelections are `test run`'s selection flags.
type testSelections struct {
	goSel, vitest, ert, harness, suites []string
	every                               bool
}

func (t testSelections) empty() bool {
	return len(t.goSel)+len(t.vitest)+len(t.ert)+len(t.harness)+len(t.suites) == 0 && !t.every
}

func testRun(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	workspace := fs.String("workspace", here, "the workspace whose worktree runs the tests")
	worktree := fs.String("worktree", "", "a worktree of the repository its main workspace cut by hand, run in place of the workspace's own (a main workspace only)")
	var sel testSelections
	fs.Var(repeatedFlag{values: &sel.goSel, noun: "selection"}, "go", "a Go package's tests: DIR, or DIR=TestA,TestB/sub/path")
	fs.Var(repeatedFlag{values: &sel.vitest, noun: "selection"}, "vitest", "a vitest file's tests: FILE, or FILE=full name")
	fs.Var(repeatedFlag{values: &sel.ert, noun: "selection"}, "ert", "an ERT file's tests: FILE, or FILE=test-a,test-b")
	fs.Var(repeatedFlag{values: &sel.harness, noun: "selection"}, "harness", "a shell harness: SCRIPT, or SCRIPT=group1,group2")
	fs.Var(repeatedFlag{values: &sel.suites, noun: "selection"}, "suite", "one roster suite, whole")
	fs.BoolVar(&sel.every, "every-suite", false, "the whole roster (the merge queue's gate; only with a stated reason)")
	rerun := fs.Bool("rerun", false, "rerun the workspace's recorded cases: every case it ran and every case its merge gates failed, that the tree still holds")
	coverage := fs.Bool("coverage", false, "instrument the run and report coverage (whole suites only)")
	record := fs.Bool("record", false, "append the run's timings to the history (-every-suite alone)")
	profile := fs.Bool("profile", false, "profile every unit that runs and the production processes its tests start; the ended event names the profiles directory")
	remeasure := fs.Bool("remeasure", false, "bound every unit as one never measured, so a unit that got slower passes and records its new peak")
	debugInfo := fs.Bool("debug-info", false, "link test binaries and programs with their DWARF debug information, for a debugger (a temporary debugging measure)")
	noReuse := fs.Bool("no-reuse", false, "run every selected unit, reusing no earlier pass (the user's alone: needs -as-user)")
	ungoverned := fs.Bool("ungoverned", false, "run with no CPU governor, on every core (the user's alone: needs -as-user)")
	runs := fs.Uint("runs", 1, "how many times the run repeats, each its own run")
	stop := fs.Bool("stop-at-first-failure", false, "stop repeating at the first run that fails")
	cpuLoad := fs.Uint("cpu-load", 0, "busy loops held for the run's length (the user's alone: needs -as-user)")
	asUser := fs.Bool("as-user", false, "the user asks, not the calling workspace")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) > 0 {
		return c.usageFailed("unexpected arguments %v; every selection is a flag", positionals)
	}
	switch {
	case *rerun && !sel.empty():
		return c.usageFailed("-rerun runs the workspace's recorded cases: name no selection beside it")
	case !*rerun && sel.empty():
		return c.usageFailed("name the tests to run, or -rerun the workspace's recorded cases: the full suite is the merge queue's to run")
	}
	if (*noReuse || *ungoverned) && !*asUser {
		return c.usageFailed("-no-reuse and -ungoverned are the user's alone: pass -as-user only when the user asks for one")
	}
	if *cpuLoad > 0 && !*asUser {
		return c.usageFailed("-cpu-load is the user's alone: pass -as-user only when the user asks for load")
	}
	// A DRY RUN PLANS: it sends the run plan-only, which changes nothing, so
	// a selection the planner refuses fails its dry run as it fails a real
	// one (2026-11-02: an atomic unit's refusal passed every dry run).
	c.planOnly = c.dryRun != nil && *c.dryRun
	if !c.dial(*stateDir) {
		return exitFailure
	}
	ref, ok := c.named(*workspace)
	if !ok {
		return exitFailure
	}
	requester, ok := c.requester(*asUser)
	if !ok {
		return exitFailure
	}
	cwd, err := c.deps.getwd()
	if err != nil {
		c.failed("read the working directory: %v", err)
		return exitFailure
	}
	root := ref.GetDir()
	if *worktree != "" {
		if root, err = filepath.Abs(*worktree); err != nil {
			return c.usageFailed("-worktree %s: %v", *worktree, err)
		}
	}
	run := &testrunv1.TestRunRequest{}
	if !*rerun {
		if run, err = buildSelections(canonicalDir(root), canonicalDir(cwd), sel); err != nil {
			return c.usageFailed("%v", err)
		}
	}
	run.Coverage, run.Record, run.Remeasure, run.NoReuse, run.PlanOnly, run.Profile = *coverage, *record, *remeasure, *noReuse, c.planOnly, *profile
	run.DebugInfo = *debugInfo
	req := &agentreplv1.RunTestsRequest{Workspace: ref, Run: run, Runs: uint32(*runs), StopAtFirstFailure: *stop, Requester: requester, Ungoverned: *ungoverned}
	if *rerun {
		req.Rerun = &agentreplv1.RunTestsRerun{}
	}
	if *worktree != "" {
		req.Worktree = &agentreplv1.RunTestsWorktree{Dir: canonicalDir(root)}
	}
	if *cpuLoad > 0 {
		req.CpuLoad = &agentreplv1.RunTestsCpuLoad{Loops: uint32(*cpuLoad)}
	}
	return streamTestRun(c, req)
}

// streamTestRun calls RunTests and prints every frame as it arrives. Every
// run must pass for the command to: a failed run anywhere in a repeat fails
// it.
func streamTestRun(c *cliCall, req *agentreplv1.RunTestsRequest) int {
	stream, err := openDaemonStream(c.ctx, c.client.RunTests, req)
	if errors.Is(err, errDryRun) {
		return exitSuccess
	}
	if err != nil {
		c.failed("the daemon failed the call: %v", err)
		return exitFailure
	}
	defer stream.Close() //nolint:errcheck // the stream has ended either way
	code, failed := exitFailure, false
	var aborted *testrunv1.TestRunAborted
	// runFailures are the failures of a run itself rather than of its units
	// (its placement check, its script failing after its units passed),
	// each said on stderr so a run that failed with every unit passing says why.
	var runFailures []string
	for stream.Receive() {
		frame := stream.Msg()
		text, err := protojson.Marshal(frame)
		if err != nil {
			c.failed("render a frame: %v", err)
			return exitFailure
		}
		fmt.Fprintln(c.out, string(text))
		if dir := frame.GetEvent().GetEnded().GetProfileDir(); dir != "" {
			c.noted("the run's profiles are in %s, one directory per unit", dir)
		}
		if said := sayRunRefused(req.GetWorkspace().GetId(), frame.GetError()); said != "" {
			c.failed("%s", said)
		}
		for _, dropped := range frame.GetEvent().GetDropped().GetCases() {
			c.failed("the rerun dropped %s, and forgets it: %s", strings.Join(testcases.Flags(".", dropped.GetSelection()), " "), dropped.GetDetail())
		}
		if frame.GetEvent().GetRefused().GetNothingLeft() != nil {
			c.failed("the rerun ran nothing: the tree holds none of the workspace's recorded cases any more")
		}
		switch {
		case frame.GetError().GetRunnerFailed() != nil:
			code = exitFailure
		case frame.GetEvent().GetAborted() != nil:
			code, aborted = exitFailure, frame.GetEvent().GetAborted()
		case frame.GetError() != nil, frame.GetEvent().GetRefused() != nil:
			code = exitRefused
		case frame.GetEvent().GetEnded().GetPassed() != nil, frame.GetEvent().GetEnded().GetPlanned() != nil:
			code = exitSuccess
		case frame.GetEvent().GetEnded().GetFailed() != nil:
			code, failed = exitTestsFailed, true
			runFailures = append(runFailures, frame.GetEvent().GetEnded().GetFailed().GetRunFailures()...)
		}
	}
	if failed && code == exitSuccess {
		// A later run passed; an earlier one failed, and that is the answer.
		code = exitTestsFailed
	}
	if err := stream.Err(); err != nil && !errors.Is(err, io.EOF) {
		c.failed("the run's stream broke: %v", err)
		return exitFailure
	}
	for _, f := range runFailures {
		c.failed("the run failed: %s", f)
	}
	switch {
	case aborted != nil:
		c.failed("the run of %s stopped before it planned: %s", aborted.GetSelection(), aborted.GetDetail())
	case code == exitFailure:
		c.failed("the run did not report how it ended")
	}
	return code
}

// buildSelections turns the flags into a TestRunRequest, every path made
// relative to the worktree (the repository root the runner resolves against).
func buildSelections(worktree, cwd string, sel testSelections) (*testrunv1.TestRunRequest, error) {
	run := &testrunv1.TestRunRequest{}
	repoPath := worktreePath(worktree, cwd)
	goSel, vitestSel, ertSel, harnessSel := sel.goSel, sel.vitest, sel.ert, sel.harness
	if sel.every {
		run.Selections = append(run.Selections, &testrunv1.TestSelection{Target: &testrunv1.TestSelection_EverySuite{EverySuite: &testrunv1.TestSelectionEverySuite{}}})
	}
	for _, name := range sel.suites {
		run.Selections = append(run.Selections, testcases.Suite(name))
	}
	for _, v := range goSel {
		dir, names, named := strings.Cut(v, "=")
		path, err := repoPath(dir)
		if err != nil {
			return nil, err
		}
		var list []string
		if named {
			if list, err = commaList("-go "+v, names); err != nil {
				return nil, err
			}
		}
		run.Selections = append(run.Selections, testcases.GoPackage(path, list))
	}
	vitest := map[string]*testrunv1.TestSelectionVitestFile{}
	for _, v := range vitestSel {
		file, name, named := strings.Cut(v, "=")
		path, err := repoPath(file)
		if err != nil {
			return nil, err
		}
		sel, seen := vitest[path]
		if !seen {
			sel = &testrunv1.TestSelectionVitestFile{File: path}
			vitest[path] = sel
			run.Selections = append(run.Selections, &testrunv1.TestSelection{Target: &testrunv1.TestSelection_VitestFile{VitestFile: sel}})
		}
		switch {
		case !named || sel.GetAll() != nil:
			sel.Tests = &testrunv1.TestSelectionVitestFile_All{All: &testrunv1.TestSelectionVitestAllTests{}}
		case strings.TrimSpace(name) == "":
			return nil, fmt.Errorf("-vitest %s: an empty test name", v)
		default:
			if sel.GetNamed() == nil {
				sel.Tests = &testrunv1.TestSelectionVitestFile_Named{Named: &testrunv1.TestSelectionVitestNamedTests{}}
			}
			sel.GetNamed().FullNames = append(sel.GetNamed().FullNames, name)
		}
	}
	for _, v := range ertSel {
		file, names, named := strings.Cut(v, "=")
		path, err := ertFile(repoPath, file)
		if err != nil {
			return nil, err
		}
		var list []string
		if named {
			if list, err = commaList("-ert "+v, names); err != nil {
				return nil, err
			}
		}
		run.Selections = append(run.Selections, testcases.ErtFile(path, list))
	}
	for _, v := range harnessSel {
		script, groups, named := strings.Cut(v, "=")
		path, err := repoPath(script)
		if err != nil {
			return nil, err
		}
		var list []string
		if named {
			if list, err = commaList("-harness "+v, groups); err != nil {
				return nil, err
			}
		}
		run.Selections = append(run.Selections, testcases.Harness(path, list))
	}
	return run, nil
}

// ertFile is an -ert file as the selection carries it: a bare file name
// (no directory) as written, which the runner resolves in the ERT suite's own
// directory, so it names the same file from any working directory; any other
// path relative to the worktree.
func ertFile(repoPath func(string) (string, error), file string) (string, error) {
	if file != "" && !strings.ContainsRune(file, filepath.Separator) {
		return file, nil
	}
	return repoPath(file)
}

// worktreePath answers a function turning a path (relative to cwd, or
// absolute) into one relative to the worktree, refusing a path outside it.
func worktreePath(worktree, cwd string) func(string) (string, error) {
	return func(p string) (string, error) {
		abs := p
		if !filepath.IsAbs(abs) {
			abs = filepath.Join(cwd, p)
		}
		rel, err := filepath.Rel(worktree, filepath.Clean(abs))
		if err != nil || rel == ".." || strings.HasPrefix(rel, ".."+string(filepath.Separator)) {
			return "", fmt.Errorf("%s lies outside the workspace's worktree %s", p, worktree)
		}
		return filepath.ToSlash(rel), nil
	}
}

// commaList reads a flag's name list (testcases.SplitNames, the shape the
// merge queue's brief writes), its refusal prefixed by WHAT.
func commaList(what, list string) ([]string, error) {
	names, err := testcases.SplitNames(list)
	if err != nil {
		return nil, fmt.Errorf("%s: %w", what, err)
	}
	return names, nil
}

// sayRunRefused is the sentence a test run refused for its workspace's
// standing says on stderr, in the wording every workspace verb shares, so a
// refusal reads as its cause rather than only as its frame (2026-11-13: a run
// refused mid-handover printed a bare unknownWorkspace). It answers "" for
// any other frame, whose own printing says enough.
func sayRunRefused(ws string, refusal *agentreplv1.RunTestsError) string {
	switch r := refusal.GetCause().(type) {
	case *agentreplv1.RunTestsError_UnknownWorkspace:
		return sayNoWorkspace(ws)
	case *agentreplv1.RunTestsError_NothingToRerun:
		return "the rerun ran nothing: the workspace's record names no case, since no run of it named a test and no merge gate failed one"
	case *agentreplv1.RunTestsError_TransferringAway:
		return sayHandedOver(ws, r.TransferringAway.GetAddress(), "run the tests again once the restart finishes")
	default:
		return ""
	}
}
