package merge

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
	"sync"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agent-repld/internal/resolve/footer"

	"agentrepl/testrun/seatwait"
)

// This file is the gate's RUN: the selected suites run on the rebased branch
// in its worktree, their edges streamed to the footer (the testing step's
// activity line) and to the bubble's tests tab as the script writes them, and the whole output written to the round's test
// log as it runs.
//
// THERE IS NO FLAKE RE-RUN: a failure goes to the fixing attempts. And A
// BROKEN GATE IS NOT A TEST FAILURE: a gate that could not run -- its script is
// not there, it could not be started, or the shell could not find or execute
// its command (exit 127 or 126) -- is not something the branch's author can
// repair, so the merge FAILS at once (area other) with a plain line and no
// fixing attempt (2026-09-28: three repair rounds on an exit-127 gate).

// gateVerdict is one gate run's answer: the run itself, or -- broken set -- a
// gate that could not run at all.
type gateVerdict struct {
	result GateResult
	round  int
	// broken is the failure line of a gate that FAILED TO RUN, empty when it
	// ran (to a pass or a failure).
	broken string
}

// THE RULE SUITES RUN FIRST (owner ruling, 2026-12-01). The repository's rule
// suites (Deps.RuleSuites, roster.RuleSuites in production: the checks that
// read the module's sources, such as gofmt, the source scans, the
// byte-compiler and shellcheck) failed about half of all failed gates (44 of
// 93 between 2026-11-22 and 2026-11-25). A gate whose selection holds rule
// suites and others runs the rule suites alone first, and the others only once
// those pass, so a rule failure goes to its fixing attempt without the cost of
// the whole run. Until 2026-12-01 they ran on the branch before its merge was
// admitted, holding the asking agent's call for minutes; the queued merge now
// owns them, so asking for a merge answers at once.
//
// THE TWO PHASES ARE ONE RUN (owner ruling, 2026-12-22): one tests round, one
// tab, one clock, one suite list holding every selected suite from the start,
// one count, one log and one verdict. The staging is only how the run is
// executed.

// gatePhases runs the test gate on the rebased branch at head, rebased onto
// tip, in the tests round the caller opened (or, on a resume, the round the
// restart left live): the rule suites the selection holds first, then, once
// they pass, the rest, recorded by CHECKPOINT, which is given the phase's
// index. It answers the first verdict that is not a pass, or the last pass.
//
// A RESUME STARTS AT THE PHASE THE RECORD NAMES (progressDoc.GatePhase), in
// the round the restart left live: the run the record holds belongs to that
// phase, so an earlier phase, which passed, is not run again and never
// watches another phase's run. Its suites are read back from the run's log.
func (r *run) gatePhases(ctx context.Context, round tabRound, tip, head string, checkpoint func(phase int) error) (gateVerdict, error) {
	const op = "daemon.merge.tests"
	r.o.requireTestingSlot(ctx, r, round)
	begun := r.o.deps.Now()
	rangeSpec := tip + ".." + head
	paths, err := r.git.ChangedPaths(ctx, r.subject.dir, rangeSpec)
	if err != nil && (r.stopping(err) || r.cut(err)) {
		return gateVerdict{}, err
	}
	// A READ CUT BY THE GATE'S OWN END is no unreadable branch: the merge
	// ahead moved, or the gate's admission was taken back, and the gate ends
	// the way a cut wait for its turn does, with nothing to run.
	if err != nil && cutUnder(ctx, err) {
		return gateVerdict{}, r.newGateRun(round, begun, nil).unrun(ctx, err)
	}
	var selection SuiteSelection
	if err != nil {
		r.o.log(ctx, r.ws).Warn(op, "could not read the rebased branch's paths; every suite runs",
			dlog.Context{"workspace": string(r.ws), "range": rangeSpec, "error": err.Error()})
		selection = FullSelection(fmt.Sprintf("the changed paths of %s could not be read, so every suite runs", rangeSpec))
	} else {
		selection = SelectSuites(paths)
	}
	r.o.log(ctx, r.ws).Debug(op, "selected the merge's suites", dlog.Context{
		"workspace": string(r.ws), "suites": strings.Join(selection.Suites, ","),
		"full": selection.Full, "reason": selection.Reason})
	if selection.Empty() {
		return r.gateNothing(ctx, round, paths, selection, begun)
	}
	phases := rulesFirst(selection, r.o.deps.RuleSuites())
	r.mu.Lock()
	first, attempt := r.prog.GatePhase, r.prog.FixAttempt
	r.mu.Unlock()
	if first >= len(phases) {
		panic(fmt.Sprintf("merge: the gate of %s resumes at phase %d of a selection of %d phases (%s)", r.ws, first, len(phases), selection.Reason))
	}
	log := r.o.testLog(r.lease.ID, round.n)
	// cannotRun settles the run on an error met between its phases.
	cannotRun := func(err error) (gateVerdict, error) {
		return gateVerdict{}, r.newGateRun(round, begun, selection.Suites).unrun(ctx, err)
	}
	if first > 0 {
		if first, err = r.resumedPhase(ctx, round, log, first, checkpoint); err != nil {
			return cannotRun(err)
		}
	}
	var verdict gateVerdict
	for i := first; i < len(phases); i++ {
		phase := phases[i]
		if i > first {
			size, err := logSize(log.path)
			if err != nil {
				return cannotRun(err)
			}
			r.setGateLog(r.gateLog().Start, size)
			r.setGatePhase(i)
			if err := checkpoint(i); err != nil {
				return gateVerdict{}, err
			}
		}
		g := r.newGateRun(round, begun, selection.Suites)
		g.kind, g.last = gateKind(i, len(phases), attempt), i == len(phases)-1
		if verdict, err = r.gate(ctx, g, phase); err != nil {
			return gateVerdict{}, err
		}
		if verdict.broken != "" || !verdict.result.Passed {
			if i+1 < len(phases) {
				r.o.log(ctx, r.ws).Info(op, "the merge's rule suites did not pass, so the rest of its suites do not run", dlog.Context{
					"workspace": string(r.ws), "round": round.n, "rule_suites": strings.Join(phase.Suites, ","),
					"not_run": strings.Join(phases[i+1].Suites, ","), "archive": verdict.result.ArchivePath})
			}
			return verdict, nil
		}
	}
	return verdict, nil
}

// resumedPhase answers the phase a gate resumed at phase FIRST goes on from:
// FIRST while the run's log still holds what the earlier phases wrote, and
// the gate's start otherwise (the log retention removed it, or the record
// predates the one-run log), since the run's account of those suites is gone.
func (r *run) resumedPhase(ctx context.Context, round tabRound, log testLog, first int, checkpoint func(phase int) error) (int, error) {
	size, err := logSize(log.path)
	if err != nil {
		return 0, err
	}
	r.mu.Lock()
	recorded := r.prog.GateLog
	r.mu.Unlock()
	if recorded != nil && size >= recorded.Phase {
		return first, nil
	}
	r.o.log(ctx, r.ws).Info("daemon.merge.tests", "the run's log no longer holds the gate's earlier phase; the gate runs again from its start in the same run", dlog.Context{
		"workspace": string(r.ws), "round": round.n, "phase": first, "archive": log.path, "log_bytes": size})
	r.retireTestRun(ctx, "the gate runs again from its start")
	r.setGateLog(size, size)
	r.setGatePhase(0)
	return 0, checkpoint(0)
}

// setGatePhase records the phase the live gate runs; the next checkpoint
// persists it.
func (r *run) setGatePhase(phase int) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.prog.GatePhase = phase
}

// gateLog is where the live gate's output stands in its run's log, zero for a
// run whose log holds nothing before this gate.
func (r *run) gateLog() gateLogDoc {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.prog.GateLog == nil {
		return gateLogDoc{}
	}
	return *r.prog.GateLog
}

// setGateLog records where the live gate's output, and its current phase's,
// begin in the run's log; the next checkpoint persists it.
func (r *run) setGateLog(start, phase int64) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.prog.GateLog = &gateLogDoc{Start: start, Phase: phase}
}

// beginGateLog stands a fresh gate of ROUND at the end of the run's log, so a
// gate that starts over in the same run adds to it.
func (r *run) beginGateLog(round tabRound) error {
	size, err := logSize(r.o.testLog(r.lease.ID, round.n).path)
	if err != nil {
		return err
	}
	r.setGateLog(size, size)
	return nil
}

// rulesFirst splits SELECTION into the gate's phases: the RULES it holds,
// then the rest, each a selection of its own naming its suites. A selection
// holding only rule suites or none is one phase, itself.
func rulesFirst(selection SuiteSelection, rules []string) []SuiteSelection {
	var first, rest []string
	for _, suite := range selection.Suites {
		if slices.Contains(rules, suite) {
			first = append(first, suite)
		} else {
			rest = append(rest, suite)
		}
	}
	if len(first) == 0 || len(rest) == 0 {
		return []SuiteSelection{selection}
	}
	return []SuiteSelection{
		{Suites: first, Reason: selection.Reason + "; the rule suites run first"},
		{Suites: rest, Reason: selection.Reason + "; the rule suites passed"},
	}
}

// newGateRun answers the live account of a gate run in ROUND, begun at BEGUN,
// listing every one of SUITES from the gate's start, waiting until the runner
// admits its first unit.
func (r *run) newGateRun(round tabRound, begun time.Time, suites []string) *gateRun {
	return &gateRun{r: r, round: round, log: r.o.testLog(r.lease.ID, round.n), suites: suites,
		tracker: newSuiteTracker(r.o.nowMS, suites), begun: begun}
}

// gate runs one phase of the gate G accounts for, SELECTION, which is never
// empty, on the rebased branch.
//
// ONE GATE OF A REPOSITORY RUNS AT A TIME, STRUCTURALLY: only the merge
// holding its queue's testing slot -- the head, which the pump alone grants
// (slot.go) -- runs one, and a gate of any other run is the defect
// requireTestingSlot fails on.
func (r *run) gate(ctx context.Context, g *gateRun, selection SuiteSelection) (verdict gateVerdict, err error) {
	const op = "daemon.merge.tests"
	round := g.round
	r.o.requireTestingSlot(ctx, r, round)
	dir := r.subject.dir
	if err := g.replay(ctx); err != nil {
		return gateVerdict{}, g.unrun(ctx, err)
	}
	r.setStep(ctx, footer.StepTesting, nil)
	// THE RUN IS A SUBTAB OF THE ONE TESTS TAB, which stands live again for it.
	r.openTesting(round)
	// EVERY EDGE OF A GATE IS RECORDED AT INFO, timed: its start, the host's
	// suite slot taken, the runner's end, the verdict, and a cut. A tests tab
	// that ran long is explained from these, its interval included when it
	// spans a restart and the archive holds only the last run.
	r.o.log(ctx, r.ws).Info(op, "the merge's test gate started", dlog.Context{
		"workspace": string(r.ws), "round": round.n, "suites": strings.Join(selection.Suites, ","),
		"full": selection.Full, "reason": selection.Reason,
		"since_gate_start_seconds": g.since()})
	g.publishLive()

	name, err := r.o.workspaceName(ctx, op, r.ws)
	if err != nil {
		return gateVerdict{}, err
	}
	argv := r.o.deps.TestCommand(dir, r.target.testScript(), name)
	if len(argv) == 0 {
		return g.brokenGate(ctx, GateResult{}, "no test command is configured for it"), nil
	}
	script := argv[len(argv)-1]
	if _, err := os.Stat(script); err != nil {
		return g.brokenGate(ctx, GateResult{}, fmt.Sprintf("its script %s is not there", script)), nil
	}
	if err := validateSuites(selection.Suites); err != nil {
		return gateVerdict{}, err
	}
	// THE GATE'S TYPED RESULTS ARE WRITTEN BESIDE ITS LOG, and read once it
	// ends for the queue's race findings (observeGateRaces).
	argv = gateArgv(append([]string(nil), argv...), r.o.deps.TestMetricsRoot, g.log.events, &gateIdentity{Merge: string(r.lease.ID), Workspace: name, Kind: g.kind})
	// The FULL selection passes no narrowing: running everything is the
	// script's own default, and a repository whose script knows no --suites
	// flag is never handed one.
	if !selection.Full {
		argv = append(argv, "--suites", strings.Join(selection.Suites, ","))
	}
	// A GATE PROFILES ONLY WHEN ITS MERGE ASKED (wsm.MergeSource.ProfileGate):
	// every unit it runs writes its CPU profiles, and those of the production
	// processes its tests start, into the profiles directory beside the run's
	// log, which the run's output names (testrun.v1.TestRunRequest.profile).
	if r.source.ProfileGate {
		argv = append(argv, "--profile")
		r.o.log(ctx, r.ws).Info(op, "the merge's test gate profiles its units, as its merge asked", dlog.Context{
			"workspace": string(r.ws), "round": round.n})
	}
	result, err := g.run(ctx, dir, argv)
	if err != nil {
		// A GATE THE DAEMON'S OWN EXIT STOPPED FROM STARTING IS NOT THE HOST'S
		// FAULT: a cancelled run or a draining daemon takes the ordinary error
		// path, which records the exit rather than a fault.
		var unstarted *gateUnstartedError
		if errors.As(err, &unstarted) && ctx.Err() == nil && !r.o.isDraining() {
			return gateVerdict{}, g.hostFault(ctx, GateResult{}, fmt.Sprintf("the test runner could not be started: %v", unstarted.err))
		}
		return gateVerdict{}, g.unrun(ctx, err)
	}
	if result.ExitCode == gateRunnerUnavailable {
		return gateVerdict{}, g.hostFault(ctx, result, runnerUnavailableCause(result.Tail))
	}
	if why, broken := gateDidNotRun(result.ExitCode); broken {
		return g.brokenGate(ctx, result, fmt.Sprintf("%s; the whole run is archived at %s", why, result.ArchivePath)), nil
	}
	// EVERY GATE THAT RAN IS READ FOR RACES, passed or failed: its failures
	// are candidates, and its passes promote earlier gates' candidates.
	r.o.observeGateRaces(ctx, r.repo, name, g.log.events, result.ArchivePath, r.o.deps.Now())
	if result.Passed {
		// A PASS THAT IS NOT THE LAST PHASE SETTLES NOTHING: the tab stays
		// live, and the run goes on to the rest.
		if !g.last {
			r.o.log(ctx, r.ws).Info(op, "the merge's rule suites passed; the rest of its suites run in the same run", dlog.Context{
				"workspace": string(r.ws), "round": round.n, "archive": result.ArchivePath, "total_seconds": g.since()})
			return gateVerdict{result: result, round: round.n}, nil
		}
		r.endRun(ctx, round, "", result.Suites, g.link(), "succeeded")
		r.o.log(ctx, r.ws).Info(op, "the merge's suites passed", dlog.Context{
			"workspace": string(r.ws), "round": round.n, "archive": result.ArchivePath, "verdict": "passed",
			"total_seconds": g.since()})
		return gateVerdict{result: result, round: round.n}, nil
	}
	// A FAILED RUN LEAVES THE TESTS TAB LIVE: a fixing attempt follows it, or
	// the caller settles the tab as given up.
	summary := fmt.Sprintf("the test suite failed (exit %d); the whole run is archived at %s", result.ExitCode, result.ArchivePath)
	r.publishRun(round, round.settled(r.o.nowMS(), summary), endedSuites(result.Suites), g.link())
	r.mu.Lock()
	r.testsFailed = true
	r.mu.Unlock()
	r.closeTab(ctx, round, "failed")
	r.o.log(ctx, r.ws).Info(op, "the merge's suites failed", dlog.Context{
		"workspace": string(r.ws), "round": round.n, "exit_code": result.ExitCode, "archive": result.ArchivePath,
		"verdict": "failed", "total_seconds": g.since()})
	return gateVerdict{result: result, round: round.n}, nil
}

// unrun settles a gate that ended with ERR before its verdict -- cut before
// or while it ran -- and answers ERR. A gate a suspension stopped (the daemon's exit, a restart, a transfer or the
// queue's pause) runs again from its start when the merge resumes; any other
// could not run.
func (g *gateRun) unrun(ctx context.Context, err error) error {
	r, round := g.r, g.round
	// THE CUT NAMES WHAT CUT IT. A suspension names itself (suspendedFor),
	// so a pause is never told as an exit; a stop the daemon's exit began
	// before the run was marked is the exit's.
	if why, suspended := r.suspendedFor(); suspended {
		g.cut(ctx, why.by, why.gateRerun)
	} else if r.o.isDraining() || errors.Is(err, errMergeStopping) {
		g.cut(ctx, suspendExit.by, suspendExit.gateRerun)
	} else if cause := r.abandonedFor(); cause != "" {
		g.cut(ctx, "the merge's abandonment ("+string(cause)+")", "the merge ends, so it does not run again")
	} else if ctx.Err() != nil {
		g.cut(ctx, "its run's cancellation ("+context.Cause(ctx).Error()+")", "the merge ends, so it does not run again")
	}
	const unrun = "the test gate could not run"
	r.endRun(ctx, round, unrun, g.tracker.view(nil).GetSuites(), g.link(), "failed")
	return err
}

// gateRunnerUnavailable is the exit status of a test run whose runner could
// not be built or started (bin/test-all.sh RUNNER_UNAVAILABLE): no suite ran,
// so nothing of the branch was judged. A runner the compiler rejected at the
// branch's own source is not one: the script exits as a failed run
// (RUNNER_DOES_NOT_COMPILE), which takes a fixing attempt.
const gateRunnerUnavailable = 75

// runnerUnavailableCause names what the runner's build or start hit, from the
// run's TAIL: its last error lines, which name the cause ("too many open
// files in system"), and the script's own ERROR line. A tail with none of
// them names the exit itself.
func runnerUnavailableCause(tail string) string {
	var lines []string
	for _, line := range strings.Split(strings.TrimSpace(tail), "\n") {
		line = strings.TrimSpace(line)
		if strings.Contains(line, "ERROR") || strings.Contains(line, "too many open files") {
			lines = append(lines, line)
		}
	}
	if len(lines) == 0 {
		return fmt.Sprintf("the test runner could not be built or started (exit %d)", gateRunnerUnavailable)
	}
	const keep = 3
	if len(lines) > keep {
		lines = lines[len(lines)-keep:]
	}
	return strings.Join(lines, "; ")
}

// hostFault settles a gate whose runner could not be built or started: a
// fault of the HOST, never a verdict on the branch. It is recorded at ERROR
// naming CAUSE, spends no fixing attempt, and holds the merge's queue in the
// host's name (holdForHostFault); the pause suspends this run, whose gate
// runs again from its start once the queue is resumed. It answers the error
// the run stops on: the pause's suspension, or the hold's own failure.
//
// 2026-11-14 20:47:31, resolved-vendor-notices-clear round 5: the runner's
// build hit "too many open files in system" in 0.1s, and the queue sent the
// merge to a fixing round with nothing to fix.
func (g *gateRun) hostFault(ctx context.Context, result GateResult, cause string) error {
	r := g.r
	r.o.log(ctx, r.ws).Error("daemon.merge.tests", "the test gate's runner could not be built or started on this host; nothing of the branch was judged, no fixing attempt is spent, and the queue is held until it is resumed", dlog.Context{
		"workspace": string(r.ws), "round": g.round.n, "cause": cause, "exit_code": result.ExitCode,
		"archive": result.ArchivePath, "verdict": "host_fault", "total_seconds": g.since()})
	// THE FAULTED RUN IS NEVER WATCHED AGAIN: the queue's resume runs the
	// gate again from its start, on a host whose fault was fixed, so the
	// record drops the run before the hold suspends the merge.
	if err := r.checkpoint(ctx, TabTests, func(d *progressDoc) { d.TestRun = "" }); err != nil {
		return g.unrun(ctx, err)
	}
	held := make(chan error, 1)
	r.o.live.Add(1)
	inflight.Go(func() {
		defer r.o.live.Done()
		held <- r.o.holdForHostFault(context.WithoutCancel(ctx), r.repo, cause)
	})
	// THE HOLD'S PAUSE CUTS THIS RUN before it finishes: the pause suspends
	// every running merge of the queue and waits for each to let go, so the
	// cut is what returns here. A hold that failed, or found the queue
	// already paused, answers first.
	select {
	case <-ctx.Done():
		return g.unrun(ctx, context.Cause(ctx))
	case err := <-held:
		var refused *RefusalError
		if errors.As(err, &refused) && refused.Arm == ArmAlreadyPaused {
			// ANOTHER PAUSE STANDS, and it suspends this run as it suspends
			// every running merge of its queue.
			<-ctx.Done()
			return g.unrun(ctx, context.Cause(ctx))
		}
		if err == nil {
			panic(fmt.Sprintf("merge: the host's hold of %s's queue returned before suspending its gate's run", r.ws))
		}
		r.o.log(ctx, r.ws).Error("daemon.merge.tests", "could not hold the queue for the host's fault; the merge fails on it", dlog.Context{
			"workspace": string(r.ws), "round": g.round.n, "cause": cause, "error": err.Error()})
		return g.unrun(ctx, fmt.Errorf("merge: hold the queue for the host's fault (%s): %w", cause, err))
	}
}

// gateDidNotRun reads the exit statuses that mean the gate's command never
// ran: the shell's own "command not found" (127) and "not executable" (126).
func gateDidNotRun(code int) (string, bool) {
	switch code {
	case 127:
		return "its command was not found (exit 127)", true
	case 126:
		return "its command could not be executed (exit 126)", true
	}
	return "", false
}

// gateNothing passes a gate whose selection is EMPTY without starting the
// runner (owner ruling, 2026-10-12): nothing the branch changed is something a
// suite tests. It is still drawn truthfully: the testing step, and a tests tab
// settled with no suite rows whose log says no suite was selected and why.
func (r *run) gateNothing(ctx context.Context, round tabRound, paths []string, selection SuiteSelection, begun time.Time) (gateVerdict, error) {
	log := r.o.testLog(r.lease.ID, round.n)
	r.setStep(ctx, footer.StepTesting, nil)
	// THE RUN IS A SUBTAB OF THE ONE TESTS TAB, which stands live again for it.
	r.openTesting(round)
	body := fmt.Sprintf("no suite selected: %s\nchanged paths (%d):\n", selection.Reason, len(paths))
	for _, path := range paths {
		body += "  " + path + "\n"
	}
	body += "nothing ran.\n"
	// ADDED TO THE RUN'S LOG, which may hold an earlier gate of the same run.
	if err := writeLogAt(log.path, r.gateLog().Phase, body); err != nil {
		return gateVerdict{}, err
	}
	r.endRun(ctx, round, "", nil, r.o.testLogLink(log), "succeeded")
	r.o.log(ctx, r.ws).Info("daemon.merge.tests", "no suite is selected for the merge's change; the gate passes without starting the runner", dlog.Context{
		"workspace": string(r.ws), "round": round.n, "paths": strings.Join(paths, ","), "reason": selection.Reason, "archive": log.path,
		"verdict": "no suite selected", "total_seconds": r.o.deps.Now().Sub(begun).Seconds()})
	return gateVerdict{result: GateResult{Passed: true, ArchivePath: log.path}, round: round.n}, nil
}

// gateRun is one gate run's live account.
type gateRun struct {
	r     *run
	round tabRound
	log   testLog
	// written reports that the log file exists, so the tab may link it.
	written bool
	// kind is the gate run's kind (GateRules, GateMain or GateRerun).
	kind string
	// last reports that a pass of this phase is the gate's pass.
	last bool
	// suites are every suite the gate selected, over all its phases.
	suites []string
	// before is what the run's log holds of this gate's earlier phases.
	before string

	// begun is when the gate began; runnerSeen reports that the test
	// runner's first line was recorded (guarded by mu).
	begun      time.Time
	runnerSeen bool

	mu sync.Mutex
	// tracker follows the run's lines into the tab's tests view. Set once the
	// gate has selected the suites it anticipates.
	tracker *suiteTracker
}

// publishLive publishes the live run as its tracker stands, with the log
// link.
func (g *gateRun) publishLive() {
	g.r.publishRunOutput(g.round, g.round.live(), g.tracker.view(g.link()))
}

// link is the round's log link, nil until the run has written the log.
func (g *gateRun) link() *frontendv1.FeedMergeTestLog {
	if !g.written {
		return nil
	}
	return g.r.o.testLogLink(g.log)
}

// replay reads what this gate's earlier phases wrote to the run's log and
// follows it through the tracker, so the run's suites and counts span every
// phase, in the daemon that ran them and in one that resumed the gate alike.
func (g *gateRun) replay(ctx context.Context) error {
	at := g.r.gateLog()
	if at.Phase > at.Start {
		before, err := readLogFrom(g.log.path, at.Start, at.Phase)
		if err != nil {
			return err
		}
		g.before = before
		g.written = true
	}
	g.follow(ctx)
	return nil
}

// follow takes the earlier phases' lines into the tracker.
func (g *gateRun) follow(ctx context.Context) {
	for _, line := range strings.Split(g.before, "\n") {
		_, err := g.tracker.take(line)
		recordUnreadLine(g.r.o.log(ctx, g.r.ws), "daemon.merge.tests", line, err,
			dlog.Context{"workspace": string(g.r.ws), "round": g.round.n})
	}
}

// run runs the script on the test service (runOnService), writing its
// output to the round's log and following its suites' edges as the script
// writes them, and answers the classified result. An error means the run
// could not be CLASSIFIED: the script could not be started, or its log could
// not be written.
func (g *gateRun) run(ctx context.Context, dir string, argv []string) (GateResult, error) {
	for {
		// THE RUN IS ON THE TEST SERVICE ONLY WHILE NO RESTART OF IT HOLDS
		// THE GATES (testservicehold.go): a restart cuts it, and the gate
		// runs again from its start once the service answers.
		watch, leave, err := g.enterTestService(ctx)
		if err != nil {
			return GateResult{}, err
		}
		measured, lost, err := g.runOnService(watch, dir, argv)
		if err != nil && ctx.Err() == nil && errors.Is(context.Cause(watch), errTestServiceRestart) {
			err := g.takenOff(ctx)
			leave()
			if err != nil {
				return GateResult{}, err
			}
			g.reset(ctx)
			continue
		}
		leave()
		if err != nil {
			return GateResult{}, err
		}
		if lost != "" {
			// THE SERVICE ITSELF RESTARTED UNDER THE RUN: nothing the run
			// would have written is known, so the gate runs again from its
			// start, its tab and its log drawn afresh.
			g.r.o.log(ctx, g.r.ws).Info("daemon.merge.tests", "the test service lost the gate's run; the gate runs again from its start", dlog.Context{
				"workspace": string(g.r.ws), "round": g.round.n, "lost": lost})
			g.reset(ctx)
			continue
		}
		g.r.o.log(ctx, g.r.ws).Info("daemon.merge.tests", "the merge's test runner finished", dlog.Context{
			"workspace": string(g.r.ws), "round": g.round.n, "exit_code": measured.ExitCode,
			"run_seconds": measured.Wall.Seconds(), "since_gate_start_seconds": g.since()})
		suites, err := g.r.o.paintSuites(g.suites, g.before+measured.Output)
		if err != nil {
			return GateResult{}, err
		}
		return GateResult{
			Passed:      measured.ExitCode == 0,
			Suites:      suites,
			Tail:        clampTail(measured.Output, tailBytes),
			ArchivePath: g.log.path,
			ExitCode:    measured.ExitCode,
		}, nil
	}
}

// reset puts the gate run back to its phase's start: nothing of this phase
// seen, no runner line, no seat wait.
func (g *gateRun) reset(ctx context.Context) {
	g.tracker.reset()
	g.follow(ctx)
	g.mu.Lock()
	defer g.mu.Unlock()
	g.runnerSeen, g.written = false, g.before != ""
}

// edge follows one line of the script through the run's tracker: a suite
// starting, passing or failing moves its tab row and takes the testing step's
// line, and a unit's verdict, a suite's planned total or a seat line moves
// the tab. A line the tracker cannot read is recorded and moves nothing.
func (g *gateRun) edge(line string) {
	g.runnerEdge(line)
	took, err := g.tracker.take(line)
	recordUnreadLine(g.r.o.log(context.Background(), g.r.ws), "daemon.merge.tests", line, err,
		dlog.Context{"workspace": string(g.r.ws), "round": g.round.n})
	// A REUSED SUITE TAKES NO FOOTER EDGE (owner ruling, 2026-10-14): it
	// neither started nor ended in this gate.
	if took.suite != "" && took.state != suiteStateReused {
		g.r.updateFacts(func(f *footer.MergeFacts) {
			f.Line = suiteLine(took.suite, took.state)
		})
	}
	if took.moved {
		g.publishLive()
	}
}

// seatWaitView is a runner's seat wait as the tests tab draws it, begun at
// startedMS.
func seatWaitView(w seatwait.Wait, startedMS int64) *frontendv1.FeedMergeTestsRunSeatWait {
	view := &frontendv1.FeedMergeTestsRunSeatWait{StartedAtMs: startedMS}
	switch w.Reason {
	case seatwait.Ceiling:
		view.Reason = &frontendv1.FeedMergeTestsRunSeatWait_Ceiling{Ceiling: &frontendv1.FeedMergeTestsRunSeatWaitCeiling{CeilingMib: w.CeilingMiB}}
	case seatwait.Memory:
		view.Reason = &frontendv1.FeedMergeTestsRunSeatWait_Memory{Memory: &frontendv1.FeedMergeTestsRunSeatWaitMemory{AvailableMib: w.AvailableMiB, FloorMib: w.FloorMiB}}
	case seatwait.Outranked:
		view.Reason = &frontendv1.FeedMergeTestsRunSeatWait_Outranked{Outranked: &frontendv1.FeedMergeTestsRunSeatWaitOutranked{}}
	default:
		panic("merge: a seat wait with a reason seatwait.Parse does not answer: " + string(w.Reason))
	}
	for _, h := range w.Holders {
		holder := &frontendv1.FeedMergeTestsRunSeatHolder{}
		if h.Workspace != "" {
			holder.Holder = &frontendv1.FeedMergeTestsRunSeatHolder_Workspace{Workspace: &frontendv1.FeedMergeTestsRunSeatHolderWorkspace{WorkspaceName: h.Workspace}}
		} else {
			holder.Holder = &frontendv1.FeedMergeTestsRunSeatHolder_Outside{Outside: &frontendv1.FeedMergeTestsRunSeatHolderOutside{Pid: uint32(h.Pid)}}
		}
		view.Holders = append(view.Holders, holder)
	}
	return view
}

// runnerEdge records, once, the test runner's first line: the moment the
// gate's run actually began running suites.
func (g *gateRun) runnerEdge(line string) {
	if !strings.Contains(line, testrunPrefix) {
		return
	}
	g.mu.Lock()
	seen := g.runnerSeen
	g.runnerSeen = true
	g.mu.Unlock()
	if seen {
		return
	}
	g.r.o.log(context.Background(), g.r.ws).Info("daemon.merge.tests", "the merge's test runner began",
		dlog.Context{"workspace": string(g.r.ws), "round": g.round.n, "since_gate_start_seconds": g.since()})
}

// testrunPrefix opens every line the test runner itself prints.
const testrunPrefix = "[agent-repl-tests]"

// since is the seconds since the gate began.
func (g *gateRun) since() float64 { return g.r.o.deps.Now().Sub(g.begun).Seconds() }

// cut records a gate cut BY something before its verdict, and THEN, what
// becomes of the gate.
func (g *gateRun) cut(ctx context.Context, by, then string) {
	g.r.o.log(ctx, g.r.ws).Info("daemon.merge.tests", "the merge's test gate was cut before its verdict by {by}; {then}", dlog.Context{
		"workspace": string(g.r.ws), "round": g.round.n, "by": by, "then": then, "since_gate_start_seconds": g.since()})
}

// suiteEdge reads one line of the script as a suite's edge: starting, passed
// or failed.
func suiteEdge(line string) (string, suiteState, bool) {
	if m := suiteStarting.FindStringSubmatch(line); m != nil {
		return m[1], suiteStateRunning, true
	}
	if name, state, settled := settledSuite(line); settled {
		return name, state, true
	}
	return "", suiteStateRunning, false
}

// brokenGate settles the tests tab on a gate that failed to run and answers
// the failure line it names.
func (g *gateRun) brokenGate(ctx context.Context, result GateResult, why string) gateVerdict {
	line := "the test gate itself failed to run: " + why
	suites := result.Suites
	if len(suites) == 0 {
		suites = g.tracker.view(nil).GetSuites()
	}
	g.r.endRun(ctx, g.round, line, suites, g.link(), "gate_broken")
	g.r.o.log(ctx, g.r.ws).Warn("daemon.merge.tests", "the test gate itself failed to run; the merge fails with no fixing attempt", dlog.Context{
		"workspace": string(g.r.ws), "round": g.round.n, "why": why, "exit_code": result.ExitCode, "archive": result.ArchivePath,
		"verdict": "broken", "total_seconds": g.since()})
	return gateVerdict{result: result, round: g.round.n, broken: line}
}
