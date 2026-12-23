// Command testrun runs the Zettel test suites spread across the host's
// cores. bin/test-all.sh is its entry point; see that script and AGENTS.md.
//
//	testrun run --module DIR [--suites a,b] [--no-reuse] [--record --record-out PATH]
//	testrun plan --module DIR [--suites a,b] [--no-reuse] [--json]
//	testrun confine --profile P --keep A,B -- argv... (a keyed unit's launcher; see internal/reuse)
//	testrun warden --runner PID --since UNIX (started by the runner; see internal/life)
//	testrun finish-record --module DIR --record-out PATH
//	testrun cover-report -name N -module DIR -covdirs ROOT
//	testrun roster
//	testrun coverage-baseline -module DIR -work DIR -commit SHA -out FILE -every-suite|-suite NAME... (a --coverage run's last unit)
//	testrun redundancy go -module DIR -pkg PKG -tests FILES -out DIR [...]
//	testrun redundancy vitest -package DIR -mutate GLOBS -out DIR [...]
//	testrun redundancy report -in measurement.json [-universe U] [-overhead D]
package main

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"net/http"
	"os"
	"os/exec"
	"os/signal"
	"path/filepath"
	"runtime"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	testrunv1 "zettel/proto/testrun/v1"

	"zettel/logging/hostcpu"
	"zettel/logging/hostpower"
	"zettel/logging/zettelhome"

	"zettel/testrun/internal/cli"
	"zettel/testrun/internal/command"
	"zettel/testrun/internal/cores"
	"zettel/testrun/internal/cover"
	"zettel/testrun/internal/cputime"
	"zettel/testrun/internal/events"
	"zettel/testrun/internal/gitinfo"
	"zettel/testrun/internal/gobuild"
	"zettel/testrun/internal/gocache"
	"zettel/testrun/internal/govet"
	"zettel/testrun/internal/history"
	"zettel/testrun/internal/life"
	"zettel/testrun/internal/proctable"
	"zettel/testrun/internal/protofile"
	"zettel/testrun/internal/ramdisk"
	"zettel/testrun/internal/redundancy"
	"zettel/testrun/internal/redundancy/gomeasure"
	"zettel/testrun/internal/redundancy/proc"
	"zettel/testrun/internal/redundancy/request"
	"zettel/testrun/internal/redundancy/vitestmeasure"
	"zettel/testrun/internal/reuse"
	"zettel/testrun/internal/run"
	"zettel/testrun/internal/seats"
	"zettel/testrun/internal/suites"
	"zettel/testrun/internal/testtimes"
	"zettel/testrun/internal/typecheck"
	"zettel/testrun/reap"
	"zettel/testrun/roster"
	"zettel/testrun/seatwait"
	"zettel/testrun/testenv"
)

func main() {
	log := &run.Log{Out: os.Stdout, Err: os.Stderr}
	if len(os.Args) < 2 {
		log.Errorf("usage: testrun run|finish-record|cover-report|roster ...")
		os.Exit(2)
	}
	switch os.Args[1] {
	case "run":
		// `testrun run` is the SENTINEL; the runner it starts in a session of
		// its own runs `testrun run` again under life.EnvRole (internal/life).
		if os.Getenv(life.EnvRole) == life.RoleRunner {
			os.Exit(runnerCmd(os.Args[2:]))
		}
		os.Exit(sentinelCmd(log, os.Args[2:]))
	case "warden":
		os.Exit(wardenCmd(os.Args[2:]))
	case "finish-record":
		os.Exit(finishRecordCmd(log, os.Args[2:]))
	case "cover-report":
		os.Exit(coverCmd(log, os.Args[2:]))
	case "roster":
		fmt.Println(strings.Join(roster.Names(), "\n"))
	case "plan":
		os.Exit(planCmd(log, os.Args[2:]))
	case "confine":
		os.Exit(confineCmd(log, os.Args[2:]))
	case "build-tests":
		os.Exit(buildTestsCmd(log, os.Args[2:]))
	case "stash-test":
		os.Exit(stashTestCmd(log, os.Args[2:]))
	case "exec-test":
		os.Exit(execTestCmd(log, os.Args[2:]))
	case "check-test":
		os.Exit(checkTestCmd(log, os.Args[2:]))
	case "vet-module":
		os.Exit(vetModuleCmd(log, os.Args[2:]))
	case "vet-check":
		os.Exit(vetCheckCmd(log, os.Args[2:]))
	case "typecheck":
		os.Exit(typecheckCmd(log, os.Args[2:]))
	case "redundancy":
		os.Exit(redundancyCmd(log, os.Args[2:]))
	case "coverage-baseline":
		os.Exit(coverageBaselineCmd(log, os.Args[2:]))
	default:
		log.Errorf("unknown subcommand %q", os.Args[1])
		os.Exit(2)
	}
}

// sentinelCmd starts the runner and stands in for it to the invoker.
func sentinelCmd(log *run.Log, argv []string) int {
	self, err := os.Executable()
	if err != nil {
		log.Errorf("resolve the testrun binary: %v", err)
		return 1
	}
	argv, extra, err := forwardEvents(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 2
	}
	return life.Sentinel(self, append([]string{"run"}, argv...), extra, os.Stdout, os.Stderr, log)
}

// runnerEventsFD is where the runner holds the events stream: its first fd
// after the lifeline (life.Sentinel).
const runnerEventsFD = 4

// forwardEvents hands the invoker's --events-fd stream to the runner: the file
// rides as the runner's first extra file, and the argument names the fd the
// runner holds it at.
func forwardEvents(argv []string) ([]string, []*os.File, error) {
	out := append([]string(nil), argv...)
	for i, arg := range out {
		if arg != "--events-fd" || i+1 >= len(out) {
			continue
		}
		fd, err := strconv.Atoi(out[i+1])
		if err != nil || fd < 3 {
			return nil, nil, fmt.Errorf("--events-fd %q is not a file descriptor past stderr", out[i+1])
		}
		f := os.NewFile(uintptr(fd), "testrun-events")
		if f == nil {
			return nil, nil, fmt.Errorf("--events-fd %d is not an open file", fd)
		}
		out[i+1] = strconv.Itoa(runnerEventsFD)
		return out, []*os.File{f}, nil
	}
	return out, nil, nil
}

// eventsStream answers the runner's events stream at FD, made close-on-exec
// first, as the lifeline is (life.Lifeline).
//
// NO UNIT HOLDS THE STREAM. The runner leads a session of its own, outside the
// invoker's process group, and every unit it starts inherited the stream's
// write end, so the invoker's read of the stream ended only once the last of
// them had gone. A daemon whose exit cut a run killed the script's group and
// then waited out its whole exit deadline on a stream the cut runner's units
// still held (2026-11-15, `daemon.server.await_streams_ended`
// "RunTests=1").
func eventsStream(fd int) (*os.File, error) {
	stream := os.NewFile(uintptr(fd), "testrun-events")
	if stream == nil {
		return nil, fmt.Errorf("--events-fd %d is not an open file", fd)
	}
	syscall.CloseOnExec(fd)
	return stream, nil
}

// runnerCmd runs the suites, leading the run's session.
func runnerCmd(argv []string) int {
	log := life.CutLog(os.Getenv(ramdisk.EnvRunLog))
	// The role is this process's alone: a unit that runs testrun itself
	// starts a sentinel of its own.
	if err := os.Unsetenv(life.EnvRole); err != nil {
		log.Errorf("unset %s: %v", life.EnvRole, err)
		return 1
	}
	args, err := cli.ParseArgs(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	// Before anything is started: the run's PATH is the runner's own.
	if err := reuse.UseCanonicalPath(args.Module); err != nil {
		log.Errorf("%v", err)
		return 1
	}
	self, err := os.Executable()
	if err != nil {
		log.Errorf("resolve the testrun binary: %v", err)
		return 1
	}
	runner, err := life.StartRunner(reap.OSTable{}, reap.OSReap(log), life.WardenCommand{Name: self, Args: []string{"warden"}}, log)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	gone, err := life.Lifeline()
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	runner.CancelOnLifeline(gone, cancel)
	// THE RUN'S ROOT LIVES ON A RAM DISK on macOS (ramdisk), so the SQLite
	// files and everything else the suites write never reach the SSD the
	// owner's live store shares; a RAM disk that cannot be made falls back to
	// the disk, saying so.
	module, err := filepath.Abs(args.Module)
	if err != nil {
		log.Errorf("resolve the module root %s: %v", args.Module, err)
		return 1
	}
	// THE RUN'S RANK orders both of the host's shares it waits for: its RAM
	// disk's memory seat and its units' core seats (cores.Rank).
	rank, err := cores.Rank(os.Getenv)
	if err != nil {
		log.Errorf("rank the run for the host's memory and cores: %v", err)
		return runner.Finish(1, gone, func() error { return nil })
	}
	parent, prefix, release := runParent(ctx, cancel, log, module, runner, rank)
	if ctx.Err() != nil {
		// CUT BEFORE IT RAN: nothing is planned or run for a caller that is
		// gone; Finish reaps, releases and says the run was cut.
		return runner.Finish(1, gone, release)
	}
	histPath, err := history.DefaultPath(cli.RunConditions(prefix))
	if err != nil {
		log.Errorf("%v", err)
		return runner.Finish(1, gone, release)
	}
	code := runRooted(ctx, log, args, self, histPath, parent, prefix, runner, rank)
	return runner.Finish(code, gone, release)
}

// wardenCmd watches the runner's lifeline and, if the runner dies without
// releasing its run, reaps and releases it (internal/life).
func wardenCmd(argv []string) int {
	log := life.CutLog(os.Getenv(ramdisk.EnvRunLog))
	a, err := cli.ParseWardenArgs(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 2
	}
	m := ramdisk.Default(log)
	return life.Warden{
		Runner:   a.Runner,
		Since:    a.Since,
		Sentinel: a.Sentinel,
		Reap:     reap.OSReap(log),
		Release:  m.ReclaimRun,
		Log:      log,
	}.WatchLifeline()
}

// runRooted runs in a fresh temp root under parent and removes it after,
// once every process of the run is reaped.
func runRooted(ctx context.Context, log *run.Log, args cli.Args, self, histPath, parent string, prefix []string, runner *life.Runner, rank int) int {
	// THE RUN LIVES IN ITS OWN TEMP ROOT, and so does each unit under it
	// (run.OSExec). TMPDIR moves to the root, so even planning's
	// `go list`/`vitest list` write nothing in the user's temp directory.
	root, err := os.MkdirTemp(parent, "tr-")
	if err != nil {
		log.Errorf("create the run's temp root: %v", err)
		return 1
	}
	if err := runner.Root(root); err != nil {
		log.Errorf("%v", err)
		return 1
	}
	code := runIn(ctx, log, args, self, histPath, root, prefix, rank)
	// NOTHING OF THE RUN OUTLIVES IT: a unit's leftover (a test daemon, its
	// shim) dies here, and a root is never removed from under one.
	if err := runner.ReapSession(); err != nil {
		return 1
	}
	if err := os.RemoveAll(root); err != nil {
		log.Errorf("remove the run's temp root %s: %v", root, err)
		return 1
	}
	return code
}

// runParent checks the disk manager, reclaims every dead run's RAM disk, then
// makes this run's, and answers the directory the run's root goes in with the
// release to call after it. On a RAM disk it also exports
// ramdisk.EnvShortBase, the base the harnesses that need short, socket-safe
// roots make them in instead of /tmp. A leaked RAM disk or a disk manager that
// does not answer puts the run on the disk and opens the one workspace that
// investigates it. A RAM disk that dies under the run cuts it (cancel).
func runParent(ctx context.Context, cancel func(), log *run.Log, module string, runner *life.Runner, rank int) (string, []string, func() error) {
	disk := func() error { return nil }
	if runtime.GOOS != "darwin" {
		return run.DefaultTmpParent, nil, disk
	}
	m := ramdisk.Default(log)
	m.Own = runner.Members()
	m.Cut = ctx.Done()
	m.Rank, m.Workspace = rank, os.Getenv(seatwait.EnvWorkspace)
	m.Run = ramdisk.Timed(m.Run, func(call string, took time.Duration, err error) {
		if err != nil {
			log.Infof("ramdisk: %s failed after %s", call, took.Round(time.Millisecond))
			return
		}
		log.Infof("ramdisk: %s answered in %s", call, took.Round(time.Millisecond))
	})
	// NO REAP OF THE SESSION KILLS A DISK COMMAND MID-FLIGHT: the cut's reap
	// runs while the acquire or the release still asks the disk manager.
	m.Run = ramdisk.Unreaped(m.Run, runner.Unreaped)
	size, err := ramdisk.SizeFromEnv(os.Getenv)
	if err != nil {
		log.Errorf("RAM DISK UNAVAILABLE, this run's root falls back to the disk at %s: %v", run.DefaultTmpParent, err)
		return run.DefaultTmpParent, nil, disk
	}
	v, trouble, err := m.Setup(size)
	if errors.Is(err, seats.ErrCut) {
		// Not a RAM disk failure: the run is ending, and its caller asks
		// ctx.Err() before it plans anything.
		log.Infof("the run was cut while it waited for a RAM disk seat; it runs nothing")
		return run.DefaultTmpParent, nil, disk
	}
	if trouble != nil {
		log.Errorf("RAM DISK REFUSED, this run's root falls back to the disk at %s: %s", run.DefaultTmpParent, trouble)
		investigate(log, m, module, trouble)
		return run.DefaultTmpParent, nil, disk
	}
	if err != nil {
		log.Errorf("RAM DISK UNAVAILABLE, this run's root falls back to the disk at %s: %v", run.DefaultTmpParent, err)
		return run.DefaultTmpParent, nil, disk
	}
	// A DISK THAT DIES UNDER THE RUN CUTS IT AT ONCE (ramdisk.WatchLoss):
	// every unit still running out of it can only fault from then on.
	if err := v.WatchLoss(func() { runner.Cut(fmt.Sprintf("its RAM disk %s, mounted at %s, is gone", v.Device, v.Mount), cancel) }); err != nil {
		if relErr := v.Release(); relErr != nil {
			err = errors.Join(err, fmt.Errorf("release the RAM disk: %w", relErr))
		}
		log.Errorf("RAM DISK UNAVAILABLE, this run's root falls back to the disk at %s: %v", run.DefaultTmpParent, err)
		return run.DefaultTmpParent, nil, disk
	}
	if err := os.Setenv(ramdisk.EnvShortBase, v.Mount); err != nil {
		log.Errorf("export %s: %v", ramdisk.EnvShortBase, err)
	}
	log.Infof("the run's root is on a %d MiB RAM disk at %s (%s); units run at the %s I/O tier", size, v.Mount, v.Device, ramdisk.UnitIOTier)
	v.WatchUse(ramdisk.UseEvery)
	return v.Mount, ramdisk.UnitPrefix(), func() error {
		if err := v.Release(); err != nil {
			return fmt.Errorf("release the run's RAM disk: %w", err)
		}
		return nil
	}
}

// investigate opens the workspace that investigates the trouble, unless one
// is open already, saying which at INFO and any failure at ERROR.
func investigate(log *run.Log, m ramdisk.Manager, module string, trouble *ramdisk.Trouble) {
	home, err := os.UserHomeDir()
	if err != nil {
		log.Errorf("the RAM disk investigation workspace was not created: resolve the home directory: %v", err)
		return
	}
	zettel, err := zettelhome.Resolve()
	if err != nil {
		log.Errorf("the RAM disk investigation workspace was not created: %v", err)
		return
	}
	dispatch := os.Getenv(ramdisk.EnvDispatch)
	if dispatch == "" {
		// The INSTALLED front door, which runs the main checkout's build.
		dispatch = filepath.Join(home, ".claude", "skills", "zettel-workspaces", "zettel")
	}
	inv := ramdisk.Investigation{
		Module:   module,
		Git:      ramdisk.RunBounded,
		Dispatch: ramdisk.ScriptDispatch(dispatch, ramdisk.DispatchBound),
		StateDir: zettel.State(),
		RunLog:   os.Getenv(ramdisk.EnvRunLog),
	}
	out, err := m.EnsureInvestigation(inv, trouble)
	switch {
	case err != nil:
		log.Errorf("the RAM disk investigation workspace was not created: %v", err)
	case out.Existing != "":
		log.Infof("a RAM disk investigation workspace is already open (%s); no other is created", out.Existing)
	default:
		log.Infof("dispatched the RAM disk investigation workspace %q through %s", ramdisk.InvestigationName, dispatch)
	}
}

func runIn(ctx context.Context, log *run.Log, args cli.Args, self, histPath, root string, prefix []string, rank int) (code int) {
	// THE PUSH'S TARGET LEAVES THE ENVIRONMENT before any unit starts, so a
	// test that runs testrun again never pushes into the owner's store.
	metricsTarget, err := testtimes.TakeTarget()
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	if err := os.Setenv("TMPDIR", root); err != nil {
		log.Errorf("point TMPDIR at the run's temp root %s: %v", root, err)
		return 1
	}
	for name, dir := range cli.RunArtifactsEnv(os.Getenv(ramdisk.EnvRunLog), os.Getenv) {
		if err := os.Setenv(name, dir); err != nil {
			log.Errorf("point %s at the run's artifacts %s: %v", name, dir, err)
			return 1
		}
		log.Infof("a failing test's whole logs are kept under %s (%s)", dir, name)
	}
	work, err := os.MkdirTemp(root, "work-")
	if err != nil {
		log.Errorf("create the run's scratch directory: %v", err)
		return 1
	}
	// THE HOST'S CORE BUDGET (package cores): this run and every other on
	// the host hold their units' cores from one pool of seats, and the run
	// plans on the whole budget. A run nested inside another's unit is
	// refused before it could wait on its own ancestor's seats, and every
	// unit this run starts is marked so a run inside it is refused in turn.
	if err := cores.Check(os.Getenv); err != nil {
		log.Errorf("%v", err)
		return 1
	}
	plan, err := cores.PlanFor(os.Getenv, runtime.NumCPU(), cores.DefaultDir, filepath.Join(work, "cores"))
	if err != nil {
		log.Errorf("size the run: %v", err)
		return 1
	}
	slots := plan.Budget
	if err := os.Setenv(cores.NestedEnv, strconv.Itoa(os.Getpid())); err != nil {
		log.Errorf("mark the run's units as holding core seats (%s): %v", cores.NestedEnv, err)
		return 1
	}
	if plan.Governed {
		log.Infof("core budget: up to %d seats of the host's %d cores, shared by every test run on the host through %s; the CPU governor holds %s; this run ranks %d", slots, runtime.NumCPU(), cores.DefaultDir, cores.LimitsSaid(), rank)
	} else {
		if err := os.MkdirAll(plan.Dir, 0o755); err != nil {
			log.Errorf("create the ungoverned run's own core pool %s: %v", plan.Dir, err)
			return 1
		}
		log.Infof("core budget: the whole host, %d seats for its %d cores at %.0f cores a seat, from this run's own pool %s, with no CPU governor: a queue bypass holder's run (%s); this run ranks %d", slots, runtime.NumCPU(), cores.UngovernedSeatCores, plan.Dir, cores.UngovernedEnv, rank)
	}
	// THE GO BUILD CACHE every unit's go commands share, resolved in the
	// environment the units inherit, so its trim is kept out of their time
	// limits (gocache.Guard).
	goCacheDir, err := gocache.Dir(os.Environ())
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	// THE HOST'S CORE SEATS, taken before planning: the planning's `go list`
	// holds one as a unit does (reuse.HeldGoList).
	host := cores.NewHost(plan.Dir, slots, rank, os.Getpid(), log)
	reuseDeps, err := reuse.HostDeps(args.Module, self, work, &host, log)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	// What git ignores, for the suites whose tests read sources alone.
	ignoredList := filepath.Join(work, "ignored.json")
	if err := testenv.WriteIgnored(ignoredList, testenv.IgnoredList{Repo: reuseDeps.Repo, Ignored: reuseDeps.Ignored}); err != nil {
		log.Errorf("%v", err)
		return 1
	}
	ctx, stop := signal.NotifyContext(ctx, syscall.SIGINT, syscall.SIGTERM)
	defer stop()
	var emitter *events.Emitter
	if args.EventsFD > 0 {
		stream, err := eventsStream(args.EventsFD)
		if err != nil {
			log.Errorf("%v", err)
			return 1
		}
		defer stream.Close()
		emitter = events.New(stream, log)
	}
	if emitter != nil {
		host.WaitingForCPU = func(id string, state cores.CPUState) {
			emitter.WaitingForCPU(id, state.BusyPercent, state.CapPercent)
		}
		host.CPUWaitEnded = emitter.CPUWaitEnded
	}
	// THE CPU GOVERNOR (cores.Governor): every run offers to govern the
	// host's tests, and the first to hold the role does until it exits.
	ticker := time.NewTicker(cores.Tick)
	defer ticker.Stop()
	// The run's loops are joined, not only cancelled, before the run's reap
	// (life.Background): a loop left running starts commands the reap finds.
	background := life.NewBackground(ctx, life.JoinBound, time.After, log)
	defer func() {
		if err := background.Stop(); err != nil {
			code = 1
		}
	}()
	if plan.Governed {
		// The tests' own CPU: every process carrying the mark this run, and
		// every other, sets on its units (cores.TestsCPU).
		marked, err := proctable.NewMarked(cores.NestedEnv)
		if err != nil {
			log.Errorf("read the tests' own CPU for the CPU governor: %v", err)
			return 1
		}
		testsCPU := &cores.TestsCPU{Scan: marked.Scan}
		// Each unit's own CPU, by the tag the runner sets on every unit
		// (cores.UnitEnv), so the governor counts a just-started unit once.
		unitMarked, err := proctable.NewMarked(cores.UnitEnv)
		if err != nil {
			log.Errorf("read each unit's own CPU for the CPU governor: %v", err)
			return 1
		}
		unitsCPU := &cores.TestsCPU{Scan: unitMarked.Scan}
		// The host's power, which sets the governor's limits (cores.Limits).
		power := &hostpower.Host{}
		readPower := func() (cores.HostPower, error) {
			return cores.ReadHostPower(power, power.EnergyMode, power.LidClosedAwake)
		}
		background.Go("the CPU governor", (&cores.Governor{Pool: host.Pool, NumCPU: runtime.NumCPU(), Read: hostcpu.Read, Tests: testsCPU.Read, Units: unitsCPU.ReadByMark, Power: readPower, Now: time.Now, Ticks: ticker.C, Log: log}).Run)
	}
	// EACH TEST'S CPU (cputime): measured only for a run that pushes its
	// times, since every read scans the user's processes.
	var unitCPU run.UnitCPU
	// EACH UNIT'S CPU SO FAR (cputime.Meter): read in every run, since every
	// unit's time limit is decided by it.
	meterMarked, err := proctable.NewMarked(cores.UnitEnv)
	if err != nil {
		log.Errorf("read the units' CPU for their time limits: %v", err)
		return 1
	}
	meterTicks := time.NewTicker(cores.Tick)
	defer meterTicks.Stop()
	meter := &cputime.Meter{Read: (&cores.TestsCPU{Scan: meterMarked.Scan}).ReadGrowthByMark, Ticks: meterTicks.C, Log: log, Pid: os.Getpid()}
	background.Go("the units' CPU meter", meter.Run)
	if metricsTarget.Enabled() {
		tagged, err := proctable.NewMarked(cores.UnitEnv)
		if err != nil {
			log.Errorf("read the units' CPU for each test's share: %v", err)
			return 1
		}
		cpuTicks := time.NewTicker(cputime.Every)
		defer cpuTicks.Stop()
		sampler := &cputime.Sampler{Read: (&cores.TestsCPU{Scan: tagged.Scan}).ReadGrowthByMark, Now: time.Now, Ticks: cpuTicks.C, Log: log, Pid: os.Getpid()}
		background.Go("the units' CPU sampler", sampler.Run)
		unitCPU = sampler
	}
	return cli.Run(ctx, cli.Deps{
		CPU:         unitCPU,
		Used:        meter,
		Events:      emitter,
		Reuse:       reuse.Runner{Deps: reuseDeps, Files: func() ([]string, error) { return reuse.ExecRepoFiles(reuseDeps.Repo) }},
		Log:         log,
		Exec:        run.OSExec{Log: log, Grace: run.KillGrace, TmpParent: root, Prefix: prefix},
		Clock:       run.WallClock{},
		At:          run.AtDeadline,
		GoCache:     &gocache.Guard{Dir: goCacheDir, Clock: run.WallClock{}, Trim: gocache.GoTrim, Bound: gocache.TrimBound, Log: log},
		Slots:       slots,
		Cores:       host,
		HistoryPath: histPath,
		Build:       suites.Build,
		Lister:      suites.Lister{},
		Git:         gitinfo.Head,
		Self:        self,
		Work:        work,
		IgnoredList: ignoredList,
		Pid:         os.Getpid(),
		RunLog:      os.Getenv(ramdisk.EnvRunLog),
		Metrics:     metricsTarget,
		Roster:      roster.Lookup,
		Admission:   host.Admission,
		PushTimes: func(ctx context.Context, target testtimes.Target, report testtimes.Report, at time.Time) error {
			return testtimes.Push(ctx, http.DefaultClient, target, report, at)
		},
	}, args)
}

func finishRecordCmd(log *run.Log, argv []string) int {
	a, err := cli.ParseFinishRecordArgs(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	moduleRoot, err := filepath.Abs(a.Module)
	if err != nil {
		log.Errorf("resolve the module root %s: %v", a.Module, err)
		return 1
	}
	return cli.FinishRecord(cli.Deps{Log: log, Git: gitinfo.Head}, moduleRoot, a.RecordOut)
}

func coverCmd(log *run.Log, argv []string) int {
	a, err := cli.ParseCoverArgs(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 2
	}
	if err := cover.Report(cover.GoTool, os.Stdout, a.Name, a.Module, a.CovDirs); err != nil {
		log.Errorf("%v", err)
		return 1
	}
	return 0
}

// coverageBaselineCmd merges a finished --coverage run into each coverage
// system's statement coverage: every tier in a whole-roster run, the selected
// suites' tiers, labeled partial, in a run of a selection (internal/cover,
// baseline.go).
func coverageBaselineCmd(log *run.Log, argv []string) int {
	a, err := cover.ParseBaselineArgs(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 2
	}
	goSystems, err := suites.SystemModules(suites.Layout{Module: a.Module})
	if err != nil {
		log.Errorf("coverage-baseline: %v", err)
		return 1
	}
	var vitest []string
	for _, name := range roster.CoverageSystems {
		if s, ok := roster.Lookup(name); ok && s.Kind == roster.Vitest {
			vitest = append(vitest, name)
		}
	}
	f, err := cover.RunBaseline(cover.GoTool, a, goSystems, vitest, time.Now())
	if err != nil {
		log.Errorf("coverage-baseline of %s at %s: %v", a.Work, a.Commit, err)
		return 1
	}
	for _, line := range cover.SystemLines(f) {
		log.Infof("coverage-baseline: %s", line)
	}
	log.Infof("coverage-baseline: wrote %s; it becomes testrun/coverage-baseline.json only by the owner's decision", a.Out)
	// THE SHIM'S E2E REACH is reported beside the baseline, never merged
	// into it (internal/cover/shime2e.go).
	root, err := cover.CoverRoot(a)
	if err != nil {
		log.Errorf("coverage-baseline: the shim's e2e reach: %v", err)
		return 1
	}
	reach, err := cover.ShimE2EReach(cover.Command, filepath.Join(a.Module, "agent-shim", "claude", "shim", "node_modules", ".bin", "c8"),
		root, filepath.Join(filepath.Dir(a.Out), "shim-e2e-coverage"))
	if err != nil {
		log.Errorf("coverage-baseline: the shim's e2e reach: %v", err)
		return 1
	}
	if len(reach) == 0 {
		log.Infof("coverage-baseline: no shim e2e reach in this run (the e2e suite did not run under coverage)")
	}
	for _, line := range reach {
		log.Infof("coverage-baseline: shim e2e reach, reported and not merged: %s", line)
	}
	return 0
}

// redundancyCmd is `testrun redundancy go|vitest|report`.
func redundancyCmd(log *run.Log, argv []string) int {
	if len(argv) == 0 {
		log.Errorf("usage: testrun redundancy go|vitest|report ... | --request FILE --repo DIR")
		return 2
	}
	if argv[0] == "--request" {
		// THE DAEMON'S FORM (zettel.v1.RunRedundancy): a request file,
		// lowered onto the very flags a command line would carry.
		dir, err := os.MkdirTemp("", "testrun-redundancy-request-")
		if err != nil {
			log.Errorf("redundancy: make the request's scratch directory: %v", err)
			return 1
		}
		defer os.RemoveAll(dir) //nolint:errcheck // a scratch directory the run is done with
		lowered, err := redundancyRequestArgv(argv, dir)
		if err != nil {
			log.Errorf("redundancy: %v", err)
			return 2
		}
		log.Infof("redundancy: the request runs as testrun redundancy %s", strings.Join(lowered, " "))
		return redundancyCmd(log, lowered)
	}
	switch argv[0] {
	case "go":
		ctx, stop := proc.Interrupted(context.Background())
		defer stop()
		return gomeasure.Command(ctx, log, argv[1:], gomeasure.OSExec)
	case "vitest":
		ctx, stop := proc.Interrupted(context.Background())
		defer stop()
		return vitestmeasure.Command(ctx, log, argv[1:], proc.OSExec)
	case "report":
		return redundancy.ReportCommand(log, argv[1:], os.Stdout)
	}
	log.Errorf("unknown redundancy subcommand %q", argv[0])
	return 2
}

// redundancyRequestArgv reads `--request FILE --repo DIR` and answers the
// command line the request asks for, writing the files its flags name under
// dir.
func redundancyRequestArgv(argv []string, dir string) ([]string, error) {
	var path, repo string
	for i := 0; i < len(argv); i++ {
		if i+1 >= len(argv) {
			return nil, fmt.Errorf("%s needs a value", argv[i])
		}
		switch argv[i] {
		case "--request":
			path = argv[i+1]
		case "--repo":
			repo = argv[i+1]
		default:
			return nil, fmt.Errorf("unknown argument %q, expected --request FILE --repo DIR", argv[i])
		}
		i++
	}
	if path == "" || repo == "" {
		return nil, errors.New("--request FILE and --repo DIR are both required")
	}
	req := &testrunv1.RedundancyRequest{}
	if err := protofile.Read(path, req); err != nil {
		return nil, fmt.Errorf("read the request: %w", err)
	}
	return request.Argv(req, repo, dir)
}

// confineCmd is a keyed unit's launcher: it scrubs the environment and execs
// the unit's command under its suite's profile. It returns only on failure.
func confineCmd(log *run.Log, argv []string) int {
	c, err := reuse.ParseConfine(argv)
	if err != nil {
		log.Errorf("%v", err)
		return 2
	}
	log.Errorf("%v", reuse.Exec(c, os.Environ()))
	return 1
}

// buildTestsCmd is a Go module's one build unit (internal/gobuild): every
// unit-test binary of the module, built by one `go test` command.
func buildTestsCmd(log *run.Log, argv []string) int {
	o, err := gobuild.ParseBuildArgs(argv)
	if err != nil {
		log.Errorf("build-tests: %v", err)
		return 2
	}
	self, err := os.Executable()
	if err != nil {
		log.Errorf("build-tests: resolve the testrun binary: %v", err)
		return 1
	}
	o.Self = self
	res, err := gobuild.Build(o, execGoTest)
	if err != nil {
		log.Errorf("build-tests of %d packages in %s: %v", len(o.Packages), o.Module, err)
		return 1
	}
	log.Infof("build-tests: built %d of %d test binaries in %s", len(res.Built), len(o.Packages), o.Module)
	for _, rel := range slices.Sorted(maps.Keys(res.Failed)) {
		log.Errorf("build-tests: %s did not compile; its test units fail with this output:\n%s", rel, res.Failed[rel])
	}
	return 0
}

// execGoTest is gobuild.GoTest over the real go command. A package that did
// not compile exits go test 1; the -json stream says which, and
// gobuild.Build judges the rest.
func execGoTest(dir string, args, env []string) ([]byte, []byte, error) {
	cmd := exec.Command("go", args...)
	cmd.Dir = dir
	cmd.Env = append(os.Environ(), env...)
	stdout, stderr, _, err := command.Verdict(cmd)
	return stdout, stderr, err
}

// stashTestCmd is the module build's -exec (gobuild.Stash): `testrun
// stash-test -module DIR -bindir DIR BINARY ARGS...`, run in the package's
// directory.
func stashTestCmd(log *run.Log, argv []string) int {
	if len(argv) < 5 || argv[0] != "-module" || argv[2] != "-bindir" {
		log.Errorf("stash-test: usage: stash-test -module DIR -bindir DIR BINARY [ARGS...], got %q", argv)
		return 2
	}
	cwd, err := os.Getwd()
	if err != nil {
		log.Errorf("stash-test: read the working directory: %v", err)
		return 1
	}
	if err := gobuild.Stash(argv[1], argv[3], cwd, argv[4]); err != nil {
		log.Errorf("stash-test of %s in %s: %v", argv[4], cwd, err)
		return 1
	}
	return 0
}

// execTestCmd is a Go test unit's command (gobuild.ExecTest): `testrun
// exec-test BINARY ARGS...`.
func execTestCmd(log *run.Log, argv []string) int {
	if len(argv) < 1 {
		log.Errorf("exec-test: usage: exec-test BINARY [ARGS...]")
		return 2
	}
	// The termination signals are the binary's to act on: this process
	// forwards them and outlives it (gobuild.ExecTest). SIGQUIT is caught
	// too, so the runner's kill of the unit's group makes the binary dump its
	// goroutines, not this process.
	signals := make(chan os.Signal, 4)
	signal.Notify(signals, syscall.SIGTERM, syscall.SIGINT, syscall.SIGHUP, syscall.SIGQUIT)
	code, err := gobuild.ExecTest(argv[0], argv[1:], os.Stdout, os.Stderr, time.Now, signals)
	if err != nil {
		log.Errorf("exec-test %s: %v", argv[0], err)
		return 1
	}
	return code
}

// checkTestCmd is the unit of a package whose test files hold no test
// (gobuild.Check): compiling them is its whole check.
func checkTestCmd(log *run.Log, argv []string) int {
	if len(argv) != 1 {
		log.Errorf("check-test: usage: check-test BINARY, got %q", argv)
		return 2
	}
	if err := gobuild.Check(argv[0], os.Stdout); err != nil {
		log.Errorf("check-test %s: %v", argv[0], err)
		return 1
	}
	return 0
}

// vetModuleCmd is `testrun vet-module`: one module pass's vet, each
// package's verdict written for its check unit (internal/govet).
func vetModuleCmd(log *run.Log, argv []string) int {
	o, err := govet.ParseArgs(argv)
	if err != nil {
		log.Errorf("vet-module: %v", err)
		return 2
	}
	res, err := govet.Vet(o, govet.Exec)
	if err != nil {
		log.Errorf("vet-module of %d packages in %s: %v", len(o.Packages), o.Module, err)
		return 1
	}
	log.Infof("vet-module: %d of %d packages passed vet in %s", len(res.Passed), len(o.Packages), o.Module)
	for _, rel := range slices.Sorted(maps.Keys(res.Failed)) {
		log.Errorf("vet-module: %s did not pass vet; its vet unit fails with:\n%s", rel, res.Failed[rel])
	}
	return 0
}

// vetCheckCmd is `testrun vet-check RESULT`: a package's vet unit, failing
// with the package's findings when it did not pass the module's vet.
func vetCheckCmd(log *run.Log, argv []string) int {
	if len(argv) != 1 {
		log.Errorf("vet-check: usage: vet-check RESULT, got %q", argv)
		return 2
	}
	if err := govet.Check(argv[0], os.Stdout); err != nil {
		log.Errorf("vet-check %s: %v", argv[0], err)
		return 1
	}
	return 0
}

// typecheckCmd is `testrun typecheck -name SUITE -- COMMAND...`: the
// TypeScript package in the working directory's typecheck, COMMAND, run
// incrementally from the host's seed (internal/typecheck).
func typecheckCmd(log *run.Log, argv []string) int {
	if len(argv) < 4 || argv[0] != "-name" || argv[2] != "--" {
		log.Errorf("typecheck: usage: typecheck -name SUITE -- COMMAND..., got %q", argv)
		return 2
	}
	name, command := argv[1], argv[3:]
	pkgDir, err := os.Getwd()
	if err != nil {
		log.Errorf("typecheck %s: read the working directory: %v", name, err)
		return 1
	}
	seeds, err := typecheck.DefaultSeedDir()
	if err != nil {
		log.Errorf("typecheck %s: %v", name, err)
		return 1
	}
	runCommand := func() error {
		cmd := exec.Command(command[0], command[1:]...)
		cmd.Stdout, cmd.Stderr = os.Stdout, os.Stderr
		return cmd.Run()
	}
	if err := typecheck.Run(pkgDir, name, seeds, runCommand, log); err != nil {
		log.Errorf("%v", err)
		return 1
	}
	return 0
}

// planCmd prints what `run` with the same arguments would run and reuse,
// running nothing.
func planCmd(log *run.Log, argv []string) int {
	asJSON := false
	var rest []string
	for _, a := range argv {
		if a == "--json" {
			asJSON = true
			continue
		}
		rest = append(rest, a)
	}
	args, err := cli.ParseArgs(rest)
	if err != nil {
		log.Errorf("%v", err)
		return 2
	}
	// A plan resolves tools as the run it describes does.
	if err := reuse.UseCanonicalPath(args.Module); err != nil {
		log.Errorf("%v", err)
		return 2
	}
	self, err := os.Executable()
	if err != nil {
		log.Errorf("resolve the testrun binary: %v", err)
		return 1
	}
	work, err := os.MkdirTemp("", "testrun-plan-")
	if err != nil {
		log.Errorf("create the plan's scratch directory: %v", err)
		return 1
	}
	defer os.RemoveAll(work)
	// The plan's own notes go to stderr, so --json leaves stdout one document.
	quiet := &run.Log{Out: os.Stderr, Err: os.Stderr}
	// A PLAN'S LISTINGS ARE TEST LOAD as a run's are: they hold the host's
	// core seats (reuse.HeldGoList).
	rank, err := cores.Rank(os.Getenv)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	seatPlan, err := cores.PlanFor(os.Getenv, runtime.NumCPU(), cores.DefaultDir, filepath.Join(work, "cores"))
	if err != nil {
		log.Errorf("size the plan's core seats: %v", err)
		return 1
	}
	host := cores.NewHost(seatPlan.Dir, seatPlan.Budget, rank, os.Getpid(), quiet)
	d, err := reuse.HostDeps(args.Module, self, work, &host, quiet)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	var selected []roster.Suite
	for _, s := range roster.Suites {
		if args.Selects(s.Name) {
			selected = append(selected, s)
		}
	}
	r := reuse.Runner{Deps: d, Files: func() ([]string, error) { return reuse.ExecRepoFiles(d.Repo) }}
	layout := suites.Layout{Repo: d.Repo, Module: d.Module, Work: work, Self: self}
	sandboxErr := r.Probe()
	var verdicts []reuse.SuiteVerdict
	for _, s := range selected {
		u, err := suites.Build(layout, s)
		if err != nil {
			log.Errorf("%s could not be planned: %v", s.Name, err)
			return 1
		}
		v, err := r.Decide(s, u, args.ReuseMode(), sandboxErr)
		if err != nil {
			log.Errorf("%v", err)
			return 1
		}
		verdicts = append(verdicts, v)
	}
	unplaced, err := r.Unplaced(verdicts)
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	doc := reuse.BuildPlan(verdicts, unplaced, sandboxErr == nil)
	if asJSON {
		err = reuse.WritePlanJSON(os.Stdout, doc)
	} else {
		err = reuse.WritePlanText(os.Stdout, doc)
	}
	if err != nil {
		log.Errorf("%v", err)
		return 1
	}
	return 0
}
