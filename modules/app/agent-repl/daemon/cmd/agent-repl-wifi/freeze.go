// Package main is the persistent-wifi service: the lid and power-source
// watchers, the power settings, the display sleep, the application freeze
// and the Wi-Fi failover, served to the daemon over a socket a socket holder
// owns (internal/wifirpc). It is its own process so a daemon restart or
// deploy never stops the failover, and a fault in it never takes the daemon
// down.
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"syscall"

	"agent-repld/internal/appfreeze"
	"agent-repld/internal/childproc"
	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agent-repld/internal/persistentwifi"
	"agent-repld/internal/recordlock"
	"agent-repld/internal/scriptrunner"

	"agentrepl/logging/procstat"
)

// thawGuardVerb runs the thaw guard (appfreeze.RunGuard): the process each
// service life starts so its frozen applications never outlive every one.
const thawGuardVerb = "thaw-guard"

// freezeDir is the frozen set's directory under the state root, the same one
// the daemon once kept it in, so a frozen set an earlier life left is adopted.
func freezeDir(stateDir string) string { return filepath.Join(stateDir, "persistent-wifi") }

// energyRecord is the store of the energy mode the quiet state recorded,
// beside the frozen set, which the service and its thaw guard both read.
func energyRecord(stateDir string) persistentwifi.EnergyFileStore {
	return persistentwifi.EnergyFileStore{Path: filepath.Join(freezeDir(stateDir), persistentwifi.EnergyRecordFile)}
}

// storedMode is the store of the user's own mode choice, beside the energy
// mode's record.
func storedMode(stateDir string) persistentwifi.StoredModeFileStore {
	return persistentwifi.StoredModeFileStore{Path: filepath.Join(freezeDir(stateDir), persistentwifi.StoredModeFile)}
}

// warpPause is the store of the WARP pause the service made, beside the
// energy mode's record, which the service and its thaw guard both read.
func warpPause(stateDir string) persistentwifi.WarpPauseFileStore {
	return persistentwifi.WarpPauseFileStore{Path: filepath.Join(freezeDir(stateDir), persistentwifi.WarpPauseFile)}
}

// The service keeps these for its whole life, so the kernel releases them only
// at its death: the shared hold on the frozen set's owners file and the write
// end of its guard's pipe. Neither is ever released by the service.
var (
	ownersHold *recordlock.Shared
	guardPipe  *os.File
)

// buildFreezer builds the application freezer for the quiet state. A REAL
// HOST holds the frozen set's ownership shared and starts its thaw guard
// before anything reads the set; a fake host (the harness's) does neither
// and signals no process, since its process table is a fake tool's.
func buildFreezer(cfg persistentwifi.Config, runner appfreeze.Runner, stateDir, selfExe string, peers func() []int, telemetry appfreeze.Telemetry, log dlog.Logger) (*appfreeze.Freezer, error) {
	dir := freezeDir(stateDir)
	signal := appfreeze.Signaler(appfreeze.KillSignaler)
	spawns := appfreeze.SpawnSource(appfreeze.KernelSpawns)
	processes := appfreeze.PSLister(runner, cfg.Tools.Ps)
	if cfg.Platform == "linux" {
		// LINUX NAMES A PROCESS'S EXECUTABLE ONLY IN /proc, and reports no
		// process start to an unprivileged follower, so an application
		// started while the lid is closed is frozen only by a later read.
		processes = appfreeze.ProcLister(procstat.New("/proc"))
		spawns = idleSpawns
		log.Info("daemon.appfreeze", "Linux reports no process start to an unprivileged follower; an application started while the lid is closed is frozen only by a later read", dlog.Context{"apps": cfg.FreezeApps})
	}
	if cfg.FakeLid != "" {
		signal = refuseSignal
		spawns = idleSpawns
	} else {
		if err := os.MkdirAll(dir, 0o700); err != nil {
			return nil, fmt.Errorf("agent-repl-wifi: make the frozen set's directory: %w", err)
		}
		owners, err := appfreeze.HoldOwnership(filepath.Join(dir, appfreeze.OwnersFile), appfreeze.GuardThawBound)
		if err != nil {
			return nil, fmt.Errorf("agent-repl-wifi: %w", err)
		}
		ownersHold = owners
		if err := startThawGuard(selfExe, stateDir, log); err != nil {
			return nil, err
		}
	}
	home, err := os.UserHomeDir()
	if err != nil {
		return nil, fmt.Errorf("agent-repl-wifi: resolve the home directory for the freezer's protection: %w", err)
	}
	freezer, err := appfreeze.New(appfreeze.Deps{
		Apps:      cfg.FreezeApps,
		Processes: processes,
		AppOf:     appfreeze.AppMatcherFor(cfg.Platform),
		Signal:    signal,
		Store:     appfreeze.FileStore{Path: filepath.Join(dir, appfreeze.RecordFile)},
		Spawns:    spawns,
		Protection: appfreeze.Protection{
			// THE SERVICE AND EVERY CONNECTED DAEMON ARE PROTECTED, each with
			// its ancestors and descendants: the daemon's shims and agent
			// sessions descend from it. The service learns each daemon's pid
			// from the kernel on its connection (wifirpc.Peers), so the
			// protection follows the connection and no checkout path is named.
			Selves: func() []int { return append([]int{os.Getpid()}, peers()...) },
			// The binaries the service itself runs from, and the cache the
			// store, the sidecar and the shims run from.
			PathPrefixes: []string{filepath.Dir(selfExe), filepath.Join(home, ".cache", "agent-repl")},
		},
		Log:       log,
		Telemetry: telemetry,
	})
	if err != nil {
		return nil, fmt.Errorf("agent-repl-wifi: build the application freezer: %w", err)
	}
	return freezer, nil
}

// refuseSignal is a fake host's signaler: it signals nothing, so a harness
// that names applications to freeze never reaches a real process.
func refuseSignal(pid int, _ syscall.Signal) error {
	return fmt.Errorf("a fake host signals no process (pid %d)", pid)
}

// idleSpawns is a fake host's source of process starts: its follower
// reports none, so a harness's fake process table is read only when the
// quiet state asks.
func idleSpawns() (appfreeze.SpawnFollower, error) { return idleFollower{}, nil }

type idleFollower struct{}

func (idleFollower) FollowForks(int) (bool, error) { return true, nil }
func (idleFollower) FollowExec(int) (bool, error)  { return true, nil }
func (idleFollower) Wait(ctx context.Context) error {
	<-ctx.Done()
	return ctx.Err()
}
func (idleFollower) Close() {}

// startThawGuard starts this service's thaw guard in a session of its own, so
// it outlives the service, handing it the read end of a pipe whose write end
// the service holds for life (processHolds): the pipe's end of file is the
// daemon's death, however it dies. A guard that ends while the service lives
// is recorded at ERROR.
func startThawGuard(selfExe, stateDir string, log dlog.Logger) error {
	const op = "daemon.appfreeze.guard"
	r, w, err := os.Pipe()
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: make the thaw guard's pipe: %w", err)
	}
	cmd := childproc.Command(childproc.Stable, selfExe, thawGuardVerb, "-state-dir", stateDir)
	cmd.ExtraFiles = []*os.File{r}
	cmd.SysProcAttr = &syscall.SysProcAttr{Setsid: true}
	if err := cmd.Start(); err != nil {
		_ = r.Close()
		_ = w.Close()
		return fmt.Errorf("agent-repl-wifi: start the thaw guard: %w", err)
	}
	_ = r.Close()
	guardPipe = w
	log.Info(op, "the thaw guard is watching this service", dlog.Context{"guard_pid": cmd.Process.Pid})
	// A STANDING WATCH: the guard outlives the service by design, so the wait
	// ends only if the guard exits first, which is recorded.
	inflight.Standing(func() {
		err := cmd.Wait()
		cause := "exited"
		if err != nil {
			cause = err.Error()
		}
		log.Error(op, "the thaw guard ended while its service lives; a frozen application would not be thawed if this service died without a successor",
			dlog.Context{"guard_pid": cmd.Process.Pid, "cause": cause})
	})
	return nil
}

// runThawGuard is the thaw-guard verb: fd 3 is its service's pipe.
func runThawGuard(args []string, stderr io.Writer) int {
	fs := flag.NewFlagSet(thawGuardVerb, flag.ContinueOnError)
	fs.SetOutput(stderr)
	stateDir := fs.String("state-dir", "", "the state root")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	if *stateDir == "" {
		fmt.Fprintln(stderr, "thaw-guard: -state-dir is required")
		return 2
	}
	surfaces, _, err := dlog.OpenSurfaces(filepath.Join(*stateDir, "logs", "thaw-guard.run.log"))
	if err != nil {
		fmt.Fprintf(stderr, "thaw-guard: open the log: %v\n", err)
		return 1
	}
	defer func() { _ = surfaces.Close() }()
	pipe := os.NewFile(3, "daemon-pipe")
	if pipe == nil {
		surfaces.Global().Error("daemon.appfreeze.guard", "the thaw guard was started without its service's pipe", nil)
		return 1
	}
	log := surfaces.Global()
	// The guard runs only on a real host (buildFreezer), so its tools are the
	// environment's, exactly the service's.
	wifiConfig, err := persistentwifi.ConfigFromEnv(os.Getenv)
	if err != nil {
		log.Error("daemon.appfreeze.guard", "the thaw guard could not resolve the persistent-wifi config", dlog.Context{"cause": err.Error()})
		return 1
	}
	runner, err := scriptrunner.New(log)
	if err != nil {
		log.Error("daemon.appfreeze.guard", "the thaw guard could not build its tool runner", dlog.Context{"cause": err.Error()})
		return 1
	}
	host, err := persistentwifi.NewHost(wifiConfig, runner, nil, "")
	if err != nil {
		log.Error("daemon.appfreeze.guard", "the thaw guard could not build the persistent-wifi host", dlog.Context{"cause": err.Error()})
		return 1
	}
	dir := freezeDir(*stateDir)
	err = appfreeze.RunGuard(appfreeze.GuardDeps{
		DaemonGone: appfreeze.PipeGone(pipe),
		TryOwn:     appfreeze.RecordTryOwn(filepath.Join(dir, appfreeze.OwnersFile)),
		Store:      appfreeze.FileStore{Path: filepath.Join(dir, appfreeze.RecordFile)},
		Signal:     appfreeze.KillSignaler,
		Log:        log,
		// THE GUARD UNDOES THE QUIET STATE NO DAEMON IS LEFT TO UNDO: the
		// energy mode it recorded is restored as well as the frozen set
		// thawed, since the lid may open with no service to restore it. A
		// WARP the service paused on the hotspot is connected again too.
		AlsoRestore: func() error {
			ctx := context.Background()
			return errors.Join(
				persistentwifi.GuardRestoreEnergy(ctx, host, energyRecord(*stateDir), log),
				persistentwifi.GuardResumeWarp(ctx, persistentwifi.NewWarp(runner, wifiConfig.WarpCli), warpPause(*stateDir), log))
		},
	})
	if err != nil {
		return 1
	}
	return 0
}
