package main

import (
	"context"
	"errors"
	"fmt"
	"net"
	"net/http"
	"os"
	"sort"
	"strconv"
	"sync"
	"time"

	"zettel/daemon/internal/boot"
	"zettel/daemon/internal/checkout"
	"zettel/daemon/internal/daemonaddr"
	"zettel/daemon/internal/deploy"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/envc"
	"zettel/daemon/internal/features"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/holderensure"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/powerlabels"
	"zettel/daemon/internal/pprofsurface"
	"zettel/daemon/internal/procmetrics"
	"zettel/daemon/internal/resourcesclient"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/runtimemetrics"
	"zettel/daemon/internal/scriptrunner"
	"zettel/daemon/internal/server"
	"zettel/daemon/internal/stateroot"
	"zettel/daemon/internal/tempdirs"
	"zettel/daemon/internal/wsm"
	"zettel/logging/hostboot"
	"zettel/logging/hostpower"
	"zettel/logging/logsite"
	"zettel/logging/sockethold"
	"zettel/logging/zettelhome"
)

// process is what the boot spine resolved before any component was built. It is
// handed to the graph builder so the components are constructed from ONE set of
// resolved facts rather than each re-reading the environment.
type process struct {
	// Opts is the parsed command line.
	Opts options
	// Contracts is the resolved value of the four environment contracts, with
	// the flag overrides already applied.
	Contracts envc.Contracts
	// Layout names every path under the state root.
	Layout stateroot.Layout
	// Surfaces are the log sinks, already open. The run log's open failure was
	// a boot fatal before this value existed.
	Surfaces dlog.Surfaces
	// DB is the state client, opened READ-ONLY for a joining daemon until it
	// has adopted its workspaces.
	DB wsm.DB
	// Claim is the bound loopback listener and the advertisement it may
	// publish.
	Claim daemonaddr.Claim
	// Shared takes the shared listener from the daemon's socket holder at
	// the takeover's publication (sharedTake).
	Shared *sharedTake
	// Metrics is the always-on metrics surface, nil when it is off. Its
	// target is advertised exactly when daemon.addr is published.
	Metrics *runtimemetrics.Surface
	// Resources is the Resource Manager service's client: the storage prune
	// and the worktree reap pass through it, and the memory popups and the
	// stall beat read its samples.
	Resources *resourcesclient.Client
	// Reconnects times each workspace's client streams coming back after a
	// restart (restarttiming.Reconnects), recording onto the metrics surface.
	Reconnects *restarttiming.Reconnects
	// Instance identifies this daemon process for serving ownership. It is
	// minted once per process: an instance id that changed mid-run would let a
	// daemon fail to recognize the workspaces it claimed itself.
	Instance ids.InstanceID
	// Exit ends the serving lifetime. It is the daemon's ORDERLY exit — the
	// drain's deadline and the handover's last transfer both leave through it
	// — and it is handed to the graph rather than taken by it, because only
	// the boot spine owns the lifetime.
	Exit func(standDownReason)
	// Died is every daemon of this state root the boot found dead without its
	// orderly exit, each already recorded (readPredecessorDeath); empty
	// otherwise. The boot owes the merge queue lead a check of those that
	// did not die with the host (anyCrash).
	Died []predecessorDeath
	// HostBoot is the host's boot instant this daemon runs under, zero when
	// the host would not say; the life lock names it, and a reap compares a
	// death's against it.
	HostBoot time.Time
}

// hooks are the seams the process-level tests drive. Production supplies the
// real ones; a test injects fakes so the spine — the exclusivity claim, the
// advertisement, the joining deferral — is exercised without a component graph
// behind it.
type hooks struct {
	// Graph builds the component graph from the resolved process facts. It
	// answers the two argument sets plus the late bindings and the background
	// loops, because two edges of the graph point at the server, which cannot
	// exist until its own dependencies do.
	Graph func(ctx context.Context, p process) (*graph, error)
	// Server builds the Connect surface.
	Server func(server.Deps) (server.Server, error)
	// Serve runs the http server until ctx ends, then performs the exit the
	// serveExit describes.
	Serve func(ctx context.Context, l net.Listener, h http.Handler, exit serveExit) error
	// BootStall bounds the whole boot reconciliation; zero means
	// bootStallBound. It is a seam because the behavior under test is a
	// reconciliation that never finishes, and a test must not wait out a
	// production last resort to observe it.
	BootStall time.Duration
	// ClaimWait is how long the boot waits for a HELD boot claim before it
	// believes a live incumbent holds it. Production supplies
	// daemonaddr.ClaimWaitBound; zero -- what a test hooks value leaves it --
	// refuses a held claim on sight, so a suite proving the exclusivity ruling
	// does not wait out an incumbent that is never going to depart.
	ClaimWait time.Duration
	// Started is when this process started, and Now reads the clock; the
	// boot's phases are timed between them (restarttiming.BootTimer). Both
	// REQUIRED.
	Started time.Time
	Now     func() time.Time
	// Restarts records the boot's phases; nil records them on the daemon's
	// own metrics surface, which is what production does.
	Restarts restarttiming.Recorder
	// Windows measures the processes the boot's restarts watch while they
	// run; nil measures them on the daemon's own metrics surface, which is
	// what production does.
	Windows restarttiming.Windows
	// Holders answers the socket holders the checkout's requirements declare
	// and the installer that brings one up (holderensure). REQUIRED.
	// Production reads the checkout this binary was deployed from; a test
	// declares none, so a test daemon never installs a holder.
	// WORKROOT is the daemon's work account config root, which the installer
	// is run with (deploy.ScriptRequirements.WorkConfigRoot), and ON the
	// features that are on, whose holders alone are declared.
	Holders func(log dlog.Logger, workRoot string, on features.Set) (holders []holderensure.Holder, install func(ctx context.Context, id string) error, err error)
}

// productionHooks are the real seams.
func productionHooks() hooks {
	return hooks{
		Graph:     buildGraph,
		Server:    server.New,
		Serve:     serve,
		BootStall: bootStallBound,
		ClaimWait: daemonaddr.ClaimWaitBound,
		Started:   processStarted,
		Now:       time.Now,
		Holders:   declaredHolders,
	}
}

// declaredHolders reads the socket holders the requirements of the checkout
// this binary was deployed from declare, and answers its installer
// (bin/requirements.sh ensure-holder, run in that checkout).
func declaredHolders(log dlog.Logger, workRoot string, on features.Set) ([]holderensure.Holder, func(context.Context, string) error, error) {
	root, err := checkout.Root(mustExecutable())
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: the checkout whose requirements declare the socket holders: %w", err)
	}
	home, err := zettelhome.Resolve()
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: the home the socket holders' paths stand under: %w", err)
	}
	holders, err := holderensure.Declared(root, home, on)
	if err != nil {
		return nil, nil, err
	}
	runner, err := scriptrunner.New(log)
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: the runner the holder installer runs on: %w", err)
	}
	return holders, deploy.ScriptRequirements{ModuleRoot: root, WorkConfigRoot: workRoot, Runner: runner}.EnsureHolder, nil
}

// run is the daemon's boot spine, in the settled order:
//
//  1. the four environment contracts, with the flag overrides applied;
//  2. the state root's layout, its directories, and the socket path budget;
//  3. the log surfaces — the run log's open failure is a BOOT FATAL, because a
//     daemon that cannot write its own narrative cannot report what it then
//     does wrong;
//  4. pprof, BEFORE any dependency, so a boot wedged on one is still
//     diagnosable through it;
//  5. the ONE loopback listener, bound FIRST as the exclusivity claim — an
//     unflagged second daemon loses it and exits without disturbing the
//     incumbent's listeners or its advertisement;
//  6. daemon.addr, written atomically by an incumbent and DEFERRED by a
//     joining successor, which instead reports its address where the
//     incumbent that spawned it is waiting;
//  7. the state client, read-only while a successor has adopted nothing;
//  8. the component graph, the boot reconciliation, and the Connect surface;
//  9. an orderly exit that withdraws the advertisement and closes the streams.
func run(ctx context.Context, opts options, h hooks) error {
	if h.Started.IsZero() || h.Now == nil {
		return errors.New("zettel: the process's start and a clock are required to time its boot")
	}
	contracts := envc.Load()
	if opts.fake {
		contracts = contracts.WithFake(true)
	}
	contracts = contracts.WithStateDir(opts.stateDir)

	layout, err := stateroot.Root(opts.stateDir, contracts.StateDir())
	if err != nil {
		return fmt.Errorf("zettel: resolve the state root: %w", err)
	}
	for _, dir := range layout.Dirs() {
		if err := os.MkdirAll(dir, 0o755); err != nil {
			return fmt.Errorf("zettel: create %s: %w", dir, err)
		}
	}
	if err := layout.CheckSocketPathBudget(); err != nil {
		return fmt.Errorf("zettel: the state root cannot hold a shim socket: %w", err)
	}

	surfaces, levelWindow, err := dlog.OpenSurfaces(layout.RunLog())
	if err != nil {
		return fmt.Errorf("zettel: open the run log: %w", err)
	}
	defer surfaces.Close()
	log := surfaces.Global()
	joining := opts.joining != ""
	log.Info("daemon.cmd.boot", "the daemon boot started", dlog.Context{
		"joining":    joining,
		"state_root": layout.Dir(),
		"git_binary": gitclient.Binary(),
		"started_in": opts.startedIn,
	})
	defer log.Info("daemon.cmd.exit", "the daemon process ended", dlog.Context{
		"joining":    joining,
		"state_root": layout.Dir(),
	})
	teardown := newTeardownClock(log)
	defer teardown.report()

	// SIGQUIT IS TAKEN OVER BEFORE ANYTHING CAN WEDGE. Emacs launches the
	// daemon with its stderr discarded, so the runtime's own SIGQUIT dump goes
	// nowhere: pid 31984 spent ten hours listening and accepting nothing, and
	// the one gesture that would have named its blocking call produced no
	// evidence at all. The dump now lands in the run log.
	defer armGoroutineDump(log)()

	// PPROF BEFORE ANY DEPENDENCY. A wildcard or routable bind is refused here
	// rather than opened, and an empty setting is OFF, which is the default.
	profiling, err := pprofsurface.Open(ctx, opts.pprof, log)
	if err != nil {
		log.Error("daemon.cmd.pprof", "the profiling surface was refused", dlog.Context{
			"pprof": opts.pprof,
			"error": err.Error(),
		})
		return fmt.Errorf("zettel: open the profiling surface: %w", err)
	}
	if profiling != nil {
		defer profiling.Close()
	}

	// THE METRICS SURFACE LISTENS FROM BOOT and advertises only when this
	// daemon owns its role: with daemon.addr below for an incumbent, through
	// the rollout's WriteDaemonAddr hook for a joining successor.
	if err := contracts.RequireTestMetricsRoot(opts.metricsRoot, os.TempDir()); err != nil {
		log.Error(runtimemetrics.Operation, "refused a test run's metrics root", dlog.Context{"metrics_root": opts.metricsRoot, "error": err.Error()})
		return fmt.Errorf("zettel: %w", err)
	}
	metricsSurface, err := runtimemetrics.Open(log, opts.metricsRoot, powerlabels.NewHost(&hostpower.Host{}, log))
	if err != nil {
		log.Error(runtimemetrics.Operation, "the metrics surface was refused", dlog.Context{
			"metrics_root": opts.metricsRoot,
			"error":        err.Error(),
		})
		return fmt.Errorf("zettel: open the metrics surface: %w", err)
	}
	// THE SURFACE CLOSES ONCE, before the state client does (the
	// metrics_close step below) or at this defer when the boot ends sooner.
	closeMetrics := sync.OnceFunc(metricsSurface.Close)
	defer closeMetrics()
	surfaces.BindRecordCounter(metricsSurface)
	bootRestarts := h.Restarts
	if bootRestarts == nil {
		bootRestarts = metricsSurface
	}
	timedAs := restarttiming.BootCold
	if joining {
		timedAs = restarttiming.BootSuccessor
	}
	// THE RESOURCE MANAGER (cmd/zettel-resources) measures every process
	// Zettel runs, this daemon included, so the restart windows go to
	// it from the first one, the boot's own (docs/protobuf-design/resource-manager.md).
	resources := resourcesclient.New(resourcesclient.Dial(opts.resourcesSocket), log)
	metricsSurface.SetWindows(resources)
	var bootWindows restarttiming.Windows = metricsSurface
	if h.Windows != nil {
		bootWindows = h.Windows
	}
	bootTimer := restarttiming.NewBootTimer(bootRestarts, timedAs, h.Started, h.Now)
	reconnects := restarttiming.NewReconnects(bootRestarts, bootWindows, h.Now)
	// THE BOOT'S OWN RESOURCE WINDOW runs until its sessions are up, so the
	// daemon's CPU and memory while it boots are measured apart from its
	// steady state; a boot that ends sooner closes it on the way out.
	closeBootWindow := bootWindows.OpenWindow(restarttiming.DaemonBoot, string(restarttiming.BootSessionsUp), bootWindowBound, restarttiming.Watched{Process: restarttiming.ProcessDaemon})
	defer closeBootWindow()

	// RUNTIME PROFILING is armed beside the surface: a session the collector
	// opens (bin/profile-zettel.sh) starts it on SIGWINCH without a restart.
	stopProfiling, err := startRuntimeProfiling(log, levelWindow, os.Getenv)
	if err != nil {
		log.Error("daemon.cmd.profiling", "the runtime profiler could not be armed", dlog.Context{"error": err.Error()})
		return err
	}
	defer stopProfiling()

	// THE ADDRESS CLAIM IS THE EXCLUSIVITY CLAIM, and it is taken before any
	// socket is touched. A successor is distinguishable because it was SPAWNED
	// with -joining, never because it raced and won -- and so it does NOT take
	// the claim here: the incumbent that spawned it still holds it, and a
	// successor racing for it would lose to its own predecessor and exit. It
	// takes the claim when it advertises, which is when it has taken over.
	//
	// A HELD CLAIM IS WAITED ON, NOT BELIEVED ON SIGHT. daemon.addr is
	// withdrawn at the start of the outgoing daemon's shutdown while its claim
	// is held until its process ends, so a replacement is spawned into a window
	// where the address is gone and the claim is not yet free; exiting on the
	// first refusal there destroyed the daemon instead of replacing it.
	claimWait := h.ClaimWait
	if opts.replacing && claimWait < rollout.ReplacementClaimWait {
		// A REPLACEMENT WAITS OUT ITS INCUMBENT'S WHOLE ORDERLY EXIT: the
		// incumbent spawned it just before that exit began, and the claim is
		// released only when the exit ends.
		claimWait = rollout.ReplacementClaimWait
	}
	// A REPLACEMENT SKIPS THE SERVING PROBE: its incumbent spawned it while
	// still serving, just before its own exit, so the incumbent is departing
	// by construction. Every other boot refuses a SERVING incumbent at once.
	bootMode := bootModeFor(opts)
	bindClaim := func(addrPath string, port int) (daemonaddr.Claim, daemonaddr.ClaimVerdict, error) {
		return daemonaddr.BindWithin(addrPath, port, claimWait, bootMode)
	}
	if joining {
		bindClaim = func(addrPath string, port int) (daemonaddr.Claim, daemonaddr.ClaimVerdict, error) {
			c, err := daemonaddr.BindJoining(addrPath, port)
			return c, joiningVerdict, err
		}
	}
	// THE LIFE LOCK IS TAKEN FIRST AND LET GO LAST, so for the whole of this
	// process every newer daemon of the state root sees it running: what only
	// the last daemon may do (a contract migration, recovering shims no
	// daemon owns) waits in the kernel for it (daemonaddr.LiveOthers,
	// docs/investigations/2026-11-16-several-daemons-plan.md).
	// THE LOCK NAMES THE HOST'S BOOT, so a boot after the host restarts
	// reads this daemon's death with the host as such and not as a crash
	// (readPredecessorDeath). A host that will not say its boot instant is
	// recorded, and this daemon's death is then read as a crash whatever
	// ends it.
	hostBoot, err := hostboot.Time()
	if err != nil {
		hostBoot = time.Time{}
		log.Error("daemon.cmd.life", "the host's boot instant could not be read; a death of this daemon with the host will be read as a crash", dlog.Context{
			"state_dir": layout.Dir(), "error": err.Error()})
	}
	instance := wsm.NewInstanceID()
	life, err := daemonaddr.HoldLife(layout.DaemonAddr(), string(instance), hostBoot)
	if err != nil {
		log.Error("daemon.cmd.life", "this daemon's life lock could not be held", dlog.Context{
			"state_dir": layout.Dir(), "instance": string(instance), "error": err.Error()})
		return fmt.Errorf("zettel: hold the life lock: %w", err)
	}
	defer teardown.step("life_release", func() {
		if err := life.Release(); err != nil {
			log.Error("daemon.cmd.life", "this daemon's life lock could not be released; the kernel frees it with this process", dlog.Context{
				"state_dir": layout.Dir(), "instance": string(instance), "error": err.Error()})
		}
	})

	claimStart := time.Now()
	claim, verdict, err := bindClaim(layout.DaemonAddr(), 0)
	claimWaited := time.Since(claimStart)
	if err != nil {
		if errors.Is(err, daemonaddr.ErrClaimed) {
			// THE MECHANISM WORKING. Emacs spawns a daemon whenever it cannot
			// tell that one is already serving, so a loser is an ORDINARY
			// outcome of the boot claim and not a condition to remediate --
			// the incumbent keeps serving, its advertisement is untouched, and
			// this process exits having written nothing.
			refusal := dlog.Context{
				"addr_path":  layout.DaemonAddr(),
				"state_dir":  layout.Dir(),
				"claim_wait": claimWait.String(),
				"verdict":    string(verdict),
				"probed":     bootMode == daemonaddr.BootOrdinary,
				"waited_ms":  claimWaited.Milliseconds(),
			}
			nameClaimHolder(refusal, err, procmetrics.Kernel{})
			log.Info("daemon.cmd.claim", "another daemon holds the boot claim; exiting without disturbing it", refusal)
			return err
		}
		log.Error("daemon.cmd.claim", "the loopback listener could not be claimed", dlog.Context{
			"addr_path": layout.DaemonAddr(),
			"state_dir": layout.Dir(),
			"verdict":   string(verdict),
			"error":     err.Error(),
		})
		return fmt.Errorf("zettel: claim the daemon address: %w", err)
	}
	defer teardown.step("claim_close", func() { claim.Close() })
	bootTimer.Reached(restarttiming.BootClaim)
	// THE PRIVATE ADDRESS IS RECORDED BESIDE THE LIFE LOCK, so a daemon that
	// accepts a call for a workspace this one serves can forward it here
	// (docs/investigations/2026-11-18-stable-sockets-design.md, D1).
	if err := life.RecordAddress(claim.Address()); err != nil {
		log.Error("daemon.cmd.life", "this daemon's private address could not be recorded", dlog.Context{
			"instance": string(instance), "address": claim.Address(), "error": err.Error()})
		return fmt.Errorf("zettel: record the private address: %w", err)
	}
	// A DAEMON SERVES ONLY THE SHARED ADDRESS ITS SOCKET HOLDER KEEPS: the
	// address that outlives every daemon is the one every client reaches, and
	// a daemon advertising its own listener would hand clients an address that
	// closes with it (docs/investigations/2026-11-18-stable-sockets-design.md).
	//
	// THE HOLDER IS THE ONE ITS REQUIREMENT DECLARES unless --holder names
	// another (a test's own), so a successor spawned from an incumbent's argv
	// that predates the flag still reaches it.
	holders, installHolder, err := h.Holders(log, opts.multiRepoConfigDir, opts.features)
	if err != nil {
		log.Error("daemon.cmd.holder", "the socket holders the requirements declare could not be read", dlog.Context{
			"state_root": layout.Dir(), "error": err.Error()})
		return err
	}
	holder := opts.holder
	if holder == "" {
		if holder, err = holderensure.ControlOf(holders, holderensure.DaemonHolder); err != nil {
			log.Error("daemon.cmd.holder", "the daemon was given no socket holder, and no requirement declares its holder", dlog.Context{
				"state_root": layout.Dir(), "error": err.Error()})
			return fmt.Errorf("zettel: no socket holder: the daemon serves only the shared address its socket holder keeps: %w", err)
		}
	}

	accept := server.NewSharedAccept(claim.Listener())
	// THE ACCEPT'S PUMPS ARE JOINED BEFORE THE LOG CLOSES. The pump of the
	// holder's handed-back connections records its end ("daemon.server.returned")
	// when its stream ends; a boot that returns before Serve (the graph step
	// failing) never closed the accept, so that record was written after
	// `defer surfaces.Close()` and the log refused it (daemon.dlog.sink_failure).
	// Deferred here, it runs before claim_close and before the log's close.
	defer teardown.step("accept_close", func() { accept.Close() })
	shared := &sharedTake{holder: holder, accept: accept, claim: claim, log: log,
		ensure: (&holderensure.Ensurer{Holders: func() ([]holderensure.Holder, error) { return holders, nil }, Probe: sockethold.Probe, Install: installHolder, Log: log}).Ensure}
	if err := shared.acquire(); err != nil {
		return fmt.Errorf("zettel: %w", err)
	}
	// THE WAIT IS SAID. A held claim is an outgoing daemon still exiting, and
	// a replacement waiting it out was a silent gap in the run log.
	log.Info("daemon.cmd.claim", "took the boot claim", dlog.Context{
		"joining":   joining,
		"state_dir": layout.Dir(),
		"verdict":   string(verdict),
		"probed":    bootMode == daemonaddr.BootOrdinary && !joining,
		"waited_ms": claimWaited.Milliseconds(),
	})

	// EVERY BOOT REAPS THE LIFE LOCKS OF THE DAEMONS THAT DIED, joining or
	// not, once it holds its own life lock and is past the boot claim (a boot
	// that lost the claim exits above, owing no check it could run). A life
	// lock standing with no holder is a daemon that ended without Release,
	// which removes the file before it releases the lock: the kernel freed it
	// with a holder that panicked or was killed (daemonaddr.LiveOthers). Each
	// death is recorded at ERROR with its panic, exactly once since the reap
	// removes the file before it lets the lock go, and this boot owes the
	// merge queue lead a check of them (deployCheckHook.deathReaped). A daemon.addr
	// is no such evidence: it is shared between an incumbent and its successor
	// across a yield, and Emacs may delete it. A joining successor reaps here a
	// third daemon that died; its incumbent is alive and holds its lock.
	//
	// A lock that cannot be probed is recorded at ERROR, never read as no
	// death; the deaths reaped beside it are still recorded.
	var died []predecessorDeath
	_, deaths, err := daemonaddr.LiveOthers(layout.DaemonAddr(), string(instance))
	if err != nil {
		log.Error("daemon.cmd.life", "the other daemons' life locks could not all be judged at boot; a death among them is recorded by the next reap", dlog.Context{
			"state_dir": layout.Dir(), "instance": string(instance), "deaths_reaped": len(deaths), "error": err.Error()})
	}
	for _, death := range deaths {
		died = append(died, readPredecessorDeath(layout.LogsDir(), death, hostBoot, log))
	}
	if joining {
		// A JOINING DAEMON DOES NOT ADVERTISE. It reports its address where the
		// incumbent that spawned it is waiting, and daemon.addr is written only
		// once it owns every workspace (the rollout's WriteDaemonAddr hook).
		if err := rollout.ReportJoiningAddr(layout.Dir(), claim.Address()); err != nil {
			log.Error("daemon.cmd.claim", "the successor could not report its address", dlog.Context{
				"address": claim.Address(),
				"error":   err.Error(),
			})
			return fmt.Errorf("zettel: report the joining address: %w", err)
		}
		log.Debug("daemon.cmd.claim", "a joining successor bound and reported its address", dlog.Context{
			"address":   claim.Address(),
			"incumbent": opts.joining,
		})
	} else {
		// A STANDING ADVERTISEMENT IS RECORDED BEFORE IT IS REPLACED, at INFO,
		// and it is no death: daemon.addr is shared between an incumbent and
		// its successor across a yield, so orderly sequences leave one
		// standing, and the deaths are the life locks' (reaped above). No dial
		// judges it either: the address is the shared one the socket holder
		// keeps listening, so a connect lands in the holder's backlog and
		// succeeds for a dead daemon too. An advertisement that cannot be read
		// is recorded at ERROR, never read as none; the publish below then
		// replaces it or fails loudly itself.
		ad, standing, err := daemonaddr.StandingAdvertisement(layout.DaemonAddr(), os.Getpid())
		switch {
		case err != nil:
			log.Error("daemon.cmd.claim", "the advertisement standing at boot could not be read", dlog.Context{
				"addr_path": layout.DaemonAddr(),
				"error":     err.Error(),
			})
		case standing:
			fields := dlog.Context{"addr_path": layout.DaemonAddr(), "address": ad.Address}
			pid := "unknown"
			if ad.PIDKnown {
				pid = strconv.Itoa(ad.PID)
				fields["pid"] = ad.PID
			}
			log.With(fields).Info("daemon.cmd.claim", "a standing advertisement naming pid {advertised_pid} is replaced under the boot claim", dlog.Context{"advertised_pid": pid})
		}
		if err := publishOwnership(claim, metricsSurface, shared); err != nil {
			log.Error("daemon.cmd.claim", "the daemon's advertisement could not be published", dlog.Context{
				"address":      claim.Address(),
				"metrics_root": opts.metricsRoot,
				"error":        err.Error(),
			})
			return fmt.Errorf("zettel: %w", err)
		}
		log.Debug("daemon.cmd.claim", "the incumbent published its address", dlog.Context{
			"address": claim.Address(),
		})
	}
	// EVERY OBSERVABLE EXIT WITHDRAWS THE ADVERTISEMENT. A daemon.addr left
	// behind names a listener nobody is serving, and the next client dials it
	// and times out: realtest 1 caught Emacs probing 127.0.0.1:58161 minutes
	// after the daemon that bound it had gone.
	//
	// withdrawal.finish is the CATCH-ALL withdrawal site, and it covers every
	// path this process can observe: a cancelled context, SIGINT or SIGTERM
	// (main's signal.NotifyContext cancels ctx, which ends the serve), `Serve`
	// returning on its own, and every boot error that returns before serving
	// was ever reached. SIGKILL is not observable by anything, which is what
	// the next boot's reap of the life lock it leaves standing exists for.
	//
	// A run that reached serving withdraws EARLIER, via withdrawal.begin at the
	// start of the shutdown sequence (passed to h.Serve below), so a forward
	// during shutdown finds no address. Withdraw is idempotent and
	// address/pid-guarded, so finish is a safe no-op on that path; addrWithdrawal
	// records that the early call already took the file down so the no-op is not
	// mistaken for a successor having taken over.
	withdrawal := &addrWithdrawal{claim: claim, log: log}
	defer teardown.step("addr_withdraw", withdrawal.finish)

	// THE REGISTRY REFUSES TEMPORARY FOLDERS (owner ruling, 2026-10-06), and
	// the guard is built from the environment ONCE, here: its test-run seam
	// (tempdirs.EnvTestRoot) is honored only under the vendor guard, so a
	// stray one on a live daemon refuses the boot rather than exempting.
	temporary, err := tempdirs.FromEnv(contracts, os.TempDir(), os.Getenv)
	if err != nil {
		log.Error("daemon.cmd.state", "the temporary-directory guard could not be built", dlog.Context{
			"error": err.Error(),
		})
		return fmt.Errorf("zettel: build the temporary-directory guard: %w", err)
	}
	log.Debug("daemon.cmd.state", "the registry refuses directories inside these temporary roots", dlog.Context{
		"roots": temporary.Roots(), "test_root": os.Getenv(tempdirs.EnvTestRoot),
	})

	// A TEST RUN'S STATE DATABASE SKIPS SQLITE'S FORCED FLUSHES (owner ruling,
	// 2026-10-06): honored only under the vendor guard, so a live daemon handed
	// the flag refuses to boot rather than run without durability.
	unsynced, err := wsm.UnsyncedFromEnv(contracts, os.Getenv)
	if err != nil {
		log.Error("daemon.cmd.state", "the state database's durability could not be settled", dlog.Context{
			"error": err.Error(),
		})
		return fmt.Errorf("zettel: settle the state database's durability: %w", err)
	}
	if unsynced {
		log.Info("daemon.cmd.state", "test run: the state database skips SQLite's forced flushes (synchronous=OFF)", dlog.Context{
			"path": layout.DB(), "env": wsm.EnvTestUnsyncedWrites,
		})
	}

	// A TEST RUN'S STATE CAN LIVE IN MEMORY (owner ruling, 2026-10-12): the
	// same vendor guard, and a JOINING daemon refuses it, because joining is
	// reading the incumbent's file and there is no file to read.
	memory, err := wsm.InMemoryFromEnv(contracts, os.Getenv)
	if err == nil && memory.Enabled() && joining {
		err = fmt.Errorf("wsm: %s=1 cannot hold for a joining daemon: it joins the incumbent's state file", wsm.EnvTestStateInMemory)
	}
	if err != nil {
		log.Error("daemon.cmd.state", "where the state database lives could not be settled", dlog.Context{
			"error": err.Error(),
		})
		return fmt.Errorf("zettel: settle where the state database lives: %w", err)
	}
	if memory.Enabled() {
		log.Info("daemon.cmd.state", "test run: the state database lives in memory", dlog.Context{
			"env": wsm.EnvTestStateInMemory,
		})
	}

	db, err := openState(ctx, layout, log, joining, temporary, unsynced, memory)
	if err != nil {
		return err
	}
	// A FORGOTTEN WORKSPACE TAKES ITS SERIES WITH IT: every way a workspace
	// leaves the registry is this client's Forget.
	db = metricsSurface.ObserveForgets(db)
	if err := metricsSurface.RegisterState(layout.LogsDir(), layout.DB(), db); err != nil {
		log.Error(runtimemetrics.Operation, "the state collector was refused", dlog.Context{"error": err.Error()})
		return fmt.Errorf("zettel: %w", err)
	}
	// THE CLOSE RELEASES EVERY LEASE THIS PROCESS STILL OWNS (wsm Close), so
	// its failure is a lease left behind and is said at ERROR, never dropped.
	defer teardown.step("state_close", func() {
		if err := db.Close(); err != nil {
			log.Error("daemon.cmd.state", "the state client did not close cleanly; a lease this process held may be left behind", dlog.Context{
				"path":  layout.DB(),
				"error": err.Error(),
			})
		}
	})
	// THE METRICS SURFACE CLOSES BEFORE THE STATE CLIENT. Its close pushes
	// every series one last time, the state collector's workspace counts
	// among them, and they are read from this client; closed after it, the
	// last push read a closed database and recorded the failure at every
	// exit (2026-10-20). Deferred after state_close, so it runs first.
	defer teardown.step("metrics_close", closeMetrics)
	// AN ORDINARY BOOT EXPECTS EVERY OPEN WORKSPACE'S STREAMS BACK, timed from
	// the process's start. A successor expects what its handover's manifest
	// names instead (the rollout arms those).
	if !joining {
		if err := expectBootReconnects(ctx, db, reconnects, h.Started); err != nil {
			log.Error(runtimemetrics.Operation, "the boot could not read the workspaces whose reconnects it times; none is timed", dlog.Context{"error": err.Error()})
		}
	}

	// THE LOG SURFACES LEARN THE MINTED WORKSPACE IDS HERE, the moment the
	// roster is readable and before any workspace-owned record can be
	// written. Every record's `workspace_id` and every log target this
	// runtime mints is named by the daemon-minted ids.WorkspaceID, which is
	// the id the shim, the webapp and the store all carry; nothing derives it
	// from the directory.
	surfaces.BindWorkspaceIDs(workspaceIDLookup(ctx, db))

	// SERVING IS ITS OWN LIFETIME, cancelled either by the process's signal
	// context or by the daemon's own orderly exit — the drain's deadline and
	// the handover's last transfer both end the process through it.
	serving, stopServing := context.WithCancel(ctx)
	defer stopServing()
	inflight.Standing(func() {
		<-serving.Done()
		teardown.begin(time.Now())
	})
	// WHY IT ENDED is recorded by whoever ends it, as a typed reason: only a
	// state-root loss stops the shims on the way out (see standDownShims).
	var ended standDownRecord

	built, err := h.Graph(serving, process{
		Died:       died,
		HostBoot:   hostBoot,
		Opts:       opts,
		Contracts:  contracts,
		Layout:     layout,
		Surfaces:   surfaces,
		DB:         db,
		Claim:      claim,
		Shared:     shared,
		Metrics:    metricsSurface,
		Resources:  resources,
		Reconnects: reconnects,
		Instance:   instance,
		Exit: func(reason standDownReason) {
			ended.record(reason, nil)
			stopServing()
		},
	})
	if err != nil {
		log.Error("daemon.cmd.graph", "the component graph could not be built", dlog.Context{
			"error": err.Error(),
		})
		return err
	}

	// THE WATCHERS CLOSE BEFORE THE STATE CLIENT. Deferred here, after
	// `defer db.Close()`, so it runs FIRST: a session watcher's sinks read the
	// state client off the watcher's own goroutine, and the orderly exit that
	// closed the store under one would leave a turn end being handled with a
	// refused read on a path that owes no error at all.
	//
	// THE TEARDOWNS ARE ARMED BEFORE THE BOOT RUNS, NOT AFTER IT. The boot
	// sequence ADOPTS surviving shims (boot step "adopt"), which installs a
	// live watcher whose frame pump is already delivering into the resolvers;
	// a LATER step of the same sequence can still fail the boot outright
	// (restoreHolds on a corrupt held_prompts row is the worked example), and
	// `sequence.Run`'s error returns from this function. Armed after the run,
	// these defers were never registered on that path, so `defer db.Close()`
	// closed the store under the adopted watcher's in-flight frames and the
	// feed resolver's next workspace lookup read a closed database. Arming
	// them here makes the failed boot tear down in exactly the order the
	// orderly exit does.
	if built.EndSpentSchedule != nil {
		defer teardown.step("end_spent_schedule", func() { built.EndSpentSchedule(context.Background()) })
	}
	// The order among the watchers, the banners and the roster's writes is
	// closeRosterChangers's.
	defer closeRosterChangers(teardown, built)

	// THE MERGE DRAIN RUNS FIRST OF ALL THE TEARDOWNS. Deferred after the
	// watchers and after `defer db.Close()`, so it runs BEFORE both: a merge
	// that has reached its terminal is still writing merged_at, closed and its
	// lease release, and closing the state client under those writes lost them
	// to failed transactions and left the lease held. The wait is BOUNDED
	// (merge.TerminalDrainBound) and takes its own context, because the
	// process's signal context is already cancelled by the time it runs.
	// THE MERGE QUEUE NOTICES STOP RIGHT AFTER THE MERGE DRAIN, and before
	// the watchers and the state client: deferred here, before DrainMerges
	// is, so it runs after it. A merge landing inside the drain reports its
	// landing, and the notices deliver every pending change before they stop.
	if built.Notices != nil {
		defer teardown.step("stop_merge_notices", built.Notices.Stop)
	}
	if built.DrainMerges != nil {
		defer teardown.step("drain_merges", func() { built.DrainMerges(context.Background()) })
	}

	sequence, err := boot.New(built.Boot)
	if err != nil {
		return fmt.Errorf("zettel: build the boot sequence: %w", err)
	}
	report, err := reconcile(ctx, log, sequence, h.BootStall)
	if err != nil {
		return err
	}
	bootTimer.Reached(restarttiming.BootReconciled)
	log.Info("daemon.cmd.boot", "the boot reconciliation completed", dlog.Context{
		"adopted":              len(report.Adopted),
		"orphans_closed":       len(report.Orphaned),
		"missing_dir_closed":   len(report.MissingDirClosed),
		"missing_dir_restored": len(report.MissingDirRestored),
		"repositories_retired": len(report.RetiredRepositories),
		"holds_restored":       report.HoldsRestored,
		"pending_bring_up":     len(report.PendingBringUp),
		"orphan_leases":        len(report.OrphanLeases),
		"gone_serving":         len(report.GoneServingReleased),
	})

	srv, err := h.Server(built.Server)
	if err != nil {
		return fmt.Errorf("zettel: build the server: %w", err)
	}
	defer teardown.step("server_close", func() { srv.Close() })

	// THE LATE BINDINGS ARE COMPLETED BEFORE ANYTHING IS SERVED: the rollout's
	// and the drain's pushes, and the workspace verbs' host relay, all reach
	// the surface that has just been built.
	if built.Bind != nil {
		built.Bind(srv)
	}
	if err := primeOpeningViews(serving, log, built.Prime); err != nil {
		return err
	}
	// The background loops start only now, for the same reason: each of them
	// can push, and pushing into a surface that does not exist is a drop.
	//
	// AND THE EXIT JOINS THEM, for the same reason the watchers and the merge
	// drain are joined above. A loop's iteration reads and writes the state
	// client off its OWN goroutine: the drain sweep's park releases the
	// lease and then tells the prompt queue, and a SIGTERM landing inside that
	// step left `daemon.promptqueue.lease_changed: could not read the standing
	// holds — sql: database is closed` in the log of an ORDERLY exit
	// (reproduced at -count=10 -parallel 8). This defer is registered LAST, so
	// it runs FIRST of every teardown: no loop is still running when the merge
	// drain, the watchers or the state client are torn down.
	var loops runningLoops
	for _, loop := range built.Background {
		loops.Go(loop.Name, func() { loop.run(serving, log) })
	}
	// THE MERGE QUEUE NOTICES start with the loops, for the same reason, but
	// on their own lifetime, which ends after the merge drain (above).
	if built.Notices != nil {
		built.Notices.Start()
	}
	// THE BRING-UP IS THE ONE BOOT STEP THAT DOES NOT GATE READINESS, and it
	// starts here: after the bindings and the opening views, because it starts
	// SESSIONS and a session that pushed into a surface that did not exist
	// would push into nothing — and before `h.Serve`, so the accept loop and
	// the shim spawns run at the same time instead of one after the other.
	//
	// IT IS WHY DaemonHealth ANSWERS. Emacs recognizes a replacement daemon by
	// a unary under a 3s bound, and on 2026-09-13 a bring-up INSIDE the
	// reconciliation put two shim spawns in front of that bound: the daemon
	// came up, started both sessions, and the deploy still reported
	// `replacement identity was not observed`. Nothing in this step is allowed
	// in front of the listener again.
	//
	// It joins with the background loops, so an orderly exit waits for a
	// session start in flight on the same bound they get rather than closing
	// the state client under it.
	loops.Go("bring_up", func() {
		sequence.BringUp(serving, report.PendingBringUp)
		bootTimer.Reached(restarttiming.BootSessionsUp)
		closeBootWindow()
		// A FRESH BOOT'S LANDING REPORTS ARE PAID ONCE ITS SESSIONS ARE UP:
		// what this daemon runs carries every landing before it started.
		if built.SettleBoot != nil {
			built.SettleBoot(serving)
		}
	})
	// AND THE STATE ROOT IS WATCHED FOR AS LONG AS IT IS SERVED. A loss ends
	// the serving lifetime, and the exit reports it as the cause rather than
	// as an orderly one. It joins with the loops above.
	loops.Go("state_root_watch", func() {
		_ = rootWatch{
			verify:  claim.Verify,
			changes: followRootPaths(layout.DaemonAddr(), string(instance), rootWatchPaths(layout.Dir(), layout.DaemonAddr())...),
			log:     log,
			standDown: func(cause error) {
				ended.record(standDownStateRootLost, cause)
				stopServing()
			},
		}.run(serving)
	})
	defer teardown.step("join_loops", func() { joinBackgroundLoops(&loops, loopJoinBound, log) })
	// AND THE QUEUE'S OWN GOROUTINES, for the same reason and on the same
	// bound: a classification verdict and a background revival each read and
	// write the state client off their own goroutine.
	if built.DrainQueue != nil {
		defer teardown.step("join_queue", func() { joinQueueWork(built.DrainQueue, loopJoinBound, log) })
	}
	// AND THE DETACHED SESSION STARTS, on the same bound and for the same
	// reason: the register's revival brings a session up off the answer's
	// goroutine, and one still in flight at the exit reads and writes the
	// state client. The drain ENDS them before it waits, so an exit landing
	// inside a start costs the shim call's cancellation rather than the whole
	// bound.
	if built.DrainStarts != nil {
		defer teardown.step("join_starts", func() { joinDetachedStarts(built.DrainStarts, loopJoinBound, log) })
	}
	// AND THE DEPLOYS MERGE LANDINGS STARTED, on the same bound: each records
	// how it ended only once its Deploy returns, which a handover makes
	// happen while this daemon stands down.
	if built.DrainLandings != nil {
		defer teardown.step("join_landings", func() { joinLandingDeploys(built.DrainLandings, loopJoinBound, log) })
	}

	log.Info("daemon.cmd.serve", "serving", dlog.Context{
		"address": claim.Address(),
		"joining": joining,
	})
	bootTimer.Reached(restarttiming.BootServing)
	// THE ACCEPT LOOP IS WRAPPED, and its errors are the daemon's own. A
	// listener that stops accepting while this process keeps running is a
	// daemon that is listening and dead — the state Emacs cannot tell from a
	// healthy one, because daemon.addr still names a bound port — so an accept
	// error is reported at ERROR, a transient one is retried with backoff, and
	// anything else ends the serve and the process with it.
	// withdrawal.begin takes daemon.addr down at the START of the shutdown
	// sequence, before the listener stops accepting, so a client forwarding
	// during shutdown finds no address rather than a present address backed by
	// a listener that no longer accepts. The deferred finish above is the
	// safety net for boot errors and paths that never reached serving.
	endStreams := func() {
		if err := srv.Close(); err != nil {
			log.Error("daemon.cmd.serve", "the surface could not end its standing streams", dlog.Context{
				"error": err.Error(),
			})
		}
	}
	serveErr := h.Serve(serving, server.RetryAccept(accept, log), server.H2C(srv, log), serveExit{
		OnShuttingDown: beginShutdown(claim, accept, withdrawal, log),
		AwaitCreates:   built.AwaitCreates,
		EndStreams:     endStreams,
		Mark:           teardown.mark,
		Log:            log,
		HandBack:       shared.handBack,
	})
	teardown.markSinceBegin("serve_stop")
	if err := serveErr; err != nil {
		log.Error("daemon.cmd.serve", "the daemon stopped serving its listener", dlog.Context{
			"address": claim.Address(),
			"error":   err.Error(),
		})
		return err
	}
	reason, cause := ended.get()
	teardown.step("stand_down_shims", func() { standDownShims(ctx, reason, built.StopShims, log) })
	if cause != nil {
		return fmt.Errorf("zettel: stood down: %w", cause)
	}
	return nil
}

// bootStallBound is the LAST RESORT on the whole boot reconciliation.
//
// The listener is bound and daemon.addr published before the reconciliation
// runs and http.Server.Serve is not reached until after it, so a step that
// blocks forever is a daemon that listens and accepts nothing: pid 31984 held
// its accept queue at 128/128 for ten hours while Emacs and curl timed out on
// connect. Every step the sequence runs is itself bounded — boot.DefaultAdoptBound
// covers the one that produced that wedge — so this covers a step whose bound
// somebody forgot, and its expiry is a dumped stack rather than a guess.
//
// Sized above the worst LEGITIMATE boot: every surviving workspace adopted
// CONCURRENTLY under one boot.DefaultAdoptBound (10s), plus the manifest, the
// holds, the orphan closes and the merge recovery, all of which are local
// sqlite work measured in milliseconds. 90s is that with room over it, and it
// is never paid on a healthy boot.
const bootStallBound = 90 * time.Second

// bootWindowBound bounds the boot's resource window: about three times the
// p99 of a boot reaching sessions_up from its process start over the 7 days
// to 2026-11-20 (107s).
const bootWindowBound = 300 * time.Second

// reconcile runs the boot reconciliation under a watchdog, so a step that never
// returns ends the PROCESS instead of leaving it listening on a socket nothing
// accepts on. Emacs respawns a daemon that exited; it cannot tell a wedged one
// from a healthy one.
//
// The dump is what makes the next one diagnosable: the blocked goroutine's own
// stack names the call, which on this host no debugger can recover (dlv and
// lldb both hang on task_for_pid).
func reconcile(ctx context.Context, log dlog.Logger, sequence boot.Sequence, bound time.Duration) (boot.Report, error) {
	if bound <= 0 {
		bound = bootStallBound
	}
	type outcome struct {
		report boot.Report
		err    error
	}
	finished := make(chan outcome, 1)
	// inflight: joined: the function that starts it waits for it.
	go func() {
		report, err := sequence.Run(ctx)
		finished <- outcome{report: report, err: err}
	}()
	watchdog := time.NewTimer(bound)
	defer watchdog.Stop()
	select {
	case done := <-finished:
		return done.report, done.err
	case <-watchdog.C:
		recordGoroutineDump(log, "daemon.cmd.boot",
			logsite.Msg("the boot reconciliation did not finish within its bound; exiting rather than listening on a socket nothing accepts"),
			dlog.Context{"bound_ms": bound.Milliseconds()})
		return boot.Report{}, fmt.Errorf("zettel: the boot reconciliation did not finish within %s", bound)
	}
}

// openState opens the state client. A JOINING daemon opens it READ-ONLY: until
// it has adopted a workspace the incumbent is still the sole writer, and two
// writers on one SQLite file is the lost-update class the single-handle rule
// exists to prevent. Its one write is carrying an older file forward by
// ADDITIVE steps, which leave the incumbent's statements working
// (wsm.OpenJoining).
//
// unsynced is the test run's seam (wsm.UnsyncedFromEnv), already proved by the
// boot; a live daemon always passes false.
//
// memory is the test run's in-memory seam (wsm.InMemoryFromEnv), already
// proved by the boot and refused for a joining daemon.
func openState(ctx context.Context, layout stateroot.Layout, log dlog.Logger, joining bool, temporary tempdirs.Guard, unsynced bool, memory wsm.InMemoryTestRun) (wsm.DB, error) {
	open := wsm.Open
	if joining {
		open = wsm.OpenJoining
	}
	// THE WATCHER'S FILE beside the daemon's is attached read-only by every
	// connection, for what the links draw (wsm, watcherservice.go).
	opts := []wsm.Option{wsm.WithLogger(log), wsm.WithTemporaryGuard(temporary), wsm.WithWatcherFile(layout.WatcherDB())}
	if unsynced {
		opts = append(opts, wsm.WithUnsyncedWrites())
	}
	if memory.Enabled() {
		open = func(ctx context.Context, _ string, opts ...wsm.Option) (wsm.DB, error) {
			return wsm.OpenForTestRun(ctx, memory, opts...)
		}
	}
	db, err := open(ctx, layout.DB(), opts...)
	if err != nil {
		log.Error("daemon.cmd.state", "the state client could not be opened", dlog.Context{
			"path":    layout.DB(),
			"joining": joining,
			"error":   err.Error(),
		})
		return nil, fmt.Errorf("zettel: open the state client: %w", err)
	}
	return db, nil
}

// workspaceIDLookup answers a workspace directory's daemon-minted id out of
// the roster. A directory the roster does not know is an ERROR, never a
// path-derived stand-in: the caller that asked for the sink reports it, and
// the record is refused rather than attributed to an id no other runtime
// would ever state.
func workspaceIDLookup(ctx context.Context, db wsm.DB) dlog.WorkspaceIDLookup {
	return func(dir string) (string, error) {
		record, err := db.WorkspaceByDir(ctx, dir)
		if err != nil {
			return "", fmt.Errorf("look up the workspace registered at %q: %w", dir, err)
		}
		return string(record.ID), nil
	}
}

// serveExit is what serve's shutdown runs, and what it reports through.
type serveExit struct {
	// OnShuttingDown, when non-nil, is invoked once, at the very start of the
	// shutdown sequence, while the listener is still accepting — it is where
	// the advertisement is withdrawn so a client forwarding during shutdown
	// finds no address rather than a present address backed by a listener
	// that has stopped accepting.
	OnShuttingDown func()
	// AwaitCreates, when non-nil, closes the create gate and waits for every
	// create in flight; the shutdown runs it right after OnShuttingDown and
	// before any answer or stream is ended, so a create's outcome still
	// reaches its client.
	AwaitCreates func()
	// EndStreams, when non-nil, ends every standing stream the surface serves
	// (the server's Close); the shutdown runs it once the pushes owed were
	// sent, and waits for every stream's end -- each answer and each end
	// frame -- to be on the socket before the process can exit. Nil ends
	// nothing, and the answers' ends are still waited on.
	EndStreams func()
	// Mark, when non-nil, is told each step of the shutdown and when it began,
	// so the teardown record (teardownClock) names which step an exit spent
	// its time in.
	Mark func(step string, start time.Time)
	// Grace bounds the in-flight requests `Server.Shutdown` waits for; zero
	// means shutdownGrace. It is a seam because the behavior under test is a
	// grace running out, and a test must not wait out the production bound
	// to observe it.
	Grace time.Duration
	// Log is where the shutdown reports a grace it ran out. Required.
	Log dlog.Logger
	// HandBack gives the holder a connection accepted on the shared address
	// and never read (sharedTake.handBack). Nil hands nothing back: every
	// requestless connection is closed.
	HandBack func(*os.File) error
}

// serve runs the http server on the claimed listener until ctx ends, then shuts
// it down gracefully.
//
// EVERY BOUND THE SHUTDOWN CAN RIDE IS REPORTED AT WARN OR WORSE, so an exit
// that waited a bound out says so in the log rather than only in its timing:
// the gate's own waits report theirs, and the http shutdown's grace is
// reported here.
func serve(ctx context.Context, l net.Listener, h http.Handler, exit serveExit) error {
	if exit.Log == nil {
		panic("zettel: serve was given no logger; the exit could not report a grace it ran out")
	}
	mark := exit.Mark
	if mark == nil {
		mark = func(string, time.Time) {}
	}
	grace := exit.Grace
	if grace == 0 {
		grace = shutdownGrace
	}
	// THE GRACE HAS TO BE OURS, so the handler must carry the gate that counts
	// the calls being answered. `Server.Shutdown` cannot do it: every client
	// dials h2c, `h2c.NewHandler` serves such a connection by HIJACKING it,
	// and net/http neither closes nor waits for a hijacked connection — so
	// Shutdown returns at once and the exit runs over the calls in flight.
	// See server.Serving.
	gate, ok := h.(server.RequestGate)
	if !ok {
		return fmt.Errorf("zettel: the serving handler carries no in-flight request gate; an orderly exit would cut every call it is still answering")
	}
	conns := &connStates{byConn: map[net.Conn]http.ConnState{}, born: map[net.Conn]time.Time{}, handed: map[net.Conn]bool{}, log: exit.Log, handBack: exit.HandBack}
	srv := &http.Server{Handler: closingHTTP1(h), ConnState: conns.track}
	// A CONNECTION THAT HAS DELIVERED NO REQUEST OWES NOTHING, and
	// `Server.Shutdown` waits for it anyway: it polls, on an interval that
	// doubles to 500ms, until every connection it tracks is idle, and a
	// connection still in StateNew is not idle until it is 5s old. A webview
	// holds exactly such a spare socket open, so every exit sat in that poll
	// (measured 2026-10-06: one StateNew connection on every exit, the poll
	// 140-1100ms under load, and a replacement daemon waiting on the boot
	// claim behind it until an e2e reconnect bound expired). Shutdown closes
	// the listeners before it runs this hook, so no new connection can
	// arrive; the ones that never sent a request are closed as a closed
	// listener would have refused them.
	// THE EXIT WAITS FOR THIS HOOK. `Server.Shutdown` starts it on its own
	// goroutine and never waits for it, and a hand-back's connection is
	// closed by net/http the moment its read is interrupted, so Shutdown
	// returned while the holder was still answering a return: the process
	// exited over the exchange and the holder's answer hit a broken pipe
	// (2026-11-22, e2e AStopAfterACompletedTurnLeavesOnTheStop). Each
	// hand-back is bounded by sockethold.TakeBound, so the wait is too.
	closeRequestless, requestlessClosed := joined(conns.closeRequestless)
	srv.RegisterOnShutdown(closeRequestless)
	done := make(chan error, 1)
	// SERVED THROUGH THE GATE'S OWN LISTENER, so the calls it counts are held
	// open until their bytes are on the socket. A handler returning is not its
	// answer leaving, and neither is the request context's cancellation — see
	// server.WriteBarrier.
	// inflight: joined: the function that starts it waits for it.
	go func() { done <- srv.Serve(gate.Listener(l)) }()
	select {
	case err := <-done:
		if errors.Is(err, http.ErrServerClosed) {
			return nil
		}
		return err
	case <-ctx.Done():
		// THE ADVERTISEMENT COMES DOWN BEFORE THE LISTENER STOPS ACCEPTING.
		// A daemon that is shutting down is "not there" for clients, so its
		// address is withdrawn the instant shutdown begins — while srv.Serve
		// is still accepting — rather than after Shutdown has stopped the
		// listener. Withdrawing here closes the shutdown transient that
		// realtest 1 caught: a present daemon.addr backed by a listener that
		// no longer accepts, which the sidecar forwarded into and logged as a
		// real connection-refused WARN. With the address gone first, a forward
		// during shutdown finds no address and is the vanished-address
		// transient the sidecar already treats as gone.
		if exit.OnShuttingDown != nil {
			exit.OnShuttingDown()
		}
		// NO CREATE IS CUT OFF BY THE EXIT. Every create admitted finishes,
		// and publishes its outcome, before anything below waits on answers
		// or ends a stream; one asked for from here is refused standing_down.
		if exit.AwaitCreates != nil {
			start := time.Now()
			exit.AwaitCreates()
			mark("serve_await_creates", start)
		}
		// ONE DEADLINE, THE EXIT'S GRACE. Every wait below ends on its own
		// event (a handler's return, a push sent, a stream's end on the
		// socket); the deadline is only where something that never comes is
		// given up on, so a loaded host spends more of the grace instead of
		// tripping a bound sized for an idle one. A phase the exit starts
		// itself (the streams' end, the GOAWAY) is never handed it already
		// spent: it gets at least streamEndBound of its own (phaseDeadline).
		deadline := time.Now().Add(grace)
		// THE CALLS BEING ANSWERED GO FIRST. `UpdateShutdownSchedule{now}`
		// ends the serving lifetime from inside its own handler, so the exit
		// races its own answer unless something holds the exit until that
		// answer is produced and then written. Measured in the e2e sandbox:
		// the handler recorded "applied the shutdown schedule" and every open
		// stream had been ended 211 microseconds later, so the caller read
		// `unexpected EOF` from a stop the daemon had performed. This waits
		// for the handlers; the last wait below waits for their bytes.
		start := time.Now()
		gate.AwaitQuiet(time.Until(deadline))
		mark("serve_await_quiet", start)
		// AND THEN THE STANDING STREAMS' OWN LAST WORDS. `drain.fire` pushes
		// `DaemonShutdownAnnounced` onto every WatchDaemon stream and calls
		// Exit on the next line; ending the streams before each push is sent
		// would close them over an announcement that never reached the page
		// (`TestWebappLayerRoster`'s "the drain banner was never drawn"). Each
		// push is counted until its stream sent it, so this waits for exactly
		// the pushes owed and not for the link to fall silent.
		start = time.Now()
		gate.AwaitPushesSent(deadline)
		mark("serve_pushes_sent", start)
		// EVERY STANDING STREAM ENDS WITH ITS END FRAME, BEFORE THE PROCESS
		// CAN EXIT. `Shutdown` below cannot do it: it neither closes nor waits
		// for a hijacked h2c connection, and the surface's own Close used to
		// run only as a deferred call the process exit raced -- so every client
		// still watching (a workspace no transfer notice reached, the roster)
		// read "producer closed without an end frame". The streams are ended
		// here, after the last pushes were sent, and the exit waits for every
		// h2 stream's end -- each answer and each end frame -- to reach the
		// socket. This holds on EVERY exit path: a handover's last transfer, a
		// restart's stand-down, a drain, a signal, a state-root loss.
		endStreams := exit.EndStreams
		if endStreams == nil {
			// NOTHING STANDING TO END, but every answer's end is still waited
			// onto the socket.
			endStreams = func() {}
		}
		start = time.Now()
		ending := phaseDeadline(deadline, start, streamEndBound)
		gate.EndStreams(ending, endStreams)
		gate.AwaitStreamsEnded(ending)
		mark("serve_end_streams", start)
		// THE GRACE IS BOUNDED. Graceful shutdown waits for every in-flight
		// request, and this daemon's Watch* handlers are STANDING STREAMS that
		// end only when their client goes away — so an unbounded wait is a
		// daemon that never exits whenever anything is watching it, which is
		// every handover. In-flight unary calls get the grace; whatever is
		// still open when it expires is closed.
		shutdown, cancel := context.WithTimeout(context.Background(), grace)
		defer cancel()
		start = time.Now()
		held := conns.summary()
		err := srv.Shutdown(shutdown)
		after := conns.summary()
		mark("serve_http_shutdown(held "+held+"; after "+after+")", start)
		start = time.Now()
		requestlessClosed()
		mark("serve_requestless_closed", start)
		if errors.Is(err, context.DeadlineExceeded) {
			exit.Log.Warn("daemon.cmd.serve", "the exit's http shutdown grace expired with connections still held; closing them under their requests", dlog.Context{
				"grace_ms": grace.Milliseconds(),
				"held":     held,
				"after":    after,
			})
			err = srv.Close()
		}
		// NO CALL IS ADMITTED AND THEN CUT. A client keeps calling on the h2c
		// connection it already holds, and `Shutdown` above neither closes nor
		// waits for one, so a call that arrived after the waits above was
		// admitted, answered by nobody the exit waited for, and cut by the
		// process exit: an incumbent asked something in its last milliseconds
		// after a handover read `unexpected EOF` instead of its typed
		// `transferring_away` (`TestARestartAskedOfAMovedWorkspaceIsForwardedToTheSuccessor`).
		// The listener is closed now, so no connection arrives; every h2
		// connection is sent its GOAWAY, after which a new stream is never
		// admitted and its client opens it anew; and the streams admitted
		// before the GOAWAY are awaited onto the socket. Both waits ride the
		// exit's one deadline, or streamEndBound from here when that is later
		// (phaseDeadline): a GOAWAY is one frame, and a call admitted late is
		// answered as any other.
		start = time.Now()
		refusing := phaseDeadline(deadline, start, streamEndBound)
		gate.GoAway(refusing)
		gate.AwaitStreamsEnded(refusing)
		mark("serve_go_away", start)
		return err
	}
}

// joined answers RUN, which runs F, and WAIT, which returns once RUN has
// returned: for work handed to a caller that starts it and does not wait for
// it. WAIT before any RUN blocks until one runs.
func joined(f func()) (run func(), wait func()) {
	done := make(chan struct{})
	var once sync.Once
	return func() {
			defer once.Do(func() { close(done) })
			f()
		}, func() {
			<-done
		}
}

// connStates tracks every connection net/http still holds, by state, so the
// teardown record can say what `Server.Shutdown` was waiting on: it polls,
// with a growing interval, until every connection it tracks is idle.
type connStates struct {
	mu     sync.Mutex
	byConn map[net.Conn]http.ConnState
	// born is when each connection still in StateNew was accepted.
	born map[net.Conn]time.Time
	// log records a connection that closed without delivering a request.
	log dlog.Logger
	// closeFailures are the errors closing a requestless connection met,
	// reported through summary rather than dropped.
	closeFailures []string
	// handBack gives the holder an unread shared connection; handed are the
	// ones it took, whose close is no lost call.
	handBack func(*os.File) error
	handed   map[net.Conn]bool
}

func (c *connStates) track(conn net.Conn, state http.ConnState) {
	c.mu.Lock()
	defer c.mu.Unlock()
	was, known := c.byConn[conn]
	switch state {
	case http.StateClosed, http.StateHijacked:
		if known && was == http.StateNew && state == http.StateClosed && !c.handed[conn] {
			c.recordRequestless(conn)
		}
		delete(c.handed, conn)
		delete(c.byConn, conn)
		delete(c.born, conn)
	default:
		if state == http.StateNew {
			c.born[conn] = time.Now()
		}
		c.byConn[conn] = state
	}
}

// recordRequestless records, at INFO, an accepted connection that closed
// before it delivered a request.
//
// A CALL LOST BEFORE ANY HANDLER IS SEEN HERE OR NOWHERE (2026-11-18: unary
// calls timed out across two handovers with no handler record of them). A
// client that dialed and wrote its call, then closed on its own timeout,
// shows as such a connection about that timeout old; with no such record,
// the call's bytes never reached this daemon's listener.
func (c *connStates) recordRequestless(conn net.Conn) {
	c.log.Info("daemon.server.conn_requestless", "an accepted connection closed before it delivered a request", dlog.Context{
		"remote": server.RemoteAddress(conn),
		"age_ms": time.Since(c.born[conn]).Milliseconds(),
	})
}

// closeRequestless closes every connection that has not delivered a request.
func (c *connStates) closeRequestless() {
	c.mu.Lock()
	var requestless []net.Conn
	for conn, state := range c.byConn {
		if state == http.StateNew {
			requestless = append(requestless, conn)
		}
	}
	c.mu.Unlock()
	for _, conn := range requestless {
		// A CONNECTION OF THE SHARED ADDRESS IS THE NEXT DAEMON'S when nothing
		// was read of it (server.HandBackUnread): its client may be writing its
		// call this instant, and closing it would cut that call off.
		if c.handBack != nil {
			// MARKED BEFORE THE HAND-BACK, which closes it: its close is then
			// no lost call.
			c.mu.Lock()
			c.handed[conn] = true
			c.mu.Unlock()
			outcome, err := server.HandBackUnread(conn, c.handBack)
			if err != nil || outcome != server.HandedBack {
				c.mu.Lock()
				delete(c.handed, conn)
				c.mu.Unlock()
			}
			switch {
			case err != nil:
				c.log.Error("daemon.server.hand_back", "an unread connection of the shared address could not be handed back; it was closed", dlog.Context{
					"remote": server.RemoteAddress(conn), "error": err.Error()})
				continue
			case outcome == server.HandedBack:
				c.log.Info("daemon.server.hand_back", "handed an unread connection of the shared address back to the holder, for the daemon accepting next", dlog.Context{
					"remote": server.RemoteAddress(conn)})
				continue
			case outcome == server.ReadFrom:
				continue
			}
		}
		if err := conn.Close(); err != nil {
			c.mu.Lock()
			c.closeFailures = append(c.closeFailures, err.Error())
			c.mu.Unlock()
		}
	}
}

// summary answers the held connections counted by state, as "new=N active=N idle=N".
func (c *connStates) summary() string {
	c.mu.Lock()
	defer c.mu.Unlock()
	counts := map[http.ConnState]int{}
	for _, state := range c.byConn {
		counts[state]++
	}
	out := fmt.Sprintf("new=%d active=%d idle=%d", counts[http.StateNew], counts[http.StateActive], counts[http.StateIdle])
	if len(c.closeFailures) > 0 {
		out += fmt.Sprintf(" close_failed=%q", c.closeFailures)
	}
	return out
}

// closingHTTP1 answers every HTTP/1.1 request with `Connection: close`, so an
// HTTP/1.1 connection ends right after the response that says so and none is
// ever left idle. ON THE SHARED ADDRESS A CONNECTION IS THE DAEMON'S THAT
// ACCEPTED IT: an idle keep-alive connection a departing daemon closed raced
// the request its client was sending on it (2026-11-18: a page reloaded onto
// the shared address mid-handover read "fetch failed" for its adopt, sent on
// a pooled connection the incumbent closed as it exited), and no client can
// tell a close it raced from a refusal. A fresh loopback connection per call
// is cheap; every stream is one long request anyway. HTTP/2 connections end
// with their GOAWAY (serve), which tells the client which streams it may
// send again.
func closingHTTP1(h http.Handler) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.ProtoMajor == 1 {
			w.Header().Set("Connection", "close")
		}
		h.ServeHTTP(w, r)
	})
}

// shutdownGrace is how long in-flight requests have to finish before the
// standing streams are closed underneath them.
const shutdownGrace = 2 * time.Second

// streamEndBound is the least an exit phase the exit starts itself -- ending
// the standing streams, and refusing every new stream with a GOAWAY -- has to
// see every h2 stream's end onto the socket, counted from that phase's start
// (phaseDeadline). Measured: serve_end_streams in the teardown records of 65
// exits, 2026-10-28 to 2026-11-27, ran 13-173ms (worst 173ms); serve_go_away
// ran under 1ms in all of them.
const streamEndBound = 450 * time.Millisecond

// phaseDeadline is the deadline of an exit phase starting at NOW: the exit's
// own DEADLINE, or NOW plus BOUND when that is later.
//
// A PHASE THE EXIT STARTS ITSELF IS NEVER HANDED A DEADLINE ALREADY SPENT.
// The waits before it ride the exit's one deadline, and a call that answers
// only when the daemon's lifetime ends (a script run under it) holds the quiet
// wait for the whole grace; the streams it is ended after then had no time at
// all, and every client still watching read a cut connection although each
// stream's end was on the socket some 30ms later (2026-11-28T00:33Z handover:
// 32 standing streams, 4 GOAWAYs and 2 answers reported cut).
func phaseDeadline(deadline, now time.Time, bound time.Duration) time.Time {
	if own := now.Add(bound); own.After(deadline) {
		return own
	}
	return deadline
}

// bootModeFor is how this boot reads a held boot claim: a replacement waits
// for its incumbent without probing the serving lock, because the incumbent
// spawned it while still serving; every other boot refuses a serving holder.
func bootModeFor(opts options) daemonaddr.BootMode {
	if opts.replacing {
		return daemonaddr.BootReplacing
	}
	return daemonaddr.BootOrdinary
}

// expectBootReconnects expects the host and webview streams of every open,
// shown workspace back, timed from started: the workspaces Emacs reopens
// after an ordinary boot.
func expectBootReconnects(ctx context.Context, db interface {
	ListWorkspaces(context.Context) ([]wsm.Workspace, error)
}, reconnects *restarttiming.Reconnects, started time.Time) error {
	workspaces, err := db.ListWorkspaces(ctx)
	if err != nil {
		return fmt.Errorf("list the workspaces a boot expects back: %w", err)
	}
	var open []ids.WorkspaceID
	for _, w := range workspaces {
		if !w.Finished && !w.Backlogged {
			open = append(open, w.ID)
		}
	}
	reconnects.Expect(restarttiming.ReconnectCold, started, restarttiming.ReconnectHost, open...)
	reconnects.Expect(restarttiming.ReconnectCold, started, restarttiming.ReconnectWeb, open...)
	return nil
}

// publisher is the slice of daemonaddr.Claim publishOwnership needs.
type publisher interface {
	Publish() error
	Departed() bool
}

// publishOwnership publishes the two advertisements of a daemon that owns
// its workspaces, daemon.addr and then the metrics target, always together and
// in that order: an incumbent at boot, a successor through the rollout's
// WriteDaemonAddr hook once it owns every workspace.
//
// THE SHARED LISTENER IS TAKEN FIRST because the take names the shared
// address in the claim (sharedTake.take, Claim.Advertise), and that address is
// what Publish writes; a publish first would advertise the private address.
//
// A DAEMON STANDING DOWN TAKES AND ADVERTISES NOTHING. Its claim departed at
// the start of its shutdown (beginShutdown), so it neither takes the shared
// listener nor writes daemon.addr or the metrics target, and answers
// daemonaddr.ErrDeparted (a successor whose adoption finished 4s into its
// stand-down published, 2026-11-22). The question is asked up front; Publish
// asks it again under the claim's lock, which is what makes a departure racing
// this call leave no address standing.
func publishOwnership(claim publisher, surface *runtimemetrics.Surface, shared *sharedTake) error {
	if claim.Departed() {
		return fmt.Errorf("publish daemon.addr: %w", daemonaddr.ErrDeparted)
	}
	if err := shared.take(); err != nil {
		return err
	}
	if err := claim.Publish(); err != nil {
		return fmt.Errorf("publish daemon.addr: %w", err)
	}
	if err := surface.Advertise(); err != nil {
		return fmt.Errorf("advertise the metrics target: %w", err)
	}
	return nil
}

// joiningVerdict is the claim record's verdict for a joining successor, which
// takes no boot claim at bind and so decided none.
const joiningVerdict daemonaddr.ClaimVerdict = "joining_no_claim"

// departer is the slice of daemonaddr.Claim that beginShutdown needs.
type departer interface {
	Depart() error
}

// beginShutdown is the shutdown's first step: the claim DEPARTS -- releasing
// the serving lock, so a daemon booting from here on waits for this one's exit
// rather than refusing at once -- and only then is daemon.addr withdrawn.
//
// THE ORDER IS LOAD-BEARING. Emacs spawns a daemon when it finds no address,
// and every answer this daemon still owes leaves after this step (serve runs
// it before AwaitQuiet). A daemon spawned in response to either must find
// this one departed; a withdrawal first would let one find the address gone
// and the serving lock still held, and refuse to replace a daemon on its way
// out. A failed departure is ERROR and the withdrawal still runs: the worst it
// leaves is a booting daemon that refuses where it would have waited.
func beginShutdown(claim departer, accept sharedStopper, withdrawal *addrWithdrawal, log dlog.Logger) func() {
	return func() {
		// THE SHARED LISTENER STOPS FIRST, before anything the next daemon
		// waits on is released: from here on a connect to the shared address
		// queues for the daemon that takes the boot claim next, and none
		// reaches this one (docs/investigations/
		// 2026-11-18-stable-sockets-design.md, D2).
		if err := accept.StopShared(); err != nil {
			log.Error("daemon.cmd.exit", "the shared listener could not be stopped at the start of shutdown", dlog.Context{
				"error": err.Error(),
			})
		}
		if err := claim.Depart(); err != nil {
			log.Error("daemon.cmd.exit", "the serving lock could not be released at the start of shutdown", dlog.Context{
				"error": err.Error(),
			})
		}
		withdrawal.begin()
	}
}

// withdrawer is the slice of daemonaddr.Claim that addrWithdrawal needs: the
// idempotent, address/pid-guarded removal, answering what it read.
type withdrawer interface {
	Withdraw() (daemonaddr.Withdrawal, error)
}

// addrWithdrawal takes daemon.addr down and keeps the exit's records honest.
//
// A daemon that is shutting down is "not there" for clients, so begin removes
// the advertisement at the START of shutdown — before the listener stops
// accepting — closing the shutdown transient realtest 1 caught: a present
// daemon.addr backed by a listener that no longer accepts, which the sidecar
// forwarded into and logged as a real connection-refused WARN.
//
// finish is the deferred catch-all covering boot errors and paths that never
// reached serving. Withdraw is idempotent, so finish is a safe no-op after
// begin; the early flag keeps that no-op from being recorded as a successor
// takeover. A "withdrew" record fires only when a call actually removed the
// file, and a Withdraw error is always surfaced at ERROR.
//
// EVERY RECORD NAMES WHAT THE FILE HELD (withdrawalFields): this daemon's own
// advertisement beside the pid and addresses daemon.addr named when it was
// read, or that it was absent or unread. A record naming only this daemon's
// address could not tell whose file a withdrawal left alone, and every daemon
// advertises the same shared address (2026-11-22).
type addrWithdrawal struct {
	claim withdrawer
	log   dlog.Logger
	early bool
}

// withdrawalFields are what every withdrawal record carries: this claim's
// advertised address, pid and private address, and daemon.addr's pid, shared
// address and private address as read, or "file" naming why there are none.
func withdrawalFields(wd daemonaddr.Withdrawal) dlog.Context {
	fields := dlog.Context{
		"address":         wd.Address,
		"pid":             wd.PID,
		"private_address": wd.Private,
	}
	switch {
	case !wd.Read:
		fields["file"] = "unread"
	case !wd.Present:
		fields["file"] = "absent"
	default:
		fields["file"] = "present"
		fields["file_address"] = wd.File.Address
		fields["file_pid_known"] = wd.File.PIDKnown
		if wd.File.PIDKnown {
			fields["file_pid"] = wd.File.PID
		}
		fields["file_private_address"] = wd.File.Private
	}
	return fields
}

// begin withdraws the advertisement at the start of the shutdown sequence.
func (w *addrWithdrawal) begin() {
	wd, err := w.claim.Withdraw()
	if err != nil {
		w.log.Error("daemon.cmd.exit", "daemon.addr could not be withdrawn", dlog.Merge(withdrawalFields(wd), dlog.Context{
			"error": err.Error(),
		}))
		return
	}
	if wd.Withdrawn {
		w.early = true
		w.log.Info("daemon.cmd.exit", "daemon.addr was withdrawn at the start of shutdown, before the listener stopped accepting", withdrawalFields(wd))
	}
}

// finish is the deferred catch-all withdrawal, run on every exit.
func (w *addrWithdrawal) finish() {
	wd, err := w.claim.Withdraw()
	if err != nil {
		w.log.Error("daemon.cmd.exit", "daemon.addr could not be withdrawn", dlog.Merge(withdrawalFields(wd), dlog.Context{
			"error": err.Error(),
		}))
		return
	}
	if wd.Withdrawn {
		w.log.Info("daemon.cmd.exit", "daemon.addr was withdrawn", withdrawalFields(wd))
		return
	}
	if w.early {
		// begin already took the file down at the start of shutdown; this
		// catch-all had nothing left to do.
		w.log.Debug("daemon.cmd.exit", "daemon.addr was already withdrawn at the start of shutdown", withdrawalFields(wd))
		return
	}
	// The file names somebody else -- a successor that took over and published
	// its own address -- or nothing at all.
	w.log.Info("daemon.cmd.exit", "daemon.addr was left alone; it does not name this daemon", withdrawalFields(wd))
}

// testBarrierEnv is set to "1" by the integration harness for every daemon it
// starts; it is what serves the test barrier (server.Deps.TestBarrier).
const testBarrierEnv = "ZETTEL_TEST_BARRIER"

// loopJoinBound is how long the exit waits for the background loops to leave
// after their serving context ended. Every loop is a ticker whose iteration is
// itself bounded, so this is not a shutdown budget: it covers one in-flight
// iteration finishing. A loop still running after it is a FAULT to report —
// the teardown that follows will run under it — never something to keep
// waiting on, because an unbounded wait is a daemon that does not exit.
const loopJoinBound = 2 * time.Second

// joinQueueWork waits, bounded, for the prompt queue's own background
// goroutines to leave, and says so loudly when they do not: at ERROR WITH A
// GOROUTINE DUMP, as a background loop's overrun is (joinBackgroundLoops).
// The record alone named nothing of what held the queue's work past its
// bound at the 2026-12-14 22:32:18 handover; the dump names the blocked
// call's stack.
func joinQueueWork(drain func(time.Duration) bool, bound time.Duration, log dlog.Logger) {
	if drain(bound) {
		log.Debug("daemon.cmd.serve", "the prompt queue's background work left before the teardown", nil)
		return
	}
	recordGoroutineDump(log, "daemon.cmd.serve", logsite.Msg("the prompt queue's background work outlived its serving context; tearing down under it"), dlog.Context{
		"bound_ms": bound.Milliseconds(),
	})
}

// joinLandingDeploys waits, bounded, for the deploys merge landings started,
// saying so loudly when one does not leave, with a goroutine dump as
// joinQueueWork records one.
func joinLandingDeploys(drain func(time.Duration) bool, bound time.Duration, log dlog.Logger) {
	if drain(bound) {
		log.Debug("daemon.cmd.serve", "every landing's deploy recorded its end before the teardown", nil)
		return
	}
	recordGoroutineDump(log, "daemon.cmd.serve", logsite.Msg("a landing's deploy outlived its serving context; tearing down under it"), dlog.Context{
		"bound_ms": bound.Milliseconds(),
	})
}

// joinDetachedStarts ends the session starts that run off a caller's goroutine
// and waits, bounded, for them to leave, saying so loudly when one does not,
// with a goroutine dump as joinQueueWork records one.
func joinDetachedStarts(drain func(time.Duration) bool, bound time.Duration, log dlog.Logger) {
	if drain(bound) {
		log.Debug("daemon.cmd.serve", "every detached session start left before the teardown", nil)
		return
	}
	recordGoroutineDump(log, "daemon.cmd.serve", logsite.Msg("a detached session start outlived its serving context; tearing down under it"), dlog.Context{
		"bound_ms": bound.Milliseconds(),
	})
}

// runningLoops is the set of background loops the serving lifetime started,
// with the names of those still running, so an exit that outlives
// loopJoinBound names the loop it is tearing down under instead of only
// counting it.
type runningLoops struct {
	wg      sync.WaitGroup
	mu      sync.Mutex
	running map[string]int
}

// Go runs one named loop on its own goroutine and joins it with the rest.
func (r *runningLoops) Go(name string, run func()) {
	r.mu.Lock()
	if r.running == nil {
		r.running = map[string]int{}
	}
	r.running[name]++
	r.mu.Unlock()
	r.wg.Add(1)
	inflight.Standing(func() {
		defer r.wg.Done()
		defer r.left(name)
		run()
	})
}

func (r *runningLoops) left(name string) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.running[name]--
	if r.running[name] == 0 {
		delete(r.running, name)
	}
}

// outstanding names the loops still running, sorted.
func (r *runningLoops) outstanding() []string {
	r.mu.Lock()
	defer r.mu.Unlock()
	names := make([]string, 0, len(r.running))
	for name := range r.running {
		names = append(names, name)
	}
	sort.Strings(names)
	return names
}

// closeRosterChangers closes what changes the roster, then the roster's
// durable writes, as teardown steps in this order; a nil step is skipped.
//
// THE BANNERS CLOSE AFTER THE WATCHERS: no turn end can raise another banner
// then.
//
// THE ROSTER SETTLES AFTER THE BANNERS, the last of what changes it, and
// BEFORE ITS WRITERS CLOSE. A change the roster took POSTED (its footer status
// edge, sidebar resolver.FooterStatusChanged) is reported off its caller's
// goroutine, and closing the watch fleet severs every footer, which posts
// exactly such an edge. Unsettled, that batch reached the status-change
// writer after its Close, which then writes on the caller's goroutine, and
// after the state client closed, against a closed database (2026-11-25).
// Settled, every posted change has reached its writer before the writer
// flushes, so the write is made while the state client is open.
//
// THE ROSTER'S HELD WRITES ARE WRITTEN LAST, and before the state client
// closes, which `run` arms to run after this.
func closeRosterChangers(teardown *teardownClock, built *graph) {
	steps := []struct {
		name string
		fn   func()
	}{
		{"close_watchers", built.CloseWatchers},
		{"close_banners", built.CloseBanners},
		{"settle_roster", built.SettleRoster},
		{"close_roster_writes", built.CloseRosterWrites},
	}
	for _, s := range steps {
		if s.fn != nil {
			teardown.step(s.name, s.fn)
		}
	}
}

// joinBackgroundLoops waits, bounded, for every background loop to leave, and
// says so loudly when one does not: the record names the loops still running
// and carries every goroutine's stack, which is what names the call each one
// is blocked in.
func joinBackgroundLoops(loops *runningLoops, bound time.Duration, log dlog.Logger) {
	left := make(chan struct{})
	// inflight: joined: the function that starts it waits for it.
	go func() {
		loops.wg.Wait()
		close(left)
	}()
	select {
	case <-left:
		log.Debug("daemon.cmd.serve", "every background loop left before the teardown", nil)
	case <-time.After(bound):
		recordGoroutineDump(log, "daemon.cmd.serve", logsite.Msg("a background loop outlived its serving context; tearing down under it"), dlog.Context{
			"bound_ms": bound.Milliseconds(),
			"loops":    loops.outstanding(),
		})
	}
}

// identityReader names a process; procmetrics.Kernel in production.
type identityReader interface {
	Identity(pid int) (procmetrics.Identity, error)
}

// nameClaimHolder adds to a boot refusal's record the process the kernel
// named as holding the lock that refused it, read at the refusal: its pid,
// which lock it held, and, while it still runs, its name and parent. A
// refusal is otherwise silent about WHO refused it, and a holder that is not
// the incumbent daemon (a child it had not finished spawning, on 2026-10-22)
// reads exactly like one.
func nameClaimHolder(record dlog.Context, err error, procs identityReader) {
	var held *daemonaddr.HeldError
	if !errors.As(err, &held) {
		return
	}
	record["held_lock"] = held.Path
	if held.Holder.PID == 0 {
		record["holder"] = "the kernel named no holder"
		return
	}
	record["holder_pid"] = held.Holder.PID
	id, ierr := procs.Identity(held.Holder.PID)
	switch {
	case errors.Is(ierr, procmetrics.ErrGone):
		record["holder"] = "exited since the refusal"
	case ierr != nil:
		record["holder"] = "could not be read: " + ierr.Error()
	default:
		record["holder"] = id.Name
		record["holder_ppid"] = id.PPID
	}
}

// primeOpeningViews publishes what a client must be able to receive before it
// has asked for anything (Built.Prime), when the graph has any. A failure is
// the boot's: recorded at ERROR and returned, so the daemon never serves
// without its opening views.
func primeOpeningViews(serving context.Context, log dlog.Logger, prime func(context.Context) error) error {
	if prime == nil {
		return nil
	}
	primeStart := time.Now()
	if err := prime(serving); err != nil {
		log.Error("daemon.cmd.serve", "the opening views could not be published", dlog.Context{
			"error": err.Error(),
		})
		return fmt.Errorf("zettel: publish the opening views: %w", err)
	}
	// TIMED, because it stands between the boot's reconciliation and
	// serving: whatever it costs, every client waits.
	log.Info("daemon.cmd.serve", "published the opening views", dlog.Context{
		"took_ms": time.Since(primeStart).Milliseconds(),
	})
	return nil
}
