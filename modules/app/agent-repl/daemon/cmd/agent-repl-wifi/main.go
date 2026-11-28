// Command agent-repl-wifi is the persistent-wifi service: a singleton the
// platform's service manager keeps running, like the store and the test
// service. It owns the machine's lid-closed operation (the lid and power
// source watchers, the power settings, the display sleep, the application
// freeze and the Wi-Fi failover) and serves persistentwifi.v1.PersistentWifi
// to the agent-repl daemon over a unix socket a socket holder owns, so the
// daemon's connects queue until the service accepts.
//
// Flags (every path is injectable, so a test can point it at a temp dir):
//
//	--socket        UDS path to serve on, bound itself only with no --holder
//	--holder        the socket holder's control socket: the listener is taken
//	                from it, so the socket outlives every restart
//	--listen-fd     an inherited, already-listening unix socket to serve on
//	                (unset: -1); a test harness binds the socket itself, so a
//	                client's connect queues until the service accepts
//	--state-dir     the state root (default AGENT_REPL_STATE_DIR, else
//	                ~/.claude-emacs): the run log and the frozen set live under it
//	--metrics-root  the always-on metrics surface's root (empty = off)
//
// The verb `thaw-guard` runs the thaw guard (freeze.go) the service starts.
package main

import (
	"context"
	"flag"
	"fmt"
	"os"
	"os/signal"
	"path/filepath"
	"sync"
	"syscall"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/logsite"
	"agentrepl/logging/metrics"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/netwatch"
	"agent-repld/internal/persistentwifi"
	"agent-repld/internal/scriptrunner"
	"agent-repld/internal/servicemain"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/wifimetrics"
	"agent-repld/internal/wifirpc"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "persistent-wifi"

// THE THREE BOUNDS BELOW WERE SIZED FIRST AT FIVE TIMES AN IDLE-HOST
// MEASUREMENT, AND THAT WAS TOO TIGHT UNDER THE GATE'S LOAD: a stop of the
// controller's loops ran past 2ms in a merge gate at 90% host load (2026-11-26),
// where the same stop took at worst 0.19ms over 12 services under the test
// runner's CPU governor. Until the loaded stops are measured they are 100ms:
// 5x of a 20ms stop, a stall the gate's load makes plausible and a stuck loop
// does not. Every stop records its own times (`drain_us`, `loops_us` on the
// service's "stop steps ended" record), so the bounds are re-sized from real
// stops under load.

// shutdownGrace bounds the orderly drain of in-flight requests: a standing
// watch is one and ends with the drain, and the daemon opens it again. Idle
// worst 0.33ms over 50 drains on 2026-11-26 (see above for the loaded bound).
const shutdownGrace = 100 * time.Millisecond

// probeTimeout bounds the dial that decides whether an existing socket has a
// live service behind it, when the service binds its own socket. Idle worst
// 24us over 300 dials on 2026-11-26 (see above for the loaded bound).
const probeTimeout = 100 * time.Millisecond

// stopGrace bounds the controller's loops ending once the service is told to
// stop. Idle worst 0.25ms over 200 stops over the loop's fakes and 0.19ms over
// 12 real services on 2026-11-26 (see above for the loaded bound). The
// operating system's own lid and network watchers are bounded by the same
// constant.
const stopGrace = 100 * time.Millisecond

func main() {
	if len(os.Args) > 1 && os.Args[1] == thawGuardVerb {
		os.Exit(runThawGuard(os.Args[2:], os.Stderr))
	}
	home, err := os.UserHomeDir()
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-wifi: resolve the home directory: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", filepath.Join(home, ".cache", "agent-repl", "sock", "persistent-wifi.sock"), "UDS path to serve persistentwifi.v1.PersistentWifi on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $AGENT_REPL_STATE_DIR, else ~/.claude-emacs)")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-wifi: resolve the state root: %v\n", err)
		os.Exit(1)
	}
	if err := run(options{socket: *socketPath, holder: *holderPath, listenFD: *listenFD, layout: layout, metricsRoot: *metricsRoot}); err != nil {
		os.Exit(1)
	}
}

// options are the flags, resolved.
type options struct {
	socket      string
	holder      string
	listenFD    int
	layout      stateroot.Layout
	metricsRoot string
}

// runLog is the service's run log, beside the thaw guard's.
func runLog(layout stateroot.Layout) string {
	return filepath.Join(layout.LogsDir(), "persistent-wifi.run.log")
}

// run opens the log, builds the controller and serves until a termination
// signal. Every failure after the log opens is recorded before it returns.
func run(o options) (err error) {
	surfaces, _, err := dlog.OpenSurfaces(runLog(o.layout))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-wifi: open the log: %v\n", err)
		return err
	}
	defer func() { _ = surfaces.Close() }()
	log := surfaces.Global()
	const op = "daemon.persistentwifi.service"
	defer func() {
		if err != nil {
			log.Error(op, "the persistent-wifi service is exiting on a failure", dlog.Context{"cause": err.Error()})
		} else {
			log.Info(op, "the persistent-wifi service is exiting cleanly", nil)
		}
	}()
	service.AnnounceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	selfExe, err := os.Executable()
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: resolve the service's own path: %w", err)
	}
	cfg, err := persistentwifi.ConfigFromEnv(os.Getenv)
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: resolve the persistent-wifi config: %w", err)
	}
	runner, err := scriptrunner.New(log)
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: build the tool runner: %w", err)
	}
	telemetry := wifimetrics.New()
	surface, err := metrics.OpenService(metrics.ProgramPersistentWifi, o.metricsRoot, metricsRecord(log), telemetry.Collectors()...)
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, metricsRecord(log))

	peers := wifirpc.NewPeers()
	freezer, err := buildFreezer(cfg, runner, o.layout.Dir(), selfExe, peers.PIDs, telemetry, log)
	if err != nil {
		return err
	}
	// THE NETWORK'S OWN EVENTS are heard here: the service is the one
	// process whose Wi-Fi link matters to it. A fake host (the harness's)
	// hears none, so a suite never reacts to the real network.
	openNetworkEvents := netwatch.OpenSystem
	if cfg.FakeLid != "" {
		openNetworkEvents = netwatch.Silent
	}
	network, err := netwatch.New(openNetworkEvents, log)
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: build the network watcher: %w", err)
	}
	controller, err := persistentwifi.New(persistentwifi.Deps{
		Config:         cfg,
		Runner:         runner,
		Clock:          clock.System{},
		NetworkChanged: network.Changed,
		PowerChanges:   cfg.PowerChanges(),
		Log:            log,
		Lid:            cfg.Lid(),
		PowerSource:    cfg.PowerSource(),
		LegacyLidDims:  sqliteLidDims{path: o.layout.DB()},
		Freezer:        freezer,
		Telemetry:      telemetry,
		EnergyRecord:   energyRecord(o.layout.Dir()),
		StoredMode:     storedMode(o.layout.Dir()),
	})
	if err != nil {
		return fmt.Errorf("agent-repl-wifi: build the persistent-wifi controller: %w", err)
	}
	ln, err := service.Listen(servicemain.Listener{Socket: o.socket, Holder: o.holder, FD: o.listenFD}, log)
	if err != nil {
		return err
	}
	srv := wifirpc.NewServer(controller, log, peers)

	ctx, stop := context.WithCancel(context.Background())
	defer stop()
	// THE STANDING IS READ BEFORE ANYTHING IS SERVED, so the first message
	// any watch sends is a standing somebody read.
	controller.Refresh(ctx)

	var loops sync.WaitGroup
	loopErrs := make(chan error, 4)
	for name, run := range map[string]func(context.Context) error{
		"persistent_wifi":              controller.Run,
		"persistent_wifi_lid":          controller.WatchLid,
		"persistent_wifi_power_source": controller.WatchPowerSource,
		"network_watch":                network.Run,
	} {
		loops.Add(1)
		// inflight: joined: waitFor ends the service's stop on the group.
		go func() {
			defer loops.Done()
			if err := run(ctx); err != nil {
				log.Error(op, "a persistent-wifi loop ended on a failure", dlog.Context{"loop": name, "cause": err.Error()})
				loopErrs <- fmt.Errorf("agent-repl-wifi: loop %s: %w", name, err)
			}
		}()
	}
	return service.Serve(servicemain.Run{Server: srv, Listener: ln, Signals: sigc, LoopErrs: loopErrs, Stop: stop, Loops: &loops,
		ShutdownGrace: shutdownGrace, LoopsGrace: stopGrace}, log)
}

// metricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it.
func metricsRecord(log dlog.Logger) metrics.Record {
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, "daemon.persistentwifi.service.metrics", message, dlog.Context(values))
	}
}

// service names this command to the auxiliary services' shared steps.
var service = servicemain.Service{Program: "agent-repl-wifi", Op: "daemon.persistentwifi.service", HolderSocket: holderSocketName, Build: buildreport.ServicePersistentWifi, ProbeTimeout: probeTimeout}
