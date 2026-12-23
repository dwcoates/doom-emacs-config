// Command zettel-wifi is the persistent-wifi service: a singleton the
// platform's service manager keeps running, like the store and the test
// service. It owns the machine's lid-closed operation (the lid and power
// source watchers, the power settings, the display sleep, the application
// freeze and the Wi-Fi failover) and serves persistentwifi.v1.PersistentWifi
// to the Zettel daemon over a unix socket a socket holder owns, so the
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
//	--state-dir     the state root (default ZETTEL_STATE_DIR, else
//	                state under Zettel's home): the run log and the frozen set live under it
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
	"syscall"

	"zettel/logging/buildreport"
	"zettel/logging/metrics"

	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/netwatch"
	"zettel/daemon/internal/persistentwifi"
	"zettel/daemon/internal/scriptrunner"
	"zettel/daemon/internal/servicemain"
	"zettel/daemon/internal/stateroot"
	"zettel/daemon/internal/wifimetrics"
	"zettel/daemon/internal/wifirpc"
	"zettel/logging/zettelhome"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "persistent-wifi"

func main() {
	if len(os.Args) > 1 && os.Args[1] == thawGuardVerb {
		os.Exit(runThawGuard(os.Args[2:], os.Stderr))
	}
	if len(os.Args) > 1 && (os.Args[1] == freezeConfigVerb || os.Args[1] == freezeSurveyVerb || os.Args[1] == hotspotDataVerb) {
		os.Exit(freezeInstallMain(os.Args[1], os.Args[2:]))
	}
	zettel, err := zettelhome.Resolve()
	if err != nil {
		fmt.Fprintf(os.Stderr, "zettel-wifi: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", zettel.Socket(wifirpc.SocketFile), "UDS path to serve persistentwifi.v1.PersistentWifi on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $ZETTEL_STATE_DIR, else state under Zettel's home)")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("ZETTEL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "zettel-wifi: resolve the state root: %v\n", err)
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
		fmt.Fprintf(os.Stderr, "zettel-wifi: open the log: %v\n", err)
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
		return fmt.Errorf("zettel-wifi: resolve the service's own path: %w", err)
	}
	cfg, err := persistentwifi.ConfigFromEnv(os.Getenv)
	if err != nil {
		return fmt.Errorf("zettel-wifi: resolve the persistent-wifi config: %w", err)
	}
	if cfg.FakeLid == "" {
		userHome, err := os.UserHomeDir()
		if err != nil {
			return fmt.Errorf("zettel-wifi: resolve the home directory the one-keeper lock is on: %w", err)
		}
		release, err := holdMachine(userHome, sigc, log)
		if err != nil || release == nil {
			return err
		}
		defer release()
	}
	runner, err := scriptrunner.New(log)
	if err != nil {
		return fmt.Errorf("zettel-wifi: build the tool runner: %w", err)
	}
	telemetry := wifimetrics.New()
	surface, err := metrics.OpenService(metrics.ProgramPersistentWifi, o.metricsRoot, service.MetricsRecord(log), telemetry.Collectors()...)
	if err != nil {
		return fmt.Errorf("zettel-wifi: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, service.MetricsRecord(log))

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
		return fmt.Errorf("zettel-wifi: build the network watcher: %w", err)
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
		WarpPause:      warpPause(o.layout.Dir()),
	})
	if err != nil {
		return fmt.Errorf("zettel-wifi: build the persistent-wifi controller: %w", err)
	}
	// NO WARP PAUSE OUTLIVES THE SERVICE'S OWN STOP: every return from here
	// on, serving's end included, connects a WARP this service paused. A
	// death that runs no deferred call is the thaw guard's (GuardResumeWarp).
	// Each warp-cli call carries its own bound.
	defer controller.ResumeWarp(context.Background())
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

	return service.Serve(servicemain.Run{Server: srv, Listener: ln, Signals: sigc, Context: ctx, Loops: []servicemain.Loop{
		{Name: "persistent_wifi", Run: controller.Run},
		{Name: "persistent_wifi_lid", Run: controller.WatchLid},
		{Name: "persistent_wifi_power_source", Run: controller.WatchPowerSource},
		{Name: "network_watch", Run: network.Run},
	}, ShutdownGrace: servicemain.ShutdownGrace, LoopsGrace: servicemain.StopGrace}, log)
}

// holdMachine makes this service the machine's one keeper
// (persistentwifi.HoldMachine, whose lock is on userHome) before it reads or
// sets anything. A nil release with no error says a termination signal ended
// the wait, or came as it ended: the service then stops without serving. A
// fake host is no machine, so a harness's service holds nothing.
func holdMachine(userHome string, sigc <-chan os.Signal, log dlog.Logger) (release func(), err error) {
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	waited, watched := make(chan struct{}), make(chan struct{})
	go func() {
		defer close(watched)
		select {
		case <-sigc:
			cancel()
		case <-waited:
		}
	}()
	release, err = persistentwifi.HoldMachine(ctx, userHome, log)
	close(waited)
	<-watched
	if release != nil && ctx.Err() != nil {
		release()
		return nil, nil
	}
	return release, err
}

// service names this command to the auxiliary services' shared steps.
var service = servicemain.Service{Program: "zettel-wifi", Op: "daemon.persistentwifi.service", HolderSocket: holderSocketName, Build: buildreport.ServicePersistentWifi, ProbeTimeout: servicemain.ProbeTimeout}
