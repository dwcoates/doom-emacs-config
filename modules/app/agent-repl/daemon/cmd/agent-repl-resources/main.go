// Command agent-repl-resources is the Resource Manager service: a singleton
// the platform's service manager keeps running, like the persistent-wifi
// service. It owns agent-repl's resource measures and sweeps
// (docs/protobuf-design/resource-manager.md): the process collector and its
// restart windows (internal/procmetrics), the web-content sampler
// (internal/webfootprint), the daily storage sweep (internal/storagesweep)
// and the daily landed-worktree reaper (internal/worktreereap). It serves
// resourcemanager.v1.ResourceManager to the agent-repl daemon over a unix
// socket a socket holder owns, so the daemon's connects queue until the
// service accepts, and it serves its process and host series on its own
// metrics listener.
//
// IT IS ISOLATED FROM THE DAEMON (services/AGENTS.md, "An auxiliary service is
// isolated from the daemon"): it reads the daemon's workspace and repository
// records through a read-only connection of its own (internal/wsrecord),
// finds which workspace a process belongs to from the process's own argv, and
// asks the daemon only its pid and its standing Emacs, through the host verb
// its own package declares.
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
//	                ~/.claude-emacs): the daemon's database, its shim sockets,
//	                the logs and the run log live under it
//	--metrics-root  the always-on metrics surface's root (empty = off)
package main

import (
	"context"
	"flag"
	"fmt"
	"net/http"
	"os"
	"os/signal"
	"path/filepath"
	"syscall"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/hostpower"
	"agentrepl/logging/metrics"

	"github.com/prometheus/client_golang/prometheus"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/durationknob"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/ids"
	"agent-repld/internal/powerlabels"
	"agent-repld/internal/procmetrics"
	"agent-repld/internal/resourcesrpc"
	"agent-repld/internal/servicemain"
	"agent-repld/internal/sessionlock"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/webfootprint"
	"agent-repld/internal/wsrecord"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "resources"

// op is the service's own operation, and opBuild its build's.
const (
	op      = "daemon.resources.service"
	opBuild = "daemon.resources.service.build"
)

// gitRunWorst is the longest one git call of the reaper took under a merge
// gate's load: 119ms over 29 calls (median 9ms, p90 36ms) in an integration
// run of TestTheReaperRemovesALandedIdleWorktreeAndKeepsTheRest on
// 2026-11-30, the run where the shared 100ms loops bound fired.
const gitRunWorst = 119 * time.Millisecond

// loopsGrace bounds the service's loops ending at its stop. The reaper's
// sweep ends at its next step once its context is cancelled, but a git call
// in flight ends only once it is killed and reaped, which under load takes as
// long as a git call does: so the bound is about 2.5 times the worst git call
// measured (gitRunWorst), not the persistent-wifi service's 100ms, whose
// loops run no child process. Every stop records its own `loops_us`, so the
// bound is re-sized from real stops.
const loopsGrace = 300 * time.Millisecond

// resourcesService names this command to the auxiliary services' shared steps
// (internal/servicemain).
var resourcesService = servicemain.Service{Program: "agent-repl-resources", Op: "daemon.resources.service", HolderSocket: holderSocketName, Build: buildreport.ServiceResources, ProbeTimeout: servicemain.ProbeTimeout}

func main() {
	home, err := os.UserHomeDir()
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-resources: resolve the home directory: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", filepath.Join(home, ".cache", "agent-repl", "sock", "resources.sock"), "UDS path to serve resourcemanager.v1.ResourceManager on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $AGENT_REPL_STATE_DIR, else ~/.claude-emacs)")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-resources: resolve the state root: %v\n", err)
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

// runLog is the service's run log, in the logs directory whose daemon-written
// logs the storage sweep ages.
func runLog(layout stateroot.Layout) string {
	return filepath.Join(layout.LogsDir(), "resources.run.log")
}

// run opens the log, builds the collectors and the sweeps, and serves until a
// termination signal. Every failure after the log opens is recorded before it
// returns.
func run(o options) (err error) {
	surfaces, _, err := dlog.OpenSurfaces(runLog(o.layout))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-resources: open the log: %v\n", err)
		return err
	}
	defer func() { _ = surfaces.Close() }()
	log := surfaces.Global()
	defer func() {
		if err != nil {
			log.Error(op, "the Resource Manager is exiting on a failure", dlog.Context{"cause": err.Error()})
		} else {
			log.Info(op, "the Resource Manager is exiting cleanly", nil)
		}
	}()
	resourcesService.AnnounceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	built, err := build(o, surfaces, log)
	if err != nil {
		return err
	}
	surface, err := metrics.OpenService(metrics.ProgramResources, o.metricsRoot, resourcesService.MetricsRecord(log), built.collectors...)
	if err != nil {
		return fmt.Errorf("agent-repl-resources: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, resourcesService.MetricsRecord(log))
	ln, err := resourcesService.Listen(servicemain.Listener{Socket: o.socket, Holder: o.holder, FD: o.listenFD}, log)
	if err != nil {
		return err
	}

	log.Info(op, "the Resource Manager is serving", dlog.Context{"state_dir": o.layout.Dir()})
	return resourcesService.Serve(servicemain.Run{Server: built.server, Listener: ln, Signals: sigc, Loops: built.loops,
		ShutdownGrace: servicemain.ShutdownGrace, LoopsGrace: loopsGrace}, log)
}

// built is everything the service runs.
type built struct {
	server     *resourcesrpc.Server
	collectors []prometheus.Collector
	loops      []servicemain.Loop
}

// build builds the collectors, the sweeps and the server over the state root.
// A failure is recorded before it is answered.
func build(o options, surfaces dlog.Surfaces, log dlog.Logger) (built, error) {
	runDir, err := sessionlock.ResolveRunDir()
	if err != nil {
		log.Error(opBuild, "the kernel-lock directory could not be resolved", dlog.Context{"cause": err.Error()})
		return built{}, err
	}
	peer := &resourcesrpc.HostPeer{AddrPath: o.layout.DaemonAddr(), Call: resourcesrpc.DialHost(&http.Client{}), Log: log}
	host := &hostpower.Host{}
	collector, err := procmetrics.New(procmetrics.Deps{
		Reader: procmetrics.Kernel{}, Self: os.Getpid(), Peer: peer, SockDir: o.layout.SockDir(), HolderDir: o.layout.VendorHolderDir(), DiskPath: o.layout.Dir(),
		OnBattery: func() (bool, error) { return hostpower.OnBattery(host) }, Log: log,
	})
	if err != nil {
		return built{}, fmt.Errorf("agent-repl-resources: build the process collector: %w", err)
	}
	// EVERY RESTART WINDOW'S SERIES CARRIES THE HOST'S POWER (power_source and
	// power_mode), as every deployment series of the daemon's does.
	windows := procmetrics.NewWindows(collector, clock.System{}, powerlabels.NewHost(host, log))
	// EVERY WEB CONTENT PROCESS'S FOOTPRINT, once a minute, each named by
	// the workspace page it holds: a process's size is what its main-thread
	// stalls follow.
	footprints, err := webfootprint.New(webfootprint.Deps{Reader: procmetrics.Kernel{}, Clock: clock.System{}, Log: log, Peer: peer})
	if err != nil {
		return built{}, fmt.Errorf("agent-repl-resources: build the web footprint sampler: %w", err)
	}
	git, err := gitclient.New(surfaces)
	if err != nil {
		return built{}, fmt.Errorf("agent-repl-resources: build the git leaf: %w", err)
	}
	records := wsrecord.Reader{Path: o.layout.DB()}
	reaper, err := buildWorktreeReaper(git, records, liveSessions(procmetrics.Kernel{}, o.layout.SockDir()), runDir, log)
	if err != nil {
		return built{}, err
	}
	storage, err := buildStorageSweep(records, surfaces, o.layout, runDir, os.Getenv, log)
	if err != nil {
		return built{}, err
	}
	server := resourcesrpc.NewServer(resourcesrpc.Deps{
		Storage: storage, Worktrees: reaper, Processes: collector, Footprint: footprints, Windows: windows, Log: log,
	})
	return built{
		server:     server,
		collectors: append([]prometheus.Collector{collector}, windows.Collectors()...),
		loops: []servicemain.Loop{
			// THE MEMORY POPUPS' SAMPLE: at once, then every minute, so the
			// figures are measured from just after startup whether or not the
			// metrics store has scraped this service yet.
			{Name: "process_sample", Run: func(ctx context.Context) error { return collector.Run(ctx, clock.System{}) }},
			{Name: "restart_windows", Run: windows.Run},
			{Name: "web_footprint", Run: func(ctx context.Context) error { footprints.Run(ctx); return nil }},
			{Name: "worktree_reaper", Run: reaper.Run},
			{Name: "storage_sweep", Run: storage.Run},
		},
	}, nil
}

// liveSessions is the reaper's live sessions: the workspace of every shim
// running on the host, read from the process table (procmetrics.LiveShims).
func liveSessions(reader procmetrics.Reader, sockDir string) func() ([]ids.WorkspaceID, error) {
	return func() ([]ids.WorkspaceID, error) {
		shims, err := procmetrics.LiveShims(reader, sockDir)
		if err != nil {
			return nil, err
		}
		live := make([]ids.WorkspaceID, 0, len(shims))
		for _, ws := range shims {
			live = append(live, ids.WorkspaceID(ws))
		}
		return live, nil
	}
}

// resolveKnob is one of this command's positive-duration knobs, read through
// the one shared parse (internal/durationknob) and naming this command in its
// refusal.
func resolveKnob(name, value string, fallback time.Duration) (time.Duration, error) {
	d, err := durationknob.Resolve(name, value, fallback)
	if err != nil {
		return 0, fmt.Errorf("agent-repl-resources: %w", err)
	}
	return d, nil
}
