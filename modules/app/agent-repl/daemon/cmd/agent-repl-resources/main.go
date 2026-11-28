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
	"errors"
	"flag"
	"fmt"
	"net"
	"net/http"
	"os"
	"os/signal"
	"path/filepath"
	"sync"
	"syscall"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/hostpower"
	"agentrepl/logging/logsite"
	"agentrepl/logging/metrics"
	"agentrepl/logging/singletonsocket"
	"agentrepl/logging/sockethold"

	"github.com/prometheus/client_golang/prometheus"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/durationknob"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/powerlabels"
	"agent-repld/internal/procmetrics"
	"agent-repld/internal/resourcesrpc"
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

// THE BOUNDS BELOW ARE THE PERSISTENT-WIFI SERVICE'S, for the same steps
// (cmd/agent-repl-wifi, main.go): a drain of the requests in flight and a stop
// of the loops, each measured there at under 0.4ms idle and sized at 100ms for
// the gate's load. Every stop records its own times (`drain_us`, `loops_us`
// on the service's "stop steps ended" record), so they are re-sized from this
// service's real stops.

// shutdownGrace bounds the orderly drain of in-flight requests. A sweep in
// flight is cut by its context, and the daemon's caller answers its cut.
const shutdownGrace = 100 * time.Millisecond

// probeTimeout bounds the dial that decides whether an existing socket has a
// live service behind it, when the service binds its own socket.
const probeTimeout = 100 * time.Millisecond

// stopGrace bounds the loops ending once the service is told to stop. A sweep
// in flight ends at its next worktree or entry, each one bounded by its own
// git or filesystem call.
const stopGrace = 100 * time.Millisecond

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

// loop is one of the service's background loops.
type loop struct {
	name string
	run  func(context.Context) error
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
	announceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	built, err := build(o, surfaces, log)
	if err != nil {
		return err
	}
	surface, err := metrics.OpenService(metrics.ProgramResources, o.metricsRoot, metricsRecord(log), built.collectors...)
	if err != nil {
		return fmt.Errorf("agent-repl-resources: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, metricsRecord(log))
	ln, err := listen(o, log)
	if err != nil {
		return err
	}

	ctx, stop := context.WithCancel(context.Background())
	defer stop()
	var loops sync.WaitGroup
	loopErrs := make(chan error, len(built.loops))
	for _, l := range built.loops {
		loops.Add(1)
		// inflight: joined: waitFor ends the service's stop on the group.
		go func() {
			defer loops.Done()
			if err := l.run(ctx); err != nil && !errors.Is(err, context.Canceled) {
				log.Error(op, "a Resource Manager loop ended on a failure", dlog.Context{"loop": l.name, "cause": err.Error()})
				loopErrs <- fmt.Errorf("agent-repl-resources: loop %s: %w", l.name, err)
			}
		}()
	}
	serveErr := make(chan error, 1)
	inflight.Standing(func() { serveErr <- built.server.Serve(ln) })
	log.Info(op, "the Resource Manager is serving", dlog.Context{"state_dir": o.layout.Dir()})

	var result error
	select {
	case sig := <-sigc:
		log.Info(op, "received a termination signal", dlog.Context{"signal": sig.String()})
	case result = <-loopErrs:
	case err := <-serveErr:
		if err != nil && !errors.Is(err, http.ErrServerClosed) {
			log.Error(op, "serving ended on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	}
	stop()
	// EACH STOP STEP IS TIMED AND RECORDED, so its bound is re-sized from real
	// stops (the measurements at shutdownGrace and stopGrace).
	drain, cancel := context.WithTimeout(context.Background(), shutdownGrace)
	defer cancel()
	began := time.Now()
	if err := built.server.Shutdown(drain); err != nil {
		log.Error(op, "draining in-flight requests failed", dlog.Context{"cause": err.Error(), "bound": shutdownGrace.String()})
		result = errors.Join(result, err)
	}
	drained := time.Since(began)
	began = time.Now()
	if !waitFor(&loops, stopGrace) {
		log.Error(op, "the Resource Manager's loops did not end within their bound", dlog.Context{"bound": stopGrace.String()})
		result = errors.Join(result, errors.New("agent-repl-resources: the loops did not end in time"))
	}
	log.Info(op, "the service's stop steps ended", dlog.Context{"drain_us": drained.Microseconds(), "loops_us": time.Since(began).Microseconds()})
	return result
}

// built is everything the service runs.
type built struct {
	server     *resourcesrpc.Server
	collectors []prometheus.Collector
	loops      []loop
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
		Reader: procmetrics.Kernel{}, Self: os.Getpid(), Peer: peer, SockDir: o.layout.SockDir(), DiskPath: o.layout.Dir(),
		OnBattery: func() (bool, error) { return hostpower.OnBattery(host) }, Log: log,
	})
	if err != nil {
		return built{}, fmt.Errorf("agent-repl-resources: build the process collector: %w", err)
	}
	// EVERY RESTART WINDOW'S SERIES CARRIES THE HOST'S POWER (power_source and
	// power_mode), as every deployment series of the daemon's does.
	windows := procmetrics.NewWindows(collector, clock.System{}, powerlabels.NewHost(host, log))
	// THE WEB CONTENT PROCESS'S FOOTPRINT, once a minute: every workspace
	// page lives in it, and its size is what its main-thread stalls follow.
	footprints, err := webfootprint.New(webfootprint.Deps{Reader: procmetrics.Kernel{}, Clock: clock.System{}, Log: log})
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
		loops: []loop{
			// THE MEMORY POPUPS' SAMPLE: at once, then every minute, so the
			// figures are measured from just after startup whether or not the
			// metrics store has scraped this service yet.
			{name: "process_sample", run: func(ctx context.Context) error { return collector.Run(ctx, clock.System{}) }},
			{name: "restart_windows", run: windows.Run},
			{name: "web_footprint", run: func(ctx context.Context) error { footprints.Run(ctx); return nil }},
			{name: "worktree_reaper", run: reaper.Run},
			{name: "storage_sweep", run: storage.Run},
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

// firstNonEmpty answers the first override that was actually set.
func firstNonEmpty(values ...string) string {
	for _, v := range values {
		if v != "" {
			return v
		}
	}
	return ""
}

// waitFor answers whether wg finished within bound.
func waitFor(wg *sync.WaitGroup, bound time.Duration) bool {
	done := make(chan struct{})
	inflight.Standing(func() { wg.Wait(); close(done) })
	select {
	case <-done:
		return true
	case <-time.After(bound):
		return false
	}
}

// listen answers the listener the service serves on: the inherited socket
// (a harness's), else the one its socket holder hands it, else SOCKET bound
// as the host's one service. A failure is recorded before it is answered.
func listen(o options, log dlog.Logger) (net.Listener, error) {
	const op = "daemon.resources.service.listen"
	switch {
	case o.listenFD >= 0:
		file := os.NewFile(uintptr(o.listenFD), "resources-listener")
		defer func() { _ = file.Close() }()
		ln, err := net.FileListener(file)
		if err != nil {
			log.Error(op, "the inherited listener could not be opened", dlog.Context{"fd": o.listenFD, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-resources: --listen-fd %d: %w", o.listenFD, err)
		}
		log.Info(op, "serving on the inherited listener", dlog.Context{"fd": o.listenFD})
		return ln, nil
	case o.holder != "":
		ln, took, err := sockethold.TakeTimed(sockethold.Take, o.holder, holderSocketName)
		if err != nil {
			log.Error(op, "the service could not take its listener from the socket holder within {bound} after {elapsed}", dlog.Context{
				"holder": o.holder, "name": holderSocketName, "bound": sockethold.TakeBound.String(), "measured": sockethold.TakeMeasured.String(), "elapsed": took.String(), "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-resources: take the %q listener from the holder %s: %w", holderSocketName, o.holder, err)
		}
		log.Info(op, "took its listener from the socket holder in {elapsed}", dlog.Context{"holder": o.holder, "name": holderSocketName, "elapsed": took.String()})
		return ln, nil
	default:
		ln, _, err := singletonsocket.Listen(o.socket, probeTimeout)
		if err != nil {
			log.Error(op, "binding the service socket failed", dlog.Context{"socket": o.socket, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-resources: bind %s: %w", o.socket, err)
		}
		log.Info(op, "serving on its own socket", dlog.Context{"socket": o.socket})
		return ln, nil
	}
}

// announceBuild writes the service's own build report, so the daemon's deploy
// can tell whether it runs the fresh build. A failure is recorded and serving
// goes on: a missing report only makes the deploy restart the service.
func announceBuild(log dlog.Logger, getenv func(string) string) {
	const op = "daemon.resources.service.buildreport"
	report, err := buildreport.Self()
	if err != nil {
		log.Error(op, "the service could not determine its own build", dlog.Context{"cause": err.Error()})
		return
	}
	dir, err := buildreport.ResolveDir(getenv)
	if err != nil {
		log.Error(op, "the service could not resolve its build report directory", dlog.Context{"cause": err.Error()})
		return
	}
	if err := buildreport.Write(dir, buildreport.ServiceResources, report); err != nil {
		log.Error(op, "the service failed to write its build report", dlog.Context{"cause": err.Error(), "dir": dir})
		return
	}
	log.Info(op, "the service reported its build", dlog.Context{"build": report.Build, "path": buildreport.Path(dir, buildreport.ServiceResources)})
}

// metricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it.
func metricsRecord(log dlog.Logger) metrics.Record {
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, "daemon.resources.service.metrics", message, dlog.Context(values))
	}
}
