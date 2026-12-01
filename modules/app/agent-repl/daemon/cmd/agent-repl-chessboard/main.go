// Command agent-repl-chessboard is the chess board service: a singleton the
// platform's service manager keeps running, like the persistent-wifi service.
// It builds and runs the CEE CLI webapp for the feed's chess boards, keeps
// each board's state, and serves chessboard.v1.ChessBoard to the agent-repl
// daemon over a unix socket a socket holder owns, so the daemon's connects
// queue until the service accepts.
//
// Its closure imports no core proto package (services/AGENTS.md, "An
// auxiliary service is isolated from the daemon"): the daemon translates the
// service's chessboard.v1 messages into the feed's.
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
//	                ~/.claude-emacs): the run log lives under it
//	--metrics-root  the always-on metrics surface's root (empty = off)
package main

import (
	"context"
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
	"agentrepl/logging/logsite"
	"agentrepl/logging/metrics"

	"agent-repld/internal/chessboard"
	"agent-repld/internal/chessboardmetrics"
	"agent-repld/internal/dlog"
	"agent-repld/internal/scriptrunner"
	"agent-repld/internal/servicemain"
	"agent-repld/internal/stateroot"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "chessboard"

// shutdownGrace bounds the orderly drain of in-flight requests: a change
// watch is one and ends with the drain, and the daemon opens it again. The
// bound is persistent-wifi's on the same server (cmd/agent-repl-wifi), whose
// drains took at worst 0.33ms over 50 drains idle on 2026-11-26 and which
// holds 100ms against a gate's host load. UNMEASURED for this service: every
// stop records its drain time (`drain_us` on the "stop steps ended" record),
// and the bound is to be re-sized from those records.
const shutdownGrace = 100 * time.Millisecond

// loopsGrace bounds the boards' resolutions ending once the service is told
// to stop. UNMEASURED: 100ms like the persistent-wifi service's loops, and the
// stop records its time (`loops_us` on the "stop steps ended" record) so the
// bound is re-sized from real stops.
const loopsGrace = 100 * time.Millisecond

// probeTimeout bounds the dial that decides whether an existing socket has a
// live service behind it, when the service binds its own socket (the same
// bound and measurement as cmd/agent-repl-wifi's).
const probeTimeout = 100 * time.Millisecond

func main() {
	home, err := os.UserHomeDir()
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-chessboard: resolve the home directory: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", filepath.Join(home, ".cache", "agent-repl", "sock", "chessboard.sock"), "UDS path to serve chessboard.v1.ChessBoard on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $AGENT_REPL_STATE_DIR, else ~/.claude-emacs)")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-chessboard: resolve the state root: %v\n", err)
		os.Exit(1)
	}
	if err := run(options{socket: *socketPath, holder: *holderPath, listenFD: *listenFD, layout: layout, metricsRoot: *metricsRoot, home: home}); err != nil {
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
	home        string
}

// runLog is the service's run log.
func runLog(layout stateroot.Layout) string {
	return filepath.Join(layout.LogsDir(), "chessboard.run.log")
}

// run opens the log, builds the boards and serves until a termination
// signal. Every failure after the log opens is recorded before it returns.
func run(o options) (err error) {
	surfaces, _, err := dlog.OpenSurfaces(runLog(o.layout))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-chessboard: open the log: %v\n", err)
		return err
	}
	defer func() { _ = surfaces.Close() }()
	log := surfaces.Global()
	const op = "daemon.chessboard.service"
	defer func() {
		if err != nil {
			log.Error(op, "the chess board service is exiting on a failure", dlog.Context{"cause": err.Error()})
		} else {
			log.Info(op, "the chess board service is exiting cleanly", nil)
		}
	}()
	announceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	runner, err := scriptrunner.New(log)
	if err != nil {
		return fmt.Errorf("agent-repl-chessboard: build the command runner: %w", err)
	}
	telemetry := chessboardmetrics.New()
	surface, err := metrics.OpenService(metrics.ProgramChessboard, o.metricsRoot, metricsRecord(log), telemetry.Collectors()...)
	if err != nil {
		return fmt.Errorf("agent-repl-chessboard: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, metricsRecord(log))

	life, stop := context.WithCancel(context.Background())
	defer stop()
	boards, err := chessboard.New(chessboard.Deps{
		Log:       log,
		Run:       runner,
		Getenv:    os.Getenv,
		PluginDir: filepath.Join(o.home, ".gns", "plugins", "cee"),
		HTTP:      &http.Client{},
		Life:      life,
		Telemetry: telemetry,
	})
	if err != nil {
		return fmt.Errorf("agent-repl-chessboard: build the boards: %w", err)
	}
	// THE SERVICE'S BOOT RECOVERY is read before anything is served, so a
	// bundle URL a feed row drew before the restart resolves at once.
	boards.RecoverBuilt()

	ln, err := listen(o, log)
	if err != nil {
		return err
	}
	srv := chessboard.NewServer(boards, log)
	// THE BOARDS' RESOLUTIONS are the service's one loop: they end with the
	// service's context, and the stop awaits them.
	var loops sync.WaitGroup
	loops.Add(1)
	// inflight: joined: Serve's stop awaits the group.
	go func() {
		defer loops.Done()
		<-life.Done()
		boards.Wait()
	}()
	return service.Serve(servicemain.Run{Server: srv, Listener: ln, Signals: sigc, Stop: stop, Loops: &loops,
		ShutdownGrace: shutdownGrace, LoopsGrace: loopsGrace}, log)
}

// listen answers the listener the service serves on (servicemain.Service.Listen).
func listen(o options, log dlog.Logger) (net.Listener, error) {
	return service.Listen(servicemain.Listener{Socket: o.socket, Holder: o.holder, FD: o.listenFD}, log)
}

// announceBuild writes the service's own build report (servicemain.Service.AnnounceBuild).
func announceBuild(log dlog.Logger, getenv func(string) string) {
	service.AnnounceBuild(log, getenv)
}

// metricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it.
func metricsRecord(log dlog.Logger) metrics.Record {
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, "daemon.chessboard.service.metrics", message, dlog.Context(values))
	}
}

// service names this command to the auxiliary services' shared steps.
var service = servicemain.Service{Program: "agent-repl-chessboard", Op: "daemon.chessboard.service", HolderSocket: holderSocketName, Build: buildreport.ServiceChessboard, ProbeTimeout: probeTimeout}
