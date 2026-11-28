// Command agent-repl-login is the Login service: a singleton the platform's
// service manager keeps running, like the persistent-wifi service. It owns
// the vendor's login terminal per account root (the pty, its scrollback and
// its viewers) and serves login.v1.Login to the agent-repl daemon over a unix
// socket a socket holder owns, so the daemon's connects queue until the
// service accepts. The daemon passes OpenLogin, SendLoginInput, CloseLogin and
// WatchLoginTerminal through to it.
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
//	--vendor-bin    the vendor binary the login pty runs (empty: the
//	                AGENT_REPL_CLAUDE_BIN knob, then `claude`)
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
	"syscall"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/logsite"
	"agentrepl/logging/metrics"
	"agentrepl/logging/singletonsocket"
	"agentrepl/logging/sockethold"

	"agent-repld/internal/dlog"
	"agent-repld/internal/envc"
	"agent-repld/internal/inflight"
	"agent-repld/internal/loginpty"
	"agent-repld/internal/loginrpc"
	"agent-repld/internal/stateroot"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "login"

// shutdownGrace bounds the orderly drain of in-flight requests: a terminal
// watch is one and ends with the drain, and the daemon opens it again. It is
// the persistent-wifi service's own bound for the same drain (100ms, five
// times a 20ms stop; its idle worst was 0.33ms over 50 drains on 2026-11-26),
// since both serve over the same unix-socket transport.
const shutdownGrace = 100 * time.Millisecond

// probeTimeout bounds the dial that decides whether an existing socket has a
// live service behind it, when the service binds its own socket (the
// persistent-wifi service's bound: idle worst 24us over 300 dials on
// 2026-11-26).
const probeTimeout = 100 * time.Millisecond

func main() {
	home, err := os.UserHomeDir()
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-login: resolve the home directory: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", filepath.Join(home, ".cache", "agent-repl", "sock", "login.sock"), "UDS path to serve login.v1.Login on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $AGENT_REPL_STATE_DIR, else ~/.claude-emacs)")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	vendorBin := flag.String("vendor-bin", "", "the vendor binary the login pty runs (default $AGENT_REPL_CLAUDE_BIN, else claude)")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-login: resolve the state root: %v\n", err)
		os.Exit(1)
	}
	if err := run(options{socket: *socketPath, holder: *holderPath, listenFD: *listenFD, layout: layout, metricsRoot: *metricsRoot, vendorBin: *vendorBin}); err != nil {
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
	vendorBin   string
}

// runLog is the service's run log.
func runLog(layout stateroot.Layout) string {
	return filepath.Join(layout.LogsDir(), "login.run.log")
}

// run opens the log, builds the manager and serves until a termination
// signal. Every failure after the log opens is recorded before it returns.
func run(o options) (err error) {
	surfaces, _, err := dlog.OpenSurfaces(runLog(o.layout))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-login: open the log: %v\n", err)
		return err
	}
	defer func() { _ = surfaces.Close() }()
	log := surfaces.Global()
	const op = "login.service"
	defer func() {
		if err != nil {
			log.Error(op, "the login service is exiting on a failure", dlog.Context{"cause": err.Error()})
		} else {
			log.Info(op, "the login service is exiting cleanly", nil)
		}
	}()
	announceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	flows := loginrpc.NewFlows()
	surface, err := metrics.OpenService(metrics.ProgramLogin, o.metricsRoot, metricsRecord(log), flows.Collectors()...)
	if err != nil {
		return fmt.Errorf("agent-repl-login: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, metricsRecord(log))

	// THE SERVICE STARTS WITH NO LOGIN FLOW. A flow is a pty child of the
	// process that spawned it, so a service that died took every flow with it;
	// there is nothing to recover, and the daemon's flow watch tells it of
	// every flow that ended in between from the empty standing the next
	// connection begins with.
	manager, err := loginpty.New(envc.NewVendorGuard(envc.Load()), o.vendorBin, log, flows)
	if err != nil {
		return fmt.Errorf("agent-repl-login: build the login manager: %w", err)
	}
	ln, err := listen(o, log)
	if err != nil {
		return err
	}
	srv := loginrpc.NewServer(manager, flows, log)
	serveErr := make(chan error, 1)
	inflight.Standing(func() { serveErr <- srv.Serve(ln) })

	var result error
	select {
	case sig := <-sigc:
		log.Info(op, "the login service received a termination signal", dlog.Context{"signal": sig.String()})
	case err := <-serveErr:
		if err != nil && !errors.Is(err, http.ErrServerClosed) {
			log.Error(op, "the login service stopped serving on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	}
	drain, cancel := context.WithTimeout(context.Background(), shutdownGrace)
	defer cancel()
	if err := srv.Shutdown(drain); err != nil {
		log.Error(op, "the login service could not drain its in-flight requests", dlog.Context{"cause": err.Error(), "bound": shutdownGrace.String()})
		result = errors.Join(result, err)
	}
	// A login pty is never worth surviving the process that owns it.
	// Closing a login kills its child and returns, so the close waits on nothing.
	manager.CloseAll(context.Background())
	return result
}

// listen answers the listener the service serves on: the inherited socket
// (a harness's), else the one its socket holder hands it, else SOCKET bound
// as the host's one service. A failure is recorded before it is answered.
func listen(o options, log dlog.Logger) (net.Listener, error) {
	const op = "login.service.listen"
	switch {
	case o.listenFD >= 0:
		file := os.NewFile(uintptr(o.listenFD), "login-listener")
		defer func() { _ = file.Close() }()
		ln, err := net.FileListener(file)
		if err != nil {
			log.Error(op, "the login service's inherited listener could not be opened", dlog.Context{"fd": o.listenFD, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-login: --listen-fd %d: %w", o.listenFD, err)
		}
		log.Info(op, "the login service serves on the inherited listener", dlog.Context{"fd": o.listenFD})
		return ln, nil
	case o.holder != "":
		ln, took, err := sockethold.TakeTimed(sockethold.Take, o.holder, holderSocketName)
		if err != nil {
			log.Error(op, "the login service could not take its listener from the socket holder within {bound} after {elapsed}", dlog.Context{
				"holder": o.holder, "name": holderSocketName, "bound": sockethold.TakeBound.String(), "measured": sockethold.TakeMeasured.String(), "elapsed": took.String(), "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-login: take the %q listener from the holder %s: %w", holderSocketName, o.holder, err)
		}
		log.Info(op, "the login service took its listener from the socket holder in {elapsed}", dlog.Context{"holder": o.holder, "name": holderSocketName, "elapsed": took.String()})
		return ln, nil
	default:
		ln, _, err := singletonsocket.Listen(o.socket, probeTimeout)
		if err != nil {
			log.Error(op, "the login service could not bind its socket", dlog.Context{"socket": o.socket, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-login: bind %s: %w", o.socket, err)
		}
		log.Info(op, "the login service serves on its own socket", dlog.Context{"socket": o.socket})
		return ln, nil
	}
}

// announceBuild writes the service's own build report, so the daemon's deploy
// can tell whether it runs the fresh build. A failure is recorded and serving
// goes on: a missing report only makes the deploy restart the service.
func announceBuild(log dlog.Logger, getenv func(string) string) {
	const op = "login.service.buildreport"
	report, err := buildreport.Self()
	if err != nil {
		log.Error(op, "the login service could not determine its own build", dlog.Context{"cause": err.Error()})
		return
	}
	dir, err := buildreport.ResolveDir(getenv)
	if err != nil {
		log.Error(op, "the login service could not resolve its build report directory", dlog.Context{"cause": err.Error()})
		return
	}
	if err := buildreport.Write(dir, buildreport.ServiceLogin, report); err != nil {
		log.Error(op, "the login service failed to write its build report", dlog.Context{"cause": err.Error(), "dir": dir})
		return
	}
	log.Info(op, "the login service reported its build", dlog.Context{"build": report.Build, "path": buildreport.Path(dir, buildreport.ServiceLogin)})
}

// metricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it.
func metricsRecord(log dlog.Logger) metrics.Record {
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, "login.service.metrics", message, dlog.Context(values))
	}
}
