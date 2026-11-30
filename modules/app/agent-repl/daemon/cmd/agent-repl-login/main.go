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
	"flag"
	"fmt"
	"os"
	"os/signal"
	"path/filepath"
	"syscall"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/metrics"

	"agent-repld/internal/dlog"
	"agent-repld/internal/envc"
	"agent-repld/internal/loginpty"
	"agent-repld/internal/loginrpc"
	"agent-repld/internal/servicemain"
	"agent-repld/internal/stateroot"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "login"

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
	service.AnnounceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	flows := loginrpc.NewFlows()
	surface, err := metrics.OpenService(metrics.ProgramLogin, o.metricsRoot, service.MetricsRecord(log), flows.Collectors()...)
	if err != nil {
		return fmt.Errorf("agent-repl-login: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, service.MetricsRecord(log))

	// THE SERVICE STARTS WITH NO LOGIN FLOW. A flow is a pty child of the
	// process that spawned it, so a service that died took every flow with it;
	// there is nothing to recover, and the daemon's flow watch tells it of
	// every flow that ended in between from the empty standing the next
	// connection begins with.
	manager, err := loginpty.New(envc.NewVendorGuard(envc.Load()), o.vendorBin, log, flows)
	if err != nil {
		return fmt.Errorf("agent-repl-login: build the login manager: %w", err)
	}
	ln, err := service.Listen(servicemain.Listener{Socket: o.socket, Holder: o.holder, FD: o.listenFD}, log)
	if err != nil {
		return err
	}
	srv := loginrpc.NewServer(manager, flows, log)
	err = service.Serve(servicemain.Run{Server: srv, Listener: ln, Signals: sigc,
		ShutdownGrace: servicemain.ShutdownGrace, LoopsGrace: servicemain.StopGrace}, log)
	// A login pty is never worth surviving the process that owns it.
	// Closing a login kills its child and returns, so the close waits on nothing.
	manager.CloseAll(context.Background())
	return err
}

// service names this command to the auxiliary services' shared steps
// (internal/servicemain).
var service = servicemain.Service{Program: "agent-repl-login", Op: "login.service", HolderSocket: holderSocketName, Build: buildreport.ServiceLogin, ProbeTimeout: servicemain.ProbeTimeout}
