// Command agent-repl-watcher is the Watcher service: a singleton the
// platform's service manager keeps running, like the store and the
// persistent-wifi service. It follows GitHub pull requests, GitHub merge
// queues, GitHub Actions workflow runs and Slack threads for workspaces, runs
// the Slack emoji initiator, and serves watcher.v1.Watcher to the agent-repl
// daemon over a unix socket a socket holder owns, so the daemon's connects
// queue until the service accepts. It reaches workspaces only through the
// daemon's host service (watcher.v1.WatcherHost).
//
// Flags (every path is injectable, so a test can point it at a temp dir):
//
//	--socket        UDS path to serve on, bound itself only with no --holder
//	--holder        the socket holder's control socket: the listener is taken
//	                from it, so the socket outlives every restart
//	--listen-fd     an inherited, already-listening unix socket to serve on
//	                (unset: -1)
//	--state-dir     the state root (default AGENT_REPL_STATE_DIR, else
//	                ~/.claude-emacs): its own state file, the daemon's, its run
//	                log and daemon.addr live under it
//	--prompts-dir   the prompt corpus its notices are composed from
//	--metrics-root  the always-on metrics surface's root (empty = off)
package main

import (
	"context"
	"crypto/rand"
	"encoding/hex"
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
	"agentrepl/logging/logsite"
	"agentrepl/logging/metrics"
	"agentrepl/logging/singletonsocket"
	"agentrepl/logging/sockethold"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ghclient"
	"agent-repld/internal/gnsclient"
	"agent-repld/internal/inflight"
	"agent-repld/internal/prwatch"
	"agent-repld/internal/slackwatch"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/watcherhost"
	"agent-repld/internal/watcherrpc"
	"agent-repld/internal/watcherserver"
	"agent-repld/internal/watcherstore"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "watcher"

// op is the operation the service's own records carry.
const op = "watcher.service"

// THE STOP BOUNDS. The drain and the probe are the persistent-wifi service's,
// measured the same way (cmd/agent-repl-wifi): a drain of in-flight requests
// worst 0.33ms over 50 drains and a probe dial worst 24us over 300 dials on
// an idle host (2026-11-26), held at 100ms because a merge gate's load makes
// a 20ms stall plausible. The watchers' loops end on their context at their
// next select, but a `gns` stream in flight ends only when its window does
// (slackwatch.StreamWindow, 30s, the longest call a loop holds), so the
// loops' stop is bounded at twice that window. Every stop records its own
// times (`drain_us`, `loops_us`), so the bounds are re-sized from real stops.
const (
	shutdownGrace = 100 * time.Millisecond
	probeTimeout  = 100 * time.Millisecond
	loopsGrace    = 2 * slackwatch.StreamWindow
)

func main() {
	home, err := os.UserHomeDir()
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-watcher: resolve the home directory: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", filepath.Join(home, ".cache", "agent-repl", "sock", "watcher.sock"), "UDS path to serve watcher.v1.Watcher on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $AGENT_REPL_STATE_DIR, else ~/.claude-emacs)")
	promptsDir := flag.String("prompts-dir", "", "the prompt corpus the notices are composed from (required)")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-watcher: resolve the state root: %v\n", err)
		os.Exit(1)
	}
	if err := run(options{socket: *socketPath, holder: *holderPath, listenFD: *listenFD, layout: layout, promptsDir: *promptsDir, metricsRoot: *metricsRoot}); err != nil {
		os.Exit(1)
	}
}

// options are the flags, resolved.
type options struct {
	socket      string
	holder      string
	listenFD    int
	layout      stateroot.Layout
	promptsDir  string
	metricsRoot string
}

// runLog is the service's run log.
func runLog(layout stateroot.Layout) string {
	return filepath.Join(layout.LogsDir(), "watcher.run.log")
}

// run opens the log and the store, builds the watchers and serves until a
// termination signal. Every failure after the log opens is recorded before it
// returns.
func run(o options) (err error) {
	surfaces, _, err := dlog.OpenSurfaces(runLog(o.layout))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-watcher: open the log: %v\n", err)
		return err
	}
	defer func() { _ = surfaces.Close() }()
	log := surfaces.Global()
	defer func() {
		if err != nil {
			log.Error(op, "the Watcher service is exiting on a failure", dlog.Context{"cause": err.Error()})
		} else {
			log.Info(op, "the Watcher service is exiting cleanly", nil)
		}
	}()
	if o.promptsDir == "" {
		return errors.New("agent-repl-watcher: --prompts-dir names no prompt corpus")
	}
	announceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	surface, err := metrics.OpenService(metrics.ProgramWatcher, o.metricsRoot, metricsRecord(log))
	if err != nil {
		return fmt.Errorf("agent-repl-watcher: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, metricsRecord(log))

	ctx, stop := context.WithCancel(context.Background())
	defer stop()
	store, err := watcherstore.Open(ctx, o.layout.WatcherDB(), o.layout.DB(), log)
	if err != nil {
		return fmt.Errorf("agent-repl-watcher: open the Watcher's state: %w", err)
	}
	defer func() { _ = store.Close() }()
	// ITS RECOVERY IS ITS BOOT: the dead rows a close or reopen left are
	// swept, and the first owned tick reconciles the derived follows and
	// delivers every notice still owed, under the request id its state names.
	if _, err := store.SweepDead(ctx); err != nil {
		return fmt.Errorf("agent-repl-watcher: sweep the dead rows: %w", err)
	}

	host, closeIdle := watcherrpc.DialHost(o.layout.DaemonAddr())
	defer closeIdle()
	parts, err := build(store, host, o.promptsDir, log)
	if err != nil {
		return err
	}
	ln, err := listen(o, log)
	if err != nil {
		return err
	}
	srv := watcherrpc.NewServer(parts.server, log)

	var loops sync.WaitGroup
	for name, run := range map[string]func(context.Context){
		"pull_requests": parts.pullRequests.Run,
		"slack_threads": parts.slack.Run,
	} {
		loops.Add(1)
		// inflight: joined: waitFor ends the service's stop on the group.
		go func() {
			defer loops.Done()
			run(ctx)
			log.Debug(op, "a watcher loop ended with its context", dlog.Context{"loop": name})
		}()
	}
	serveErr := make(chan error, 1)
	inflight.Standing(func() { serveErr <- srv.Serve(ln) })

	var result error
	select {
	case sig := <-sigc:
		log.Info(op, "received a termination signal", dlog.Context{"signal": sig.String()})
	case err := <-serveErr:
		if err != nil && !errors.Is(err, http.ErrServerClosed) {
			log.Error(op, "serving ended on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	}
	stop()
	drain, cancel := context.WithTimeout(context.Background(), shutdownGrace)
	defer cancel()
	began := time.Now()
	if err := srv.Shutdown(drain); err != nil {
		log.Error(op, "draining in-flight requests failed", dlog.Context{"cause": err.Error(), "bound": shutdownGrace.String()})
		result = errors.Join(result, err)
	}
	drained := time.Since(began)
	began = time.Now()
	if !waitFor(&loops, loopsGrace) {
		log.Error(op, "the watcher loops did not end within their bound", dlog.Context{"bound": loopsGrace.String()})
		result = errors.Join(result, errors.New("agent-repl-watcher: the loops did not end in time"))
	}
	log.Info(op, "the service's stop steps ended", dlog.Context{"drain_us": drained.Microseconds(), "loops_us": time.Since(began).Microseconds()})
	return result
}

// parts are the service's watchers and its server.
type parts struct {
	pullRequests *prwatch.Watcher
	slack        *slackwatch.Watcher
	server       *watcherserver.Server
}

// build builds both watchers and the server over STORE, reaching the daemon
// through HOST.
func build(store *watcherstore.Store, host watcherhost.Host, promptsDir string, log dlog.Logger) (parts, error) {
	gh, err := ghclient.New(ghclient.Config{Log: log})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the GitHub leaf: %w", err)
	}
	// A REFUSED SIGN-IN IS NOT RENEWED HERE: the daemon's own gns calls feed
	// its sign-in renewer, and a refusal the Watcher meets is recorded by the
	// leaf and read again on the next window.
	gns, err := gnsclient.New(gnsclient.Config{Log: log})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the Slack leaf: %w", err)
	}
	briefs := watcherhost.BriefsFrom(promptsDir)
	reports := hostReports{host: host, log: log}
	pullRequests, err := prwatch.New(prwatch.Deps{
		Store:        store,
		GH:           gh,
		Host:         host,
		Briefs:       briefs,
		Clock:        clock.System{},
		Every:        prwatch.DefaultEvery,
		OwnedEvery:   prwatch.DefaultOwnedEvery,
		Deployments:  reports,
		Ended:        reports.Ended,
		Comments:     reports,
		LinksRedrawn: reports.LinksRedrawn,
		Log:          log,
	})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the pull-request watcher: %w", err)
	}
	slack, err := slackwatch.New(slackwatch.Deps{
		Store:    store,
		GNS:      gns,
		Host:     host,
		Briefs:   briefs,
		NewNonce: newNonce,
		Intakes:  reports,
		Links:    reports,
		Clock:    clock.System{},
		Log:      log,
	})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the Slack watcher: %w", err)
	}
	server, err := watcherserver.New(watcherserver.Deps{PullRequests: pullRequests, Slack: slack, Store: store, Log: log})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the server: %w", err)
	}
	return parts{pullRequests: pullRequests, slack: slack, server: server}, nil
}

// newNonce mints a Slack post's nonce: 16 random hex digits, so two posts of
// one subscription never share one (slackwatch.Deps.NewNonce).
func newNonce() (string, error) {
	var b [8]byte
	if _, err := rand.Read(b[:]); err != nil {
		return "", fmt.Errorf("read a random nonce: %w", err)
	}
	return hex.EncodeToString(b[:]), nil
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
	const op = "watcher.service.listen"
	switch {
	case o.listenFD >= 0:
		file := os.NewFile(uintptr(o.listenFD), "watcher-listener")
		defer func() { _ = file.Close() }()
		ln, err := net.FileListener(file)
		if err != nil {
			log.Error(op, "the inherited listener could not be opened", dlog.Context{"fd": o.listenFD, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-watcher: --listen-fd %d: %w", o.listenFD, err)
		}
		log.Info(op, "serving on the inherited listener", dlog.Context{"fd": o.listenFD})
		return ln, nil
	case o.holder != "":
		ln, took, err := sockethold.TakeTimed(sockethold.Take, o.holder, holderSocketName)
		if err != nil {
			log.Error(op, "the service could not take its listener from the socket holder within {bound} after {elapsed}", dlog.Context{
				"holder": o.holder, "name": holderSocketName, "bound": sockethold.TakeBound.String(), "measured": sockethold.TakeMeasured.String(), "elapsed": took.String(), "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-watcher: take the %q listener from the holder %s: %w", holderSocketName, o.holder, err)
		}
		log.Info(op, "took its listener from the socket holder in {elapsed}", dlog.Context{"holder": o.holder, "name": holderSocketName, "elapsed": took.String()})
		return ln, nil
	default:
		ln, _, err := singletonsocket.Listen(o.socket, probeTimeout)
		if err != nil {
			log.Error(op, "binding the service socket failed", dlog.Context{"socket": o.socket, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-watcher: bind %s: %w", o.socket, err)
		}
		log.Info(op, "serving on its own socket", dlog.Context{"socket": o.socket})
		return ln, nil
	}
}

// announceBuild writes the service's own build report, so the daemon's deploy
// can tell whether it runs the fresh build. A failure is recorded and serving
// goes on: a missing report only makes the deploy restart the service.
func announceBuild(log dlog.Logger, getenv func(string) string) {
	const op = "watcher.service.buildreport"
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
	if err := buildreport.Write(dir, buildreport.ServiceWatcher, report); err != nil {
		log.Error(op, "the service failed to write its build report", dlog.Context{"cause": err.Error(), "dir": dir})
		return
	}
	log.Info(op, "the service reported its build", dlog.Context{"build": report.Build, "path": buildreport.Path(dir, buildreport.ServiceWatcher)})
}

// metricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it.
func metricsRecord(log dlog.Logger) metrics.Record {
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, "watcher.service.metrics", message, dlog.Context(values))
	}
}
