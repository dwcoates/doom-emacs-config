// Command agent-repl-newsdigest is the news digest service: a singleton the
// platform's service manager keeps running, like the persistent-wifi service.
// It owns the daily Claude news digest (the fetch of the watched sources, the
// Sonnet condensing, the durable cadence and the standing digest) and serves
// newsdigest.v1.NewsDigest to the agent-repl daemon over a unix socket a
// socket holder owns, so the daemon's connects queue until the service
// accepts. A daemon restart or deploy never interrupts a run or loses the
// cadence.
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
//	                ~/.claude-emacs): the run log, the service's own state file
//	                and its run lock live under it
//	--prompts-dir   the directory holding the digest's briefs
//	--config-dir    the account root the condensing calls bill; empty leaves
//	                the environment's own (CLAUDE_CONFIG_DIR)
//	--metrics-root  the always-on metrics surface's root (empty = off)
//
// The service imports no core proto package: its closure holds only
// newsdigest.v1.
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

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/envc"
	"agent-repld/internal/headless"
	"agent-repld/internal/inflight"
	"agent-repld/internal/newsdigest"
	"agent-repld/internal/newsdigestrpc"
	store "agent-repld/internal/newsdigeststore"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/vendorcall"
)

// holderSocketName is the name of the listener the service takes from its
// socket holder (the holder's `sockets` entry in daemon/requirements.json).
const holderSocketName = "news-digest"

// stateFileName is the service's own SQLite file, under the state root.
const stateFileName = "news-digest.db"

// lockFileName is the digest run's cross-process lock, under the state root.
const lockFileName = "news-digest.lock"

// shutdownGrace bounds the orderly drain of in-flight requests: a standing
// watch is one and ends with the drain, and the daemon opens it again. A
// refresh in flight is one too, and a model call outlives any bound sized for
// a drain, so the drain ends it by cancelling the run's context (the run
// records nothing). 100ms is the persistent-wifi service's bound for the same
// drain (cmd/agent-repl-wifi, main.go), whose idle worst was 0.33ms over 50
// drains on 2026-11-26 and which was sized at the stall a gate's load makes
// plausible.
const shutdownGrace = 100 * time.Millisecond

// probeTimeout bounds the dial that decides whether an existing socket has a
// live service behind it, when the service binds its own socket. It is the
// persistent-wifi service's bound for the same dial (idle worst 24us over 300
// dials on 2026-11-26).
const probeTimeout = 100 * time.Millisecond

// stopGrace bounds the schedule loop ending once the service is told to stop.
// The loop selects on its context at every wait, so it ends in the time of one
// goroutine switch; 100ms is the persistent-wifi service's bound for its
// loops (idle worst 0.25ms over 200 stops on 2026-11-26).
const stopGrace = 100 * time.Millisecond

func main() {
	home, err := os.UserHomeDir()
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-newsdigest: resolve the home directory: %v\n", err)
		os.Exit(1)
	}
	socketPath := flag.String("socket", filepath.Join(home, ".cache", "agent-repl", "sock", "news-digest.sock"), "UDS path to serve newsdigest.v1.NewsDigest on")
	holderPath := flag.String("holder", "", "the socket holder's control socket: the listener is taken from it instead of bound")
	listenFD := flag.Int("listen-fd", -1, "serve on this inherited, already-listening unix socket instead of binding --socket")
	stateDir := flag.String("state-dir", "", "the state root (default $AGENT_REPL_STATE_DIR, else ~/.claude-emacs)")
	promptsDir := flag.String("prompts-dir", "", "the directory holding the digest's briefs")
	configDir := flag.String("config-dir", "", "the account root the condensing calls bill; empty leaves the environment's own")
	metricsRoot := flag.String("metrics-root", "", "the always-on metrics surface's root; empty = off")
	flag.Parse()
	layout, err := stateroot.Root(*stateDir, os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-newsdigest: resolve the state root: %v\n", err)
		os.Exit(1)
	}
	if *promptsDir == "" {
		fmt.Fprintln(os.Stderr, "agent-repl-newsdigest: --prompts-dir is required")
		os.Exit(1)
	}
	err = run(options{socket: *socketPath, holder: *holderPath, listenFD: *listenFD, layout: layout,
		promptsDir: *promptsDir, configDir: *configDir, metricsRoot: *metricsRoot})
	if err != nil {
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
	configDir   string
	metricsRoot string
}

// runLog is the service's run log.
func runLog(layout stateroot.Layout) string {
	return filepath.Join(layout.LogsDir(), "news-digest.run.log")
}

// run opens the log, builds the digest and serves until a termination signal.
// Every failure after the log opens is recorded before it returns.
func run(o options) (err error) {
	surfaces, _, err := dlog.OpenSurfaces(runLog(o.layout))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-newsdigest: open the log: %v\n", err)
		return err
	}
	defer func() { _ = surfaces.Close() }()
	log := surfaces.Global()
	const op = "daemon.newsdigest.service"
	defer func() {
		if err != nil {
			log.Error(op, "the news digest service is exiting on a failure", dlog.Context{"cause": err.Error()})
		} else {
			log.Info(op, "the news digest service is exiting cleanly", nil)
		}
	}()
	announceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	ctx, stop := context.WithCancel(context.Background())
	defer stop()

	surface, err := metrics.OpenService(metrics.ProgramNewsDigest, o.metricsRoot, metricsRecord(log))
	if err != nil {
		return fmt.Errorf("agent-repl-newsdigest: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, metricsRecord(log))

	digest, closeStore, err := build(ctx, o, log)
	if err != nil {
		return err
	}
	defer closeStore()
	ln, err := listen(o, log)
	if err != nil {
		return err
	}
	srv := newsdigestrpc.NewServer(digest, log)

	// THE STANDING IS READ BEFORE ANYTHING IS SERVED, so the first message any
	// watch sends is a standing somebody read.
	if err := digest.Republish(ctx); err != nil {
		return fmt.Errorf("agent-repl-newsdigest: read the standing digest: %w", err)
	}

	loopDone := make(chan error, 1)
	// inflight: joined: the stop below waits on loopDone.
	go func() { loopDone <- digest.Run(ctx) }()
	serveErr := make(chan error, 1)
	inflight.Standing(func() { serveErr <- srv.Serve(ln) })

	var result error
	select {
	case sig := <-sigc:
		log.Info(op, "the news digest service received a termination signal", dlog.Context{"signal": sig.String()})
	case err := <-loopDone:
		if err != nil && !errors.Is(err, context.Canceled) {
			log.Error(op, "the digest schedule ended on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	case err := <-serveErr:
		if err != nil && !errors.Is(err, http.ErrServerClosed) {
			log.Error(op, "news digest serving ended on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	}
	// THE RUN IN FLIGHT ENDS WITH ITS CONTEXT, and records nothing: the cadence
	// stays where it was, so the next start runs it again.
	stop()
	drain, cancel := context.WithTimeout(context.Background(), shutdownGrace)
	defer cancel()
	began := time.Now()
	if err := srv.Shutdown(drain); err != nil {
		log.Error(op, "draining the news digest service's in-flight requests failed", dlog.Context{"cause": err.Error(), "bound": shutdownGrace.String()})
		result = errors.Join(result, err)
	}
	drained := time.Since(began)
	began = time.Now()
	select {
	case <-loopDone:
	case <-time.After(stopGrace):
		log.Error(op, "the digest schedule did not end within its bound", dlog.Context{"bound": stopGrace.String()})
		result = errors.Join(result, errors.New("agent-repl-newsdigest: the schedule did not end in time"))
	}
	log.Info(op, "the news digest service's stop steps ended", dlog.Context{"drain_us": drained.Microseconds(), "loop_us": time.Since(began).Microseconds()})
	return result
}

// build opens the service's own state file (importing the daemon's copy on
// the first start) and builds the digest from the schedule's knobs. A refused
// knob or sources file is a boot failure, recorded here.
func build(ctx context.Context, o options, log dlog.Logger) (*newsdigest.Digester, func(), error) {
	const op = "daemon.newsdigest.service.build"
	windows, err := newsdigest.WindowsFromEnv(os.Getenv)
	if err != nil {
		log.Error(op, "a news digest knob was refused", dlog.Context{"cause": err.Error()})
		return nil, nil, err
	}
	// THE REAL SOURCES ARE GUARDED, a named sources file is not: the same rule
	// as the headless binary, whose guard refuses only the default `claude`.
	guard := envc.NewVendorGuard(envc.Load())
	sources := newsdigest.DefaultSources
	var fetcher newsdigest.Fetcher = newsdigest.GuardedFetcher{Guard: guard, Inner: newsdigest.HTTPFetcher{}}
	sourcesFile := os.Getenv(newsdigest.EnvSources)
	if sourcesFile != "" {
		if sources, err = newsdigest.LoadSources(sourcesFile); err != nil {
			log.Error(op, "the news digest sources file was refused", dlog.Context{"sources_file": sourcesFile, "cause": err.Error()})
			return nil, nil, err
		}
		fetcher = newsdigest.HTTPFetcher{}
	}
	state, err := store.Open(ctx, filepath.Join(o.layout.Dir(), stateFileName), log)
	if err != nil {
		return nil, nil, err
	}
	if _, err := state.ImportFromDaemon(ctx, o.layout.DB()); err != nil {
		_ = state.Close()
		return nil, nil, fmt.Errorf("agent-repl-newsdigest: import the daemon's digest state: %w", err)
	}
	runner := headless.New(guard, "", spendRecord(log))
	digest, err := newsdigest.New(newsdigest.Deps{
		Sources:    sources,
		Fetcher:    fetcher,
		Headless:   runner,
		PromptsDir: o.promptsDir,
		ConfigDir:  o.configDir,
		Store:      state,
		Clock:      clock.System{},
		LockPath:   filepath.Join(o.layout.Dir(), lockFileName),
		MintID:     newsdigest.MintID,
		Every:      windows.Every,
		StartDelay: windows.StartDelay,
		Recheck:    windows.Recheck,
		Log:        log,
	})
	if err != nil {
		_ = state.Close()
		log.Error(op, "the news digest could not be built", dlog.Context{"cause": err.Error()})
		return nil, nil, fmt.Errorf("agent-repl-newsdigest: build the news digest: %w", err)
	}
	log.Info(op, "the news digest is built", dlog.Context{
		"sources": len(sources), "sources_file": sourcesFile, "vendor_bin": runner.Bin(),
		"start_delay": windows.StartDelay.String(), "every": windows.Every.String(), "recheck": windows.Recheck.String(),
	})
	return digest, func() { _ = state.Close() }, nil
}

// spendRecord is the headless runner's spend sink: the service records the
// vendor calls of each of its model runs in its own log. It reaches no
// daemon, so the daemon's spend series does not count them.
func spendRecord(log dlog.Logger) headless.SpendSink {
	return func(configDir string, calls []vendorcall.Call) {
		for _, c := range calls {
			log.Info("daemon.newsdigest.service.spend", "a news digest model call was made", dlog.Context{
				"config_dir": configDir, "model": c.Model,
				"uncached_input": c.Tokens.UncachedInput, "cache_read": c.Tokens.CacheRead,
				"cache_write_5m": c.Tokens.CacheWrite5M, "cache_write_1h": c.Tokens.CacheWrite1H, "output": c.Tokens.Output,
			})
		}
	}
}

// listen answers the listener the service serves on: the inherited socket
// (a harness's), else the one its socket holder hands it, else SOCKET bound
// as the host's one service. A failure is recorded before it is answered.
func listen(o options, log dlog.Logger) (net.Listener, error) {
	const op = "daemon.newsdigest.service.listen"
	switch {
	case o.listenFD >= 0:
		file := os.NewFile(uintptr(o.listenFD), "news-digest-listener")
		defer func() { _ = file.Close() }()
		ln, err := net.FileListener(file)
		if err != nil {
			log.Error(op, "the news digest service's inherited listener could not be opened", dlog.Context{"fd": o.listenFD, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-newsdigest: --listen-fd %d: %w", o.listenFD, err)
		}
		log.Info(op, "serving the news digest on the inherited listener", dlog.Context{"fd": o.listenFD})
		return ln, nil
	case o.holder != "":
		ln, took, err := sockethold.TakeTimed(sockethold.Take, o.holder, holderSocketName)
		if err != nil {
			log.Error(op, "the news digest service could not take its listener from the socket holder within {bound} after {elapsed}", dlog.Context{
				"holder": o.holder, "name": holderSocketName, "bound": sockethold.TakeBound.String(), "measured": sockethold.TakeMeasured.String(), "elapsed": took.String(), "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-newsdigest: take the %q listener from the holder %s: %w", holderSocketName, o.holder, err)
		}
		log.Info(op, "the news digest service took its listener from the socket holder in {elapsed}", dlog.Context{"holder": o.holder, "name": holderSocketName, "elapsed": took.String()})
		return ln, nil
	default:
		ln, _, err := singletonsocket.Listen(o.socket, probeTimeout)
		if err != nil {
			log.Error(op, "binding the news digest service socket failed", dlog.Context{"socket": o.socket, "cause": err.Error()})
			return nil, fmt.Errorf("agent-repl-newsdigest: bind %s: %w", o.socket, err)
		}
		log.Info(op, "serving the news digest on its own socket", dlog.Context{"socket": o.socket})
		return ln, nil
	}
}

// announceBuild writes the service's own build report, so the daemon's deploy
// can tell whether it runs the fresh build. A failure is recorded and serving
// goes on: a missing report only makes the deploy restart the service.
func announceBuild(log dlog.Logger, getenv func(string) string) {
	const op = "daemon.newsdigest.service.buildreport"
	report, err := buildreport.Self()
	if err != nil {
		log.Error(op, "the news digest service could not determine its own build", dlog.Context{"cause": err.Error()})
		return
	}
	dir, err := buildreport.ResolveDir(getenv)
	if err != nil {
		log.Error(op, "the news digest service could not resolve its build report directory", dlog.Context{"cause": err.Error()})
		return
	}
	if err := buildreport.Write(dir, buildreport.ServiceNewsDigest, report); err != nil {
		log.Error(op, "the news digest service failed to write its build report", dlog.Context{"cause": err.Error(), "dir": dir})
		return
	}
	log.Info(op, "the news digest service reported its build", dlog.Context{"build": report.Build, "path": buildreport.Path(dir, buildreport.ServiceNewsDigest)})
}

// metricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it.
func metricsRecord(log dlog.Logger) metrics.Record {
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, "daemon.newsdigest.service.metrics", message, dlog.Context(values))
	}
}
