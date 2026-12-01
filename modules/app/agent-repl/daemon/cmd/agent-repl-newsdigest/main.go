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
	"flag"
	"fmt"
	"net"
	"os"
	"os/signal"
	"path/filepath"
	"syscall"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/metrics"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/envc"
	"agent-repld/internal/headless"
	"agent-repld/internal/newsdigest"
	"agent-repld/internal/newsdigestrpc"
	store "agent-repld/internal/newsdigeststore"
	"agent-repld/internal/servicemain"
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

	surface, err := metrics.OpenService(metrics.ProgramNewsDigest, o.metricsRoot, service.MetricsRecord(log))
	if err != nil {
		return fmt.Errorf("agent-repl-newsdigest: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, service.MetricsRecord(log))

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

	// THE RUN IN FLIGHT ENDS WITH ITS CONTEXT at the stop, and records
	// nothing: the cadence stays where it was, so the next start runs it again.
	// A refresh in flight is a request too, and a model call outlives any bound
	// sized for a drain, so cancelling the run's context is what ends it.
	return service.Serve(servicemain.Run{Server: srv, Listener: ln, Signals: sigc, Context: ctx, Loops: []servicemain.Loop{
		{Name: "news_digest_schedule", Run: digest.Run},
	}, ShutdownGrace: servicemain.ShutdownGrace, LoopsGrace: servicemain.StopGrace}, log)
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

// listen answers the listener the service serves on (servicemain.Service.Listen).
func listen(o options, log dlog.Logger) (net.Listener, error) {
	return service.Listen(servicemain.Listener{Socket: o.socket, Holder: o.holder, FD: o.listenFD}, log)
}

// announceBuild writes the service's own build report (servicemain.Service.AnnounceBuild).
func announceBuild(log dlog.Logger, getenv func(string) string) {
	service.AnnounceBuild(log, getenv)
}

// service names this command to the auxiliary services' shared steps.
var service = servicemain.Service{Program: "agent-repl-newsdigest", Op: "daemon.newsdigest.service", HolderSocket: holderSocketName, Build: buildreport.ServiceNewsDigest, ProbeTimeout: servicemain.ProbeTimeout}
