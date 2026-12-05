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
	"os"
	"os/signal"
	"path/filepath"
	"syscall"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/metrics"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/features"
	"agent-repld/internal/ghclient"
	"agent-repld/internal/gnsclient"
	"agent-repld/internal/hotspotpace"
	"agent-repld/internal/prwatch"
	"agent-repld/internal/servicemain"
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

// loopsGrace bounds the watchers' loops ending at the stop. They end on their
// context at their next select, but a `gns` stream in flight ends only when
// its window does (slackwatch.StreamWindow, 30s, the longest call a loop
// holds), so their stop is bounded at twice that window. The drain and the
// probe are every service's (servicemain.ShutdownGrace,
// servicemain.ProbeTimeout). Every stop records its own times (`drain_us`,
// `loops_us`), so the bounds are re-sized from real stops.
const loopsGrace = 2 * slackwatch.StreamWindow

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

// hotspotRedial is how long the hotspot follow waits before it reopens a
// watch that ended. A daemon restart ends the watch, and the daemon's
// address is held across the handover, so the expected time to the next
// accepting daemon is the handover's; the wait is the owned tier's own
// interval (prwatch.DefaultOwnedEvery, 5s), so a watch that cannot open costs
// no more than one owned poll's worth of attempts.
const hotspotRedial = prwatch.DefaultOwnedEvery

// hotspotWatch follows the daemon's hotspot reading, handing each reading to
// take until the watch ends (watcherrpc.HostClient.WatchHotspot).
type hotspotWatch func(ctx context.Context, take func(on bool)) error

// followHotspot is the hotspot follow as a service loop: the pace follows
// the daemon's reading of whether the Mac is on the phone hotspot.
//
// THE FOLLOW IS CONNECTION-SCOPED. Each watch begins with the current
// reading, so a daemon that restarted is read again from its first message.
// While no watch is open the polls keep their normal pace, since a reading
// that is not being served is no reading. A watch that ended after serving
// is the daemon restarting under it (INFO) and one that never served is a
// fault (ERROR); both are reopened after hotspotRedial, and pacing is no
// part of what the other follows deliver, so none ends the service.
func followHotspot(watch hotspotWatch, pace *hotspotpace.Pace, clk clock.Clock, log dlog.Logger) func(context.Context) error {
	return func(ctx context.Context) error {
		for {
			served := false
			err := watch(ctx, func(on bool) {
				served = true
				pace.Set(on)
			})
			pace.Set(false)
			if ctx.Err() != nil {
				return nil
			}
			if served {
				log.Info(op, "the daemon's hotspot watch ended; the polls keep their normal pace until it is reopened", dlog.Context{"cause": err.Error()})
			} else {
				log.Error(op, "the daemon served no hotspot reading; the polls keep their normal pace on the phone hotspot until a watch is served", dlog.Context{"cause": err.Error()})
			}
			select {
			case <-ctx.Done():
				return nil
			case <-clk.After(hotspotRedial):
			}
		}
	}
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
	service.AnnounceBuild(log, os.Getenv)

	sigc := make(chan os.Signal, 1)
	signal.Notify(sigc, syscall.SIGINT, syscall.SIGTERM)
	defer signal.Stop(sigc)

	surface, err := metrics.OpenService(metrics.ProgramWatcher, o.metricsRoot, service.MetricsRecord(log))
	if err != nil {
		return fmt.Errorf("agent-repl-watcher: open the metrics surface: %w", err)
	}
	defer metrics.CloseService(surface, service.MetricsRecord(log))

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
	// THE PHONE HOTSPOT SLOWS THE POLLS (hotspotpace): the pace follows the
	// daemon's reading of the persistent-wifi standing (followHotspot).
	pace := hotspotpace.New(log)
	on, err := features.FromEnv(os.Getenv)
	if err != nil {
		return fmt.Errorf("agent-repl-watcher: %w", err)
	}
	parts, err := build(on, store, host, pace, o.promptsDir, log)
	if err != nil {
		return err
	}
	ln, err := service.Listen(servicemain.Listener{Socket: o.socket, Holder: o.holder, FD: o.listenFD}, log)
	if err != nil {
		return err
	}
	srv := watcherrpc.NewServer(parts.server, log)

	return service.Serve(servicemain.Run{Server: srv, Listener: ln, Signals: sigc, Context: ctx, Loops: []servicemain.Loop{
		{Name: "pull_requests", Run: endsWithItsContext(parts.pullRequests.Run)},
		{Name: "slack_threads", Run: endsWithItsContext(parts.slack.Run)},
		{Name: "hotspot_pace", Run: followHotspot(host.WatchHotspot, pace, clock.System{}, log)},
	}, ShutdownGrace: servicemain.ShutdownGrace, LoopsGrace: loopsGrace}, log)
}

// endsWithItsContext is a watcher's loop, which ends only with its context,
// as a service loop.
func endsWithItsContext(run func(context.Context)) func(context.Context) error {
	return func(ctx context.Context) error {
		run(ctx)
		return nil
	}
}

// slackThreads is the Slack watcher as the service runs it: its verbs, and
// the loop that follows threads (slackwatch.Watcher, or slackwatch.Off).
type slackThreads interface {
	watcherserver.SlackThreads
	Run(ctx context.Context)
}

// parts are the service's watchers and its server.
type parts struct {
	pullRequests *prwatch.Watcher
	slack        slackThreads
	server       *watcherserver.Server
}

// build builds both watchers and the server over STORE, reaching the daemon
// through HOST. The Slack watcher is built only while ON leaves the Slack
// features on (buildSlack).
func build(on features.Set, store *watcherstore.Store, host watcherhost.Host, pace *hotspotpace.Pace, promptsDir string, log dlog.Logger) (parts, error) {
	gh, err := ghclient.New(ghclient.Config{Log: log})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the GitHub leaf: %w", err)
	}
	briefs := watcherhost.BriefsFrom(promptsDir)
	reports := hostReports{host: host, log: log}
	pullRequests, err := prwatch.New(prwatch.Deps{
		Store:        store,
		GH:           gh,
		Host:         host,
		Briefs:       briefs,
		Clock:        clock.System{},
		Cadence:      prwatch.DefaultCadence,
		OwnedCadence: prwatch.DefaultOwnedCadence,
		Pace:         pace,
		Deployments:  reports,
		Ended:        reports.Ended,
		Comments:     reports,
		LinksRedrawn: reports.LinksRedrawn,
		Log:          log,
	})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the pull-request watcher: %w", err)
	}
	slack, err := buildSlack(on, slackwatch.Deps{
		Store:    store,
		Host:     host,
		Briefs:   briefs,
		NewNonce: newNonce,
		Intakes:  reports,
		Links:    reports,
		Clock:    clock.System{},
		Pace:     pace,
		Log:      log,
	})
	if err != nil {
		return parts{}, err
	}
	server, err := watcherserver.New(watcherserver.Deps{PullRequests: pullRequests, Slack: slack, Store: store, Log: log})
	if err != nil {
		return parts{}, fmt.Errorf("agent-repl-watcher: build the server: %w", err)
	}
	return parts{pullRequests: pullRequests, slack: slack, server: server}, nil
}

// opSlack is the boot record of whether the Slack watcher is built.
const opSlack = "watcher.slack.compose"

// buildSlack builds the Slack watcher over DEPS, its gns leaf its own, while
// ON leaves the Slack features on. Off, gns is never run, nothing is
// followed, and every Slack verb answers slackwatch.ErrOff.
func buildSlack(on features.Set, deps slackwatch.Deps) (slackThreads, error) {
	if !on.Slack {
		deps.Log.Info(opSlack, "the Slack features are off: no Slack thread is followed and gns is never run", dlog.Context{
			"branch": "off", "env": features.EnvSlack,
		})
		return slackwatch.Off{}, nil
	}
	// A REFUSED SIGN-IN IS NOT RENEWED HERE: the daemon's own gns calls feed
	// its sign-in renewer, and a refusal the Watcher meets is recorded by the
	// leaf and read again on the next window.
	gns, err := gnsclient.New(gnsclient.Config{Log: deps.Log})
	if err != nil {
		return nil, fmt.Errorf("agent-repl-watcher: build the Slack leaf: %w", err)
	}
	deps.GNS = gns
	slack, err := slackwatch.New(deps)
	if err != nil {
		return nil, fmt.Errorf("agent-repl-watcher: build the Slack watcher: %w", err)
	}
	return slack, nil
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

// service names this command to the auxiliary services' shared steps.
var service = servicemain.Service{Program: "agent-repl-watcher", Op: "watcher.service", HolderSocket: holderSocketName, Build: buildreport.ServiceWatcher, ProbeTimeout: servicemain.ProbeTimeout}
