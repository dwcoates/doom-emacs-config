package main

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"net/http"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"sync"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	testroster "zettel/testrun/roster"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/boot"
	"zettel/daemon/internal/branchcommits"
	"zettel/daemon/internal/buildid"
	"zettel/daemon/internal/cachelapse"
	"zettel/daemon/internal/chat"
	"zettel/daemon/internal/checkout"
	"zettel/daemon/internal/chessboardrpc"
	"zettel/daemon/internal/children"
	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/classifierupdate"
	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/commandcatalog"
	"zettel/daemon/internal/composermentions"
	"zettel/daemon/internal/composerselections"
	"zettel/daemon/internal/configmonitor"
	"zettel/daemon/internal/creategate"
	"zettel/daemon/internal/daemonaddr"
	"zettel/daemon/internal/deployedversion"
	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/desktopnotify"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/editorinstance"
	"zettel/daemon/internal/emacsapp"
	"zettel/daemon/internal/envc"
	"zettel/daemon/internal/externalbrowser"
	"zettel/daemon/internal/features"
	"zettel/daemon/internal/foldsweep"
	"zettel/daemon/internal/gather"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/gnsauth"
	"zettel/daemon/internal/gnsclient"
	"zettel/daemon/internal/h2cclient"
	"zettel/daemon/internal/handover"
	"zettel/daemon/internal/handovercheck"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/heldingress"
	"zettel/daemon/internal/hoststall"
	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/imageorigin"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/landingreports"
	"zettel/daemon/internal/latestwrite"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/lockwatch"
	"zettel/daemon/internal/loginroute"
	"zettel/daemon/internal/loginrpc"
	"zettel/daemon/internal/logsites"
	"zettel/daemon/internal/mainsync"
	"zettel/daemon/internal/memorypopup"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/mergenotice"
	"zettel/daemon/internal/metricsquery"
	"zettel/daemon/internal/netstate"
	"zettel/daemon/internal/netwatch"
	"zettel/daemon/internal/newsdigestfront"
	"zettel/daemon/internal/opentabs"
	"zettel/daemon/internal/owedworktrees"
	"zettel/daemon/internal/pageheld"
	"zettel/daemon/internal/pagesupersede"
	"zettel/daemon/internal/paint"
	"zettel/daemon/internal/persistentwifi"
	"zettel/daemon/internal/popuprelay"
	"zettel/daemon/internal/watcherpass"
	"zettel/daemon/internal/watcherrpc"
	"zettel/daemon/internal/wifirpc"
	"zettel/daemon/internal/wifitranslate"
	"zettel/daemon/internal/zettelsession"

	"zettel/daemon/internal/learnclient"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/publish"
	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/repodivergence"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/resourcesclient"
	"zettel/daemon/internal/retarget"
	"zettel/daemon/internal/revealpace"
	"zettel/daemon/internal/revision"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/rostermirror"
	"zettel/daemon/internal/scriptrunner"
	"zettel/daemon/internal/selectionfollow"
	"zettel/daemon/internal/server"
	"zettel/daemon/internal/sessionlock"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/sessionwhy"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/shimidentity"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/signin"
	"zettel/daemon/internal/slackchannels"
	"zettel/daemon/internal/stallbeat"
	"zettel/daemon/internal/startslots"
	"zettel/daemon/internal/storereader"
	"zettel/daemon/internal/subagentmaker"
	"zettel/daemon/internal/testsclient"
	"zettel/daemon/internal/turnlatch"
	"zettel/daemon/internal/userenv"
	"zettel/daemon/internal/vendorcall"
	"zettel/daemon/internal/vendorspend"
	"zettel/daemon/internal/viewquiet"
	"zettel/daemon/internal/vocab"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/workspacenotice"
	"zettel/daemon/internal/workspacesubs"
	"zettel/daemon/internal/wsedges"
	"zettel/daemon/internal/wsm"
	"zettel/daemon/internal/wssummary"
	"zettel/logging/zettelhome"
)

// THE COMPOSITION ROOT.
//
// buildGraph constructs every component once, in dependency order, and wires
// them to each other. IT HOLDS NO POLICY: everything that looks like a
// decision here is either a path the operator can override or one of the
// forwarders in forward.go, which exist solely because two edges of the graph
// point at a surface that cannot be built until its own dependencies are.
//
// The order is forced, and each step is what the next one needs:
//
//  1. the leaves — paths, the render vocabulary, the git client, the account
//     roster, the classifier, the browser, the shim supervisor;
//  2. the five view resolvers the session fleet routes frames into;
//  3. the session fleet, which owns every shim client and answers freeness,
//     occupancy, the served cold gate and the shim build a session reported;
//  4. the prompt queue, which delivers through the fleet;
//  5. the rollout and drain controllers, whose server halves are forwarders;
//  6. the merge orchestrator, the workspace verbs, the health reporter, the
//     login manager, the prompt handler, and the held-prompt ingress;
//  7. the boot sequence's dependencies and the server's, returned together
//     with the late bindings and the background loops.
//
// NOTHING HERE IMPROVISES A STAND-IN. A dependency with no producer would be
// declared in `unwired` and would fail the boot LOUDLY, naming it.

// graphOperation is the operation this file's own records carry.
// metricsStoreURLEnv names the metrics store's address, as the metrics skill's
// run.sh reads it.
const metricsStoreURLEnv = "ZETTEL_METRICS_URL"

// metricsStoreURL is where the metrics store listens: GETENV's
// ZETTEL_METRICS_URL, or the port of home's own store.
func metricsStoreURL(getenv func(string) string, home zettelhome.Home) string {
	if url := getenv(metricsStoreURLEnv); url != "" {
		return url
	}
	return fmt.Sprintf("http://127.0.0.1:%d", home.MetricsPort())
}

const graphOperation = "daemon.cmd.graph"

// opHeadlessBinary is the boot record naming the vendor binary every headless
// call — the classifier's routing question and the workspace naming call —
// will exec.
const opHeadlessBinary = "daemon.headless.binary"

// opPullOwners is the operation the boot's read of each account root's GitHub
// owner is recorded under.
const opPullOwners = "daemon.pullrefs.owners"

// opSlackTeams is the boot record of which Slack subdomains open in the app.
const opSlackTeams = "daemon.externalbrowser.slack_teams"

// unwired names every Deps field this composition root cannot supply. It is
// EMPTY: every collaborator the wave-3 graph needs has a landed producer. The
// list stays so that a future dependency with no producer is declared rather
// than filled in here — a stand-in written at the composition root would be a
// second, undocumented implementation of a seam that belongs to the component
// it serves.
var unwired []string

// graph is everything buildGraph produced. The two argument sets are what boot
// and the server are built from; the two hooks are what a surface that does
// not exist yet is completed with.
type graph struct {
	// Server is server.New's argument.
	Server server.Deps
	// Boot is boot.New's argument.
	Boot boot.Deps
	// Bind completes the late bindings once the surface exists. It is called
	// immediately after server.New and before anything is served.
	Bind func(srv server.Server)
	// Prime publishes what a client must be able to receive before it has
	// asked for anything — today the editor-global roster. The boot spine
	// calls it after the bindings and before anything is served, and its
	// failure is a BOOT FATAL: a surface that cannot state its opening truth
	// is not serving.
	Prime func(ctx context.Context) error
	// Background are the long-running loops the daemon owns. They start after
	// the bindings, because each of them can push.
	Background []backgroundLoop
	// CloseWatchers ends every session watcher and joins its in-flight sink
	// work. `run` calls it BEFORE closing the state client: a watcher's sinks
	// read that client, and a turn end still being handled when the store
	// closes under it is a refused read on a path that owes no error.
	CloseWatchers func()
	// CloseBanners cancels every desktop banner still awaiting its click and
	// joins them. `run` calls it AFTER the watchers close (no turn end can
	// raise another banner then) and BEFORE the state client closes: a banner
	// reads that client for the workspace's name.
	CloseBanners func()
	// SettleRoster returns once every roster change already queued, posted
	// ones included, has been reported to its sinks (sidebar Resolver.Settle).
	// `run` calls it AFTER the banners close, the last of what changes the
	// roster, and BEFORE CloseRosterWrites: a posted change still being
	// reported when the writers close is written after them, against the
	// closed state client.
	SettleRoster func()
	// CloseRosterWrites writes every roster change still held (rosterWrites)
	// and stops its writers. `run` calls it AFTER the watchers and the
	// banners close, the last of what changes the roster, and BEFORE the
	// state client closes, which the writes are made to.
	CloseRosterWrites func()
	// EndSpentSchedule clears the shutdown schedule this daemon is exiting for
	// (drain.Controller.EndSpentSchedule). `run` calls it once nothing is
	// served and BEFORE the state client closes.
	EndSpentSchedule func(ctx context.Context)
	// DrainQueue is the BOUNDED wait for the prompt queue's own background
	// goroutines — the asynchronous classification verdicts and the background
	// revivals. `run` calls it BEFORE the state client closes, for the reason
	// promptqueue.Queue.Drain states: both read and write that client off their
	// own goroutine.
	DrainQueue func(bound time.Duration) bool
	// DrainStarts is the BOUNDED wait for the session starts that run off a
	// caller's goroutine -- the register's revival of an announced
	// workspace's conversation. It ENDS them first and then joins them, and
	// `run` calls it BEFORE the state client closes, for the same reason
	// DrainQueue is called there: a start reads and writes that client from
	// its own goroutine.
	DrainStarts func(bound time.Duration) bool
	// DrainLandings is the BOUNDED wait for the deploys merge landings
	// started (deploy.Deployer.DrainLandings): `run` calls it before the log
	// surfaces close, so a landing's deploy always records how it ended.
	DrainLandings func(bound time.Duration) bool
	// Notices is the merge queue subscriptions' delivery loop. `run` starts
	// it with the background loops and stops it AFTER the merge drain, not
	// with them: a merge that lands inside the drain reports its landing, and
	// the loop delivers every pending change before it stops.
	Notices *noticeLifetime
	// DrainMerges is the BOUNDED wait for merge runs that have reached their
	// terminal. `run` calls it BEFORE the watchers close and before the state
	// client does: a SIGTERM landing mid-terminal used to close the store
	// under the landing's own stamps, losing merged_at, closed and the lease
	// release to failed transactions. See merge.TerminalDrainBound.
	DrainMerges func(ctx context.Context)
	// StopShims force-stops every shim this daemon supervises and answers how
	// many it stopped. `run` calls it ONLY on a state-root-loss stand-down
	// (standDownShims): an ordinary exit or a handover leaves them for a
	// successor to adopt, and with the root gone nothing ever can.
	StopShims func(ctx context.Context) (int, error)
	// AwaitCreates closes the create gate and waits for every create in
	// flight to finish. The exit calls it once shutdown begins and before it
	// ends any stream, so a create is never cut off by the exit and its
	// outcome still reaches the stream its client watches (creategate).
	AwaitCreates func()
	// SettleBoot ends a FRESH boot once its bring-up has run: every live shim
	// is judged against the installed build, and every owed landing report is
	// paid. A joining successor has none; its takeover does the same.
	SettleBoot func(ctx context.Context)
}

// backgroundLoop is one long-running loop the daemon runs for its whole
// serving lifetime.
type backgroundLoop struct {
	// Name is what a record calls it.
	Name string
	// Run drives it until ctx ends.
	Run func(ctx context.Context) error
}

// run drives one loop and records how it ended. A loop that ends with the
// serving lifetime ended normally; any other end is the daemon losing a
// faculty, which is said out loud rather than passing silently.
func (l backgroundLoop) run(ctx context.Context, log dlog.Logger) {
	err := l.Run(ctx)
	switch {
	case err == nil, ctx.Err() != nil:
		log.Debug(graphOperation, "a background loop ended with the serving lifetime", dlog.Context{
			"loop": l.Name,
		})
	default:
		log.Error(graphOperation, "a background loop ended before the daemon did", dlog.Context{
			"loop": l.Name, "cause": err.Error(),
		})
	}
}

// buildGraph builds the component graph from the resolved process facts.
func buildGraph(ctx context.Context, p process) (*graph, error) {
	log := p.Surfaces.Global()
	verbsRef := &verbsForwarder{}
	if len(unwired) > 0 {
		return nil, fmt.Errorf(
			"zettel: the component graph has %d collaborators with no landed source, and cmd substitutes none:\n  - %s",
			len(unwired), strings.Join(unwired, "\n  - "))
	}

	// THE ADOPTION BOUND IS A TEST KNOB, not a product window: the suite
	// proves that an UNREACHABLE survivor does not wedge the boot, and waiting
	// out the production last resort to observe it would cost every such test
	// ten seconds. A malformed or non-positive value is REFUSED rather than
	// ignored, so a run that set it cannot lie about what bound it measured.
	adoptBound, err := resolveAdoptBound(os.Getenv(envBootAdoptBound))
	if err != nil {
		log.Error(graphOperation, "the boot adoption bound was refused", dlog.Context{
			"cause": err.Error(),
		})
		return nil, err
	}
	// THE START BOUND, on the same contract and for the same reason: the
	// integration suite's subject includes a shim that accepts a start and
	// never answers, and waiting out the production window to observe it would
	// cost that test a minute.
	startBound, err := resolveStartBound(os.Getenv(envStartSessionBound))
	if err != nil {
		log.Error(graphOperation, "the session start bound was refused", dlog.Context{
			"cause": err.Error(),
		})
		return nil, err
	}

	// THE WATCHER-START HOLD (workspace.EnvTestHoldFirstWatcherStart): a test
	// pins the window between a session marked started and its watcher
	// opening, on the same vendor guard as every test-run seam.
	startWatcher, err := workspace.HoldFirstWatcherStartFromEnv(p.Contracts, os.Getenv, sessionwatcher.Start)
	if err != nil {
		log.Error(graphOperation, "the watcher-start hold was refused", dlog.Context{
			"cause": err.Error(),
		})
		return nil, err
	}

	paths, err := resolvePaths(p.Opts)
	if err != nil {
		log.Error(graphOperation, "the checkout's paths could not be resolved", dlog.Context{
			"cause": err.Error(),
		})
		return nil, err
	}
	log.Debug(graphOperation, "resolved the checkout the binary was deployed from", dlog.Context{
		"checkout": paths.Checkout, "shim_main": paths.ShimMain,
		"webapp_dist": paths.WebappDist, "prompts_dir": paths.PromptsDir,
	})

	if err := requireManifest(paths.RequirementsManifest, log); err != nil {
		return nil, err
	}
	gateEmacs, err := gateEmacsDir(paths.RequirementsManifest, runtime.GOOS, paths.Zettel, log)
	if err != nil {
		return nil, err
	}

	colors, err := vocab.LoadRenderColors(paths.VocabDir)
	if err != nil {
		return nil, fmt.Errorf("zettel: load the render colors: %w", err)
	}
	classes, err := vocab.LoadPaintClasses(paths.VocabDir)
	if err != nil {
		return nil, fmt.Errorf("zettel: load the paint classes: %w", err)
	}
	painter, err := paint.New(classes)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the painter: %w", err)
	}

	git, err := gitclient.New(p.Surfaces)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the git client: %w", err)
	}
	// THE OWED WORKTREES ARE MADE ONLY BY THE STATE ROOT'S LAST DAEMON
	// (internal/owedworktrees): a fresh boot has no older daemon, and a
	// joining successor waits until none runs (the rollout controller's
	// elders-gone signal, bound below once the controller exists).
	var lastDaemon func() <-chan struct{}
	owedWorktrees, err := owedworktrees.New(owedworktrees.Deps{
		DB:    p.DB,
		Git:   git,
		Begin: func() <-chan struct{} { return lastDaemon() },
		Bound: workspace.DefaultWorktreeBound,
		Log:   p.Surfaces,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the owed worktrees' maker: %w", err)
	}
	// ONE READING OF THE ROOTS: the resolver routes a workspace to the work
	// account by roots.MultiRepoRoot, and CreateProject makes a work project
	// under the very same value.
	roots := accountRoots(p.Opts, os.Getenv)
	accounts, err := account.New(roots, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the account resolver: %w", err)
	}
	// THE SPEND SERIES LABEL EACH ACCOUNT ROOT BY THIS RESOLVER, set before any
	// session is watched (runtimemetrics.Surface.SetAccountLabeler).
	p.Metrics.SetAccountLabeler(accounts.IsMultiRepo)
	pullOwners, err := pullrefs.OwnersFromEnv(os.Getenv, paths.Home, chesscomWorkRoot(p.Opts.features, p.Opts.multiRepoConfigDir))
	if err != nil {
		log.Error(opPullOwners, "the GitHub owners of the account roots could not be read", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("zettel: read the GitHub owners of the account roots: %w", err)
	}
	log.Info(opPullOwners, "read the GitHub owner of each account root", dlog.Context{"owners": map[string]string(pullOwners)})

	guard := envc.NewVendorGuard(p.Contracts)
	// ONE RESOLVED VENDOR BINARY FOR EVERY HEADLESS CALL. It is recorded at
	// boot because the alternative was invisible: buildJudge used to hand the
	// classifier an empty binary, so every classification refused before it
	// reached the model and nothing said so.
	// EVERY HEADLESS RUN'S VENDOR CALLS ARE COUNTED into the spend series,
	// under no workspace: the daemon's own questions belong to none.
	headlessClient := headless.New(guard, "", func(configDir string, calls []vendorcall.Call) {
		entries := vendorspend.TallyHeadless(calls)
		if err := p.Metrics.ObserveVendorSpend("", configDir, entries); err != nil {
			log.Error(opHeadlessBinary, "a headless run's vendor spend was refused; it is not counted", dlog.Context{
				"config_dir": configDir, "entries": len(entries), "cause": err.Error(),
			})
		}
	})
	log.Info(opHeadlessBinary, "resolved the vendor binary for the daemon's headless calls", dlog.Context{
		"bin":    headlessClient.Bin(),
		"source": headless.BinSource(""),
	})
	// ---- the lifecycle edges, before anything holds the state client ----
	//
	// EVERY CLOSE AND EVERY NEWLY OWNED PULL REQUEST IS AN EDGE: the state
	// client every component below holds is the one whose MarkFinished and
	// SetWorkspaceLink tell the edges (wsedges.ReportingEdges), so no path can
	// close a workspace, or store an owned pull request, untold. Each observer only appends;
	// its loop runs on the notice lifetime, handed the prompt handler built
	// below.
	derivedNotices := workspacenotice.New(workspacenotice.Deps{
		Notices:       p.Metrics,
		FamilyNotices: p.Opts.familyNotices,
		Workspaces:    p.DB,
		Briefs:        merge.BriefsFrom(paths.PromptsDir),
		MintKey:       prompthandler.MintKey,
		Log:           p.Surfaces,
	})
	// THE CONFIGURATION MONITOR tells a workspace, once per feature, that it
	// met a feature the user has not configured. Every site reports through
	// it and never waits; its loop runs on the notice lifetime.
	configMonitor := configmonitor.New(configmonitor.Deps{
		Store:   p.DB,
		Briefs:  merge.BriefsFrom(paths.PromptsDir),
		Notices: p.Metrics,
		MintKey: prompthandler.MintKey,
		Log:     p.Surfaces,
	})
	// THE QUEUE IS BUILT BELOW; its Supersede is bound into holdsRef there.
	holdsRef := &holdsForwarder{}
	judgingRef := &judgingForwarder{}
	followNotices := workspacesubs.New(workspacesubs.Deps{
		Notices:     p.Metrics,
		Subscribers: p.DB,
		Records:     p.DB,
		Holds:       holdsRef,
		Judging:     judgingRef,
		Untold:      p.DB,
		Status:      verbsRef.status,
		Briefs:      merge.BriefsFrom(paths.PromptsDir),
		MintKey:     prompthandler.MintKey,
		Now:         time.Now,
		Log:         p.Surfaces,
	})
	intakeRetirements := workspace.NewIntakeRetirements(verbsRef.retireIntakeAtTurnEnd, log)
	// A STANDING FINISH REQUEST is judged again on every edge that can clear
	// what blocks it, never by polling (workspace.StandingFinishes).
	standingFinishes := workspace.NewStandingFinishes(verbsRef.reconsiderFinishRequest, verbsRef.reconsiderFinishRequests, log)
	// A FINISHED WORKSPACE IS PURGED three days after its finish, by a purger
	// that sleeps until the next one is due and that a finish wakes
	// (workspace.Purger).
	purger := workspace.NewPurger(verbsRef.purgeDue, p.DB.Promoted(), time.Now, log)
	bypassTurnEnds := workspace.NewBypassTurnEnds(verbsRef.letQueueThroughAfterBypassTurn, log)
	// A CREATE HELD FOR ITS REQUESTER'S TURN resumes on these latches, which
	// only the turn-end and close edges release.
	turnEnds := turnlatch.New()
	// A WORKSPACE GATHER follows its targets through the feed's answers (wired
	// below) and resolves a target that closes on its close edge.
	gathers := gather.New(gather.Deps{
		Notices: p.Metrics,
		DB:      p.DB,
		Status:  verbsRef.status,
		Briefs:  merge.BriefsFrom(paths.PromptsDir),
		Clock:   clock.System{},
		Log:     p.Surfaces,
	})
	edges := wsedges.New(derivedNotices, followNotices, intakeRetirements, standingFinishes, purger, bypassTurnEnds, turnEnds, gathers.Edges())
	p.DB = wsedges.ReportingEdges(p.DB, edges, log)

	judge, err := buildJudge(p.Contracts, guard, headlessClient, paths.PromptsDir)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the classifier: %w", err)
	}
	browser, slackTeams, err := buildBrowser(p.Opts.noBrowser, os.Getenv, externalbrowser.DefaultLauncherConfigured(), log)
	if err != nil {
		return nil, err
	}
	// THE ADOPTED-DEATH WITNESS. Without it an adopted shim whose socket is
	// gone is redialed forever: no exit is ever published, so the workspace
	// stays wedged on a process that is not there. The witness reads the
	// workspace's kernel lock through the session fleet — the same probe
	// rollout is handed below — and only a lock that reads FREE is evidence of
	// death. A probe that could NOT TELL surfaces its error, and the client
	// keeps redialing, per the boot rule that a could-not-tell probe is never
	// read as free.
	//
	// The closure is late-bound over `fleet` because the fleet is built BELOW:
	// it needs this supervisor. By the time a shim's link can break, the fleet
	// exists; before then the witness refuses rather than concluding anything.
	var fleet *workspace.Fleet
	// The editor's opens' bring-up reads ownership at run time; it is built
	// with the merge orchestrator, below the opens.
	var ownership workspace.Ownership
	// THE SERVICES' LATCH: every spawn waits until the boot's service step
	// has made the store and the sidecar current (see serviceGate).
	services := newServiceGate()
	// THE STANDALONES' LATCH: the persistent-wifi standing watch waits until
	// the boot's standalone step has ensured the service's socket holder.
	standalones := newServiceGate()
	sidecar := &sidecarStep{}
	supervisor, err := shimclient.NewSupervisor(p.Surfaces,
		shimclient.WithServicesReady(services.Ready()),
		shimclient.WithLockProbe(adoptedDeathWitness(func(workspaceDir string) (sessionlock.State, error) {
			if fleet == nil {
				return sessionlock.StateUnknown, errors.New("the session fleet is not built yet")
			}
			return fleet.ProbeLock(workspaceDir)
		})))
	if err != nil {
		return nil, fmt.Errorf("zettel: build the shim supervisor: %w", err)
	}

	// ---- the five view resolvers ----

	workspaceDir := func(ws ids.WorkspaceID) (string, error) {
		record, err := p.DB.Workspace(ctx, ws)
		if err != nil {
			return "", err
		}
		return record.Dir, nil
	}
	// The metaprompt sentinels are stripped from DRAWN text only; the record
	// keeps the full text. Both the feed resolver and the queue's mirror draw
	// prompt rows, so both take the same one implementation.
	stripSentinels := prompts.SentinelStripper(log)
	// THE IMAGE ORIGIN AND THE RESOLVER ARE ONE WIRING. A path becomes
	// servable only by the feed resolver drawing a record that referenced it,
	// so the registrar the resolver holds IS the origin's own Register: there
	// is no way to serve an image that no conversation carried.
	images, err := imageorigin.New(log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the image origin: %w", err)
	}
	resolveImage, err := feed.PathImageResolver(images.Register, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the image resolver: %w", err)
	}
	// THE OVERLAY OPENS ONLY WHAT THE FEED COULD DRAW: a composer image is
	// resolved by the same resolver, and a drawn image's echo is checked
	// against the same origin.
	imageSources, err := feed.NewImageSources(resolveImage, images.Serves, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the overlay's image sources: %w", err)
	}
	// Zero leaves the resolver's own DefaultMomentaryDwell in force; the flag
	// and its environment knob are what let a caller compress a window whose
	// whole purpose is to be long enough for a person to read.
	// THE VENDOR SERVING AGAIN RELEASES THE PROMPTS a mid-session vendor block
	// held after reconnect (promptqueue/vendorblock.go). The footer is the one
	// accumulation that edge is read from, and the queue it tells is built
	// later, so the edge rides a forwarder bound once the queue exists.
	vendorServes := &vendorServesForwarder{log: log}
	// THE USAGE LINE IS THE ACCOUNT'S AND OUTLIVES THE DAEMON (owner ruling,
	// 2026-10-06): the last figures kept per account root are drawn from the
	// first view, and every change is kept again.
	usages, err := p.DB.AccountUsages(ctx)
	if err != nil {
		return nil, fmt.Errorf("zettel: read the kept account usage: %w", err)
	}
	// THE ROSTER PROJECTS THE FOOTER'S STATUS, so the footer tells it each
	// status edge. The roster is built after the footer (it takes the footer
	// as its status source), so the edge rides a forwarder bound once it is.
	statusChanged := &statusChangedForwarder{log: log}
	shimHolds := &shimHoldForwarder{log: log}
	// A DEPLOY'S EDGES REACH THE DEPLOY MEDIATION: its start owes a
	// deploy check, and its end (here or in a successor) runs the rounds. Every
	// main turn's spend reaches it too, which meters the lead's turns.
	deployCheck := &deployCheckHook{ctx: ctx, now: time.Now, log: log}
	// A DEATH THE BOOT REAPED (process.Died, recorded by run) owes the merge
	// queue lead its check, once this daemon's serving settles, unless every
	// one of them died with the host (readPredecessorDeath).
	if anyCrash(p.Died) {
		deployCheck.deathReaped()
	}
	// THE LID-CLOSED QUIET STATE STOPS EVERY VIEW NOBODY CAN SEE (viewquiet):
	// one gate, moved by the persistent-wifi controller, followed by the four
	// view resolvers and the held-page table.
	viewGate := viewquiet.New(p.Metrics)
	// THE PHONE HOTSPOT SLOWS THE DAEMON'S OWN BACKGROUND NETWORK WORK
	// (hotspotpace): one pace, moved by the persistent-wifi standing,
	// followed by each paced job.
	hotspot := hotspotpace.New(log)
	footerOpts := []footer.Option{
		footer.WithQuiet(viewGate),
		footer.WithVendorServes(vendorServes.VendorServes),
		footer.WithStatusChanged(statusChanged.StatusChanged),
		footer.WithAccountUsages(usages),
		footer.WithAccountUsageSink(accountUsageSink(p.DB)),
		footer.WithTurnSpent(deployCheck.turnSpent),
	}
	if p.Opts.footerMomentaryDwell > 0 {
		footerOpts = append(footerOpts, footer.WithMomentaryDwell(p.Opts.footerMomentaryDwell))
	}
	footerOpts = append(footerOpts, footer.WithWorkspaceDir(workspaceDir))
	footerResolver, err := footer.New(colors, p.Surfaces, footerOpts...)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the footer resolver: %w", err)
	}
	// EVERY LOG SITE THAT FIRES IS TALLIED PER DEPLOY (internal/logsites):
	// before every removal of log files, at each deploy's start, and before
	// every window ListLogSites answers.
	logSites := logsites.New(logsites.Options{
		Store: p.DB, Log: log, PassBound: logsites.PassBound,
		Dirs: []logsites.Dir{logsites.StateLogs(p.Layout.LogsDir()), logsites.CacheLogs(paths.Zettel.Log())},
	})
	p.Surfaces.BindBeforePrune(func(reason string) {
		// A failed pass is recorded by Pass; the removal it precedes goes on.
		_, _ = logSites.Pass(ctx, reason)
	})
	deployBegan := func() {
		// THE DEPLOY'S MEDIATIONS ARE OWED AT ITS TALLY START, a boundary
		// the tally splits its rows at. A deploy the tally could not record
		// (recorded at ERROR) is owed at now: a span ending there is read
		// widened, and says so.
		at, recorded := logSites.DeployBegan(ctx, inflight.Go)
		deployCheck.began(deployStartedAt(at, recorded, time.Now))
	}
	deployEdges := deployprogress.NewEdges(footerResolver, deployBegan, deployCheck.ended)
	// THE TOPBAR IS BUILT BEFORE THE FEED, which raises onto its warning chip
	// every row it cannot place, and before the fault hook, which raises the
	// faults the topbar carries (a failed deploy) onto every strip.
	// THE CONTROLS OUTLIVE THE SHIM: the topbar keeps them in wsm (layout 89).
	topbarResolver, err := topbar.New(colors, p.Surfaces, topbar.WithSelectionStore(p.DB), topbar.WithQuiet(viewGate), topbar.WithWorkspaceDir(workspaceDir))
	if err != nil {
		return nil, fmt.Errorf("zettel: build the topbar resolver: %w", err)
	}

	// EVERY FAULT REACHES THE FOOTER (the owner's ruling of 2026-09-13). The
	// footer learns about faults from the ONE place faults are written —
	// the state client every raise site shares — rather than from plumbing
	// beside each raise, which is how three fault kinds came to have a footer
	// path and sixteen did not. Every collaborator built below takes the
	// decorated client, so a fault opened anywhere lands on the strip. The
	// loud faults (health.FaultLoudLine) reach every Emacs as the standing
	// loud faults on its WatchDaemon stream through the same hook (owner
	// request, 2026-09-28): the set is built here, before the hook and the
	// server, so no open can precede it.
	loudFaults := health.NewLoudFaults(log)
	// THE SESSIONS' FACTS the keeper and the drain mirror for the census
	// built once the fleet exists (sessionwhy). They only measure.
	sessionWhy := sessionwhy.NewTable()
	var sessionsCensus sessionwhy.Census
	// THE ROSTER IS BUILT BEFORE THE HOOK because it is one of the hook's
	// surfaces: the network fault reaches it through the same door as the
	// footer. It raises no fault itself, so it needs no decorated client.
	// THE ROSTER'S LAST TURN RESULT IS DURABLE: a daemon that did not see a
	// workspace's turn end draws its row as it stood, not `ready`. SO IS THE
	// INSTANT ITS STATUS LAST CHANGED: a restart still ranks the row by it.
	// ITS WRITES ARE MADE OFF ITS CALLERS (rosterWrites): no roster caller
	// waits on the state database's one connection.
	// SO IS EVERY WORKSPACE'S VISIBILITY: a boot and a deploy read it before
	// they allocate anything (wsm.Workspace.Visibility).
	// THE PAGES EMACS'S WEB VIEW HOLDS, as it reports them (ReportPageState):
	// the loaded-pages gauge and the sidebar's count both read this table.
	heldPages := pageheld.New(p.Metrics, log, pageheld.WithQuiet(viewGate),
		pageheld.WithOtherDaemons(func() ([]string, error) {
			return daemonaddr.RunningOthers(p.Layout.DaemonAddr(), string(p.Instance))
		}))
	rosterDurable := newRosterWrites(rosterResults(p.DB, p.Surfaces.Global()), rosterViewed(p.DB, p.Surfaces.Global()),
		rosterStatusChanges(p.DB, p.Surfaces.Global()),
		rosterVisibility(p.DB, p.Surfaces.Global()))
	// THE CHILDREN TRACKER draws into the feed resolver built below, so the
	// roster reaches it late-bound (childrenForwarder).
	childrenRef := &childrenForwarder{}
	sidebarResolver, err := sidebar.New(colors, p.Surfaces, footerResolver,
		sidebar.WithRegistrySink(childrenRef.SetRegistry),
		sidebar.WithMarkSink(childrenRef.SetMark),
		sidebar.WithResultSink(rosterDurable.ResultSink()),
		sidebar.WithViewedSink(rosterDurable.ViewedSink()),
		sidebar.WithStatusChangeSink(rosterDurable.StatusChangeSink()),
		sidebar.WithVisibilitySink(rosterDurable.VisibilitySink()),
		// THE SHIM HOLD REACHES THE CACHE KEEPER, built after the roster, so
		// late-bound (shimHoldForwarder).
		sidebar.WithShimHoldSink(shimHolds.ShimHoldChanged),
		sidebar.WithVisibilityTelemetry(p.Metrics),
		sidebar.WithQuiet(viewGate))
	if err != nil {
		return nil, fmt.Errorf("zettel: build the sidebar resolver: %w", err)
	}
	statusChanged.bind(sidebarResolver)
	// POSTED: the topbar states a context fill under its own lock, which
	// must never wait on the roster's render (sidebar combine.go).
	topbarResolver.BindContextFill(sidebarResolver.Posting().SetContextFill)
	// ONE BRING-UP, ONE CALL, BOTH SURFACES. The roster draws a bring-up as
	// its availability and the footer as the bring-up window of a route never
	// seen (ladder.AwaitingBringUp), which the roster then projects; telling
	// them from one closure keeps the two from standing on different facts.
	bringingUp := onBothStatusSurfaces(footerResolver.SetBringingUp, sidebarResolver.SetBringingUp)
	// A RELAUNCH'S REPLACEMENT IS ONE FACT ON BOTH SURFACES too: the footer
	// draws no fault for the stood-down link, and the roster, which projects
	// the footer, keeps the session live.
	replacing := onBothStatusSurfaces(footerResolver.SetReplacing, sidebarResolver.SetReplacing)
	faultSurfaces := newFaultSurfaces(footerResolver, sidebarResolver, loudFaults)
	// THE NETWORK'S STATE HANGS OFF THE SAME DOOR: a shim's network fault
	// opening and closing is what says the network is down and restored
	// (netstate), beside the daemon's own evidence.
	network := netstate.New(ctx, netstate.Deps{
		Log:   log,
		Probe: netstate.NewHTTPProber(guard, os.Getenv, log),
		After: time.After,
		Now:   time.Now,
	})
	p.DB = health.ObserveFaults(p.DB, faultSinks{faultSurfaces, network}, p.Surfaces)

	// THE LOCK STALL WATCHDOG is built before every component whose hot lock
	// it watches (the feed, the session watchers, the prompt queue), and it
	// runs as a background loop. A wedged lock is otherwise invisible until
	// Emacs's unary timeout, and its evidence dies with the SIGQUIT that finds
	// it (daemon/AGENTS.md "The lock stall watchdog").
	stalls, err := lockwatch.New(lockwatch.Deps{Log: log})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the lock stall watchdog: %w", err)
	}

	// THE FEED RESOLVER IS BUILT AFTER THE DECORATION, and that ordering is the
	// wiring. It raises the `final_answer_unresolved` fault when a turn concludes
	// with no green answer standing, and it must raise it into the SAME state
	// client every other site raises into — the decorated one — or the fault
	// would be recorded and reach no footer.
	// THE REVEAL PACER is loaded before the feed it paces, from the windows
	// of streamed-burst gaps an earlier daemon recorded, so a restart keeps
	// pacing a model's type-out from its first response.
	pacer, err := revealpace.Load(ctx, p.DB, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: load the reveal pacer: %w", err)
	}

	scripts, err := scriptrunner.New(log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the script runner: %w", err)
	}

	// THE CHESS BOARDS are built before the feed that draws them: a board's
	// body is the chess board service's state for it, and a change to it
	// re-publishes the board's row (the chess_boards loop below). The service
	// (cmd/zettel-chessboard) builds, starts and calls the CEE CLI's
	// widget backend; the daemon only passes the boards through.
	home, err := os.UserHomeDir()
	if err != nil {
		return nil, fmt.Errorf("zettel: resolve the home directory: %w", err)
	}
	chessBoards, err := buildChessBoards(ctx, p.Opts.features, p.Opts.chessboardSocket, log)
	if err != nil {
		return nil, err
	}

	// THE SESSIONS' SLASH-COMMAND CATALOGS, as the Emacs composer completes
	// from them and the feed marks them in user prompts. Fed by the fleet's
	// watchers and read by ListSlashCommands and the feed resolver.
	slashCommands := commandcatalog.New()

	// THE USER'S SLACK CHANNELS, as the Emacs composer completes them after a
	// `#`, read through gns, and the GNS sign-in kept alive for them: built
	// only while the Slack features are on (buildSlack).
	gnsRenewer, slackChannels, err := buildSlack(ctx, slackParams{
		On:      p.Opts.features,
		Mocked:  p.Contracts.Fake() || p.Contracts.ForbidVendorCalls() || fakeShims(),
		Browser: browser, Scripts: scripts, Home: home,
		WorkEmail: func(ctx context.Context) (string, error) {
			work, err := accounts.Read(ctx, p.Opts.multiRepoConfigDir)
			return work.Email, err
		},
		Log: log,
	})
	if err != nil {
		return nil, err
	}

	// THE COMPOSER MENTIONS: the commands and workspaces each workspace's own
	// final responses mentioned, which order the Emacs composer's completions.
	// Fed by the feed resolver as it records every answer, kept durably, and
	// served to Emacs on the host stream. A response's words are matched
	// against the workspaces the roster holds open when it is read.
	mentions, err := composermentions.New(ctx, composermentions.Deps{
		Store: p.DB,
		WorkspaceNames: func() []string {
			push, _ := sidebarResolver.Topic().Latest()
			return composermentions.RosterNames(push.GetWorkspaces())
		},
		Log: log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the composer mentions: %w", err)
	}

	// THE COMPOSER SELECTIONS: every candidate the reader took from a
	// composer's completion, which orders the Emacs composer's completions
	// (the most recently taken first). Reported by Emacs, kept durably, and
	// served to Emacs on every host stream.
	selections, err := composerselections.New(ctx, composerselections.Deps{Store: p.DB, Now: time.Now, Log: log})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the composer selections: %w", err)
	}

	// EVERY HEADLESS CALL ABOUT A WORKSPACE runs under that workspace's
	// account root (the reader's choice, else its directory's routing): the
	// chat's abbreviations, the topbar's titles and the turn banners'
	// summaries.
	configDirs := account.WorkspaceRoots{Read: func(ctx context.Context, ws ids.WorkspaceID) (account.WorkspaceAccount, error) {
		record, err := p.DB.Workspace(ctx, ws)
		if err != nil {
			return account.WorkspaceAccount{}, err
		}
		// A workspace with no session row has no choice recorded, so the
		// routing decides.
		session, _, err := p.DB.Session(ctx, ws)
		if err != nil {
			return account.WorkspaceAccount{}, err
		}
		return account.WorkspaceAccount{Dir: record.Dir, SelectedConfigDir: session.SelectedConfigDir}, nil
	}, Accounts: accounts}

	// THE CHAT SERVICE: each learn chat thread's view, fed by the feed's
	// answers below, and the recording of those answers in learn.
	chatService := chat.New(chat.Deps{
		Learn:   learnclient.New(p.Opts.learnSocket),
		Turns:   p.DB,
		Context: ctx,
		// A THREAD IS NAMED after its first question by the workspace verbs,
		// built below and reached through their forwarder.
		Name: func(ctx context.Context, ws ids.WorkspaceID, name string) error {
			verbs, err := verbsRef.bound("naming a chat thread")
			if err != nil {
				return err
			}
			return verbs.NameThread(ctx, ws, name)
		},
		// A LONG QUESTION IS ABBREVIATED for the outline by a headless call.
		Abbreviator: chat.HeadlessAbbreviator{Headless: headlessClient, ConfigDirs: configDirs, PromptsDir: paths.PromptsDir},
		// THE OUTLINE IS THE ROSTER'S to draw, under the current thread's row.
		Outline: sidebarResolver.SetThreadOutline,
		// A THREAD'S RECORDS GO TO ITS OWN SINK, as every workspace's do; a
		// workspace the registry cannot name is recorded centrally, with the
		// failed read beside it.
		Log: func(ws ids.WorkspaceID) dlog.Logger {
			dir, err := workspaceDir(ws)
			if err != nil {
				log.Error(graphOperation, "the chat service could not resolve a workspace's directory for its records", dlog.Context{
					"workspace": string(ws), "cause": err.Error(),
				})
				return log.With(dlog.Context{"workspace": string(ws)})
			}
			return p.Surfaces.WorkspaceOrCentral(dir).With(dlog.Context{"workspace": string(ws)})
		},
	})

	history := &historyForwarder{}
	deliveries := &deliveryForwarder{}
	feedResolver, err := feed.New(feed.Deps{
		Log:      p.Surfaces,
		Instance: p.Instance,
		Quiet:    viewGate,
		// A LEARN CHAT THREAD LEARNS ITS ANSWERS from the feed, which folds
		// them, and a WORKSPACE GATHER follows its prompts' folds and answers
		// there (feed.AnswerSink).
		Answers: feed.AnswerSinks{chatService, gathers},
		// HISTORY IS READ ONLY ON A READER'S REQUEST, from the workspace's
		// shim, through the fleet built below (forward.go).
		History: history,
		// A CROSS-SESSION MESSAGE'S OTHER END is read through the same fleet,
		// and named by the workspace's own display name, which a purged
		// workspace's record keeps after it goes (wsm.DB.WorkspaceName).
		PeerDeliveries: history,
		VendorTasks:    history,
		WorkspaceName: func(id ids.WorkspaceID) (string, error) {
			return p.DB.WorkspaceName(context.Background(), id)
		},
		Stalls:         stalls,
		WorkspaceDir:   workspaceDir,
		Painter:        painter,
		StripSentinels: stripSentinels,
		// An image reference is turned into a source on the daemon's own
		// image origin (`path`) or answered verbatim (`url`); an unset arm
		// is refused loudly rather than drawn as an empty src.
		ResolveImage: resolveImage,
		// A REPLAYED TURN WHOSE PAGE CARRIES NO TERMINAL is ended from its
		// durable close, the record the prompt queue's door wrote.
		TurnCloses:    p.DB.TurnCloses,
		TurnAddresses: p.DB.TurnAddresses,
		TurnSenders:   p.DB.TurnSenders,
		// A TURN AN EARLIER DAEMON OPENED is drawn live from its record.
		OpenTurns: p.DB.OpenTurns,
		// A MERGE'S BUBBLE is drawn again by a new daemon from this record.
		DurableRows: p.DB,
		Faults:      p.DB,
		// A ROLLED-BACK TURN STAYS ROLLED BACK across a restart.
		RolledBack: p.DB,
		SignedIn:   p.DB,
		// A CONNECTION FAILURE THE NETWORK ANSWERED stays answered too.
		Reconnected:    p.DB,
		PullReferences: p.DB,
		Configuration:  configMonitor,
		// A `#<channel-name>` OF A WORKSPACE'S TEXT links to the channel on
		// the one Slack team whose links open in the Slack app.
		SlackChannels:  slackChannels,
		SlackSubdomain: slackChannelSubdomain(slackTeams, log),
		// A WEB LINK A RESPONSE NAMES becomes a reference link of its workspace.
		ResponseLinks: verbsRef,
		// Zero leaves the resolver's own DefaultTailRetention in force; the
		// flag and its environment knob are what make token_expired reachable.
		TailRetention: p.Opts.feedTailRetention,
		// THE FOOTER'S JUMP ROWS NAME THE ENTRY THE FEED DREW, on the feed that
		// draws it: a subagent of a subagent lands on its parent's sub-feed,
		// and only the feed knows that. Called under the feed's lock; the
		// footer never calls back into the feed (the fault path above already
		// takes the same feed-then-footer order).
		EntryPlaced: footerResolver.OnEntryPlaced,
		// THE REVEAL WINDOW on the main agent's live bubbles, measured from the
		// gaps between the bursts their streamed fragments arrive in.
		Pacing: pacer,
		// A CHESS BOARD's body is the board state's.
		ChessBoards: chessBoards,
		// A USER PROMPT'S KNOWN COMMANDS are the standing catalog's.
		Commands: slashCommands.Catalog,
		// A SKILL LINK'S DESTINATION is spelled from the home directory, as
		// every file link is.
		Home: paths.Home,
		// EVERY RECORDED ANSWER'S MENTIONS order the composer's completions.
		AnswerSettled: mentions.Answered,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the feed resolver: %w", err)
	}
	faultSurfaces.attachFeed(feedResolver)
	childrenRef.bind(children.New(children.Deps{
		Feed: feedResolver, Footer: footerResolver, Topbar: topbarResolver,
		Now: time.Now, Log: log,
	}))
	// THE SUBSCRIPTIONS PANEL LISTS THE WORKSPACES EACH WORKSPACE IS SUBSCRIBED
	// TO: the stored subscriptions are handed to the tracker once here, and
	// followingsDB hands it each one the daemon's server takes or ends.
	storedSubscriptions, err := p.DB.WorkspaceSubscriptions(ctx)
	if err != nil {
		return nil, fmt.Errorf("zettel: read the stored workspace subscriptions: %w", err)
	}
	childrenRef.tracker().SetFollowings(storedSubscriptions)
	// A WORKSPACE'S SHARED COLUMNS reach its parent's footer row and its
	// roster row OFF THE TOPBAR'S LOCK: the topbar tells its sinks under that
	// lock, and the tracker calls back into the topbar (SetClosedChildren), so
	// the sink only submits and both take each workspace's latest columns on
	// the writer's own goroutine. The lock order cannot invert.
	columns := columnsFan{children: childrenRef.SetSharedColumns, title: sidebarResolver.SetTitle}
	sharedColumns := latestwrite.New(columns.SetSharedColumns,
		func(_, next topbar.SharedColumns) topbar.SharedColumns { return next })
	topbarResolver.BindSharedColumns(sharedColumns.Submit)

	// ---- the forwarders, and the fleet they let exist first ----

	pushes := &serverForwarder{}
	relay := &relayForwarder{}

	var queue promptqueue.Service
	healthRef := &healthForwarder{}
	rolloutRef := &rolloutForwarder{}
	lifecycle := &lifecycleSink{verbs: verbsRef, relay: relay, health: healthRef, builds: rolloutRef, sessions: p.DB, deployCheck: deployCheck, standingFinishes: standingFinishes, log: log}

	// THE INSTALLED SHIM BUNDLE, guarded: a spawn holds it from the hash it
	// stamps the shim with until the shim has answered, and a deploy replaces
	// it only while no spawn holds it. SHIM_BUILD_SHA answers only while no
	// bundle is installed (every harness runs a fake shim with no bundle).
	shimBundle := buildid.NewShimBundle(paths.ShimMain, os.Getenv(buildid.EnvShimBuild))

	// THE WORKSPACE SUMMARIES' KEEPER rides the fleet's own session-watch
	// sinks (a /clear drops the summary), so it is built before the fleet. It
	// draws each summary in the topbar and reads the note asking a workspace
	// for one from the prompt corpus. Each workspace's activity is
	// stored for the status reads and drawn on the settled footer.
	summaries := wssummary.New(wssummary.Deps{
		Store:      p.DB,
		Topbar:     summaryFan{topbar: topbarResolver, children: childrenRef},
		Footer:     footerResolver,
		PromptsDir: paths.PromptsDir,
		Log:        log,
	})

	// THE EDITOR'S OPENS (internal/opentabs) are told every bring-up step the
	// fleet takes, so they are built first. AN OPEN STARTS NO SHIM (owner
	// ruling, 2026-10-28): it answers once the conversation is read from the
	// store and the page drew; a prompt brings the shim up.
	opens, err := opentabs.New(opentabs.Deps{
		Opening:          sidebarResolver.SetOpening,
		ReadConversation: feedResolver.ReadNewest,
		Row:              sidebarResolver.Row,
		Thread:           sidebarResolver.Thread,
		Now:              time.Now,
		Log:              log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the editor's opens: %w", err)
	}

	// THE SESSIONS' OPEN ASKS, as the merge queue reads them. Built before the
	// fleet, whose watchers report every ask edge into it, and handed to the
	// merge orchestrator built below.
	mergeAsks := merge.NewAsks()
	// THE COLD GATE KEEPS A QUEUED MERGE AT ITS PLACE, SKIPPED (owner ruling,
	// 2026-11-11). The fleet is built before the merge orchestrator, so the
	// gate's edges reach it once it exists.
	var coldGates merge.Orchestrator

	// THE BACKLOGGED WORKSPACES' CACHE KEEPER, fed by the fleet's watchers (a held
	// shim's projected lapse), the lifecycle sink (a session coming up) and
	// the verbs (a hide or a show). It is built before the fleet and the drain
	// controller it drives, so it reaches both late-bound: every edge it takes
	// is applied by its Run loop, which starts once the graph is built.
	var drainController drain.Controller
	// THE SAME CUTOFF THE IDLE SWEEP RESOLVES (drain.New): the keeper sends
	// no beat a session will not live to need.
	idleCutoff, err := drain.ResolveIdleCutoff(p.Opts.idleCutoff)
	if err != nil {
		return nil, fmt.Errorf("zettel: resolve the idle cutoff for the cache keeper: %w", err)
	}
	keepaliveInterval, err := cachelapse.IntervalFromEnv(p.Contracts, os.Getenv)
	if err != nil {
		return nil, fmt.Errorf("zettel: resolve the keep-alive interval: %w", err)
	}
	smallContext, err := cachelapse.SmallContextFromEnv(p.Contracts, os.Getenv)
	if err != nil {
		return nil, fmt.Errorf("zettel: resolve the small context line for the cache keeper: %w", err)
	}
	// EACH WORKSPACE'S ONE SESSION LIFECYCLE (owner ruling, 2026-11-27):
	// ordinary (parks, gates) or remote (neither), decided from its standing.
	lifecycles := newLifecycleRegistry(p.DB, func() *workspace.Fleet { return fleet }, p.Surfaces.Global())
	cacheKeeper, err := cachelapse.New(cachelapse.Deps{
		DB:         p.DB,
		Lifecycles: lifecycles,
		Why:        sessionWhy,
		Shim:       func(ws ids.WorkspaceID) (cachelapse.Keepalives, bool) { return fleet.Keepalives(ws) },
		// LATE-BOUND like its neighbours: a method value here would bind the
		// nil fleet this keeper is built before, and the first parked beat
		// would dereference it (the 2026-11-11 boot loop).
		Parked:        lateParkedKeepalive(p.Surfaces.Global(), func() (parkedKeepaliver, bool) { return fleet, fleet != nil }),
		ColdGate:      func(ws ids.WorkspaceID) (*conversationv1.SessionCold, bool) { return fleet.StandingColdGate(ws) },
		ContextTokens: topbarResolver.ContextTokens,
		SmallContext:  smallContext,
		Hold:          sidebarResolver.ShimHold,
		StandDowns: standDownsFunc(func(ws ids.WorkspaceID, trigger drain.WithheldTrigger) {
			drainController.StandDownWithheld(ws, trigger)
		}),
		PublishRegistry: verbsRef.republishRoster("a backlogged workspace's cache lapse moved"),
		IdleCutoff:      idleCutoff,
		Interval:        keepaliveInterval,
		CycleDown: func(ws ids.WorkspaceID, beat time.Time, done func(drain.CycleOutcome)) {
			drainController.CycleDownThen(ws, beat, done)
		},
		ColdDown:  func(ws ids.WorkspaceID, since time.Time, atGate bool) { drainController.ColdDown(ws, since, atGate) },
		VisitDown: func(ws ids.WorkspaceID, since time.Time) { drainController.VisitDown(ws, since) },
		IdleDown:  func(ws ids.WorkspaceID, since time.Time) { drainController.IdleDown(ws, since) },
		// A RESTORE IS THE FLEET'S OWN DETACHED START, which the session's
		// bring-up retires the park's terminal under; the views' park is
		// lifted once it is back, as a revival lifts it.
		Restore: func(ws ids.WorkspaceID, done func(error)) {
			fleet.StartDetached(ws, shimlife.StartKeepalive, func(err error) {
				if err == nil {
					footerResolver.SetParked(ws, false)
					topbarResolver.SetParked(ws, false)
				}
				done(err)
			})
		},
		HandedOver: workspace.HandedOver,
		Clock:      clock.System{},
		Log:        p.Surfaces,
		// Every beat, lapse and cold gate lands in the metrics surface.
		Telemetry: p.Metrics,
		// THE PARK'S NEXT KEEP-ALIVE: both session-scoped views hold it for
		// every workspace, so a park raised at any moment carries the
		// current one (wsm.Park).
		NextKeepalive: func(ws ids.WorkspaceID, next time.Time) {
			footerResolver.SetNextKeepalive(ws, next)
			topbarResolver.SetNextKeepalive(ws, next)
		},
		Stat: os.Stat,
		// THE OBSERVED STATE CLIENT, so every undelivered keep-alive's fault
		// reaches the footer (health.ObserveFaults above).
		Faults: p.DB,
		// THE SPEND SERIES' OWN FIGURES, which a keep-alive run's spend is read
		// from (cachelapse runspend.go); the off surface answers none.
		KeepaliveSpent: p.Metrics.KeepaliveSpent,
		// THE NETWORK'S STANDING OUTAGE: a keep-alive unanswered while one
		// stands is recorded as the network's doing (cachelapse answer.go).
		NetworkStanding: network.Standing,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the cache keeper: %w", err)
	}
	lifecycle.caches = cacheKeeper
	shimHolds.bind(cacheKeeper)
	// A LONG OUTAGE PULLS THE NEAR KEEP-ALIVES FORWARD (cachelapse.outage.go):
	// the restore edge tells the keeper how long the network was down.
	network.OnRestored(func(outage netstate.Outage) { cacheKeeper.NetworkRestored(outage) })
	// THE DAEMON POSTS EVERY DESKTOP BANNER. Emacs's focus rides its
	// WatchDaemon stream (server.Deps.Focus) and decides each one; a click is
	// relayed to the host stream through the server, bound late. On macOS the
	// launcher (Zettel.app) posts every banner, handed to it on its own
	// socket, which outlives this daemon.
	selfExe, err := os.Executable()
	if err != nil {
		return nil, fmt.Errorf("zettel: resolve this daemon's own binary: %w", err)
	}
	focus := desktopnotify.NewFocus(log)
	launcher := desktopnotify.NewLauncher(p.Opts.launcherSocket, desktopnotify.LauncherPostBound, log)
	backend, backendErr := resolveBannerBackend(log, launcher)
	chime, chimeErr := resolveChime(log)
	clicks := &clickForwarder{}
	// A MADE BANNER IS READ ALOUD with persistent wifi mode on and a private
	// listening device as the audio output; the controller's standing is bound below.
	wifiStanding := &wifiStandingForwarder{}
	notifier := desktopnotify.New(desktopnotify.Deps{
		Focus: focus, Backend: backend, BackendErr: backendErr,
		Chime: chime, ChimeErr: chimeErr, Speech: buildSpeech(wifiStanding, selfExe),
		Clicks: clicks, Workspaces: bannerWorkspaces{db: p.DB}, Configuration: configMonitor, Log: log,
	})
	// EVERY CLOSE AND FORGET LETS GO OF THE WORKSPACE'S HELD BANNER
	// (desktopnotify.DropBannersOnEnd), so a later focus gain never claims a
	// banner for a workspace that is gone.
	p.DB = desktopnotify.DropBannersOnEnd(p.DB, notifier)
	// EVERY CLOSE AND REOPEN RECONCILES THE CADENCE (cachelapse.ObserveClosures):
	// a closed workspace's session gets one last keep-alive round and is then
	// left to lapse. Every component built from here on writes through it; the
	// ones built above never close or reopen a workspace.
	p.DB = cachelapse.ObserveClosures(p.DB, cacheKeeper)
	// EVERY MERGE LEAVING ITS QUEUE REACHES THE KEEPER TOO
	// (cachelapse.ObserveMergeQueues): a hidden merge workspace whose merge
	// left every queue runs nothing, and its session is stood down.
	p.DB = cachelapse.ObserveMergeQueues(p.DB, cacheKeeper)

	// THE ONE CAP ON VENDOR STARTS IN FLIGHT, shared by the fleet's starts and
	// the prompt queue's shim restarts (startslots): a restart takes its slot
	// before it stands its old shim down, and its resume is answered from it.
	startSlots := startslots.New(startslots.DefaultSize())

	// THE ONE WATCHER OF THE OPERATING SYSTEM'S NETWORK EVENTS (netwatch): a
	// reconnect cuts short every wait on the network, the fleet's offline
	// vendor-start backoff and every shim's probe beat. Under the mocked
	// vendor it hears nothing, so a suite's daemon never reacts to the
	// host's real network.
	openNetworkEvents := netwatch.OpenSystem
	if p.Contracts.Fake() || fakeShims() {
		openNetworkEvents = netwatch.Silent
	}
	networkWatch, err := netwatch.New(openNetworkEvents, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the network watcher: %w", err)
	}
	// THE HOST'S STALLS are measured from the daemon's start, so a network
	// change's bound that runs out as the host resumes from a stall is
	// recorded as the stall's, not as a wedged shim (internal/hoststall).
	hostStalls := hoststall.New(hoststall.Period, time.Now)

	fleet, err = workspace.NewFleet(workspace.FleetDeps{
		OwedWorktrees: owedWorktrees,
		Features:      p.Opts.features,
		Network:       network,
		// THE STORE'S READ-ONLY FACE, dialled beside the store socket every
		// shim is handed: the daemon reads every workspace's history there,
		// and never writes the store.
		StoreHistory: storereader.New(p.Opts.storeSocket),
		// Every shim start and deliberate stand-down lands in the metrics
		// surface, by its cause or reason.
		ShimLife:       p.Metrics,
		HostStalls:     hostStalls,
		NetworkChanged: networkWatch.Changed,
		// THE SERVING STANDING is read late-bound: ownership is built with
		// the merge orchestrator, below, and no bring-up runs before it is.
		Standing: func(ctx context.Context, ws ids.WorkspaceID) (workspace.Standing, error) {
			return ownership.Standing(ctx, ws)
		},
		// A WORKSPACE WITH NO RECORDED BOOK takes the one its shim persisted.
		PersistedBook: func(dir string) (string, bool, error) { return shimidentity.Book(p.Layout.ShimDir(), dir) },
		StartSlots:    startSlots,
		PublishHost:   relay.PublishHostWorkspace,
		// THE WEBHOST DRAWS THE SHOWN WORKSPACE'S GATE from the roster, so the
		// gate is on screen while the workspace's page is still loading.
		GateDock: sidebarResolver.SetColdGate,
		DB:       p.DB,
		Instance: p.Instance,
		InstanceRunning: func(instance ids.InstanceID) (bool, error) {
			return daemonaddr.Alive(p.Layout.DaemonAddr(), string(instance))
		},
		Accounts:   accounts,
		Supervisor: supervisor,
		Sinks: sessionwatcher.Sinks{
			Feed: feedResolver,
			// A TURN THE VENDOR REJECTED FOR THE CREDENTIAL opens the login
			// by itself (signInSensingFooter).
			Footer: signInSensingFooter{FooterSink: footerResolver, topbar: topbarResolver},
			Topbar: topbarResolver,
			// THE ROSTER IS TOLD THROUGH ITS POSTING VIEW: a watcher tells it
			// under a lock of its own, which must never wait on a render
			// (sidebar combine.go's lock order).
			Sidebar:    sidebarResolver.Posting(),
			Holds:      feedResolver,
			Lifecycle:  lifecycle,
			Summary:    summaries,
			Merge:      mergeAsks,
			Commands:   slashCommands,
			CacheLapse: cacheKeeper,
			Asks:       edges,
			Stalls:     stalls,
			// The shim's measurements frames land in the metrics surface.
			Measurements: p.Metrics,
			Clock:        clock.System{},
		},
		Feed:         feedResolver,
		Footer:       footerResolver,
		Topbar:       topbarResolver,
		BringUps:     bringingUp,
		VendorStarts: sidebarResolver.SetVendorStart,
		// EVERY BRING-UP'S STEPS reach the editor's opens and the held
		// section, whose prompts read "after loading" while a shim loads.
		Steps: func(ws ids.WorkspaceID, step opentabs.Step) {
			opens.Step(ws, step)
			shimLoading(feedResolver, sidebarResolver, ws, step)
		},
		SessionsUp: lifecycle.SessionUp,
		// THE GATE'S EDGES REACH THE MERGE QUEUE, which applies them in order
		// off the bring-up's goroutine: the merge put back at its place may
		// itself be what is bringing the session up (its repair's
		// ensureSession), and putting it back waits for that run to stop.
		// A BACKLOGGED OR CLOSED WORKSPACE PARKED AT ITS GATE takes the gate's
		// lapse (cachelapse.Keeper.ColdGateRaised).
		// A WORKSPACE TURNED TO REMOTE CONTROL AT A STANDING GATE has the gate
		// answered by a compaction, through the verb the editor's answer takes.
		AnswerColdGate: verbsRef.answerColdGate,
		Lifecycles:     lifecycles,
		ColdGateRaised: coldGateRaiseSinks{
			cache:     cacheKeeper.ColdGateRaised,
			holds:     lifecycle.OnColdGateChanged,
			followers: edges.ColdGated,
			queue: func() coldGateQueue {
				if coldGates == nil {
					return nil
				}
				return coldGates
			},
			answerDeployCheck: verbsRef.answerDeployCheckColdGate,
			detach:            detachInflight,
			log:               log,
		}.raised,
		ColdGateRetired: func(ws ids.WorkspaceID) {
			lifecycle.OnColdGateChanged(ws)
			if queue := coldGates; queue != nil {
				queue.ColdGateRetired(ws)
			}
		},
		SocketPath:   func(ws ids.WorkspaceID) string { return p.Layout.ShimSocket(string(ws)) },
		StoreSocket:  p.Opts.storeSocket,
		NodeBin:      p.Opts.node,
		MainJS:       paths.ShimMain,
		ShimBundle:   shimBundle,
		LockDir:      paths.RunDir,
		Fake:         p.Contracts.Fake() || fakeShims(),
		ForbidVendor: p.Contracts.ForbidVendorCalls(),
		StartBound:   startBound,
		StartWatcher: startWatcher,
		// A FORK IS MADE while its parent's deliveries are held, through the
		// queue built below (forward.go).
		Deliveries: deliveries,
		// A CHAT THREAD'S SESSION runs under the corpus's chat brief, read at
		// every start.
		ChatSystemPrompt: workspace.ChatSystemPrompt(paths.PromptsDir),
		Log:              p.Surfaces,
		Restarts:         p.Metrics,
		Windows:          p.Metrics,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the session fleet: %w", err)
	}
	history.bind(fleet)
	// WHY EACH SESSION IS UP is read from one census: the fleet's live
	// sessions and what runs in them, with the keeper's and the drain's facts
	// (zettel_sessions_up).
	sessionsCensus = sessionwhy.Census{
		Live: fleet.Workspaces,
		Work: func(ws ids.WorkspaceID) (sessionwhy.Work, bool) {
			running, held := fleet.Running(ws)
			return sessionwhy.Work{Turn: running.Turn != nil, Detached: !running.LiveWork.Empty()}, held
		},
		Table: sessionWhy,
		Now:   clock.System{}.Now,
	}
	if err := p.Metrics.RegisterSessions(sessionsCensus); err != nil {
		return nil, fmt.Errorf("zettel: %w", err)
	}
	if err := p.Metrics.RegisterPages(heldPages, sessionsCensus, func(ctx context.Context) (map[ids.WorkspaceID]bool, error) {
		sessions, err := wsm.SessionsByWorkspace(ctx, p.DB)
		if err != nil {
			return nil, err
		}
		recorded := make(map[ids.WorkspaceID]bool, len(sessions))
		for ws := range sessions {
			recorded[ws] = true
		}
		return recorded, nil
	}); err != nil {
		return nil, fmt.Errorf("zettel: %w", err)
	}
	// The synthesizer's digest call reaches the shim through the fleet, now that
	// it exists.

	// ---- the desktop notifier ----

	// One Haiku summarizer writes every banner's one-sentence body: a turn's
	// final answer, and a pull-request comment.
	bannerSummaries := desktopnotify.Summarizer{
		Headless: headlessClient, ConfigDirs: configDirs, PromptsDir: paths.PromptsDir, Log: log,
	}
	turnBanners := desktopnotify.NewTurnBanners(desktopnotify.TurnDeps{
		Endings:   feedResolver,
		Poster:    notifier,
		Summaries: bannerSummaries,
		Log:       log,
	})

	// ---- the branch commit recounter ----
	//
	// The queue's turn-close door owes it each workspace whose turn closed;
	// its one background loop counts them and republishes the roster.
	commitRecounter, err := branchcommits.New(branchcommits.Deps{
		DB:              p.DB,
		Git:             git,
		PublishRegistry: verbsRef.republishRoster("a branch was recounted"),
		Log:             p.Surfaces,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the branch commit recounter: %w", err)
	}

	// ---- the prompt queue ----

	// THE ORCHESTRATOR, through the forwarder: it is built below, and is
	// told each lease change through the queue's lease sink.
	mergeMover := &mergeForwarder{}
	moves := &moveForwarder{}
	// A SETTINGS PICK'S SHIM IS A VISIT: the queue notes its start on the
	// workspace's row, and the cache keeper owns its stand-down until it ends
	// (cachelapse/standdown.go).
	queue, err = promptqueue.New(promptqueue.Deps{
		SettingsStarted: cacheKeeper.SettingsVisitStarted,
		Finishes:        verbsRef,
		Leases:          leasesTellingStandingFinishes{LeaseWatcher: mergeMover, changed: standingFinishes.LeaseChanged},
		Merges:          mergeMover,
		// Every submission the queue takes lands in the metrics surface.
		Submissions:    p.Metrics,
		RestartSlots:   startSlots,
		TurnBanners:    turnBanners,
		Commits:        commitRecounter,
		CacheClocks:    cacheKeeper,
		StripSentinels: stripSentinels,
		ResolveImage:   resolveImage,
		DB:             p.DB,
		Judge:          judge,
		Network:        network,
		Feed:           feedResolver,
		Footer:         footerResolver,
		Sidebar:        sidebarResolver,
		Edges:          edges,
		Holds:          feedResolver,
		Client:         fleet.Sender,
		Revive:         fleet.Start,
		Watcher:        fleet.Watcher,
		SessionStarted: fleet.Serving,
		SessionAbsent:  fleet.SessionAbsent,
		StandingDown:   supervisor.StandingDown,
		StandDowns:     fleet.StandDowns,
		// A BOUNCE'S END IS AN EDGE for a stand-down it deferred (a sync
		// merge's park, a keep-alive cycle's): the workspace is free, so no
		// turn's end will come to retry it.
		BounceEnded: func(ws ids.WorkspaceID) { lifecycle.retryWithheld(ws, "bounce_ended") },
		// AN OPEN WAITS FOR THE CUT TURN ITS BRING-UP RESUMES (opentabs).
		Resumptions: func(ws ids.WorkspaceID, report promptqueue.ResumeReport) {
			opens.Resumption(ws, opentabs.Resume{Kind: resumeKind(report.Kind), Text: report.Text})
		},
		ColdGate: func(ws ids.WorkspaceID) (string, promptqueue.GateState) {
			return promptqueue.GateStateOf(fleet.ColdGateStage(ws))
		},
		// AN AGENT'S PROMPT AT A COLD GATE PASSES IT, through the verbs'
		// one compaction (pass-gate's), built after the queue.
		GatePass:      gatePasser{f: verbsRef, log: log},
		DrainRefusals: refusalNoter{ref: &drainController},
		// A held-prompt edit is state on the host view; the server exists only
		// later, so the publish reads it out of the relay forwarder.
		PublishHost: relay.PublishHostWorkspace,
		Log:         p.Surfaces,
		Stalls:      stalls,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the prompt queue: %w", err)
	}
	holdsRef.bind(queue)
	lifecycle.queue = queue
	vendorServes.bind(queue)
	deliveries.bind(queue)

	// ---- the handover halves ----

	intake, err := handover.NewIntake(p.DB, queue, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the handover intake: %w", err)
	}
	views, err := handover.NewViews(topbarResolver, footerResolver, sidebarResolver, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the view republisher: %w", err)
	}

	// ---- the rollout and drain controllers ----

	// ---- the persistent-wifi service's client ----
	//
	// The persistent-wifi service (cmd/zettel-wifi) owns the lid and power
	// watchers, the power settings, the display sleep, the application freeze
	// and the Wi-Fi failover, so none of them stops with this daemon. The
	// daemon passes the topbar's mode change through to it and follows the
	// standing it publishes: the standing reaches the topbar's chip on every
	// strip, and the lid-closed quiet state the standing carries stops the
	// views (viewquiet) and, with them, every page view nobody can see.
	wifiTools, err := persistentwifi.ToolsFromEnv(os.Getenv)
	if err != nil {
		return nil, fmt.Errorf("zettel: resolve the persistent-wifi tools: %w", err)
	}
	wifiRPC, wifiCloseIdle := wifirpc.Dial(p.Opts.wifiSocket)
	wifi, err := wifitranslate.New(wifitranslate.Deps{
		RPC:        wifiRPC,
		CloseIdle:  wifiCloseIdle,
		Log:        log,
		Clock:      clock.System{},
		OnStanding: wifiStandingReceiver(viewGate, hotspot, topbarResolver),
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the persistent-wifi client: %w", err)
	}
	wifiStanding.bind(wifi.Topic())
	// THE WEB CONTENT PROCESS UNDER MEMORY PRESSURE, read from the webhost's
	// stalls: a stall on every beat of WebKit's 30-second memory-pressure poll
	// is raised as an error (internal/stallbeat), naming the web content
	// process's footprint the Resource Manager last sampled.
	stallBeat, err := stallbeat.New(stallbeat.Deps{Log: log, Footprint: p.Resources.Web(), Processes: heldPages})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the stall beat detector: %w", err)
	}
	// A REPLACED PAGE STILL SUBSCRIBING is an unloaded page's script running,
	// raised as an error (internal/pagesupersede).
	supersededPages, err := pagesupersede.New(pagesupersede.Deps{Log: log})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the superseded-page tracker: %w", err)
	}
	// ---- Zettel's session ----
	//
	// The span the connectivity indicator's dropdown reports (owner ruling,
	// 2026-10-06): begun by a login made through the daemon's own login flow
	// or by a new Emacs, whichever came later, and durable across daemon
	// restarts.
	zettelSession, err := zettelsession.New(ctx, p.DB, topbarResolver, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build Zettel's session: %w", err)
	}
	// A LOGIN ANSWERS every account failure on its root: each workspace
	// spending from that root lifts it from its feed, footer and roster.
	signIns, err := signin.New(signin.Deps{
		Workspaces:   p.DB.ListWorkspaces,
		ConfigDirFor: accounts.ConfigDirFor,
		Feed:         feedResolver,
		Footer:       footerResolver,
		Roster:       sidebarResolver,
		Starts:       verbsRef,
		Requests:     topbarResolver,
		Log:          log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the sign-in fan-out: %w", err)
	}
	loginWatch, err := zettelsession.NewLoginWatch(account.ReadLoginRecord, zettelSession, signIns, time.Now, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the login watch: %w", err)
	}
	holdoutWarnEvery, err := resolveHoldoutWarnEvery()
	if err != nil {
		return nil, err
	}
	adoptAwaitsParticipants, err := resolveAdoptAwaitsParticipants(p.Contracts, os.Getenv(rollout.EnvTestAdoptAwaitsParticipants))
	if err != nil {
		log.Error(graphOperation, "the adoption participant seam was refused", dlog.Context{
			"cause": err.Error(),
		})
		return nil, err
	}
	factsBound, err := resolveFactsBound(os.Getenv(envHandoverFactsBound))
	if err != nil {
		return nil, err
	}
	// THE CREATE GATE (creategate): every create holds a ticket from it for
	// its whole run, and every way this daemon stands down closes it and
	// waits the tickets out first -- a handover or restart before it lists
	// what it serves, every other exit before it ends its streams.
	creates := creategate.New()
	// A CREATE HELD FOR THE NETWORK answers its ops through the server and is
	// taken up at a takeover through the verbs; both are built later.
	createProgress := &createProgressForwarder{}
	queuedCreates := &queuedCreatesForwarder{}
	// THE DETACHED-MERGE SERVICE IS BUILT AFTER THE ROLLOUT AND THE DEPLOY,
	// which pay the landing reports it owes; both reach it through this.
	reportsRef := &reportsForwarder{}
	// A DEPLOY'S HOT RELOAD is drawn in the merge queue lead's feed of the
	// repository this daemon is deployed from (hotreload.Tracker). The
	// deploy, the rollout and the server each tell it what they did.
	hotReload, err := newHotReloadTracker(p.DB, feedResolver, paths.Checkout, launcherDeployed(runtime.GOOS), log)
	if err != nil {
		return nil, err
	}
	rolloutController, err := rollout.New(rollout.Deps{
		HotReload:               hotReload,
		Creates:                 creates,
		Restarts:                p.Metrics,
		Reconnects:              p.Reconnects,
		Reports:                 reportsRef,
		Merges:                  mergeMover,
		Moves:                   moves,
		QueuedCreates:           queuedCreates,
		HoldoutWarnEvery:        holdoutWarnEvery,
		FactsBound:              factsBound,
		AdoptAwaitsParticipants: adoptAwaitsParticipants,
		PublishHost:             relay.PublishHostWorkspace,
		SelfExe:                 selfExe,
		SelfAddress:             p.Claim.Address(),
		IncumbentAddress:        p.Opts.joining,
		SharedAddress:           p.Shared.address,
		Instance:                p.Instance,
		StateDir:                p.Layout.Dir(),
		IntentManifest:          p.Layout.IntentManifest(),
		DB:                      p.DB,
		Spawner:                 rollout.NewProcessSpawner(selfExe, p.Layout.Dir(), p.Opts.inherited, successorEnviron(paths.RequirementsManifest, log)),
		Announcer:               pushes,
		Pusher:                  pushes,
		Participants:            pushes,
		Quiesce:                 intake.Quiesce,
		DrainIntake:             intake.DrainIntake,
		LeaseChanged:            queue.OnLeaseChanged,
		Bounces:                 queue,
		Freeness:                fleet.Freeness(),
		Shims:                   fleet,
		LockProbe:               fleet.ProbeLock,
		StartSession:            fleet.Start,
		BringingUp:              bringingUp,
		Replacing:               replacing,
		FactsSettled:            sidebarResolver.SettleFacts,
		OweFacts:                sidebarResolver.OweFacts,
		// THE FOLDS' STAND-DOWNS ARE DERIVED AGAIN once this daemon owns what
		// it serves: their waits lived in the previous daemon's memory alone.
		// The drain controller is built after this one, so it is read at the
		// call, never captured nil.
		// THE ELISP RELOAD a deploy that moved the daemon left to this one is
		// NOT pushed here: each Emacs stream is decided as it connects
		// (deploy.Deployer.ElispVerdict), so whether this daemon settles
		// before or after Emacs reconnects changes nothing.
		//
		// THE CHECK OF A DEATH REAPED BEFORE THE SETTLE is owed here, once
		// this daemon writes (deployCheckHook.servingSettled). A fresh boot's
		// settle runs the rounds after (settleThenCheck); a successor's
		// takeover runs them here.
		ServingSettled: func(ctx context.Context) {
			drainController.ResumeFolded(ctx)
			if deployCheck.servingSettled() && p.Opts.joining != "" {
				deployCheck.rounds()
			}
		},
		PublishViews: views.PublishViews,
		StateUnreported: func(ws ids.WorkspaceID, unreported bool) {
			footerResolver.SetStateUnreported(ws, unreported)
			sidebarResolver.SetStateUnreported(ws, unreported)
		},
		// THE METRICS TARGET FOLLOWS THE ADDRESS (publishOwnership).
		WriteDaemonAddr: func(context.Context) error { return publishOwnership(p.Claim, p.Metrics, p.Shared) },
		AwaitBootClaim:  p.Claim.AwaitBootClaim,
		YieldBootClaim:  func() error { return yieldBootClaim(p.Claim, p.Shared) },
		NewestDaemon: func() (string, error) {
			ad, err := daemonaddr.ReadAdvertisement(p.Layout.DaemonAddr())
			return ad.Daemon(), err
		},
		AnnounceHanded: announceHanded,
		// A DEATH THE ELDERS' REAPS FIND IS RECORDED AND CHECKED as a boot's
		// is (deathsReaped): a daemon that died while this one ran is reaped
		// here, and only here, once.
		LiveElders: func() ([]string, error) {
			live, deaths, err := daemonaddr.LiveOthers(p.Layout.DaemonAddr(), string(p.Instance))
			deathsReaped(p.Layout.LogsDir(), deployCheck, log, p.HostBoot, deaths...)
			return live, err
		},
		AwaitElders: func(ctx context.Context, elders []string) error {
			return daemonaddr.AwaitGone(ctx, p.Layout.DaemonAddr(), elders, func(death daemonaddr.Death) {
				deathsReaped(p.Layout.LogsDir(), deployCheck, log, p.HostBoot, death)
			})
		},
		ShimBuild: shimBundle.Build,
		ColdGate:  fleet.RaiseColdGate,
		Progress:  deployEdges,
		// The drain controller is built after this one, so it is read at the
		// call.
		StandDrainAside: func() error { return drainController.StandAside() },
		StandDrainBack:  func() { drainController.StandBack() },
		// THE ROLLOUT'S ONLY EXIT IS THE HANDOVER, whose shims a successor
		// adopts.
		Exit:     orderlyExit(func() { p.Exit(standDownHandover) }),
		Lifetime: ctx,
		Log:      p.Surfaces,
		// A JOINING DAEMON DRAWS EACH WORKSPACE IT HAS NOT ADOPTED YET FROM
		// ITS INCUMBENT'S OWN ROSTER ROW (rollout.Join's one exception).
		DialIncumbentRoster: rostermirror.DialIncumbent,
		IncumbentArms:       sidebarResolver.SetIncumbentArms,
		// THE FIRST ROSTER AFTER THE MIRROR ENDS IS MARKED (rostermirror).
		NextRosterPublication: sidebarResolver.NotifyNextPublication,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the rollout controller: %w", err)
	}
	rolloutRef.bind(rolloutController)
	lastDaemon = func() <-chan struct{} {
		if p.Opts.joining == "" {
			return noElders
		}
		return rolloutController.EldersGone()
	}

	// ---- the deploy ----

	clients := &deployClientsForwarder{}
	foldSweepRef := &foldSweepForwarder{log: log}
	// THE DEPLOYED VERSION is resolved once by Prime, before anything is
	// served, so the first roster any client receives already states it; then
	// by its own background loop after each deploy, off the deploy's path.
	// The metrics surface's version series and the rail's header state it.
	deployedVersion := deployedversion.NewLoop(git, paths.Checkout, log, p.Metrics, sidebarResolver)
	deployer, restarter, err := buildDeployer(ctx, deployerParams{
		WifiTools:        wifiTools,
		WifiSocket:       p.Opts.wifiSocket,
		WatcherSocket:    p.Opts.watcherSocket,
		LoginSocket:      p.Opts.loginSocket,
		ChessboardSocket: p.Opts.chessboardSocket,
		Features:         p.Opts.features,
		NewsDigestSocket: p.Opts.newsDigestSocket,
		ResourcesSocket:  p.Opts.resourcesSocket,
		Surfaces:         p.Surfaces,
		Checkout:         paths.Checkout,
		WorkConfigRoot:   p.Opts.multiRepoConfigDir,
		ShimMain:         paths.ShimMain,
		WebappDist:       paths.WebappDist,
		StateDir:         p.Layout.Dir(),
		SelfExe:          selfExe,
		Bundle:           shimBundle,
		Rollout:          rolloutController,
		Reports:          reportsRef,
		Clients:          clients,
		Runner:           scripts,
		Store:            p.Opts.storeSocket,
		TestsSocket:      p.Opts.testsSocket,
		TestRuns:         mergeMover,
		Workspace:        fleet.Workspaces,
		Progress:         deployEdges,
		Faults:           p.DB,
		Joining:          p.Opts.joining != "",
		Getenv:           os.Getenv,
		Deployed:         deployedVersion.Kick,
		Restarts:         p.Metrics,
		Windows:          p.Metrics,
		Reconnects:       p.Reconnects,
		FoldSweep:        foldSweepRef,
		HotReload:        hotReload,
		Launcher:         launcherDeployed(runtime.GOOS),
		LauncherSocket:   p.Opts.launcherSocket,
	})
	if err != nil {
		return nil, err
	}
	// THIS DAEMON PROVES IT CAN SPAWN ITS OWN SUCCESSOR before anything is
	// served (rollout.Controller.PreflightSpawn): a joining successor that
	// cannot ends its boot here, so its incumbent's handover is refused and
	// the incumbent keeps serving. It runs AFTER buildDeployer, whose
	// daemon-boot recovery edge would otherwise close the fault a fresh
	// boot's failed preflight opens.
	if err := rolloutController.PreflightSpawn(ctx); err != nil {
		return nil, err
	}

	drainController, err = drain.New(drain.Deps{
		DB:         p.DB,
		Why:        sessionWhy,
		Parks:      p.Metrics,
		IdleCutoff: p.Opts.idleCutoff,
		FoldDelay:  p.Opts.foldStandDownDelay,
		// THE ROSTER'S LIVE VISIBILITY AND FOLDS decide whether a withheld
		// workspace is still withheld (bringup.Judge).
		Standing: sidebarResolver.Standing,
		Stand:    fleet,
		// THE SUPERVISOR ITSELF, not the fleet: an immediate shutdown must
		// also reach the shims that were spawned and have not yet reached the
		// fleet's session map, and the supervisor is the only thing that knows
		// one exists.
		Spawns: supervisor,
		// THE ORCHESTRATOR, through the forwarder: it is built below, and
		// nothing shuts down before the graph is whole.
		Merges:     mergeMover,
		Freeness:   fleet.Freeness(),
		Reviving:   queue.Reviving,
		Delivering: queue.Delivering,
		Bouncing:   queue.Bouncing,
		// THE FLEET'S OWN REMOTE-CONTROL GATE, the one every mode change is
		// put in force under, so a stand-down's reading of the mode and a
		// turn-on are serialized.
		HoldRemoteControl: fleet.HoldRemoteControl,
		Announcer:         pushes,
		LeaseChanged:      queue.OnLeaseChanged,
		PublishHost:       relay.PublishHostWorkspace,
		// The verbs own the roster's durable half and are built AFTER this
		// controller, so the republish reads them out of the forwarder --
		// exactly as the merge orchestrator's own roster republish does.
		PublishRegistry: verbsRef.republishRoster("a session was parked"),
		// ONE PARK, ONE CALL, BOTH SESSION-SCOPED SURFACES. The footer's strip
		// and the topbar's indicator each draw the shim link, and the roster
		// promises they agree with it about the same link
		// (resolve/sidebar/status.go's linkArm); telling them from one closure
		// is what makes a park they could disagree about unrepresentable.
		SetParked: func(ws ids.WorkspaceID, parked bool) {
			footerResolver.SetParked(ws, parked)
			topbarResolver.SetParked(ws, parked)
		},
		EldersGone: lastDaemon,
		Exit:       orderlyExit(func() { p.Exit(standDownOrderly) }),
		// A WITHHELD WORKSPACE'S STAND-DOWN runs on the fleet's detached
		// lifetime, which the exit ends and joins.
		Detach: fleet.Detach,
		// A PARK TAKES ONLY THE ORDINARY LIFECYCLE.
		Lifecycles: lifecycles,
		Log:        p.Surfaces,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the drain controller: %w", err)
	}
	// THE TURN-END EDGE RETRIES A DEFERRED STAND-DOWN: the lifecycle sink is
	// told the free edge and a session coming up, and hands both on.
	lifecycle.standDowns = drainController

	// ---- the merge orchestrator ----

	ownership = workspace.NewOwnership(rolloutController)
	// THE MERGE QUEUE'S SUBSCRIPTION NOTICES are told every queue change the
	// orchestrator makes (and keep the three a queue-wide subscriber waits on:
	// depleted, paused, resumed); they only buffer until their loop runs,
	// which is handed the prompt handler built below.
	queueNotices := mergenotice.New(mergenotice.Deps{
		Notices:       p.Metrics,
		Subscriptions: p.DB,
		Holds:         queue,
		Untold:        p.DB,
		Briefs:        merge.BriefsFrom(paths.PromptsDir),
		MintKey:       prompthandler.MintKey,
		Log:           p.Surfaces,
	})
	enqueueCompactions := &enqueuePrompts{awaitTurnEnd: fleet.AwaitTurnEnd}
	deployConfig := deployConfigFiles(paths, log)
	mergeOrchestrator, err := merge.New(merge.Deps{
		DeployConfig:    deployConfig,
		Meter:           p.Metrics,
		QueueEvents:     merge.QueueObservers{queueNotices, edges},
		Judgments:       followNotices,
		HandBacks:       reportsRef,
		Names:           verbsRef,
		InterruptTurn:   verbsRef.interruptTurn,
		InterruptTurnOf: verbsRef.interruptTurnOf,
		PublishHost:     relay.PublishHostWorkspace,
		// The verbs own the roster's durable half and are built AFTER the
		// orchestrator, so the republish reads them out of the forwarder.
		PublishRegistry: verbsRef.publishRegistry("a merge landed"),
		Asks:            mergeAsks,
		DB:              p.DB,
		Git:             git,
		Queue:           queue,
		Feed:            feedResolver,
		Footer:          footerResolver,
		Sidebar:         sidebarResolver,
		Banners:         desktopnotify.NewMergeBanners(notifier, log),
		PromptsDir:      paths.PromptsDir,
		Briefs:          merge.BriefsFrom(paths.PromptsDir),
		StateDir:        p.Layout.Dir(),
		TestCommand:     merge.TestCommandFor,
		RuleSuites:      testroster.RuleSuites,
		HandoverCheck:   handovercheck.Production().Check,
		TestMetricsRoot: p.Metrics.Root(),
		TestRunner:      scripts,
		Tests:           testsclient.New(p.Opts.testsSocket),
		GateEnv:         gateEnv(os.Getenv("PATH"), gateEmacs),
		HookRunner:      scripts,
		Builtins:        lifecycleconfig.Builtins{CheckoutRoot: paths.Checkout},
		SelfAddress:     p.Claim.Address(),
		Painter:         painter,
		StartSession:    fleet.Start,
		StopSession:     fleet.KillSession,
		HoldStarts:      fleet.HoldStarts,
		Occupy:          fleet.Occupy,
		AwaitTurnEnd:    fleet.AwaitTurnSettled,
		CaptureDisplaced: func(ctx context.Context, ws ids.WorkspaceID) (merge.Displaced, bool, error) {
			d, ok, err := fleet.CaptureDisplaced(ctx, ws)
			return merge.Displaced{Turn: d.Turn, Text: d.Text}, ok, err
		},
		Freeness:           fleet,
		AtColdGate:         fleet.AtColdGate,
		ParkQueued:         drainController.MergeQueuedDown,
		CompactColdGate:    verbsRef.compactRequeuedMergeColdGate,
		CompactForQueue:    enqueueCompactions.compactForQueue,
		RestoreModel:       verbsRef.restoreModel,
		ApplyModel:         verbsRef.applyModel,
		PauseAfterCapture:  capturePause(p.Surfaces.Global()),
		PauseInTerminal:    terminalPause(ctx, p.Surfaces.Global()),
		TurnInFlight:       turnInFlight(fleet),
		Rollout:            deployer,
		Standing:           mergeStanding{Controller: rolloutController, ownership: ownership},
		StandingRefusal:    mergeStandingRefusal,
		DeployChecks:       deployChecks{f: verbsRef},
		ProductionChildren: productionChildren{f: verbsRef},
		LogSites:           logSites,
		ReadLogs:           logsReader(scripts, filepath.Dir(paths.PromptsDir), p.Surfaces.Global()),
		Log:                p.Surfaces,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the merge orchestrator: %w", err)
	}
	deployCheck.bind(mergeOrchestrator)
	judgingRef.bind(mergeOrchestrator)

	// Every merge's test log is aged by the daemon's log retention pass, like
	// every other log the daemon writes.
	p.Surfaces.RetainDirectory(merge.LogsDir(p.Layout.Dir()), merge.IsLog)
	mergeMover.bind(mergeOrchestrator)
	coldGates = mergeOrchestrator

	// ---- health, login, the verbs ----

	healthReporter, err := health.New(health.Deps{
		DB:       p.DB,
		Live:     fleet.Health,
		Log:      p.Surfaces,
		Instance: p.Instance,
		PID:      os.Getpid(),
		BuildSHA: deployStamp(paths.BuiltSHA),
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the health reporter: %w", err)
	}
	healthRef.bind(healthReporter)
	// THE LOGIN SERVICE (cmd/zettel-login) owns the vendor's login terminal
	// per account root. The daemon routes a workspace to its account root and
	// passes the four login verbs through, and follows the service's flow
	// watch, which tells loginWatch each opening and ending.
	loginRPC, loginCloseIdle := loginrpc.Dial(p.Opts.loginSocket)
	loginClient, err := loginrpc.NewClient(loginRPC, loginCloseIdle, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the login service's client: %w", err)
	}
	loginRouter, err := loginroute.New(loginClient, func(ws ids.WorkspaceID) (string, error) {
		dir, err := workspaceDir(ws)
		if err != nil {
			return "", err
		}
		return accounts.ConfigDirFor(dir), nil
	}, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the login router: %w", err)
	}

	// THE WATCHER IS ITS OWN SERVICE (cmd/zettel-watcher): every GitHub
	// and Slack follow is passed through to it on a socket its holder keeps,
	// and it reaches workspaces through the host service the daemon serves it
	// (watcherpass.Host, mounted below). A Watcher that is down answers every
	// passed-through call Unavailable; the daemon's boot never waits on it.
	watcherRPC, _ := watcherrpc.Dial(p.Opts.watcherSocket)
	watcherClient, err := watcherpass.NewClient(watcherRPC, p.DB, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the Watcher's passthrough: %w", err)
	}

	verbs, err := workspace.New(workspace.Deps{
		OwedWorktrees: owedWorktrees,
		Lifecycle:     deployConfig,
		Instance:      p.Instance,
		// A PURGED THREAD'S GRAPH is deleted through the chat service, which
		// also forgets what it held of the thread.
		Threads: chatService,
		// A standing finish request just registered is judged again on the
		// standing finishes' own loop.
		StandingFinishes: standingFinishes,
		// Every cold gate answered lands in the metrics surface.
		ColdGateAnswers: p.Metrics,
		Creates:         creates,
		// A CREATE THE NETWORK BLOCKS IS HELD and resumes on the network's
		// restoration; its ops are answered through the server, bound below.
		Network:           network,
		TurnEnds:          turnEnds,
		CreateProgressFor: createProgress.For,
		Lifetime:          ctx,
		Derived:           derivedNotices,
		DB:                p.DB,
		Git:               git,
		Accounts:          accounts,
		PullOwners:        pullOwners,
		Queue:             queue,
		TurnStops:         queue,
		Merge:             mergeOrchestrator,
		Rollout:           rolloutController,
		Drain:             drainController,
		Health:            healthReporter,
		Feed:              feedResolver,
		Footer:            footerResolver,
		Topbar:            topbarResolver,
		Summaries:         summaries,
		Sidebar:           sidebarResolver,
		Host:              relay,
		Banners:           notifier,
		Sessions:          fleet,
		Headless:          headlessClient,
		Browser:           browser,
		Configuration:     configMonitor,
		HookRunner:        scripts,
		StateDir:          p.Layout.Dir(),
		Watcher:           watcherClient,
		PromptsDir:        paths.PromptsDir,
		CheckoutRoot:      paths.Checkout,
		HomeDir:           paths.Home,
		LibraryDir:        paths.Zettel.Library(),
		MultiRepoRoot:     roots.MultiRepoRoot,
		Log:               p.Surfaces,
		Shim:              fleet.Shim,
		Freeness:          fleet.Running,
		Ownership:         ownership,
		StandDowns:        drainController,
		CacheLapses:       cacheKeeper,
		Cards:             workspace.NewCards(feedResolver, topbarResolver, fleet),
		LoadPrompt:        prompts.Load,
		SplicePrompt:      func(prompt prompts.Prompt, values map[string]string) (string, error) { return prompt.Splice(values) },
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the workspace verbs: %w", err)
	}
	moves.bind(verbs)
	verbsRef.bind(verbs)
	foldSweeper, err := foldsweep.New(foldsweep.Deps{DB: p.DB, Folder: verbs, Log: p.Surfaces})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the fold sweeper: %w", err)
	}
	foldSweepRef.bind(foldSweeper)

	// ---- the three ingresses ----

	handler, err := prompthandler.New(prompthandler.Deps{
		Queue:      queue,
		Feed:       feedResolver,
		DB:         p.DB,
		Asks:       verbs,
		Summaries:  summaries,
		Placements: verbs,
		Merge:      mergeOrchestrator,
		Production: mergeOrchestrator,
		Imperative: buildImperativeJudge(p.Contracts, guard, headlessClient, paths.PromptsDir),
		PromptsDir: paths.PromptsDir,
		Panels:     server.Panels(topbarResolver, deployStamp(paths.BuiltSHA), log),
		MintTurn:   wsm.NewTurnID,
		MovedOn:    mergeOrchestrator.RetireConcluded,
		Log:        p.Surfaces,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the prompt handler: %w", err)
	}
	enqueueCompactions.bind(handler)
	// THE WATCHER'S HOST SERVICE: what the Watcher tells a workspace is
	// submitted here, under its request id, and what it reports the daemon
	// draws (watcherpass.Host).
	watcherHost, err := watcherpass.NewHost(watcherpass.HostDeps{
		DB:          p.DB,
		Prompts:     handler,
		Holds:       queue,
		Notices:     p.Metrics,
		Verbs:       watcherHostVerbs{verbs: verbsRef},
		Deployments: mergeOrchestrator,
		Comments:    desktopnotify.NewCommentBanners(notifier, bannerSummaries),
		Hotspot:     hotspot,
		Log:         log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the Watcher's host service: %w", err)
	}
	reportsRef.bind(landingreports.New(landingreports.Deps{
		DB:      p.DB,
		Prompts: handler,
		Briefs:  merge.BriefsFrom(paths.PromptsDir),
		MintKey: prompthandler.MintKey,
		Log:     p.Surfaces,
	}))
	queuedCreates.bind(verbs)
	// THE RETARGET pairs the verb that records a new merge target with the
	// notice queued through the same handler every prompt takes, as one
	// operation.
	retargeter := retarget.New(retarget.Deps{
		Verbs:   verbs,
		Prompts: handler,
		Family:  derivedNotices,
		Briefs:  merge.BriefsFrom(paths.PromptsDir),
		Log:     p.Surfaces,
	})
	// THE HELD-PROMPT INGRESS is where a client leaves a prompt it could not
	// hand to a live daemon. It submits through the same handler the rpc
	// does, under the prompt's own idempotency key, so a prompt this daemon
	// (or its predecessor) already accepted is never delivered twice.
	held, err := heldingress.New(heldingress.Deps{
		Dir:             p.Layout.HeldPromptDir(),
		WorkspaceByDir:  p.DB.WorkspaceByDir,
		Prompts:         handler,
		Pending:         feedResolver,
		PublishHost:     relay.PublishHostWorkspace,
		Serves:          rolloutController.ServesIntake,
		ServesWorkspace: rolloutController.ServesWorkspace,
		IntakeChanged:   rolloutController.IntakeChanged,
		FleetChanges: func(ctx context.Context) (<-chan struct{}, func()) {
			return publish.Changes(ctx, sidebarResolver.Topic())
		},
		Log: p.Surfaces,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the held-prompt ingress: %w", err)
	}

	// THE REPOSITORY DIVERGENCE MEASURER fetches each registered repository's
	// primary-branch upstream once now and every minute after, and hands each
	// ahead/behind count to the roster, which draws it as the repository
	// section's label hover, and to the main sync, which fast-forwards a main
	// checkout its upstream moved ahead of. Background work: it takes no
	// interactive lock.
	// THE MAIN SYNC fast-forwards a registered repository's main checkout its
	// upstream moved ahead of, and asks the main workspace to repair one that
	// cannot be (internal/mainsync). It holds the repository's merge target
	// and the main workspace's turn sequence while it writes.
	mainSync, err := mainsync.New(mainsync.Deps{
		Notices: p.Metrics,
		Store:   p.DB,
		Git:     git,
		Target:  mergeOrchestrator,
		Turns:   queue,
		Running: func(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
			status, err := verbs.Status(ctx, ws)
			if err != nil {
				return false, err
			}
			activity := status.GetStanding().GetOpen().GetActivity()
			return activity.GetTurnRunning() != nil || activity.GetNeedsInput() != nil, nil
		},
		Open:    func(ctx context.Context, ws ids.WorkspaceID) error { return verbs.Open(ctx, ws, silentOpenProgress{}) },
		Briefs:  merge.BriefsFrom(paths.PromptsDir),
		MintKey: prompthandler.MintKey,
		Serves:  rolloutController.ServesIntake,
		Clock:   clock.System{},
		Log:     log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the main sync: %w", err)
	}
	divergence, err := repodivergence.New(repodivergence.Deps{
		Git:      git,
		Registry: p.DB,
		Sink: func(repo ids.RepoID, measure repodivergence.Measure) {
			sidebarResolver.SetRepoDivergence(repo, measure)
			mainSync.Observe(repo, measure)
		},
		Clock:   clock.System{},
		Cadence: repodivergence.DefaultCadence,
		Pace:    hotspot,
		Timeout: repodivergence.DefaultTimeout,
		Log:     log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the repository divergence measurer: %w", err)
	}

	// THE SELECTION FOLLOWER keeps this daemon's roster on the selection WSM
	// stores when another daemon sharing the state file stamped it: across a
	// handover both daemons serve a roster, and a select lands on whichever
	// owns the workspace. Background work; the follow itself takes Select's
	// lock, so it never interleaves with a select here.
	selectionFollower, err := selectionfollow.New(selectionfollow.Deps{
		Versions: p.DB,
		Follow:   verbs.FollowStoredSelection,
		Changes:  p.DB.Changes,
		Log:      log,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the selection follower: %w", err)
	}

	// THE NEWS DIGEST IS ITS OWN SERVICE (cmd/zettel-newsdigest): the daily
	// fetch, the condensing and the cadence run there, across this daemon's
	// restarts. The daemon follows the standing digest, translates it into the
	// frontends' overlay, and passes the dismissal, the refresh and the
	// redisplay through (newsdigestfront).
	newsDigestRPC, newsDigestCloseIdle := newsdigestfront.Dial(p.Opts.newsDigestSocket)
	digest, err := newsdigestfront.New(newsdigestfront.Deps{
		RPC:        newsDigestRPC,
		CloseIdle:  newsDigestCloseIdle,
		Log:        log,
		Clock:      clock.System{},
		SDKVersion: fleet.SDKVersion,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the news digest client: %w", err)
	}

	// THE ROUTING BRIEF'S UPDATER rewrites the brief the classifier reads
	// and commits it in the checkout that holds it, one update at a time.
	classifierPrompt, err := classifierupdate.New(headlessClient, git, classifierupdate.OnDisk{},
		paths.PromptsDir, log)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the classifier prompt updater: %w", err)
	}

	// A FULL EMACS RESTART is told apart from a reconnect by the Emacs
	// process identity every Emacs WatchDaemon carries, judged only by the
	// daemon that serves (a joining successor's state client is read-only).
	editors, err := editorinstance.New(p.DB, rolloutController.ServesIntake, time.Now, log, zettelSession)
	if err != nil {
		return nil, fmt.Errorf("zettel: build the editor instance tracker: %w", err)
	}

	// THE RAIL'S MEMORY POPUPS (owner request, 2026-10-29): the Resource
	// Manager's latest process sample, the page process's stalls and the
	// residency Emacs reports, resolved per hover (internal/memorypopup).
	memoryPopups, err := memorypopup.New(memorypopup.Deps{
		Processes:   p.Resources.Processes(),
		Stalls:      stallBeat,
		StallWindow: stallbeat.Window,
		Running: func(ws ids.WorkspaceID) bool {
			_, ok := fleet.Client(ws)
			return ok
		},
		Visibility: sidebarResolver.Visibility,
		Census:     sessionsCensus,
		Pages:      heldPages,
		Now:        time.Now,
	})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the memory popups: %w", err)
	}

	background := []backgroundLoop{
		{Name: "drain", Run: drainController.Run},
		// THE PAGE VIEWS AND EMACS'S REPORT ARE COMPARED EVERY MINUTE, so a
		// disagreement that stands is recorded (pageheld).
		{Name: "page_views", Run: func(ctx context.Context) error { return heldPages.Run(ctx, clock.System{}) }},
		{Name: "merge_queue_standing", Run: mergeOrchestrator.FollowStanding},
		{Name: "deployed_version", Run: deployedVersion.Run},
		{Name: "held_prompt_ingress", Run: held.Run},
		{Name: "shim_log_roll", Run: func(ctx context.Context) error {
			return runShimLogRolls(ctx, p.Surfaces.ShimRollRequests(), p.DB, rolloutController)
		}},
		{Name: "repo_divergence", Run: divergence.Run},
		{Name: "selection_follow", Run: selectionFollower.Run},
		{Name: "lock_watchdog", Run: stalls.Run},
		// THE STANDING WATCH DIALS ONLY ONCE THE BOOT'S STANDALONE STEP HAS
		// RETURNED: that step ensures the socket holder the service's socket is
		// held by (installing it on a machine that predates it), and a dial made
		// before it finds no socket and ends the follow for the daemon's life
		// (2026-11-26). The gate opens on a failed step too, so a holder that
		// could not be installed still fails loudly at the dial.
		{Name: "persistent_wifi_standing", Run: afterGate(standalones, wifi.Run)},
		// THE LOGIN FLOW WATCH DIALS AFTER THE STANDALONE STEP FOR THE SAME
		// REASON: the step ensures the socket holder the service's socket is
		// held by.
		{Name: "login_flows", Run: afterGate(standalones, func(ctx context.Context) error {
			return loginClient.FollowFlows(ctx, loginWatch)
		})},
		{Name: "network_watch", Run: networkWatch.Run},
		{Name: "host_stalls", Run: func(ctx context.Context) error {
			hostStalls.Run(ctx)
			return nil
		}},
		{Name: "network_changed", Run: func(ctx context.Context) error {
			netwatch.Follow(ctx, networkWatch.Changed, fleet.NetworkChanged)
			return nil
		}},
		{Name: "branch_commits", Run: commitRecounter.Run},
		{Name: "cache_lapse", Run: cacheKeeper.Run},
		{Name: "owed_worktrees", Run: owedWorktrees.Run},
		// THE PURGE IS THE SERVING DAEMON'S: background loops run only while
		// this daemon serves, so no two daemons purge at once.
		{Name: "purge", Run: func(ctx context.Context) error {
			purger.Run(ctx)
			return ctx.Err()
		}},
		// THE DIGEST WATCH DIALS ONLY ONCE THE STANDALONE STEP HAS RETURNED,
		// for the reason the persistent-wifi standing watch does.
		{Name: "news_digest_standing", Run: afterGate(standalones, digest.Run)},
		{Name: "gns_auth", Run: func(ctx context.Context) error {
			if gnsRenewer == nil {
				// The Slack features off, no browser, or mocked vendors (buildSlack says which at boot): idle
				// until the serving lifetime ends.
				<-ctx.Done()
				return ctx.Err()
			}
			return gnsRenewer.Watch(ctx)
		}},
		{Name: "chess_boards", Run: afterGate(standalones, func(ctx context.Context) error {
			return chessBoards.Run(ctx, feedResolver.RefreshChessBoards)
		})},
	}
	log.Debug(graphOperation, "the component graph is built", dlog.Context{
		"joining": p.Opts.joining != "",
	})

	return &graph{
		Server: server.Deps{
			AccountRootFor: accounts.ConfigDirFor,
			DeployConfig:   deployConfig,
			LogSites:       logSites,
			Notices:        p.Metrics,
			// THE TEST BARRIER IS SERVED ONLY TO A HARNESS'S DAEMON: the harness
			// sets the environment, and no real client can come to rely on it.
			TestBarrier: os.Getenv(testBarrierEnv) == "1",
			Metrics:     metricsquery.New(metricsStoreURL(os.Getenv, paths.Zettel)),
			Instance:    p.Instance,
			Tests:       scripts,
			SubagentMakers: subagentmaker.New(subagentmaker.Deps{
				Workspaces: p.DB.ListWorkspaces,
				Session:    p.DB.Session,
				Transcript: accounts.FindTranscript,
				Stat:       os.Stat,
				Log:        log,
			}),
			SessionFacts:      hostSessionFacts{fleet: fleet},
			SlashCommands:     slashCommands,
			SlackChannels:     slackChannels,
			Mentions:          mentions,
			Selections:        selections,
			DB:                followingsDB{DB: p.DB, tracker: childrenRef.tracker()},
			Prompts:           handler,
			Queue:             queue,
			HeldRollback:      queue,
			Verbs:             verbs,
			Watcher:           watcherClient,
			WatcherHost:       watcherHost,
			Remotes:           git,
			Retarget:          retargeter,
			Merge:             mergeOrchestrator,
			Drain:             drainController,
			Rollout:           rolloutController,
			Deploy:            deployer,
			Health:            healthReporter,
			Login:             loginRouter,
			Ownership:         ownership,
			SuccessorAddress:  rolloutController.SuccessorAddress,
			KnownAccountRoots: accounts.Roots,
			IncumbentAddress:  rolloutController.IncumbentAddress,
			Forward:           h2cclient.Client(),
			SharedAddress:     p.Shared.address,
			ServingElsewhere: func(ctx context.Context, ws ids.WorkspaceID) (string, bool, error) {
				return servingElsewhere(ctx, p.DB, p.Layout.DaemonAddr(), p.Instance, ws)
			},
			InstanceAddress: func(instance ids.InstanceID) (string, bool, error) {
				return instanceAddress(p.Layout.DaemonAddr(), instance)
			},
			ColdGateOf:   fleet.StandingColdGate,
			AwaitTurnEnd: fleet.AwaitTurnEnd,
			Creates:      creates,
			Feed:         feedResolver,
			Images:       imageSources,
			Footer:       footerResolver,
			Topbar:       topbarResolver,
			Sidebar:      sidebarResolver,
			Memory:       memoryPopups,
			Chat:         chatService,
			Gathers:      gathers,
			Revisions: revision.New(revision.Deps{
				Shims: fleet, Feed: feedResolver, Status: footerResolver, Owed: p.DB, Bound: revision.Bound, Now: time.Now,
				PromptsDir: paths.PromptsDir, Life: ctx, Log: log,
			}),
			LoudFaults:           loudFaults.Topic(),
			Focus:                focus,
			Emacs:                p.Metrics,
			Banners:              notifier,
			PersistentWifi:       wifi,
			Configuration:        configMonitor,
			Features:             p.Opts.features,
			BackloggedKeepalives: cacheKeeper,
			KeepLives:            cacheKeeper,
			NewsDigest:           digest,
			Resources:            p.Resources,
			ResourcesHost:        resourcesclient.Host{Self: os.Getpid(), Emacs: p.Metrics, Pages: heldPages},
			ClassifierPrompt:     classifierPrompt,
			EditorInstances:      editors,
			Opens:                opens,
			StallBeat:            stallBeat,
			Pages:                supersededPages,
			Latencies:            p.Metrics,
			HeldPages:            heldPages,
			PopupRelay:           popuprelay.New(log),
			VendorSpend:          p.Metrics,
			RPCs:                 p.Metrics,
			Reconnects:           p.Reconnects,
			HotReload:            hotReload,
			WebappDist:           paths.WebappDist,
			ImageOrigin:          images.Handler(),
			ChessBoards:          chessBoards,
			ChessWidgetBundle:    chessBoards,
			Log:                  p.Surfaces,
		},
		Boot: boot.Deps{
			Restarts:            p.Metrics,
			BindViews:           verbs.BindViews,
			EnsureMainWorktrees: verbs.EnsureMainWorktrees,
			EnsureHomeRepository: func(ctx context.Context) error {
				return verbs.EnsureHomeRepository(ctx, homeRepositoryCheckout(paths.Checkout, os.Getenv))
			},
			FinishOwedPurges:       verbs.FinishOwedPurges,
			FinishMovingMoves:      verbs.FinishMovingMoves,
			OpenThreads:            verbs.OpenThreads,
			SettleMissingDirectory: verbs.SettleMissingDirectory,
			Layout:                 p.Layout,
			DB:                     p.DB,
			Instance:               p.Instance,
			Supervisor:             supervisor,
			Queue:                  queue,
			Merge:                  mergeOrchestrator,
			Rollout:                rolloutController,
			RunDir:                 paths.RunDir,
			JoiningAddress:         p.Opts.joining,
			Adopted:                fleet.Install,
			SessionAdopted:         fleet.NoteAdoptedSession,
			StartSession:           fleet.Start,
			EnsureServices:         services.step(bootServiceStep(p.Opts.joining != "", restarter.EnsureLoaded, sidecar.storeCurrent(restarter.EnsureStoreCurrent))),
			EnsureSidecar:          sidecar.run,
			EnsureStandalones:      standalones.step(bootServiceStep(p.Opts.joining != "", restarter.EnsureStandalonesLoaded, restarter.EnsureStandalonesCurrent)),
			Unserved:               fleet.MarkUnserved,
			BringingUp:             bringingUp,
			AdoptBound:             adoptBound,
			Log:                    p.Surfaces,
		},
		// PRIME IS WHERE A STANDING DRAIN COMES BACK. The daemon topic replays
		// only this process's own latest value, so a schedule that outlived a
		// bounce has to be announced again by the process that inherited it —
		// after the push surface is bound and before anything is served.
		Prime: func(ctx context.Context) error {
			// Before the registry, so the roster it publishes first already
			// states the version.
			deployedVersion.Prime(ctx)
			if err := verbs.PublishRegistry(ctx); err != nil {
				return err
			}
			// THE CREATES A PREVIOUS DAEMON HELD FOR THE NETWORK are taken up
			// before anything is served, so an identical request joins them.
			// A JOINING DAEMON TAKES THEM UP AT ITS TAKEOVER instead: until the
			// outgoing daemon is gone, they are still its own.
			if p.Opts.joining == "" {
				if err := verbs.RecoverQueuedCreates(ctx); err != nil {
					return err
				}
			}
			if err := drainController.Republish(ctx); err != nil {
				return err
			}
			// THE FEED TEXT ZOOM COMES BACK the same way a standing drain does:
			// the feed watch topic replays only this process's own latest
			// value, so a zoom persisted across a bounce has to be published
			// again by the process that inherited it — after the surface is
			// bound and before anything is served. The push rides the bound
			// server forwarder, exactly as the drain's republish does.
			scale, err := p.DB.FeedTextScale(ctx)
			if err != nil {
				return err
			}
			pushes.SeedFeedTextScale(scale)
			// THE SIDEBAR TEXT ZOOM COMES BACK the same way, onto the topic
			// every sidebar's zoom subscription replays.
			sidebarScale, err := p.DB.SidebarTextScale(ctx)
			if err != nil {
				return err
			}
			pushes.SeedSidebarTextScale(sidebarScale)
			// THE PERSISTENT-WIFI STANDING IS STATED BEFORE ANYTHING IS SERVED,
			// as unreachable until the service first answers, so no topbar chip
			// or Emacs stream is drawn from a standing nobody read, and the
			// boot never waits on the service: it fails and recovers
			// independently of this daemon.
			wifi.Start()
			return nil
		},
		Bind: func(srv server.Server) {
			createProgress.bind(srv)
			pushes.bind(srv)
			relay.bind(srv.Relay())
			clicks.bind(srv)
			clients.bind(srv)
		},
		Background:        background,
		CloseWatchers:     fleet.CloseWatchers,
		CloseBanners:      notifier.Close,
		SettleRoster:      sidebarResolver.Settle,
		CloseRosterWrites: rosterDurable.Close,
		EndSpentSchedule:  drainController.EndSpentSchedule,
		DrainQueue:        queue.Drain,
		DrainStarts:       fleet.DrainStarts,
		DrainLandings:     deployer.DrainLandings,
		DrainMerges:       mergeOrchestrator.Drain,
		Notices: newNoticeLifetime(func(ctx context.Context) {
			runNotifiers(ctx,
				func(ctx context.Context) { queueNotices.Run(ctx, handler) },
				func(ctx context.Context) { derivedNotices.Run(ctx, handler) },
				func(ctx context.Context) { configMonitor.Run(ctx, handler) },
				func(ctx context.Context) { followNotices.Run(ctx, handler) },
				func(ctx context.Context) { gathers.Run(ctx, handler) },
				func(ctx context.Context) { mainSync.Run(ctx, handler) },
				intakeRetirements.Run,
				standingFinishes.Run,
				bypassTurnEnds.Run)
		}),
		StopShims:    stopEveryShim(fleet, supervisor, rootLossShimStopBound),
		AwaitCreates: awaitCreatesAtExit(creates, holdoutWarnEvery, time.After, log),
		SettleBoot:   settleThenCheck(freshBootSettle(p.Opts.joining != "", rolloutController), deployCheck, standingFinishes),
	}, nil
}

// envMultiRepoRoot selects the multi-repo account root for a workspace under
// it. It is a process contract, never a flag.
const envMultiRepoRoot = "MULTI_REPO_ROOT"

// paths are every filesystem location the graph is built against, with the
// flag overrides already applied over the checkout's defaults.
type paths struct {
	// Checkout is the Zettel module root the binary was deployed from.
	Checkout string
	// ShimMain, WebappDist, PromptsDir and VocabDir are the four locations
	// beneath it.
	ShimMain, WebappDist, PromptsDir, VocabDir string
	// RequirementsManifest is the installer's requirements manifest at its
	// root, which declares the per-user settings every spawned daemon
	// refreshes from the env file (successorEnviron). The boot reads it
	// (requireManifest), so a path that names no manifest refuses the boot
	// instead of the first spawn from it.
	RequirementsManifest string
	// BuiltSHA is daemon/bin/.built-sha, the source-revision stamp the build
	// writes beside the daemon binary: the version the health and status
	// surfaces show.
	BuiltSHA string
	// LifecycleSnapshot is the copy of the daemon's own repository's deploy
	// config its build took (deployConfigFiles).
	LifecycleSnapshot string
	// Home is the user's home directory, which a producer's leading `~`
	// expands to (dirpath.Absolute). A daemon that cannot name it does not
	// boot.
	Home string
	// Zettel is where Zettel keeps everything it installs or stores.
	Zettel zettelhome.Home
	// RunDir is the absolute directory the shim-held kernel locks live in
	// (sessionlock.ResolveRunDir), resolved once for the fleet, the boot
	// sequence and the reaper alike.
	RunDir string
}

// envNoHomeRepository, set to "1", has the daemon register no home
// repository at boot: a test daemon's registry is its suite's.
const envNoHomeRepository = "ZETTEL_NO_HOME_REPOSITORY"

// homeRepositoryCheckout is the checkout whose repository the boot keeps
// registered (workspace.Verbs.EnsureHomeRepository), empty when the
// environment opts out.
func homeRepositoryCheckout(checkout string, getenv func(string) string) string {
	if getenv(envNoHomeRepository) == "1" {
		return ""
	}
	return checkout
}

// envPromptsDir is the prompts directory's operator contract; the flag beats
// it, and it beats the checkout's own prompts/.
const envPromptsDir = "ZETTEL_PROMPTS_DIR"

// deployConfigFiles is how the daemon reads deploy configs. A build that
// snapshotted its own repository's config reads that repository's from the
// snapshot (lifecycleconfig.Pinned); a binary nobody built through
// bin/build-frontend.sh (a test harness's go build) has none, and reads every
// repository's own file. Which one is recorded at INFO.
func deployConfigFiles(p paths, log dlog.Logger) lifecycleconfig.Files {
	if _, err := os.Stat(p.LifecycleSnapshot); err != nil {
		log.Info(graphOperation, "this build carries no snapshot of its repository's deploy config; every repository's config is read from its own checkout",
			dlog.Context{"snapshot": p.LifecycleSnapshot, "cause": err.Error()})
		return lifecycleconfig.OnDisk{}
	}
	repository := checkout.Repository(p.Checkout)
	log.Info(graphOperation, "this daemon reads its own repository's deploy config from its build's snapshot",
		dlog.Context{"snapshot": p.LifecycleSnapshot, "repository": repository})
	return lifecycleconfig.Pinned{Repository: repository, Snapshot: p.LifecycleSnapshot, Disk: lifecycleconfig.OnDisk{}}
}

// resolvePaths resolves the checkout and applies the flag and environment
// overrides over it. The checkout is resolved even when every path is
// overridden, because the render vocabulary has no flag: it is shared with
// every other system in the repository and is read from the tree.
func resolvePaths(opts options) (paths, error) {
	root, err := checkout.Root(mustExecutable())
	if err != nil {
		return paths{}, fmt.Errorf("zettel: %w", err)
	}
	home, err := os.UserHomeDir()
	if err != nil {
		return paths{}, fmt.Errorf("zettel: resolve the home directory a producer's `~` expands to: %w", err)
	}
	zettel, err := zettelhome.Resolve()
	if err != nil {
		return paths{}, fmt.Errorf("zettel: %w", err)
	}
	runDir, err := sessionlock.ResolveRunDir()
	if err != nil {
		return paths{}, fmt.Errorf("zettel: resolve the kernel-lock directory: %w", err)
	}
	out := paths{
		Checkout:             root,
		ShimMain:             firstNonEmpty(opts.shim, checkout.ShimMain(root)),
		WebappDist:           firstNonEmpty(opts.webapp, checkout.WebappDist(root)),
		PromptsDir:           firstNonEmpty(opts.promptsDir, os.Getenv(envPromptsDir), checkout.PromptsDir(root)),
		VocabDir:             checkout.VocabDir(root),
		RequirementsManifest: checkout.RequirementsManifest(root),
		BuiltSHA:             filepath.Join(root, "daemon", "bin", ".built-sha"),
		LifecycleSnapshot:    checkout.LifecycleSnapshot(root),
		Home:                 home,
		Zettel:               zettel,
		RunDir:               runDir,
	}
	return out, nil
}

// mustExecutable answers this process's binary, falling back to argv[0] when
// the platform will not say: the checkout resolution has its own fallbacks
// after this one, and refusing here would refuse a boot the next step can
// still complete.
func mustExecutable() string {
	if exe, err := os.Executable(); err == nil {
		return exe
	}
	return os.Args[0]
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

// hostSessionFacts adapts the session fleet to server.SessionFacts. The
// conversion lives HERE because internal/workspace sits below internal/server
// and cannot name its types: the composition root is the one place that knows
// both sides.
type hostSessionFacts struct{ fleet *workspace.Fleet }

func (h hostSessionFacts) HostSessionFacts(ws ids.WorkspaceID) (server.HostFacts, bool) {
	facts, live := h.fleet.HostSessionFacts(ws)
	if !live {
		return server.HostFacts{}, false
	}
	// BACKFILL HAS NO PRODUCER HERE. It is the file plane's delivery into the
	// store; the daemon never imports store.v1 and holds no store client, so
	// the only honest arm is `none` -- "no transcript reached the store
	// through anything this daemon can see". The fleet's BackfillKnown says
	// the same, and it is always false.
	return server.HostFacts{
		SessionID:    facts.SessionID,
		Generation:   facts.Generation,
		ShimAttached: facts.ShimAttached,
		Backfill:     server.BackfillNone,
	}, true
}

// StandingGate answers the gate the user must answer on the workspace: the
// cold gate while it stands unanswered.
func (h hostSessionFacts) StandingGate(ws ids.WorkspaceID) (server.HostGateKind, bool) {
	if h.fleet.ColdGateShown(ws) {
		return server.HostGateColdGate, true
	}
	return 0, false
}

// DeployStampEnv overrides the daemon's source-revision stamp, which the
// harness needs because the stamp file lives beside a binary it builds itself.
const DeployStampEnv = "ZETTEL_DEPLOY_STAMP"

// deployStamp reads the daemon's source-revision stamp: the version the health
// and status surfaces show. It is NOT a staleness authority — a deploy judges
// every component by content hash (internal/buildid).
func deployStamp(path string) func() (string, error) {
	return func() (string, error) {
		if fromEnv := os.Getenv(DeployStampEnv); fromEnv != "" {
			return fromEnv, nil
		}
		raw, err := os.ReadFile(path)
		if errors.Is(err, os.ErrNotExist) {
			// NO STAMP AT ALL is an ordinary state, not a failure: this
			// checkout was never put through the deploy chain (every test
			// harness builds the binary with `go build -o <tmp>`). The
			// staleness check reads an empty stamp as "leave the shim alone",
			// which is exactly right, and nothing is warned about. A stamp
			// that EXISTS and cannot be read, or is blank, is still an error.
			return "", nil
		}
		if err != nil {
			return "", fmt.Errorf("read the deploy stamp %s: %w", path, err)
		}
		sha := strings.TrimSpace(string(raw))
		if sha == "" {
			return "", fmt.Errorf("the deploy stamp %s is empty", path)
		}
		return sha, nil
	}
}

// orderlyExit ends the serving lifetime, which is what unwinds the boot
// spine's deferred withdrawal, stream closes and handle closes in order.
func orderlyExit(stop func()) func(context.Context) error {
	return func(context.Context) error {
		stop()
		return nil
	}
}

// turnInFlight answers a workspace's turn in flight off the session fleet: the
// turn an agent's merge request waits on before it is put in line. A workspace
// with no live session, or one parked behind a cold gate, has none.
func turnInFlight(fleet *workspace.Fleet) func(ids.WorkspaceID) (ids.TurnID, bool) {
	return func(ws ids.WorkspaceID) (ids.TurnID, bool) {
		running, live := fleet.Running(ws)
		if !live || running.Turn == nil {
			return "", false
		}
		return *running.Turn, true
	}
}

// FakeShimsEnv forces every shim spawn into the shim's offline scripted SDK
// WITHOUT putting the whole stack in fake mode. It is a TEST HOOK, and the one
// seam that lets a suite exercise a REAL vendor call site — the classifier's
// headless run — against a live session: whole-stack fake mode makes the
// classifier scripted too, and turning it off makes the shim spawn a vendor
// call the guard refuses before any session exists.
//
// It can only turn fake ON. Nothing about it can make a production spawn less
// fake than the contract already says it is.
const FakeShimsEnv = "ZETTEL_FAKE_SHIMS"

// fakeShims reports whether the shim-only fake hook is set.
func fakeShims() bool {
	value := os.Getenv(FakeShimsEnv)
	return value != "" && value != "0" && !strings.EqualFold(value, "false")
}

// buildJudge builds the interjection classifier: the scripted one under the
// whole stack's fake mode, the vendor-backed one otherwise. The vendor guard
// refuses the real one when vendor calls are forbidden, which is why it is
// handed in rather than checked here.
func buildJudge(contracts envc.Contracts, guard envc.VendorGuard, runner headless.Runner, promptsDir string) (classifier.Judge, error) {
	if contracts.Fake() {
		return classifier.NewFake(), nil
	}
	return classifier.New(guard, runner, promptsDir)
}

// buildImperativeJudge builds the judge of whether a prompt to a workspace
// whose merge waits in line is purely imperative: the scripted one under the
// whole stack's fake mode, the vendor-backed one otherwise.
func buildImperativeJudge(contracts envc.Contracts, guard envc.VendorGuard, runner headless.Runner, promptsDir string) classifier.ImperativeJudge {
	if contracts.Fake() {
		return classifier.NewFakeImperative()
	}
	return classifier.NewImperative(guard, runner, promptsDir)
}

// refusalNoter carries the queue's drain refusals to the drain controller,
// which is built after the queue. It reads the controller out of a pointer the
// graph fills in, rather than being a second record of the same refusals.
type refusalNoter struct{ ref *drain.Controller }

// NoteRefusal records one refused submission, dropping it only if the queue
// somehow refused something before the drain controller existed — which is a
// boot-order defect rather than a state.
func (n refusalNoter) NoteRefusal(ws ids.WorkspaceID) {
	if n.ref == nil || *n.ref == nil {
		return
	}
	(*n.ref).NoteRefusal(ws)
}

// MergeCapturePauseEnv is a TEST-ONLY knob naming a rendezvous file. When it
// is set, a merge run — right after it captured and ended the user's displaced
// turn — creates that file and then blocks forever, which is the only way a
// suite can hold a daemon inside the window a crash has to land in for the
// boot recovery of displaced turns to have anything to do. UNSET IN
// PRODUCTION: with no rendezvous named, the merge orchestrator gets a nil
// pause and the code below is never reached.
const MergeCapturePauseEnv = "ZETTEL_MERGE_PAUSE_AFTER_CAPTURE"

// capturePause builds the test-only admission pause, or nil when the knob
// names no rendezvous. A rendezvous file that cannot be created is an ERROR
// and the run is NOT held: a pause whose signal never reached the test would
// hang the suite with nothing said about why.
func capturePause(log dlog.Logger) merge.AdmissionPause {
	const op = "daemon.merge.capture_pause"
	path := os.Getenv(MergeCapturePauseEnv)
	if path == "" {
		return nil
	}
	return func(ctx context.Context, ws ids.WorkspaceID) {
		fields := dlog.Context{"workspace": string(ws), "rendezvous": path}
		if err := os.WriteFile(path, []byte(string(ws)), 0o644); err != nil {
			log.Error(op, "the merge capture rendezvous file could not be written; the run is not held",
				dlog.Context{"workspace": string(ws), "rendezvous": path, "error": err.Error()})
			return
		}
		log.Info(op, "holding the merge run after the displaced capture", fields)
		<-ctx.Done()
	}
}

// MergeTerminalPauseEnv names the rendezvous file the TEST-ONLY terminal pause
// writes and then holds a merge run on, inside its terminal and before its
// first durable stamp. It is what lets a suite stop the daemon exactly in the
// window the shutdown drain covers. UNSET IN PRODUCTION: with no rendezvous
// named, the orchestrator gets a nil pause and the code below is never
// reached.
const MergeTerminalPauseEnv = "ZETTEL_MERGE_PAUSE_IN_TERMINAL"

// terminalPause builds the test-only terminal pause, or nil when the knob
// names no rendezvous. It holds on the SERVING lifetime rather than on the
// run's own context — the run's context is the pump's, which nothing cancels —
// so the held terminal resumes the instant the daemon starts its orderly exit,
// which is the whole point: the stamps then race the store's close, and the
// drain is what decides the outcome. A rendezvous file that cannot be written
// is an ERROR and the run is NOT held, because a pause whose signal never
// reached the test would hang the suite with nothing said about why.
func terminalPause(serving context.Context, log dlog.Logger) merge.AdmissionPause {
	const op = "daemon.merge.terminal_pause"
	path := os.Getenv(MergeTerminalPauseEnv)
	if path == "" {
		return nil
	}
	return func(_ context.Context, ws ids.WorkspaceID) {
		fields := dlog.Context{"workspace": string(ws), "rendezvous": path}
		if err := os.WriteFile(path, []byte(string(ws)), 0o644); err != nil {
			log.Error(op, "the merge terminal rendezvous file could not be written; the run is not held",
				dlog.Context{"workspace": string(ws), "rendezvous": path, "error": err.Error()})
			return
		}
		log.Info(op, "holding the merge run inside its terminal", fields)
		<-serving.Done()
	}
}

// HoldoutWarnEnv compresses the rollout's never-free holdout warning cadence
// for tests. A suite that must observe the warning cannot wait the production
// ten minutes for it, and nothing else in the daemon can shorten it.
const HoldoutWarnEnv = "ZETTEL_HOLDOUT_WARN_EVERY"

// resolveHoldoutWarnEvery answers the holdout warning cadence: the environment
// knob when it is set, else zero, which the rollout controller fills with its
// own DefaultHoldoutWarnEvery. A MALFORMED value is an ERROR rather than a
// fall-through to the default: a test knob that silently did nothing would make
// the suite it was set for lie.
func resolveHoldoutWarnEvery() (time.Duration, error) {
	raw := os.Getenv(HoldoutWarnEnv)
	if raw == "" {
		return 0, nil
	}
	return parsePositiveDuration(HoldoutWarnEnv, raw)
}

// adoptedDeathWitness renders a kernel-lock probe as the supervisor's
// adopted-death witness. ONLY a lock that reads FREE is evidence that an
// adopted shim is gone: StateUnknown and a probe error both answer "not free",
// and the error is surfaced so the client records it and keeps redialing,
// per the boot rule that a could-not-tell probe is never read as free.
func adoptedDeathWitness(probe func(string) (sessionlock.State, error)) func(string) (bool, error) {
	return func(workspaceDir string) (bool, error) {
		state, err := probe(workspaceDir)
		if err != nil {
			return false, err
		}
		return state == sessionlock.StateFree, nil
	}
}

// envStartSessionBound overrides workspace.DefaultStartSessionBound. It exists
// for the integration suite, whose subject includes a shim that accepts the
// start and never answers it.
const envStartSessionBound = "ZETTEL_START_SESSION_BOUND"

// resolveStartBound reads the start bound's override. Empty is
// workspace.DefaultStartSessionBound; a malformed or non-positive value is a
// REFUSAL, on the same reasoning resolveAdoptBound states.
func resolveStartBound(value string) (time.Duration, error) {
	return resolveDurationKnob(envStartSessionBound, value, workspace.DefaultStartSessionBound)
}

// envBootAdoptBound overrides boot.DefaultAdoptBound. It exists for the
// integration suite, whose subject includes a survivor that never answers.
const envBootAdoptBound = "ZETTEL_BOOT_ADOPT_BOUND"

// resolveAdoptBound reads the adoption bound's override. Empty is
// boot.DefaultAdoptBound; a malformed or non-positive value is a REFUSAL,
// because a knob that silently did nothing would make the run it was set for
// report a bound it never used.
func resolveAdoptBound(value string) (time.Duration, error) {
	return resolveDurationKnob(envBootAdoptBound, value, boot.DefaultAdoptBound)
}

// resolveAdoptAwaitsParticipants reads the rollout's test-run seam
// (rollout.EnvTestAdoptAwaitsParticipants). Empty is unset; "1" sets it, and
// only under a test run; any other value is a REFUSAL.
func resolveAdoptAwaitsParticipants(contracts envc.Contracts, value string) (bool, error) {
	switch value {
	case "":
		return false, nil
	case "1":
		if err := contracts.RequireTestRun(rollout.EnvTestAdoptAwaitsParticipants, "a live daemon never holds an adoption for its participants"); err != nil {
			return false, fmt.Errorf("zettel: %w", err)
		}
		return true, nil
	default:
		return false, fmt.Errorf("zettel: %s=%q is not 1", rollout.EnvTestAdoptAwaitsParticipants, value)
	}
}

// envHandoverFactsBound overrides rollout.DefaultFactsBound. It exists for
// the integration suite, whose subject includes an adopted shim that never
// re-announces its session facts.
const envHandoverFactsBound = "ZETTEL_HANDOVER_FACTS_BOUND"

// resolveFactsBound reads the mid-work adoption's facts bound override. Empty
// is rollout.DefaultFactsBound; a malformed or non-positive value is a
// REFUSAL, as every duration knob's is.
func resolveFactsBound(value string) (time.Duration, error) {
	return resolveDurationKnob(envHandoverFactsBound, value, rollout.DefaultFactsBound)
}

// faultSurfaces is the health package's fault sink: every fault is drawn on
// the footer, and the loud ones are in the standing loud faults every Emacs
// is told. It
// translates the health verdict into each resolver's own vocabulary and adds
// nothing: the partition and the lines are health's, the drawing theirs.
type faultSurfaces struct {
	footer  footer.Resolver
	sidebar sidebar.Resolver
	loud    *health.LoudFaults
	// feed takes the network fault's edges, so a connection-failed card
	// leaves the feed when the connection is back. It is attached once the
	// feed is built (attachFeed), which it is before any session watcher, the
	// only source of a network fault, exists.
	feed networkFaultFeed

	mu sync.Mutex
	// onLoud are the open faults told to Emacs as loud, so a close retracts
	// exactly those.
	onLoud map[ids.FaultID]bool
	// onFeed are the open network faults told to the feed, so only their
	// close reaches it. THE FEED CLOSES FAULTS OF ITS OWN WHILE HOLDING ITS
	// LOCK (a turn start closes its edge's faults), so passing it every
	// close would re-enter that lock; a network fault closes only on the
	// shim diagnostics' edge, never from inside the feed.
	onFeed map[ids.FaultID]bool
}

// faultSinks tells every sink of each fault, in order: the one fault hook
// (health.ObserveFaults) feeds more than one owner.
type faultSinks []health.FaultSink

func (sinks faultSinks) FaultOpened(ws ids.WorkspaceID, line health.FaultLine) {
	for _, sink := range sinks {
		sink.FaultOpened(ws, line)
	}
}

func (sinks faultSinks) FaultClosed(ws ids.WorkspaceID, id ids.FaultID) {
	for _, sink := range sinks {
		sink.FaultClosed(ws, id)
	}
}

func newFaultSurfaces(f footer.Resolver, s sidebar.Resolver, loud *health.LoudFaults) *faultSurfaces {
	return &faultSurfaces{footer: f, sidebar: s, loud: loud, onLoud: map[ids.FaultID]bool{}, onFeed: map[ids.FaultID]bool{}}
}

// networkFaultFeed is the slice of the feed the network fault's edges reach
// (feed.Resolver).
type networkFaultFeed interface {
	NetworkFaultOpened(ws ids.WorkspaceID, id string)
	NetworkFaultClosed(ws ids.WorkspaceID, id string)
}

// attachFeed hands the surfaces the feed, which is built after the store the
// surfaces observe.
func (f *faultSurfaces) attachFeed(feed networkFaultFeed) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.feed = feed
}

// networkFeed answers the attached feed. A network fault reaching the
// surfaces before the feed is attached is a wiring defect: only a session
// watcher raises one, and every watcher is built after the feed.
func (f *faultSurfaces) networkFeed() networkFaultFeed {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.feed == nil {
		panic("zettel: a network fault reached the fault surfaces before the feed was attached")
	}
	return f.feed
}

// FaultOpened puts a standing fault on the workspace's strip, or on every
// strip when the fault is daemon-scoped, and tells every Emacs when it is
// loud.
func (f *faultSurfaces) FaultOpened(ws ids.WorkspaceID, line health.FaultLine) {
	f.footer.OpenFault(ws, footer.Fault{
		ID:        string(line.ID),
		Kind:      line.Kind,
		Status:    string(line.Cell.Status),
		SubStatus: line.Cell.SubStatus,
		Cause:     line.Cell.Cause,
		Detail:    line.Detail,
		At:        line.At,
	})
	// THE ROSTER TAKES THE NETWORK FAULT FROM THE SAME DOOR, so the footer's
	// network_fault and the roster's never stand on different facts. Every
	// other domain reaches the roster by its own edges (the link, the
	// vendor-start run).
	if line.Cell.Status == health.FaultStatusNetworkFault && ws != "" {
		f.sidebar.NetworkFaultOpened(ws, string(line.ID))
		feed := f.networkFeed()
		f.mu.Lock()
		f.onFeed[line.ID] = true
		f.mu.Unlock()
		feed.NetworkFaultOpened(ws, string(line.ID))
	}
	// ONLY A DAEMON-SCOPED FAULT is loud: health.FaultLoudLine states no
	// line for any other.
	if line.Loud == "" || ws != "" {
		return
	}
	f.mu.Lock()
	f.onLoud[line.ID] = true
	f.mu.Unlock()
	f.loud.Opened(line)
}

// FaultClosed retracts it again, from Emacs's loud faults too when it was
// told there.
func (f *faultSurfaces) FaultClosed(ws ids.WorkspaceID, id ids.FaultID) {
	f.footer.CloseFault(ws, string(id))
	if ws != "" {
		f.sidebar.FaultClosed(ws, string(id))
		f.mu.Lock()
		told := f.onFeed[id]
		delete(f.onFeed, id)
		f.mu.Unlock()
		if told {
			f.networkFeed().NetworkFaultClosed(ws, string(id))
		}
	}
	f.mu.Lock()
	loud := f.onLoud[id]
	delete(f.onLoud, id)
	f.mu.Unlock()
	if loud {
		f.loud.Closed(id)
	}
}

// shimLoading tells the held section and the roster a bring-up began or
// ended, from the fleet's step (owner rulings, 2026-10-28): a prompt held for
// the session reads "after loading", and the row's name wears the reviving
// shimmer, while a shim loads.
func shimLoading(held interface{ SetShimLoading(ids.WorkspaceID, bool) }, roster interface{ SetReviving(ids.WorkspaceID, bool) }, ws ids.WorkspaceID, step opentabs.Step) {
	switch {
	case step.Begins():
		held.SetShimLoading(ws, true)
		roster.SetReviving(ws, true)
	case step.Ends():
		held.SetShimLoading(ws, false)
		roster.SetReviving(ws, false)
	}
}

// resumeKind translates the prompt queue's account of an owed resumption into
// the editor's opens' own.
func resumeKind(kind promptqueue.ResumeKind) opentabs.ResumeKind {
	switch kind {
	case promptqueue.ResumeStarting:
		return opentabs.ResumeStarting
	case promptqueue.ResumeStarted:
		return opentabs.ResumeStarted
	case promptqueue.ResumeFailed:
		return opentabs.ResumeFailed
	case promptqueue.ResumeNotNow:
		return opentabs.ResumeNotNow
	default:
		// An account the opens do not know: the coordinator records it at
		// ERROR rather than reading it as any known one.
		return opentabs.ResumeKind(0)
	}
}

// freshBootSettle answers the boot's settle: the rollout's for a fresh boot,
// none for a joining successor, whose takeover judges and pays instead.
func freshBootSettle(joining bool, controller rollout.Controller) func(ctx context.Context) {
	if joining {
		return nil
	}
	return controller.SettleBoot
}

// settleThenCheck is a fresh boot's settle, followed by the rounds of every
// deploy check owed and a judgment of every standing close request: a round or a
// judgment a crash cut short is taken up again. The check of
// a death the boot reaped is owed inside the settle, as its serving settles
// (deployCheckHook.servingSettled), so before the rounds. A successor settles
// nothing here (SETTLE nil); its takeover's deploy end runs them.
func settleThenCheck(settle func(ctx context.Context), deployCheck *deployCheckHook, closes allReconsiderer) func(ctx context.Context) {
	if settle == nil {
		return nil
	}
	return func(ctx context.Context) {
		settle(ctx)
		deployCheck.rounds()
		// A JUDGMENT A CRASH CUT SHORT is owed again: every standing close
		// request is judged once the boot has settled what it serves.
		closes.ReconsiderAll()
	}
}

// allReconsiderer owes every standing close request a judgment
// (workspace.StandingCloses).
type allReconsiderer interface {
	ReconsiderAll()
}

// deathsReaped records each death a reap of the life locks answered
// (readPredecessorDeath), and owes the merge queue lead the check of them
// (deployCheckHook.deathReaped) unless every one died with the host, which
// booted at HOSTBOOT.
func deathsReaped(logsDir string, deployCheck *deployCheckHook, log dlog.Logger, hostBoot time.Time, deaths ...daemonaddr.Death) {
	var died []predecessorDeath
	for _, death := range deaths {
		died = append(died, readPredecessorDeath(logsDir, death, hostBoot, log))
	}
	if anyCrash(died) {
		deployCheck.deathReaped()
	}
}

// silentOpenProgress is the progress of an open nobody watches: the main
// sync reopening a main workspace to tell it a failed fast-forward.
type silentOpenProgress struct{}

func (silentOpenProgress) Stage(workspace.OpenStage) {}

// buildBrowser builds the daemon's external browser opener.
//
// THE BROWSER IS OPTIONAL, and its absence is a STATE THE CONTRACT SPELLS.
// A daemon with `--no-browser`, or one on a host with neither
// $ZETTEL_BROWSER_CMD nor the pinned default binary (defaultPresent), has
// no launcher at all: the opener is nil and OpenExternal answers
// no_browser_configured rather than reporting a launch that never had
// anything to run. A malformed $ZETTEL_SLACK_TEAMS is a boot refusal,
// never a Slack team skipped. The Slack teams are answered beside the opener,
// none without one: a Slack link opens in the app only through it.
func buildBrowser(noBrowser bool, getenv func(string) string, defaultPresent bool, log dlog.Logger) (externalbrowser.Opener, externalbrowser.SlackTeams, error) {
	switch {
	case noBrowser:
		log.Warn(graphOperation, "no external browser is configured for this daemon: --no-browser was given", dlog.Context{
			"reason": "--no-browser",
		})
		return nil, nil, nil
	case getenv(externalbrowser.EnvBrowserCmd) == "" && !defaultPresent:
		log.Warn(graphOperation, "no external browser is configured for this daemon: no launcher is set and the pinned default is absent", dlog.Context{
			"reason":  "neither $" + externalbrowser.EnvBrowserCmd + " nor the pinned default launcher is present",
			"default": externalbrowser.Host.Binary,
		})
		return nil, nil, nil
	}
	slackTeams, err := externalbrowser.SlackTeamsFromEnv(getenv)
	if err != nil {
		log.Error(opSlackTeams, "the Slack teams whose links open in the Slack app could not be read", dlog.Context{"cause": err.Error()})
		return nil, nil, fmt.Errorf("zettel: read the Slack teams whose links open in the Slack app: %w", err)
	}
	log.Info(opSlackTeams, "read the Slack teams whose links open in the Slack app", dlog.Context{"teams": map[string]string(slackTeams)})
	browser, err := externalbrowser.New(externalbrowser.Config{Logger: log, SlackTeams: slackTeams})
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: build the external browser: %w", err)
	}
	return browser, slackTeams, nil
}

// opSlackChannelLinks is the boot record of whether a `#<channel-name>` of a
// workspace's text links to the channel.
const opSlackChannelLinks = "daemon.feed.slack_channel_links"

// slackChannelSubdomain answers the subdomain a `#<channel-name>` of a
// workspace's text links its channel on, "" for none (feed.Deps.SlackSubdomain).
// The channel list (slackchannels) carries no Slack workspace, so its
// subdomain is the ONE Slack team TEAMS names, the one whose permalinks open
// in the Slack app. With none, or several (which of them the list is on is not
// known), channels stay plain text, and the record says why.
func slackChannelSubdomain(teams externalbrowser.SlackTeams, log dlog.Logger) string {
	switch len(teams) {
	case 0:
		log.Info(opSlackChannelLinks, "Slack channels in a workspace's text are not linked: no Slack team opens in the Slack app", dlog.Context{
			"env": externalbrowser.EnvSlackTeams,
		})
		return ""
	case 1:
		for subdomain := range teams {
			log.Info(opSlackChannelLinks, "Slack channels in a workspace's text link to the one Slack team that opens in the Slack app", dlog.Context{
				"subdomain": subdomain,
			})
			return subdomain
		}
	}
	subdomains := slices.Sorted(maps.Keys(teams))
	log.Info(opSlackChannelLinks, "Slack channels in a workspace's text are not linked: several Slack teams open in the Slack app, and the channel list names none of them", dlog.Context{
		"env": externalbrowser.EnvSlackTeams, "subdomains": subdomains,
	})
	return ""
}

// opSuccessorEnv is the operation a spawned daemon's environment is recorded under.
const opSuccessorEnv = "daemon.rollout.successor_env"

// requireManifest reads the requirements manifest at path the way every
// spawn's environment does (userenv.SettingNames), whether or not this daemon
// was given an env file: a daemon whose manifest cannot be read refuses its
// boot at ERROR, as one without its render vocabulary does, rather than
// failing the first deploy that spawns from it.
func requireManifest(path string, log dlog.Logger) error {
	names, err := userenv.SettingNames(path)
	if err != nil {
		log.Error(graphOperation, "the requirements manifest could not be read; the boot is refused", dlog.Context{
			"manifest": path, "cause": err.Error(),
		})
		return fmt.Errorf("zettel: read the requirements manifest: %w", err)
	}
	log.Debug(graphOperation, "read the requirements manifest's per-user settings", dlog.Context{
		"manifest": path, "settings": names,
	})
	return nil
}

// successorEnviron answers a spawned daemon's environment: this process's,
// every per-user setting refreshed from the env file Emacs named
// (userenv.Successor), the settings the requirements manifest at manifest
// (paths.RequirementsManifest) declares. Each setting it changes is recorded,
// and a failure is recorded at ERROR before it fails the spawn.
func successorEnviron(manifest string, log dlog.Logger) func() ([]string, error) {
	return func() ([]string, error) {
		env, changed, err := userenv.Successor(os.Environ(), manifest)
		if err != nil {
			log.Error(opSuccessorEnv, "could not refresh the spawned daemon's per-user settings from the env file; nothing is spawned",
				dlog.Context{"manifest": manifest, "env_file": os.Getenv(userenv.EnvFile), "cause": err.Error()})
			return nil, err
		}
		for _, c := range changed {
			log.Info(opSuccessorEnv, "a per-user setting changed since this daemon started; the spawned daemon takes the env file's value",
				dlog.Context{"name": c.Name, "was_set": c.Was != "", "now_set": c.Now != ""})
		}
		return env, nil
	}
}

// opGateEmacs records which Emacs the merge gates run.
const opGateEmacs = "daemon.merge.gate_emacs"

// gateEmacsDir is the directory of the configured Emacs app's executables
// (emacsapp.BinDir), which every merge gate's PATH names first, or "" where
// the platform names no app. A manifest that names no configured Emacs
// refuses the boot: the gates would run whatever `emacs` the daemon's PATH
// found, which is the Emacs Doom's env file named when it was written, not
// the one installed now (2026-12-21: the app's rename left every ERT gate
// failing on `execvp() of 'emacs'`). A configured app whose executable is
// missing is recorded at WARN, since every ERT gate fails until it is
// installed, and the installer's own check says the same.
func gateEmacsDir(manifest, goos string, home zettelhome.Home, log dlog.Logger) (string, error) {
	dir, err := emacsapp.BinDir(manifest, goos, home)
	if err != nil {
		log.Error(graphOperation, "the configured Emacs could not be read from the requirements manifest; the boot is refused", dlog.Context{
			"manifest": manifest, "cause": err.Error(),
		})
		return "", fmt.Errorf("zettel: read the configured Emacs: %w", err)
	}
	if dir == "" {
		log.Info(opGateEmacs, "the platform names no Emacs app, so the merge gates run the emacs on the daemon's PATH", dlog.Context{
			"platform": goos,
		})
		return "", nil
	}
	if _, err := os.Stat(filepath.Join(dir, "emacs")); err != nil {
		log.Warn(opGateEmacs, "the configured Emacs app has no executable, so every ERT gate fails until it is installed", dlog.Context{
			"dir": dir, "cause": err.Error(),
		})
		return dir, nil
	}
	log.Info(opGateEmacs, "the merge gates run the configured Emacs app", dlog.Context{"dir": dir})
	return dir, nil
}

// gateEnv is what every merge gate's run adds to the test service's own
// environment: the daemon's PATH, which names the toolchains a gate builds
// and tests with (merge.Deps.GateEnv), with the configured Emacs app's
// executables (emacsDir, gateEmacsDir) ahead of it when the platform names
// one, so the gates' `emacs` is the installed app whatever the daemon's PATH
// names. A daemon with no PATH could start no gate, which is a launch defect
// and panics at the composition root.
func gateEnv(path, emacsDir string) []string {
	if path == "" {
		panic("zettel: the daemon runs with no PATH, so no merge gate could find its toolchains")
	}
	if emacsDir != "" {
		path = emacsDir + string(filepath.ListSeparator) + path
	}
	return []string{"PATH=" + path}
}

// chesscomWorkRoot answers WORKROOT, the work account's config root, as the
// Chess.com work account whose GitHub owner is pullrefs.WorkOwner: only while
// ON leaves the Chess.com features on, and empty otherwise, when every owner
// is one $ZETTEL_GITHUB_OWNERS names.
func chesscomWorkRoot(on features.Set, workRoot string) string {
	if !on.Chesscom {
		return ""
	}
	return workRoot
}

// chessBoardState is the chess boards as the daemon serves them: the feed's
// bubbles, the square clicks, the widget bundle, and the loop that
// re-publishes a changed board (chessboardrpc.Boards, or chessboardrpc.Off).
type chessBoardState interface {
	feed.ChessBoards
	server.ChessSquares
	http.Handler
	Run(ctx context.Context, apply func([]chessboardrpc.Session)) error
}

// opChessBoards is the boot record of which chess boards the daemon serves.
const opChessBoards = "daemon.chessboard.compose"

// buildChessBoards answers the chess boards ON leaves on: the chess board
// service's, dialled on SOCKET, while the Chess.com features are on, and
// otherwise chessboardrpc.Off, which dials nothing.
func buildChessBoards(ctx context.Context, on features.Set, socket string, log dlog.Logger) (chessBoardState, error) {
	if !on.Chesscom {
		log.Info(opChessBoards, "the chess board service is not dialled: the Chess.com features are off", dlog.Context{
			"branch": "off", "env": features.EnvChesscom,
		})
		return chessboardrpc.Off{}, nil
	}
	rpc, closeIdle := chessboardrpc.Dial(socket)
	boards, err := chessboardrpc.New(chessboardrpc.Deps{RPC: rpc, CloseIdle: closeIdle, Log: log, Life: ctx})
	if err != nil {
		return nil, fmt.Errorf("zettel: build the chess boards: %w", err)
	}
	return boards, nil
}

// slackChannelState is the user's Slack channels as the daemon serves them:
// the composer's list and the feed's channel links (slackchannels.Directory,
// or slackchannels.Off).
type slackChannelState interface {
	server.SlackChannels
	feed.SlackChannelSource
}

// slackParams are what buildSlack builds the Slack features from.
type slackParams struct {
	// On are the features that are on; the Slack features build nothing
	// while off.
	On features.Set
	// Mocked is a daemon whose vendors are mocked or forbidden (every test),
	// which never reaches the real GNS.
	Mocked bool
	// Browser opens a sign-in's page; nil for a daemon without one.
	Browser externalbrowser.Opener
	// Scripts runs gns.
	Scripts gnsauth.Runner
	// Home is the directory gns runs in.
	Home string
	// WorkEmail answers the work account's email, whose Chrome profile a
	// sign-in's page opens in.
	WorkEmail func(ctx context.Context) (string, error)
	Log       dlog.Logger
}

// opSlackFeatures is the boot record of whether the Slack features are built.
const opSlackFeatures = "daemon.slack.compose"

// buildSlack builds the Slack features: the channel directory read through
// gns, and the GNS sign-in renewer that keeps gns's credential alive. With the
// Slack features off nothing is built, gns is never run, and the channels
// answer off (slackchannels.Off); the renewer is nil.
//
// THE GNS SIGN-IN IS KEPT ALIVE (gnsauth): a gns call GNS refuses starts a
// device-code sign-in whose page opens in the WORK account's Chrome profile,
// and a standing probe notices a credential that expires while nothing of
// the daemon's own is calling gns. Without a browser there is nowhere to open
// the page, so the renewer is not built and says so.
func buildSlack(ctx context.Context, p slackParams) (*gnsauth.Renewer, slackChannelState, error) {
	if !p.On.Slack {
		p.Log.Info(opSlackFeatures, "the Slack features are off: gns is never run, and no GNS sign-in is kept alive", dlog.Context{
			"branch": "off", "env": features.EnvSlack,
		})
		return nil, slackchannels.Off{}, nil
	}
	var renewer *gnsauth.Renewer
	switch {
	case p.Mocked:
		// A daemon with its vendors mocked or forbidden (every test sets one)
		// never reaches the real GNS, so it has no credential to keep alive,
		// and no test can open a browser page.
		p.Log.Info(opGNSAuth, "the GNS sign-in is not kept alive: the daemon runs with its vendors mocked or forbidden", dlog.Context{
			"branch": "mocked",
		})
	case p.Browser == nil:
		p.Log.Info(opGNSAuth, "the GNS sign-in is not kept alive: the daemon has no browser to open its page in", dlog.Context{
			"branch": "no-browser",
		})
	default:
		var err error
		renewer, err = gnsauth.New(gnsauth.Deps{
			Run: p.Scripts, Dir: p.Home, Open: p.Browser, WorkEmail: p.WorkEmail,
			Clock: clock.System{}, Life: ctx, Log: p.Log, Env: gnsEnv,
		})
		if err != nil {
			return nil, nil, fmt.Errorf("zettel: build the GNS sign-in renewer: %w", err)
		}
	}
	// THE DAEMON'S ONE WAY TO SLACK: every gns call of the channel list runs
	// through this client, and every call gns refuses is shown to the sign-in
	// renewer when one keeps the sign-in alive.
	var observeGNS func(output string) bool
	if renewer != nil {
		observeGNS = renewer.Observe
	}
	gns, err := gnsclient.New(gnsclient.Config{Log: p.Log, Observe: observeGNS})
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: build the Slack leaf: %w", err)
	}
	// A failed channel read waits for the renewer's next completed sign-in
	// or its back-off; with no renewer nothing renews, so only the back-off
	// ends the wait.
	renewals := func() uint64 { return 0 }
	if renewer != nil {
		renewals = renewer.Renewals
	}
	channels, err := slackchannels.New(slackchannels.Deps{
		Read:     slackchannels.GNSReader(gns),
		Now:      time.Now,
		Life:     ctx,
		Log:      p.Log,
		Renewals: renewals,
	})
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: build the Slack channels: %w", err)
	}
	return renewer, channels, nil
}

// opGNSAuth is the operation of the records about the GNS sign-in renewer's
// composition.
const opGNSAuth = "daemon.gnsauth.compose"

// gnsEnv is the GNS environment the daemon keeps signed in.
const gnsEnv = "production"

// onBothStatusSurfaces answers one setter of a per-workspace fact that tells
// the footer's SET first and then the roster's, so the two status surfaces
// never stand on different facts: the roster projects the footer's status.
func onBothStatusSurfaces(footerSet, rosterSet func(ids.WorkspaceID, bool)) func(ids.WorkspaceID, bool) {
	return func(ws ids.WorkspaceID, on bool) {
		footerSet(ws, on)
		rosterSet(ws, on)
	}
}

// noElders is the last-daemon latch of a daemon that never joined: no older
// daemon of its state root runs, so it is closed from the start.
var noElders = func() <-chan struct{} {
	closed := make(chan struct{})
	close(closed)
	return closed
}()
