// Command agent-repld is the agent-repl daemon.
//
// Boot only: flags, the environment contracts, pprof (before any dependency is
// built), the log surfaces, the state root, the address claim and daemon.addr,
// the WSM open, joining mode, wiring the graph, serving, and an orderly exit.
// No policy lives here.
//
// NO ARGV IS REQUIRED: Emacs launches the binary with none and the state
// travels in the environment. Every flag below is an override, and -joining is
// what a successor is spawned with.
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"os/signal"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	"agent-repld/internal/account"
	"agent-repld/internal/audiooutput"
	"agent-repld/internal/chessboardrpc"
	"agent-repld/internal/daemonaddr"
	"agent-repld/internal/desktopnotify"
	"agent-repld/internal/dirpath"
	"agent-repld/internal/envc"
	"agent-repld/internal/features"
	"agent-repld/internal/loginrpc"
	"agent-repld/internal/newsdigestfront"
	"agent-repld/internal/resourcesclient"
	"agent-repld/internal/rollout"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/testsclient"
	"agent-repld/internal/watcherrpc"
	"agent-repld/internal/wifirpc"
	"agent-repld/internal/wsm"
	"agent-repld/internal/zettelclient"
)

// exitSuccess is the status of a run that ended with nothing wrong -- and of a
// -probe-boot-claim run that found the claim FREE.
const exitSuccess = 0

// exitFailure is the status a daemon that could not start returns.
const exitFailure = 2

// exitClaimLost is the status an UNFLAGGED second daemon returns: it lost the
// boot-exclusivity claim to the incumbent and exited without disturbing it. It
// is distinct from a failure because nothing went wrong — a daemon was already
// serving, which is what the claim exists to establish.
const exitClaimLost = 3

// probeBootClaim answers whether this state root's boot claim is held.
//
// It resolves the state root exactly as the boot does -- the same flag, the
// same environment contract -- so the claim it asks about is the claim a
// daemon booting here would race for, and never a different directory's.
func probeBootClaim(opts options) error {
	contracts := envc.Load().WithStateDir(opts.stateDir)
	layout, err := stateroot.Root(opts.stateDir, contracts.StateDir())
	if err != nil {
		return fmt.Errorf("agent-repld: resolve the state root: %w", err)
	}
	return daemonaddr.ProbeBootClaim(layout.DaemonAddr())
}

// options is the parsed command line. Every field is an override of an
// environment contract or of a path the daemon would otherwise derive.
type options struct {
	// stateDir overrides $AGENT_REPL_STATE_DIR.
	stateDir string
	// fake overrides $AGENT_REPL_FAKE: spawn shims with --fake and use the
	// classifier's scripted heuristic.
	fake bool
	// joining is the incumbent daemon's address. Set, this process is a
	// joining successor: it takes ownership workspace by workspace and
	// publishes daemon.addr only once it owns every one.
	joining string
	// pprof is the OPT-IN profiling surface: a unix socket path or an
	// explicitly loopback host:port. Empty is OFF and is the default.
	pprof string
	// metricsRoot is the ALWAYS-ON metrics surface's root
	// (agentrepl/logging/metrics): the listener advertises its target file
	// under it. Empty is OFF; the production launcher passes it.
	metricsRoot string
	// webapp is the webapp dist directory served on the daemon's one origin.
	webapp string
	// shim is agent-shim/claude/shim/dist/main.js.
	shim string
	// node is the node binary that runs the shim.
	node string
	// holder is the daemon's socket holder's control socket: the daemon
	// holding the boot claim takes the shared listener from it and advertises
	// its address (docs/investigations/2026-11-18-stable-sockets-design.md).
	// Required: run refuses a daemon with none.
	holder string
	// storeSocket is the store's unix socket. This flag BEATS
	// $AGENT_REPL_STORE_SOCKET, which in turn beats the default.
	storeSocket string
	// zettelSocket is the zettel service's unix socket. This flag BEATS
	// $AGENT_REPL_ZETTEL_SOCKET, which in turn beats the default.
	zettelSocket string
	// launcherSocket is the launcher's unix socket, which every macOS banner
	// is handed to. This flag BEATS $AGENT_REPL_LAUNCHER_SOCKET, which in
	// turn beats the default.
	launcherSocket string
	// testsSocket is the test service's unix socket, which every merge
	// queue gate runs on. This flag BEATS $AGENT_REPL_TESTS_SOCKET, which in
	// turn beats the default.
	testsSocket string
	// wifiSocket is the persistent-wifi service's unix socket, which the
	// topbar's mode change passes through and the standing is followed on.
	// This flag BEATS $AGENT_REPL_PERSISTENT_WIFI_SOCKET, which in turn beats
	// the default.
	wifiSocket string
	// watcherSocket is the Watcher service's unix socket, which every
	// GitHub and Slack verb passes through. This flag BEATS
	// $AGENT_REPL_WATCHER_SOCKET, which in turn beats the default.
	watcherSocket string
	// loginSocket is the Login service's unix socket, which the daemon dials to
	// pass the login verbs through. Unset, the default beside the other
	// services' sockets.
	loginSocket string
	// chessboardSocket is the chess board service's unix socket, which the
	// feed's boards and square clicks pass through and the change watch is
	// followed on. This flag BEATS $AGENT_REPL_CHESSBOARD_SOCKET, which in
	// turn beats the default.
	chessboardSocket string
	// newsDigestSocket is the news digest service's unix socket, which the
	// dismissal and the refresh pass through and the standing digest is
	// followed on. This flag BEATS $AGENT_REPL_NEWS_DIGEST_SOCKET, which in
	// turn beats the default.
	newsDigestSocket string
	// resourcesSocket is the Resource Manager's unix socket, which the
	// storage prune and the worktree reap pass through, and the memory
	// popups' samples and the restart windows go to. This flag BEATS
	// $AGENT_REPL_RESOURCES_SOCKET, which in turn beats the default.
	resourcesSocket string
	// promptsDir is the prompts/ directory the briefs are read from at use
	// time.
	promptsDir string
	// features are the optional features the user turned on
	// ($AGENT_REPL_CHESSCOM, $AGENT_REPL_SLACK): what of the daemon is built.
	features features.Set
	// multiRepoConfigDir is the account config root for workspaces under
	// $MULTI_REPO_ROOT.
	multiRepoConfigDir string
	// defaultConfigDir is the account config root for every other workspace.
	defaultConfigDir string
	// idleCutoff is how long a session may go unengaged before the idle sweep
	// parks it.
	idleCutoff time.Duration
	// foldStandDownDelay is how long a session a collapse folded keeps
	// running before it is stood down; zero is drain.FoldStandDownDelay.
	foldStandDownDelay time.Duration
	// noBrowser states that this daemon has NO external browser configured.
	// It is the operator's explicit spelling of the condition
	// OpenExternalError.no_browser_configured describes; without it the graph
	// only reaches that state on a host where neither
	// $AGENT_REPL_BROWSER_CMD nor the pinned default binary exists.
	noBrowser bool
	// feedTailRetention is how many published rows one feed retains for a
	// tail's replay. It is what makes WatchFeed's `token_expired` refusal
	// reachable at all: below it a re-opened tail's pinned start is still in
	// the log, above it the token is expired and the client must re-open.
	feedTailRetention int
	// familyNotices is whether a child's siblings, and the child itself, are
	// told of its family when it is created or adopted
	// (workspacenotice.Deps.FamilyNotices). Off unless
	// AGENT_REPL_SIBLING_NOTICES turns it on (owner ruling, 2026-11-15:
	// every family notice started a turn in every sibling).
	familyNotices bool
	// footerMomentaryDwell is how long a MOMENTARY footer status
	// (`interrupted`, `loading`) stands before the daemon's own successor push
	// retires it. It is a real product window — the reader has to be able to
	// see the status — and therefore a real wait for anything that observes
	// its retirement, which is why it is overridable at all. Zero leaves
	// footer.DefaultMomentaryDwell in force.
	footerMomentaryDwell time.Duration
	// startedIn is the directory this process was started in, before main
	// moved it to stableDir; empty when run is called in-process.
	startedIn string
	// probeBootClaim asks ONE question and starts no daemon: is the boot claim
	// of this state root held right now? It is how Emacs watches a daemon
	// depart -- the claim, not daemon.addr, is what "the previous daemon is
	// gone" means, because the address is withdrawn at the start of a shutdown
	// and the claim is released only when the process ends.
	probeBootClaim bool
	// layoutVersion asks ONE question and starts no daemon: which state
	// layout does this binary write? A deploy asks it of the STAGED binary
	// before it decides between a handover and a restart, because a joining
	// successor carries an older layout forward by additive steps alone
	// (wsm.OpenJoining; see rollout.Controller.Restart).
	layoutVersion bool
	// migrationKindFrom asks ONE question and starts no daemon: what do the
	// migration steps from this layout up to the binary's own mean for the
	// build that wrote it -- additive or breaking? A deploy asks it of the
	// STAGED binary when the layouts differ: an additive chain is handed over
	// (the joining successor applies it, wsm.OpenJoining), a breaking one is
	// restarted across. Zero is unset.
	migrationKindFrom int
	// replacing marks a daemon spawned by an incumbent RESTARTING across a
	// state layout change: it waits for the incumbent's boot claim for
	// rollout.ReplacementClaimWait rather than the ordinary bound, because the
	// incumbent spawns it just before its own orderly exit and that exit --
	// streams closed, loops joined, the state handle released -- is what
	// frees the claim.
	replacing bool
	// inherited is the CONFIGURATION argv every daemon this one spawns
	// inherits (newFlagSets): each configuration flag that was set, as parsed,
	// and no boot flag.
	inherited []string
}

// commandNames are the first arguments main answers as a command rather than
// booting the daemon, sorted.
func commandNames() []string {
	names := []string{deployVerb, callVerb, audiooutput.Verb}
	for noun := range cliNouns {
		names = append(names, noun)
	}
	slices.Sort(names)
	return names
}

// accountRoots are the account resolver's roots as this daemon was launched
// with them: both config-root flags, and the multi-repo root from GETENV.
func accountRoots(opts options, getenv func(string) string) account.Roots {
	return account.Roots{
		Default:       opts.defaultConfigDir,
		MultiRepo:     opts.multiRepoConfigDir,
		MultiRepoRoot: getenv(envMultiRepoRoot),
	}
}

// envStoreSocket is the store socket's environment contract, which the
// -store-socket flag overrides.
const envStoreSocket = "AGENT_REPL_STORE_SOCKET"

// defaultStoreSocket is the store's socket when neither the flag nor the
// environment names one.
const defaultStoreSocket = "~/.cache/agent-repl/sock/store.sock"

// processStarted is when this process started, taken as the package
// initializes, before main: every boot phase is timed from it.
var processStarted = time.Now()

// defaultZettelSocket is the zettel service's socket when neither the flag nor
// the environment (zettelclient.EnvSocket) names one: the zettel service's own
// default.
const defaultZettelSocket = "~/.cache/agent-repl/sock/zettel.sock"

// defaultTestsSocket is the test service's socket when neither the flag nor
// the environment (testsclient.EnvSocket) names one: the test service's own
// default.
const defaultTestsSocket = "~/.cache/agent-repl/sock/tests.sock"

// defaultWifiSocket is the persistent-wifi service's socket when neither the
// flag nor the environment (wifirpc.EnvSocket) names one: the service's own
// default.
const defaultWifiSocket = "~/.cache/agent-repl/sock/persistent-wifi.sock"

// defaultWatcherSocket is the Watcher service's socket when neither the flag
// nor the environment (watcherrpc.EnvSocket) names one: the service's own
// default.
const defaultWatcherSocket = "~/.cache/agent-repl/sock/watcher.sock"

// defaultLoginSocket is the Login service's socket when neither the flag nor
// the environment (loginrpc.EnvSocket) names one: the service's own default.
const defaultLoginSocket = "~/.cache/agent-repl/sock/login.sock"

// defaultChessboardSocket is the chess board service's socket when neither
// the flag nor the environment (chessboardrpc.EnvSocket) names one: the
// service's own default.
const defaultChessboardSocket = "~/.cache/agent-repl/sock/chessboard.sock"

// defaultNewsDigestSocket is the news digest service's socket when neither the
// flag nor the environment (newsdigestfront.EnvSocket) names one: the service's
// own default.
const defaultNewsDigestSocket = "~/.cache/agent-repl/sock/news-digest.sock"

// defaultResourcesSocket is the Resource Manager's socket when neither the
// flag nor the environment (resourcesclient.EnvSocket) names one: the
// service's own default.
const defaultResourcesSocket = "~/.cache/agent-repl/sock/resources.sock"

func main() {
	if len(os.Args) > 1 && os.Args[1] == audiooutput.Verb {
		// THE VERB STARTS NOTHING: it prints the default audio output once.
		os.Exit(runAudioOutputVerb(audiooutput.Read, os.Stdout, os.Stderr))
	}
	if len(os.Args) > 1 && os.Args[1] == deployVerb {
		// THE VERB STARTS NOTHING: it asks the serving daemon to deploy and
		// prints the daemon's decisions.
		ctx, stop := signal.NotifyContext(context.Background(), syscall.SIGINT, syscall.SIGTERM)
		code := runDeployVerb(ctx, os.Args[2:], dialDaemon, os.Stdout, os.Stderr)
		stop()
		os.Exit(code)
	}
	if len(os.Args) > 1 && os.Args[1] == callVerb {
		// THE VERB STARTS NOTHING: it sends one unary rpc to the serving
		// daemon and prints the answer.
		ctx, stop := signal.NotifyContext(context.Background(), syscall.SIGINT, syscall.SIGTERM)
		code := runCallVerb(ctx, os.Args[2:], productionCallDeps(), os.Stdout, os.Stderr)
		stop()
		os.Exit(code)
	}
	if len(os.Args) > 1 && cliNouns[os.Args[1]] != nil {
		// THE AGENT API'S NOUNS START NOTHING: each command sends the serving
		// daemon its rpcs and prints the answers.
		ctx, stop := signal.NotifyContext(context.Background(), syscall.SIGINT, syscall.SIGTERM)
		code := runNoun(ctx, os.Args[1], os.Args[2:], productionCLIDeps(), os.Stdout, os.Stderr)
		stop()
		os.Exit(code)
	}
	opts, err := parseFlags(os.Args[0], os.Args[1:])
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(exitFailure)
	}
	if opts.layoutVersion {
		// THE ANSWER IS THE BINARY'S OWN, and it starts nothing: no state is
		// opened and nothing is logged.
		fmt.Fprintln(os.Stdout, wsm.LayoutVersion)
		os.Exit(exitSuccess)
	}
	if opts.migrationKindFrom != 0 {
		// THE ANSWER IS THE BINARY'S OWN migration list, and it starts
		// nothing: no state is opened and nothing is logged.
		os.Exit(answerMigrationKind(opts.migrationKindFrom, wsm.ChainKind, os.Stdout, os.Stderr))
	}
	if opts.probeBootClaim {
		// THE PROBE STARTS NOTHING. No log surfaces, no state root creation, no
		// signal handling: it opens the lock file, asks the kernel, and answers
		// in its exit status.
		switch err := probeBootClaim(opts); {
		case err == nil:
			os.Exit(exitSuccess)
		case errors.Is(err, daemonaddr.ErrClaimed):
			fmt.Fprintln(os.Stderr, err)
			os.Exit(exitClaimLost)
		default:
			// AN UNDECIDED CLAIM IS NOT A FREE ONE, and it must not be read as
			// one. exitFailure is the answer, and the reason is on stderr.
			fmt.Fprintln(os.Stderr, err)
			os.Exit(exitFailure)
		}
	}
	if err := accountRoots(opts, os.Getenv).Validate(); err != nil {
		// A DAEMON WITHOUT ITS ACCOUNT ROOTS NEVER REACHES THE BOOT CLAIM.
		// Refused only at the graph, a misconfigured launch waited out the
		// serving daemon's claim and took it the moment a deploy's handover
		// freed it, then exited (2026-11-15 20:07, a stray `agent-repld queue
		// -h` booted as a daemon at 19:57).
		fmt.Fprintln(os.Stderr, err)
		os.Exit(exitFailure)
	}
	startedIn, err := enterStableDir(opts, os.Getwd, os.Chdir)
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(exitFailure)
	}
	opts.startedIn = startedIn
	ctx, stop := signal.NotifyContext(context.Background(), syscall.SIGINT, syscall.SIGTERM)
	defer stop()
	switch err := run(ctx, opts, productionHooks()); {
	case err == nil:
	case errors.Is(err, daemonaddr.ErrClaimed):
		fmt.Fprintln(os.Stderr, err)
		os.Exit(exitClaimLost)
	default:
		fmt.Fprintln(os.Stderr, err)
		os.Exit(exitFailure)
	}
}

// newFlagSets declares every flag the daemon takes, bound to opts, in exactly
// one of two sets.
//
// CONFIGURATION is what this daemon IS: every daemon it spawns (a handover's
// successor, a layout restart's replacement) inherits each one that was set,
// because a spawn assembled from a curated list would differ from its
// incumbent in exactly the ways nobody thought to list.
//
// BOOT flags say how THIS process starts -- the role it boots in, or the one
// question it answers before exiting -- and no spawned daemon inherits one:
// the spawn appends its own role. A new flag is sorted by where it is
// declared, so a boot flag cannot leak into a spawn by being left off a strip
// list (the 2026-09-30 handover failure: `--replacing` inherited beside
// `--joining`).
func newFlagSets(program string, opts *options) (config, boot *flag.FlagSet) {
	config = flag.NewFlagSet(program, flag.ContinueOnError)
	config.StringVar(&opts.stateDir, "state-dir", "", "state root, overriding $AGENT_REPL_STATE_DIR")
	config.BoolVar(&opts.fake, "fake", false, "run without a real vendor: shims spawn with --fake and the classifier is scripted")
	config.StringVar(&opts.pprof, "pprof", "", "opt-in profiling surface: a unix socket path or a loopback host:port (empty is off)")
	config.StringVar(&opts.metricsRoot, "metrics-root", "", "always-on metrics surface root: the listener advertises its target file under it (empty is off)")
	config.StringVar(&opts.webapp, "webapp-dist", "", "webapp dist directory to serve")
	config.StringVar(&opts.shim, "shim-main", "", "path to the shim's dist/main.js")
	config.StringVar(&opts.node, "node", "node", "node binary that runs the shim")
	config.StringVar(&opts.holder, "holder", "", "the daemon's socket holder's control socket (required): the daemon serves the shared address it keeps")
	config.StringVar(&opts.storeSocket, "store-socket", "", "store unix socket, overriding $"+envStoreSocket)
	config.StringVar(&opts.zettelSocket, "zettel-socket", "", "zettel unix socket, overriding $"+zettelclient.EnvSocket)
	config.StringVar(&opts.launcherSocket, "launcher-socket", "", "launcher unix socket, overriding $"+desktopnotify.EnvLauncherSocket)
	config.StringVar(&opts.testsSocket, "tests-socket", "", "test service unix socket, overriding $"+testsclient.EnvSocket)
	config.StringVar(&opts.wifiSocket, "wifi-socket", "", "persistent-wifi service unix socket, overriding $"+wifirpc.EnvSocket)
	config.StringVar(&opts.watcherSocket, "watcher-socket", "", "Watcher service unix socket, overriding $"+watcherrpc.EnvSocket)
	config.StringVar(&opts.loginSocket, "login-socket", "", "Login service unix socket, overriding $"+loginrpc.EnvSocket)
	config.StringVar(&opts.chessboardSocket, "chessboard-socket", "", "chess board service unix socket, overriding $"+chessboardrpc.EnvSocket)
	config.StringVar(&opts.newsDigestSocket, "newsdigest-socket", "", "news digest service unix socket, overriding $"+newsdigestfront.EnvSocket)
	config.StringVar(&opts.resourcesSocket, "resources-socket", "", "Resource Manager service unix socket, overriding $"+resourcesclient.EnvSocket)
	config.StringVar(&opts.promptsDir, "prompts-dir", "", "prompts directory the briefs are read from")
	config.StringVar(&opts.multiRepoConfigDir, "multi-repo-config-dir", "", "account config root for workspaces under the multi-repo root")
	config.StringVar(&opts.defaultConfigDir, "default-config-dir", "", "account config root for every other workspace")
	config.DurationVar(&opts.idleCutoff, "idle-cutoff", 0, "how long a session may go unengaged before the idle sweep parks it")
	config.DurationVar(&opts.foldStandDownDelay, "fold-stand-down-delay", 0, "how long a session in a collapsed section keeps running before it is stood down (default 5m)")
	config.IntVar(&opts.feedTailRetention, "feed-tail-retention", 0, "how many published rows one feed retains for a tail's replay (0 uses the built-in default)")
	config.DurationVar(&opts.footerMomentaryDwell, "footer-momentary-dwell", 0, "how long a momentary footer status stands before its successor push retires it (0 uses the built-in default)")
	config.BoolVar(&opts.noBrowser, "no-browser", false, "this daemon has no external browser: OpenExternal answers no_browser_configured")

	boot = flag.NewFlagSet(program, flag.ContinueOnError)
	boot.StringVar(&opts.joining, "joining", "", "address of the incumbent daemon to take over from")
	boot.BoolVar(&opts.probeBootClaim, "probe-boot-claim", false, "report whether this state root's boot claim is held and exit: 0 free, 3 held, 2 undecided")
	boot.BoolVar(&opts.layoutVersion, rollout.LayoutVersionFlagName, false, "print the state layout version this binary writes and exit")
	boot.IntVar(&opts.migrationKindFrom, rollout.MigrationKindFromFlagName, 0, "print whether the migrations from this state layout to the binary's own are additive or breaking and exit")
	boot.BoolVar(&opts.replacing, rollout.ReplacingFlagName, false, "this daemon replaces an incumbent restarting across a state layout change: wait longer for its boot claim")
	return config, boot
}

// parseFlags parses the command line. It is separate from main so the flag set
// is testable without running the daemon.
//
// Both sets of newFlagSets parse as ONE command line, and opts.inherited is
// what a spawned daemon inherits: every CONFIGURATION flag that was set, as
// `--name=value` from its parsed value, and never a boot flag.
func parseFlags(program string, args []string) (options, error) {
	var opts options
	config, boot := newFlagSets(program, &opts)
	fs := flag.NewFlagSet(program, flag.ContinueOnError)
	for _, set := range []*flag.FlagSet{config, boot} {
		set.VisitAll(func(f *flag.Flag) { fs.Var(f.Value, f.Name, f.Usage) })
	}
	if err := fs.Parse(args); err != nil {
		return options{}, err
	}
	if fs.NArg() > 0 {
		// AN ARGUMENT THAT IS NOT A FLAG IS NEVER IGNORED: the flag package
		// stops at it and leaves it unparsed, so a mistyped or unknown command
		// (`agent-repld queue -h`, 2026-11-15) would otherwise boot a daemon.
		return options{}, fmt.Errorf("%s: %q is not a command (the commands are %s), and the daemon takes only flags", program, fs.Arg(0), strings.Join(commandNames(), ", "))
	}
	opts.inherited = []string{}
	fs.Visit(func(f *flag.Flag) {
		if config.Lookup(f.Name) != nil {
			opts.inherited = append(opts.inherited, "--"+f.Name+"="+f.Value.String())
		}
	})
	if opts.replacing && opts.joining != "" {
		return options{}, fmt.Errorf("%s: -%s and -joining are exclusive: a replacement boots as the incumbent, a successor joins one", program, rollout.ReplacingFlagName)
	}
	storeSocket, err := resolveSocket("store", opts.storeSocket, os.Getenv(envStoreSocket), defaultStoreSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.storeSocket = storeSocket
	zettelSocket, err := resolveSocket("zettel", opts.zettelSocket, os.Getenv(zettelclient.EnvSocket), defaultZettelSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.zettelSocket = zettelSocket
	launcherSocket, err := resolveSocket("launcher", opts.launcherSocket, os.Getenv(desktopnotify.EnvLauncherSocket), desktopnotify.DefaultLauncherSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.launcherSocket = launcherSocket
	testsSocket, err := resolveSocket("tests", opts.testsSocket, os.Getenv(testsclient.EnvSocket), defaultTestsSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.testsSocket = testsSocket
	wifiSocket, err := resolveSocket("persistent-wifi", opts.wifiSocket, os.Getenv(wifirpc.EnvSocket), defaultWifiSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.wifiSocket = wifiSocket
	watcherSocket, err := resolveSocket("watcher", opts.watcherSocket, os.Getenv(watcherrpc.EnvSocket), defaultWatcherSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.watcherSocket = watcherSocket
	loginSocket, err := resolveSocket("login", opts.loginSocket, os.Getenv(loginrpc.EnvSocket), defaultLoginSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.loginSocket = loginSocket
	chessboardSocket, err := resolveSocket("chessboard", opts.chessboardSocket, os.Getenv(chessboardrpc.EnvSocket), defaultChessboardSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.chessboardSocket = chessboardSocket
	newsDigestSocket, err := resolveSocket("news-digest", opts.newsDigestSocket, os.Getenv(newsdigestfront.EnvSocket), defaultNewsDigestSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.newsDigestSocket = newsDigestSocket
	resourcesSocket, err := resolveSocket("resources", opts.resourcesSocket, os.Getenv(resourcesclient.EnvSocket), defaultResourcesSocket, os.UserHomeDir)
	if err != nil {
		return options{}, err
	}
	opts.resourcesSocket = resourcesSocket
	on, err := features.FromEnv(os.Getenv)
	if err != nil {
		return options{}, err
	}
	opts.features = on
	retention, err := resolveFeedTailRetention(opts.feedTailRetention, os.Getenv(envFeedTailRetention))
	if err != nil {
		return options{}, err
	}
	opts.feedTailRetention = retention
	family, err := resolveFamilyNotices(os.Getenv(envSiblingNotices))
	if err != nil {
		return options{}, err
	}
	opts.familyNotices = family
	dwell, err := resolveFooterMomentaryDwell(opts.footerMomentaryDwell, os.Getenv(envFooterMomentaryDwell))
	if err != nil {
		return options{}, err
	}
	opts.footerMomentaryDwell = dwell
	return opts, nil
}

// envFooterMomentaryDwell is the footer dwell's test knob. It BEATS the flag,
// exactly as the feed tail retention's does: a test that sets it must not also
// have to know how the daemon was launched.
const envFooterMomentaryDwell = "AGENT_REPL_FOOTER_MOMENTARY_DWELL"

// resolveFooterMomentaryDwell applies the dwell's precedence: the environment
// beats the flag, and zero means the footer resolver's own default.
//
// A MALFORMED OR NON-POSITIVE VALUE IS A REFUSAL, never a fall-through: a knob
// that silently did nothing would make the suite it was set for lie about how
// long the daemon actually held the status.
func resolveFooterMomentaryDwell(flagValue time.Duration, envValue string) (time.Duration, error) {
	if envValue != "" {
		return parsePositiveDuration(envFooterMomentaryDwell, envValue)
	}
	if flagValue < 0 {
		return 0, fmt.Errorf("agent-repld: -footer-momentary-dwell=%s is not a positive duration", flagValue)
	}
	return flagValue, nil
}

// envFeedTailRetention is the feed tail retention's test knob. It BEATS the
// flag: a test that sets it must not also have to know how the daemon was
// launched.
const envFeedTailRetention = "AGENT_REPL_FEED_TAIL_RETENTION"

// resolveFeedTailRetention applies the retention's precedence: the environment
// beats the flag, and zero means the resolver's own default.
//
// A MALFORMED OR NON-POSITIVE VALUE IS A REFUSAL, never a fall-through: a test
// knob that silently did nothing would make the suite it was set for lie.
func resolveFeedTailRetention(flagValue int, envValue string) (int, error) {
	if envValue != "" {
		rows, err := strconv.Atoi(envValue)
		if err != nil {
			return 0, fmt.Errorf("agent-repld: %s=%q is not a whole number of rows: %w", envFeedTailRetention, envValue, err)
		}
		if rows <= 0 {
			return 0, fmt.Errorf("agent-repld: %s=%q is not a positive number of rows", envFeedTailRetention, envValue)
		}
		return rows, nil
	}
	if flagValue < 0 {
		return 0, fmt.Errorf("agent-repld: -feed-tail-retention=%d is not a positive number of rows", flagValue)
	}
	return flagValue, nil
}

// envSiblingNotices turns family notices on: "on" or "off", unset meaning
// off (owner ruling, 2026-11-15).
const envSiblingNotices = "AGENT_REPL_SIBLING_NOTICES"

// resolveFamilyNotices reads envSiblingNotices. A value other than "on",
// "off" or empty is a refusal, never a fall-through to either.
func resolveFamilyNotices(envValue string) (bool, error) {
	switch envValue {
	case "", "off":
		return false, nil
	case "on":
		return true, nil
	}
	return false, fmt.Errorf("agent-repld: %s=%q is neither \"on\" nor \"off\"", envSiblingNotices, envValue)
}

// resolveSocket applies a service socket's precedence: the flag beats the
// environment, which beats FALLBACK under the home directory. Whichever wins
// goes through dirpath.Absolute, so a `~` is expanded and a relative socket is
// refused. The home directory is asked for only when the winner needs it, and
// a daemon that cannot name it then does not boot: it used to fall back to the
// bare relative default, a socket nobody listens on. SERVICE names the socket
// in an error.
func resolveSocket(service, flagValue, envValue, fallback string, userHome func() (string, error)) (string, error) {
	chosen := firstNonEmpty(flagValue, envValue, fallback)
	home := ""
	if strings.HasPrefix(chosen, "~") {
		h, err := userHome()
		if err != nil {
			return "", fmt.Errorf("agent-repld: resolve the home directory the %s socket %q is under: %w", service, chosen, err)
		}
		home = h
	}
	socket, err := dirpath.Absolute(chosen, home)
	if err != nil {
		return "", fmt.Errorf("agent-repld: resolve the %s socket: %w", service, err)
	}
	return socket, nil
}

// answerMigrationKind prints what the migration steps from a running layout up
// to this binary's own mean for the build that wrote it, and answers the exit
// status: success with `additive` or `breaking` on stdout, failure with the
// reason on stderr when no chain reaches this binary's layout. chainKind is
// wsm.ChainKind, the binary's own migration list.
func answerMigrationKind(from int, chainKind func(int) (wsm.MigrationKind, error), stdout, stderr io.Writer) int {
	kind, err := chainKind(from)
	if err != nil {
		fmt.Fprintln(stderr, err)
		return exitFailure
	}
	fmt.Fprintln(stdout, kind)
	return exitSuccess
}
