// Package harness runs a REAL agent-repld process against FAKES of every
// neighbor: a fake shim.v1 server, fake git repositories, a temp state root, a
// fake store socket path nothing listens on, and a fake webapp dist. It never
// runs the real shim, the real store, Emacs or the webapp, and never calls the
// vendor.
//
// # The flags and environment the harness relies on
//
// These are the daemon's contracted names (ARCHITECTURE.md, the kickoff
// rulings) plus the four the harness had to choose for the fakes. The
// production agents must honor every one of them.
//
// All of these are the BINDING spellings from daemon/AGENTS.md. The harness
// invents nothing.
//
// Flags:
//
//	--state-dir <dir>                the state root (a fresh temp dir per test)
//	--fake                           the shim's offline scripted SDK and the -fake classifier
//	--node <bin>                     the interpreter the shim is spawned with (the fakeshim binary here)
//	--shim-main <path>               the shim entry point (a placeholder file here)
//	--webapp-dist <dir>              the webapp assets served at /
//	--store-socket <path>            the store socket passed explicitly to every shim
//	--prompts-dir <dir>              the prompts directory the briefs are read from
//	--default-config-dir <dir>       the default account root
//	--multi-repo-config-dir <dir>    the account root for workspaces under MULTI_REPO_ROOT
//	--joining <addr>                 blue-green successor of the incumbent at the address
//	--idle-cutoff <duration>         the hibernation idle cutoff
//	--pprof <addr>                   the opt-in local-only profiling listener
//
// Environment:
//
//	AGENT_REPL_STATE_DIR                  the state root
//	AGENT_REPL_FORBID_VENDOR_CALLS=1      set in every spawned process
//	AGENT_REPL_TEST_SQLITE_UNSYNCED=1     the state database skips SQLite's forced flushes
//	AGENT_REPL_STORE_SOCKET               the store socket a flag beats
//	MULTI_REPO_ROOT                       the tree whose workspaces use the multi-repo account
//	AGENT_REPL_LOCK_DIR                   redirects ~/.cache/agent-repl/run for the kernel locks
//	AGENT_REPL_HIBERNATE_IDLE_CUTOFF_MS   compresses the idle cutoff
//	AGENT_REPL_BROWSER_CMD                the external browser launcher for OpenExternal
//	AGENT_REPL_NOTIFIER_CMD               the desktop banner program (a recorder)
//	AGENT_REPL_CHIME_CMD                  the banner sound player and the reading's player (a recorder)
//	AGENT_REPL_SAY_CMD                    the banner speech program (a recorder)
//	AGENT_REPL_AUDIO_OUTPUT_CMD           the audio-output reader (a recorder printing the built-in speakers)
//	AGENT_REPL_BLUETOOTH_CMD              the Bluetooth class reader (a recorder printing no device)
//	AGENT_REPL_PERSISTENT_WIFI_TOOLS_DIR  the fake pmset/networksetup/ipconfig/sudo the persistent-wifi controller runs
//	AGENT_REPL_PERSISTENT_WIFI_HOTSPOT    the hotspot it joins (FakeHotspot)
//	AGENT_REPL_PERSISTENT_WIFI_LID        the fake lid it hears (FakeLid)
//	AGENT_REPL_PERSISTENT_WIFI_POWER_SOURCE the fake power source it hears (FakePowerSource)
//	AGENT_REPL_CLAUDE_BIN                 the claude binary for the login pty and the classifier
//	AGENT_REPL_DEPLOY_BUILDER             replaces the deploy's build (the harness's stages what runs)
//
// Fake-shim-only (read by the fake, never by the daemon; they ride the
// daemon's own environment into the spawned shim):
//
//	FAKESHIM_PROFILE_DIR   per-workspace startup profiles
//	FAKESHIM_BUILD_SHA     the runtime shim_build_sha the fake reports
//
// # Discipline
//
// Nothing in the harness sleeps to synchronize. Every wait is a channel
// receive or a file poll bounded by the test's context, and every spawned
// process is killed from a t.Cleanup so a failing test leaks nothing.
package harness

import (
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"agent-repld/internal/buildid"
	"agentrepl/testrun/testenv"
)

// Binaries built once per `go test` run by Main.
var (
	daemonBinary     string
	fakeshimBinary   string
	gitBinary        string
	testsBinary      string
	wifiBinary       string
	loginBinary      string
	chessboardBinary string
	newsDigestBinary string
	resourcesBinary  string
	buildErr         error
	// checkoutRepo is the real repository root every daemon's own pinned
	// checkout is laid from (newDaemonCheckout); runPinned sets it once.
	checkoutRepo string
)

// Main builds the daemon and the fake shim, runs the suite, and reports the
// status the caller should exit with. A suite's TestMain is exactly:
//
//	func TestMain(m *testing.M) { os.Exit(harness.Main(m)) }
func Main(m *testing.M) int {
	module, err := moduleRoot()
	if err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	return MainAt(m, module)
}

// MainAt is Main, except the daemon module root is given explicitly instead
// of discovered by walking up from the working directory. A suite outside the
// agent-repld module (agentrepl/e2e) cannot use the cwd-walk — its own
// go.mod would be found first, since the walk stops at the nearest one — so
// it resolves its own relative path to daemon/ and calls this instead of
// Main.
func MainAt(m *testing.M, module string) int {
	if err := useDefaultArtifacts(); err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	return WithRunRoot(func() int { return mainIn(m, module, runRoot) })
}

// WithRunRoot runs body inside a fresh, owner-locked run root (runroot.go),
// after reclaiming every dead run's leftovers, and removes the root when body
// returns. MainAt runs the whole suite through it; a package that uses the
// harness's temp helpers without the daemon builds (the harness's own tests)
// calls it from its TestMain directly.
func WithRunRoot(body func() int) int {
	// Refused before anything else runs: a run at normal priority is the
	// overload background.go records, and nothing it does first is worth that.
	if err := requireBackgroundPriority(os.Getenv); err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	// A dead run's leftovers are reclaimed BEFORE this run adds its own. A
	// reclaim that fails is a failed run, never a shrug: the leftovers are
	// exactly the disk and the CPU the suite cannot spare.
	space, err := hostRunRoots()
	if err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	if _, err := TimedStep(os.Stderr, "harness", "reclaim the dead run roots", func() (struct{}, error) { return struct{}{}, space.reclaimDeadRuns() }); err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	root, lock, err := space.newRunRoot()
	if err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	defer os.RemoveAll(root)
	defer lock.Close()
	runRoot = root
	// Every t.TempDir, every child's temp file and the go builds land under
	// the run root, so a run that dies abnormally leaves exactly one
	// directory for the next run to reclaim.
	if err := os.Setenv("TMPDIR", root); err != nil {
		fmt.Fprintln(os.Stderr, "harness: point TMPDIR at the run root:", err)
		return 1
	}
	return body()
}

// RunRoot is this run's owner-locked root, for a suite's own per-run files.
// Empty before WithRunRoot.
func RunRoot() string { return runRoot }

func mainIn(m *testing.M, module, root string) int {
	// A TEST RUN BUILDS THE PROGRAMS ONCE (testenv.Programs): the daemon, the
	// fake shim and the mocked git come from its programs directory, the
	// daemon already linked to that same mocked git. Outside a run, this
	// process builds each itself, into one directory made on the first build.
	dir := ""
	binDir := func() (string, error) {
		if dir != "" {
			return dir, nil
		}
		made, err := os.MkdirTemp(root, "agent-repl-integration-bin-")
		if err != nil {
			return "", fmt.Errorf("harness: binary dir: %w", err)
		}
		dir = made
		return dir, nil
	}
	for _, b := range []struct {
		path      *string
		name, pkg string
		// dir is the module the build runs in, the daemon's when empty.
		dir     string
		covered bool
		// links are the -ldflags -X bindings the build sets, read when it
		// runs.
		links func() []string
	}{
		// The scripted `git`, FIRST: the daemon is linked to it. It is built
		// under its real name because it is placed first on the daemon's
		// PATH: nothing in a test ever reaches the real binary.
		{&gitBinary, "git", "./integration/fakegit/git", "", false, nil},
		{&fakeshimBinary, "fakeshim", "./integration/fakeshim", "", false, nil},
		// ONLY THE DAEMON IS INSTRUMENTED. The two fakes are harness
		// scaffolding, not a system under test, and both inherit the
		// daemon's environment when they run — an instrumented fake would
		// write its counters into the daemon's own GOCOVERDIR and appear in
		// the daemon's profile as covered "production" code.
		// THE DAEMON RUNS THE MOCKED GIT BY CONSTRUCTION: it is linked in as
		// the daemon's git binary, so no PATH a test or a child sets can
		// reach the host's git.
		{&daemonBinary, "agent-repld", "./cmd/agent-repld", "", true, func() []string { return []string{MockedGitLink(gitBinary), NoGitHubLink, NoSlackLink} }},
		// THE TEST SERVICE EVERY DAEMON'S MERGE GATES RUN ON (testservice.go):
		// a real one, as our own system, never the owner's.
		{&testsBinary, "agent-repl-tests", ".", filepath.Join(filepath.Dir(module), "testservice"), false, nil},
		// THE PERSISTENT-WIFI SERVICE EVERY DAEMON'S TOPBAR CHANGES THE MODE
		// THROUGH (wifiservice.go): a real one over the fake host, never the
		// owner's.
		{&wifiBinary, "agent-repl-wifi", "./cmd/agent-repl-wifi", "", false, nil},
		// THE LOGIN SERVICE EVERY DAEMON'S LOGIN VERBS PASS THROUGH TO
		// (loginservice.go): a real one over the fake vendor binary, never the
		// owner's.
		{&loginBinary, "agent-repl-login", "./cmd/agent-repl-login", "", false, nil},
		// THE CHESS BOARD SERVICE EVERY DAEMON'S FEED BOARDS RUN ON
		// (chessboardservice.go): a real one with no checkout to resolve,
		// never the owner's.
		{&chessboardBinary, "agent-repl-chessboard", "./cmd/agent-repl-chessboard", "", false, nil},
		// THE NEWS DIGEST SERVICE EVERY DAEMON'S DIGEST COMES FROM
		// (newsdigestservice.go): a real one over the test's own sources, never
		// the owner's.
		{&newsDigestBinary, "agent-repl-newsdigest", "./cmd/agent-repl-newsdigest", "", false, nil},
		// THE RESOURCE MANAGER EVERY DAEMON'S MEASURES AND SWEEPS GO
		// THROUGH (resourcesservice.go): a real one, never the owner's. Its
		// reaper runs git, so it is linked to the mocked git as the daemon
		// is: no PATH a test or a child sets can reach the host's git.
		{&resourcesBinary, "agent-repl-resources", "./cmd/agent-repl-resources", "", false, func() []string { return []string{MockedGitLink(gitBinary)} }},
	} {
		path, err := testenv.ProgramOr(os.Getenv, b.name, func() (string, error) {
			d, err := binDir()
			if err != nil {
				return "", err
			}
			out := filepath.Join(d, b.name)
			// An instrumented build when coverage is on; the plain build
			// otherwise. `-cover` changes only what the binary WRITES, never
			// what it does.
			// -buildvcs=false: a test build never asks git to stamp the binary
			// (no test runs real git, owner rule).
			buildArgs := []string{"build", "-buildvcs=false"}
			if b.covered {
				buildArgs = append(buildArgs, CoverageBuildArgs(CoverageRoot())...)
			}
			if b.links != nil {
				buildArgs = append(buildArgs, "-ldflags="+strings.Join(b.links(), " "))
			}
			buildArgs = append(buildArgs, "-o", out, b.pkg)
			cmd := exec.Command("go", buildArgs...)
			cmd.Dir = module
			if b.dir != "" {
				cmd.Dir = b.dir
			}
			cmd.Stderr = os.Stderr
			cmd.Stdout = os.Stderr
			if _, err := TimedStep(os.Stderr, "harness", "go build "+b.pkg, func() (struct{}, error) { return struct{}{}, cmd.Run() }); err != nil {
				return "", fmt.Errorf("harness: go build %s: %w", b.pkg, err)
			}
			return out, nil
		})
		if err != nil {
			// Recorded as well as fatal here: DaemonBinary reports it to any
			// test that asks for the daemon.
			buildErr = err
			fmt.Fprintln(os.Stderr, buildErr)
			return 1
		}
		*b.path = path
	}
	// The template checkout is this process's own, and every daemon lays its
	// own beside its state (newDaemonCheckout), so none is ever shared.
	return runPinned(m, module, root)
}

// runPinned lays out the suite's template checkout under parent, self-checks
// the build identity against it, states the pinned elisp build once, and runs
// the suite. Every daemon then lays its own checkout from the same repository
// (newDaemonCheckout).
func runPinned(m *testing.M, module, parent string) int {
	checkoutRepo = filepath.Dir(module)
	template, err := TimedStep(os.Stderr, "harness", "lay the pinned checkout", func() (string, error) {
		return newPinnedCheckout(filepath.Join(parent, "checkout"), checkoutRepo)
	})
	if err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	// The self-check runs BEFORE any test, because a build identity that
	// disagrees fails as a stale-shim relaunch on every spawn rather than as
	// anything a test can read.
	if _, err := TimedStep(os.Stderr, "harness", "check the build identity", func() (struct{}, error) { return struct{}{}, checkBuildIdentityAgrees(template) }); err != nil {
		fmt.Fprintln(os.Stderr, "harness:", err)
		return 1
	}
	// THE ELISP BUILD IS STATED ONCE, before any test runs: every daemon's
	// own checkout carries the same loader, so its build is this one, and a
	// global written per daemon from parallel tests would race.
	if PinnedElispBuild, err = buildid.Elisp(template); err != nil {
		fmt.Fprintln(os.Stderr, "harness: the pinned checkout's elisp build:", err)
		return 1
	}
	// The binary's own CPU before its first test and after its last are its
	// setup and teardown (phases.go).
	meter := newPhaseMeter()
	if err := meter.start(); err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	code := m.Run()
	meter.ran()
	// The suite's shared fixtures end after its last test and before the run
	// root they live under is removed (suite.go).
	if failed := finishSuite(); code == 0 {
		code = failed
	}
	if err := meter.finish(); err != nil {
		fmt.Fprintln(os.Stderr, err)
		code = 1
	}
	return code
}

// newPinnedCheckout lays out a pinned checkout root: the suite's template,
// which runPinned self-checks, and each daemon's own (newDaemonCheckout), which
// that daemon deploys from, installs into and resolves its build stamps from.
// Each is a directory that carries NEITHER
// agent-shim/claude/shim/dist/.built-sha nor daemon/bin/.built-sha, so the
// harness's SHIM_BUILD_SHA and AGENT_REPL_DEPLOY_STAMP are the only answers
// and no host build can be read as this suite's deployed build. The shared
// render vocabulary is the one asset beneath the checkout that has no flag
// override, so the real tree's proto/ is linked in, and so is its requirements
// manifest, which every daemon reads at boot and every spawned daemon's
// environment is refreshed under (cmd/agent-repld requireManifest).
func newPinnedCheckout(dir, repo string) (string, error) {
	// THE CHECKOUT STANDS AS A REPOSITORY'S MAIN WORKTREE ON DISK, as every
	// fake repository does (NewRepoAt): the fake git answers its common dir as
	// its `.git` (tagPinnedCheckout), and the daemon canonicalizes that answer
	// on disk when it resolves the repository the runtime is deployed from.
	if err := os.MkdirAll(filepath.Join(dir, ".git"), 0o755); err != nil {
		return "", fmt.Errorf("mkdir the pinned checkout %s: %w", dir, err)
	}
	if err := writePinnedConfig(dir); err != nil {
		return "", fmt.Errorf("lay the elisp loader into the pinned checkout %s: %w", dir, err)
	}
	link := filepath.Join(dir, "proto")
	if err := os.Symlink(filepath.Join(repo, "proto"), link); err != nil && !errors.Is(err, fs.ErrExist) {
		return "", fmt.Errorf("link the render vocabulary into %s: %w", dir, err)
	}
	// THE ROOT MANIFEST IS COPIED WITH NO INCLUDES: its per-user settings
	// are what every daemon reads at boot (requireManifest), and a test
	// daemon declares no socket holder of the machine's (holderensure), so
	// none is ever probed or installed for it; it takes the harness's own
	// holder (StartSocketHolder).
	if err := writeManifestWithoutIncludes(filepath.Join(repo, "requirements.json"), filepath.Join(dir, "requirements.json")); err != nil {
		return "", err
	}
	return dir, nil
}

// newDaemonCheckout lays one daemon's own pinned checkout at dir and
// self-checks its build identity, or fails t. No two daemons share a checkout:
// a deploy installs into its module root, so a shared one let one daemon's
// install remove the files another's was keeping.
func newDaemonCheckout(t testing.TB, dir string) string {
	t.Helper()
	if checkoutRepo == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	checkout, err := newPinnedCheckout(dir, checkoutRepo)
	if err != nil {
		t.Fatalf("harness: lay the daemon's pinned checkout: %v", err)
	}
	if err := checkBuildIdentityAgrees(checkout); err != nil {
		t.Fatalf("harness: the daemon's pinned checkout: %v", err)
	}
	return checkout
}

// checkBuildIdentityAgrees is this harness's self-check for the invariant
// BuildIdentityEnv exists to hold: the build the daemon EXPORTS to each shim,
// the build the fake shim REPORTS, and the build the daemon reads as its
// DEPLOYED one are one string, and no stamp file under the pinned checkout
// can answer ahead of them.
func checkBuildIdentityAgrees(checkout string) error {
	env := BuildIdentityEnv(checkout)
	reported, deployed := valueOf(env, "SHIM_BUILD_SHA"), valueOf(env, "AGENT_REPL_DEPLOY_STAMP")
	if reported == "" || deployed == "" {
		return fmt.Errorf("build identity is unset: SHIM_BUILD_SHA=%q AGENT_REPL_DEPLOY_STAMP=%q", reported, deployed)
	}
	if reported != deployed {
		return fmt.Errorf("build identity disagrees: the daemon would export SHIM_BUILD_SHA=%q "+
			"while reading AGENT_REPL_DEPLOY_STAMP=%q as its deployed build; every fake shim would be judged stale and relaunched",
			reported, deployed)
	}
	if reported != FakeShimDefaultBuildSHA {
		return fmt.Errorf("build identity is %q, but the fake shim reports %q; every fake shim would be judged stale and relaunched",
			reported, FakeShimDefaultBuildSHA)
	}
	if root := valueOf(env, "AGENT_REPL_CHECKOUT"); root != checkout {
		return fmt.Errorf("the pinned checkout is %q, but the daemon would resolve %q", checkout, root)
	}
	for _, stamp := range []string{
		filepath.Join(checkout, "agent-shim", "claude", "shim", "dist", ".built-sha"),
		filepath.Join(checkout, "daemon", "bin", ".built-sha"),
	} {
		if _, err := os.Stat(stamp); err == nil {
			return fmt.Errorf("the pinned checkout carries the build stamp %s, which answers ahead of the harness's own identity", stamp)
		} else if !errors.Is(err, fs.ErrNotExist) {
			return fmt.Errorf("stat the build stamp %s: %w", stamp, err)
		}
	}
	return nil
}

// valueOf answers a KEY=VALUE list's entry for key, or "" when it carries none.
func valueOf(env []string, key string) string {
	for _, kv := range env {
		if name, value, ok := strings.Cut(kv, "="); ok && name == key {
			return value
		}
	}
	return ""
}

// DaemonBinary is the built daemon, or a fatal failure if Main did not build.
func DaemonBinary(t testing.TB) string {
	t.Helper()
	if buildErr != nil {
		t.Fatalf("%v", buildErr)
	}
	if daemonBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return daemonBinary
}

// MockedGitBinary is the mocked git every test daemon is linked to run.
func MockedGitBinary(t testing.TB) string {
	t.Helper()
	if gitBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return gitBinary
}

// FakeShimBinary is the built fake shim.
func FakeShimBinary(t testing.TB) string {
	t.Helper()
	if fakeshimBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return fakeshimBinary
}

// TestServiceBinary is the built test service.
func TestServiceBinary(t testing.TB) string {
	t.Helper()
	if testsBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return testsBinary
}

// NewsDigestServiceBinary is the built news digest service.
func NewsDigestServiceBinary(t testing.TB) string {
	t.Helper()
	if newsDigestBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return newsDigestBinary
}

// WifiServiceBinary is the built persistent-wifi service.
func WifiServiceBinary(t testing.TB) string {
	t.Helper()
	if wifiBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return wifiBinary
}

// LoginServiceBinary is the built Login service.
func LoginServiceBinary(t testing.TB) string {
	t.Helper()
	if loginBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return loginBinary
}

// ChessboardServiceBinary is the built chess board service.
func ChessboardServiceBinary(t testing.TB) string {
	t.Helper()
	if chessboardBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return chessboardBinary
}

// ResourcesServiceBinary is the built Resource Manager.
func ResourcesServiceBinary(t testing.TB) string {
	t.Helper()
	if resourcesBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return resourcesBinary
}

// FakeGitBinary is the built scripted `git`.
func FakeGitBinary(t testing.TB) string {
	t.Helper()
	if gitBinary == "" {
		t.Fatal("harness: the suite's TestMain must call harness.Main")
	}
	return gitBinary
}

// moduleRoot walks up from the working directory to the daemon module root
// (the directory holding go.mod).
func moduleRoot() (string, error) {
	dir, err := os.Getwd()
	if err != nil {
		return "", fmt.Errorf("working directory: %w", err)
	}
	for {
		if _, err := os.Stat(filepath.Join(dir, "go.mod")); err == nil {
			return dir, nil
		}
		parent := filepath.Dir(dir)
		if parent == dir {
			return "", fmt.Errorf("no go.mod above %s", dir)
		}
		dir = parent
	}
}

// RepoRoot is the agent-repl module directory (the daemon module's parent),
// from which prompts/ and the other shipped assets are copied.
func RepoRoot(t testing.TB) string {
	t.Helper()
	module, err := moduleRoot()
	if err != nil {
		t.Fatalf("harness: %v", err)
	}
	return filepath.Dir(module)
}

// gitBinaryVar is the daemon's link-time git binary (internal/gitclient).
const gitBinaryVar = "agent-repld/internal/gitclient.gitBinary"

// ghBinaryVar is the daemon's link-time `gh` binary (internal/ghclient).
const ghBinaryVar = "agent-repld/internal/ghclient.ghBinary"

// NoGitHubLink is the -X binding that makes a daemon build's `gh` a path no
// file can hold, so a test daemon cannot reach GitHub by construction: a call
// fails as the leaf's unreachable failure. Every test build carries it.
const NoGitHubLink = "-X " + ghBinaryVar + "=/dev/null/no-github-in-tests"

// gnsBinaryVar is the daemon's link-time `gns` binary (internal/gnsclient).
const gnsBinaryVar = "agent-repld/internal/gnsclient.gnsBinary"

// NoSlackLink is the -X binding that makes a daemon build's `gns` a path no
// file can hold, so a test daemon cannot reach Slack by construction. Every
// test build carries it.
const NoSlackLink = "-X " + gnsBinaryVar + "=/dev/null/no-slack-in-tests"

// MockedGitLink is the -X binding that makes a daemon build run gitPath as its
// git. Every test build of the daemon carries it.
func MockedGitLink(gitPath string) string {
	return "-X " + gitBinaryVar + "=" + gitPath
}

// writeManifestWithoutIncludes writes the root requirements manifest at FROM
// to TO with its `includes` removed and every other field kept.
func writeManifestWithoutIncludes(from, to string) error {
	data, err := os.ReadFile(from)
	if err != nil {
		return fmt.Errorf("read the requirements manifest %s: %w", from, err)
	}
	var m map[string]json.RawMessage
	if err := json.Unmarshal(data, &m); err != nil {
		return fmt.Errorf("parse the requirements manifest %s: %w", from, err)
	}
	delete(m, "includes")
	out, err := json.Marshal(m)
	if err != nil {
		return fmt.Errorf("render the pinned requirements manifest: %w", err)
	}
	if err := os.WriteFile(to, out, 0o644); err != nil {
		return fmt.Errorf("write the pinned requirements manifest %s: %w", to, err)
	}
	return nil
}
