// Package roster is THE list of Zettel test suites: the names
// bin/test-all.sh's --suites accepts and the merge gate selects from. It is
// the one place the list lives; the runner (zettel/testrun) and the merge
// gate (zettel's internal/merge) both import it, so the two can no
// longer drift apart the way a hand-copied list did.
package roster

import (
	"errors"
	"fmt"
	"path/filepath"
	"sort"
	"strings"
)

// Kind is how a suite is turned into units.
type Kind int

const (
	// Script is one shell entry point run whole, as one unit.
	Script Kind = iota
	// SplitScript is a shell harness implementing --list and --only.
	SplitScript
	// ERT is the Emacs suite, split by test file.
	ERT
	// GoModule is a Go module's tests, split by top-level test.
	GoModule
	// Vitest is a TypeScript package: a typecheck, knip and split test files.
	Vitest
	// E2E is the cross-system Go suite: one build, its top-level tests split
	// into chunks.
	E2E
)

// RunCondition is when a suite runs.
type RunCondition int

const (
	// RunsAlways: every run that selects the suite runs it, a full run
	// included.
	RunsAlways RunCondition = iota
	// RunsInCoverage: only a coverage run, since the suite checks the
	// coverage numbers themselves; a full coverage run includes it, and a run
	// without coverage that names it is refused.
	RunsInCoverage
	// RunsWhenNamed: only a run that names it; no full run includes it. For a
	// measurement that needs its own run (the e2e perf phase).
	RunsWhenNamed
)

// Batching is how a vitest or ERT suite's test files are cut into batches,
// each one reuse unit run in one process (suites.BatchFiles): an area of more
// than Max files is cut into batches of at most Max, and an area of fewer than
// Min files is pooled with the suite's other small areas. A larger batch pays
// fewer process starts; a smaller one reruns fewer files after a change to one.
type Batching struct {
	Max, Min int
}

// DefaultBatching is the batching of a suite that declares none: a vitest
// process costs about 12s beyond its tests (2026-11-12), so a batch holds
// enough files to repay it.
var DefaultBatching = Batching{Max: 48, Min: 12}

// Label names the batching for the test-time series ("max48-min12").
func (b Batching) Label() string { return fmt.Sprintf("max%d-min%d", b.Max, b.Min) }

// Suite is one roster entry.
type Suite struct {
	Name string
	Kind Kind
	// Batch is a vitest or ERT suite's own batching, measured for that suite;
	// nil is DefaultBatching. Any other kind declares none (Check).
	Batch *Batching
	// ERTFiles is an ERT suite's own test files: a glob (filepath.Match) of
	// file names in Path. The suite runs exactly the files it matches, each
	// chunk loading the shared helpers (test-helpers.el) first as every ERT
	// chunk does, and the helpers' own tests stay the suite's whose roster is
	// the aggregator's. Empty is every file lisp/test-zettel.el loads; that
	// aggregator may load no file another ERT suite of its directory matches
	// (suites.ERTFiles), so a file runs in one ERT suite alone. Any other kind
	// declares none (Check).
	ERTFiles string
	// Path is relative to the Zettel module root: the script for a Script
	// suite (or, when it starts with "/", relative to the repository root),
	// the module or package directory otherwise.
	Path string
	// Args are a Script suite's arguments.
	Args []string
	// Runs is when the suite runs; the zero value is in every run that
	// selects it.
	Runs RunCondition
	// Harness marks a suite that tests the module's own shell scripts in bin/,
	// which is the blast radius the merge gate gives a change under bin/.
	Harness bool
	// Rules marks a suite of repository-wide rule checks: tests that read the
	// module's sources and hold them to a structural rule (gofmt, one home per
	// pattern, the byte-compiler, shellcheck). A merge's gate runs the rule
	// suites it selects first, in a tests round of their own, and the rest only
	// once they pass, since no workspace's own targeted run ever names them.
	Rules bool
	// IntegrationTags, with IntegrationPackages, adds a GoModule suite's
	// build-tagged integration package to the suite: its tests compile only
	// under these tags, so the module's ordinary pass never sees them.
	IntegrationTags string
	// VetTags names build tags whose files no unit of the suite compiles
	// otherwise (a perf phase, the realtests); each gets its own vet unit, so a
	// tagged file that stopped compiling fails the run instead of rotting.
	VetTags []string
	// IntegrationPackages is the `go list` pattern (relative to Path) the
	// integration pass covers.
	IntegrationPackages string
	// IntegrationConfig adds a Vitest suite's integration config (relative to
	// Path) to the suite: its files are a second split run under that config.
	IntegrationConfig string
	// VitestConfig is a Vitest suite's own config (relative to Path), whose
	// files are the suite's only ones, with VitestDir the directory (relative
	// to Path, ending in "/") every one of them lies in. A suite sharing its
	// package with the package's ordinary suite runs exactly its own files:
	// a file selected under VitestDir is its, the ordinary suite may run none
	// there (suites.vitestUnits refuses either config straying), and it runs
	// neither the package's typecheck nor its knip, which are the ordinary
	// suite's, nor coverage, since its files read sources rather than run
	// them. Empty is the package's vitest.config.ts. Any other kind declares
	// none (Check).
	VitestConfig string
	VitestDir    string
	// IntegrationBuild is the command (run in Path) that builds what the
	// integration files spawn, run once before any of them. Empty means none.
	IntegrationBuild []string
	// IntegrationEntries are the files (relative to Path) the integration
	// build compiles what the integration files spawn from: the bundle's
	// entry and the build script. Each is read by its import graph, and every
	// integration file's own input set reads them, so a change to what the
	// files spawn changes each file's key. Required whenever IntegrationBuild
	// is declared, and refused without it, on any kind but Vitest, or without
	// an IntegrationConfig (Check).
	IntegrationEntries []string
	// NpmDeps is the package (relative to the Zettel module root) whose
	// installed npm deps a Script suite's script reads. They are made to
	// satisfy the package's lockfile before the unit starts, since a confined
	// unit may write no dependency store and so can never install them itself.
	// The suite's input set then holds the package's lockfile, hashed, and its
	// node_modules, readable. Empty is none; any other kind declares none
	// (Check).
	NpmDeps string
	// Slots is a Script suite's width: the core slots its one unit holds.
	// Zero is one slot. A wider suite is told its width in
	// ZETTEL_UNIT_SLOTS and must cap itself to exactly that many cores.
	Slots int
	// TestParallel names the Go packages (by path relative to Path, "." for
	// the root) whose chunks overlap Tests of their top-level tests
	// (-test.parallel) on Slots cores. A package not named runs its tests one
	// at a time on one core.
	//
	// ONLY WAIT-BOUND PACKAGES ARE NAMED: tests that spend most of their wall
	// waiting on the processes they boot (a daemon, a store, a shim). MEASURED
	// on a full run (2026-10-11): those chunks held their slot at ~35% CPU one
	// test at a time; four at a time cut their wall 1.5-2.6x at ~0.9 cores
	// each, and eight at a time (2026-10-12) cut the full run's slot-seconds a
	// further 13% (2,056 -> 1,798) with every suite green.
	//
	// A CHUNK HOLDS THE CORES ITS OVERLAPPED TESTS USE TOGETHER. Every run on
	// the host shares one core budget (package cores) counted in widths, so a
	// chunk one slot wide that uses four spends three cores the budget never
	// gave it. MEASURED over the 100 runs before 2026-10-20 (each chunk's
	// reaped CPU over its wall): the chunks the run summary named as "not
	// pinned to its width" averaged 2.5 cores for daemon integration, 1.9
	// for e2e and 1.9 for sidecar integration, and daemon integration's
	// long chunks 1.0; store integration was never named. A chunk's short
	// bursts past its width are named by the summary still, and a package
	// whose chunks are named run after run needs its width raised.
	TestParallel map[string]Parallel
	// Programs names, per Go package (by path relative to Path, "." for the
	// root), the shared programs (by Program.Name) that package's tests run.
	// The run builds each program ONCE (Programs) and every chunk of a package
	// named here waits for it and reads it from ZETTEL_TEST_PROGRAMS.
	Programs map[string][]string
	// Reuse declares what the suite's units read beyond what the runner
	// derives (zettel/testrun/internal/reuse): a run skips every unit whose
	// inputs are byte-identical to inputs an earlier run passed that unit on.
	// EVERY SUITE DECLARES IT, or names why it never can in NeverReused; Check
	// refuses a suite with neither, or with both.
	Reuse *Reuse
	// NeverReused is why the suite can never be reused: it runs whole in
	// every run that selects it, unconfined, and is never recorded. Only a
	// suite whose reads no profile can confine (a harness that walks the whole
	// module) or whose verdict is not a function of its inputs (a latency
	// measurement) is named here.
	NeverReused string
	// Builds are the build directories the suite's run writes, spelled as
	// Path is, each ending in "/": a SwiftPM scratch path, whose build.db one
	// build at a time may hold. EACH IS THE SUITE'S ALONE: Check refuses two
	// suites declaring one directory, or one inside the other, since the
	// scheduler runs any two suites at once. The proto suite's plugin build
	// and the launcher suite once shared launcher/.build, and SwiftPM failed
	// the second with "database is locked" (2026-11-24).
	Builds []string
}

// Reuse is what a keyed suite's units read beyond what the runner derives for
// each of them (a Go package's build graph from `go list -deps -test`, a
// vitest file's import graph, an ERT file's loaded sources, a script suite's
// own script). Every unit runs under a profile refusing every read in the
// checkout outside ITS input set, so an input missing here fails the unit; it
// never lets a stale pass through.
//
// THE UNIT is what the runner records one pass for: a Go package (unit or
// integration, named by its path relative to Suite.Path, "." the root, and
// "[tags]" after a tagged pass's: "integration[integration]"), a vitest test
// file or an ERT test file (named by its path relative to Suite.Path), a
// suite-wide check ("vet", "vet[perf]", "typecheck", "knip"), or, for a script or e2e
// suite, the whole suite (named "").
//
// Paths are spelled as Suite.Path is: relative to the module root, or to the
// repository root when they start with "/". A path ending in "/" is a whole
// subtree; any other path is one file.
type Reuse struct {
	// Inputs are the files and subtrees EVERY unit of the suite reads as data:
	// for a script or e2e suite, everything it reads beyond its script.
	Inputs []string
	// Generated are subtrees the suite's own run builds or installs before it
	// reads them (a bundle the integration build writes, an npm install). They
	// are readable and never hashed, so each one must be produced by the run
	// itself from hashed inputs, never left over from an earlier one.
	Generated []string
	// Units are what one unit reads beyond Inputs and its derived graph, by
	// unit name: the prompts, the vocabulary, the goldens, a tree a source
	// scan walks.
	Units map[string][]string
	// Never names each unit whose reads cannot be enumerated, with why: it
	// runs whenever its suite runs, under the suite's own envelope, and is
	// never recorded.
	Never map[string]string
	// Scripts are the directories a script suite's scripts come from: the
	// suite reads its script and, transitively, every script of these
	// directories one it reads NAMES, plus each directory's listing
	// (reuse.addScriptGraph). A change to a script it never names runs it
	// not, and a read of one it does not name is refused by its profile.
	Scripts []string
	// Imports are TypeScript and JavaScript files, or "/"-ended directories of
	// them, whose import graphs every unit reads (reuse.ImportGraph): the
	// files a suite hands to a node tool it starts itself, so what they import
	// is derived rather than listed by hand. Only a suite that is one unit
	// declares it (Check).
	Imports []string
	// SourcesOnly is a Go suite whose scans enumerate the trees it declares:
	// they read git's sources alone. The unit's profile refuses every path
	// git ignores (session state, build output, which no key reads), and the
	// run names those paths to the tests (testenv.IgnoredFile), whose walks
	// leave them out. Only a GoModule suite declares it (Check).
	SourcesOnly bool
}

// Parallel is how a wait-bound Go package's chunks overlap their tests.
type Parallel struct {
	// Tests is how many top-level tests a chunk overlaps (-test.parallel).
	Tests int
	// Slots is the core slots a chunk holds: the cores its overlapped tests
	// use together on average, as measured. At least one.
	Slots int
}

// Program is one binary a run builds ONCE, into its programs directory, for
// every test process of every suite that runs it.
type Program struct {
	// Name is the binary's file name in the programs directory, and the name
	// a test asks testenv.Program for.
	Name string
	// Owner is the suite whose system the program is: the run reports the
	// program's build under it when it is selected, and otherwise under the
	// first selected suite that runs the program.
	Owner string
	// Module is the Go module directory, relative to the Zettel module
	// root; Package is the package built, relative to Module.
	Module, Package string
	// Links are the -X bindings the build sets, each pointing a variable at
	// another program of the same run.
	Links []ProgramLink
	// Fake marks harness scaffolding rather than a system under test. A
	// coverage run never instruments one: a fake inherits the environment of
	// the system that spawns it, so its counters would land in that system's
	// coverage directory and read as covered production code.
	Fake bool
}

// ProgramLink binds the package variable Var, at link time, to the path of the
// run's program Program.
type ProgramLink struct {
	Var     string
	Program string
}

// Programs is every program a run may build. A test build of the daemon runs
// the mocked git by construction (its gitclient seam, the daemon's integration
// harness's MockedGitLink).
var Programs = []Program{
	{Name: "zettel", Owner: "daemon", Module: "daemon", Package: "./cmd/zettel",
		Links: []ProgramLink{{Var: "zettel/daemon/internal/gitclient.gitBinary", Program: "git"}}},
	{Name: "fakeshim", Owner: "daemon", Module: "daemon", Package: "./integration/fakeshim", Fake: true},
	{Name: "git", Owner: "daemon", Module: "daemon", Package: "./integration/fakegit/git", Fake: true},
	{Name: "shim-store", Owner: "store", Module: "agent-shim/shim-store", Package: "."},
	{Name: "shim-claude-sidecar", Owner: "sidecar", Module: "agent-shim/claude/shim-sidecar", Package: "."},
	{Name: "shim-lock", Owner: "lock", Module: "agent-shim/shim-lock", Package: "."},
	{Name: "vendor-holder", Owner: "vendor-holder", Module: "agent-shim/vendor-holder", Package: "."},
	{Name: "learn", Owner: "learn", Module: "learn", Package: "."},
	{Name: "zettel-tests", Owner: "testservice", Module: "testservice", Package: "."},
	{Name: "zettel-wifi", Owner: "daemon", Module: "daemon", Package: "./cmd/zettel-wifi"},
	{Name: "zettel-login", Owner: "daemon", Module: "daemon", Package: "./cmd/zettel-login"},
	{Name: "zettel-chessboard", Owner: "daemon", Module: "daemon", Package: "./cmd/zettel-chessboard"},
	{Name: "zettel-newsdigest", Owner: "daemon", Module: "daemon", Package: "./cmd/zettel-newsdigest"},
	// The Resource Manager's reaper runs git, so it is linked to the scripted
	// git as the daemon is.
	{Name: "zettel-resources", Owner: "daemon", Module: "daemon", Package: "./cmd/zettel-resources",
		Links: []ProgramLink{{Var: "zettel/daemon/internal/gitclient.gitBinary", Program: "git"}}},
}

// CoverageSystems are the suites whose code is a system the coverage
// baseline measures: each one's statement coverage, every tier together, is
// the reference a test removal is held to (testrun/coverage-baseline.json).
// The generated protobufs, the test tooling and the e2e harness are not.
var CoverageSystems = []string{"daemon", "sidecar", "store", "lock", "vendor-holder", "logging", "protohelpers", "webapp", "shim"}

// LookupProgram answers the program named name.
func LookupProgram(name string) (Program, bool) {
	for _, p := range Programs {
		if p.Name == name {
			return p, true
		}
	}
	return Program{}, false
}

// Suites is the roster. Order is report order only; the scheduler decides run
// order.
var Suites = []Suite{
	{Name: "orchestrator-harness", Kind: Script, Path: "bin/test-test-all.sh", Harness: true, Reuse: scripts(fakeGitScripts, "lisp/test-zettel.el", "test_time.csv", "testrun/")},
	{Name: "logging-density-harness", Kind: Script, Path: "bin/test-report-logging-density.sh", Harness: true, Reuse: harness(append([]string{"bin/"}, loggingDensityInputs...)...)},
	{Name: "build-frontend-harness", Kind: SplitScript, Path: "bin/test-build-frontend.sh", Harness: true,
		Reuse: scripts(moduleScripts, "daemon/internal/checkout/checkout.go")},
	{Name: "background-harness", Kind: Script, Path: "bin/test-background.sh", Harness: true,
		NeverReused: "it walks the whole module for every script and test that must run at background priority"},
	{Name: "e2e-perf-harness", Kind: Script, Path: "bin/test-e2e-perf.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "cpu-load-harness", Kind: Script, Path: "bin/test-with-cpu-load.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "store-reset-harness", Kind: Script, Path: "bin/test-store-reset.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "home-lib-harness", Kind: Script, Path: "bin/test-lib-home.sh", Harness: true, NeverReused: "it walks the whole module for every file that spells a default path of Zettel's home"},
	{Name: "requirements-harness", Kind: Script, Path: "bin/test-requirements.sh", Harness: true, NeverReused: "it walks the whole module for every requirements.json, so no input set short of the checkout covers it"},
	{Name: "push-release-harness", Kind: Script, Path: "bin/test-push-release.sh", Harness: true, Reuse: scripts(fakeGitScripts)},
	{Name: "land-direct-harness", Kind: Script, Path: "bin/test-land-direct.sh", Harness: true, Reuse: scripts(fakeGitScripts)},
	{Name: "slack-merged-reaction-harness", Kind: Script, Path: "bin/test-slack-merged-reaction.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "deploy-stamp-lib-harness", Kind: Script, Path: "bin/test-lib-deploy-stamp.sh", Harness: true, NpmDeps: "agent-shim/claude/shim", Reuse: scripts(fakeGitScripts)},
	{Name: "stat-lib-harness", Kind: Script, Path: "bin/test-lib-stat.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "build-launcher-harness", Kind: Script, Path: "bin/test-build-launcher.sh", Harness: true, Reuse: scripts(moduleScripts, "requirements.json", "launcher/Bundle/")},
	{Name: "signing-lib-harness", Kind: Script, Path: "bin/test-lib-signing.sh", Harness: true, Reuse: scripts(moduleScripts, "requirements.json", "wifi-helper/")},
	{Name: "service-lib-harness", Kind: Script, Path: "bin/test-lib-service.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "linux-vm-harness", Kind: Script, Path: "bin/test-linux-vm.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "worktrees-lib-harness", Kind: Script, Path: "bin/test-lib-worktrees.sh", Harness: true, Reuse: scripts(fakeGitScripts)},
	{Name: "fake-git-fixture-lib-harness", Kind: Script, Path: "bin/test-lib-fake-git-fixture.sh", Harness: true, Reuse: scripts(fakeGitScripts)},
	{Name: "wifi-helper-harness", Kind: Script, Path: "bin/test-wifi-helper.sh", Harness: true, Reuse: scripts(moduleScripts, "wifi-helper/")},
	{Name: "harness-report-lib-harness", Kind: Script, Path: "bin/test-lib-harness-report.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "harness-stub-lib-harness", Kind: Script, Path: "bin/test-lib-harness-stub.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "runtime-harness", Kind: Script, Path: "bin/test-zettel-runtime.sh", Harness: true, Reuse: scripts(moduleScripts, "lisp/elisp-build.el")},
	{Name: "contract-check-harness", Kind: Script, Path: "bin/test-daemon-contract-current.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "readiness-harness", Kind: SplitScript, Path: "bin/test-readiness-report.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "test-split-harness", Kind: Script, Path: "bin/test-lib-test-split.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "logs-harness", Kind: Script, Path: "bin/test-logs.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "deploy-hook-probe-harness", Kind: Script, Path: "bin/test-deploy-hook-probe.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "profile-zettel-harness", Kind: Script, Path: "bin/test-profile-zettel.sh", Harness: true, Reuse: scripts(moduleScripts, "proto/vocab/")},
	{Name: "metrics-skill-harness", Kind: Script, Path: "skills/zettel-metrics/test-run.sh", Reuse: scripts(moduleScripts, "skills/zettel-metrics/", "proto/vocab/latencies.json")},
	{Name: "gns-auth-renew-skill-harness", Kind: Script, Path: "skills/gns-auth-renew/test-run.sh", Reuse: scripts(moduleScripts, "skills/gns-auth-renew/")},
	// The launcher, Zettel.app (launcher/, Swift): its XCTest cases through
	// SwiftPM. It reads its generated bindings and the shared timestamp
	// contract from outside its package.
	{Name: "launcher", Kind: Script, Path: "launcher/test.sh",
		Reuse: &Reuse{Inputs: []string{"launcher/", "proto/gen/swift/", "proto/vocab/"},
			Generated: []string{"launcher/.build/"}},
		Builds: []string{"launcher/.build/"}},
	{Name: "go-deps-harness", Kind: Script, Path: "bin/test-check-go-deps.sh", Harness: true, Reuse: harness("bin/", ".")},
	{Name: "personal-values-harness", Kind: Script, Path: "bin/test-check-personal-values.sh", Harness: true, NeverReused: "it walks the whole module for every personal value a tracked file may carry"},
	{Name: "realtest-harness", Kind: Script, Path: "bin/test-realtest.sh", Harness: true, Reuse: scripts(moduleScripts, "e2e/realtest/")},
	{Name: "byte-compile-harness", Kind: Script, Path: "bin/test-byte-compile.sh", Harness: true, Reuse: scripts(moduleScripts, "bin/compile-prelude.el")},
	{Name: "shellcheck-harness", Kind: Script, Path: "bin/test-shellcheck.sh", Harness: true, Reuse: scripts(moduleScripts)},
	{Name: "doctor-harness", Kind: Script, Path: "scripts/test-agent-shim-doctor.sh", Reuse: scripts([]string{"scripts/", "bin/"})},
	{Name: "bounce-harness", Kind: Script, Path: "scripts/test-bounce-zettel-forcefully.sh", Reuse: scripts([]string{"scripts/", "bin/"})},
	{Name: "log-discovery-harness", Kind: Script, Path: "scripts/test-zettel-log-discovery.sh", Reuse: scripts([]string{"scripts/", "bin/"})},
	{Name: "rename-harness", Kind: Script, Path: "scripts/rename/test-rename.sh", Reuse: scripts([]string{"scripts/", "bin/"})},
	{Name: "storage-move-harness", Kind: Script, Path: "scripts/storage-move/test-storage-move.sh", Reuse: scripts([]string{"scripts/", "bin/"})},
	{Name: "precommit-harness", Kind: Script, Path: "/.githooks/test-pre-commit.sh", Reuse: scripts(fakeGitScripts)},
	{Name: "safe-test-run-harness", Kind: Script, Path: "/.claude/test-safe-test-run.sh", Reuse: scripts(fakeGitScripts, "lisp/test-zettel.el")},
	{Name: "merge-queue-hook-harness", Kind: Script, Path: "/.githooks/test-reference-transaction.sh", Reuse: scripts(fakeGitScripts)},
	{Name: "release-tag-hook-harness", Kind: Script, Path: "/.githooks/test-pre-push.sh", Reuse: scripts(fakeGitScripts)},
	{Name: "install-harness", Kind: Script, Path: "/.claude/test-install.sh", Reuse: scripts(fakeGitScripts)},
	{Name: "workspace-cli-harness", Kind: Script, Path: "/bin/test-zettel_workspace.sh", Reuse: scripts(fakeGitScripts)},
	{Name: "workspace-open-cli-harness", Kind: Script, Path: "/bin/test-zettel_workspace_open.sh", Reuse: scripts(fakeGitScripts)},
	{Name: "ert", Kind: ERT, Path: "lisp", Reuse: &Reuse{Units: map[string][]string{
		// What a test file reads from the suite's directory as data.
		"test-threads.el":      {"lisp/open-chats.zettel-workspace-chats"},
		"test-spell.el":        {"lisp/requirements.json"},
		"test-test-helpers.el": {"lisp/"},
	}, Inputs: ertInputs}},
	// THE ELISP RULE TESTS: every ert-deftest that reads the module's elisp
	// sources as data and holds them to a structural rule ("no file calls X
	// but Y", "every Z goes through one helper"). Their own suite, so the
	// merge gate runs them first (Rules) without the whole ERT suite; lisp/test-rules-scan.el fails a source-reading test anywhere
	// else. They read every elisp source and suite in lisp/, and the Doom
	// module files at the root, as data.
	{Name: "ert-rules", Kind: ERT, Path: "lisp", ERTFiles: "test-rules-*.el", Rules: true,
		Reuse: &Reuse{Inputs: append([]string{"lisp/"}, ertInputs...)}},
	{Name: "testrun", Kind: GoModule, Path: "testrun", Reuse: &Reuse{
		// The canonical timing history, which the runner's own test parses.
		// Its tests find the module's root by listing it, and its scans walk
		// the runner's own tree.
		Inputs: []string{".", "testrun/"},
		Units: map[string][]string{
			"internal/cli":   {"test_time.csv"},
			"caselist":       {"daemon/cmd/zettel/testredundancycli.go"},
			"internal/cover": {"e2e/kit/webapplayer.go"},
			"reap":           {"daemon/integration/harness/runroot.go"},
			// Their tests list the runner's ERT driver directory, the
			// daemon's and the webapp's trees, and the module's root.
			"gofunc":                            {"e2e/"},
			"internal/redundancy/gomeasure":     {"daemon/", "e2e/", "agent-shim/logging/go/", "proto/gen/go/", "proto/helpers/go/", "tree-sitter-tldr/"},
			"internal/redundancy/vitestmeasure": {"webapp"},
			// Its test reads every typechecked package's script and ignores.
			"internal/typecheck": {"webapp/package.json", "webapp/.gitignore", "agent-shim/claude/shim/package.json", "agent-shim/claude/shim/.gitignore"},
		},
		Never: map[string]string{
			"internal/reuse":   "its tests apply seatbelt profiles themselves, and the kernel refuses a sandbox inside another",
			"roster":           "its scans walk the whole repository for test scripts and every path the roster names",
			"internal/suites":  "its tests plan every roster suite against the real tree, running the go command and Emacs over it",
			"internal/run":     "its test walks the whole module for every Go test file",
			"internal/testdir": "its test walks the whole module for every Go test file",
			"testenv":          "its test walks the whole module for every suite's program use",
		}}},
	// THE INTEGRATION SUITES RIDE THEIR SYSTEM'S SUITE, so a full run and
	// `--suites daemon` (or webapp, shim) run unit and integration together,
	// as the owner's test policy asks of one complete change set (AGENTS.md,
	// "When to run which tests"). They used to be outside the roster entirely
	// (`make integration`, `npm run test:integration`), and so outside the
	// host slot too.
	{Name: "daemon", Kind: GoModule, Path: "daemon",
		IntegrationTags: "integration", IntegrationPackages: "./integration",
		TestParallel: map[string]Parallel{"integration": {Tests: 8, Slots: 2}},
		Programs:     map[string][]string{"integration": {"zettel", "fakeshim", "git", "zettel-tests", "zettel-wifi", "zettel-login", "zettel-chessboard", "zettel-newsdigest", "zettel-resources"}},
		// EACH PACKAGE IS REUSED ON ITS OWN, keyed on the build graph `go list
		// -deps -test` names for it; what its tests read beyond that graph is
		// declared per package, and every other read in the checkout is
		// refused while it runs.
		Reuse: &Reuse{Units: daemonUnitInputs}},
	{Name: "sidecar", Kind: GoModule, Path: "agent-shim/claude/shim-sidecar", TestParallel: map[string]Parallel{"integration": {Tests: 8, Slots: 2}},
		Programs: map[string][]string{"integration": {"shim-claude-sidecar"}},
		Reuse: &Reuse{Units: map[string][]string{
			// The root package's scans walk the sidecar's own tree.
			".": {"agent-shim/claude/shim-sidecar/"},
		}, Inputs: []string{
			"proto/vocab/zettel-tools.json", "testdata/corpus/", "testdata/projects/", "logging-contract.md",
			// The mocked vendor's scenarios, as the shim's suite generates and
			// keeps them fresh: this suite reads their files and never boots
			// the shim.
			"testdata/scenario-goldens/",
			// internal/recorded holds its home-token rule to the shim's capture
			// tooling's own vectors and script.
			"agent-shim/claude/shim/scripts/capture/",
			// internal/convert holds its notice reading to the one the shim's
			// stream gives the same notices.
			"testdata/vendor-notices/",
		}}},
	{Name: "store", Kind: GoModule, Path: "agent-shim/shim-store", TestParallel: map[string]Parallel{"integration": {Tests: 8, Slots: 1}},
		Programs: map[string][]string{"integration": {"shim-store"}},
		// internal/testclose's scan walks the store's own tree, and
		// internal/history renders the stored-line cases the shim's reader
		// renders too.
		Reuse: &Reuse{Inputs: []string{"agent-shim/shim-store/", "testdata/history-golden/"}}},
	// Its root package's log site scan walks the lock holder's own tree.
	{Name: "lock", Kind: GoModule, Path: "agent-shim/shim-lock", Reuse: &Reuse{Units: map[string][]string{".": {"agent-shim/shim-lock/"}}}},
	// THE SOCKET HOLDER, which keeps the store's and the daemon's listening
	// sockets open across every restart of the servers on them.
	// Its root package's log site scan walks the holder's own tree.
	{Name: "sockethold", Kind: GoModule, Path: "agent-shim/sockethold", Reuse: &Reuse{Inputs: []string{"agent-shim/logging/go/sockethold/"},
		Units: map[string][]string{".": {"agent-shim/sockethold/"}}}},
	// THE VENDOR HOLDER, which keeps a shim's vendor child alive across the
	// shim's replacement. Its tests re-execute their own binary as the child.
	// Its root package's log site scan walks the holder's own tree.
	{Name: "vendor-holder", Kind: GoModule, Path: "agent-shim/vendor-holder", Reuse: &Reuse{Units: map[string][]string{".": {"agent-shim/vendor-holder/"}}}},
	{Name: "learn", Kind: GoModule, Path: "learn", Programs: map[string][]string{"integration": {"learn"}},
		Reuse: &Reuse{Inputs: []string{"learn/"}}},
	// THE TEST SERVICE, which owns every merge gate's run so a daemon deploy
	// never cuts one. Its tests start real child processes of its own.
	{Name: "testservice", Kind: GoModule, Path: "testservice", Reuse: &Reuse{Inputs: []string{"testservice/"}}},
	// Its root package's log site scan walks the module's own tree.
	{Name: "logging", Kind: GoModule, Path: "agent-shim/logging/go", Reuse: &Reuse{Inputs: []string{"proto/vocab/"},
		Units: map[string][]string{".": {"agent-shim/logging/go/"}}}},
	{Name: "protohelpers", Kind: GoModule, Path: "proto/helpers/go", Reuse: &Reuse{Units: map[string][]string{
		// The elisp codec's guard reads every codec file it holds to the
		// proto.
		"elispcodec": {"lisp/"},
	}}},
	// THE ERT SUITE'S FAKE DAEMON IS TESTED AS ITS OWN MODULE: the ert suite
	// only builds the binary, so until 2026-11-15 its Go tests gated no
	// landing and every change to them was run by hand. Its tests read only
	// their own package's sources.
	{Name: "fakedaemon", Kind: GoModule, Path: "lisp/testsupport/fakedaemon", Reuse: &Reuse{}},
	// The tests that read the whole module rather than one system's tree:
	// the merge gate's selection checked against every suite's real
	// dependencies, the mock-rule source scan, and the scans pinning that
	// every Go reader goes through the proto helpers. Their own module, so no
	// system's reuse key covers the other systems' trees.
	// EACH PACKAGE DECLARES THE TREES ITS SCANS WALK. The root package's
	// (gofmt, the selection checks, the cross-system scans) walk the whole
	// module and the repository's script roots, so any change there reruns
	// it; a scan of one tree is reused until that tree changes. The vet and
	// the packages with temp-directory tests read their build graphs alone.
	{Name: "repo-scans", Kind: GoModule, Path: "daemon/reposcans", Rules: true,
		Reuse: &Reuse{SourcesOnly: true, Units: map[string][]string{
			".": {"./", "/.githooks/", "/.claude/", "/bin/"},
			// The daemon's sources, the briefs the merge queue's rule
			// loads, and the local modules `go list` resolves for the
			// service-isolation rule.
			"daemonrules":         {"daemon/", "prompts/", "proto/gen/go/", "proto/helpers/go/", "agent-shim/logging/go/", "tree-sitter-tldr/"},
			"internal/sourcescan": {"daemon/"},
		}}},
	{Name: "webapp", Kind: Vitest, Path: "webapp", IntegrationConfig: "vitest.integration.config.ts",
		Reuse: &Reuse{Inputs: []string{
			// The vocabulary and the glyph pictures its tests read as data, and
			// the scripts its npm hooks run. What it imports, from inside its
			// package or out, is each file's import graph.
			"proto/vocab/", "images/",
			"bin/ensure-deps.sh", "bin/lib-node-store.sh", "bin/lib-home.sh", "bin/background.sh", "bin/require-background.mjs",
		},
			// THE BUILT DIST IS AN OUTPUT, built from the hashed sources (by
			// bin/build-frontend.sh) and read by no webapp test. Hashed, a run
			// that rebuilt a stale dist after keying the suite refused to
			// record its green pass ("its inputs changed while it ran",
			// 2026-10-16).
			Generated: []string{"webapp/node_modules/", "webapp/.vite-cache/", "webapp/dist/", "webapp/.typecheck-cache/"},
			Units:     webappUnitInputs}},
	// THE WEBAPP'S RULE TESTS: every test that reads the webapp's own source
	// (src/, its stylesheets, the page shell, its test code) to hold it to a
	// structural rule ("no source calls X but Y", "the one maker"). Their own
	// suite, so the merge gate runs them first (Rules) without the whole
	// webapp suite; webapp/rules/source-reads.test.ts fails
	// a source-reading test anywhere else. They run under their own config
	// over rules/ alone, and read the package's sources, tests, rules and page
	// shell as data.
	{Name: "webapp-rules", Kind: Vitest, Path: "webapp", VitestConfig: "vitest.rules.config.ts", VitestDir: "rules/", Rules: true,
		Reuse: &Reuse{Inputs: []string{
			"webapp/src/", "webapp/test/", "webapp/rules/", "webapp/index.html", "webapp/app-layers.ts",
			// The vocabulary and the glyph pictures the rules and the tests they
			// scan read as data, and the scripts its npm hooks run.
			"proto/vocab/", "images/",
			"bin/ensure-deps.sh", "bin/lib-node-store.sh", "bin/lib-home.sh", "bin/background.sh", "bin/require-background.mjs",
			// The eslint run (rules/eslint.rules.test.ts) lints the whole
			// package under its flat config and typed program: the config,
			// the tsconfig, the package files, the root-level scripts and
			// configs it lints, and the generated protobuf code and shared
			// logging package the program imports.
			"webapp/eslint.config.js", "webapp/tsconfig.json", "webapp/package.json", "webapp/package-lock.json",
			"webapp/bin/", "webapp/knip.json", "webapp/vite-cache.ts", "webapp/protobuf-runtime-aliases.ts", "webapp/vite.config.ts",
			"webapp/vitest.config.ts", "webapp/vitest.integration.config.ts", "webapp/vitest.rules.config.ts",
			"webapp/vitest.webapp-layer.config.ts", "webapp/vitest.webkit.config.ts",
			"proto/gen/ts/", "proto/ts/", "agent-shim/logging/ts/",
		}, Generated: []string{"webapp/node_modules/", "webapp/.vite-cache/", "webapp/dist/"}}},
	// THE WEBAPP'S REAL-WEBKIT TESTS: what jsdom cannot lay out, run in the
	// Playwright WebKit build the webapp's pinned playwright-core launches (the
	// playwright-webkit requirement). Each bundles a page module with vite and
	// draws the real modules over the real stylesheet, so a file reads far
	// more than its import graph: the webapp's sources and test helpers, and
	// what the bundle imports from outside the package.
	{Name: "webapp-webkit", Kind: Vitest, Path: "webapp", VitestConfig: "vitest.webkit.config.ts", VitestDir: "test/webkit/",
		Reuse: &Reuse{Inputs: []string{
			"webapp/src/", "webapp/test/", "webapp/index.html", "webapp/protobuf-runtime-aliases.ts", "webapp/vite-cache.ts",
			"proto/gen/ts/", "proto/ts/", "proto/vocab/", "agent-shim/logging/ts/", "images/",
			"bin/ensure-deps.sh", "bin/lib-node-store.sh", "bin/lib-home.sh", "bin/background.sh", "bin/require-background.mjs", "bin/vite-server.mjs",
		}, Generated: []string{"webapp/node_modules/", "webapp/.vite-cache/", "webapp/dist/"}}},
	// The shim's integration files spawn its bundle, its lock helper and its
	// vendor holder (dist/main.js, dist/shim-lock, dist/vendor-holder):
	// `pretest:integration` builds all three, as
	// `npm run test:integration` always has. The bundle is compiled from
	// build.mjs's entry src/main.ts, so each integration file reads both
	// graphs (IntegrationEntries), and build.mjs reads the carry's shape
	// through scripts/carry-shape.mjs; the helpers are built from
	// agent-shim/shim-lock/, agent-shim/vendor-holder/ and
	// agent-shim/logging/go/, among the suite's Inputs.
	{Name: "shim", Kind: Vitest, Path: "agent-shim/claude/shim", IntegrationConfig: "vitest.integration.config.ts",
		IntegrationBuild:   []string{"npm", "run", "pretest:integration"},
		IntegrationEntries: []string{"build.mjs", "src/main.ts"},
		Reuse: &Reuse{Inputs: append([]string{
			// The vocabulary, the helpers its integration build compiles
			// with the logging module they import,
			// the metaprompt its suite reads back, and the scripts its npm
			// hooks run. What it imports is each file's import graph.
			"proto/vocab/", "agent-shim/shim-lock/", "agent-shim/vendor-holder/", "agent-shim/logging/go/", "testdata/",
			"bin/ensure-deps.sh", "bin/lib-node-store.sh", "bin/lib-home.sh", "bin/background.sh", "bin/require-background.mjs",
			// The capture script's tests run the fake git, which builds its model.
			"bin/fake-git.sh", "bin/fake-git.go",
		}, metapromptFiles...), Generated: []string{"agent-shim/claude/shim/node_modules/", "agent-shim/claude/shim/dist/", "agent-shim/claude/shim/.typecheck-cache/"},
			Units: shimUnitInputs}},
	// Its check-generated builds protoc-gen-swift from the launcher's package
	// into a scratch path of its own (proto/Makefile SWIFT_BUILD), never into
	// the launcher suite's build directory.
	{Name: "proto", Kind: Script, Path: "proto/scripts/test-validate.sh",
		NeverReused: "its isolation check walks the webapp's whole tree, its installed node_modules and build output included",
		Builds:      []string{"proto/.build/"}},
	// The istanbul honesty probes (bin/coverage-honesty.mjs): whether each
	// package's per-file coverage numbers are still a measurement. They run
	// only in a coverage run, the one place those numbers are produced.
	{Name: "webapp-coverage-honesty", Kind: Script, Path: "bin/coverage-honesty.sh", Args: []string{"webapp"}, Runs: RunsInCoverage, NeverReused: onlyInCoverage},
	{Name: "shim-coverage-honesty", Kind: Script, Path: "bin/coverage-honesty.sh", Args: []string{"agent-shim/claude/shim"}, Runs: RunsInCoverage, NeverReused: onlyInCoverage},
	// The e2e perf phase (e2e/PERF-SPEC.md section D4): a latency
	// measurement that needs its own run, so each mode runs only when named.
	{Name: "e2e-perf", Kind: Script, Path: "bin/e2e-perf.sh", Args: []string{"report"}, Runs: RunsWhenNamed, NeverReused: perfMeasurement},
	{Name: "e2e-perf-enforce", Kind: Script, Path: "bin/e2e-perf.sh", Args: []string{"enforce"}, Runs: RunsWhenNamed, NeverReused: perfMeasurement},
	{Name: "e2e-perf-baseline", Kind: Script, Path: "bin/e2e-perf.sh", Args: []string{"baseline"}, Runs: RunsWhenNamed, NeverReused: perfMeasurement},
	// The TLDR-tree grammar: its corpus, and the committed parser checked
	// against what grammar.js generates.
	{Name: "tree-sitter-tldr", Kind: Script, Path: "tree-sitter-tldr/test-tree-sitter-tldr.sh",
		Reuse: &Reuse{Inputs: []string{"tree-sitter-tldr/", "bin/"}, Generated: []string{"tree-sitter-tldr/node_modules/"}}},
	// THE LINT GATES, each failing on any warning so none lands to
	// accumulate. The byte-compiler over lisp/'s sources:
	{Name: "byte-compile", Kind: Script, Path: "bin/byte-compile.sh", Rules: true, Reuse: harness("lisp/", "bin/compile-prelude.el")},
	// shellcheck over every shell script of the module and of the
	// repository's hooks, .claude scripts and bin/. It reads exactly the
	// roots `bin/shellcheck.sh --roots` prints (ShellcheckRoots, which
	// daemon/reposcans holds to the script).
	{Name: "shellcheck", Kind: Script, Path: "bin/shellcheck.sh", Harness: true, Rules: true, Reuse: harness(ShellcheckRoots...)},
	// The density report scans every system's logging calls.
	{Name: "logging-density", Kind: Script, Path: "bin/report-logging-density.sh", Reuse: harness(append([]string{"bin/"}, loggingDensityInputs...)...)},
	// THE E2E HARNESS and its tests: the world every scenario builds
	// (stack), its scenario runner, its pure helpers, and the scans of the
	// e2e package's sources. Its own module, which the e2e module replaces,
	// so its tests run per package and are reused, where in the e2e suite
	// they ran in every run that selected it.
	{Name: "e2e-kit", Kind: GoModule, Path: "e2e/kit",
		// THE WORLD'S OWN TESTS (stack) run the e2e suite's TestMain shape,
		// harness.MainAt, which takes the daemon and its fakes from the
		// run's programs rather than building them; the rest are the
		// programs a world spawns.
		Programs: map[string][]string{"stack": {"zettel", "fakeshim", "git", "shim-store", "shim-claude-sidecar", "shim-lock", "learn", "zettel-tests", "zettel-wifi", "zettel-login", "zettel-chessboard", "zettel-newsdigest", "zettel-resources"}},
		Reuse: &Reuse{Units: map[string][]string{
			// The webapp layer's boot budget is held to its driver's.
			".": {"webapp/test/webapp-layer/drive.ts"},
			// The world's layout is the e2e package's, and it checks each
			// system's tree is where it says (a file in each stands for its
			// directory).
			"stack": {"e2e/", "agent-shim/claude/shim/package.json", "agent-shim/shim-store/go.mod",
				"agent-shim/claude/shim-sidecar/go.mod", "daemon/go.mod", "requirements.json"},
			// The scans read the e2e package's sources, and the scenario matrix
			// the mocked vendor's scenarios, their goldens and the webapp
			// layer's areas it summarizes.
			// Its retired steps' pins name tests of the daemon's and the shim's
			// integration tiers, which it checks exist.
			"scans": {"e2e/", "testdata/scenario-goldens/", "agent-shim/claude/shim/src/fake/",
				"agent-shim/claude/shim/AGENTS.md", "webapp/test/webapp-layer/",
				"daemon/integration/", "agent-shim/claude/shim/test/"},
		}}},
	{Name: "e2e", Kind: E2E, Path: "e2e", TestParallel: map[string]Parallel{".": {Tests: 8, Slots: 2}}, VetTags: []string{"perf", "realtest"},
		Programs: map[string][]string{".": {"zettel", "fakeshim", "git", "shim-store", "shim-claude-sidecar", "shim-lock", "learn", "zettel-tests", "zettel-wifi", "zettel-login", "zettel-chessboard", "zettel-newsdigest", "zettel-resources"}},
		// THE WHOLE SUITE IS ONE REUSE UNIT, keyed on the build graphs of the
		// e2e module and of its Programs, and on what its worlds read beyond
		// them. What the shim bundle and the webapp layer are built from is
		// declared here, never their built output, which the suite builds
		// itself (the bundle into its own temp directory).
		Reuse: &Reuse{Inputs: e2eInputs,
			// The scripts and configs the suite hands to node, by what each
			// imports: the shim's bundle build, the webapp's own config, and
			// the webapp layer's vitest run with its tests and setup.
			Imports: []string{"agent-shim/claude/shim/build.mjs", "webapp/vite.config.ts", "webapp/vitest.webapp-layer.config.ts",
				"webapp/test/webapp-layer/", "webapp/test/setup-shared-integration.ts"}, Generated: []string{
				"agent-shim/claude/shim/node_modules/", "webapp/node_modules/", "webapp/.vite-cache/",
			}}},
}

// ShellcheckRoots are the directories the shellcheck suite's script walks for
// shell scripts: `bin/shellcheck.sh --roots`, spelled as Suite.Path is.
var ShellcheckRoots = []string{
	"bin/", "scripts/", "hooks/", "proto/scripts/", "skills/", "tree-sitter-tldr/", "wifi-helper/",
	"agent-shim/claude/shim/test/integration-support/", "/.githooks/", "/.claude/", "/bin/",
}

// harness is a script suite's declaration: its one unit, the whole suite,
// reads its script and paths.
func harness(paths ...string) *Reuse { return &Reuse{Inputs: paths} }

// scripts is the Reuse of a script suite whose scripts come from DIRS
// (Reuse.Scripts) and which reads PATHS beyond them.
func scripts(dirs []string, paths ...string) *Reuse { return &Reuse{Scripts: dirs, Inputs: paths} }

// moduleScripts is where most harnesses' scripts come from: the module's
// bin/.
var moduleScripts = []string{"bin/"}

// fakeGitScripts are the script directories a harness built on
// bin/lib-fake-git-fixture.sh or bin/lib-worktrees.sh reaches: the module's
// scripts, the repository's checked-in hooks it installs into each fixture,
// and its .claude and bin scripts it runs there.
var fakeGitScripts = []string{"bin/", "scripts/", "/.githooks/", "/.claude/", "/bin/"}

// loggingDensityInputs are the trees the logging-density report scans: every
// system's logging calls.
var loggingDensityInputs = []string{"daemon/", "agent-shim/claude/shim-sidecar/", "agent-shim/shim-store/", "agent-shim/logging/go/",
	"agent-shim/claude/shim/src/", "webapp/src/", "lisp/"}

// The reasons shared by several suites that are never reused.
const (
	onlyInCoverage  = "it runs only in a coverage run, which reuses nothing"
	perfMeasurement = "its verdict is a latency measurement of this run, not a function of its inputs"
)

// webappUnitInputs is what each webapp test file reads beyond its import
// graph, found by running every file confined to its graph (2026-11-11) and
// declaring each read it was refused. The scans over the webapp's sources and
// tests are rules, run by webapp-rules (rules/source-reads.test.ts keeps
// them out of test/), so a webapp test reads only the page it boots from and
// the build its vite config check makes.
var webappUnitInputs = func() map[string][]string {
	out := map[string][]string{}
	// The page the app boots from.
	for _, f := range []string{
		"test/integration/bubble-selection.integration.test.ts", "test/integration/client-log.integration.test.ts",
		"test/integration/composer.integration.test.ts", "test/integration/failures.integration.test.ts",
		"test/integration/feed-click-hold.integration.test.ts", "test/integration/feed-kinds.integration.test.ts",
		"test/integration/feed-routing.integration.test.ts", "test/integration/feed-tail.integration.test.ts",
		"test/integration/footer.integration.test.ts", "test/integration/held.integration.test.ts",
		"test/integration/lifecycle.integration.test.ts", "test/integration/merge-queue-offer.integration.test.ts",
		"test/integration/news-digest.integration.test.ts", "test/integration/page-mux.integration.test.ts",
		"test/integration/refusals.integration.test.ts", "test/integration/sidebar.integration.test.ts",
		"test/integration/streams.integration.test.ts", "test/integration/topbar.integration.test.ts",
		"test/main.test.ts",
	} {
		out[f] = []string{"webapp/index.html"}
	}
	// The vite config's own check builds from the page, as does the
	// integration harness's self check.
	for _, f := range []string{"test/vite-config.test.ts", "test/integration/harness.self.test.ts"} {
		out[f] = append(out[f], "webapp/index.html")
	}
	// The vite config's check builds the app from the page's entry.
	out["test/vite-config.test.ts"] = append(out["test/vite-config.test.ts"], "webapp/src/", "proto/gen/ts/", "proto/ts/", "agent-shim/logging/ts/")
	return out
}()

// shimUnitInputs is what each shim test file reads beyond its import graph,
// found by running every file confined to its graph (2026-11-11) and
// declaring each read it was refused.
var shimUnitInputs = func() map[string][]string {
	const shim = "agent-shim/claude/shim/"
	src, captures, tests := shim+"src/", shim+"testdata/captures/", shim+"test/"
	standIn := shim + "test/integration-support/shim-lock-stand-in.sh"
	out := map[string][]string{
		"scripts/capture/capture.test.mjs":             {shim + "scripts/capture/prompts.json"},
		"test/build-options.test.ts":                   {shim + "build.mjs", shim + "test/fakes/build-store-server.mjs"},
		"test/convert/place.test.ts":                   {src + "convert/"},
		"test/integration-support/detach-gate.test.ts": {shim + "test/integration/"},
		"test/store/stub-client.test.ts":               {shim + "test/store/"},
		// It bundles the fake store's process entry, with the shim's bundle
		// options, in a child node: the bundle reads the entry's whole graph.
		"test/fakes/store-server-main.test.ts": {shim + "test/fakes/", src, shim + "build-options.mjs", "proto/gen/ts/", "proto/ts/",
			"agent-shim/logging/ts/"},
	}
	// The source scans, each over the shim's own sources.
	for _, f := range []string{"test/convert/detached.test.ts", "test/convert/effort.test.ts",
		"test/log-classification.test.ts", "test/store/update-entry.test.ts", "test/vendor-guard.test.ts",
		"test/engine/serial-probe.test.ts", "test/engine/side-query.test.ts", "test/engine/vendor-probe.test.ts"} {
		out[f] = []string{src}
	}
	// The scans over the shim's own tests.
	for _, f := range []string{"test/log-records.test.ts", "test/vendor-transcript.test.ts"} {
		out[f] = []string{tests}
	}
	// The temp-directory rule's scan covers the tests and the capture
	// scripts; the vendor-path scan covers the sources and the tests.
	out["test/temp-dir.test.ts"] = []string{tests, shim + "scripts/"}
	out["test/engine/vendor-paths.test.ts"] = []string{src, tests}
	// The recorded vendor streams, read as data.
	for _, f := range []string{"test/convert/fold.test.ts", "test/convert/goldens/fixtures.test.ts", "test/convert/goldens/invariants.test.ts",
		"test/convert/goldens/record-plane.test.ts", "test/convert/goldens/scenarios.test.ts", "test/fake/golden-conformance.test.ts"} {
		out[f] = []string{captures}
	}
	// The integration files that start the lock helper's stand-in.
	for _, f := range []string{"test/integration/detached.test.ts", "test/integration/process.test.ts", "test/integration/record.test.ts",
		"test/integration/session.test.ts", "test/integration/transport.test.ts", "test/integration/turn.test.ts",
		"test/integration/gate.test.ts", "test/integration/task-board.test.ts"} {
		out[f] = []string{standIn}
	}
	return out
}()

// daemonUnitInputs is what each daemon package reads beyond its build graph,
// found by running every package confined to its build graph alone
// (2026-11-10, the integration pass 2026-11-11) and declaring each read it was
// refused.
var daemonUnitInputs = map[string][]string{
	// No daemon package reads the daemon's own sources: every rule test that
	// does lives in reposcans (daemon/reposcans/daemonrules), whose
	// TestNoDaemonCodeOutsideReposcansReadsGoSource fails one anywhere else.

	// The briefs, read as data.
	"internal/classifierupdate": {"prompts/"},
	"internal/gather":           {"prompts/"},
	"internal/prompthandler":    {"prompts/"},
	"internal/desktopnotify":    {"prompts/"},
	"internal/merge":            {"prompts/"},
	"internal/mergenotice":      {"prompts/"},
	"internal/namingdigest":     {"prompts/"},
	"internal/newsdigest":       {"prompts/"},
	"internal/prompts":          {"prompts/"},
	"internal/retarget":         {"prompts/"},
	"internal/revision":         {"prompts/"},
	"internal/slackwatch":       {"prompts/"},
	"internal/wssummary":        {"prompts/"},
	"internal/resolve/feed":     {"prompts/"},
	"internal/workspace":        {"prompts/"},
	// The vocabulary, read as data.
	"internal/buildid":         {"proto/vocab/"},
	"internal/dlog":            {"proto/vocab/"},
	"internal/handover":        {"proto/vocab/"},
	"internal/paint":           {"proto/vocab/"},
	"internal/resolve/footer":  {"proto/vocab/"},
	"internal/resolve/sidebar": {"proto/vocab/"},
	"internal/runtimemetrics":  {"proto/vocab/"},
	// The in-process scenario goldens: the shim's recorded scenarios, read
	// back against the vocabulary their frames name.
	"internal/scenariogolden": {"testdata/scenario-goldens/", "proto/vocab/"},
	"internal/sessionwatcher": {"proto/vocab/"},
	"internal/vocab":          {"proto/vocab/"},
	// The agent CLI's tests check every command a skill or a daemon brief
	// names, and that each API skill links the front door.
	// Its successor-environment test reads the real module root's requirements
	// manifest, the path paths.Checkout names.
	"cmd/zettel": {"skills/", "prompts/", "bin/zettel", "requirements.json"},
	// emacsapp reads the module's own requirements manifest, so the Emacs app
	// every merge gate runs is held to the manifest as it is written.
	"internal/emacsapp": {"requirements.json"},
	// gitclient pins the markers the merge queue's hook spells.
	"internal/gitclient": {"/.githooks/reference-transaction"},
	// lifecycleconfig pins the repository's own lifecycle config to the
	// pipeline its queue runs, and to the scripts it names.
	"internal/lifecycleconfig": {"/.zettel/", "bin/test-all.sh", "bin/deploy-landing.sh", "bin/push-release.sh", "bin/hooks/"},
	// The harness's deploy configuration reads the briefs and the landing
	// script, and the pinned checkout copies the module's requirements
	// manifest. Its stand-in requirements script carries the shell's own rule
	// for a service's label (bin/lib-home.sh).
	"integration/harness": {"prompts/", "bin/deploy-landing.sh", "bin/lib-home.sh", "requirements.json"},
	// prose holds the daemon's parse to the old webapp parser's golden
	// answers, and to the webapp's parsed-prose fixture.
	"internal/prose": {"tree-sitter-tldr/tldr/test/golden/golden.json", "webapp/test/fixtures/"},
	// The integration pass's sources are the files its test binary and its
	// programs are compiled from (reuse.AddGoCompiled), so no other daemon
	// file is an input of it. It boots the daemon on the briefs, the vocabulary
	// and the repository's lifecycle config, and the daemon half of every
	// mocked-vendor scenario (integration/scenariogoldens_test.go) reads the
	// shim's goldens and keeps its own feed.json beside them. Every daemon it
	// boots reads the module's requirements manifest (requireManifest), which
	// the pinned checkout links in.
	"integration[integration]": {"daemon/internal/wsm/testdata/layout3.sql", "prompts/", "proto/vocab/", "skills/", "bin/zettel",
		"/.githooks/reference-transaction", "/.zettel/", "bin/test-all.sh", "bin/deploy-landing.sh", "bin/lib-home.sh",
		"bin/push-release.sh", "bin/hooks/", "testdata/scenario-goldens/", "requirements.json"},
}

// e2eInputs is what the e2e suite's worlds read beyond its build graphs and
// its Imports (the build scripts and configs, with what they import), found by running the suite confined to them and declaring each read it was
// refused.
var e2eInputs = append([]string{
	"e2e/",
	// The shim the worlds spawn, bundled from its sources.
	"agent-shim/claude/shim/src/",
	"agent-shim/claude/shim/protobuf-runtime-aliases.ts", "agent-shim/claude/shim/package.json",
	"agent-shim/claude/shim/package-lock.json", "agent-shim/claude/shim/tsconfig.json",
	// The webapp layer: the real app under its own vitest config.
	"webapp/src/", "webapp/test/webapp-layer/", "webapp/test/setup-shared-integration.ts", "webapp/index.html",
	"webapp/package.json", "webapp/package-lock.json", "webapp/tsconfig.json",
	"proto/gen/ts/", "proto/ts/", "agent-shim/logging/ts/", "proto/vocab/", "images/",
	// What a booted daemon and its sessions read: the briefs, the skills, the
	// vocabulary, the manifest and the repository's lifecycle and hooks.
	"prompts/", "skills/", "requirements.json", "testdata/", "/.zettel/", "/.githooks/reference-transaction",
	// The scripts the worlds and the webapp layer run.
	"bin/zettel", "bin/test-all.sh", "bin/deploy-landing.sh", "bin/push-release.sh", "bin/hooks/",
	"bin/ensure-e2e-deps.sh", "bin/ensure-deps.sh", "bin/lib-node-store.sh", "bin/lib-home.sh", "bin/background.sh",
	"bin/fake-git.sh", "bin/fake-git.go",
}, metapromptFiles...)

// metapromptFiles are every metaprompt file the shim composes a session's
// metaprompt from (agent-shim/claude/shim/src/metaprompt.ts): its suite reads
// each back, so each is an input of the shim's and a region every run reads.
var metapromptFiles = []string{"metaprompt.md", "metaprompt-merge-queue.md", "metaprompt-queue-bypass.md", "metaprompt-lead.md"}

// AlwaysRunRegions are the parts of the repository placed as a whole rather
// than by a keyed suite's input set: chiefly what the never-reused suites
// read, such as the scripts the harnesses test. Spelled as Suite.Path is; a "/" suffix is a subtree. Every file of the
// repository is placed somewhere (a keyed suite's input set, a region here, or
// ReadByNoSuite), or the run fails its placement check: a new directory is
// unplaced until someone decides who tests it.
var AlwaysRunRegions = append([]string{
	// The module's scripts and what their harnesses read.
	"bin/", "scripts/", "skills/", "hooks/", "services/", "images/", "testdata/",
	// The metrics store's manifest and scrape config, which the requirements
	// harness reads and installs, as it renders every service's definition
	// (services/ documents them).
	"metrics/",
	// The proto suite (proto/scripts/test-validate.sh) reads the
	// contract's sources; the keyed suites read what they import of
	// proto/gen through their build graph, and proto/vocab as declared data.
	"proto/",
	// The tree-sitter-tldr suite (its own script, always run) reads both
	// grammars, their generated parsers and their corpora; the daemon reads
	// tldr's binding through its build graph and the golden answers as
	// declared data.
	"tree-sitter-tldr/",
	// The logging module's TS half, which the Vitest suites import.
	"agent-shim/logging/",
	// The Doom module files the ERT suite loads, the metaprompt the shim
	// suite reads, the logging contract ERT reads, the requirement manifest
	// and timing history the harnesses read.
	"config.el", "doctor.el", "packages.el", "logging-contract.md",
	"requirements.json", "test_time.csv",
	// Outside the module: the hooks, the .claude scripts and the repository's
	// bin/ each have their harness.
	"/.githooks/", "/.claude/", "/bin/",
}, metapromptFiles...)

// ReadByNoSuite are the files and subtrees no suite reads: prose, the
// owner's own Doom configuration, and the Wi-Fi helper app no suite builds. Each entry is reviewed: none may be broad
// enough to take in code a suite should test.
var ReadByNoSuite = []string{
	// The module's prose.
	"docs/", "plans/", "org/", "AGENTS.md", "agent-shim/AGENTS.md", ".gitattributes", ".gitignore",
	"DESIGN-protobuf-surfaces.md", "design-agent-shim-architecture.md", "design-async-response-streaming.md",
	"design-chessboard-widget.md", "design-compact-orange.html", "design-dark-accent-tuner.html", "design-dark-palette-tuner.html", "design-green-lighter.html", "design-red-blue-darker.html", "design-selection-less-intense.html", "design-sidebar-selection-options.html", "design-progress-footer-samples.html", "design-progress-footer.md",
	"design-shim-transport-inversion.md", "design-watcher-bubble-expansion.md", "design-workspace-sidebar-mock.html",
	"output-navigation-assessment.md",
	"test-coverage-autosave.md", "test-coverage-commands.md", "test-coverage-core.md", "test-coverage-history.md",
	"test-coverage-input.md", "test-coverage-keybindings.md", "test-coverage-notifications.md",
	"test-coverage-overlay.md", "test-coverage-panels.md", "test-coverage-sentinel.md", "test-coverage-session.md",
	"test-coverage-status.md", "test-coverage-worktree.md",
	// The owner's own Doom configuration, which no Zettel suite loads.
	"/config.el", "/init.el", "/packages.el", "/snippets/", "/modules/lang/", "/modules/config/", "/modules/app/chess/",
	"/clean-emacs.sh", "/.claude-repl-history", "/.gitignore",
	// The agents' sandbox's own state, which no suite reads.
	"/.agents-sandbox/",
	// The repository's prose.
	"/docs/", "/AGENTS.md", "/CLAUDE.md", "/README.md", "/SIDECAR-AUDIT-1.md", "/STORE-AUDIT-1.md",
}

// NotSuites is every test-named script that is deliberately NOT a suite, with
// why. A harness file the roster neither runs nor lists here fails
// TestEveryHarnessScriptIsRosteredOrExcluded: test-realtest.sh and
// test-e2e-coverage.sh ran nowhere in the full run until 2026-10-06, and
// nothing said so. Paths are spelled as Suite.Path is.
var NotSuites = map[string]string{
	// The scheduler itself: it runs the roster, it is not in it.
	"bin/test-all.sh": "the runner every suite runs under",
	// A container-free entry to the e2e Go suite, which the roster runs as
	// the "e2e" suite directly (Kind E2E); rostering this would run it twice.
	"bin/test-e2e.sh": "a manual entry to the e2e suite the roster already runs",
}

// Check refuses a roster whose reuse declarations cannot be what they say:
// a suite that declares neither its inputs (Reuse) nor why it never can be
// reused (NeverReused), or both, and a suite whose declaration both lists a
// unit's inputs and names that unit never reused. It refuses two suites
// writing one build directory (Builds) too. Every run starts with it, so an
// undeclared suite fails loudly instead of silently always running.
func Check(suites []Suite) error {
	errs := checkBuilds(suites)
	for _, s := range suites {
		never := strings.TrimSpace(s.NeverReused) != ""
		switch {
		case s.Reuse == nil && !never:
			errs = append(errs, fmt.Errorf("roster: %s declares no Reuse and no NeverReused reason: declare its inputs, or write why it can never be reused", s.Name))
		case s.Reuse != nil && s.NeverReused != "":
			errs = append(errs, fmt.Errorf("roster: %s declares both Reuse and NeverReused", s.Name))
		}
		if s.NpmDeps != "" && s.Kind != Script {
			errs = append(errs, fmt.Errorf("roster: %s declares NpmDeps, which only a Script suite may", s.Name))
		}
		if b := s.Batch; b != nil {
			switch {
			case !s.Batched():
				errs = append(errs, fmt.Errorf("roster: %s declares a Batch, but only a vitest or ERT suite's files are batched", s.Name))
			case b.Max < 1 || b.Min < 1 || b.Min > b.Max:
				errs = append(errs, fmt.Errorf("roster: %s declares Batch max %d min %d: both must be at least 1, and min no more than max", s.Name, b.Max, b.Min))
			}
		}
		if s.ERTFiles != "" {
			if s.Kind != ERT {
				errs = append(errs, fmt.Errorf("roster: %s declares ERTFiles, but only an ERT suite's files are chosen by a glob", s.Name))
			} else if _, err := filepath.Match(s.ERTFiles, ""); err != nil {
				errs = append(errs, fmt.Errorf("roster: %s declares ERTFiles %q, which is no glob: %w", s.Name, s.ERTFiles, err))
			}
		}
		errs = append(errs, checkVitestConfig(s)...)
		errs = append(errs, checkIntegrationBuild(s)...)
		if s.Reuse == nil {
			continue
		}
		if len(s.Reuse.Imports) > 0 && s.Kind != E2E && s.Kind != Script {
			errs = append(errs, fmt.Errorf("roster: %s declares Imports, which only a suite that is one unit reads", s.Name))
		}
		if s.Reuse.SourcesOnly && s.Kind != GoModule {
			errs = append(errs, fmt.Errorf("roster: %s declares SourcesOnly, but only a Go suite's tests are told what git ignores", s.Name))
		}
		var both []string
		for unit, why := range s.Reuse.Never {
			if strings.TrimSpace(why) == "" {
				errs = append(errs, fmt.Errorf("roster: %s names its unit %q never reused without a reason", s.Name, unit))
			}
			if _, ok := s.Reuse.Units[unit]; ok {
				both = append(both, unit)
			}
		}
		sort.Strings(both)
		for _, unit := range both {
			errs = append(errs, fmt.Errorf("roster: %s both declares its unit %q's inputs and names it never reused", s.Name, unit))
		}
	}
	return errors.Join(errs...)
}

// checkVitestConfig refuses a suite's own vitest config declared on any kind
// but Vitest, one without the directory its files lie in (or that directory
// without it), a directory not "/"-ended or outside Path, and one beside an
// integration config, which runs only beside the package's ordinary config.
func checkVitestConfig(s Suite) []error {
	if s.VitestConfig == "" && s.VitestDir == "" {
		return nil
	}
	switch {
	case s.Kind != Vitest:
		return []error{fmt.Errorf("roster: %s declares VitestConfig or VitestDir, but only a vitest suite runs a vitest config", s.Name)}
	case s.VitestConfig == "" || s.VitestDir == "":
		return []error{fmt.Errorf("roster: %s declares only one of VitestConfig %q and VitestDir %q: a suite's own config names the directory its files lie in", s.Name, s.VitestConfig, s.VitestDir)}
	case !strings.HasSuffix(s.VitestDir, "/") || strings.HasPrefix(s.VitestDir, "/") || strings.HasPrefix(s.VitestDir, "../"):
		return []error{fmt.Errorf("roster: %s declares VitestDir %q, which is no \"/\"-ended directory inside its Path", s.Name, s.VitestDir)}
	case s.IntegrationConfig != "":
		return []error{fmt.Errorf("roster: %s declares both its own VitestConfig and an IntegrationConfig: an integration config runs beside the package's ordinary one", s.Name)}
	}
	return nil
}

// checkIntegrationBuild refuses an integration build without the entries it
// compiles from (or entries without it), either on any kind but Vitest or
// without an integration config, and an entry outside Path.
func checkIntegrationBuild(s Suite) []error {
	if len(s.IntegrationBuild) == 0 && len(s.IntegrationEntries) == 0 {
		return nil
	}
	switch {
	case s.Kind != Vitest:
		return []error{fmt.Errorf("roster: %s declares IntegrationBuild or IntegrationEntries, but only a vitest suite's integration files spawn a build", s.Name)}
	case s.IntegrationConfig == "":
		return []error{fmt.Errorf("roster: %s declares IntegrationBuild or IntegrationEntries without an IntegrationConfig: only integration files spawn what the build makes", s.Name)}
	case len(s.IntegrationEntries) == 0:
		return []error{fmt.Errorf("roster: %s declares an IntegrationBuild without IntegrationEntries: what the build compiles would be left out of every integration file's key", s.Name)}
	case len(s.IntegrationBuild) == 0:
		return []error{fmt.Errorf("roster: %s declares IntegrationEntries %q without an IntegrationBuild: nothing compiles them", s.Name, s.IntegrationEntries)}
	}
	var errs []error
	for _, e := range s.IntegrationEntries {
		if e == "" || strings.HasPrefix(e, "/") || strings.HasPrefix(e, "../") {
			errs = append(errs, fmt.Errorf("roster: %s declares the IntegrationEntries entry %q, which is no file inside its Path", s.Name, e))
		}
	}
	return errs
}

// DefaultVitestConfig is the config `vitest run` reads when given none: a
// vitest package's ordinary config.
const DefaultVitestConfig = "vitest.config.ts"

// UnitConfig is the vitest config a Vitest suite's unit batches run under,
// relative to Path: its own (VitestConfig), or the package's ordinary one.
func (s Suite) UnitConfig() string {
	if s.VitestConfig != "" {
		return s.VitestConfig
	}
	return DefaultVitestConfig
}

// OwnsVitestFile reports whether rel (a file relative to Path) lies in the
// suite's own directory (VitestDir), so a selection of it is the suite's.
func (s Suite) OwnsVitestFile(rel string) bool {
	return s.VitestDir != "" && strings.HasPrefix(filepath.ToSlash(rel), s.VitestDir)
}

// checkBuilds refuses a build directory that is not a directory ("/"-ended),
// and two suites whose build directories are one, or one inside the other.
func checkBuilds(suites []Suite) []error {
	var errs []error
	type owned struct{ suite, dir string }
	var seen []owned
	for _, s := range suites {
		for _, dir := range s.Builds {
			if !strings.HasSuffix(dir, "/") {
				errs = append(errs, fmt.Errorf("roster: %s declares the build directory %q, which does not end in \"/\"", s.Name, dir))
				continue
			}
			for _, o := range seen {
				if o.suite != s.Name && (strings.HasPrefix(dir, o.dir) || strings.HasPrefix(o.dir, dir)) {
					errs = append(errs, fmt.Errorf("roster: %s and %s both write the build directory %s (%s): a build directory is one suite's alone", o.suite, s.Name, dir, o.dir))
				}
			}
			seen = append(seen, owned{s.Name, dir})
		}
	}
	return errs
}

// Batching is the suite's batching: its own, or DefaultBatching.
func (s Suite) Batching() Batching {
	if s.Batch != nil {
		return *s.Batch
	}
	return DefaultBatching
}

// Batched reports whether the suite's files are cut into batches.
func (s Suite) Batched() bool { return s.Kind == Vitest || s.Kind == ERT }

// Resolve turns a roster path into an absolute one: a path starting with "/"
// is relative to the repository root REPO, any other to the Zettel module
// root MODULE. It is the one reading of the convention Suite.Path, Reuse's
// paths and the placement lists are spelled in.
func Resolve(repo, module, p string) string {
	if strings.HasPrefix(p, "/") {
		return filepath.Join(repo, filepath.FromSlash(p[1:]))
	}
	return filepath.Join(module, filepath.FromSlash(p))
}

// Names is the roster's names, in roster order.
func Names() []string {
	out := make([]string, len(Suites))
	for i, s := range Suites {
		out[i] = s.Name
	}
	return out
}

// Harnesses is the names of the suites that test the module's bin/ scripts.
func Harnesses() []string {
	var out []string
	for _, s := range Suites {
		if s.Harness {
			out = append(out, s.Name)
		}
	}
	return out
}

// ertInputs are what every ERT chunk reads beyond its suite's directory: the
// Doom module files and the data the Emacs layer reads as the shared helpers
// load it.
var ertInputs = []string{
	"config.el", "doctor.el", "packages.el", "proto/vocab/", "images/", "skills/", "hooks/",
	"logging-contract.md", "metaprompt.md",
}

// RuleSuites is the names of the rule suites (Suite.Rules), in roster
// order: what a merge's gate runs first, before the rest of its suites.
func RuleSuites() []string {
	var out []string
	for _, s := range Suites {
		if s.Rules {
			out = append(out, s.Name)
		}
	}
	return out
}

// Lookup finds a suite by name.
func Lookup(name string) (Suite, bool) {
	for _, s := range Suites {
		if s.Name == name {
			return s, true
		}
	}
	return Suite{}, false
}
