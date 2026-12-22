package merge

import (
	"fmt"
	"sort"
	"strings"

	"agentrepl/testrun/roster"
)

// This file decides WHICH of the target repository's suites the test gate runs
// for one merge.
//
// THE INTENDED DESIGN, OWNER-RULED (2026-10-12, amended 2026-10-14):
// modules/app/agent-repl/AGENTS.md, "The merge queue's test gate and
// remediation contract". Do not change what a region selects, or what an empty
// selection does, without a conversation with the owner first.
//
// ONLY RELEVANT SYSTEMS ARE TESTED. A change to one system runs that system's
// own suites (its unit and integration tests) and the end-to-end suites that
// run that system for real: a system's own suites run every OTHER system as a
// mock (AGENTS.md, "A system's integration tests run that system alone"), so
// they never exercise another system, and only the end-to-end suites test the
// systems together. The wire contract selects every suite. A change to
// something several systems share -- the shared logging module, the
// cross-system harness itself -- fans out to its consumers plus the
// end-to-end suites.
//
// DOCUMENTATION SELECTS NOTHING, and neither does anything outside the module
// that no suite reads: the owner's own Doom configuration is exercised by no
// agent-repl suite. The repository paths a roster harness DOES read (the git
// hooks, the .claude scripts, the repository's bin/) select exactly the suites
// that read them. A selection that comes out EMPTY runs nothing at all
// (gate.go).
//
// UNKNOWN BEATS WRONG, INSIDE THE MODULE. The table is deliberately incomplete
// there: a module path matching no rule selects EVERY suite, so adding a
// directory to the module makes the gate more conservative, never less, and
// forgetting to map one costs time rather than correctness.

// AllSuites is the test runner's roster (agentrepl/testrun/roster), in roster
// order. A selection is reported in this order, so it reads the way the run
// reports. It IS the runner's list, imported rather than copied: a copy
// drifted seven suites behind it.
var AllSuites = roster.Names()

// FullRunSuites are the suites a full run runs, in roster order: the roster
// less the suites that run only in a coverage run or only when named. A
// full selection names THESE and never AllSuites: the gate's rest round
// names its suites with --suites, and the runner refuses a named
// coverage-only suite outside a coverage run (naming it and running nothing
// would read as a pass), so a round naming the whole roster ran nothing.
var FullRunSuites = fullRunSuites()

func fullRunSuites() []string {
	var names []string
	for _, name := range roster.Names() {
		s, ok := roster.Lookup(name)
		if !ok {
			panic(fmt.Sprintf("merge: roster.Names holds %q, which roster.Lookup does not know", name))
		}
		if s.Runs == roster.RunsAlways {
			names = append(names, name)
		}
	}
	return names
}

// scriptHarnessSuites are the suites that test the module's own bin/ scripts.
var scriptHarnessSuites = roster.Harnesses()

// moduleRoot is where the agent-repl module sits in the repository. Every rule
// is spelled relative to the repository root, because that is what a changed
// path is.
const moduleRoot = "modules/app/agent-repl/"

// matchKind is how one rule matches a repository-relative path.
type matchKind int

const (
	// matchSubtree matches every path under Path, which ends in "/".
	matchSubtree matchKind = iota
	// matchDirFile matches files sitting DIRECTLY in Path whose name starts
	// with Prefix and ends in Suffix. It exists for the module's root-level
	// files, which sit beside directories that map elsewhere.
	matchDirFile
	// matchExact matches one repository-relative path exactly.
	matchExact
	// matchSubtreeFile matches files anywhere under Path whose name ends in
	// Suffix.
	matchSubtreeFile
)

// suiteRule maps a region of the repository to the suites a change there can
// affect. Full selects the conservative full set; otherwise Suites is the
// selection, and an EMPTY Suites selects nothing.
type suiteRule struct {
	Kind   matchKind
	Path   string
	Prefix string
	Suffix string
	Full   bool
	Suites []string
}

// The suites that read the repository's own paths outside the module.
const (
	// backgroundHarness scans every test entry point of the repository: the
	// repository's bin/test-*.sh, the hooks and the .claude scripts.
	backgroundHarness = "background-harness"
	// testrunSuite's roster-coverage test globs the same test scripts.
	testrunSuite = "testrun"
	// worktreesLibHarness greps every .claude shell script.
	worktreesLibHarness = "worktrees-lib-harness"
	// shellcheck lints every shell script of the module and of the
	// repository's hooks, .claude scripts and bin/ (bin/shellcheck.sh).
	shellcheck = "shellcheck"
	// byteCompile byte-compiles lisp/'s sources under bin/compile-prelude.el
	// (bin/byte-compile.sh).
	byteCompile = "byte-compile"
	// repoScans reads every system's go.mod, Vitest imports, integration
	// sources and Go sources, and checks this selection and the proto helpers'
	// call sites against them (daemon/reposcans): a change to any system can
	// move its verdict.
	repoScans = "repo-scans"
)

// viteServerSuites is what a change to bin/vite-server.mjs, which every vite
// and vitest config imports, selects: bin/'s own, and the webapp's and the
// shim's.
var viteServerSuites = append(append([]string(nil), scriptHarnessSuites...),
	repoScans, "webapp", "webapp-rules", "webapp-webkit", "build-frontend-harness", "shim", "sidecar", "e2e-kit", "e2e")

// suiteRules is the mapping, most specific first: the FIRST rule that matches a
// path decides it. Each entry answers "a change here can break what?".
var suiteRules = []suiteRule{
	// The runner itself and the scripts it delegates to. A change to any of them
	// can invalidate any suite in the roster, so they take the full set rather
	// than the harness subset their directory otherwise maps to.
	{Kind: matchSubtree, Path: moduleRoot + "testrun/", Full: true},
	{Kind: matchExact, Path: moduleRoot + "bin/test-all.sh", Full: true},
	{Kind: matchExact, Path: moduleRoot + "bin/report-logging-density.sh", Full: true},
	// The byte-compile gate and its prelude: the gate, and the harnesses.
	{Kind: matchExact, Path: moduleRoot + "bin/byte-compile.sh", Suites: append(append([]string(nil), scriptHarnessSuites...), byteCompile, repoScans)},
	{Kind: matchExact, Path: moduleRoot + "bin/compile-prelude.el", Suites: append(append([]string(nil), scriptHarnessSuites...), byteCompile, repoScans)},
	// THE VITE SERVER EVERY VITE AND VITEST CONFIG SERVES THE MODULE THROUGH:
	// the webapp's and the shim's suites and builds read it, and what runs them.
	{Kind: matchExact, Path: moduleRoot + "bin/vite-server.mjs", Suites: viteServerSuites},
	{Kind: matchExact, Path: moduleRoot + "bin/vite-server.d.mts", Suites: viteServerSuites},
	// repo-scans reads the Go sources here too.
	{Kind: matchSubtree, Path: moduleRoot + "bin/", Suites: append(append([]string(nil), scriptHarnessSuites...), repoScans)},

	// The e2e harness, its own module (the world every scenario builds, and
	// its world-free helpers): its own suite, and the cross-system suite,
	// which imports it.
	{Kind: matchSubtree, Path: moduleRoot + "e2e/kit/", Suites: []string{"e2e-kit", "e2e", repoScans}},
	// The cross-system suite lives in e2e/; e2e-kit's scans read its sources.
	{Kind: matchSubtree, Path: moduleRoot + "e2e/", Suites: []string{"e2e-kit", "e2e", repoScans}},

	// ONE SYSTEM, ITS OWN SUITES, PLUS THE END-TO-END SUITES THAT RUN IT.
	// Every world of the end-to-end suite runs the store, the sidecar, the
	// daemon and its shims for real, and its webapp layer drives the real
	// webapp, so each system selects it. The daemon suite carries the
	// daemon's integration tests (daemon/integration) with it.
	// THE WEBAPP'S PARSED-PROSE FIXTURE IS THE DAEMON'S ANSWER: the daemon's
	// prose suite writes it from its inputs and fails while it is stale, and
	// the webapp's tests draw from it.
	{Kind: matchSubtree, Path: moduleRoot + "webapp/test/fixtures/", Suites: []string{"daemon", "webapp", "webapp-rules", "webapp-webkit", repoScans}},
	// e2e-kit reads the webapp layer's areas (its scenario matrix) and its driver's boot budget.
	{Kind: matchSubtree, Path: moduleRoot + "webapp/", Suites: []string{"webapp", "webapp-rules", "webapp-webkit", "build-frontend-harness", "e2e-kit", "e2e", repoScans}},
	// The whole-module scans are their own suite; nothing else reads them.
	{Kind: matchSubtree, Path: moduleRoot + "daemon/reposcans/", Suites: []string{repoScans}},
	{Kind: matchSubtree, Path: moduleRoot + "daemon/", Suites: []string{"daemon", "e2e-kit", "e2e", repoScans}},
	// The sidecar's mocked vendor IS the shim's fake mode, built from this tree,
	// and e2e-kit's scenario matrix reads its scenarios and its AGENTS.md.
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/claude/shim/", Suites: []string{"shim", "sidecar", "e2e-kit", "e2e", repoScans, shellcheck}},
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/claude/shim-sidecar/", Suites: []string{"sidecar", "e2e", repoScans}},
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/shim-store/", Suites: []string{"store", "e2e", repoScans}},
	// zettel, the knowledge graph service: its own suite.
	{Kind: matchSubtree, Path: moduleRoot + "zettel/", Suites: []string{"zettel", repoScans}},
	// the test service, which runs every merge gate: its own suite.
	{Kind: matchSubtree, Path: moduleRoot + "testservice/", Suites: []string{"testservice", repoScans}},
	// The shim's integration files, and the sidecar's mocked vendor, spawn the
	// real lock helper.
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/shim-lock/", Suites: []string{"lock", "shim", "sidecar", "e2e", repoScans}},
	// So do they the real vendor holder; every world's vendor is the mocked
	// one, which is no process to hold.
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/vendor-holder/", Suites: []string{"vendor-holder", "shim", repoScans}},
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/sockethold/", Suites: []string{"sockethold", "e2e", repoScans}},

	// SHARED BY SEVERAL SYSTEMS: their consumers, plus the end-to-end suites.
	// The logging module's Go half is replaced into the daemon, the store, the
	// sidecar, the lock helper, the vendor holder, the test runner, zettel and the test service; its TS half is imported by the shim and the
	// webapp (whose build harness builds the webapp).
	{Kind: matchSubtree, Path: moduleRoot + "agent-shim/logging/", Suites: []string{
		"logging", "logging-density", "daemon", "store", "sidecar", "lock", "vendor-holder", "sockethold", "zettel", "testservice", "shim", "webapp", "webapp-rules", "webapp-webkit", "build-frontend-harness", testrunSuite, "e2e-kit", "e2e", repoScans}},
	// The TLDR-tree grammars: their consumer, the daemon (which parses every
	// drawn text with tldr through cgo, internal/prose, and holds its reading
	// to tldr's golden answers), the end-to-end suites whose real daemon serves
	// that parse, and the scans that read the Go binding's go.mod. Each later
	// consumer joins this list as it starts parsing with them.
	{Kind: matchSubtree, Path: moduleRoot + "tree-sitter-tldr/", Suites: []string{"tree-sitter-tldr", "daemon", "e2e-kit", "e2e", repoScans, shellcheck}},

	// The wire contract every producer and consumer is generated from, and the
	// Go helpers beside it: every system and suite reads it, so every suite
	// runs.
	{Kind: matchSubtree, Path: moduleRoot + "proto/", Full: true},

	// THE BRIEFS ARE THE DAEMON'S INPUT, not prose: the daemon composes every
	// merge and repair prompt from prompts/, its suite pins each brief's
	// placeholders (internal/prompts), and its integration harness copies them
	// into every test daemon. A broken placeholder would land untested and then
	// fail every merge's brief, so prompts/ selects the daemon suite.
	{Kind: matchSubtree, Path: moduleRoot + "prompts/", Suites: []string{"daemon", "e2e"}},

	// DOCUMENTATION SELECTS NOTHING. The module's docs/, plans/ and org/
	// (the todo table of noticed deficiencies) hold prose, and so does every Markdown file at
	// the module root -- except the metaprompts, whose committed text the shim's
	// own suite reads back (test/metaprompt.test.ts). Markdown deeper in the
	// tree belongs to its system's region above: a suite may read it (the
	// shim's AGENTS.md, a testdata MANIFEST.md, a skill's SKILL.md).
	{Kind: matchSubtree, Path: moduleRoot + "docs/", Suites: []string{}},
	{Kind: matchSubtree, Path: moduleRoot + "plans/", Suites: []string{}},
	{Kind: matchSubtree, Path: moduleRoot + "org/", Suites: []string{}},
	// Every metaprompt the shim composes a session's metaprompt from, which its suite,
	// the sidecar's and the e2e suites read back.
	{Kind: matchDirFile, Path: moduleRoot, Prefix: "metaprompt", Suffix: ".md", Suites: []string{"shim", "sidecar", "e2e"}},
	{Kind: matchDirFile, Path: moduleRoot, Suffix: ".md", Suites: []string{}},

	// The module's elisp: every source and suite lives in lisp/, while the three
	// files Doom's module loader resolves by exact path (config.el, packages.el,
	// doctor.el) stay directly at the module root. `ert` carries Emacs's unit
	// and integration tests both.
	{Kind: matchDirFile, Path: moduleRoot, Suffix: ".el", Suites: []string{"ert", "ert-rules"}},
	// The repo scans read the wire decoders against the schema
	// (reposcans/wire_decoders_test.go).
	{Kind: matchSubtree, Path: moduleRoot + "lisp/", Suites: []string{"ert", "ert-rules", byteCompile, repoScans}},

	// OUTSIDE THE MODULE, the paths a roster harness reads select exactly the
	// suites that read them (roster.Suites spells them with a leading "/").
	// The shellcheck gate lints every script under these three roots
	// (roster.ShellcheckRoots), so each rule selects it too.
	// The hooks: each its own harness; the installer copies the pre-commit
	// hook; the background harness scans every hook; testrun's roster-coverage
	// test globs the hooks' test scripts.
	{Kind: matchExact, Path: ".githooks/pre-commit", Suites: []string{"precommit-harness", "install-harness", backgroundHarness, shellcheck}},
	{Kind: matchExact, Path: ".githooks/test-pre-commit.sh", Suites: []string{"precommit-harness", backgroundHarness, testrunSuite, shellcheck}},
	{Kind: matchExact, Path: ".githooks/reference-transaction", Suites: []string{"merge-queue-hook-harness", backgroundHarness, shellcheck}},
	{Kind: matchExact, Path: ".githooks/test-reference-transaction.sh", Suites: []string{"merge-queue-hook-harness", backgroundHarness, testrunSuite, shellcheck}},
	// push-release.sh sources the pre-push hook for its version lookup.
	{Kind: matchExact, Path: ".githooks/pre-push", Suites: []string{"release-tag-hook-harness", "push-release-harness", backgroundHarness, shellcheck}},
	{Kind: matchExact, Path: ".githooks/test-pre-push.sh", Suites: []string{"release-tag-hook-harness", backgroundHarness, testrunSuite, shellcheck}},
	{Kind: matchSubtree, Path: ".githooks/", Suites: []string{backgroundHarness, testrunSuite, shellcheck}},
	// The .claude scripts: the safe test runner and the installer each have
	// their harness; the background harness scans the top-level scripts, the
	// worktrees library's harness greps every one, and testrun's
	// roster-coverage test walks .claude for test scripts.
	{Kind: matchExact, Path: ".claude/safe-test-run.sh", Suites: []string{"safe-test-run-harness", backgroundHarness, worktreesLibHarness, shellcheck}},
	{Kind: matchExact, Path: ".claude/test-safe-test-run.sh", Suites: []string{"safe-test-run-harness", backgroundHarness, worktreesLibHarness, testrunSuite, shellcheck}},
	{Kind: matchExact, Path: ".claude/install.sh", Suites: []string{"install-harness", backgroundHarness, worktreesLibHarness, shellcheck}},
	{Kind: matchExact, Path: ".claude/test-install.sh", Suites: []string{"install-harness", backgroundHarness, worktreesLibHarness, testrunSuite, shellcheck}},
	{Kind: matchDirFile, Path: ".claude/", Suffix: ".sh", Suites: []string{backgroundHarness, worktreesLibHarness, testrunSuite, shellcheck}},
	{Kind: matchSubtreeFile, Path: ".claude/", Suffix: ".sh", Suites: []string{worktreesLibHarness, testrunSuite, shellcheck}},
	// The repository's bin/: the two workspace commands each have their
	// harness; the background harness and testrun's roster-coverage test read
	// its test scripts.
	{Kind: matchExact, Path: "bin/agent_repl_workspace", Suites: []string{"workspace-cli-harness", shellcheck}},
	{Kind: matchExact, Path: "bin/test-agent_repl_workspace.sh", Suites: []string{"workspace-cli-harness", backgroundHarness, testrunSuite, shellcheck}},
	{Kind: matchExact, Path: "bin/agent_repl_workspace_open", Suites: []string{"workspace-open-cli-harness", shellcheck}},
	{Kind: matchExact, Path: "bin/test-agent_repl_workspace_open.sh", Suites: []string{"workspace-open-cli-harness", backgroundHarness, testrunSuite, shellcheck}},
	{Kind: matchSubtree, Path: "bin/", Suites: []string{backgroundHarness, testrunSuite, shellcheck}},
}

// maxReasonPaths bounds how many touched paths the recorded reason names before
// it summarizes the rest. The reason is drawn, so it is bounded rather than
// complete; the daemon log carries the full list.
const maxReasonPaths = 6

// SuiteSelection is the gate's decision for one merge.
type SuiteSelection struct {
	// Suites are the selected suite names, in AllSuites order. It holds every
	// suite a full run runs (FullRunSuites) when Full is true, so a caller
	// never has to special-case the conservative answer into an empty
	// argument list. It is EMPTY when nothing
	// the merge changed is something a suite tests: the gate then runs nothing.
	Suites []string
	// Full reports that the complete set was chosen, because a touched module
	// path matched no rule, a path can invalidate any suite, or no paths could
	// be read.
	Full bool
	// Reason names the paths that drove the decision. It reads as an
	// explanation rather than a dump.
	Reason string
}

// Empty reports that the selection runs no suite at all.
func (s SuiteSelection) Empty() bool { return !s.Full && len(s.Suites) == 0 }

// matches reports whether one repository-relative path falls under this rule.
func (r suiteRule) matches(path string) bool {
	switch r.Kind {
	case matchExact:
		return path == r.Path
	case matchSubtree:
		return strings.HasPrefix(path, r.Path)
	case matchDirFile:
		rest, under := strings.CutPrefix(path, r.Path)
		return under && !strings.Contains(rest, "/") && strings.HasPrefix(rest, r.Prefix) && strings.HasSuffix(rest, r.Suffix)
	case matchSubtreeFile:
		return strings.HasPrefix(path, r.Path) && strings.HasSuffix(path, r.Suffix)
	}
	return false
}

// FullSelection is the conservative answer for a change whose paths could not
// be read: a gate that narrowed itself on an unread change would be narrowing
// on nothing. It names the suites a full run runs (FullRunSuites).
func FullSelection(reason string) SuiteSelection {
	return SuiteSelection{Suites: append([]string(nil), FullRunSuites...), Full: true, Reason: reason}
}

// SelectSuites decides which suites the gate runs for a change touching paths.
//
// It is a pure function of the path set, so the decision is reproducible from
// the merge's own record: the same paths always select the same suites, in the
// same order.
//
// AN EMPTY PATH SET SELECTS NOTHING: the branch changes nothing against the
// tip it stands on, so there is nothing for a suite to testify about. A path
// set that could not be READ is not empty; the caller answers FullSelection
// for it.
func SelectSuites(paths []string) SuiteSelection {
	if len(paths) == 0 {
		return SuiteSelection{Reason: "the branch changes no path against the tip it stands on, so no suite runs"}
	}
	selected := map[string]bool{}
	var unmapped []string
	for _, path := range paths {
		rule, ok := ruleFor(path)
		if !ok {
			// OUTSIDE THE MODULE, AN UNMAPPED PATH IS THE OWNER'S OWN
			// CONFIGURATION, which no suite exercises: it selects nothing.
			// Inside the module, unknown beats wrong.
			if strings.HasPrefix(path, moduleRoot) {
				unmapped = append(unmapped, path)
			}
			continue
		}
		if rule.Full {
			return FullSelection(fmt.Sprintf("%s can invalidate any suite, so every suite runs", path))
		}
		for _, suite := range rule.Suites {
			selected[suite] = true
		}
	}
	if len(unmapped) > 0 {
		return FullSelection(fmt.Sprintf("%s map to no known blast radius, so every suite runs", namePaths(unmapped)))
	}
	suites := inRosterOrder(selected)
	if len(suites) == 0 {
		return SuiteSelection{Reason: fmt.Sprintf("%s select no suite: documentation, or paths outside agent-repl that no suite reads", namePaths(paths))}
	}
	return SuiteSelection{Suites: suites,
		Reason: fmt.Sprintf("%s select %s", namePaths(paths), strings.Join(suites, ", "))}
}

// ruleFor finds the first rule matching a path.
func ruleFor(path string) (suiteRule, bool) {
	for _, rule := range suiteRules {
		if rule.matches(path) {
			return rule, true
		}
	}
	return suiteRule{}, false
}

// inRosterOrder renders a selected set in roster order.
func inRosterOrder(selected map[string]bool) []string {
	var out []string
	for _, suite := range AllSuites {
		if selected[suite] {
			out = append(out, suite)
		}
	}
	return out
}

// namePaths renders a bounded, stable list of paths for a reason sentence.
func namePaths(paths []string) string {
	unique := map[string]bool{}
	for _, p := range paths {
		unique[p] = true
	}
	named := make([]string, 0, len(unique))
	for p := range unique {
		named = append(named, p)
	}
	sort.Strings(named)
	if len(named) <= maxReasonPaths {
		return strings.Join(named, ", ")
	}
	return fmt.Sprintf("%s and %d more", strings.Join(named[:maxReasonPaths], ", "), len(named)-maxReasonPaths)
}

// validateSuites refuses a name the roster does not declare, at selection
// time. The script would refuse it at run time, and a gate that discovers its
// own roster drift by failing a merge has told the user nothing useful.
func validateSuites(suites []string) error {
	known := map[string]bool{}
	for _, suite := range AllSuites {
		known[suite] = true
	}
	for _, suite := range suites {
		if !known[suite] {
			return fmt.Errorf("merge: %q is not a suite the test runner's roster declares", suite)
		}
	}
	return nil
}
