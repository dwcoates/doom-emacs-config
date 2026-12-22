package merge

import (
	"agentrepl/testrun/roster"
	"slices"
	"strings"
	"testing"
)

// TestSelectSuitesNarrowsByBlastRadius covers the ordinary case: paths whose
// blast radius is known select only the suites that can testify about them.
//
// A change to any system also selects repo-scans, which checks this selection
// against every system's go.mod, Vitest imports and integration sources.
func TestSelectSuitesNarrowsByBlastRadius(t *testing.T) {
	tests := []struct {
		name  string
		paths []string
		want  []string
	}{
		{
			name:  "a webapp change selects the webapp suite, the build harness and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/webapp/src/App.tsx"},
			want:  []string{"build-frontend-harness", "webapp", "webapp-rules", "webapp-webkit", "e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "a brief change selects the daemon suite that composes and pins it, and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/prompts/merge-test-failure-resolve.md"},
			want:  []string{"daemon", "e2e"},
		},
		{
			name:  "a daemon change selects the daemon suite and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/daemon/internal/merge/run.go"},
			want:  []string{"daemon", "e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "the shared logging module selects its consumers and the cross-system suite",
			paths: []string{"modules/app/agent-repl/agent-shim/logging/go/log.go"},
			want:  []string{"daemon", "sidecar", "store", "lock", "vendor-holder", "sockethold", "zettel", "testservice", "shim", "webapp", "webapp-rules", "webapp-webkit", "build-frontend-harness", "testrun", "logging", "logging-density", "e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "an ordinary bin script selects the script harnesses",
			paths: []string{"modules/app/agent-repl/bin/build-frontend.sh"},
			want:  append(append([]string(nil), scriptHarnessSuites...), "repo-scans"),
		},
		{
			name:  "module-root elisp selects ert",
			paths: []string{"modules/app/agent-repl/config.el"},
			want:  []string{"ert", "ert-rules"},
		},
		{
			name:  "lisp/ selects ert, the byte-compile gate and the repo scans, which read its wire decoders",
			paths: []string{"modules/app/agent-repl/lisp/core.el"},
			want:  []string{"ert", "ert-rules", "byte-compile", "repo-scans"},
		},
		{
			name:  "the byte-compile gate selects itself, the script harnesses and the scans",
			paths: []string{"modules/app/agent-repl/bin/byte-compile.sh"},
			want:  append(append([]string(nil), scriptHarnessSuites...), "byte-compile", "repo-scans"),
		},
		{
			name:  "the byte-compile prelude selects the gate, the script harnesses and the scans",
			paths: []string{"modules/app/agent-repl/bin/compile-prelude.el"},
			want:  append(append([]string(nil), scriptHarnessSuites...), "byte-compile", "repo-scans"),
		},
		{
			name:  "the vite server every vite config imports selects the webapp's and the shim's suites besides bin/'s",
			paths: []string{"modules/app/agent-repl/bin/vite-server.mjs"},
			want:  append(append([]string(nil), scriptHarnessSuites...), "repo-scans", "webapp", "webapp-rules", "webapp-webkit", "build-frontend-harness", "shim", "sidecar", "e2e-kit", "e2e"),
		},
		{
			name:  "the vite server's declarations select what the server does",
			paths: []string{"modules/app/agent-repl/bin/vite-server.d.mts"},
			want:  append(append([]string(nil), scriptHarnessSuites...), "repo-scans", "webapp", "webapp-rules", "webapp-webkit", "build-frontend-harness", "shim", "sidecar", "e2e-kit", "e2e"),
		},
		{
			name:  "several regions union their selections",
			paths: []string{"modules/app/agent-repl/webapp/src/App.tsx", "modules/app/agent-repl/daemon/main.go"},
			want:  []string{"build-frontend-harness", "daemon", "webapp", "webapp-rules", "webapp-webkit", "e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "the e2e harness selects the cross-system suite, and the scans of its sources",
			paths: []string{"modules/app/agent-repl/e2e/world_test.go"},
			want:  []string{"e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "the e2e harness's world-free kit selects its own suite and the cross-system suite that imports it",
			paths: []string{"modules/app/agent-repl/e2e/kit/scenario/scenario.go"},
			want:  []string{"e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "a shim change selects the shim suite, the sidecar's mocked vendor and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/agent-shim/claude/shim/src/main.ts"},
			want:  []string{"shim", "sidecar", "e2e-kit", "e2e", "repo-scans", "shellcheck"},
		},
		{
			name:  "a sidecar change selects the sidecar suite and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/agent-shim/claude/shim-sidecar/main.go"},
			want:  []string{"sidecar", "e2e", "repo-scans"},
		},
		{
			name:  "zettel selects its own suite and the scans",
			paths: []string{"modules/app/agent-repl/zettel/main.go"},
			want:  []string{"zettel", "repo-scans"},
		},
		{
			name:  "the test service selects its own suite and the scans",
			paths: []string{"modules/app/agent-repl/testservice/internal/runs/runs.go"},
			want:  []string{"testservice", "repo-scans"},
		},
		{
			name:  "a store change selects the store suite and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/agent-shim/shim-store/main.go"},
			want:  []string{"store", "e2e", "repo-scans"},
		},
		{
			name:  "the committed metaprompt selects the shim suite that reads it back, and the end-to-end suites",
			paths: []string{"modules/app/agent-repl/metaprompt.md"},
			want:  []string{"shim", "sidecar", "e2e"},
		},
		{
			name:  "a role's metaprompt selects what the committed one does",
			paths: []string{"modules/app/agent-repl/metaprompt-lead.md"},
			want:  []string{"shim", "sidecar", "e2e"},
		},
		{
			name:  "other Markdown at the module root selects nothing",
			paths: []string{"modules/app/agent-repl/README.md"},
			want:  []string{},
		},
		{
			name:  "documentation beside a daemon change adds nothing to the daemon's selection",
			paths: []string{"modules/app/agent-repl/docs/USER-GUIDE.md", "modules/app/agent-repl/daemon/main.go"},
			want:  []string{"daemon", "e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "the owner's configuration beside a daemon change adds nothing to the daemon's selection",
			paths: []string{"config.el", "modules/app/agent-repl/daemon/main.go"},
			want:  []string{"daemon", "e2e-kit", "e2e", "repo-scans"},
		},
		{
			name:  "the pre-commit hook selects its harness, the installer's and the background scan",
			paths: []string{".githooks/pre-commit"},
			want:  []string{"precommit-harness", "install-harness", "background-harness", "shellcheck"},
		},
		{
			name:  "the pre-commit hook's own test selects its harness, the background scan and testrun",
			paths: []string{".githooks/test-pre-commit.sh"},
			want:  []string{"precommit-harness", "background-harness", "testrun", "shellcheck"},
		},
		{
			name:  "the reference-transaction hook selects its harness and the background scan",
			paths: []string{".githooks/reference-transaction"},
			want:  []string{"merge-queue-hook-harness", "background-harness", "shellcheck"},
		},
		{
			name:  "the pre-push hook selects its harness, push-release's and the background scan",
			paths: []string{".githooks/pre-push"},
			want:  []string{"release-tag-hook-harness", "push-release-harness", "background-harness", "shellcheck"},
		},
		{
			name:  "the pre-push hook's own test selects its harness, the background scan and testrun",
			paths: []string{".githooks/test-pre-push.sh"},
			want:  []string{"release-tag-hook-harness", "background-harness", "testrun", "shellcheck"},
		},
		{
			name:  "another hook selects the background scan and testrun",
			paths: []string{".githooks/post-checkout"},
			want:  []string{"background-harness", "testrun", "shellcheck"},
		},
		{
			name:  "the safe test runner selects its harness, the background scan and the worktrees library's",
			paths: []string{".claude/safe-test-run.sh"},
			want:  []string{"safe-test-run-harness", "background-harness", "worktrees-lib-harness", "shellcheck"},
		},
		{
			name:  "the installer selects its harness, the background scan and the worktrees library's",
			paths: []string{".claude/install.sh"},
			want:  []string{"install-harness", "background-harness", "worktrees-lib-harness", "shellcheck"},
		},
		{
			name:  "another top-level .claude script selects the scans that read it",
			paths: []string{".claude/check-external-boundaries.sh"},
			want:  []string{"background-harness", "worktrees-lib-harness", "testrun", "shellcheck"},
		},
		{
			name:  "a deeper .claude script selects the worktrees library's harness and testrun",
			paths: []string{".claude/skills/other/run.sh"},
			want:  []string{"worktrees-lib-harness", "testrun", "shellcheck"},
		},
		{
			name:  "the workspace command selects its harness",
			paths: []string{"bin/agent_repl_workspace"},
			want:  []string{"workspace-cli-harness", "shellcheck"},
		},
		{
			name:  "the workspace-open command selects its harness",
			paths: []string{"bin/agent_repl_workspace_open"},
			want:  []string{"workspace-open-cli-harness", "shellcheck"},
		},
		{
			name:  "the workspace command's test selects its harness, the background scan and testrun",
			paths: []string{"bin/test-agent_repl_workspace.sh"},
			want:  []string{"workspace-cli-harness", "background-harness", "testrun", "shellcheck"},
		},
		{
			name:  "another repository bin script selects the background scan and testrun",
			paths: []string{"bin/new-tool"},
			want:  []string{"background-harness", "testrun", "shellcheck"},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the changed paths are the whole input; selection is pure.
			want := inRosterOrder(setOf(tc.want))

			// Act.
			got := SelectSuites(tc.paths)

			// Assert.
			if got.Full {
				t.Fatalf("selection went full for %v, reason %q", tc.paths, got.Reason)
			}
			if strings.Join(got.Suites, ",") != strings.Join(want, ",") {
				t.Fatalf("selected %v, want %v", got.Suites, want)
			}
		})
	}
}

// TestSelectSuitesUnknownPathSelectsEverything covers the unknown-beats-wrong
// rule: one unmapped path widens the whole selection.
func TestSelectSuitesUnknownPathSelectsEverything(t *testing.T) {
	// Arrange: a mapped path alongside one that matches no rule.
	paths := []string{"modules/app/agent-repl/webapp/src/App.tsx", "modules/app/agent-repl/newthing/main.go"}

	// Act.
	got := SelectSuites(paths)

	// Assert.
	if !got.Full {
		t.Fatalf("an unmapped path did not select the full set: %v", got.Suites)
	}
	if strings.Join(got.Suites, ",") != strings.Join(FullRunSuites, ",") {
		t.Fatalf("full selection = %v, want every suite a full run runs %v", got.Suites, FullRunSuites)
	}
	if !strings.Contains(got.Reason, "modules/app/agent-repl/newthing/main.go") {
		t.Fatalf("the reason does not name the unmapped path: %q", got.Reason)
	}
}

// TestSelectSuitesRunnerScriptSelectsEverything covers the three scripts that
// ARE the runner: a change to one can invalidate any suite.
func TestSelectSuitesRunnerScriptSelectsEverything(t *testing.T) {
	tests := []string{
		"modules/app/agent-repl/bin/test-all.sh",
		"modules/app/agent-repl/testrun/internal/sched/plan.go",
		"modules/app/agent-repl/testrun/roster/roster.go",
		"modules/app/agent-repl/bin/report-logging-density.sh",
		"modules/app/agent-repl/proto/src/frontend/v1/feed.proto",
		"modules/app/agent-repl/proto/helpers/go/rosterwalk/rosterwalk.go",
	}
	for _, path := range tests {
		t.Run(path, func(t *testing.T) {
			// Arrange: the runner script alone.
			paths := []string{path}

			// Act.
			got := SelectSuites(paths)

			// Assert.
			if !got.Full {
				t.Fatalf("%s did not select the full set: %v", path, got.Suites)
			}
		})
	}
}

// TestSelectSuitesMapsShimLockToItsSuiteAndTheShims covers the shim-lock
// module: its own suite, plus the shim's, whose integration files spawn the
// real lock helper, and the end-to-end suites.
func TestSelectSuitesMapsShimLockToItsSuiteAndTheShims(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/agent-shim/shim-lock/main.go"})

	// Assert.
	want := strings.Join(inRosterOrder(setOf([]string{"lock", "shim", "sidecar", "e2e", "repo-scans"})), ",")
	if got.Full || strings.Join(got.Suites, ",") != want {
		t.Fatalf("shim-lock selected %v (full=%v), want %s", got.Suites, got.Full, want)
	}
}

// TestSelectSuitesMapsTheVendorHolderToItsSuiteAndTheShims covers the vendor
// holder: its own suite, the shim's, whose integration files hold a scripted
// child with the real one, and the scans.
func TestSelectSuitesMapsTheVendorHolderToItsSuiteAndTheShims(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/agent-shim/vendor-holder/main.go"})

	// Assert.
	want := strings.Join(inRosterOrder(setOf([]string{"vendor-holder", "shim", "repo-scans"})), ",")
	if got.Full || strings.Join(got.Suites, ",") != want {
		t.Fatalf("vendor-holder selected %v (full=%v), want %s", got.Suites, got.Full, want)
	}
}

// TestSelectSuitesMapsTheSocketHolderToItsSuite covers the socket holder: its
// own suite, the end-to-end suites and the scans.
func TestSelectSuitesMapsTheSocketHolderToItsSuite(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/agent-shim/sockethold/main.go"})

	// Assert.
	want := strings.Join(inRosterOrder(setOf([]string{"sockethold", "e2e", "repo-scans"})), ",")
	if got.Full || strings.Join(got.Suites, ",") != want {
		t.Fatalf("sockethold selected %v (full=%v), want %s", got.Suites, got.Full, want)
	}
}

// TestSelectSuitesMapsTheGrammarToItsConsumers covers tree-sitter-tldr/: a
// shared component selects its own suite, its consumer the daemon, the
// end-to-end suites whose real daemon serves the parse, and the scans, in
// roster order.
func TestSelectSuitesMapsTheGrammarToItsConsumers(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/tree-sitter-tldr/tldr/grammar.js"})

	// Assert.
	if got.Full || strings.Join(got.Suites, ",") != "daemon,repo-scans,tree-sitter-tldr,shellcheck,e2e-kit,e2e" {
		t.Fatalf("the grammar selected %v (full=%v), want the daemon, tree-sitter-tldr, shellcheck, e2e-kit, e2e and repo-scans", got.Suites, got.Full)
	}
}

// TestSelectSuitesMapsTheProseFixtureToItsWriterAndReader covers the webapp's
// parsed-prose fixture: the daemon suite that writes it, the webapp suite
// that draws from it, and the scans.
func TestSelectSuitesMapsTheProseFixtureToItsWriterAndReader(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/webapp/test/fixtures/parsed-prose.json"})

	// Assert.
	if got.Full || strings.Join(got.Suites, ",") != "daemon,repo-scans,webapp,webapp-rules,webapp-webkit" {
		t.Fatalf("the prose fixture selected %v (full=%v), want daemon, webapp and repo-scans", got.Suites, got.Full)
	}
}

// TestSelectSuitesABinScriptSelectsEveryHarness covers bin/: a change there
// can break any of the harnesses that test the module's scripts, and the
// repo-scans suite reads the Go sources there.
func TestSelectSuitesABinScriptSelectsEveryHarness(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/bin/background.sh"})

	// Assert.
	want := strings.Join(inRosterOrder(setOf(append(roster.Harnesses(), "repo-scans"))), ",")
	if got.Full || strings.Join(got.Suites, ",") != want {
		t.Fatalf("a bin/ change selected %v, want every bin/ harness and repo-scans: %s", got.Suites, want)
	}
}

// TestAllSuitesIsTheRunnersRoster covers the drift this list once had: it is
// the runner's own roster, in its order.
func TestAllSuitesIsTheRunnersRoster(t *testing.T) {
	if strings.Join(AllSuites, ",") != strings.Join(roster.Names(), ",") {
		t.Fatalf("AllSuites = %v, want the roster %v", AllSuites, roster.Names())
	}
}

// TestSelectSuitesSelectsNothing covers every change that runs no suite.
func TestSelectSuitesSelectsNothing(t *testing.T) {
	tests := []struct {
		name  string
		paths []string
	}{
		{name: "an empty diff", paths: nil},
		{name: "the module's docs", paths: []string{"modules/app/agent-repl/docs/USER-GUIDE.md"}},
		{name: "the module's plans", paths: []string{"modules/app/agent-repl/plans/lazy-tail-first-replay-plan.md"}},
		{name: "the module's todo table", paths: []string{"modules/app/agent-repl/org/todo.md"}},
		{name: "Markdown at the module root", paths: []string{"modules/app/agent-repl/AGENTS.md"}},
		{name: "the owner's Doom configuration", paths: []string{"config.el"}},
		{name: "another module of the configuration", paths: []string{"modules/lang/personal-cc/config.el"}},
		{name: ".claude prose", paths: []string{".claude/agents/opus-medium.md"}},
		{name: "the repository's settings", paths: []string{".claude/settings.json"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := SelectSuites(tc.paths)

			// Assert.
			if !got.Empty() {
				t.Fatalf("%v selected %v (full=%v), want no suite", tc.paths, got.Suites, got.Full)
			}
		})
	}
}

// TestSelectSuitesNamesWhyNothingRuns covers the empty selection's reason: it
// names the paths that select nothing.
func TestSelectSuitesNamesWhyNothingRuns(t *testing.T) {
	// Act.
	got := SelectSuites([]string{"modules/app/agent-repl/docs/USER-GUIDE.md"})

	// Assert.
	if !strings.Contains(got.Reason, "modules/app/agent-repl/docs/USER-GUIDE.md") || !strings.Contains(got.Reason, "select no suite") {
		t.Fatalf("reason = %q, want the path and why it selects nothing", got.Reason)
	}
}

// TestFullSelectionIsEverySuiteAFullRunRuns covers the unread change's
// answer: every suite a full run runs, and not the roster's coverage-only or
// named-only suites.
func TestFullSelectionIsEverySuiteAFullRunRuns(t *testing.T) {
	// Act.
	got := FullSelection("the paths could not be read")

	// Assert.
	if !got.Full || strings.Join(got.Suites, ",") != strings.Join(FullRunSuites, ",") || got.Empty() {
		t.Fatalf("FullSelection = %+v, want every suite a full run runs", got)
	}
}

// TestFullRunSuitesAreTheRosterLessTheConditionalSuites covers what a full
// selection may name: the gate passes a non-full phase with --suites, and the
// runner refuses a named coverage-only suite outside a coverage run, so a
// phase naming one ran nothing (eight merges gave up on it on 2026-12-02).
func TestFullRunSuitesAreTheRosterLessTheConditionalSuites(t *testing.T) {
	tests := []struct {
		name  string
		suite string
		runs  roster.RunCondition
		want  bool
	}{
		{name: "an always-run suite is named", suite: "daemon", runs: roster.RunsAlways, want: true},
		{name: "a coverage-only suite is left out", suite: "webapp-coverage-honesty", runs: roster.RunsInCoverage, want: false},
		{name: "a named-only suite is left out", suite: "e2e-perf", runs: roster.RunsWhenNamed, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the case's suite is in the roster under the condition it says.
			s, ok := roster.Lookup(tt.suite)
			if !ok || s.Runs != tt.runs {
				t.Fatalf("roster.Lookup(%q) = %+v, %v; want a suite with Runs %v", tt.suite, s, ok, tt.runs)
			}

			// Act.
			got := slices.Contains(FullRunSuites, tt.suite)

			// Assert.
			if got != tt.want {
				t.Fatalf("FullRunSuites holds %q: %v, want %v", tt.suite, got, tt.want)
			}
		})
	}
	t.Run("every full-run suite is in the roster, in its order", func(t *testing.T) {
		var want []string
		for _, name := range roster.Names() {
			if s, _ := roster.Lookup(name); s.Runs == roster.RunsAlways {
				want = append(want, name)
			}
		}
		if strings.Join(FullRunSuites, ",") != strings.Join(want, ",") {
			t.Fatalf("FullRunSuites = %v, want %v", FullRunSuites, want)
		}
	})
}

// TestSelectSuitesReportsInRosterOrder covers the ordering contract: a
// selection reads the way bin/test-all.sh runs.
func TestSelectSuitesReportsInRosterOrder(t *testing.T) {
	// Arrange: paths given in the reverse of the roster's order.
	paths := []string{
		"modules/app/agent-repl/webapp/src/App.tsx",
		"modules/app/agent-repl/lisp/core.el",
	}

	// Act.
	got := SelectSuites(paths)

	// Assert.
	if strings.Join(got.Suites, ",") != "build-frontend-harness,ert,ert-rules,repo-scans,webapp,webapp-rules,webapp-webkit,byte-compile,e2e-kit,e2e" {
		t.Fatalf("selection order is %v, want the roster's own order", got.Suites)
	}
}

// TestSelectSuitesBoundsTheReason covers the reason's bound: it explains rather
// than dumping every path.
func TestSelectSuitesBoundsTheReason(t *testing.T) {
	// Arrange: more unmapped paths than the reason names.
	paths := []string{"a/1", "a/2", "a/3", "a/4", "a/5", "a/6", "a/7", "a/8"}

	// Act.
	got := SelectSuites(paths)

	// Assert.
	if !strings.Contains(got.Reason, "and 2 more") {
		t.Fatalf("the reason did not summarize the overflow: %q", got.Reason)
	}
}

// TestValidateSuitesRefusesAnUnknownName covers the roster-drift guard: a name
// bin/test-all.sh does not declare is refused at selection time.
func TestValidateSuitesRefusesAnUnknownName(t *testing.T) {
	// Arrange: one real suite and one that never existed.
	suites := []string{"daemon", "not-a-suite"}

	// Act.
	err := validateSuites(suites)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "not-a-suite") {
		t.Fatalf("validateSuites accepted an unknown name, err = %v", err)
	}
}

// TestSelectedSuitesAreAllDeclared covers the table's own integrity: every
// suite a rule can select is one the roster declares.
func TestSelectedSuitesAreAllDeclared(t *testing.T) {
	for _, rule := range suiteRules {
		t.Run(rule.Path, func(t *testing.T) {
			// Arrange: the rule's own suite list.
			suites := rule.Suites

			// Act.
			err := validateSuites(suites)

			// Assert.
			if err != nil {
				t.Fatalf("rule %s names a suite the roster does not declare: %v", rule.Path, err)
			}
		})
	}
}

// setOf turns a suite list into the set inRosterOrder consumes.
func setOf(suites []string) map[string]bool {
	out := map[string]bool{}
	for _, s := range suites {
		out[s] = true
	}
	return out
}
