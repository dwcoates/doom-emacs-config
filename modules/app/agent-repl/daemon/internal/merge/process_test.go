package merge

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"sort"
	"strings"
	"testing"

	"agentrepl/logging/logsite"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/wsm"
)

// TestOtherRepoTabSequence covers the other method: landing, tests and PR work
// are the configured prompts' job there, so nothing between them runs.
func TestOtherRepoTabSequence(t *testing.T) {
	// Arrange: a workspace of a repository that is not the daemon's, with both
	// prompts configured.
	h := newHarness(t)
	h.configurePromptHooks([]string{"before"}, []string{"after"})
	h.briefs["before"] = nil
	h.briefs["after"] = nil
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	want := []string{TabQueue, TabPreDeploy, TabPostDeploy}
	if got := h.feed.tabSequence(); !equal(got, want) {
		t.Fatalf("the tab sequence is %v, want %v", got, want)
	}
}

// TestAnUntestedLocalMergeLandsWithNoGate covers a repository whose local
// merge states it runs no tests (repoconfig.v1.DeployTestsUntested): the
// rebased branch lands with no tests round and no runner started.
func TestAnUntestedLocalMergeLandsWithNoGate(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.emacsRepo()
	h.mu.Lock()
	lm := h.config.GetPreDeploy().GetLocalMerge()
	lm.Tests = &repoconfigv1.DeployLocalMergeTests{Kind: &repoconfigv1.DeployLocalMergeTests_Untested{Untested: &repoconfigv1.DeployTestsUntested{}}}
	lm.VersionTag = nil
	h.mu.Unlock()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"src/emacs.c"}
	enqueue(t, h)

	// Act
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("the merge is %q, want %q", facts.State, StateMerged)
	}
	if !h.git.seen("merge_no_ff") {
		t.Fatal("the untested local merge never landed its branch")
	}
	if got := h.feed.tabSequence(); slices.Contains(got, TabTests) || slices.Contains(got, TabFixes) {
		t.Fatalf("the tab sequence is %v, want no tests or fixes tab", got)
	}
	h.runner.mu.Lock()
	runs := len(h.runner.argv)
	h.runner.mu.Unlock()
	if runs != 0 {
		t.Fatalf("test runner invocations = %d, want none", runs)
	}
	if _, ok := h.recordFor(dlog.LevelInfo, "daemon.merge.tests"); !ok {
		t.Fatal("no daemon.merge.tests record says the branch landed untested")
	}
}

// TestOtherRepoNeverTouchesGitsMergeVerb covers the same ruling from the git
// side: a repository that lands through a CI merge queue is never merged
// locally, because that would duplicate the commits CI owns.
func TestOtherRepoNeverTouchesGitsMergeVerb(t *testing.T) {
	// Arrange: a non-self repository with no configured prompts.
	h := newHarness(t)
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if h.git.seen("merge_no_ff") {
		t.Fatal("a merge outside the daemon's own repository ran the local merge")
	}
}

// TestPrePromptFailureFailsTheRun covers the configured before-action: it is
// the workspace's own precondition, so merging past a failed one would land
// work its author said was not ready.
func TestPrePromptFailureFailsTheRun(t *testing.T) {
	// Arrange: a before-action whose turn fails.
	h := newHarness(t)
	h.emacsRepo()
	h.configurePromptHooks([]string{"before"}, nil)
	h.briefs["before"] = nil
	h.turnCloses = []wsm.TurnClose{wsm.CloseFailed}
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	if h.git.seen("merge_no_ff") {
		t.Fatal("the merge ran after its before-action failed")
	}
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateFailed {
		t.Fatalf("the merge is %q, want %q", facts.State, StateFailed)
	}
}

// TestAPrePromptWhoseAgentProcessDiedFailsTheRun covers the other failed
// close: a before-action whose turn the agent process cut by dying did not
// complete either.
func TestAPrePromptWhoseAgentProcessDiedFailsTheRun(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.emacsRepo()
	h.configurePromptHooks([]string{"before"}, nil)
	h.briefs["before"] = nil
	h.turnCloses = []wsm.TurnClose{wsm.CloseAgentDied}
	enqueue(t, h)

	// Act
	_ = h.admit(context.Background())

	// Assert
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateFailed {
		t.Fatalf("the merge is %q, want %q", facts.State, StateFailed)
	}
}

// TestAPostDeployHookFailureFailsTheDeployAndKeepsTheLanding covers a hook
// that fails after the local merge landed: the deploy fails, so the workspace
// is told to investigate, and its account names the commit that stands.
func TestAPostDeployHookFailureFailsTheDeployAndKeepsTheLanding(t *testing.T) {
	// Arrange: a landed merge whose post-deploy prompt hook's turn fails.
	h := newHarness(t)
	h.emacsRepo()
	h.configurePromptHooks(nil, []string{"after"})
	h.briefs["after"] = nil
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	h.turnCloses = []wsm.TurnClose{wsm.CloseFailed}
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateFailed || facts.FailedArea != footer.FailedHook {
		t.Fatalf("the deploy is %q in %q, want %q in %q", facts.State, facts.FailedArea, StateFailed, footer.FailedHook)
	}
	if !strings.Contains(facts.Detail, "it landed as commit abc123def4") {
		t.Fatalf("the failure reads %q, want the landed commit named", facts.Detail)
	}
}

// TestSessionlessWorkspaceWithAConfiguredPromptIsRevived covers
// revival-is-implicit: a configured prompt needs a session, so one is started
// under the lease rather than the merge refusing.
func TestSessionlessWorkspaceWithAConfiguredPromptIsRevived(t *testing.T) {
	// Arrange: a workspace with no session and a before-action.
	h := newHarness(t)
	h.configurePromptHooks([]string{"before"}, nil)
	h.briefs["before"] = nil
	h.db.mu.Lock()
	delete(h.db.sessions, theWorkspace)
	h.db.mu.Unlock()
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.mu.Lock()
	defer h.mu.Unlock()
	if len(h.startedSessions) != 1 || h.startedSessions[0] != theWorkspace {
		t.Fatalf("sessions started: %v, want exactly this workspace's", h.startedSessions)
	}
}

// TestSessionlessWorkspaceWithNoPromptsMergesSessionless covers the other half:
// only a workspace with no configured prompts merges truly sessionless.
func TestSessionlessWorkspaceWithNoPromptsMergesSessionless(t *testing.T) {
	// Arrange: no session and no configured actions.
	h := newHarness(t)
	h.db.mu.Lock()
	delete(h.db.sessions, theWorkspace)
	h.db.mu.Unlock()
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.mu.Lock()
	defer h.mu.Unlock()
	if len(h.startedSessions) != 0 {
		t.Fatalf("a sessionless merge with no prompts revived %v", h.startedSessions)
	}
}

// TestAResolvedConflictCommitsNothingOfTheDaemonsOwn pins who writes a
// resolution: the agent, on its own branch. The daemon records no commit of its
// own anywhere, so nothing it made can land on the target unreviewed.
func TestAResolvedConflictCommitsNothingOfTheDaemonsOwn(t *testing.T) {
	// Arrange: a conflict the agent resolves on its branch.
	h := newHarness(t)
	h.emacsRepo()
	h.git.outcomes = append(h.git.outcomes, mergeConflicted("a.go"))
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.git.mu.Lock()
	defer h.git.mu.Unlock()
	if len(h.git.commitMessages) != 0 {
		t.Fatalf("the daemon made commits %v, want none of its own", h.git.commitMessages)
	}
}

// TestAMergeGitRefusesSurfacesTheGitFailure covers the seam: the leaf's
// failure to make the merge at all is the merge's failure, never swallowed.
func TestAMergeGitRefusesSurfacesTheGitFailure(t *testing.T) {
	// Arrange: a merge git refuses outright.
	h := newHarness(t)
	h.emacsRepo()
	h.git.mergeErr = errors.New("refusing to merge unrelated histories")
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert: the failure is the MERGE's, stated on its own facts. The pump's
	// return is not where it surfaces: one merge ending badly must not stop
	// the queue behind it, so the run's terminal is the report.
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateFailed {
		t.Fatalf("the merge is %q after git refused it, want it failed", facts.State)
	}
	if !strings.Contains(facts.Detail, "unrelated histories") {
		t.Fatalf("the merge's detail = %q, want git's own account of the refusal", facts.Detail)
	}
}

// TestGateSelectsSuitesFromTheLandedRange covers the narrowing: the gate runs
// the suites the landed paths can break, and passes them to the script.
func TestGateSelectsSuitesFromTheLandedRange(t *testing.T) {
	// Arrange: a merge touching only the webapp.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/webapp/src/App.tsx"}
	h.gatePasses("build-frontend-harness", "webapp")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if len(h.runner.argv) != 1 {
		t.Fatalf("the gate ran %d times, want once", len(h.runner.argv))
	}
	got := strings.Join(h.runner.argv[0], " ")
	if !strings.Contains(got, "--suites build-frontend-harness,repo-scans,webapp") {
		t.Fatalf("the gate was invoked as %q, want the narrowed suites", got)
	}
}

// TestGatePassesNoNarrowingForTheFullSet covers the conservative answer: running
// everything is the script's own default, so a full selection hands it no flag.
func TestGatePassesNoNarrowingForTheFullSet(t *testing.T) {
	// Arrange: a merge touching a module path no rule maps.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/tools/unknown/main.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.runner.mu.Lock()
	defer h.runner.mu.Unlock()
	if strings.Contains(strings.Join(h.runner.argv[0], " "), "--suites") {
		t.Fatalf("a full selection was narrowed: %v", h.runner.argv[0])
	}
}

// TestFixesLoopOpensASecondRunInTheOneTestsTab covers the nesting: a re-run is
// a SECOND RUN subtab of the one tests tab, never a second tests tab.
func TestFixesLoopOpensASecondRunInTheOneTestsTab(t *testing.T) {
	// Arrange: a gate that fails once and then passes.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gateFails("daemon")
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if rounds := h.feed.roundsOfKind(TabTests); !slices.Equal(rounds, []int{1}) {
		t.Fatalf("the tests tab drew rounds %v, want one tests tab", rounds)
	}
	if runs := h.feed.labelsOfKind(rowTestsRun); !slices.Equal(runs, []string{"run 1", "run 2"}) {
		t.Fatalf("the runs drawn are %v, want a first and a second", runs)
	}
	if fixing := h.feed.labelsOfKind(rowTestsRunFixing); !slices.Equal(fixing, []string{"run 1"}) {
		t.Fatalf("the fixing attempts drawn are %v, want the one that followed run 1", fixing)
	}
	if rounds := h.feed.roundsOfKind(TabFixes); !slices.Equal(rounds, []int{1}) {
		t.Fatalf("the fixing-tests tab drew rounds %v, want one fixing-tests tab", rounds)
	}
}

// TestTestsTabCarriesPaintedSpans covers the tab's content: the daemon parses
// the terminal's escapes once and the client paints classes.
func TestTestsTabCarriesPaintedSpans(t *testing.T) {
	// Arrange: a passing gate with output.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	// The whole-module scans are a region whose blast radius is a SINGLE
	// suite, which is what keeps this test about one painted span rather than
	// about the selector's fan-out.
	h.git.changed = []string{"modules/app/agent-repl/daemon/reposcans/scan.go"}
	h.gatePasses("repo-scans")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	tab := h.feed.lastTabOfKind(rowTestsRun)
	suites := tab.GetTestsRun().GetOutput().GetSuites()
	if len(suites) != 1 || suites[0].GetName() != "repo-scans" {
		t.Fatalf("the run drew %d suite(s), want the one that ran", len(suites))
	}
	if _, passed := suites[0].GetState().(*frontendv1.FeedMergeTestSuite_Passed); !passed {
		t.Fatalf("the suite's state is %T, want passed", suites[0].GetState())
	}
	if len(suites[0].GetOutput()) == 0 {
		t.Fatal("the suite carried no painted output")
	}
}

// TestGateArchivesEveryRun covers the archive: a multi-suite runner buries a
// failure's own output, so the whole run is kept and named.
func TestGateArchivesEveryRun(t *testing.T) {
	// Arrange: a passing gate.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	entries, err := os.ReadDir(filepath.Join(h.stateDir, "merge-logs"))
	if err != nil {
		t.Fatalf("reading the archive directory: %v", err)
	}
	got := names(entries)
	// A daemon change also runs the handover check, which keeps its own log.
	if len(got) != 3 || !strings.Contains(got[0], "-handover-") || !strings.HasSuffix(got[1], "-tests-1-events.log") || !strings.HasSuffix(got[2], "-tests-1.log") {
		t.Fatalf("the archive holds %v, want the handover check's log, one round-numbered log and its results file", got)
	}
}

// TestFirstLineKeepsAComposedLineToOneLine covers the parked line's shape: it is
// a line, whatever the agent wrote.
func TestFirstLineKeepsAComposedLineToOneLine(t *testing.T) {
	tests := []struct {
		name string
		text string
		want string
	}{
		{name: "several lines", text: "the reason\nand more detail", want: "the reason"},
		{name: "nothing at all", text: "   ", want: "no reason was given"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the agent's text.
			text := tc.text

			// Act.
			got := firstLine(text)

			// Assert.
			if got != tc.want {
				t.Fatalf("firstLine(%q) = %q, want %q", text, got, tc.want)
			}
		})
	}
}

// TestShortRendersACommitTheWayNarrationNamesIt covers the merge tab's lines.
func TestShortRendersACommitTheWayNarrationNamesIt(t *testing.T) {
	// Arrange: a full sha.
	sha := "abcdef0123456789abcdef0123456789abcdef01"

	// Act.
	got := short(sha)

	// Assert.
	if got != "abcdef012345" {
		t.Fatalf("short(%q) = %q, want the narration's own length", sha, got)
	}
}

// TestAPostDeployHookFailureFailsADeployWithNoLocalMerge covers the same for
// a repository whose deploy is hooks alone: nothing landed, so the account
// names the hook alone.
func TestAPostDeployHookFailureFailsADeployWithNoLocalMerge(t *testing.T) {
	// Arrange: a repository with no local merge whose post-deploy hook fails.
	h := newHarness(t)
	h.configurePromptHooks(nil, []string{"after"})
	h.briefs["after"] = nil
	h.turnCloses = []wsm.TurnClose{wsm.CloseFailed}
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateFailed || facts.FailedArea != footer.FailedHook {
		t.Fatalf("the deploy is %q in %q, want %q in %q", facts.State, facts.FailedArea, StateFailed, footer.FailedHook)
	}
	if strings.Contains(facts.Detail, "landed") {
		t.Fatalf("the failure reads %q, want no landing claimed", facts.Detail)
	}
}

// TestAFailedPromptHookIsRecorded covers the failure's canonical record: the
// stage and the hook's place in it, and how its turn closed.
func TestAFailedPromptHookIsRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.configurePromptHooks(nil, []string{"after"})
	h.briefs["after"] = nil
	h.turnCloses = []wsm.TurnClose{wsm.CloseFailed}
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	record, ok := h.recordFor(dlog.LevelInfo, "daemon.merge.hook")
	if !ok || record.Message != "a prompt hook did not complete; the deploy fails" {
		t.Fatalf("daemon.merge.hook record = %+v (found %v), want the failed hook named", record, ok)
	}
	if record.Context["stage"] != TabPostDeploy || record.Context["hook"] != 0 || record.Context["close"] != wsm.CloseFailed.String() {
		t.Fatalf("the record's context is %v, want the stage, the hook's index and its close", record.Context)
	}
}

// TestASucceededPromptHookIsRecorded covers the success's canonical record:
// the stage, the hook's place in it, and how its turn closed.
func TestASucceededPromptHookIsRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.configurePromptHooks(nil, []string{"after"})
	h.briefs["after"] = nil
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.hook", Message: "a prompt hook succeeded"})
	if !ok || record.Context["stage"] != TabPostDeploy || record.Context["hook"] != 0 {
		t.Fatalf("daemon.merge.hook record = %+v (found %v), want the succeeded hook's stage and index", record, ok)
	}
}

// TestAFailedPromptHooksTabSettlesFailed covers the feed's half of the same
// failure: the hook's tab settles failed with its composed summary.
func TestAFailedPromptHooksTabSettlesFailed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.configurePromptHooks(nil, []string{"after"})
	h.briefs["after"] = nil
	h.turnCloses = []wsm.TurnClose{wsm.CloseFailed}
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	want := []string{TabQueue, TabPostDeploy}
	if got := h.feed.tabSequence(); !equal(got, want) {
		t.Fatalf("the tab sequence is %v, want %v", got, want)
	}
	summary := h.feed.lastTabOfKind(TabPostDeploy).GetHookPrompt().GetSettled().GetFailed().GetSummary()
	if summary != "its post-deploy prompt hook did not complete" {
		t.Fatalf("the settled hook tab reads %q, want the composed summary", summary)
	}
}

// ---- The repository's own deploy hooks ----

// submittedWith answers the texts submitted under one merge origin.
func submittedWith(h *harness, origin conversationv1.PromptOrigin) []string {
	h.queue.mu.Lock()
	defer h.queue.mu.Unlock()
	var out []string
	for _, sub := range h.queue.submissions {
		if sub.Origin != origin {
			continue
		}
		for _, block := range sub.Said.GetContent().GetBlocks() {
			if text := block.GetText(); text != nil {
				out = append(out, text.GetText())
			}
		}
	}
	return out
}

// TestTheRepositorysPreDeployHooksRun covers the deploy config's first stage:
// a workspace that supplied no hooks runs its repository's pre-deploy hooks.
func TestTheRepositorysPreDeployHooksRun(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.repoPreHooks("run the repository's checklist")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the deploy failed: %v", err)
	}

	// Assert.
	got := submittedWith(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION)
	if len(got) != 1 || got[0] != BriefHookPrompt+" run the repository's checklist" {
		t.Fatalf("pre-deploy submissions = %v, want the repository's own hook", got)
	}
}

// TestAPreDeployHookTabRunsAddressedAndSettlesSucceeded covers the hook's own
// tab: its turn is addressed to the merge's output, the tab is labeled
// "pre-deploy", and a turn that completes settles it succeeded.
func TestAPreDeployHookTabRunsAddressedAndSettlesSucceeded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.repoPreHooks("run the repository's checklist")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the deploy failed: %v", err)
	}

	// Assert.
	if len(h.feed.installed()) == 0 {
		t.Fatal("the hook's turn was given no output address")
	}
	tab := h.feed.lastTabOfKind(TabPreDeploy)
	if tab == nil {
		t.Fatal("no pre-deploy hook tab was drawn")
	}
	if got := tab.GetLabel().GetText(); got != "pre-deploy" {
		t.Fatalf("the hook tab's label = %q, want pre-deploy", got)
	}
	if tab.GetHookPrompt().GetSettled().GetSucceeded() == nil {
		t.Fatalf("the hook tab = %v, want it settled succeeded", tab.GetHookPrompt())
	}
}

// TestTheRepositorysPostDeployHooksRun covers the same for the last stage.
func TestTheRepositorysPostDeployHooksRun(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.repoPostHooks("announce the landing")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the deploy failed: %v", err)
	}

	// Assert.
	got := submittedWith(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_AFTER_ACTION)
	if len(got) != 1 || got[0] != BriefHookPrompt+" announce the landing" {
		t.Fatalf("post-deploy submissions = %v, want the repository's own hook", got)
	}
}

// TestARequestsHooksReplaceTheRepositorysForTheirStage covers the precedence:
// a stage the workspace supplied replaces the repository's hooks for that
// stage, and a stage it left empty still runs the repository's.
func TestARequestsHooksReplaceTheRepositorysForTheirStage(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.configurePromptHooks([]string{"the workspace's own precondition"}, nil)
	h.repoPreHooks("the repository's precondition")
	h.repoPostHooks("the repository's announcement")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the deploy failed: %v", err)
	}

	// Assert.
	pre := submittedWith(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION)
	post := submittedWith(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_AFTER_ACTION)
	if len(pre) != 1 || pre[0] != BriefHookPrompt+" the workspace's own precondition" {
		t.Fatalf("pre-deploy submissions = %v, want the workspace's hook alone", pre)
	}
	if len(post) != 1 || post[0] != BriefHookPrompt+" the repository's announcement" {
		t.Fatalf("post-deploy submissions = %v, want the repository's hook", post)
	}
}

// TestAConfigWithNoHooksRunsNone covers agent-repl's own config: a local merge
// and no prompt hook in any stage.
func TestAConfigWithNoHooksRunsNone(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the deploy failed: %v", err)
	}

	// Assert.
	pre := submittedWith(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION)
	post := submittedWith(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_AFTER_ACTION)
	if len(pre) != 0 || len(post) != 0 {
		t.Fatalf("hook submissions = (%v, %v), want none", pre, post)
	}
}

// TestAConfigThatBreaksAfterEnqueueFailsTheDeploy covers a config edited into
// an unusable state while its deploy waited: the run reads it again when it
// starts, and refuses to merge on a config it cannot use.
func TestAConfigThatBreaksAfterEnqueueFailsTheDeploy(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	enqueue(t, h)
	h.mu.Lock()
	h.configErr = &lifecycleconfig.InvalidError{Path: "/repo/.agent-repl/lifecycle.yaml", Detail: "pre_deploy is required"}
	h.mu.Unlock()

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateFailed {
		t.Fatalf("the deploy is %q, want %q", facts.State, StateFailed)
	}
	if h.git.seen("merge_no_ff") {
		t.Fatal("the merge ran on an unusable deploy config")
	}
}

// --- a park stays alive until it is resolved (2026-09-28, lease c8a3a664006f46c1)

// --- a broken gate is not a test failure --------------------------------

// TestAFailingSuiteIsStillATestFailure is the other side of the line: a gate
// that RAN and failed goes to the repair round as before.
func TestAFailingSuiteIsStillATestFailure(t *testing.T) {
	// Arrange: a gate that ran and failed, then passes.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gateFails("daemon")
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if n := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR); n != 1 {
		t.Fatalf("%d repair round(s) for a failing suite, want 1", n)
	}
}

// --- the queue owns the target ------------------------------------------

// TestTheMergeIsNeverMadeInTheTarget covers where the merge is made: the
// queue's own tree, so the live checkout never carries a half-made merge.
func TestTheMergeIsNeverMadeInTheTarget(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.git.mu.Lock()
	defer h.git.mu.Unlock()
	if slices.Contains(h.git.mergeDirs, h.targetD) || !equal(h.git.mergeDirs, h.git.queueTrees) {
		t.Fatalf("merges were made in %v, want only the queue's trees %v", h.git.mergeDirs, h.git.queueTrees)
	}
}

// TestAPassingGateFastForwardsTheTargetToTheTestedCommit covers the landing:
// one fast-forward, to exactly the commit the gate passed.
func TestAPassingGateFastForwardsTheTargetToTheTestedCommit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	h.git.mu.Lock()
	defer h.git.mu.Unlock()
	if want := []string{h.targetD + "@abc123def4567"}; !equal(h.git.fastForwards, want) {
		t.Fatalf("fast-forwards = %v, want %v", h.git.fastForwards, want)
	}
}

// TestAFailedMergeLeavesTheTargetUntouched covers each way a merge can stop
// short of landing: none moves the target.
func TestAFailedMergeLeavesTheTargetUntouched(t *testing.T) {
	tests := []struct {
		name  string
		setup func(h *harness)
	}{
		{name: "the fixing attempt commits nothing to a failing gate", setup: func(h *harness) {
			h.landsCleanly("abc123def4567")
			h.gateFails("daemon")
			h.git.fixesCommitNothing = true
		}},
		{name: "the merge conflicts and the agent resolves nothing", setup: func(h *harness) {
			h.git.outcomes = append(h.git.outcomes, mergeConflicted("a.go"))
		}},
		{name: "the gate itself is broken", setup: func(h *harness) {
			h.landsCleanly("abc123def4567")
			h.gateBroken(1)
		}},
		{name: "git refuses the merge", setup: func(h *harness) {
			h.git.mergeErr = errors.New("refusing to merge unrelated histories")
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.emacsRepo()
			h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
			tc.setup(h)
			enqueue(t, h)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()

			// Act.
			if err := h.admit(ctx); err != nil {
				t.Fatalf("admitting: %v", err)
			}

			// Assert.
			h.git.mu.Lock()
			defer h.git.mu.Unlock()
			if len(h.git.fastForwards) != 0 || slices.Contains(h.git.mergeDirs, h.targetD) || len(h.git.commitMessages) != 0 {
				t.Fatalf("the target was touched: fast-forwards %v, merges in %v, commits %v",
					h.git.fastForwards, h.git.mergeDirs, h.git.commitMessages)
			}
		})
	}
}

// TestALandingWhoseRangeWillNotReadStillConcludesAsMerged covers the account
// of a landing that has happened: a fault in reading it is not a failed merge.
func TestALandingWhoseRangeWillNotReadStillConcludesAsMerged(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.landedErr = errors.New("fatal: bad revision")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("the merge is %q, want merged: the target had already moved", facts.State)
	}
}

// --- a branch already on the target (2026-09-28 15:28:24, lease 9cf657a4654d4c93)

// TestABranchAlreadyOnTheTargetConcludesAsMerged covers the no-op merge: it
// landed long ago, and says so honestly rather than failing.
func TestABranchAlreadyOnTheTargetConcludesAsMerged(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.git.contained = true
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateMerged || facts.Detail != "already on master; nothing to merge" {
		t.Fatalf("facts = %q / %q, want merged, already on master", facts.State, facts.Detail)
	}
}

// TestABranchAlreadyOnTheTargetMakesNoMerge covers what the no-op merge does
// NOT do: no merge commit, no landed-range read of a one-parent commit, no
// fast-forward.
func TestABranchAlreadyOnTheTargetMakesNoMerge(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.emacsRepo()
	h.git.contained = true
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if h.git.seen("merge_no_ff") || h.git.seen("landed_range") || h.git.seen("fast_forward") {
		t.Fatalf("git was asked %v, want no merge, range or fast-forward", h.git.calls)
	}
}

// --- a branch whose work is already on the target (2026-11-17 13:44, workspace-cycle-skip-folded)

// TestABranchWhoseWorkIsAlreadyOnTheTargetConcludesAsMerged covers landedOn:
// a branch whose work reached the target under other commits concludes as
// already on it, before any rebase could drop its commits as empty, while a
// branch whose merge would change the tip, or conflicts, still rebases.
func TestABranchWhoseWorkIsAlreadyOnTheTargetConcludesAsMerged(t *testing.T) {
	tests := []struct {
		name          string
		workLanded    bool
		mergeAddsWork bool
		wantState     string
		wantRebased   bool
		wantTreeRead  bool
	}{
		{name: "work already on the tip concludes merged with nothing to land", workLanded: true, wantState: StateMerged, wantTreeRead: true},
		{name: "a merge that changes the tip's tree rebases the branch", mergeAddsWork: true, wantState: StateMerged, wantRebased: true, wantTreeRead: true},
		{name: "a merge that conflicts rebases the branch and reads no tree", wantState: StateMerged, wantRebased: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			landing(h, 1)
			h.git.mu.Lock()
			h.git.workLanded, h.git.mergeAddsWork = tt.workLanded, tt.mergeAddsWork
			h.git.mu.Unlock()

			// Act.
			admitted(t, h)

			// Assert.
			if got := h.footer.last(); got.State != tt.wantState {
				t.Fatalf("facts = %+v, want %q", got, tt.wantState)
			}
			if h.git.seen("start_rebase") != tt.wantRebased {
				t.Fatalf("git was asked %v, want rebased %v", h.git.calls, tt.wantRebased)
			}
			if read := h.git.seen("tree_of"); tt.wantTreeRead && !read {
				t.Fatalf("git was asked %v, want the tip's tree read", h.git.calls)
			}
			_, logged := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.rebase",
				Message: "the target's tip already carries the branch's work under other commits; merging it would change nothing"})
			if logged != tt.workLanded {
				t.Fatalf("records = %+v, want the landed-work record %v", h.logs.Records(), tt.workLanded)
			}
		})
	}
}

// TestAFailedReadOfWhetherTheWorkLandedFailsTheMerge covers landedOn's error:
// the merge stops loudly and nothing is rebased or landed.
func TestAFailedReadOfWhetherTheWorkLandedFailsTheMerge(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.mu.Lock()
	h.git.mergeTreeErr = errors.New("merge-tree refused")
	h.git.mu.Unlock()

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateFailed {
		t.Fatalf("facts = %+v, want the merge failed", got)
	}
	if h.git.seen("start_rebase") || h.git.seen("fast_forward") || h.git.seen("merge_no_ff") {
		t.Fatalf("git was asked %v, want nothing rebased or landed", h.git.calls)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.merge.fault"}); !ok {
		t.Fatalf("records = %+v, want the merge's fault at ERROR", h.logs.Records())
	}
}

// --- a repair never changes the merge machinery mid-merge ----------------

// TestMachineryTheBranchAlreadyChangedIsNotARepairsChange covers the other
// side: a branch whose own work is in the merge package still merges.
func TestMachineryTheBranchAlreadyChangedIsNotARepairsChange(t *testing.T) {
	// Arrange: the branch's own work touches the merge package throughout.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/internal/merge/run.go"}
	h.git.changedIn["master...feature"] = [][]string{{"modules/app/agent-repl/daemon/internal/merge/run.go"}}
	h.gateFails("daemon")
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("the merge is %q, want the author's own machinery change landed", facts.State)
	}
}

// TestTheTestRepairBriefForbidsChangingTheMergeMachinery pins the brief's
// half of the ruling: the test repair agent is told before it is refused.
func TestTheTestRepairBriefForbidsChangingTheMergeMachinery(t *testing.T) {
	// Arrange.
	dir := filepath.Join("..", "..", "..", "prompts")

	// Act.
	brief, err := LoadBrief(dir, BriefTestFailureResolve)

	// Assert.
	if err != nil {
		t.Fatalf("loading the %s brief: %v", BriefTestFailureResolve, err)
	}
	for _, m := range mergeMachinery {
		if !strings.Contains(brief.Body, "`"+m+"`") {
			t.Errorf("the %s brief does not forbid changing the merge machinery %s", BriefTestFailureResolve, m)
		}
	}
}

// TestTheConflictBriefLeavesTheMergeMachineryOpen pins that a conflict
// resolution is never told off the merge machinery: a conflict there is the
// branch's own change meeting master's, and only a resolution there lands it.
func TestTheConflictBriefLeavesTheMergeMachineryOpen(t *testing.T) {
	// Arrange.
	dir := filepath.Join("..", "..", "..", "prompts")

	// Act.
	brief, err := LoadBrief(dir, BriefConflictResolve)

	// Assert.
	if err != nil {
		t.Fatalf("loading the %s brief: %v", BriefConflictResolve, err)
	}
	if strings.Contains(brief.Body, "merge machinery") {
		t.Fatalf("the %s brief forbids the merge machinery to a conflict resolution:\n%s", BriefConflictResolve, brief.Body)
	}
}

// TestAConflictResolutionMayChangeTheMergeMachinery covers the ruling: a
// resolution that edits merge machinery the branch did not change before
// still resolves, and the merge lands.
func TestAConflictResolutionMayChangeTheMergeMachinery(t *testing.T) {
	// Arrange: the branch changes no machinery, and its resolution does.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseConflicts[2] = []string{"modules/app/agent-repl/daemon/internal/merge/run.go"}
	h.git.changedIn["master...feature"] = [][]string{{}, {"modules/app/agent-repl/daemon/internal/merge/run.go"}}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want the resolved merge landed", got)
	}
	if loggedLike(h, logLike{op: "daemon.merge.machinery"}) {
		t.Fatalf("a conflict resolution was refused for the merge machinery: %+v", h.logs.Records())
	}
}

// TestATestRepairKeepsAResolvedConflictsMachineryAsTheBranchs covers the
// rebaseline: machinery a resolved conflict changed is the branch's own by
// the time a test repair is judged, so the repair is not refused for it.
func TestATestRepairKeepsAResolvedConflictsMachineryAsTheBranchs(t *testing.T) {
	// Arrange: a resolution edits the merge package, then a test repair runs.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseConflicts[2] = []string{"modules/app/agent-repl/daemon/internal/merge/run.go"}
	h.git.changed = []string{"modules/app/agent-repl/daemon/internal/merge/run.go"}
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want the merge landed after its test repair", got)
	}
	if loggedLike(h, logLike{op: "daemon.merge.machinery"}) {
		t.Fatalf("a test repair was refused for the resolution's machinery: %+v", h.logs.Records())
	}
}

// --- the shim that resolves a merge is the workspace agent's own ----------

// landing arranges the harness's Emacs-repo merge to land: n commits to
// replay, a clean merge commit, and a passing gate.
func landing(h *harness, n int) {
	h.emacsRepo()
	h.git.between = commits(n)
	h.landsCleanly("merge0000commit")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
}

// admitted enqueues the harness's merge as the user asks and runs it to its
// end.
func admitted(t *testing.T, h *harness) {
	t.Helper()
	enqueue(t, h)
	if err := h.admit(context.Background()); err != nil {
		t.Logf("the merge ended on: %v", err)
	}
}

func TestEveryStepOfALandingCarriesWhenTheMergeWasQueued(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	enqueue(t, h)
	queued := queuedAtMS(t, h, theWorkspace)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Logf("the merge ended on: %v", err)
	}

	// Assert: every fact in line or in flight counts from the queue entry.
	standing := 0
	for _, f := range h.footer.all() {
		if f.State != StateQueued && f.State != StateMerging {
			continue
		}
		standing++
		if got := f.QueuedAt.UnixMilli(); got != queued {
			t.Fatalf("%s facts on step %q are queued at %d, want the entry's %d", f.State, f.Step, got, queued)
		}
	}
	if standing == 0 {
		t.Fatal("the landing published no fact in line or in flight")
	}
	if record, ok := h.recordFor("error", "daemon.merge.publish"); ok {
		t.Fatalf("recorded %v", record)
	}
}

func TestTheEmacsRepoMethodWalksItsStepsInOrder(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)

	// Act.
	admitted(t, h)

	// Assert: the admitted merge holds its workspace (awaiting_free) before
	// its first step (owner ruling, 2026-10-08).
	want := []string{"enqueued", "awaiting_free", "rebasing", "testing", "committing", StateMerged}
	if got := h.footer.steps(); !equal(got, want) {
		t.Fatalf("steps = %v, want %v", got, want)
	}
}

func TestTheEmacsRepoMethodDrawsItsTabsInOrder(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)

	// Act.
	admitted(t, h)

	// Assert.
	// Assert: the bubble's own strip, and the subtabs drawn inside it.
	want := []string{TabQueue, TabRebasing, TabTests, TabCommitting}
	if got := h.feed.topTabSequence(); !equal(got, want) {
		t.Fatalf("top-level tab sequence = %v, want %v", got, want)
	}
	if got := h.feed.labelsOfKind(rowRebaseCommit); len(got) != 2 {
		t.Fatalf("commit subtabs = %v, want one per replayed commit", got)
	}
	if got := h.feed.labelsOfKind(rowTestsRun); !slices.Equal(got, []string{"run 1"}) {
		t.Fatalf("run subtabs = %v, want the one run", got)
	}
}

func TestTheRebaseReportsEachCommitReplayed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 3)

	// Act.
	admitted(t, h)

	// Assert: 0/3 as it starts, then 1/3, 2/3, 3/3.
	var got []int
	for _, f := range h.footer.all() {
		if f.Step == "rebasing" && (len(got) == 0 || got[len(got)-1] != f.Replayed) {
			got = append(got, f.Replayed)
		}
		if f.Step == "rebasing" && f.Total != 3 {
			t.Fatalf("rebasing total = %d, want 3", f.Total)
		}
	}
	if want := []int{0, 1, 2, 3}; !slices.Equal(got, want) {
		t.Fatalf("replayed = %v, want %v", got, want)
	}
}

func TestTheRebasesLineIsTheCommandReplayingTheCurrentCommit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)

	// Act.
	admitted(t, h)

	// Assert.
	var lines []string
	for _, f := range h.footer.all() {
		if running := f.Line.GetRebasing().GetRunning(); running != nil {
			lines = append(lines, running.GetText())
		}
	}
	if len(lines) < 2 || lines[0] != "pick c00000000000 commit 1" || lines[len(lines)-1] != "pick c00000000000 commit 2" {
		t.Fatalf("rebase lines = %v, want the pick of commit 1 then commit 2", lines)
	}
}

func TestTheRebaseReplaysOntoTheTargetsTip(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.refs["HEAD"] = "tip0000000000"

	// Act.
	admitted(t, h)

	// Assert.
	if len(h.git.rebaseCommands) == 0 || h.git.rebaseCommands[0] != "start tip0000000000" {
		t.Fatalf("rebase commands = %v, want a start onto the tip", h.git.rebaseCommands)
	}
}

func TestABranchAlreadyOnTheTipReplaysNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.ancestry["0000000000000000000000000000000000000000>feature"] = true

	// Act.
	admitted(t, h)

	// Assert.
	if h.git.seen("start_rebase") {
		t.Fatal("a branch already on the tip was rebased")
	}
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want merged", got)
	}
}

func TestAWorktreeThatStaysDirtyIsNeverRebased(t *testing.T) {
	// Arrange: no prompt to commit cleans the worktree.
	h := newHarness(t)
	landing(h, 1)
	h.git.clean = false

	// Act.
	admitted(t, h)

	// Assert.
	if h.git.seen("start_rebase") {
		t.Fatal("a dirty worktree was rebased")
	}
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "conflicts" {
		t.Fatalf("facts = %+v, want the merge failed in conflicts once its prompts to commit were spent", got)
	}
}

func TestAWorktreeOffItsCreationBranchMergesTheBranchCheckedOut(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.mu.Lock()
	h.git.branches[h.sourceD] = "renamed"
	h.git.mu.Unlock()

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateMerged {
		t.Fatalf("facts = %+v, want merged", got)
	}
}

func TestARequestRecordedWithNoBranchMergesTheBranchCheckedOutAtAdmission(t *testing.T) {
	// Arrange: a request an earlier build recorded, before branches were.
	h := newHarness(t)
	landing(h, 1)
	if err := h.db.RequestMerge(context.Background(), h.repoKey(), theWorkspace, ownBranch, h.clock()); err != nil {
		t.Fatalf("RequestMerge: %v", err)
	}
	if _, err := h.db.QueueMerge(context.Background(), h.repoKey(), theWorkspace, "lease-queued"); err != nil {
		t.Fatalf("QueueMerge: %v", err)
	}

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Logf("the merge ended on: %v", err)
	}

	// Assert.
	if got := h.footer.last(); got.State != StateMerged {
		t.Fatalf("facts = %+v, want merged", got)
	}
	if _, logged := h.recordFor("info", "daemon.merge.subject"); !logged {
		t.Fatalf("reading the branch at admission was not recorded: %+v", h.logs.Records())
	}
}

func TestAWorktreeSwitchedToAnotherBranchAfterTheRequestFailsTheMerge(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	enqueue(t, h)
	h.git.mu.Lock()
	h.git.branches[h.sourceD] = "something-else"
	h.git.mu.Unlock()

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Logf("the merge ended on: %v", err)
	}

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "other" {
		t.Fatalf("facts = %+v, want merge failed in other", got)
	}
}

func TestARebaseCommandThatFailsFailsTheMergeWithGitsLine(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseErr = &gitclient.Error{Stderr: "error: could not apply c1\nmore\n", ExitCode: 1}

	// Act.
	admitted(t, h)

	// Assert.
	var failure string
	for _, f := range h.footer.all() {
		if failed := f.Line.GetRebasing().GetFailed(); failed != nil {
			failure = failed.GetText()
		}
	}
	if failure != "error: could not apply c1" {
		t.Fatalf("rebase failure line = %q, want git's first line", failure)
	}
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "other" {
		t.Fatalf("facts = %+v, want merge failed in other", got)
	}
}

func TestAConflictIsResolvedByTheRequestersSessionAndTheRebaseContinues(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseConflicts[2] = []string{"a.go", "b.go"}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); got != 1 {
		t.Fatalf("conflict briefs = %d, want 1", got)
	}
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want merged", got)
	}
	// The rebase continued in the ONE rebasing tab, and the resolution is its
	// own subtab of the resolving-conflicts tab, settled with the commit on the
	// tip.
	if rounds := h.feed.roundsOfKind(TabRebasing); !slices.Equal(rounds, []int{1}) {
		t.Fatalf("rebasing rounds = %v, want the one rebasing tab", rounds)
	}
	if got := h.feed.lastTabOfKind(TabRebasing).GetRebasing(); got.GetSettled().GetSucceeded() == nil || got.GetProgress().GetReplayed() != 2 {
		t.Fatalf("rebasing tab = %+v, want it settled with both commits replayed", got)
	}
	resolution := h.feed.lastResolution()
	if resolution.GetSettled().GetSucceeded() == nil {
		t.Fatalf("conflict resolution = %+v, want it settled resolved", resolution)
	}
	if files := resolution.GetFiles(); len(files) != 2 || files[0].GetPath() != "a.go" {
		t.Fatalf("conflict files = %+v, want git's two", files)
	}
	if got := h.feed.lastTabOfKind(TabConflicts).GetResolvingConflicts(); got.GetSettled().GetSucceeded() == nil {
		t.Fatalf("resolving-conflicts tab = %+v, want it settled resolved", got)
	}
	if commits := h.feed.commitSubtabs(); len(commits) != 2 || commits[1].GetRebaseCommit().GetSettled().GetSucceeded() == nil {
		t.Fatalf("commit subtabs = %+v, want the conflicted commit settled on the tip", commits)
	}
}

func TestAConflictRerereResolvedPromptsNothingAndTheRebaseContinues(t *testing.T) {
	// Arrange: the second commit meets a conflict whose resolution was
	// recorded, and rerere staged it.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseResolved[2] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); got != 0 {
		t.Fatalf("conflict briefs = %d, want none for a conflict rerere resolved", got)
	}
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want merged", got)
	}
	if resolution := h.feed.lastTabOfKind(rowConflictResolution); resolution != nil {
		t.Fatalf("conflict resolution = %+v, want none for a conflict rerere resolved", resolution)
	}
	if conflicts := h.feed.lastTabOfKind(TabConflicts); conflicts != nil {
		t.Fatalf("resolving-conflicts tab = %+v, want none for a conflict rerere resolved", conflicts)
	}
	if _, found := h.recordFor("info", "daemon.merge.rerere"); !found {
		t.Fatal("the reused resolution was not recorded")
	}
}

func TestARerereResolutionGitRefusesToCommitFailsTheMerge(t *testing.T) {
	// Arrange: every continue of the second commit leaves it stopped with
	// rerere's resolution staged, as when git refuses the commit.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseStuck[2] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "other" {
		t.Fatalf("facts = %+v, want merge failed in other", got)
	}
}

func TestARerereResolutionGitRefusesToCommitIsContinuedOnce(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseStuck[2] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert: the start replays commit 1, one continue stops on commit 2, and
	// the one continue of that stop is the last command.
	h.git.mu.Lock()
	commands := append([]string(nil), h.git.rebaseCommands...)
	h.git.mu.Unlock()
	if len(commands) != 3 || commands[1] != "continue" || commands[2] != "continue" {
		t.Fatalf("rebase commands = %v, want the start and two continues", commands)
	}
}

func TestARerereResolutionGitRefusesToCommitIsRecordedAsAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseStuck[2] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert.
	if _, found := h.recordFor("error", "daemon.merge.rerere"); !found {
		t.Fatal("the refused continue was not recorded as an error")
	}
}

func TestTheConflictResolutionsLineNamesTheCommitAndTheFileCount(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseConflicts[2] = []string{"a.go", "b.go"}

	// Act.
	admitted(t, h)

	// Assert.
	var line *frontendv1.FooterMergeStepConflict
	for _, f := range h.footer.all() {
		if c := f.Line.GetConflictResolution(); c != nil {
			line = c
		}
	}
	if line.GetCommitSubject() != "commit 2" || line.GetFiles() != 2 {
		t.Fatalf("conflict line = %+v, want commit 2 with 2 files", line)
	}
}

func TestTheConflictBriefNamesTheWorktreeItResolvesIn(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert.
	if len(h.briefValues) == 0 || h.briefValues[0]["worktree_dir"] != h.sourceD {
		t.Fatalf("brief values = %+v, want the worktree %s", h.briefValues, h.sourceD)
	}
}

func TestAConflictResolutionThatGivesUpFailsTheMergeInConflicts(t *testing.T) {
	// Arrange: the files still conflict when the turn ends.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "conflicts" {
		t.Fatalf("facts = %+v, want merge failed in conflicts", got)
	}
	if len(h.git.fastForwards) != 0 {
		t.Fatalf("a failed merge moved the target: %v", h.git.fastForwards)
	}
}

func TestAConflictResolutionThatGivesUpHandsTheWorkspaceBackInPlace(t *testing.T) {
	// Arrange: a sync merge of the workspace's own branch whose conflicts
	// still stand when every resolution attempt ends.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")

	// Act.
	admitted(t, h)

	// Assert: the failure is handed to the workspace itself, in place, and
	// its lease is let go, so its next prompt runs as an ordinary turn.
	sent := h.handBacks.sent()
	if len(sent) != 1 || sent[0].ws != theWorkspace {
		t.Fatalf("handbacks = %+v, want one to the workspace itself", sent)
	}
	if out := sent[0].outcome; out.Kind != EndingFailed {
		t.Fatalf("outcome = %+v, want a failure", out)
	}
	if h.leaseHeld() {
		t.Fatal("the lease is still held after the merge gave up")
	}
}

func TestAConflictWhoseBriefIsMissingFailsTheMergeLoudly(t *testing.T) {
	// Arrange: the rebase stops on a conflict, and the conflict brief is not
	// there to compose.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	delete(h.briefs, BriefConflictResolve)

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "other" {
		t.Fatalf("facts = %+v, want merge failed in other", got)
	}
	if _, ok := h.recordFor(dlog.LevelError, "daemon.merge.fault"); !ok {
		t.Fatal("the missing brief was not recorded at ERROR")
	}
	if n := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); n != 0 {
		t.Fatalf("conflict repairs submitted = %d, want none", n)
	}
	if len(h.git.fastForwards) != 0 {
		t.Fatalf("a failed merge moved the target: %v", h.git.fastForwards)
	}
}

func TestAConflictResolutionThatGivesUpLeavesTheRebaseInProgress(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")

	// Act.
	admitted(t, h)

	// Assert: no command after the conflict, and nothing aborted.
	if !slices.Equal(h.git.rebaseCommands, []string{"start 0000000000000000000000000000000000000000"}) {
		t.Fatalf("rebase commands = %v, want only the start that stopped", h.git.rebaseCommands)
	}
	if h.git.seen("abort_merge") {
		t.Fatal("the rebase was aborted")
	}
}

func TestAConflictResolutionWhoseTurnFailedGivesUp(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.turnCloses = everyAttemptCloses(wsm.CloseFailed)

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "conflicts" {
		t.Fatalf("facts = %+v, want merge failed in conflicts", got)
	}
}

func TestAGivenUpConflictIsAnOutcomeRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")

	// Act.
	admitted(t, h)

	// Assert: a give-up is the merge's ordinary failed outcome, never a fault.
	if _, logged := h.recordFor("info", "daemon.merge.conflicts"); !logged {
		t.Fatalf("the give-up was not recorded at INFO: %+v", h.logs.Records())
	}
	for _, record := range h.logs.Records() {
		if record.Level == "warn" || record.Level == "error" {
			t.Fatalf("a given-up conflict produced a %s record: %+v", record.Level, record)
		}
	}
}

func TestAConflictRepairStandsItsAddressAtItsCommitsSubtab(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert: the merge's own turns are recorded at the conflict resolution's subtab of the commit
	// that conflicted (the first of the first replay), and only there.
	for _, addr := range h.feed.installed() {
		if addr == nil {
			continue
		}
		want := tabRef(theWorkspace, *addr.Feed.Merge, resolutionKey(1, 0))
		if addr.Parent == nil || addr.Parent.Row != want.Row || addr.Parent.Feed.Merge == nil || *addr.Parent.Feed.Merge != *want.Feed.Merge {
			t.Fatalf("address = %+v, want the conflict resolution's subtab %+v", addr, want)
		}
		return
	}
	t.Fatalf("addresses = %+v, want the conflict resolution's subtab addressed", h.feed.installed())
}

func TestFixingAttemptsAreBoundedByTheOneBoundAndThenFailTheMergeInTests(t *testing.T) {
	// Arrange: every gate fails.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	for i := 0; i <= MaxFixAttempts; i++ {
		h.gateFails("daemon")
	}

	// Act.
	admitted(t, h)

	// Assert.
	var attempts []int
	for _, f := range h.footer.all() {
		if f.Step == "fixing" && (len(attempts) == 0 || attempts[len(attempts)-1] != f.Attempt) {
			attempts = append(attempts, f.Attempt)
			if f.MaxAttempts != MaxFixAttempts {
				t.Fatalf("fixing max = %d, want %d", f.MaxAttempts, MaxFixAttempts)
			}
		}
	}
	if want := attemptsUpTo(MaxFixAttempts); !slices.Equal(attempts, want) {
		t.Fatalf("fixing attempts = %v, want %v", attempts, want)
	}
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "tests" {
		t.Fatalf("facts = %+v, want merge failed in tests", got)
	}
}

func TestTheFifthFailingRunFailsTheMergeAfterFourFixingAttempts(t *testing.T) {
	// Arrange: five gates fail in a row, and a sixth would pass if it ran.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	for i := 0; i < 5; i++ {
		h.gateFails("daemon")
	}
	h.gatePasses("daemon")

	// Act.
	admitted(t, h)

	// Assert: the owner-ruled bound (2026-11-09), four fixing attempts and
	// five gate runs, the fifth failing the merge in tests.
	if MaxFixAttempts != 4 {
		t.Fatalf("MaxFixAttempts = %d, want 4", MaxFixAttempts)
	}
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR); got != 4 {
		t.Fatalf("fixing briefs = %d, want 4", got)
	}
	if got := len(h.runner.runs); got != 1 {
		t.Fatalf("unrun gates = %d, want only the sixth left: five gates ran", got)
	}
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "tests" {
		t.Fatalf("facts = %+v, want merge failed in tests", got)
	}
}

func TestAFixingAttemptThatMakesTheGatePassLands(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want merged", got)
	}
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR); got != 1 {
		t.Fatalf("fixing briefs = %d, want 1", got)
	}
}

func TestTheFixingLineNamesTheSuitesBeingFixed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	var suites []string
	for _, f := range h.footer.all() {
		if fixing := f.Line.GetFixing(); fixing != nil {
			suites = fixing.GetSuites()
		}
	}
	if !slices.Equal(suites, []string{"daemon"}) {
		t.Fatalf("fixing line = %v, want [daemon]", suites)
	}
}

func TestTheFixesTabCarriesItsAttemptAndTheBound(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")

	// Act.
	admitted(t, h)

	// Assert.
	attempt := h.feed.lastTabOfKind(rowTestsRunFixing).GetTestsRunFixing().GetAttempt()
	if attempt.GetAttempt() != 1 || attempt.GetMaxAttempts() != MaxFixAttempts {
		t.Fatalf("fixing attempt = %+v, want 1 of %d", attempt, MaxFixAttempts)
	}
}

func TestAFixThatCommitsNothingFailsTheMergeInTestsWithoutRunningTheSuiteAgain(t *testing.T) {
	// Arrange: the fixing turn ends with the branch where it stood.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")
	h.git.fixesCommitNothing = true

	// Act.
	admitted(t, h)

	// Assert: failed in tests, the suite run once, never on the same head
	// again.
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "tests" || !strings.Contains(got.Detail, "committed nothing") {
		t.Fatalf("facts = %+v, want merge failed in tests for a fix that committed nothing", got)
	}
	if len(h.runner.runs) != 1 {
		t.Fatalf("scripted runs left %d, want the second gate never run", len(h.runner.runs))
	}
}

func TestATargetThatMovedBeforeCommittingStartsTheProcessOver(t *testing.T) {
	// Arrange: the tip reads "old" for the first attempt's rebase and its
	// committing check reads "new"; the second attempt stands on "new".
	h := newHarness(t)
	landing(h, 1)
	h.gatePasses("daemon")
	h.git.refSeqs["HEAD"] = []string{"old", "new", "new", "new"}

	// Act.
	admitted(t, h)

	// Assert.
	if !slices.Equal(h.git.rebaseCommands, []string{"start old", "start new"}) {
		t.Fatalf("rebase commands = %v, want the rebase again onto the new tip", h.git.rebaseCommands)
	}
	if len(h.git.queueBases) != 1 || h.git.queueBases[0] != "new" {
		t.Fatalf("merge commits made on %v, want one on the new tip", h.git.queueBases)
	}
}

func TestTheMergeCommitIsMadeOfTheGatedHeadInAScratchTree(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.refs["feature"] = "gated0000head"

	// Act.
	admitted(t, h)

	// Assert.
	if len(h.git.mergeDirs) != 1 || h.git.mergeDirs[0] == h.targetD || h.git.mergeDirs[0] == h.sourceD {
		t.Fatalf("merge commits made in %v, want one scratch tree", h.git.mergeDirs)
	}
	if len(h.git.fastForwards) != 1 || h.git.fastForwards[0] != h.targetD+"@merge0000commit" {
		t.Fatalf("fast-forwards = %v, want the target to the merge commit", h.git.fastForwards)
	}
}

func TestTheCommittingLineIsTheMergeCommitsSubject(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)

	// Act.
	admitted(t, h)

	// Assert.
	var subject string
	for _, f := range h.footer.all() {
		if c := f.Line.GetCommitting(); c != nil {
			subject = c.GetSubject()
		}
	}
	if subject != "merge(master): feature" {
		t.Fatalf("committing line = %q, want the merge commit's subject", subject)
	}
}

// TestIsMachinery covers what a repair may not change: the merge itself, the
// gate's entry point, and the runner the entry point builds.
func TestIsMachinery(t *testing.T) {
	tests := []struct {
		path string
		want bool
	}{
		{"modules/app/agent-repl/daemon/internal/merge/gate.go", true},
		{"modules/app/agent-repl/bin/test-all.sh", true},
		{"modules/app/agent-repl/testrun/internal/sched/plan.go", true},
		{"modules/app/agent-repl/bin/test-e2e.sh", false},
		{"modules/app/agent-repl/daemon/internal/server/server.go", false},
	}
	for _, tt := range tests {
		t.Run(tt.path, func(t *testing.T) {
			// Act / Assert.
			if got := isMachinery(tt.path); got != tt.want {
				t.Fatalf("isMachinery(%q) = %v, want %v", tt.path, got, tt.want)
			}
		})
	}
}

func TestShasOfAnswersTheCommitsShasInOrder(t *testing.T) {
	// Arrange, Act.
	got := shasOf(commits(3))

	// Assert.
	if want := []string{"c000000000001", "c000000000002", "c000000000003"}; !slices.Equal(got, want) {
		t.Fatalf("shasOf = %v, want %v", got, want)
	}
}

func TestDrawFixingStandsTheAttemptLive(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	round := r.openTab(context.Background(), TabFixes)

	// Act.
	r.drawFixing(context.Background(), round, 1, 2, []string{"daemon"})

	// Assert.
	facts := h.footer.last()
	if facts.Attempt != 2 || facts.MaxAttempts != MaxFixAttempts || h.feed.lastTabOfKind(rowTestsRunFixing).GetTestsRunFixing().GetAttempt().GetAttempt() != 2 {
		t.Fatalf("facts = %+v, want attempt 2 of %d drawn", facts, MaxFixAttempts)
	}
}

func TestAConflictTheFirstAttemptLeavesUnresolvedIsTriedAgainAndTheMergeLands(t *testing.T) {
	// Arrange: the first attempt leaves a.go conflicted, the second resolves it.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = [][]string{{"a.go"}}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); got != 2 {
		t.Fatalf("conflict briefs = %d, want 2: one attempt, then one more on the same commit", got)
	}
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want merged", got)
	}
}

func TestAConflictFailsTheMergeOnlyAfterItsAttemptsOnOneCommitRunOut(t *testing.T) {
	// Arrange: every attempt leaves a.go conflicted.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); got != MaxConflictAttempts {
		t.Fatalf("conflict briefs = %d, want %d before the merge fails", got, MaxConflictAttempts)
	}
	if got := h.footer.last(); got.State != StateFailed || got.FailedArea != "conflicts" {
		t.Fatalf("facts = %+v, want merge failed in conflicts", got)
	}
}

func TestAConflictsAttemptsStartAfreshOnTheNextCommit(t *testing.T) {
	// Arrange: two commits conflict; each needs two attempts. Four in all is
	// over the bound, but never more than two in a row on one commit.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.rebaseConflicts[2] = []string{"b.go"}
	h.git.conflicted = [][]string{{"a.go"}, nil, {"b.go"}, nil}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.queue.countOrigin(conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); got != 4 {
		t.Fatalf("conflict briefs = %d, want 4: two per commit", got)
	}
	if got := h.footer.last().State; got != StateMerged {
		t.Fatalf("state = %q, want merged: the count resets when the rebase advances", got)
	}
}

func TestAPassingGateStartsTheFixingCountOver(t *testing.T) {
	// Arrange: the first attempt passes after MaxFixAttempts-1 fixes, the
	// target moves before it commits, and the second attempt needs two more:
	// over the bound in all, never over it in a row.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	for i := 0; i < MaxFixAttempts-1; i++ {
		h.gateFails("daemon")
	}
	h.gatePasses("daemon")
	h.gateFails("daemon")
	h.gateFails("daemon")
	h.gatePasses("daemon")
	h.git.refSeqs["HEAD"] = []string{"old", "new", "new", "new"}

	// Act.
	admitted(t, h)

	// Assert.
	if got := h.footer.last(); got.State != StateMerged {
		t.Fatalf("facts = %+v, want merged: a pass starts the count over", got)
	}
}

func TestAResolvedConflictStartsTheCountOver(t *testing.T) {
	// Arrange: a run one attempt short of the bound on a commit, whose
	// resolution resolved it.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	r.subject = subject{dir: h.sourceD, branch: "feature", targetDir: h.targetD}
	commit := commits(1)[0]
	r.conflictCommit, r.conflictAttempts = commit.SHA, MaxConflictAttempts-1
	p := &replay{commits: commits(1)}
	round := r.openTab(context.Background(), TabConflicts)
	// The commit's subtab stands as the conflict left it: replayed up to it,
	// its resolution handed to the session.
	r.rebasing.beginReplay(p.commits, 1)
	r.rebasing.reachCommit(0, 1)
	r.rebasing.Commits[0].Conflict = &conflictView{Span: span{StartedMS: 1}, Files: []string{"a.go"}}

	// Act.
	if _, err := r.conflictSettled(context.Background(), p, round, wsm.CloseCompleted, commit, "master", false); err != nil {
		t.Fatalf("conflictSettled: %v", err)
	}

	// Assert.
	if r.conflictAttempts != 0 || r.conflictCommit != "" {
		t.Fatalf("count = %d on %q, want it started over", r.conflictAttempts, r.conflictCommit)
	}
}

func TestCutByRestartReadsOnlyARestartsCloses(t *testing.T) {
	tests := []struct {
		name    string
		close   wsm.TurnClose
		resumed bool
		want    bool
	}{
		{name: "an orphaned turn", close: wsm.CloseOrphaned, want: true},
		{name: "an agent that died while the merge was suspended", close: wsm.CloseAgentDied, resumed: true, want: true},
		{name: "an agent that died under a live merge", close: wsm.CloseAgentDied, want: false},
		{name: "a failed turn read back on a resume", close: wsm.CloseFailed, resumed: true, want: false},
		{name: "a completed turn", close: wsm.CloseCompleted, resumed: true, want: false},
		{name: "a user's interrupt", close: wsm.CloseKilled, resumed: true, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := cutByRestart(tt.close, tt.resumed)

			// Assert.
			if got != tt.want {
				t.Fatalf("cutByRestart(%v, %v) = %v, want %v", tt.close, tt.resumed, got, tt.want)
			}
		})
	}
}

func TestAStartOverThatRebasesToTheTreeThatPassedRunsNoGateAgain(t *testing.T) {
	// Arrange: the target moves before committing; the rebase onto it gives
	// the very tree the gate passed.
	h := newHarness(t)
	landing(h, 1)
	h.gatePasses("daemon")
	h.git.refSeqs["HEAD"] = []string{"old", "new", "new", "new"}
	h.git.treeSeq = []string{"same-tree", "same-tree"}

	// Act.
	admitted(t, h)

	// Assert.
	if len(h.runner.argv) != 1 {
		t.Fatalf("the gate ran %d times, want once: the pass stands for the same tree", len(h.runner.argv))
	}
	if len(h.git.queueBases) != 1 || h.git.queueBases[0] != "new" {
		t.Fatalf("merge commits made on %v, want one on the new tip", h.git.queueBases)
	}
}

func TestAStartOverThatRebasesToANewTreeRunsTheGateAgain(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.gatePasses("daemon")
	h.gatePasses("daemon")
	h.git.refSeqs["HEAD"] = []string{"old", "new", "new", "new"}
	h.git.treeSeq = []string{"passed-tree", "new-tree"}

	// Act.
	admitted(t, h)

	// Assert.
	if len(h.runner.argv) != 2 {
		t.Fatalf("the gate ran %d times, want twice: a new tree is tested again", len(h.runner.argv))
	}
}

// commitSubtabs reports the last push of each commit subtab, in the order the
// subtabs were first published.
func (f *fakeFeed) commitSubtabs() []*frontendv1.FeedMergeTab {
	f.mu.Lock()
	defer f.mu.Unlock()
	var order []string
	last := map[string]*frontendv1.FeedMergeTab{}
	for _, row := range f.rows {
		tab := row.Row.GetMergeTab()
		if tab.GetRebaseCommit() == nil {
			continue
		}
		id := row.Row.GetId().GetValue()
		if _, seen := last[id]; !seen {
			order = append(order, id)
		}
		last[id] = tab
	}
	out := make([]*frontendv1.FeedMergeTab, 0, len(order))
	for _, id := range order {
		out = append(out, last[id])
	}
	return out
}

func TestEveryReplayedCommitIsASubtabSettledOnTheTip(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 3)

	// Act.
	admitted(t, h)

	// Assert: three subtabs, each settled succeeded with its replay line, and
	// the rebasing tab settled at 3/3.
	subtabs := h.feed.commitSubtabs()
	if len(subtabs) != 3 {
		t.Fatalf("commit subtabs = %d, want 3", len(subtabs))
	}
	for i, tab := range subtabs {
		commit := tab.GetRebaseCommit()
		if commit.GetSettled().GetSucceeded() == nil {
			t.Fatalf("commit %d = %+v, want it settled on the tip", i, commit)
		}
		if lines := commit.GetLines(); len(lines) != 1 || lines[0].GetText() != fmt.Sprintf("replayed %d/3", i+1) {
			t.Fatalf("commit %d lines = %+v, want its replay line", i, lines)
		}
		if tab.GetLabel().GetRound() != 1 {
			t.Fatalf("commit %d label = %+v, want round 1 (the first replay)", i, tab.GetLabel())
		}
	}
	rebasing := h.feed.lastTabOfKind(TabRebasing).GetRebasing()
	if rebasing.GetSettled().GetSucceeded() == nil || rebasing.GetProgress().GetReplayed() != 3 || rebasing.GetProgress().GetTotal() != 3 {
		t.Fatalf("rebasing tab = %+v, want it settled at 3/3", rebasing)
	}
}

func TestTheReplayHeaderNamesItsPartsAndTheTargetsWorkspace(t *testing.T) {
	tests := []struct {
		name       string
		registered bool
	}{
		{name: "a target checkout that is a workspace is named by it", registered: true},
		{name: "a target checkout that is no workspace names none", registered: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			landing(h, 2)
			if tt.registered {
				h.db.mu.Lock()
				h.db.workspaces["ws-target"] = wsm.Workspace{ID: "ws-target", Dir: h.targetD}
				h.db.mu.Unlock()
			}

			// Act.
			admitted(t, h)

			// Assert.
			lines := h.feed.lastTabOfKind(TabRebasing).GetRebasing().GetLines()
			if len(lines) != 1 || lines[0].GetReplaying() == nil {
				t.Fatalf("rebasing lines = %v, want the one replay header", lines)
			}
			replaying := lines[0].GetReplaying()
			if replaying.GetCommits() != 2 || replaying.GetBranch() != "feature" || replaying.GetTarget().GetRepositoryDir() != h.targetD {
				t.Fatalf("replay header = %v, want 2 commits of feature onto %s", replaying, h.targetD)
			}
			if replaying.GetTip() == "" || replaying.GetTipShortSha() != short(replaying.GetTip()) {
				t.Fatalf("replay header tip = %q (%q), want the tip and its short hash", replaying.GetTip(), replaying.GetTipShortSha())
			}
			workspace := replaying.GetTarget().GetWorkspace()
			if tt.registered && (workspace.GetId() != "ws-target" || workspace.GetDir() != h.targetD) {
				t.Fatalf("target workspace = %v, want ws-target at %s", workspace, h.targetD)
			}
			if !tt.registered && workspace != nil {
				t.Fatalf("target workspace = %v, want none", workspace)
			}
		})
	}
}

func TestAReplayWhoseTargetWorkspaceCannotBeReadFailsBeforeGitStarts(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.db.mu.Lock()
	h.db.byDirErr = errors.New("the state client is gone")
	h.db.mu.Unlock()

	// Act.
	admitted(t, h)

	// Assert: the merge failed on the read, the rebase never started, and the
	// failure is recorded with its cause.
	h.git.mu.Lock()
	commands := slices.Clone(h.git.rebaseCommands)
	h.git.mu.Unlock()
	if len(commands) != 0 {
		t.Fatalf("rebase commands = %v, want none after the failed read", commands)
	}
	if lines := h.feed.lastTabOfKind(TabRebasing).GetRebasing().GetLines(); slices.ContainsFunc(lines, func(l *frontendv1.FeedMergeRebaseLine) bool { return l.GetReplaying() != nil }) {
		t.Fatalf("rebasing lines = %v, want no replay header for a replay that never began", lines)
	}
	logged := false
	for _, rec := range h.logs.Records() {
		for _, v := range rec.Context {
			if text, ok := v.(string); ok && strings.Contains(text, "reading the workspace registered on the target's checkout") && strings.Contains(text, "the state client is gone") {
				logged = true
			}
		}
	}
	if !logged {
		t.Fatalf("no record carries the failed read with its cause: %+v", h.logs.Records())
	}
}

func TestEveryCommitSubtabIsParentedToTheRebasingTab(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)

	// Act.
	admitted(t, h)

	// Assert.
	h.feed.mu.Lock()
	defer h.feed.mu.Unlock()
	lease := ids.LeaseID(h.db.ledger[theWorkspace][0].Lease)
	want := feedid.Encode(tabRef(theWorkspace, lease, rebasingKey())).GetValue()
	checked := 0
	for _, row := range h.feed.rows {
		if row.Row.GetMergeTab().GetRebaseCommit() == nil {
			continue
		}
		if got := row.Row.GetParent().GetRow().GetValue(); got != want {
			t.Fatalf("commit subtab parent = %q, want the rebasing tab %q", got, want)
		}
		checked++
	}
	if checked == 0 {
		t.Fatal("no commit subtab was published")
	}
}

func TestAFailedRebaseCommandSettlesItsCommitAndTheRebasingTabFailed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseErr = &gitclient.Error{Stderr: "error: could not apply c1\nmore\n", ExitCode: 1}

	// Act.
	admitted(t, h)

	// Assert.
	commit := h.feed.commitSubtabs()[0].GetRebaseCommit()
	if commit.GetSettled().GetFailed() == nil || commit.GetLines()[len(commit.GetLines())-1].GetText() != "failed: error: could not apply c1" {
		t.Fatalf("commit = %+v, want it settled failed with git's line", commit)
	}
	if got := h.feed.lastTabOfKind(TabRebasing).GetRebasing().GetSettled().GetFailed().GetSummary(); got != "the rebase failed" {
		t.Fatalf("rebasing tab failure = %q, want the rebase failed", got)
	}
}

func TestARerereResolvedConflictIsALineOnItsCommit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 2)
	h.git.rebaseResolved[2] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert.
	lines := h.feed.commitSubtabs()[1].GetRebaseCommit().GetLines()
	if len(lines) == 0 || lines[0].GetText() != "conflicted in 1 file(s), resolved as before" {
		t.Fatalf("second commit lines = %+v, want the reused resolution first", lines)
	}
}

func TestAGivenUpConflictSettlesItsResolutionItsCommitAndTheirTabsFailed(t *testing.T) {
	// Arrange: the files still conflict when the turn ends.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")

	// Act.
	admitted(t, h)

	// Assert.
	if resolution := h.feed.lastResolution(); resolution.GetSettled().GetFailed() == nil {
		t.Fatalf("conflict resolution = %+v, want it settled failed", resolution)
	}
	if conflicts := h.feed.lastTabOfKind(TabConflicts).GetResolvingConflicts(); conflicts.GetSettled().GetFailed() == nil {
		t.Fatalf("resolving-conflicts tab = %+v, want it settled failed", conflicts)
	}
	if commit := h.feed.lastTabOfKind(rowRebaseCommit).GetRebaseCommit(); commit.GetSettled().GetFailed() == nil {
		t.Fatalf("commit = %+v, want it settled failed", commit)
	}
	if h.feed.lastTabOfKind(TabRebasing).GetRebasing().GetSettled().GetFailed() == nil {
		t.Fatal("the rebasing tab was not settled failed")
	}
}

func TestAPassingRunHasNoFixingTab(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)

	// Act.
	admitted(t, h)

	// Assert.
	if fixing := h.feed.labelsOfKind(rowTestsRunFixing); len(fixing) != 0 {
		t.Fatalf("fixing attempts = %v, want none after a passing run", fixing)
	}
	if tab := h.feed.lastTabOfKind(TabFixes); tab != nil {
		t.Fatalf("fixing-tests tab = %+v, want none after a passing run", tab)
	}
	if h.feed.lastTabOfKind(TabTests).GetTests().GetSettled().GetSucceeded() == nil {
		t.Fatal("the tests tab was not settled succeeded")
	}
}

func TestAFixingAttemptIsASubtabOfTheFixingTestsTab(t *testing.T) {
	// Arrange: a gate that fails once and then passes.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")

	// Act.
	admitted(t, h)

	// Assert: the attempt is parented to the fixing-tests tab, which was
	// published before it and settled with its fix committed.
	lease := ids.LeaseID(h.db.ledger[theWorkspace][0].Lease)
	assertParentedAfter(t, h, tabRef(theWorkspace, lease, fixingTestsKey()), func(tab *frontendv1.FeedMergeTab) bool {
		return tab.GetTestsRunFixing() != nil
	})
	if got := h.feed.lastTabOfKind(TabFixes).GetFixingTests(); got.GetSettled().GetSucceeded() == nil {
		t.Fatalf("fixing-tests tab = %+v, want it settled with the fix committed", got)
	}
}

func TestAConflictResolutionIsASubtabOfTheResolvingConflictsTab(t *testing.T) {
	// Arrange: the first commit conflicts and the session resolves it.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}

	// Act.
	admitted(t, h)

	// Assert
	lease := ids.LeaseID(h.db.ledger[theWorkspace][0].Lease)
	assertParentedAfter(t, h, tabRef(theWorkspace, lease, conflictsKey()), func(tab *frontendv1.FeedMergeTab) bool {
		return tab.GetConflictResolution() != nil
	})
}

// assertParentedAfter fails unless every pushed tab row IS matches is
// parented to the row PARENT, and PARENT was first published before the
// first of them: a parent row is drawn before the rows drawn in it.
func assertParentedAfter(t *testing.T, h *harness, parent feedid.Ref, is func(*frontendv1.FeedMergeTab) bool) {
	t.Helper()
	h.feed.mu.Lock()
	defer h.feed.mu.Unlock()
	want := feedid.Encode(parent).GetValue()
	parentSeen, found := false, false
	for _, row := range h.feed.rows {
		if row.Row.GetId().GetValue() == want {
			parentSeen = true
		}
		tab := row.Row.GetMergeTab()
		if tab == nil || !is(tab) {
			continue
		}
		found = true
		if !parentSeen {
			t.Fatalf("subtab %q was published before its parent %q", row.Row.GetId().GetValue(), want)
		}
		if got := row.Row.GetParent().GetRow().GetValue(); got != want {
			t.Fatalf("subtab parent = %q, want %q", got, want)
		}
	}
	if !found {
		t.Fatal("no such subtab was published")
	}
}

func TestTheLastFailedFixSettlesTheTestsTabFailed(t *testing.T) {
	// Arrange: every run fails.
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	for i := 0; i <= MaxFixAttempts; i++ {
		h.gateFails("daemon")
	}

	// Act.
	admitted(t, h)

	// Assert.
	failed := h.feed.lastTabOfKind(TabTests).GetTests().GetSettled().GetFailed()
	if failed == nil || !strings.Contains(failed.GetSummary(), "fixing attempts") {
		t.Fatalf("tests tab failure = %+v, want the attempts exhausted", failed)
	}
}

func TestStoppedByQueue(t *testing.T) {
	tests := []struct {
		name    string
		close   wsm.TurnClose
		resumed bool
		turn    string
		stopped string
		want    bool
	}{
		{name: "the turn the hard stop recorded, killed", close: wsm.CloseKilled, resumed: true, turn: "t1", stopped: "t1", want: true},
		{name: "a user's kill with no hard stop recorded", close: wsm.CloseKilled, resumed: true, turn: "t1", want: false},
		{name: "a kill of a later turn than the one stopped", close: wsm.CloseKilled, resumed: true, turn: "t2", stopped: "t1", want: false},
		{name: "a stopped turn that completed after all", close: wsm.CloseCompleted, resumed: true, turn: "t1", stopped: "t1", want: false},
		{name: "a kill read under a live merge", close: wsm.CloseKilled, resumed: false, turn: "t1", stopped: "t1", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := liveRun(t, h, theWorkspace)
			doc := progressDoc{Turn: tt.turn, StoppedTurn: tt.stopped}
			if doc.StoppedTurn != "" && doc.StoppedTurn == doc.Turn {
				r.stoppedTurn = doc.StoppedTurn
			}

			// Act.
			got := r.stoppedByQueue(tt.close, tt.resumed)

			// Assert.
			if got != tt.want {
				t.Fatalf("stoppedByQueue = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestCutShort(t *testing.T) {
	tests := []struct {
		name    string
		close   wsm.TurnClose
		stopped string
		want    string
	}{
		{name: "a turn a restart orphaned", close: wsm.CloseOrphaned, want: "a restart"},
		{name: "a turn the hard stop killed", close: wsm.CloseKilled, stopped: "t1", want: "the queue's hard stop"},
		{name: "a turn that completed", close: wsm.CloseCompleted, want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := liveRun(t, h, theWorkspace)
			r.stoppedTurn = tt.stopped

			// Act.
			got := r.cutShort(tt.close, true)

			// Assert.
			if got != tt.want {
				t.Fatalf("cutShort = %q, want %q", got, tt.want)
			}
		})
	}
}

// fixTurnsLeave scripts what each of the merge's repair turns leaves in the
// worktree: the nth MERGE_TEST_REPAIR submission leaves it clean when
// states[n-1] is true and dirty when it is false, standing for an agent that
// committed its work or did not. A submission past states leaves it as it is.
func fixTurnsLeave(h *harness, states ...bool) {
	n := 0
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin != fixOrigin {
			return
		}
		n++
		if n > len(states) {
			return
		}
		h.git.mu.Lock()
		h.git.clean = states[n-1]
		h.git.mu.Unlock()
	}
}

// repairSubmissions answers how many repair turns the merge submitted.
func repairSubmissions(h *harness) int {
	h.queue.mu.Lock()
	defer h.queue.mu.Unlock()
	count := 0
	for _, sub := range h.queue.submissions {
		if sub.Origin == fixOrigin {
			count++
		}
	}
	return count
}

// commitBriefs answers the values of every commit brief the merge composed.
func commitBriefs(h *harness) []map[string]string {
	h.mu.Lock()
	defer h.mu.Unlock()
	var out []map[string]string
	for _, values := range h.briefValues {
		if _, ok := values["max_prompts"]; ok {
			out = append(out, values)
		}
	}
	return out
}

// fixingMerge arranges a merge whose gate fails once and then passes, so it
// takes exactly one fixing attempt.
func fixingMerge(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	landing(h, 1)
	h.runner.runs = nil
	h.gateFails("daemon")
	h.gatePasses("daemon")
	return h
}

func TestAFixingTurnThatCommitsItsFixIsNotPromptedToCommit(t *testing.T) {
	// Arrange: the fixing turn leaves the worktree clean.
	h := fixingMerge(t)
	fixTurnsLeave(h, true)

	// Act.
	admitted(t, h)

	// Assert.
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("facts = %+v, want the merge landed", facts)
	}
	if got := repairSubmissions(h); got != 1 {
		t.Fatalf("repair turns submitted = %d, want the one fixing turn", got)
	}
	if got := commitBriefs(h); len(got) != 0 {
		t.Fatalf("commit briefs composed = %v, want none for a committed fix", got)
	}
}

func TestAFixingTurnThatLeavesItsFixUncommittedIsPromptedToCommitAndTheMergeLands(t *testing.T) {
	// Arrange: the fixing turn leaves the worktree dirty, and the commit turn
	// it is prompted for leaves it clean.
	h := fixingMerge(t)
	fixTurnsLeave(h, false, true)

	// Act.
	admitted(t, h)

	// Assert.
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("facts = %+v, want the merge landed in its place, not aborted", facts)
	}
	if got := repairSubmissions(h); got != 2 {
		t.Fatalf("repair turns submitted = %d, want the fixing turn and one commit turn", got)
	}
	briefs := commitBriefs(h)
	if len(briefs) != 1 || briefs[0]["prompt"] != "1" || briefs[0]["max_prompts"] != fmt.Sprint(MaxCommitPrompts) || briefs[0]["worktree_dir"] != h.sourceD {
		t.Fatalf("commit briefs = %v, want prompt 1 of %d naming the worktree %s", briefs, MaxCommitPrompts, h.sourceD)
	}
}

func TestAnUncommittedFixIsLoggedWhenPromptedAndWhenCommitted(t *testing.T) {
	// Arrange.
	h := fixingMerge(t)
	fixTurnsLeave(h, false, true)

	// Act.
	admitted(t, h)

	// Assert.
	records := h.logs.Records()
	prompted, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.fixes",
		Message: "the fixing turn ended with uncommitted changes; the workspace is prompted to commit them and the merge keeps its place"})
	if !ok {
		t.Fatalf("no record of the commit prompt: %+v", records)
	}
	if prompted.Context["worktree"] != h.sourceD || prompted.Context["prompt"] != 1 || prompted.Context["of"] != MaxCommitPrompts {
		t.Fatalf("the commit prompt's record carries %+v, want its worktree and prompt 1 of %d", prompted.Context, MaxCommitPrompts)
	}
	if _, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.fixes",
		Message: "the fixing attempt's changes are committed; the merge goes on"}); !ok {
		t.Fatalf("no record of the committed fix: %+v", records)
	}
	if _, ok := dlog.FindRecord(records, dlog.RecordQuery{Operation: "daemon.merge.abort"}); ok {
		t.Fatalf("the merge aborted: %+v", records)
	}
}

func TestAFixStillUncommittedAfterTheLastPromptFailsTheMergeInTests(t *testing.T) {
	// Arrange: neither the fixing turn nor any commit turn cleans the tree.
	h := fixingMerge(t)
	fixTurnsLeave(h, false)

	// Act.
	admitted(t, h)

	// Assert.
	got := h.footer.last()
	if got.State != StateFailed || got.FailedArea != "tests" {
		t.Fatalf("facts = %+v, want the merge failed in tests", got)
	}
	if n := repairSubmissions(h); n != 1+MaxCommitPrompts {
		t.Fatalf("repair turns submitted = %d, want the fixing turn and %d commit turns", n, MaxCommitPrompts)
	}
	want := fmt.Sprintf("the fixing attempt left uncommitted changes in %s after %d prompts to commit them", h.sourceD, MaxCommitPrompts)
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.fixes",
		Message: "the fixing attempt gave up; the merge fails"})
	if !ok || record.Context["why"] != want {
		t.Fatalf("give-up record = %+v (found %v), want why %q", record.Context, ok, want)
	}
}

func TestAFixingAttemptWhoseWorktreeCannotBeReadSurfacesTheError(t *testing.T) {
	// Arrange: the fixing turn ends and the clean check fails.
	h := fixingMerge(t)
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin != fixOrigin {
			return
		}
		h.git.mu.Lock()
		h.git.cleanErr = errors.New("git status: index locked")
		h.git.mu.Unlock()
	}

	// Act.
	admitted(t, h)

	// Assert.
	want := "reading whether " + h.sourceD + " is clean after the fixing turn"
	fault, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.merge.fault"})
	if !ok || !strings.Contains(fmt.Sprint(fault.Context["summary"]), want) {
		t.Fatalf("fault record = %+v (found %v), want its summary to name %q", fault.Context, ok, want)
	}
	if got := h.footer.last(); got.State != StateFailed {
		t.Fatalf("facts = %+v, want the merge failed", got)
	}
	if n := repairSubmissions(h); n != 1 {
		t.Fatalf("repair turns submitted = %d, want only the fixing turn", n)
	}
}

func TestAResumedFixingTurnThatLeftItsFixUncommittedIsPromptedToCommitAndTheMergeLands(t *testing.T) {
	// Arrange: a restart cut the merge in its fixing step, and the fixing turn
	// it resumes leaves the worktree dirty (2026-10-31, the merge of
	// workspace-handover-viewability).
	h := newHarness(t)
	interruptedAt(t, h, atFix(t))
	landsAfterResume(h)
	fixTurnsLeave(h, false, true)

	// Act.
	resume(t, h)

	// Assert.
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("facts = %+v, want the resumed merge landed, not aborted", facts)
	}
	if got := commitBriefs(h); len(got) != 1 {
		t.Fatalf("commit briefs = %v, want one prompt to commit", got)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Operation: "daemon.merge.abort"}); ok {
		t.Fatalf("the resumed merge aborted: %+v", h.logs.Records())
	}
}

// submittedText is the text a submission says.
func submittedText(sub promptqueue.Submission) string {
	return sub.Said.GetContent().GetBlocks()[0].GetText().GetText()
}

// rebaseCommitTurnsLeave scripts what each of the merge's rebase commit
// turns (BriefRebaseCommit, a MERGE_CONFLICT_REPAIR submission) leaves in the
// worktree: clean when states[n-1] is true, dirty when it is false.
func rebaseCommitTurnsLeave(h *harness, states ...bool) {
	n := 0
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR || !strings.HasPrefix(submittedText(sub), BriefRebaseCommit) {
			return
		}
		n++
		if n > len(states) {
			return
		}
		h.git.mu.Lock()
		h.git.clean = states[n-1]
		h.git.mu.Unlock()
	}
}

func TestARebaseThatMeetsUncommittedChangesPromptsACommitAndLands(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
	}{
		{name: "found by the clean check", arrange: func(h *harness) {
			h.git.clean = false
			rebaseCommitTurnsLeave(h, true)
		}},
		{name: "refused by git at the start", arrange: func(h *harness) {
			// A writer dirtied the tree after the clean check read it clean.
			h.git.cleanSeq = []bool{true, false}
			h.git.startsRefusedDirty = 1
			rebaseCommitTurnsLeave(h, true)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			landing(h, 1)
			tt.arrange(h)

			// Act.
			admitted(t, h)

			// Assert.
			if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
				t.Fatalf("facts = %+v, want the merge landed in its place, not failed", facts)
			}
			briefs := commitBriefs(h)
			if len(briefs) != 1 || briefs[0]["prompt"] != "1" || briefs[0]["worktree_dir"] != h.sourceD {
				t.Fatalf("commit briefs = %v, want prompt 1 naming the worktree %s", briefs, h.sourceD)
			}
			if !loggedLike(h, logLike{level: "info", op: "daemon.merge.rebase", text: "the rebase met uncommitted changes in the worktree"}) {
				t.Fatal("the dirty worktree the rebase met was not recorded")
			}
			if loggedLike(h, logLike{level: "error", op: "daemon.merge.fault"}) {
				t.Fatal("the merge faulted on the dirty worktree")
			}
		})
	}
}

func TestARebaseRefusedOverChangesStartsAgainOnceThemCommitted(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	landing(h, 1)
	h.git.cleanSeq = []bool{true, false}
	h.git.startsRefusedDirty = 1
	rebaseCommitTurnsLeave(h, true)

	// Act.
	admitted(t, h)

	// Assert.
	h.git.mu.Lock()
	commands := append([]string(nil), h.git.rebaseCommands...)
	h.git.mu.Unlock()
	starts := 0
	for _, c := range commands {
		if strings.HasPrefix(c, "start ") {
			starts++
		}
	}
	if starts != 2 {
		t.Fatalf("rebase commands = %v, want the refused start and one start after the commit", commands)
	}
}

func TestAWorktreeStillDirtyAfterTheLastRebaseCommitPromptFailsTheMergeInConflicts(t *testing.T) {
	// Arrange: no commit turn cleans the tree.
	h := newHarness(t)
	landing(h, 1)
	h.git.clean = false

	// Act.
	admitted(t, h)

	// Assert.
	got := h.footer.last()
	if got.State != StateFailed || got.FailedArea != "conflicts" {
		t.Fatalf("facts = %+v, want the merge failed in conflicts", got)
	}
	if n := len(commitBriefs(h)); n != MaxCommitPrompts {
		t.Fatalf("commit briefs = %d, want %d", n, MaxCommitPrompts)
	}
	want := fmt.Sprintf("the worktree %s still has uncommitted changes after %d prompts to commit them", h.sourceD, MaxCommitPrompts)
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.rebase",
		Message: "the worktree stayed dirty after the last prompt to commit; the merge fails"})
	if !ok || !strings.HasPrefix(fmt.Sprint(record.Context["why"]), want) {
		t.Fatalf("give-up record = %+v (found %v), want why %q", record.Context, ok, want)
	}
}

func TestARebaseCommitPromptWhoseWorktreeCannotBeReadSurfacesTheError(t *testing.T) {
	// Arrange: the clean check fails once the commit turn ends.
	h := newHarness(t)
	landing(h, 1)
	h.git.clean = false
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if !strings.HasPrefix(submittedText(sub), BriefRebaseCommit) {
			return
		}
		h.git.mu.Lock()
		h.git.cleanErr = errors.New("git status: index locked")
		h.git.cleanByDir = nil
		h.git.mu.Unlock()
	}

	// Act.
	admitted(t, h)

	// Assert.
	fault, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.merge.fault"})
	if !ok || !strings.Contains(fmt.Sprint(fault.Context["summary"]), "before its rebase starts again") {
		t.Fatalf("fault record = %+v (found %v), want the failed clean read named", fault.Context, ok)
	}
	if got := h.footer.last(); got.State != StateFailed {
		t.Fatalf("facts = %+v, want the merge failed", got)
	}
}

func TestEveryCommitPromptIsRecordedInTheOneShape(t *testing.T) {
	// Arrange: the fixing turn's commit prompt and the rebase's commit
	// prompt, in two merges.
	fix := fixingMerge(t)
	fixTurnsLeave(fix, false, true)
	rebase := newHarness(t)
	landing(rebase, 1)
	rebase.git.clean = false
	rebaseCommitTurnsLeave(rebase, true)

	// Act.
	admitted(t, fix)
	admitted(t, rebase)

	// Assert: both records come from promptUntilCommitted, so they carry
	// the same fields beyond the step's own.
	keys := func(h *harness, op, message string) []string {
		r, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: op, Message: message})
		if !ok {
			t.Fatalf("no %s record %q", op, message)
		}
		var out []string
		for k := range r.Context {
			if k != "attempt" && k != "workspace_dir_hash" {
				out = append(out, k)
			}
		}
		sort.Strings(out)
		return out
	}
	gotFix := keys(fix, "daemon.merge.fixes", "the fixing turn ended with uncommitted changes; the workspace is prompted to commit them and the merge keeps its place")
	gotRebase := keys(rebase, "daemon.merge.rebase", "the worktree the merge rebases has uncommitted changes; the workspace is prompted to commit them")
	if !reflect.DeepEqual(gotFix, gotRebase) {
		t.Fatalf("commit prompt fields: fix %v, rebase %v, want one shape", gotFix, gotRebase)
	}
}

func TestPromptUntilCommittedPromptsOnlyWhileDirtyAndWithinTheBudget(t *testing.T) {
	tests := []struct {
		name        string
		clean       bool
		used        int
		turnCleans  bool
		wantClean   bool
		wantPrompts int
	}{
		{name: "clean at the first read", clean: true, wantClean: true},
		{name: "dirty, then committed", turnCleans: true, wantClean: true, wantPrompts: 1},
		{name: "dirty with the budget spent", used: MaxCommitPrompts, wantClean: false},
		{name: "dirty after every prompt", wantClean: false, wantPrompts: MaxCommitPrompts},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.git.clean = tt.clean
			if tt.turnCleans {
				rebaseCommitTurnsLeave(h, true)
			}
			r := liveRun(t, h, theWorkspace)
			r.subject = subject{dir: h.sourceD, branch: "feature"}
			used := tt.used

			// Act.
			clean, err := r.promptUntilCommitted(context.Background(), commitAsk{
				op: "daemon.merge.rebase", brief: BriefRebaseCommit, reading: "before its rebase starts again",
				origin:   conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR,
				vars:     map[string]string{"source_branch": "feature", "worktree_dir": h.sourceD, "target_branch": "master"},
				prompted: logsite.Msg("prompted"), committed: logsite.Msg("committed"),
			}, &used)

			// Assert.
			if err != nil || clean != tt.wantClean {
				t.Fatalf("promptUntilCommitted = %v, %v, want %v", clean, err, tt.wantClean)
			}
			if got := len(commitBriefs(h)); got != tt.wantPrompts {
				t.Fatalf("prompts = %d, want %d", got, tt.wantPrompts)
			}
			if used != tt.used+tt.wantPrompts {
				t.Fatalf("budget used = %d, want %d", used, tt.used+tt.wantPrompts)
			}
		})
	}
}

func TestAFreshRebaseClearsARebaseACutRunLeftStanding(t *testing.T) {
	// Arrange: a cut background rebase left its rebase standing.
	h := newHarness(t)
	landing(h, 1)
	h.git.leftStanding = true

	// Act.
	admitted(t, h)

	// Assert.
	h.git.mu.Lock()
	commands := append([]string(nil), h.git.rebaseCommands...)
	h.git.mu.Unlock()
	if len(commands) < 2 || commands[0] != "abort" || !strings.HasPrefix(commands[1], "start ") {
		t.Fatalf("rebase commands = %v, want the leftover aborted before the rebase starts", commands)
	}
	if !loggedLike(h, logLike{level: "info", op: "daemon.merge.rebase", text: "a rebase a cut run left standing for its turn was aborted"}) {
		t.Fatal("the cleared leftover was not recorded")
	}
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("facts = %+v, want the merge landed", facts)
	}
}

func TestEveryCommitBriefTakesTheBranchItsWorktreeAndTheTarget(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := liveRun(t, h, theWorkspace)
	r.subject = subject{dir: h.sourceD, branch: "feature"}

	// Act.
	got := r.commitBriefVars("master")

	// Assert.
	want := map[string]string{"source_branch": "feature", "worktree_dir": h.sourceD, "target_branch": r.briefTarget("master")}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("commitBriefVars = %v, want %v", got, want)
	}
	for _, brief := range []string{BriefFixCommit, BriefRebaseCommit} {
		for key := range want {
			if !slices.Contains(h.briefs[brief], key) {
				t.Fatalf("brief %s takes no %q, which every commit brief shares", brief, key)
			}
		}
	}
}

func TestARebaseThatDropsEveryCommitPutsTheBranchBackAndFailsTheMerge(t *testing.T) {
	tests := []struct {
		name       string
		restoreErr error
		wantRecord string
	}{
		{name: "the branch is put back where it stood", wantRecord: "the rebase dropped every commit of the branch; the branch is put back where it stood before the rebase and the merge fails"},
		{name: "a branch that cannot be put back is recorded", restoreErr: errors.New("reset refused"),
			wantRecord: "the rebase's result is refused, and the branch could not be put back where it stood"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the branch's head before the rebase, and a rebase that
			// drops both of its commits.
			h := newHarness(t)
			landing(h, 2)
			h.git.mu.Lock()
			h.git.refSeqs["feature"] = []string{"beforehead0001"}
			h.git.dropsEveryCommit, h.git.restoreErr = true, tt.restoreErr
			h.git.mu.Unlock()

			// Act
			admitted(t, h)

			// Assert
			h.git.mu.Lock()
			restored := slices.Clone(h.git.restoredHeads)
			h.git.mu.Unlock()
			if !slices.Equal(restored, []string{"beforehead0001"}) {
				t.Fatalf("restored heads = %v, want the branch put back at its head before the rebase", restored)
			}
			if got := h.footer.last(); got.State != StateFailed {
				t.Fatalf("facts = %+v, want the merge failed", got)
			}
			if h.git.seen("fast_forward") || h.git.seen("merge_no_ff") {
				t.Fatalf("git was asked %v, want nothing landed", h.git.calls)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.merge.rebase", Message: tt.wantRecord}); !ok {
				t.Fatalf("records = %+v, want %q at ERROR", h.logs.Records(), tt.wantRecord)
			}
		})
	}
}

// declaresOnResolution stands for a conflict resolution that declares the
// branch's work already on the target: each conflict-repair turn submitted
// records the declaration on the merge's resolved rebase, as the agent's
// `merge-queue already-landed` does.
func declaresOnResolution(t *testing.T, h *harness) {
	t.Helper()
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR {
			return
		}
		h.db.mu.Lock()
		var repo wsm.RepoKey
		for key, entries := range h.db.queues {
			for _, entry := range entries {
				if entry.Workspace == theWorkspace {
					repo = key
				}
			}
		}
		h.db.mu.Unlock()
		if err := h.db.DeclareAlreadyLanded(context.Background(), repo, theWorkspace, theDeclaration); err != nil {
			t.Errorf("DeclareAlreadyLanded: %v", err)
		}
	}
}

func TestARebaseDroppingEveryCommitItsResolutionDeclaredLandedConcludesWithNothingToLand(t *testing.T) {
	// Arrange: the one commit conflicts, its resolution declares the work
	// already on master, and the rebase then drops it.
	h := newHarness(t)
	landing(h, 1)
	h.git.mu.Lock()
	h.git.rebaseConflicts[1] = []string{"gitclient.go"}
	h.git.refSeqs["feature"] = []string{"beforehead0001"}
	h.git.dropsEveryCommit = true
	h.git.mu.Unlock()
	declaresOnResolution(t, h)

	// Act
	admitted(t, h)

	// Assert
	if got := h.footer.last(); got.State != StateMerged || got.Detail != "already on master; nothing to merge" {
		t.Fatalf("facts = %+v, want the merge concluded already on master", got)
	}
	if h.git.seen("restore_branch_head") || h.git.seen("fast_forward") || h.git.seen("merge_no_ff") {
		t.Fatalf("git was asked %v, want the branch left on the tip and nothing landed", h.git.calls)
	}
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.rebase",
		Message: "the rebase dropped every commit its conflict resolution declared already on the target; the merge concludes with nothing to land"})
	if !ok || record.Context["declared"] != theDeclaration || record.Context["workspace"] != string(theWorkspace) {
		t.Fatalf("records = %+v, want the conclusion at INFO with the declaration", h.logs.Records())
	}
	if _, bad := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError}); bad {
		t.Fatalf("records = %+v, want no ERROR", h.logs.Records())
	}
}

func TestARebaseKeepingACommitItsResolutionDeclaredLandedPutsTheBranchBackAndFails(t *testing.T) {
	// Arrange: the resolution declares the work already on master, yet the
	// rebase keeps the commit.
	h := newHarness(t)
	landing(h, 1)
	h.git.mu.Lock()
	h.git.rebaseConflicts[1] = []string{"gitclient.go"}
	h.git.refSeqs["feature"] = []string{"beforehead0001"}
	h.git.mu.Unlock()
	declaresOnResolution(t, h)

	// Act
	admitted(t, h)

	// Assert
	h.git.mu.Lock()
	restored := slices.Clone(h.git.restoredHeads)
	h.git.mu.Unlock()
	if !slices.Equal(restored, []string{"beforehead0001"}) {
		t.Fatalf("restored heads = %v, want the branch put back at its head before the rebase", restored)
	}
	if got := h.footer.last(); got.State != StateFailed {
		t.Fatalf("facts = %+v, want the merge failed", got)
	}
	if h.git.seen("fast_forward") || h.git.seen("merge_no_ff") {
		t.Fatalf("git was asked %v, want nothing landed", h.git.calls)
	}
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.merge.rebase",
		Message: "the conflict resolution declared the branch's work already on the target, yet the rebase kept a commit of it; the branch is put back where it stood before the rebase and the merge fails"})
	if !ok || record.Context["declared"] != theDeclaration {
		t.Fatalf("records = %+v, want the contradiction at ERROR with the declaration", h.logs.Records())
	}
}

func TestADeclaredLandingConcludesOnlyAtTheFront(t *testing.T) {
	tests := []struct {
		name        string
		background  bool
		wantOutcome bool
		wantRecord  string
	}{
		{name: "the merge at the front concludes with nothing to land", wantOutcome: true,
			wantRecord: "the rebase dropped every commit its conflict resolution declared already on the target; the merge concludes with nothing to land"},
		{name: "a waiting merge's rebase leaves its conclusion to the front", background: true,
			wantRecord: "the rebase dropped every commit its conflict resolution declared already on the target; the branch stands on the tip, and the merge concludes with nothing to land once it heads the queue"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			r := liveRun(t, h, theWorkspace)
			r.background = tt.background

			// Act
			out := r.declaredLanded(context.Background(), "tip-sha", "master", dlog.Context{"workspace": string(theWorkspace), "declared": theDeclaration})

			// Assert
			if tt.wantOutcome && (out == nil || !reflect.DeepEqual(*out, outcome{landed: "tip-sha", target: "master", alreadyOn: "master"})) {
				t.Fatalf("declaredLanded = %+v, want the merge concluded already on master at the tip", out)
			}
			if !tt.wantOutcome && out != nil {
				t.Fatalf("declaredLanded = %+v, want no conclusion", out)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.rebase", Message: tt.wantRecord}); !ok {
				t.Fatalf("records = %+v, want %q at INFO", h.logs.Records(), tt.wantRecord)
			}
		})
	}
}

func TestARebaseThatKeepsItsCommitsRestoresNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 2)

	// Act
	admitted(t, h)

	// Assert
	if h.git.seen("restore_branch_head") {
		t.Fatalf("git was asked %v, want no branch restored", h.git.calls)
	}
}

// TestAMergeAtAColdGatedWorkspaceFailsForTheUserAtInfo covers a fixing
// attempt whose prompt the workspace's cold gate refuses (2026-11-17 16:22):
// the merge fails naming the gate, recorded at INFO, never a merge fault.
func TestAMergeAtAColdGatedWorkspaceFailsForTheUserAtInfo(t *testing.T) {
	// Arrange: a failing gate sends a fixing prompt to a cold-gated session.
	h := newHarness(t)
	h.emacsRepo()
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gateFails("daemon")
	h.queue.mu.Lock()
	h.queue.err = &promptqueue.ColdGateRefusal{Detail: "the conversation is cold at 839,928 context tokens"}
	h.queue.mu.Unlock()
	enqueue(t, h)

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	if got := h.footer.last(); got.State != StateFailed || !strings.Contains(got.Detail, "cold gate") {
		t.Fatalf("facts = %+v, want the merge failed naming the cold gate", got)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.merge.cold_gated"}); !ok {
		t.Fatalf("records = %v, want the cold gate at INFO", h.logs.Records())
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.fault"}); ok {
		t.Fatalf("records = %v, want no merge fault", h.logs.Records())
	}
}

func TestRecordRebaseRecordsTheRebaseAndClearsEveryEarlierStepsFacts(t *testing.T) {
	// Arrange: a record still carrying a conflict's, a fix's and a commit's
	// facts from earlier steps.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	r.prog = progressDoc{
		Turn: "turn-earlier", ConflictFiles: []string{"x.go"}, FixAttempt: 2, FailingSuites: []string{"suite"},
		Head: "head-earlier", MergeCommit: "merge-earlier", FailingArchive: "archive", FailingTail: "tail",
	}
	commits := []gitclient.Commit{{SHA: "a1", Subject: "one"}, {SHA: "a2", Subject: "two"}}

	// Act.
	err := r.recordRebase(context.Background(), "master", "tip-sha", "head-sha", commits)

	// Assert.
	if err != nil {
		t.Fatalf("recordRebase: %v", err)
	}
	got := r.prog
	if got.Step != TabRebasing || got.TargetBranch != "master" || got.Tip != "tip-sha" || got.BranchHead != "head-sha" || got.Replayed != 0 {
		t.Fatalf("record = %+v, want the rebase onto tip-sha from head-sha at its start", got)
	}
	if !reflect.DeepEqual(fromCommitDocs(got.Commits), commits) {
		t.Fatalf("commits = %+v, want %+v", fromCommitDocs(got.Commits), commits)
	}
	if got.Turn != "" || got.ConflictFiles != nil || got.FixAttempt != 0 || got.FailingSuites != nil ||
		got.Head != "" || got.MergeCommit != "" || got.FailingArchive != "" || got.FailingTail != "" {
		t.Fatalf("record = %+v, want every earlier step's facts cleared", got)
	}
}

func TestAConflictTurnIsHandedOverOnlyOnceItsRebaseIsRecordedOnTheEntry(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	var atSubmit *wsm.ResolvedRebase
	var turn ids.TurnID
	h.queue.onSubmit = func(sub promptqueue.Submission) {
		if sub.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR || turn != "" {
			return
		}
		turn = sub.Turn
		entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
		for _, entry := range entries {
			if entry.Workspace == theWorkspace && entry.Resolved != nil {
				recorded := *entry.Resolved
				atSubmit = &recorded
			}
		}
	}

	// Act
	admitted(t, h)

	// Assert
	if atSubmit == nil || atSubmit.Turn != turn || atSubmit.Tip == "" || atSubmit.BranchHead == "" {
		t.Fatalf("resolved rebase at the conflict turn's submission = %+v, want one naming the turn %s, its tip and its branch head", atSubmit, turn)
	}
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("facts = %+v, want the merge landed", facts)
	}
}

// faultNaming reports whether h's log holds the merge's fault record whose
// summary names text.
func faultNaming(h *harness, text string) bool {
	for _, rec := range h.logs.Records() {
		if rec.Level == "error" && rec.Operation == "daemon.merge.fault" && rec.Context["workspace"] == string(theWorkspace) &&
			strings.Contains(fmt.Sprint(rec.Context["summary"]), text) {
			return true
		}
	}
	return false
}

func TestAConflictTurnWhoseRebaseCannotBeRecordedIsNeverHandedOver(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.db.recordResolvedErr = errors.New("store broke")

	// Act
	admitted(t, h)

	// Assert
	if n := (&chain{h: h}).prompts(theWorkspace, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR); n != 0 {
		t.Fatalf("conflict prompts = %d, want none: the turn is never handed over unrecorded", n)
	}
	if !faultNaming(h, "recording the rebase of feature") || !faultNaming(h, "store broke") {
		t.Fatalf("no fault record naming the recording and its cause: %+v", h.logs.Records())
	}
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateFailed {
		t.Fatalf("facts = %+v, want the merge failed", facts)
	}
}

func TestARebaseWhoseResolvedRebaseCannotBeClearedOnceItFinishedFailsTheMerge(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 1)
	h.db.clearResolvedErr = errors.New("store broke")

	// Act
	admitted(t, h)

	// Assert
	if !faultNaming(h, "clearing the resolved rebase of feature once its rebase onto") || !faultNaming(h, "store broke") {
		t.Fatalf("no fault record naming the clearing and its cause: %+v", h.logs.Records())
	}
	if len(h.git.fastForwards) != 0 {
		t.Fatalf("a failed merge moved the target: %v", h.git.fastForwards)
	}
}

// EVERY FIXING ATTEMPT IS TOLD TO RERUN THE WORKSPACE'S RECORD: the brief
// goes out before each attempt, the first and the last alike, and each
// carries `agent-repld test run -rerun`.
func TestEveryFixingAttemptsBriefRunsTheWorkspacesRecordedCases(t *testing.T) {
	for attempt := 1; attempt <= MaxFixAttempts; attempt++ {
		t.Run(fmt.Sprintf("attempt %d", attempt), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			brief, err := LoadBrief(filepath.Join("..", "..", "..", "prompts"), BriefTestFailureResolve)
			if err != nil {
				t.Fatal(err)
			}
			h.o.deps.Briefs = func(_ string, values map[string]string) (string, error) { return brief.Splice(values) }
			r := failingTestsRun(t, h)

			// Act
			text, err := r.fixBrief(attempt, []string{"daemon"}, "/logs/x.log", "tail", "the failing tests", "master")

			// Assert
			if err != nil || !strings.Contains(text, "Run `agent-repld test run -rerun`.") || !strings.Contains(text, fmt.Sprintf("This is fixing attempt %d of %d.", attempt, MaxFixAttempts)) {
				t.Fatalf("brief for attempt %d (%v):\n%s\nwant it to run the workspace's recorded cases", attempt, err, text)
			}
		})
	}
}

// BOTH REPAIR BRIEFS SAY WHAT A GIVE-UP LEAVES THEIR AGENT, through the one
// sentence afterGiveUp composes: its workspace is handed back.
func TestEveryRepairBriefSaysWhatAGiveUpLeavesItsAgent(t *testing.T) {
	tests := []struct {
		name  string
		brief string
	}{
		{name: "a conflict resolution", brief: BriefConflictResolve},
		{name: "a fixing attempt", brief: BriefTestFailureResolve},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			brief, err := LoadBrief(filepath.Join("..", "..", "..", "prompts"), tt.brief)
			if err != nil {
				t.Fatal(err)
			}
			h.o.deps.Briefs = func(_ string, values map[string]string) (string, error) { return brief.Splice(values) }
			r := failingTestsRun(t, h)

			// Act
			var text string
			if tt.brief == BriefConflictResolve {
				text, err = r.conflictBrief(gitclient.Commit{SHA: "abc1234", Subject: "x"}, []string{"a.go"}, "master")
			} else {
				text, err = r.fixBrief(1, []string{"daemon"}, "/logs/x.log", "tail", "the failing tests", "master")
			}

			// Assert
			if err != nil || !strings.Contains(text, afterGiveUpInPlace) {
				t.Fatalf("brief (%v):\n%s\nwant it to say %q", err, text, afterGiveUpInPlace)
			}
		})
	}
}
