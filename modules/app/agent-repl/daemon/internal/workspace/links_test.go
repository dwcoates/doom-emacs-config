package workspace

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/prompts"
)

func TestOpenExternalOpensAnAbsoluteUrl(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	browser := f.browser

	// Act.
	err := f.verbs.OpenExternal(context.Background(), "w1", "https://example.invalid/x")

	// Assert.
	if err != nil {
		t.Fatalf("OpenExternal: %v", err)
	}
	if len(browser.opened) != 1 || browser.opened[0] != "https://example.invalid/x" {
		t.Fatalf("opened = %v, want the clicked url", browser.opened)
	}
}

func TestOpenExternalHandsTheBrowserTheWorkspacesLogger(t *testing.T) {
	// Arrange
	f := newFixture(t)
	dir := t.TempDir()
	f.workspace("w1", dir)
	f.browser.recordThrough = true

	// Act
	if err := f.verbs.OpenExternal(context.Background(), "w1", "https://example.invalid/x"); err != nil {
		t.Fatalf("OpenExternal: %v", err)
	}

	// Assert: the browser's record is the workspace's, named by its
	// canonical directory.
	canonical, err := filepath.EvalSymlinks(dir)
	if err != nil {
		t.Fatal(err)
	}
	for _, r := range f.log.logger.Records() {
		if r.Operation == "fake.browser.open" {
			if r.Context["dir"] != canonical {
				t.Fatalf("the browser's record = %+v, want it on the workspace's logger (dir %s)", r, dir)
			}
			return
		}
	}
	t.Fatalf("the browser wrote no record through the logger it was handed: %v", f.log.logger.Records())
}

// TestOpenExternalHandsTheBrowserTheWorkspacesGaps pins that an unconfigured
// feature the browser meets is reported for the workspace whose link it
// opened.
func TestOpenExternalHandsTheBrowserTheWorkspacesGaps(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	slack := &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackTeam{
		SlackTeam: &agentreplv1.UnconfiguredSlackTeam{Subdomain: "acme"},
	}}

	// Act
	if err := f.verbs.OpenExternal(context.Background(), "w1", "https://acme.slack.com/archives/C1"); err != nil {
		t.Fatalf("OpenExternal: %v", err)
	}
	f.browser.gaps[0].Unconfigured(slack)

	// Assert
	if got := f.configuration.gapsOf("w1"); len(got) != 1 || got[0] != slack {
		t.Fatalf("gaps of w1 = %v, want the browser's report", got)
	}
}

// TestOpenExternalRoutesByTheSessionAccount pins that a link opens in the SAME
// Chrome window — personal or work — the session's account signs in as: the
// verb reads the account in force and hands the browser its email.
func TestOpenExternalRoutesByTheSessionAccount(t *testing.T) {
	tests := []struct {
		name      string
		email     string
		wantEmail string
	}{
		{name: "a signed-in account routes by its email", email: "work@example.com", wantEmail: "work@example.com"},
		{name: "a logged-out account routes by no email", email: "", wantEmail: ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.account.email = tc.email

			// Act.
			if err := f.verbs.OpenExternal(context.Background(), "w1", "https://example.invalid/x"); err != nil {
				t.Fatalf("OpenExternal: %v", err)
			}

			// Assert.
			if len(f.browser.openedEmails) != 1 || f.browser.openedEmails[0] != tc.wantEmail {
				t.Fatalf("opened emails = %v, want [%q]", f.browser.openedEmails, tc.wantEmail)
			}
		})
	}
}

// TestOpenExternalFailsWhenTheAccountWillNotRead pins that an account that
// cannot be determined fails the click as launch_failed, opens nothing, and is
// recorded at ERROR: there is no default profile to send the link to instead.
func TestOpenExternalFailsWhenTheAccountWillNotRead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.account.readErr = errors.New("malformed .claude.json")

	// Act.
	err := f.verbs.OpenExternal(context.Background(), "w1", "https://example.invalid/x")

	// Assert.
	r := asRefusal(t, err, ArmLaunchFailed)
	if got, _ := r.Fields["detail"].(string); !strings.Contains(got, "malformed .claude.json") {
		t.Fatalf("launch_failed.detail = %q, want the account read's cause", got)
	}
	if len(f.browser.opened) != 0 {
		t.Fatalf("opened = %v, want nothing opened", f.browser.opened)
	}
	found := false
	for _, rec := range f.log.logger.Records() {
		cause, _ := rec.Context["cause"].(string)
		if rec.Level == dlog.LevelError && rec.Operation == opOpenExternal && strings.Contains(cause, "malformed .claude.json") {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want an ERROR under %s naming the cause", f.log.logger.Records(), opOpenExternal)
	}
}

func TestOpenExternalRefusesARelativeUrl(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.OpenExternal(context.Background(), "w1", "/not/a/url")

	// Assert.
	asRefusal(t, err, ArmInvalidUrl)
}

func TestOpenExternalRefusesWithNoConfiguredBrowser(t *testing.T) {
	// Arrange: nothing is opened silently.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.mutable(t).deps.Browser = nil

	// Act.
	err := f.verbs.OpenExternal(context.Background(), "w1", "https://example.invalid/x")

	// Assert.
	asRefusal(t, err, ArmNoBrowserConfigured)
}

// TestOpenExternalRefusesWhenTheLauncherWillNotRun pins that a launcher
// failure is the LANDED launch_failed arm carrying the launcher's own account
// of it, not an internal error.
func TestOpenExternalRefusesWhenTheLauncherWillNotRun(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.browser.err = errors.New("exit status 1")

	// Act.
	err := f.verbs.OpenExternal(context.Background(), "w1", "https://example.invalid/x")

	// Assert.
	r := asRefusal(t, err, ArmLaunchFailed)
	if got := r.Fields["detail"]; got != "exit status 1" {
		t.Fatalf("launch_failed.detail = %v, want the launcher's own account", got)
	}
}

func TestOpenInEditorRelaysAnAbsolutePathInsideTheWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	line := uint32(42)

	// Act.
	err := f.verbs.OpenInEditor(context.Background(), "w1", filepath.Join(ws.Dir, "src", "a.go"), &line)

	// Assert.
	if err != nil {
		t.Fatalf("OpenInEditor: %v", err)
	}
	if len(f.host.editorOpens) != 1 || f.host.editorOpens[0].Line == nil || *f.host.editorOpens[0].Line != 42 {
		t.Fatalf("relayed opens = %+v, want one carrying line 42", f.host.editorOpens)
	}
}

// TestOpenInEditorRelaysARelativePathVerbatim pins the contract's own wording
// (endpoint_open_in_editor.proto: the daemon "relays the path VERBATIM", "the
// path on the daemon's host, exactly as the feed row carried it"). The
// resolution against the workspace dir exists for the CONTAINMENT CHECK that
// feeds the path_escapes_workspace arm, and for nothing else: rewriting the
// relayed path would hand Emacs a string the click never carried.
//
// (This assertion previously demanded the resolved absolute path. The contract
// states the opposite in two places, so the test moved, not the rule.)
func TestOpenInEditorRelaysARelativePathVerbatim(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.OpenInEditor(context.Background(), "w1", "src/a.go", nil); err != nil {
		t.Fatalf("OpenInEditor: %v", err)
	}

	// Assert.
	if got := f.host.editorOpens[0].Path; got != "src/a.go" {
		t.Fatalf("relayed path = %q, want the caller's own spelling %q", got, "src/a.go")
	}
}

// TestOpenInEditorRelaysAnAbsolutePathVerbatim pins the same rule for the
// spelling that needs no resolution at all.
func TestOpenInEditorRelaysAnAbsolutePathVerbatim(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	want := filepath.Join(ws.Dir, "src", "a.go")

	// Act.
	if err := f.verbs.OpenInEditor(context.Background(), "w1", want, nil); err != nil {
		t.Fatalf("OpenInEditor: %v", err)
	}

	// Assert.
	if got := f.host.editorOpens[0].Path; got != want {
		t.Fatalf("relayed path = %q, want %q", got, want)
	}
}

func TestOpenInEditorRefusesAPathThatEscapesTheWorkspace(t *testing.T) {
	// Arrange: relaying an escaped path would have the editor open a file the
	// click never addressed.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.OpenInEditor(context.Background(), "w1", "../../etc/passwd", nil)

	// Assert.
	asRefusal(t, err, ArmPathEscapesWorkspace)
}

func TestOpenInEditorRefusesABlankPath(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.OpenInEditor(context.Background(), "w1", "   ", nil)

	// Assert.
	asRefusal(t, err, ArmPathEscapesWorkspace)
}

func TestOpenInEditorOpensNothingItself(t *testing.T) {
	// Arrange: the daemon validates and relays; there is no ack and no command
	// loop.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.OpenInEditor(context.Background(), "w1", ws.Dir, nil); err != nil {
		t.Fatalf("OpenInEditor: %v", err)
	}

	// Assert.
	if len(f.host.reloads) != 0 || len(f.banners.raised) != 0 {
		t.Fatalf("saw %d reloads and %d banners, want only the editor open", len(f.host.reloads), len(f.banners.raised))
	}
}

func TestWithinAcceptsTheDirectoryItself(t *testing.T) {
	// Arrange. Act. Assert.
	if !within("/a/b", "/a/b") {
		t.Fatal("within() rejected the directory itself")
	}
}

func TestWithinRejectsASiblingWithASharedPrefix(t *testing.T) {
	// Arrange. Act. Assert.
	if within("/a/b", "/a/bc") {
		t.Fatal("within() accepted a sibling sharing a name prefix")
	}
}

func TestOpenDaemonFileInEditorRelaysAFileOutsideTheWorktree(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	log := filepath.Join(t.TempDir(), "merge-logs", "lease-tests-1.log")

	// Act.
	err := f.verbs.OpenDaemonFileInEditor(context.Background(), "w1", log)

	// Assert.
	if err != nil {
		t.Fatalf("OpenDaemonFileInEditor: %v", err)
	}
	if len(f.host.editorOpens) != 1 || f.host.editorOpens[0].Path != log || f.host.editorOpens[0].Line != nil {
		t.Fatalf("relayed opens = %+v, want the log at its top", f.host.editorOpens)
	}
}

func TestOpenDaemonFileInEditorRefusesARelativePath(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.OpenDaemonFileInEditor(context.Background(), "w1", "merge-logs/a.log")

	// Assert.
	if err == nil || len(f.host.editorOpens) != 0 {
		t.Fatalf("OpenDaemonFileInEditor = %v with opens %+v, want a refusal and nothing relayed", err, f.host.editorOpens)
	}
}

func TestOpenDaemonFileInEditorRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	err := f.verbs.OpenDaemonFileInEditor(context.Background(), "w9", "/state/merge-logs/a.log")

	// Assert.
	if err == nil || len(f.host.editorOpens) != 0 {
		t.Fatalf("OpenDaemonFileInEditor = %v, want the unknown workspace refused", err)
	}
}

func TestOpenCommitLogInEditor(t *testing.T) {
	tests := []struct {
		name      string
		workspace string
		dir       string
		wantErr   bool
		wantError string
	}{
		{name: "an absolute repository dir is relayed verbatim", workspace: "w1", dir: "/repo"},
		{name: "a relative repository dir is refused", workspace: "w1", dir: "repo", wantErr: true,
			wantError: "refused to relay a commit log whose repository dir is not absolute"},
		{name: "an unknown workspace is refused", workspace: "w9", dir: "/repo", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			target := &agentreplv1.OpenInEditorCommitLog{RepositoryDir: tt.dir, Branch: "master", Commit: "abc123"}

			// Act.
			err := f.verbs.OpenCommitLogInEditor(context.Background(), ids.WorkspaceID(tt.workspace), target)

			// Assert.
			if tt.wantErr {
				if err == nil || len(f.host.commitLogOpens) != 0 {
					t.Fatalf("OpenCommitLogInEditor = %v with opens %+v, want a refusal and nothing relayed", err, f.host.commitLogOpens)
				}
			} else if err != nil || len(f.host.commitLogOpens) != 1 || f.host.commitLogOpens[0] != target {
				t.Fatalf("OpenCommitLogInEditor = %v with opens %+v, want the target relayed", err, f.host.commitLogOpens)
			}
			if tt.wantError == "" {
				return
			}
			for _, rec := range f.log.logger.Records() {
				if rec.Level == dlog.LevelError && rec.Operation == opOpenInEditor && rec.Message == tt.wantError &&
					rec.Context["repository_dir"] == tt.dir && rec.Context["commit"] == "abc123" {
					return
				}
			}
			t.Fatalf("records = %+v, want an ERROR naming the target", f.log.logger.Records())
		})
	}
}

// ---- OpenFeedLink: a non-web link clicked in a bubble ----

// linkBrief is the unresolved-link brief, with every placeholder the corpus's
// own brief declares.
func linkBrief() prompts.Prompt {
	return prompts.Prompt{
		Name:         BriefLinkUnresolved,
		Body:         "link {{href}} looked at {{candidates}} resolver {{resolver}} in {{agent_repl_dir}}",
		Placeholders: []string{"href", "candidates", "resolver", "agent_repl_dir"},
	}
}

// touch creates an empty file at path, its directories included.
func touch(t *testing.T, path string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	if err := os.WriteFile(path, nil, 0o644); err != nil {
		t.Fatalf("write: %v", err)
	}
}

// linkFixture is a fixture with one workspace whose worktree is a temp dir
// carrying a `.git` FILE (a linked worktree's marker; git is never run), and
// the unresolved-link brief registered.
func linkFixture(t *testing.T) (*fixture, string) {
	t.Helper()
	f := newFixture(t)
	dir := t.TempDir()
	touch(t, filepath.Join(dir, ".git"))
	// THE RECORD'S DIR, as registration canonicalized it.
	ws := f.workspace("w1", dir)
	f.briefs[BriefLinkUnresolved] = linkBrief()
	return f, ws.Dir
}

// relayedPath answers the one path relayed onto the host stream.
func relayedPath(t *testing.T, f *fixture) string {
	t.Helper()
	if len(f.host.editorOpens) != 1 {
		t.Fatalf("relayed opens = %+v, want exactly one", f.host.editorOpens)
	}
	return f.host.editorOpens[0].Path
}

func TestOpenFeedLinkResolvesABareNameUnderTheAgentReplModuleFirst(t *testing.T) {
	// Arrange: the name exists in both places.
	f, dir := linkFixture(t)
	touch(t, filepath.Join(dir, "modules/app/agent-repl/AGENTS.md"))
	touch(t, filepath.Join(dir, "AGENTS.md"))

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "AGENTS.md", true)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got, want := relayedPath(t, f), filepath.Join(dir, "modules/app/agent-repl/AGENTS.md"); got != want {
		t.Fatalf("relayed %q, want %q", got, want)
	}
}

func TestOpenFeedLinkFallsBackToTheGitProjectRootForABareName(t *testing.T) {
	// Arrange: only the project root holds it.
	f, dir := linkFixture(t)
	touch(t, filepath.Join(dir, "README.md"))

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "README.md", true)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got, want := relayedPath(t, f), filepath.Join(dir, "README.md"); got != want {
		t.Fatalf("relayed %q, want %q", got, want)
	}
}

func TestOpenFeedLinkResolvesAPathWithADirectoryPartAgainstTheWorktreeRoot(t *testing.T) {
	// Arrange.
	f, dir := linkFixture(t)
	touch(t, filepath.Join(dir, "lisp/core.el"))

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "lisp/core.el", true)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got, want := relayedPath(t, f), filepath.Join(dir, "lisp/core.el"); got != want {
		t.Fatalf("relayed %q, want %q", got, want)
	}
}

func TestOpenFeedLinkResolvesAnAbsolutePathAsGiven(t *testing.T) {
	// Arrange.
	f, dir := linkFixture(t)
	path := filepath.Join(dir, "src/a.go")
	touch(t, path)

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", path, true)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got := relayedPath(t, f); got != path {
		t.Fatalf("relayed %q, want %q", got, path)
	}
}

func TestOpenFeedLinkRelaysALineSuffix(t *testing.T) {
	// Arrange.
	f, dir := linkFixture(t)
	touch(t, filepath.Join(dir, "lisp/core.el"))

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "lisp/core.el:42", true)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if relayedPath(t, f) != filepath.Join(dir, "lisp/core.el") || f.host.editorOpens[0].Line == nil || *f.host.editorOpens[0].Line != 42 {
		t.Fatalf("relayed %+v, want the file at line 42", f.host.editorOpens)
	}
}

func TestOpenFeedLinkRelaysAnAbsolutePathOutsideTheWorktree(t *testing.T) {
	// Arrange: an existing file in another directory.
	f, _ := linkFixture(t)
	outside := filepath.Join(t.TempDir(), "notes.txt")
	touch(t, outside)

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", outside, true)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got := relayedPath(t, f); got != outside {
		t.Fatalf("relayed %q, want the file outside the worktree %q", got, outside)
	}
}

func TestOpenFeedLinkLogsWhetherTheRelayedFileIsInTheWorktree(t *testing.T) {
	cases := []struct {
		name     string
		inside   bool
		expected bool
	}{
		{name: "a file inside the worktree", inside: true, expected: true},
		{name: "a file outside the worktree", inside: false, expected: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f, dir := linkFixture(t)
			path := filepath.Join(t.TempDir(), "notes.txt")
			if tc.inside {
				path = filepath.Join(dir, "notes.txt")
			}
			touch(t, path)

			// Act.
			_, err := f.verbs.OpenFeedLink(context.Background(), "w1", path, true)

			// Assert.
			if err != nil {
				t.Fatalf("OpenFeedLink: %v", err)
			}
			for _, rec := range f.log.logger.Records() {
				if rec.Operation == opOpenInEditor && rec.Context["resolved"] == path {
					if got := rec.Context["in_worktree"]; got != tc.expected {
						t.Fatalf("in_worktree = %v, want %v", got, tc.expected)
					}
					return
				}
			}
			t.Fatalf("records = %+v, want the relay logged under %s", f.log.logger.Records(), opOpenInEditor)
		})
	}
}

func TestOpenFeedLinkAnswersLinkUnresolvedForAFileNowhere(t *testing.T) {
	// Arrange.
	f, _ := linkFixture(t)

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "nowhere.md", true)

	// Assert.
	r := asRefusal(t, err, ArmLinkUnresolved)
	if got := r.Fields["href"]; got != "nowhere.md" {
		t.Fatalf("link_unresolved.href = %v, want the href as clicked", got)
	}
}

func TestOpenFeedLinkRelaysNothingForAFileNowhere(t *testing.T) {
	// Arrange.
	f, _ := linkFixture(t)

	// Act.
	_, _ = f.verbs.OpenFeedLink(context.Background(), "w1", "nowhere.md", true)

	// Assert.
	if len(f.host.editorOpens) != 0 {
		t.Fatalf("relayed opens = %+v, want none", f.host.editorOpens)
	}
}

func TestOpenFeedLinkRaisesATransientUnknownFileLine(t *testing.T) {
	// Arrange.
	f, _ := linkFixture(t)

	// Act.
	_, _ = f.verbs.OpenFeedLink(context.Background(), "w1", "nowhere.md:7", true)

	// Assert: non-escalating (no status claimed), naming the file.
	if len(f.footer.faults) != 1 {
		t.Fatalf("footer faults = %+v, want one", f.footer.faults)
	}
	got := f.footer.faults[0]
	if got.Kind != FaultKindUnknownFile || got.Status != "" || got.Detail != "nowhere.md" {
		t.Fatalf("footer fault = %+v, want a transient unknown_file naming nowhere.md", got)
	}
}

func TestOpenFeedLinkComposesTheQuestionFromItsBrief(t *testing.T) {
	// Arrange.
	f, dir := linkFixture(t)

	// Act.
	unresolved, _ := f.verbs.OpenFeedLink(context.Background(), "w1", "nowhere.md", true)

	// Assert: the href, every place looked, and where the resolver lives.
	if unresolved == nil {
		t.Fatal("no question was composed")
	}
	assertCarries(t, "question", unresolved.Question,
		"link nowhere.md",
		filepath.Join(dir, "modules/app/agent-repl/nowhere.md"),
		filepath.Join(dir, "nowhere.md"),
		filepath.Join(fixtureCheckoutRoot, feedLinkResolverSite),
	)
}

func TestOpenFeedLinkFailsLoudlyWhenItsBriefIsMissing(t *testing.T) {
	// Arrange.
	f, _ := linkFixture(t)
	delete(f.briefs, BriefLinkUnresolved)

	// Act.
	unresolved, err := f.verbs.OpenFeedLink(context.Background(), "w1", "nowhere.md", true)

	// Assert: an error, never a link_unresolved claiming a question was sent.
	var refusal *Refusal
	if err == nil || errors.As(err, &refusal) || unresolved != nil {
		t.Fatalf("OpenFeedLink = %v, %v; want a plain error and no question", unresolved, err)
	}
}

func TestOpenFeedLinkUnderWebFallbackStillAnswersLinkUnresolved(t *testing.T) {
	// Arrange.
	f, _ := linkFixture(t)

	// Act.
	unresolved, err := f.verbs.OpenFeedLink(context.Background(), "w1", "notes.org", false)

	// Assert: the refusal, and no question to send.
	asRefusal(t, err, ArmLinkUnresolved)
	if unresolved != nil {
		t.Fatalf("question = %+v, want none under web_fallback", unresolved)
	}
}

func TestOpenFeedLinkUnderWebFallbackRaisesNoFooterLine(t *testing.T) {
	// Arrange.
	f, _ := linkFixture(t)

	// Act.
	_, _ = f.verbs.OpenFeedLink(context.Background(), "w1", "notes.org", false)

	// Assert.
	if len(f.footer.faults) != 0 {
		t.Fatalf("footer faults = %+v, want none under web_fallback", f.footer.faults)
	}
}

func TestOpenFeedLinkUnderWebFallbackStillOpensAFileThatExists(t *testing.T) {
	// Arrange: the file is tried first.
	f, dir := linkFixture(t)
	touch(t, filepath.Join(dir, "notes.org"))

	// Act.
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "notes.org", false)

	// Assert.
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got, want := relayedPath(t, f), filepath.Join(dir, "notes.org"); got != want {
		t.Fatalf("relayed %q, want %q", got, want)
	}
}

// homeLinkFixture is linkFixture with the worktree beneath the fixture's home,
// as a user's checkouts are, answering the worktree and its home-relative
// spelling.
func homeLinkFixture(t *testing.T) (*fixture, string, string) {
	t.Helper()
	f := newFixture(t)
	dir := filepath.Join(f.home, "checkouts", "repo")
	touch(t, filepath.Join(dir, ".git"))
	ws := f.workspace("w1", dir)
	f.briefs[BriefLinkUnresolved] = linkBrief()
	rel, err := filepath.Rel(f.home, ws.Dir)
	if err != nil {
		t.Fatalf("Rel: %v", err)
	}
	return f, ws.Dir, "~/" + rel
}

func TestOpenFeedLinkResolvesAHomeRelativePathBeneathHome(t *testing.T) {
	// Arrange
	f, dir, tilde := homeLinkFixture(t)
	touch(t, filepath.Join(dir, "lisp/core.el"))

	// Act
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", tilde+"/lisp/core.el", true)

	// Assert
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if got, want := relayedPath(t, f), filepath.Join(dir, "lisp/core.el"); got != want {
		t.Fatalf("relayed %q, want %q", got, want)
	}
}

func TestOpenFeedLinkRelaysAHomeRelativePathsLineSuffix(t *testing.T) {
	// Arrange
	f, dir, tilde := homeLinkFixture(t)
	touch(t, filepath.Join(dir, "lisp/core.el"))

	// Act
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", tilde+"/lisp/core.el:7", true)

	// Assert
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if line := f.host.editorOpens[0].Line; line == nil || *line != 7 {
		t.Fatalf("relayed %+v, want line 7", f.host.editorOpens)
	}
}

func TestOpenFeedLinkLeavesAnotherUsersHomeUnresolved(t *testing.T) {
	// Arrange: `~bob/...` names a home this daemon does not expand.
	f, _ := linkFixture(t)

	// Act
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "~bob/lisp/core.el", true)

	// Assert
	asRefusal(t, err, ArmLinkUnresolved)
	if len(f.host.editorOpens) != 0 {
		t.Fatalf("opens = %+v, want nothing relayed", f.host.editorOpens)
	}
}

func TestOpenFeedLinkRelaysAHomeRelativePathOutsideTheWorktree(t *testing.T) {
	// Arrange: the file exists beneath home, but not in this worktree.
	f, _, _ := homeLinkFixture(t)
	want := filepath.Join(f.home, "elsewhere", "notes.txt")
	touch(t, want)

	// Act
	_, err := f.verbs.OpenFeedLink(context.Background(), "w1", "~/elsewhere/notes.txt:7", true)

	// Assert
	if err != nil {
		t.Fatalf("OpenFeedLink: %v", err)
	}
	if relayedPath(t, f) != want || f.host.editorOpens[0].Line == nil || *f.host.editorOpens[0].Line != 7 {
		t.Fatalf("relayed %+v, want %s at line 7", f.host.editorOpens, want)
	}
}

func TestTheShippedLinkUnresolvedBriefHandsTheFixToAChild(t *testing.T) {
	// Arrange.
	brief := loadShippedBrief(t, BriefLinkUnresolved)

	// Act.
	body := brief.Body

	// Assert.
	assertBriefHandsTheFixToAChild(t, body)
}

func TestRunInTerminal(t *testing.T) {
	tests := []struct {
		name      string
		workspace string
		wantErr   bool
	}{
		{name: "the command is relayed verbatim", workspace: "w1"},
		{name: "an unknown workspace is refused", workspace: "w9", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			target := &agentreplv1.OpenInEditorTerminalCommand{Command: "make -C proto all"}

			// Act.
			err := f.verbs.RunInTerminal(context.Background(), ids.WorkspaceID(tt.workspace), target)

			// Assert.
			if tt.wantErr {
				if err == nil || len(f.host.terminalRuns) != 0 {
					t.Fatalf("RunInTerminal = %v with runs %+v, want a refusal and nothing relayed", err, f.host.terminalRuns)
				}
				return
			}
			if err != nil || len(f.host.terminalRuns) != 1 || f.host.terminalRuns[0] != target {
				t.Fatalf("RunInTerminal = %v with runs %+v, want the command relayed", err, f.host.terminalRuns)
			}
			for _, rec := range f.log.logger.Records() {
				if rec.Level == dlog.LevelInfo && rec.Operation == opOpenInEditor &&
					rec.Message == "relayed a shell code block's command to the editor's terminal" &&
					rec.Context["characters"] == len("make -C proto all") {
					return
				}
			}
			t.Fatalf("records = %+v, want an INFO naming the command's length", f.log.logger.Records())
		})
	}
}

// TestNewRequiresTheConfigurationMonitor pins that verbs built with no
// Configuration Monitor are refused rather than answering clicks that report
// their gaps nowhere.
func TestNewRequiresTheConfigurationMonitor(t *testing.T) {
	// Arrange
	f := newFixture(t)

	// Act
	_, err := New(Deps{Instance: "i", DB: f.db, ColdGateAnswers: &f.gateAnswers})

	// Assert
	if err == nil || !strings.Contains(err.Error(), "the Configuration Monitor is required") {
		t.Fatalf("New = %v, want the Configuration Monitor required", err)
	}
}
