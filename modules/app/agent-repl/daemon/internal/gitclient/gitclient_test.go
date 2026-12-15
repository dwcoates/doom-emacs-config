package gitclient

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"syscall"
	"testing"
	"time"

	"agent-repld/internal/dlog"
	"agentrepl/logging/logsite"
)

// commitLine renders one line of commitFormat output.
func commitLine(sha, subject, author, at string) string {
	return strings.Join([]string{sha, subject, author, at}, fieldSep)
}

func TestNewRefusesAbsentLogSurfaces(t *testing.T) {
	// Arrange, Act.
	git, err := New(nil)

	// Assert.
	if err == nil {
		t.Fatalf("New(nil) = %v, want a refusal: a client that cannot log is not usable", git)
	}
}

// --- DefaultBranch ------------------------------------------------------

func TestDefaultBranchPrefersOriginHead(t *testing.T) {
	// Arrange: origin/HEAD STATES the answer, so it outranks every guess.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("origin/trunk\n", "symbolic-ref"))

	// Act.
	branch, err := git.DefaultBranch(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("DefaultBranch: %v", err)
	}
	if branch != "trunk" {
		t.Fatalf("DefaultBranch = %q, want %q with the remote stripped", branch, "trunk")
	}
}

func TestDefaultBranchConsultsNothingElseWhenOriginHeadAnswers(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("origin/trunk\n", "symbolic-ref"))

	// Act.
	if _, err := git.DefaultBranch(context.Background(), "/repo"); err != nil {
		t.Fatalf("DefaultBranch: %v", err)
	}

	// Assert.
	fake.assertNever("config")
	fake.assertNever("show-ref")
}

func TestDefaultBranchReadsOriginHeadForTheRightRef(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("origin/trunk\n", "symbolic-ref"))

	// Act.
	if _, err := git.DefaultBranch(context.Background(), "/repo"); err != nil {
		t.Fatalf("DefaultBranch: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "symbolic-ref", "--short", "refs/remotes/origin/HEAD")
}

func TestDefaultBranchAsksTheRemoteWhenOriginHeadIsUnset(t *testing.T) {
	// Arrange: no cached origin/HEAD; the remote names `staging`.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		fails(1, "fatal: ref refs/remotes/origin/HEAD is not a symbolic ref\n", "symbolic-ref", "--short"),
		ok("git@github.com:o/r.git\n", "remote", "get-url", "origin"),
		ok("ref: refs/heads/staging\tHEAD\nf467\tHEAD\n", "ls-remote"),
		ok("", "symbolic-ref", "refs/remotes/origin/HEAD"),
	)

	// Act.
	branch, err := git.DefaultBranch(context.Background(), "/repo")

	// Assert.
	if err != nil || branch != "staging" {
		t.Fatalf("DefaultBranch = (%q, %v), want staging from the remote", branch, err)
	}
	fake.assertSubject(2, "ls-remote", "--symref", "origin", "HEAD")
	fake.assertSubject(3, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/staging")
}

func TestDefaultBranchWithNoOriginIsTheMainWorktreesBranch(t *testing.T) {
	// Arrange: no origin remote; the main worktree is on `trunk`, a linked one
	// on `feature`.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		fails(1, "", "symbolic-ref"),
		fails(2, "error: No such remote 'origin'\n", "remote", "get-url", "origin"),
		ok("worktree /repo\nHEAD abc\nbranch refs/heads/trunk\n\nworktree /wt\nHEAD def\nbranch refs/heads/feature\n", "worktree", "list"),
	)

	// Act.
	branch, err := git.DefaultBranch(context.Background(), "/repo")

	// Assert.
	if err != nil || branch != "trunk" {
		t.Fatalf("DefaultBranch = (%q, %v), want the main worktree's trunk", branch, err)
	}
	fake.assertNever("ls-remote")
}

func TestDefaultBranchFails(t *testing.T) {
	tests := []struct {
		name     string
		fixtures []gitFixture
		wantOp   string
	}{
		{name: "a remote whose HEAD names no branch", fixtures: []gitFixture{
			fails(1, "", "symbolic-ref"),
			ok("", "remote", "get-url", "origin"),
			ok("f467\tHEAD\n", "ls-remote"),
		}, wantOp: "daemon.gitclient.default_branch"},
		{name: "a remote that cannot be reached", fixtures: []gitFixture{
			fails(1, "", "symbolic-ref"),
			ok("", "remote", "get-url", "origin"),
			fails(128, "fatal: unable to access\n", "ls-remote"),
		}, wantOp: "daemon.gitclient.default_branch"},
		{name: "a remote that refuses the repository", fixtures: []gitFixture{
			fails(1, "", "symbolic-ref"),
			ok("", "remote", "get-url", "origin"),
			fails(128, refusedStderr, "ls-remote"),
		}, wantOp: "daemon.gitclient.default_branch"},
		{name: "no origin and a detached main worktree", fixtures: []gitFixture{
			fails(1, "", "symbolic-ref"),
			fails(2, "", "remote", "get-url", "origin"),
			ok("worktree /repo\nHEAD abc\ndetached\n", "worktree", "list"),
		}, wantOp: "daemon.gitclient.default_branch"},
		{name: "a remote lookup git could not finish", fixtures: []gitFixture{
			fails(1, "", "symbolic-ref"),
			killedBy(syscall.SIGKILL, "remote", "get-url", "origin"),
		}, wantOp: "daemon.gitclient.default_branch"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			git, surfaces := newTestClient(t)
			newFakeGit(t, tt.fixtures...)

			// Act.
			branch, err := git.DefaultBranch(context.Background(), "/repo")

			// Assert.
			if err == nil {
				t.Fatalf("DefaultBranch = %q, want a loud failure", branch)
			}
			if _, found := recordFor(surfaces.records(), "error", tt.wantOp); !found {
				t.Fatalf("no ERROR record under %s", tt.wantOp)
			}
		})
	}
}

func TestRefreshPrimaryBranchRecordsWhatTheRemoteNames(t *testing.T) {
	// Arrange: a cached origin/HEAD naming master; the remote moved to staging.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		ok("", "remote", "get-url", "origin"),
		ok("ref: refs/heads/staging\tHEAD\nf467\tHEAD\n", "ls-remote"),
		ok("", "symbolic-ref", "refs/remotes/origin/HEAD"),
	)

	// Act.
	err := git.RefreshPrimaryBranch(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("RefreshPrimaryBranch: %v", err)
	}
	fake.assertSubject(2, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/staging")
}

func TestRefreshPrimaryBranchWithNoOriginAsksNothing(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, fails(2, "", "remote", "get-url", "origin"))

	// Act.
	err := git.RefreshPrimaryBranch(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("RefreshPrimaryBranch: %v", err)
	}
	fake.assertNever("ls-remote")
	fake.assertNever("symbolic-ref")
}

func TestRefreshPrimaryBranchSurfacesARemoteItCannotReach(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t,
		ok("", "remote", "get-url", "origin"),
		fails(128, "fatal: unable to access\n", "ls-remote"),
	)

	// Act.
	err := git.RefreshPrimaryBranch(context.Background(), "/repo")

	// Assert.
	if err == nil {
		t.Fatal("RefreshPrimaryBranch = nil, want the unreachable remote")
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.refresh_primary_branch"); !found {
		t.Fatal("no ERROR record of the unreachable remote")
	}
}

// refusedStderr is what GitHub's ssh answered for every ChessCom remote on
// 2026-12-02: a remote that answered and refused the repository.
const refusedStderr = "ERROR: Repository not found.\nfatal: Could not read from remote repository.\n\nPlease make sure you have the correct access rights\nand the repository exists.\n"

func TestRefreshPrimaryBranchAnswersARefusingRemoteUnrecorded(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	fake := newFakeGit(t,
		ok("", "remote", "get-url", "origin"),
		fails(128, refusedStderr, "ls-remote"),
	)

	// Act.
	err := git.RefreshPrimaryBranch(context.Background(), "/repo")

	// Assert.
	refused := (*RemoteRefused)(nil)
	if !errors.As(err, &refused) {
		t.Fatalf("RefreshPrimaryBranch = %v, want a *RemoteRefused", err)
	}
	if refused.Err.ExitCode != 128 || refused.Err.Stderr != refusedStderr {
		t.Fatalf("the refusal carries %+v, want git's exit and words", refused.Err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.refresh_primary_branch"); found {
		t.Fatal("the refusal was recorded at ERROR; its caller records it once")
	}
	fake.assertNever("symbolic-ref")
}

func TestRemoteRefusing(t *testing.T) {
	tests := []struct {
		name   string
		stderr string
		want   bool
	}{
		{name: "a repository the remote does not have", stderr: refusedStderr, want: true},
		{name: "a remote that could not be read", stderr: "fatal: Could not read from remote repository.\n", want: true},
		{name: "a remote the network cannot reach", stderr: "ssh: connect to host github.com port 22: Undefined error: 0\nfatal: Could not read from remote repository.\n", want: false},
		{name: "any other failure", stderr: "fatal: unable to access\n", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := remoteRefusing(tt.stderr)

			// Assert.
			if got != tt.want {
				t.Fatalf("remoteRefusing(%q) = %v, want %v", tt.stderr, got, tt.want)
			}
		})
	}
}

// --- BranchExists -------------------------------------------------------

func TestBranchExistsAnswersTrueForALocalBranch(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("", "show-ref"))

	// Act.
	got, err := git.BranchExists(context.Background(), "/repo", "flaky-login-test")

	// Assert.
	if err != nil {
		t.Fatalf("BranchExists: %v", err)
	}
	if !got {
		t.Fatal("BranchExists = false, want true for a branch show-ref verified")
	}
}

// TestBranchExistsAnswersFalseWithoutAnErrorRecord pins WHY this method exists
// beside ResolveRef: the naming call's collision probe asks about branches
// that are supposed not to exist, and an absent branch is the ANSWER it wants
// — never an error record an operator has to explain away.
func TestBranchExistsAnswersFalseWithoutAnErrorRecord(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(1, "", "show-ref"))

	// Act.
	got, err := git.BranchExists(context.Background(), "/repo", "not-a-branch")

	// Assert.
	if err != nil {
		t.Fatalf("BranchExists: %v", err)
	}
	if got {
		t.Fatal("BranchExists = true, want false for a branch show-ref did not verify")
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.branch_exists"); found {
		t.Fatal("an absent branch was recorded at ERROR; it is an ordinary answer")
	}
}

func TestBranchExistsVerifiesUnderRefsHeadsOnly(t *testing.T) {
	// Arrange: a TAG named the same must never be mistaken for the branch.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("", "show-ref"))

	// Act.
	if _, err := git.BranchExists(context.Background(), "/repo", "v1"); err != nil {
		t.Fatalf("BranchExists: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "show-ref", "--verify", "--quiet", "refs/heads/v1")
}

// --- RefExists ----------------------------------------------------------

// TestRefExistsAsksRevParseForAnyCommitRef pins that the probe is not confined
// to refs/heads: a remote-tracking target such as origin/master must be found.
func TestRefExistsAsksRevParseForAnyCommitRef(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("abc123\n", "rev-parse"))

	// Act.
	if _, err := git.RefExists(context.Background(), "/repo", "origin/master"); err != nil {
		t.Fatalf("RefExists: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "rev-parse", "--verify", "--quiet", "--end-of-options", "origin/master^{commit}")
}

func TestRefExistsAnswers(t *testing.T) {
	tests := []struct {
		name    string
		fixture gitFixture
		want    bool
	}{
		{name: "exit 0 is a ref naming a commit", fixture: ok("abc123\n", "rev-parse"), want: true},
		{name: "exit 1 is no such ref", fixture: fails(1, "", "rev-parse"), want: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, surfaces := newTestClient(t)
			newFakeGit(t, tc.fixture)

			// Act.
			got, err := git.RefExists(context.Background(), "/repo", "fix/parent")

			// Assert.
			if err != nil || got != tc.want {
				t.Fatalf("RefExists = %v, %v; want %v with no error", got, err, tc.want)
			}
			if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.ref_exists"); found {
				t.Fatal("an answer was recorded at ERROR; both exits are ordinary answers")
			}
		})
	}
}

func TestRefExistsThatCannotTellIsARecordedFailure(t *testing.T) {
	// Arrange: a broken repository is neither answer.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository\n", "rev-parse"))

	// Act.
	_, err := git.RefExists(context.Background(), "/repo", "fix/parent")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || failure.ExitCode != 128 {
		t.Fatalf("RefExists error = %v (%T), want git's own exit-128 failure", err, err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.ref_exists"); !found {
		t.Fatal("git failing to tell was not recorded at ERROR under daemon.gitclient.ref_exists")
	}
}

// --- yesNo --------------------------------------------------------------

func TestYesNoReadsTheExitCodeAsTheAnswer(t *testing.T) {
	tests := []struct {
		name    string
		fixture gitFixture
		want    bool
	}{
		{name: "exit 0 is yes", fixture: ok("", "probe"), want: true},
		{name: "exit 1 is no", fixture: fails(1, "", "probe"), want: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, surfaces := newTestClient(t)
			fake := newFakeGit(t, tc.fixture)

			// Act.
			got, err := git.(*client).yesNo(context.Background(), "daemon.gitclient.test_probe", "/repo", logsite.Msg("cannot tell"), "probe", "x")

			// Assert.
			if err != nil || got != tc.want {
				t.Fatalf("yesNo = %v, %v; want %v with no error", got, err, tc.want)
			}
			fake.assertSubject(0, "probe", "x")
			if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.test_probe"); found {
				t.Fatal("an answer was recorded at ERROR")
			}
		})
	}
}

func TestYesNoThatCannotTellFailsAndRecordsOnce(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: broken\n", "probe"))

	// Act.
	got, err := git.(*client).yesNo(context.Background(), "daemon.gitclient.test_probe", "/repo", logsite.Msg("cannot tell"), "probe", "x")

	// Assert.
	var failure *Error
	if got || !errors.As(err, &failure) || failure.ExitCode != 128 {
		t.Fatalf("yesNo = %v, %v (%T); want false and git's exit-128 failure", got, err, err)
	}
	errs := dlog.FilterRecords(surfaces.records(), dlog.RecordQuery{Level: "error", Operation: "daemon.gitclient.test_probe"})
	if len(errs) != 1 || errs[0].Message != "cannot tell" {
		t.Fatalf("want one ERROR record carrying the cannot-tell message, got %+v", errs)
	}
}

// TestEveryExitCodeProbeSharesYesNo pins that each exit-code probe goes
// through yesNo: an exit git uses for neither answer must surface as a
// recorded failure under the probe's own operation, never as yes or no.
func TestEveryExitCodeProbeSharesYesNo(t *testing.T) {
	probes := []struct {
		name      string
		operation string
		message   string
		call      func(Git) (bool, error)
	}{
		{name: "RefExists", operation: "daemon.gitclient.ref_exists", message: "git could not tell whether a ref names a commit",
			call: func(g Git) (bool, error) { return g.RefExists(context.Background(), "/repo", "fix/parent") }},
		{name: "IsAncestor", operation: "daemon.gitclient.is_ancestor", message: "git could not tell whether one commit is an ancestor of another",
			call: func(g Git) (bool, error) { return g.IsAncestor(context.Background(), "/repo", "feature", "abc123") }},
	}
	for _, tc := range probes {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, surfaces := newTestClient(t)
			newFakeGit(t, fails(2, "fatal: odd\n"))

			// Act.
			got, err := tc.call(git)

			// Assert.
			if got || err == nil {
				t.Fatalf("%s = %v, %v; want a failure for exit 2", tc.name, got, err)
			}
			errs := dlog.FilterRecords(surfaces.records(), dlog.RecordQuery{Level: "error", Operation: tc.operation})
			if len(errs) != 1 || errs[0].Message != tc.message {
				t.Fatalf("want one ERROR %s record %q, got %+v", tc.operation, tc.message, errs)
			}
		})
	}
}

// --- ListRefs -----------------------------------------------------------

func TestListRefs(t *testing.T) {
	cases := []struct {
		name string
		out  string
		want []string
	}{
		{name: "every ref under the prefix, one a line", out: "refs/agent-repl/expired/ws/a\nrefs/agent-repl/expired/ws/b\n",
			want: []string{"refs/agent-repl/expired/ws/a", "refs/agent-repl/expired/ws/b"}},
		{name: "no ref under the prefix is an empty answer", out: "", want: nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, _ := newTestClient(t)
			fake := newFakeGit(t, ok(tc.out, "for-each-ref"))

			// Act.
			got, err := git.ListRefs(context.Background(), "/repo", "refs/agent-repl/expired/ws/")

			// Assert.
			if err != nil {
				t.Fatalf("ListRefs: %v", err)
			}
			if !slices.Equal(got, tc.want) {
				t.Fatalf("ListRefs = %v, want %v", got, tc.want)
			}
			fake.assertSubject(0, "for-each-ref", "--format=%(refname)", "--sort=refname", "refs/agent-repl/expired/ws/")
		})
	}
}

func TestListRefsSurfacesAGitFailure(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository", "for-each-ref"))

	// Act.
	_, err := git.ListRefs(context.Background(), "/repo", "refs/agent-repl/expired/ws/")

	// Assert.
	if err == nil {
		t.Fatal("ListRefs = nil error, want git's failure")
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.list_refs"); !found {
		t.Fatal("the failed listing was not recorded at ERROR under its own operation")
	}
}

// --- RepositoryOf -------------------------------------------------------

func TestRepositoryOfAnswersTheMainWorktree(t *testing.T) {
	// Arrange: `worktree list --porcelain` lists the main worktree FIRST.
	git, _ := newTestClient(t)
	main := existingDir(t, "main")
	linked := existingDir(t, "linked")
	newFakeGit(t, ok("worktree "+main+"\nHEAD abc\n\nworktree "+linked+"\n", "worktree", "list"))

	// Act.
	got, inRepository, err := git.RepositoryOf(context.Background(), linked)

	// Assert.
	if err != nil {
		t.Fatalf("RepositoryOf: %v", err)
	}
	if !inRepository {
		t.Fatal("RepositoryOf = not in a repository, want the main worktree git listed first")
	}
	// The answer is CANONICALIZED, which on macOS resolves /var to /private/var.
	canonical, err := filepath.EvalSymlinks(main)
	if err != nil {
		t.Fatalf("EvalSymlinks(%s): %v", main, err)
	}
	if got != canonical {
		t.Fatalf("RepositoryOf = %q, want the first listed worktree %q", got, canonical)
	}
}

// TestRepositoryOfAnswersFalseWithoutAnErrorRecord pins WHY this method exists
// beside MainWorktree: a person picks the path, so "that is not in a
// repository" is the answer the question was asked to get -- never a fault an
// operator has to explain away.
func TestRepositoryOfAnswersFalseWithoutAnErrorRecord(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository\n", "worktree", "list"))

	// Act.
	got, inRepository, err := git.RepositoryOf(context.Background(), "/elsewhere")

	// Assert.
	if err != nil {
		t.Fatalf("RepositoryOf: %v", err)
	}
	if inRepository || got != "" {
		t.Fatalf("RepositoryOf = (%q, %v), want no repository", got, inRepository)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.repository_of"); found {
		t.Fatal("a path outside every repository was recorded at ERROR; it is an ordinary answer")
	}
}

// TestRepositoryOfAnswersFalseForABareRepository is the second shape of the
// same answer: git ran fine and named no worktree, so there is no directory to
// record as the repository's.
func TestRepositoryOfAnswersFalseForABareRepository(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok("", "worktree", "list"))

	// Act.
	_, inRepository, err := git.RepositoryOf(context.Background(), "/bare")

	// Assert.
	if err != nil {
		t.Fatalf("RepositoryOf: %v", err)
	}
	if inRepository {
		t.Fatal("RepositoryOf = in a repository, want false for a listing with no worktree")
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.repository_of"); found {
		t.Fatal("a bare repository was recorded at ERROR; it is an ordinary answer")
	}
}

func TestRepositoryOfAsksGitWithTheWorktreeListing(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	dir := existingDir(t, "repo")
	fake := newFakeGit(t, ok("worktree "+dir+"\n", "worktree", "list"))

	// Act.
	if _, _, err := git.RepositoryOf(context.Background(), dir); err != nil {
		t.Fatalf("RepositoryOf: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "list", "--porcelain")
}

// --- ResolveRef ---------------------------------------------------------

func TestResolveRefAnswersTheFullSha(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	const sha = "9f8e7d6c5b4a39281706f5e4d3c2b1a098765432"
	newFakeGit(t, ok(sha+"\n"))

	// Act.
	got, err := git.ResolveRef(context.Background(), "/repo", "main")

	// Assert.
	if err != nil {
		t.Fatalf("ResolveRef: %v", err)
	}
	if got != sha {
		t.Fatalf("ResolveRef = %q, want %q", got, sha)
	}
}

func TestResolveRefPeelsTheRefToACommit(t *testing.T) {
	// Arrange: without `^{commit}` an annotated tag resolves to the tag object
	// rather than to the commit the caller wants.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("deadbeef\n"))

	// Act.
	if _, err := git.ResolveRef(context.Background(), "/repo", "v1"); err != nil {
		t.Fatalf("ResolveRef: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "rev-parse", "--verify", "--end-of-options", "v1^{commit}")
}

// --- Worktrees ----------------------------------------------------------

func TestCreateWorktreeMakesTheBranchAndTheTreeInOneCommand(t *testing.T) {
	// Arrange: one command means there is no window in which the branch exists
	// without its tree.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.CreateWorktree(context.Background(), "/repo", "feature/one", "main", "/wt"); err != nil {
		t.Fatalf("CreateWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "add", "-b", "feature/one", "/wt", "main")
}

func TestCreateWorktreeFailurePropagatesTheGitEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: a branch named 'feature/one' already exists\n"))

	// Act.
	err := git.CreateWorktree(context.Background(), "/repo", "feature/one", "main", "/wt")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("CreateWorktree error = %v (%T), want a *gitclient.Error", err, err)
	}
	if !strings.Contains(failure.Stderr, "already exists") {
		t.Fatalf("Error.Stderr = %q, want git's own refusal", failure.Stderr)
	}
}

func TestCreateWorktreeReattachesTheDirectoryToItsLogSinks(t *testing.T) {
	// Arrange: a path an earlier removal detached belongs to the new workspace.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	if err := git.CreateWorktree(context.Background(), "/repo", "feature/one", "main", "/wt"); err != nil {
		t.Fatalf("CreateWorktree: %v", err)
	}

	// Assert.
	if got := strings.Join(surfaces.dirEvents, ","); got != "attach /wt" {
		t.Fatalf("log sink directory events = %q, want the new worktree attached", got)
	}
}

func TestCreateWorktreeThatFailsAttachesNothing(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: a branch named 'feature/one' already exists\n"))

	// Act.
	_ = git.CreateWorktree(context.Background(), "/repo", "feature/one", "main", "/wt")

	// Assert.
	if len(surfaces.dirEvents) != 0 {
		t.Fatalf("log sink directory events = %v, want none for a worktree that was never created", surfaces.dirEvents)
	}
}

func TestCreateWorktreeAttachFailureIsReturnedAndLogged(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	surfaces.dirFailure = errors.New("attach refused")
	newFakeGit(t, ok(""))

	// Act.
	err := git.CreateWorktree(context.Background(), "/repo", "feature/one", "main", "/wt")

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "attach refused") {
		t.Fatalf("CreateWorktree = %v, want the attach failure", err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.create_worktree"); !found {
		t.Fatal("the attach failure was not recorded at ERROR")
	}
}

func TestRestoreWorktreeChecksTheExistingBranchOutWithoutCreatingOne(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.RestoreWorktree(context.Background(), "/repo", "/wt", "feature/one"); err != nil {
		t.Fatalf("RestoreWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "add", "/wt", "feature/one")
}

func TestRestoreWorktreeFailurePropagatesTheGitEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: invalid reference: feature/one\n"))

	// Act.
	err := git.RestoreWorktree(context.Background(), "/repo", "/wt", "feature/one")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("RestoreWorktree error = %v (%T), want a *gitclient.Error", err, err)
	}
	if !strings.Contains(failure.Stderr, "invalid reference") {
		t.Fatalf("Error.Stderr = %q, want git's own refusal", failure.Stderr)
	}
}

func TestRestoreWorktreeReattachesTheDirectoryToItsLogSinks(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	if err := git.RestoreWorktree(context.Background(), "/repo", "/wt", "feature/one"); err != nil {
		t.Fatalf("RestoreWorktree: %v", err)
	}

	// Assert.
	if got := strings.Join(surfaces.dirEvents, ","); got != "attach /wt" {
		t.Fatalf("log sink directory events = %q, want the restored worktree attached", got)
	}
}

func TestRestoreWorktreeThatFailsAttachesNothing(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: invalid reference: feature/one\n"))

	// Act.
	_ = git.RestoreWorktree(context.Background(), "/repo", "/wt", "feature/one")

	// Assert.
	if len(surfaces.dirEvents) != 0 {
		t.Fatalf("log sink directory events = %v, want none for a worktree that was never restored", surfaces.dirEvents)
	}
}

func TestRestoreWorktreeAttachFailureIsReturnedAndLogged(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	surfaces.dirFailure = errors.New("attach refused")
	newFakeGit(t, ok(""))

	// Act.
	err := git.RestoreWorktree(context.Background(), "/repo", "/wt", "feature/one")

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "attach refused") {
		t.Fatalf("RestoreWorktree = %v, want the attach failure", err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.restore_worktree"); !found {
		t.Fatal("the attach failure was not recorded at ERROR")
	}
}

func TestUnregisterMissingWorktreeRemovesOnlyThatRegistration(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.UnregisterMissingWorktree(context.Background(), "/repo", "/wt"); err != nil {
		t.Fatalf("UnregisterMissingWorktree: %v", err)
	}

	// Assert: no --force (git must still refuse a locked one), and no prune.
	fake.assertSubject(0, "worktree", "remove", "/wt")
}

func TestUnregisterMissingWorktreeFailurePropagatesTheGitEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: cannot remove a locked working tree;\nuse 'remove -f -f' to override or unlock first\n"))

	// Act.
	err := git.UnregisterMissingWorktree(context.Background(), "/repo", "/wt")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "locked working tree") {
		t.Fatalf("UnregisterMissingWorktree error = %v, want git's own refusal as a *gitclient.Error", err)
	}
}

func TestAddDetachedWorktreeChecksTheCommitOutWithNoBranch(t *testing.T) {
	// Arrange: the merge queue's scratch tree names no branch.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.AddDetachedWorktree(context.Background(), "/repo", "/queue-tree", "abc123"); err != nil {
		t.Fatalf("AddDetachedWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "add", "--detach", "/queue-tree", "abc123")
}

func TestAddDetachedWorktreeFailurePropagatesTheGitEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: '/queue-tree' already exists\n"))

	// Act.
	err := git.AddDetachedWorktree(context.Background(), "/repo", "/queue-tree", "abc123")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "already exists") {
		t.Fatalf("AddDetachedWorktree error = %v (%T), want git's own refusal as a *gitclient.Error", err, err)
	}
}

func TestAddDetachedWorktreeAttachesNoLogSink(t *testing.T) {
	// Arrange: the scratch tree is no workspace, so no workspace sink is in it.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	if err := git.AddDetachedWorktree(context.Background(), "/repo", "/queue-tree", "abc123"); err != nil {
		t.Fatalf("AddDetachedWorktree: %v", err)
	}

	// Assert.
	if len(surfaces.dirEvents) != 0 {
		t.Fatalf("log sink directory events = %v, want none for the queue's scratch tree", surfaces.dirEvents)
	}
}

func TestFastForwardRefusesAnythingButAFastForward(t *testing.T) {
	// Arrange: --ff-only is what keeps an untested tree off the branch.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.FastForward(context.Background(), "/target", "abc123"); err != nil {
		t.Fatalf("FastForward: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "merge", "--ff-only", "abc123")
}

func TestFastForwardCarriesTheMergeQueueMarker(t *testing.T) {
	// Arrange: the marker is how the repository's hook knows the queue moved
	// master.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.FastForward(context.Background(), "/target", "abc123"); err != nil {
		t.Fatalf("FastForward: %v", err)
	}

	// Assert: exactly one binding, the queue's own.
	if got := envValues(fake.only().Env, MergeQueueMarker); len(got) != 1 || got[0] != MergeQueueMarker+"=1" {
		t.Fatalf("%s bindings = %v, want exactly [%s=1]", MergeQueueMarker, got, MergeQueueMarker)
	}
}

func TestFastForwardReplacesAnInheritedMergeQueueMarker(t *testing.T) {
	// Arrange: an inherited value is scrubbed, so the method's is the only one.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))
	t.Setenv(MergeQueueMarker, "stale")

	// Act.
	if err := git.FastForward(context.Background(), "/target", "abc123"); err != nil {
		t.Fatalf("FastForward: %v", err)
	}

	// Assert.
	if got := envValues(fake.only().Env, MergeQueueMarker); len(got) != 1 || got[0] != MergeQueueMarker+"=1" {
		t.Fatalf("%s bindings = %v, want exactly [%s=1]", MergeQueueMarker, got, MergeQueueMarker)
	}
}

func TestFastForwardNeverCarriesTheOwnerOverride(t *testing.T) {
	// Arrange: the daemon never acts as the owner.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))
	t.Setenv(OwnerOverride, "1")

	// Act.
	if err := git.FastForward(context.Background(), "/target", "abc123"); err != nil {
		t.Fatalf("FastForward: %v", err)
	}

	// Assert.
	if got := envValues(fake.only().Env, OwnerOverride); len(got) != 0 {
		t.Fatalf("the fast-forward carries %v; the owner override is never the daemon's", got)
	}
}

func TestFastForwardRunsInTheTargetCheckout(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.FastForward(context.Background(), "/target", "abc123"); err != nil {
		t.Fatalf("FastForward: %v", err)
	}

	// Assert.
	if got := fake.only().dashCDir(); got != "/target" {
		t.Fatalf("FastForward ran in %q, want the target checkout", got)
	}
}

func TestFastForwardRefusalPropagatesTheGitEvidence(t *testing.T) {
	// Arrange: a branch that moved is git's refusal, never a merge.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: Not possible to fast-forward, aborting.\n"))

	// Act.
	err := git.FastForward(context.Background(), "/target", "abc123")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "Not possible to fast-forward") {
		t.Fatalf("FastForward error = %v (%T), want git's own refusal as a *gitclient.Error", err, err)
	}
}

func TestAFastForwardGitThatDidNotFinishIsAnsweredAsItsFailure(t *testing.T) {
	tests := []struct {
		name      string
		cancelled bool
		git       func() gitFixture
		wantLevel string
		wantMsg   string
	}{
		{name: "git was killed by a signal", git: func() gitFixture { return killedBy(syscall.SIGKILL) }, wantLevel: "error", wantMsg: "git was killed by a signal"},
		{name: "the caller's context ended", cancelled: true, git: func() gitFixture { return ok("") }, wantLevel: "info", wantMsg: "git was cancelled before it finished"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			git, surfaces := newTestClient(t)
			newFakeGit(t, tt.git())
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			if tt.cancelled {
				cancel()
			}

			// Act.
			err := git.FastForward(ctx, "/target", "abc123")

			// Assert.
			if err == nil || IsCancelled(err) != tt.cancelled {
				t.Fatalf("FastForward error = %v, want a failure with cancelled=%v", err, tt.cancelled)
			}
			var got []string
			for _, r := range surfaces.records() {
				if r.Operation == "daemon.gitclient.fast_forward" {
					got = append(got, r.Level+": "+r.Message)
				}
			}
			if want := tt.wantLevel + ": " + tt.wantMsg; len(got) != 1 || got[0] != want {
				t.Fatalf("fast_forward records = %v, want exactly [%s]", got, want)
			}
		})
	}
}

const (
	trackedOverwrite   = "error: Your local changes to the following files would be overwritten by merge:\n\t.claude/skills/create-or-update-pr/SKILL.md\nPlease commit your changes or stash them before you merge.\nAborting\n"
	untrackedOverwrite = "error: The following untracked working tree files would be overwritten by merge:\n\tnew.go\nPlease move or remove them before you merge.\nAborting\n"
)

func TestFastForwardRefusedOverLocalChangesPropagatesTheGitEvidence(t *testing.T) {
	// Arrange: the main sync reads the paths from the refusal's stderr.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(1, trackedOverwrite))

	// Act.
	err := git.FastForward(context.Background(), "/target", "abc123")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || failure.ExitCode != 1 || failure.Stderr != trackedOverwrite {
		t.Fatalf("FastForward error = %v (%T), want git's own refusal as a *gitclient.Error", err, err)
	}
}

func TestFastForwardIsRecordedAtItsLevel(t *testing.T) {
	tests := []struct {
		name    string
		fixture gitFixture
		level   string
		message string
	}{
		{name: "a refusal over tracked local changes", fixture: fails(1, trackedOverwrite), level: "info",
			message: "git refused the fast-forward: local changes would be overwritten"},
		{name: "a refusal over untracked files", fixture: fails(1, untrackedOverwrite), level: "info",
			message: "git refused the fast-forward: local changes would be overwritten"},
		{name: "any other failure", fixture: fails(128, "fatal: Not possible to fast-forward, aborting.\n"), level: "error",
			message: "git exited nonzero"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			git, logs := newTestClient(t)
			newFakeGit(t, tt.fixture)

			// Act.
			_ = git.FastForward(context.Background(), "/target", "abc123")

			// Assert: the one record at its level, with the invocation's evidence.
			rec, ok := dlog.FindRecord(logs.records(), dlog.RecordQuery{Level: tt.level, Operation: "daemon.gitclient.fast_forward", Message: tt.message})
			if !ok {
				t.Fatalf("no %s record %q: %+v", tt.level, tt.message, logs.records())
			}
			if rec.Context["dir"] != "/target" || rec.Context["stderr"] == nil {
				t.Fatalf("record context %v lacks the invocation's evidence", rec.Context)
			}
			for _, r := range logs.records() {
				if r.Level != tt.level && (r.Level == "warn" || r.Level == "error") {
					t.Fatalf("also recorded %+v", r)
				}
			}
		})
	}
}

func TestASuccessfulFastForwardRecordsNothingAtWarnOrAbove(t *testing.T) {
	// Arrange.
	git, logs := newTestClient(t)
	newFakeGit(t, ok("Updating 50957cfb1b..3c64061248\n"))

	// Act.
	if err := git.FastForward(context.Background(), "/target", "abc123"); err != nil {
		t.Fatalf("FastForward: %v", err)
	}

	// Assert.
	for _, r := range logs.records() {
		if r.Level == "warn" || r.Level == "error" {
			t.Fatalf("a fast-forward recorded %+v", r)
		}
	}
}

func TestWouldOverwrite(t *testing.T) {
	tests := []struct {
		name   string
		stderr string
		want   bool
	}{
		{name: "tracked local changes", stderr: trackedOverwrite, want: true},
		{name: "untracked files", stderr: untrackedOverwrite, want: true},
		{name: "a branch that moved", stderr: "fatal: Not possible to fast-forward, aborting.\n", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := WouldOverwrite(tt.stderr)

			// Assert.
			if got != tt.want {
				t.Fatalf("WouldOverwrite = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestIsAncestorAsksMergeBase(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.IsAncestor(context.Background(), "/repo", "feature", "abc123"); err != nil {
		t.Fatalf("IsAncestor: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "merge-base", "--is-ancestor", "feature", "abc123")
}

func TestIsAncestorAnswers(t *testing.T) {
	tests := []struct {
		name    string
		fixture gitFixture
		want    bool
	}{
		{name: "exit 0 is an ancestor", fixture: ok(""), want: true},
		{name: "exit 1 is not an ancestor", fixture: fails(1, ""), want: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, _ := newTestClient(t)
			newFakeGit(t, tc.fixture)

			// Act.
			got, err := git.IsAncestor(context.Background(), "/repo", "feature", "abc123")

			// Assert.
			if err != nil || got != tc.want {
				t.Fatalf("IsAncestor = %v, %v; want %v with no error", got, err, tc.want)
			}
		})
	}
}

func TestIsAncestorThatCannotTellIsAFailure(t *testing.T) {
	// Arrange: an unknown ref is neither answer.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: Not a valid object name feature\n"))

	// Act.
	_, err := git.IsAncestor(context.Background(), "/repo", "feature", "abc123")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || failure.ExitCode != 128 {
		t.Fatalf("IsAncestor error = %v (%T), want git's own exit-128 failure", err, err)
	}
}

func TestRemoveWorktreeDetachesTheDirectoryBeforeGitRuns(t *testing.T) {
	// Arrange: a sink opened mid-removal must not re-create the directory.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t, movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: asideDir(worktreeDir)}, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir); err != nil {
		t.Fatalf("RemoveWorktree: %v", err)
	}

	// Assert.
	if got := strings.Join(surfaces.dirEvents, ","); got != "detach "+worktreeDir {
		t.Fatalf("log sink directory events = %q, want the worktree detached", got)
	}
}

func TestRemoveWorktreeDetachFailureRemovesNothing(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	surfaces.dirFailure = errors.New("detach refused")
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "detach refused") {
		t.Fatalf("RemoveWorktree = %v, want the detach failure", err)
	}
	fake.assertNever("worktree", "remove")
	fake.assertNever("worktree", "prune")
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.remove_worktree"); !found {
		t.Fatal("the detach failure was not recorded at ERROR")
	}
}

func TestRemoveWorktreeForcesTheRemovalThenPrunes(t *testing.T) {
	// Arrange: --force is what a tree parked mid-merge needs; the prune keeps
	// git's administrative record from outliving the directory.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t, movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: asideDir(worktreeDir)}, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir); err != nil {
		t.Fatalf("RemoveWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "move", worktreeDir, asideDir(worktreeDir))
	fake.assertSubject(1, "worktree", "remove", "--force", asideDir(worktreeDir))
	fake.assertSubject(2, "worktree", "prune")
}

func TestRemoveWorktreeRemovesNothingAtThePathAnEditorStillWritesTo(t *testing.T) {
	// Arrange: the editor's file sink re-creates `<worktree>/.claude/emacs`
	// whenever it logs for the workspace (doom, 2026-11-11), so the removal
	// must never delete under that path: it is empty when git is asked to
	// remove anything.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	if err := os.MkdirAll(filepath.Join(worktreeDir, ".claude", "emacs"), 0o755); err != nil {
		t.Fatalf("MkdirAll: %v", err)
	}
	newFakeGit(t,
		movedAside(worktreeDir),
		gitFixture{Match: []string{"worktree", "remove"}, Absent: worktreeDir, RemovePath: asideDir(worktreeDir)},
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if err != nil {
		t.Fatalf("RemoveWorktree = %v, want the tree removed with its own path already empty", err)
	}
}

func TestRemoveWorktreeRefusedMoveLeavesTheTreeWholeAndRemovesNothing(t *testing.T) {
	// Arrange: git will not move the tree aside, so nothing of it is removed.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t, fails(128, "fatal: 'wt' is a main working tree\n", "worktree", "move"), ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	present, _ := pathPresent(worktreeDir)
	var failure *Error
	if !errors.As(err, &failure) || !present {
		t.Fatalf("RemoveWorktree = %v, tree present = %v; want git's refusal and the tree whole at its path", err, present)
	}
	fake.assertNever("worktree", "remove")
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.remove_worktree"); !found {
		t.Fatal("the refused move was not recorded at ERROR")
	}
}

func TestRemoveWorktreeRemovesAStaleAsideCopyBeforeMovingTheTreeAside(t *testing.T) {
	// Arrange: an earlier removal moved a tree aside and failed to remove it,
	// so the aside copy is still the registered worktree, `.git` file and all.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	aside := asideDir(worktreeDir)
	if err := os.Mkdir(aside, 0o755); err != nil {
		t.Fatalf("Mkdir: %v", err)
	}
	if err := os.WriteFile(filepath.Join(aside, ".git"), []byte("gitdir: /repo/.git/worktrees/wt\n"), 0o644); err != nil {
		t.Fatalf("writing the aside copy's .git: %v", err)
	}
	fake := newFakeGit(t,
		movedAside(worktreeDir),
		gitFixture{Match: []string{"worktree", "remove"}, RemovePath: aside},
		ok("", "worktree", "prune"),
	)

	// Act.
	if err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir); err != nil {
		t.Fatalf("RemoveWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "remove", "--force", aside)
	fake.assertSubject(2, "worktree", "move", worktreeDir, aside)
}

func TestRemoveWorktreeFinishesAnAsideCopyWhoseTreeIsAlreadyGone(t *testing.T) {
	// Arrange: the tree left its path, and its aside copy is still there.
	git, _ := newTestClient(t)
	gone := filepath.Join(t.TempDir(), "wt")
	aside := asideDir(gone)
	if err := os.Mkdir(aside, 0o755); err != nil {
		t.Fatalf("Mkdir: %v", err)
	}
	newFakeGit(t, gitFixture{Match: []string{"worktree", "remove"}, RemovePath: aside}, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", gone)

	// Assert.
	if present, _ := pathPresent(aside); err != nil || present {
		t.Fatalf("RemoveWorktree = %v, aside present = %v; want the aside copy removed", err, present)
	}
}

func TestAsideDirIsAHiddenSiblingOfTheTree(t *testing.T) {
	// Arrange, Act.
	got := asideDir("/w/trees/feature/")

	// Assert.
	if got != "/w/trees/.feature.removing" {
		t.Fatalf("asideDir = %q, want the hidden sibling /w/trees/.feature.removing", got)
	}
}

func TestRemoveWorktreeIsANoOpForADirectoryAlreadyGone(t *testing.T) {
	// Arrange: the exact double teardown the old merge pipeline logged loud
	// failures for. git exits 128 for a tree that is not there, and a second
	// teardown is an ordinary event rather than a fault.
	git, _ := newTestClient(t)
	gone := filepath.Join(t.TempDir(), "already-gone")
	fake := newFakeGit(t, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", gone)

	// Assert.
	if err != nil {
		t.Fatalf("RemoveWorktree = %v, want a silent no-op", err)
	}
	fake.assertNever("worktree", "remove")
}

func TestRemoveWorktreePrunesEvenWhenTheDirectoryWasAlreadyGone(t *testing.T) {
	// Arrange: a stale registration is precisely what the prune exists to
	// retire, so skipping the removal must not skip the prune.
	git, _ := newTestClient(t)
	gone := filepath.Join(t.TempDir(), "already-gone")
	fake := newFakeGit(t, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveWorktree(context.Background(), "/repo", gone); err != nil {
		t.Fatalf("RemoveWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "prune")
}

func TestRemoveWorktreeLogsNoErrorForADirectoryAlreadyGone(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	gone := filepath.Join(t.TempDir(), "already-gone")
	newFakeGit(t, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveWorktree(context.Background(), "/repo", gone); err != nil {
		t.Fatalf("RemoveWorktree: %v", err)
	}

	// Assert.
	if record, found := recordFor(surfaces.records(), "error", "daemon.gitclient.remove_worktree"); found {
		t.Fatalf("removing an already-removed worktree logged an ERROR: %+v", record)
	}
}

func TestRemoveWorktreeAcceptsARefusalWhoseTreeIsGoneAnyway(t *testing.T) {
	// Arrange: git took the directory away and then reported a failure. THE
	// POSTCONDITION decides success, not the exit status of any one step.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t,
		movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: asideDir(worktreeDir), Stderr: "fatal: is not a working tree\n", Exit: 128},
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if err != nil {
		t.Fatalf("RemoveWorktree = %v, want success: the directory is gone, which is what was asked", err)
	}
}

func TestRemoveWorktreeFailsWhenTheTreeSurvives(t *testing.T) {
	// Arrange: git refused and the directory is still there. That is a real
	// failure and stays loud.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t,
		movedAside(worktreeDir),
		fails(128, "fatal: contains modified or untracked files\n", "worktree", "remove"),
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("RemoveWorktree error = %v (%T), want git's own refusal as a *gitclient.Error", err, err)
	}
}

func TestRemoveWorktreePruneFailurePropagates(t *testing.T) {
	// Arrange: a prune that fails leaves git's record inconsistent, which the
	// caller must hear about.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t,
		movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: asideDir(worktreeDir)},
		fails(1, "fatal: could not prune\n", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("RemoveWorktree error = %v (%T), want a *gitclient.Error", err, err)
	}
}

func TestNukeRemovesTheTreeBeforeDeletingTheBranch(t *testing.T) {
	// Arrange: git refuses to delete a branch a registered worktree has
	// checked out, so the order is forced.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t,
		movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: asideDir(worktreeDir)},
		ok("", "worktree", "prune"),
		ok("", "show-ref"),
		ok("", "branch", "-D"),
	)

	// Act.
	if err := git.Nuke(context.Background(), "/repo", worktreeDir, "feature/one"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert.
	fake.assertSubject(1, "worktree", "remove", "--force", asideDir(worktreeDir))
	fake.assertSubject(4, "branch", "-D", "feature/one")
}

func TestNukeForcesTheBranchDelete(t *testing.T) {
	// Arrange: an unmerged branch is exactly what a nuke is for, and a plain
	// `branch -d` would refuse it.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t,
		movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: asideDir(worktreeDir)},
		ok("", "worktree", "prune"),
		ok("", "show-ref"),
		ok("", "branch"),
	)

	// Act.
	if err := git.Nuke(context.Background(), "/repo", worktreeDir, "feature/one"); err != nil {
		t.Fatalf("Nuke: %v", err)
	}

	// Assert.
	call, found := fake.find("branch")
	if !found {
		t.Fatalf("no branch deletion was issued")
	}
	if !containsEntry(call.subject(), "-D") {
		t.Fatalf("the branch deletion was %v, want the forced -D", call.subject())
	}
}

func TestNukeIsANoOpForABranchAlreadyGone(t *testing.T) {
	// Arrange: the postcondition already holds, so there is nothing to do and
	// nothing to complain about.
	git, _ := newTestClient(t)
	gone := filepath.Join(t.TempDir(), "already-gone")
	fake := newFakeGit(t,
		ok("", "worktree", "prune"),
		fails(1, "", "show-ref"),
	)

	// Act.
	err := git.Nuke(context.Background(), "/repo", gone, "feature/one")

	// Assert.
	if err != nil {
		t.Fatalf("Nuke = %v, want a silent no-op", err)
	}
	fake.assertNever("branch")
}

func TestNukeStopsWhenTheWorktreeRemovalFails(t *testing.T) {
	// Arrange: deleting the branch while its tree is still registered would
	// leave the repository in a state neither the caller nor git expects.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t,
		movedAside(worktreeDir),
		fails(128, "fatal: contains modified or untracked files\n", "worktree", "remove"),
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.Nuke(context.Background(), "/repo", worktreeDir, "feature/one")

	// Assert.
	if err == nil {
		t.Fatalf("Nuke = nil, want the worktree removal's failure")
	}
	fake.assertNever("branch")
}

// --- Repository identity ------------------------------------------------

func TestCommonDirAbsolutizesARelativeAnswer(t *testing.T) {
	// Arrange: `rev-parse --git-common-dir` answers `.git` relatively for a
	// plain checkout, which is useless as an identity.
	git, _ := newTestClient(t)
	repoDir := existingDir(t, "repo")
	gitDir := filepath.Join(repoDir, ".git")
	if err := os.MkdirAll(gitDir, 0o755); err != nil {
		t.Fatalf("making %s: %v", gitDir, err)
	}
	newFakeGit(t, ok(".git\n"))

	// Act.
	common, err := git.CommonDir(context.Background(), repoDir)

	// Assert.
	if err != nil {
		t.Fatalf("CommonDir: %v", err)
	}
	if !filepath.IsAbs(common) {
		t.Fatalf("CommonDir = %q, want an absolute path", common)
	}
}

func TestCommonDirCanonicalizesSymlinks(t *testing.T) {
	// Arrange: the same repository reached through a symlink. On macOS the
	// /tmp -> /private/tmp link makes this the ordinary case, not an exotic
	// one, and an uncanonicalized answer would make one repository compare as
	// two.
	git, _ := newTestClient(t)
	target := existingDir(t, "real.git")
	link := filepath.Join(t.TempDir(), "linked.git")
	if err := os.Symlink(target, link); err != nil {
		t.Fatalf("symlink %s -> %s: %v", link, target, err)
	}
	newFakeGit(t, ok(link+"\n"))

	// Act.
	common, err := git.CommonDir(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("CommonDir: %v", err)
	}
	want, err := filepath.EvalSymlinks(target)
	if err != nil {
		t.Fatalf("EvalSymlinks(%q): %v", target, err)
	}
	if common != want {
		t.Fatalf("CommonDir = %q, want the canonicalized %q", common, want)
	}
}

func TestCommonDirFailsOnAPathThatCannotBeCanonicalized(t *testing.T) {
	// Arrange: an identity that cannot be resolved is not an identity, and
	// answering with the raw path would let two repositories compare equal by
	// accident.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(filepath.Join(t.TempDir(), "no-such-dir")+"\n"))

	// Act.
	_, err := git.CommonDir(context.Background(), "/repo")

	// Assert.
	if err == nil {
		t.Fatalf("CommonDir = nil error, want a failure for an unresolvable path")
	}
}

func TestCommonDirFailureIsLoggedAtError(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok(filepath.Join(t.TempDir(), "no-such-dir")+"\n"))

	// Act.
	_, _ = git.CommonDir(context.Background(), "/repo")

	// Assert.
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.common_dir"); !found {
		t.Fatalf("an uncanonicalizable common dir must be logged at ERROR")
	}
}

func TestMergeNoFFNeverFastForwards(t *testing.T) {
	// Arrange: --no-ff is the whole point. A fast-forward would leave neither
	// one commit to revert nor a second-parent range to read.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		ok("", "merge"),
		ok(commitLine("aaa", "merge feature", "Test Author", "2026-08-29T10:00:00Z")+"\n", "show"),
	)

	// Act.
	if _, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature"); err != nil {
		t.Fatalf("MergeNoFF: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature")
}

func TestMergeNoFFLandsTheMergeCommit(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t,
		ok("", "merge"),
		ok(commitLine("aaaabbbb", "merge feature", "Test Author", "2026-08-29T10:00:00Z")+"\n", "show"),
	)

	// Act.
	outcome, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature")

	// Assert.
	if err != nil {
		t.Fatalf("MergeNoFF: %v", err)
	}
	if outcome.Landed == nil || outcome.Landed.SHA != "aaaabbbb" {
		t.Fatalf("MergeOutcome = %+v, want the merge commit aaaabbbb", outcome)
	}
}

func TestMergeNoFFLandedCommitCarriesTheSubjectAndAuthor(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t,
		ok("", "merge"),
		ok(commitLine("aaaabbbb", "merge feature", "Test Author", "2026-08-29T10:00:00Z")+"\n", "show"),
	)

	// Act.
	outcome, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature")

	// Assert.
	if err != nil {
		t.Fatalf("MergeNoFF: %v", err)
	}
	if outcome.Landed.Subject != "merge feature" || outcome.Landed.Author != "Test Author" {
		t.Fatalf("Landed = %+v, want the scripted subject and author", *outcome.Landed)
	}
	if outcome.Landed.At.IsZero() {
		t.Fatalf("Landed.At is the zero instant; the author time is a fact git always has")
	}
}

func TestMergeNoFFConflictAnswersTheConflictedFiles(t *testing.T) {
	// Arrange: a conflict is an ANSWER, not a failure.
	git, _ := newTestClient(t)
	newFakeGit(t,
		fails(1, "CONFLICT (content): Merge conflict in shared.txt\n", "merge"),
		ok("shared.txt\x00", "diff"),
	)

	// Act.
	outcome, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature")

	// Assert.
	if err != nil {
		t.Fatalf("MergeNoFF = %v, want a Conflicted answer rather than an error", err)
	}
	if len(outcome.Conflicted) != 1 || outcome.Conflicted[0] != "shared.txt" {
		t.Fatalf("MergeOutcome.Conflicted = %v, want [shared.txt]", outcome.Conflicted)
	}
}

func TestMergeNoFFConflictLandsNothing(t *testing.T) {
	// Arrange: exactly one of Landed and Conflicted is set.
	git, _ := newTestClient(t)
	newFakeGit(t,
		fails(1, "CONFLICT\n", "merge"),
		ok("shared.txt\x00", "diff"),
	)

	// Act.
	outcome, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature")

	// Assert.
	if err != nil {
		t.Fatalf("MergeNoFF: %v", err)
	}
	if outcome.Landed != nil {
		t.Fatalf("MergeOutcome.Landed = %+v on a conflict, want nil", *outcome.Landed)
	}
}

func TestMergeNoFFNeverAbortsAConflictedMerge(t *testing.T) {
	// Arrange: the conflicted worktree IS the resolution flow's workbench. An
	// abort here would destroy the state the conflict agent is dispatched into.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		fails(1, "CONFLICT\n", "merge"),
		ok("shared.txt\x00", "diff"),
	)

	// Act.
	if _, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature"); err != nil {
		t.Fatalf("MergeNoFF: %v", err)
	}

	// Assert.
	fake.assertNever("merge", "--abort")
	fake.assertNever("reset")
	fake.assertNever("checkout")
}

func TestMergeNoFFConflictIsLoggedAtWarning(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t,
		fails(1, "CONFLICT\n", "merge"),
		ok("shared.txt\x00", "diff"),
	)

	// Act.
	if _, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature"); err != nil {
		t.Fatalf("MergeNoFF: %v", err)
	}

	// Assert.
	if _, found := recordFor(surfaces.records(), "warn", "daemon.gitclient.merge_no_ff"); !found {
		t.Fatalf("a conflicted merge was not logged at WARN: %+v", surfaces.records())
	}
}

func TestMergeNoFFFailsLoudlyWhenNoConflictsRemain(t *testing.T) {
	// Arrange: a nonzero exit that left no conflicted paths is a real failure
	// (an unknown branch, a dirty tree, unrelated histories), not a conflict.
	git, _ := newTestClient(t)
	newFakeGit(t,
		fails(128, "merge: no-such-branch - not something we can merge\n", "merge"),
		ok("", "diff"),
	)

	// Act.
	_, err := git.MergeNoFF(context.Background(), "/repo", "no-such-branch", "merge nothing")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("MergeNoFF error = %v (%T), want a *gitclient.Error", err, err)
	}
	if !strings.Contains(failure.Stderr, "not something we can merge") {
		t.Fatalf("Error.Stderr = %q, want git's own words", failure.Stderr)
	}
}

func TestMergeNoFFPropagatesAFailureReadingTheLandedCommit(t *testing.T) {
	// Arrange: the merge landed but its commit could not be read. Answering
	// Landed{nil} would hand the caller a merge with no commit to revert.
	git, _ := newTestClient(t)
	newFakeGit(t,
		ok("", "merge"),
		fails(128, "fatal: bad object HEAD\n", "show"),
	)

	// Act.
	_, err := git.MergeNoFF(context.Background(), "/repo", "feature", "merge feature")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("MergeNoFF error = %v (%T), want a *gitclient.Error", err, err)
	}
}

// --- ConflictedFiles / AbortMerge ---------------------------------------

func TestConflictedFilesAsksForUnmergedPathsOnly(t *testing.T) {
	// Arrange: `-z` keeps a path with unusual bytes raw instead of quoted, so
	// a resolution agent is handed a filename rather than an escaped string.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.ConflictedFiles(context.Background(), "/repo"); err != nil {
		t.Fatalf("ConflictedFiles: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "diff", "--name-only", "--diff-filter=U", "-z")
}

func TestConflictedFilesIsEmptyWhenGitPrintsNothing(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	conflicted, err := git.ConflictedFiles(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("ConflictedFiles: %v", err)
	}
	if len(conflicted) != 0 {
		t.Fatalf("ConflictedFiles = %v, want none", conflicted)
	}
}

func TestConflictedFilesSplitsOnTheNULSeparator(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("one.txt\x00two.txt\x00"))

	// Act.
	conflicted, err := git.ConflictedFiles(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("ConflictedFiles: %v", err)
	}
	if strings.Join(conflicted, ",") != "one.txt,two.txt" {
		t.Fatalf("ConflictedFiles = %v, want [one.txt two.txt]", conflicted)
	}
}

func TestAbortMergeAsksGitToAbort(t *testing.T) {
	// Arrange: the caller that decides to give up gets its own verb; the merge
	// never decides that for it.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.AbortMerge(context.Background(), "/repo"); err != nil {
		t.Fatalf("AbortMerge: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "merge", "--abort")
}

func TestAbortMergeFailurePropagates(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: There is no merge to abort\n"))

	// Act.
	err := git.AbortMerge(context.Background(), "/repo")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("AbortMerge error = %v (%T), want a *gitclient.Error", err, err)
	}
}

// --- Commit -------------------------------------------------------------

func TestCommitRecordsTheStagedIndexWithoutAnEditor(t *testing.T) {
	// Arrange: --no-edit keeps git from opening an editor on a merge's own
	// prepared message, and -m supplies the caller's.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	if _, err := git.Commit(context.Background(), "/repo", "resolve the conflict"); err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "commit", "--no-edit", "-m", "resolve the conflict")
}

func TestCommitReadsTheShaBackWithRevParse(t *testing.T) {
	// Arrange: commit's own chatter is porcelain, so the sha is read back.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	sha, err := git.Commit(context.Background(), "/repo", "resolve the conflict")
	if err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert.
	fake.assertSubject(1, "rev-parse", "HEAD")
	if sha != "aaaabbbbccccdddd" {
		t.Fatalf("Commit sha = %q, want the rev-parse answer", sha)
	}
}

func TestCommitSelectsTheDirectoryWithDashC(t *testing.T) {
	// Arrange: `-C dir` is the ONLY repository selector this client uses.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	if _, err := git.Commit(context.Background(), "/repo", "resolve the conflict"); err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert.
	if got := fake.call(0).dashCDir(); got != "/repo" {
		t.Fatalf("-C dir = %q, want /repo", got)
	}
}

func TestCommitScrubsTheInheritedRepositorySelectors(t *testing.T) {
	// Arrange: a leaked GIT_DIR is a real, previously-observed source of
	// bogus work-tree errors.
	t.Setenv("GIT_DIR", "/elsewhere/.git")
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	if _, err := git.Commit(context.Background(), "/repo", "resolve the conflict"); err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert.
	if got := envValues(fake.call(0).Env, "GIT_DIR"); len(got) != 0 {
		t.Fatalf("GIT_DIR reached the child as %v, want it scrubbed", got)
	}
}

func TestCommitFailureCarriesGitsEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(1, "error: Committing is not possible because you have unmerged files.\n"))

	// Act.
	_, err := git.Commit(context.Background(), "/repo", "resolve the conflict")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("Commit error = %v (%T), want a *gitclient.Error", err, err)
	}
	if !strings.Contains(failure.Stderr, "unmerged files") {
		t.Fatalf("Stderr = %q, want git's own words as evidence", failure.Stderr)
	}
}

func TestCommitFailsWhenTheShaCannotBeRead(t *testing.T) {
	// Arrange: the commit landed but the read-back did not; the caller is told
	// rather than handed an empty sha.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: bad revision 'HEAD'\n", "rev-parse"), ok(""))

	// Act.
	sha, err := git.Commit(context.Background(), "/repo", "resolve the conflict")

	// Assert.
	if err == nil || sha != "" {
		t.Fatalf("Commit = %q, %v; want a failure and no sha", sha, err)
	}
}

// --- RevertMerge --------------------------------------------------------

func TestRevertMergeUsesTheFirstParentAsMainline(t *testing.T) {
	// Arrange: a merge commit cannot be reverted without -m, and mainline 1 is
	// what "undo what the merge brought in, keep the target's own history"
	// means.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.RevertMerge(context.Background(), "/repo", "aaaabbbb"); err != nil {
		t.Fatalf("RevertMerge: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "revert", "-m", "1", "--no-edit", "aaaabbbb")
}

func TestRevertMergeFailurePropagates(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(1, "error: commit is a merge but no -m option was given\n"))

	// Act.
	err := git.RevertMerge(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("RevertMerge error = %v (%T), want a *gitclient.Error", err, err)
	}
}

// --- LandedRange --------------------------------------------------------

// --- CountCommits -------------------------------------------------------

func TestCountCommitsAsksForTheRangeCount(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("3\n"))

	// Act.
	if _, err := git.CountCommits(context.Background(), "/repo", "master", "feature"); err != nil {
		t.Fatalf("CountCommits: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "rev-list", "--count", "master..feature")
}

func TestCountCommitsAnswersGitsCount(t *testing.T) {
	tests := []struct {
		name   string
		output string
		want   uint32
	}{
		{name: "a count", output: "7\n", want: 7},
		{name: "zero", output: "0\n", want: 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, _ := newTestClient(t)
			newFakeGit(t, ok(tc.output))

			// Act.
			got, err := git.CountCommits(context.Background(), "/repo", "master", "feature")

			// Assert.
			if err != nil || got != tc.want {
				t.Fatalf("CountCommits = %d, %v; want %d with no error", got, err, tc.want)
			}
		})
	}
}

func TestCountCommitsRefusesAnUnreadableCount(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok("lots\n"))

	// Act.
	_, err := git.CountCommits(context.Background(), "/repo", "master", "feature")

	// Assert.
	if err == nil {
		t.Fatal("CountCommits answered a count git never gave")
	}
	record, ok := recordFor(surfaces.records(), "error", "daemon.gitclient.count_commits")
	if !ok || record.Context["output"] != "lots" || record.Context["tip"] != "feature" {
		t.Fatalf("daemon.gitclient.count_commits error record = %+v (found %v), want the output and the range", record, ok)
	}
}

func TestCountCommitsSurfacesGitsFailure(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: bad revision 'master..feature'\n"))

	// Act.
	_, err := git.CountCommits(context.Background(), "/repo", "master", "feature")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || failure.ExitCode != 128 {
		t.Fatalf("CountCommits error = %v (%T), want git's own exit-128 failure", err, err)
	}
}

func TestCountCommitsSurfacesAGitThatCouldNotFinish(t *testing.T) {
	// Arrange: git is killed before it answers.
	git, surfaces := newTestClient(t)
	newFakeGit(t, killedBy(syscall.SIGKILL, "rev-list"))

	// Act.
	_, err := git.CountCommits(context.Background(), "/repo", "master", "feature")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || failure.Signal != syscall.SIGKILL.String() {
		t.Fatalf("CountCommits error = %v (%T), want the killed git's failure", err, err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.count_commits"); !found {
		t.Fatal("no ERROR record under daemon.gitclient.count_commits")
	}
}

func TestCountCommitsLeavesGitsFailureToTheCallerToJudge(t *testing.T) {
	// Arrange: git fails as it does in a worktree a landing just removed.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository\n"))

	// Act.
	_, err := git.CountCommits(context.Background(), "/repo", "master", "feature")

	// Assert: the failure is answered, and not recorded here as an error.
	if err == nil {
		t.Fatal("CountCommits answered a count git failed to give")
	}
	if record, ok := recordFor(surfaces.records(), "error", "daemon.gitclient.count_commits"); ok {
		t.Fatalf("CountCommits recorded the failure as an error itself: %+v", record)
	}
}

func TestLandedRangeWalksTheSecondParentHistory(t *testing.T) {
	// Arrange: reading the range off the COMMIT means the answer survives the
	// source branch being deleted, moved or merged again later.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb"); err != nil {
		t.Fatalf("LandedRange: %v", err)
	}

	// Assert.
	subject := fake.call(0).subject()
	if subject[len(subject)-1] != "aaaabbbb^1..aaaabbbb^2" {
		t.Fatalf("LandedRange asked for %v, want the second-parent range", subject)
	}
}

func TestLandedRangeIsOldestFirst(t *testing.T) {
	// Arrange: the caller renders it as the story of what landed.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(
		commitLine("111", "feature one", "Test Author", "2026-08-29T10:00:00Z")+"\n"+
			commitLine("222", "feature two", "Test Author", "2026-08-29T10:05:00Z")+"\n"))

	// Act.
	landed, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if err != nil {
		t.Fatalf("LandedRange: %v", err)
	}
	if !containsEntry(fake.call(0).subject(), "--reverse") {
		t.Fatalf("LandedRange did not ask for --reverse: %v", fake.call(0).subject())
	}
	if len(landed) != 2 || landed[0].SHA != "111" || landed[1].SHA != "222" {
		t.Fatalf("LandedRange = %+v, want 111 then 222", landed)
	}
}

func TestLandedRangeCarriesEachCommitsSubjectAndAuthor(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(commitLine("111", "feature one", "Test Author", "2026-08-29T10:00:00Z")+"\n"))

	// Act.
	landed, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if err != nil {
		t.Fatalf("LandedRange: %v", err)
	}
	if len(landed) != 1 || landed[0].Subject != "feature one" || landed[0].Author != "Test Author" {
		t.Fatalf("LandedRange = %+v, want the scripted subject and author", landed)
	}
}

func TestLandedRangeKeepsASubjectContainingPunctuation(t *testing.T) {
	// Arrange: the field separator is ASCII unit separator precisely so a
	// subject full of colons, pipes and commas cannot fool the split.
	git, _ := newTestClient(t)
	const subject = "fix: a | b, c — everything"
	newFakeGit(t, ok(commitLine("111", subject, "Test Author", "2026-08-29T10:00:00Z")+"\n"))

	// Act.
	landed, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if err != nil {
		t.Fatalf("LandedRange: %v", err)
	}
	if len(landed) != 1 || landed[0].Subject != subject {
		t.Fatalf("LandedRange subject = %+v, want %q intact", landed, subject)
	}
}

func TestLandedRangeIsEmptyForAnEmptyRange(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	landed, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if err != nil {
		t.Fatalf("LandedRange: %v", err)
	}
	if len(landed) != 0 {
		t.Fatalf("LandedRange = %+v, want none", landed)
	}
}

func TestLandedRangeFailsOnACommitLineMissingAField(t *testing.T) {
	// Arrange: dropping the line would hand the caller a landed range that is
	// quietly short.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("111"+fieldSep+"feature one\n"))

	// Act.
	_, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if err == nil {
		t.Fatalf("LandedRange = nil error for an unreadable commit line, want a loud failure")
	}
}

func TestLandedRangeFailsOnAnUnreadableAuthorDate(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(commitLine("111", "feature one", "Test Author", "not-a-date")+"\n"))

	// Act.
	_, err := git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if err == nil {
		t.Fatalf("LandedRange = nil error for an unreadable author date, want a loud failure")
	}
}

func TestLandedRangeParseFailureIsLoggedAtError(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok("111"+fieldSep+"feature one\n"))

	// Act.
	_, _ = git.LandedRange(context.Background(), "/repo", "aaaabbbb")

	// Assert.
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.landed_range"); !found {
		t.Fatalf("an unparseable commit line must be logged at ERROR")
	}
}

// --- ChangedPaths -------------------------------------------------------

func TestChangedPathsPassesTheRangeSpecThrough(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.ChangedPaths(context.Background(), "/repo", "base..HEAD"); err != nil {
		t.Fatalf("ChangedPaths: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "diff", "--name-only", "-z", "base..HEAD")
}

func TestChangedPathsListsWhatTheRangeTouched(t *testing.T) {
	// Arrange: the rollout controller classifies subsystems from these paths.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("daemon/one.go\x00webapp/two.ts\x00"))

	// Act.
	paths, err := git.ChangedPaths(context.Background(), "/repo", "base..HEAD")

	// Assert.
	if err != nil {
		t.Fatalf("ChangedPaths: %v", err)
	}
	if strings.Join(paths, ",") != "daemon/one.go,webapp/two.ts" {
		t.Fatalf("ChangedPaths = %v, want [daemon/one.go webapp/two.ts]", paths)
	}
}

func TestChangedPathsIsEmptyForAnUnchangedRange(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	paths, err := git.ChangedPaths(context.Background(), "/repo", "head..head")

	// Assert.
	if err != nil {
		t.Fatalf("ChangedPaths: %v", err)
	}
	if len(paths) != 0 {
		t.Fatalf("ChangedPaths = %v, want none", paths)
	}
}

func TestChangedPathsKeepsAPathWithUnusualBytesUnquoted(t *testing.T) {
	// Arrange: without `-z` git hands back a quoted, escaped path that no
	// caller could open.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("naïve name.txt\x00"))

	// Act.
	paths, err := git.ChangedPaths(context.Background(), "/repo", "base..HEAD")

	// Assert.
	if err != nil {
		t.Fatalf("ChangedPaths: %v", err)
	}
	if len(paths) != 1 || paths[0] != "naïve name.txt" {
		t.Fatalf("ChangedPaths = %q, want the raw path %q", paths, "naïve name.txt")
	}
}

// --- IsClean / CurrentBranch -------------------------------------------

func TestIsCleanAsksForThePorcelainStatusWithoutOptionalLocks(t *testing.T) {
	// Arrange: a probe must not refresh and write the index, which would take
	// index.lock against the tree's user and bump the index's mtime.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.IsClean(context.Background(), "/repo"); err != nil {
		t.Fatalf("IsClean: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "--no-optional-locks", "status", "--porcelain")
}

func TestIsCleanIsTrueForAnEmptyStatus(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	clean, err := git.IsClean(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("IsClean: %v", err)
	}
	if !clean {
		t.Fatalf("IsClean = false for an empty status, want true")
	}
}

func TestIsCleanIsFalseForAModifiedFile(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(" M README.md\n"))

	// Act.
	clean, err := git.IsClean(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("IsClean: %v", err)
	}
	if clean {
		t.Fatalf("IsClean = true for a modified tracked file, want false")
	}
}

func TestIsCleanIsFalseForAnUntrackedFile(t *testing.T) {
	// Arrange: untracked content is content a merge or a teardown would either
	// lose or sweep in, so it counts as unclean.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("?? scratch.txt\n"))

	// Act.
	clean, err := git.IsClean(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("IsClean: %v", err)
	}
	if clean {
		t.Fatalf("IsClean = true with an untracked file present, want false")
	}
}

func TestCurrentBranchAnswersTheCheckedOutBranch(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("trunk\n"))

	// Act.
	branch, err := git.CurrentBranch(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("CurrentBranch: %v", err)
	}
	if branch != "trunk" {
		t.Fatalf("CurrentBranch = %q, want %q", branch, "trunk")
	}
}

func TestCurrentBranchIsEmptyForADetachedHead(t *testing.T) {
	// Arrange: a detached HEAD is a STATE, not a failure. The caller decides
	// whether it can proceed without a branch.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("HEAD\n"))

	// Act.
	branch, err := git.CurrentBranch(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("CurrentBranch on a detached HEAD = %v, want no error", err)
	}
	if branch != "" {
		t.Fatalf("CurrentBranch = %q, want the empty string for a detached HEAD", branch)
	}
}

func TestCurrentBranchFailurePropagates(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository\n"))

	// Act.
	_, err := git.CurrentBranch(context.Background(), "/repo")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("CurrentBranch error = %v (%T), want a *gitclient.Error", err, err)
	}
}

// --- RemoveCleanWorktree / PruneWorktrees --------------------------------

func TestRemoveCleanWorktreeNeverForces(t *testing.T) {
	// Arrange: git's own refusal of a dirty tree is the safety this removal
	// rests on, so --force must never reach it.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	fake := newFakeGit(t, gitFixture{Match: []string{"worktree", "remove"}, RemovePath: worktreeDir}, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir); err != nil {
		t.Fatalf("RemoveCleanWorktree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "remove", worktreeDir)
	fake.assertSubject(1, "worktree", "prune")
}

func TestRemoveCleanWorktreeDetachesTheDirectoryBeforeGitRuns(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t, gitFixture{Match: []string{"worktree", "remove"}, RemovePath: worktreeDir}, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir); err != nil {
		t.Fatalf("RemoveCleanWorktree: %v", err)
	}

	// Assert.
	if got := strings.Join(surfaces.dirEvents, ","); got != "detach "+worktreeDir {
		t.Fatalf("log sink directory events = %q, want only the detach", got)
	}
}

func TestRemoveCleanWorktreeRefusalReturnsGitsEvidence(t *testing.T) {
	// Arrange: the tree became dirty after the caller looked.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t,
		fails(128, "fatal: contains modified or untracked files, use --force to delete it\n", "worktree", "remove"),
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "modified or untracked") {
		t.Fatalf("RemoveCleanWorktree = %v, want git's refusal as a *gitclient.Error", err)
	}
}

func TestRemoveCleanWorktreeRefusalReattachesTheSurvivingTree(t *testing.T) {
	// Arrange: a tree git kept may still be somebody's workspace, whose sinks
	// must keep their canonical links.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t,
		fails(128, "fatal: contains modified or untracked files\n", "worktree", "remove"),
		ok("", "worktree", "prune"),
	)

	// Act.
	_ = git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if got := strings.Join(surfaces.dirEvents, ","); got != "detach "+worktreeDir+",attach "+worktreeDir {
		t.Fatalf("log sink directory events = %q, want the refused tree detached then re-attached", got)
	}
}

func TestRemoveCleanWorktreeReattachFailureIsReturnedAndLogged(t *testing.T) {
	// Arrange: the removal is refused and the tree's re-attach then fails.
	git, surfaces := newTestClient(t)
	surfaces.attachFailure = errors.New("attach refused")
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t,
		fails(128, "fatal: contains modified or untracked files\n", "worktree", "remove"),
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(err.Error(), "attach refused") {
		t.Fatalf("RemoveCleanWorktree = %v, want both the refusal and the attach failure", err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.remove_clean_worktree"); !found {
		t.Fatal("the attach failure was not recorded at ERROR")
	}
}

func TestAWorktreeLifecycleFailureIsRecordedAsTheWorkspaces(t *testing.T) {
	// The workspace's own sinks are detached around a creation or removal, so
	// each failure goes to the central sink; it must still name the workspace
	// it is about, or its records are read back with nobody's. A forced
	// removal names the workspace's own path even after moving it aside.
	cases := []struct {
		name      string
		operation string
		arrange   func(t *testing.T, s *testSurfaces, worktreeDir string)
		act       func(git Git, worktreeDir string) error
	}{
		{
			name:      "the detach is refused",
			operation: "daemon.gitclient.remove_worktree",
			arrange: func(t *testing.T, s *testSurfaces, _ string) {
				s.dirFailure = errors.New("detach refused")
				newFakeGit(t, ok("", "worktree", "prune"))
			},
			act: removeWorktreeOf,
		},
		{
			name:      "the move aside is refused",
			operation: "daemon.gitclient.remove_worktree",
			arrange: func(t *testing.T, _ *testSurfaces, _ string) {
				newFakeGit(t, fails(128, "fatal: refused\n", "worktree", "move"), ok("", "worktree", "prune"))
			},
			act: removeWorktreeOf,
		},
		{
			name:      "the tree survives its forced removal",
			operation: "daemon.gitclient.remove_worktree",
			arrange: func(t *testing.T, _ *testSurfaces, worktreeDir string) {
				newFakeGit(t, movedAside(worktreeDir), fails(1, "fatal: unable to remove worktree\n", "worktree", "remove"), ok("", "worktree", "prune"))
			},
			act: removeWorktreeOf,
		},
		{
			name:      "the tree is still present after a removal git reported done",
			operation: "daemon.gitclient.remove_worktree",
			arrange: func(t *testing.T, _ *testSurfaces, worktreeDir string) {
				newFakeGit(t, movedAside(worktreeDir), ok("", "worktree", "remove"), ok("", "worktree", "prune"))
			},
			act: removeWorktreeOf,
		},
		{
			name:      "a refused clean removal cannot re-attach the tree",
			operation: "daemon.gitclient.remove_clean_worktree",
			arrange: func(t *testing.T, s *testSurfaces, _ string) {
				s.attachFailure = errors.New("attach refused")
				newFakeGit(t, fails(128, "fatal: contains modified or untracked files\n", "worktree", "remove"), ok("", "worktree", "prune"))
			},
			act: func(git Git, worktreeDir string) error {
				return git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)
			},
		},
		{
			name:      "a new worktree cannot be attached",
			operation: "daemon.gitclient.create_worktree",
			arrange: func(t *testing.T, s *testSurfaces, _ string) {
				s.attachFailure = errors.New("attach refused")
				newFakeGit(t, ok("", "worktree", "add"))
			},
			act: func(git Git, worktreeDir string) error {
				return git.CreateWorktree(context.Background(), "/repo", "feature", "master", worktreeDir)
			},
		},
		{
			name:      "a restored worktree cannot be attached",
			operation: "daemon.gitclient.restore_worktree",
			arrange: func(t *testing.T, s *testSurfaces, _ string) {
				s.attachFailure = errors.New("attach refused")
				newFakeGit(t, ok("", "worktree", "add"))
			},
			act: func(git Git, worktreeDir string) error {
				return git.RestoreWorktree(context.Background(), "/repo", worktreeDir, "feature")
			},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, surfaces := newTestClient(t)
			worktreeDir := existingWorktreeDir(t, "wt")
			tc.arrange(t, surfaces, worktreeDir)

			// Act.
			err := tc.act(git, worktreeDir)

			// Assert.
			if err == nil {
				t.Fatal("the operation succeeded, want its failure")
			}
			var errors []dlog.Record
			for _, r := range surfaces.records() {
				if r.Level == "error" && r.Operation == tc.operation {
					errors = append(errors, r)
				}
			}
			if len(errors) == 0 {
				t.Fatalf("no ERROR record under %s", tc.operation)
			}
			for _, r := range errors {
				if got := r.Context[dlog.KeyWorkspaceDir]; got != worktreeDir {
					t.Fatalf("record %q names workspace_dir %v, want the workspace's own %s", r.Message, got, worktreeDir)
				}
			}
		})
	}
}

// removeWorktreeOf removes the worktree at worktreeDir of the repository /repo.
func removeWorktreeOf(git Git, worktreeDir string) error {
	return git.RemoveWorktree(context.Background(), "/repo", worktreeDir)
}

func TestRemoveCleanWorktreeSuccessReattachesNothing(t *testing.T) {
	// Arrange: a removed tree stays detached, so a late record cannot bring
	// it back.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	newFakeGit(t, gitFixture{Match: []string{"worktree", "remove"}, RemovePath: worktreeDir}, ok("", "worktree", "prune"))

	// Act.
	if err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir); err != nil {
		t.Fatalf("RemoveCleanWorktree: %v", err)
	}

	// Assert.
	for _, event := range surfaces.dirEvents {
		if strings.HasPrefix(event, "attach ") {
			t.Fatalf("log sink directory events = %v, want no re-attach after a removal", surfaces.dirEvents)
		}
	}
}

// logLinkSurvivor stages the tree a racing log sink leaves behind: WORKTREEDIR
// holds a tracked file, which the fake's `worktree remove` deletes, and the
// two links a sink re-made in `.claude/emacs`, naming targets outside the
// tree. It answers the targets and the fixture that removes the tracked file
// and then fails as git does on a directory that is not empty.
func logLinkSurvivor(t *testing.T, worktreeDir string) ([]string, gitFixture) {
	t.Helper()
	tracked := filepath.Join(worktreeDir, "tracked.txt")
	if err := os.WriteFile(tracked, []byte("content"), 0o644); err != nil {
		t.Fatalf("write %s: %v", tracked, err)
	}
	linkDir := filepath.Join(worktreeDir, ".claude", "emacs")
	if err := os.MkdirAll(linkDir, 0o755); err != nil {
		t.Fatalf("mkdir %s: %v", linkDir, err)
	}
	targets := t.TempDir()
	var named []string
	for _, name := range []string{"daemon.log", "daemon.warn.log"} {
		target := filepath.Join(targets, name)
		if err := os.WriteFile(target, []byte("log"), 0o644); err != nil {
			t.Fatalf("write %s: %v", target, err)
		}
		if err := os.Symlink(target, filepath.Join(linkDir, name)); err != nil {
			t.Fatalf("symlink %s: %v", name, err)
		}
		named = append(named, target)
	}
	// Git empties the tree's own entries, the `.git` file among them, before
	// the re-made links stop it.
	return named, gitFixture{
		Match:       []string{"worktree", "remove"},
		RemovePath:  tracked,
		RemovePaths: []string{filepath.Join(worktreeDir, ".git")},
		Stderr:      "error: failed to delete '" + worktreeDir + "': Directory not empty\n",
		Exit:        255,
	}
}

// chmodUntilCleanup sets DIR's mode to MODE and restores 0o755 when the test
// ends, before its temporary directories are removed.
func chmodUntilCleanup(t *testing.T, dir string, mode os.FileMode) {
	t.Helper()
	if err := os.Chmod(dir, mode); err != nil {
		t.Fatalf("chmod %s: %v", dir, err)
	}
	t.Cleanup(func() {
		if err := os.Chmod(dir, 0o755); err != nil {
			t.Errorf("restore the mode of %s: %v", dir, err)
		}
	})
}

func TestRemoveCleanWorktreeFinishesATreeWhoseOnlySurvivorsAreLogLinks(t *testing.T) {
	// Arrange: another process's log sink re-made its links while git emptied
	// the tree (2026-11-29, a successor daemon adopting the workspace at a
	// handover), so git ends "Directory not empty".
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	targets, removal := logLinkSurvivor(t, worktreeDir)
	fake := newFakeGit(t, removal, ok("", "worktree", "prune"))
	const operation = "daemon.gitclient.remove_clean_worktree"

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if err != nil {
		t.Fatalf("RemoveCleanWorktree = %v, want the removal to hold", err)
	}
	if present, _ := pathPresent(worktreeDir); present {
		t.Fatal("the tree is still present")
	}
	for _, target := range targets {
		if _, err := os.Stat(target); err != nil {
			t.Fatalf("the link's target %s went with it: %v", target, err)
		}
	}
	fake.assertSubject(1, "worktree", "prune")
	info, found := dlog.FindRecord(surfaces.records(), dlog.RecordQuery{
		Level: "info", Operation: operation,
		Message: "a runtime re-made its log links while git removed the tree; the links were removed and the removal holds",
	})
	if !found || info.Context["log_links"] != 2 || info.Context["worktree_dir"] != worktreeDir || info.Context["force"] != false ||
		!strings.Contains(fmt.Sprint(info.Context["cause"]), "Directory not empty") {
		t.Fatalf("INFO record = %+v (found %v), want log_links 2, the tree, force false and git's failure", info.Context, found)
	}
	if r, found := recordFor(surfaces.records(), "error", operation); found {
		t.Fatalf("an ERROR was recorded: %q", r.Message)
	}
}

func TestRemoveWorktreeFinishesAnAsideTreeWhoseOnlySurvivorsAreLogLinks(t *testing.T) {
	// Arrange: the forced removal's postcondition is the same one.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	aside := asideDir(worktreeDir)
	_, removal := logLinkSurvivor(t, worktreeDir)
	removal.RemovePath = filepath.Join(aside, "tracked.txt")
	removal.RemovePaths = []string{filepath.Join(aside, ".git")}
	newFakeGit(t, movedAside(worktreeDir), removal, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if present, _ := pathPresent(aside); err != nil || present {
		t.Fatalf("RemoveWorktree = %v, aside present = %v; want the aside tree removed", err, present)
	}
	info, found := recordFor(surfaces.records(), "info", "daemon.gitclient.remove_worktree")
	if !found || info.Context["log_links"] != 2 || info.Context["force"] != true {
		t.Fatalf("INFO record = %+v (found %v), want log_links 2 and force true", info.Context, found)
	}
}

func TestRemoveCleanWorktreeKeepsATreeThatSurvivesWithOtherContent(t *testing.T) {
	// Arrange: beside the links, the survivor holds a file nobody re-made.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	_, removal := logLinkSurvivor(t, worktreeDir)
	kept := filepath.Join(worktreeDir, "notes.txt")
	if err := os.WriteFile(kept, []byte("mine"), 0o644); err != nil {
		t.Fatalf("write %s: %v", kept, err)
	}
	newFakeGit(t, removal, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || failure.ExitCode != 255 {
		t.Fatalf("RemoveCleanWorktree = %v, want git's failure", err)
	}
	if _, err := os.Stat(kept); err != nil {
		t.Fatalf("the survivor's file is gone: %v", err)
	}
	if _, found := dlog.FindRecord(surfaces.records(), dlog.RecordQuery{
		Level: "error", Operation: "daemon.gitclient.remove_clean_worktree", Message: "the worktree survived `git worktree remove`",
	}); !found {
		t.Fatal("the survivor was not recorded at ERROR")
	}
}

func TestRemoveCleanWorktreeKeepsALogLinkSurvivorItCannotRemove(t *testing.T) {
	// Arrange: the links' directory is read-only, so they cannot be unlinked.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	_, removal := logLinkSurvivor(t, worktreeDir)
	chmodUntilCleanup(t, filepath.Join(worktreeDir, ".claude", "emacs"), 0o555)
	fake := newFakeGit(t, removal, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !errors.Is(err, fs.ErrPermission) {
		t.Fatalf("RemoveCleanWorktree = %v, want git's failure joined with the removal's", err)
	}
	if present, _ := pathPresent(worktreeDir); !present {
		t.Fatal("the tree is gone, want it kept")
	}
	fake.assertSubject(1, "worktree", "prune")
	if _, found := dlog.FindRecord(surfaces.records(), dlog.RecordQuery{
		Level: "error", Operation: "daemon.gitclient.remove_clean_worktree",
		Message: "the worktree git failed to remove holds only log links, and they could not be removed",
	}); !found {
		t.Fatal("the failed removal of the links was not recorded at ERROR")
	}
}

func TestRemoveCleanWorktreeJoinsAFailedPruneToAFailedLinkRemoval(t *testing.T) {
	// Arrange: the links cannot be removed, and the prune after them fails.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	_, removal := logLinkSurvivor(t, worktreeDir)
	chmodUntilCleanup(t, filepath.Join(worktreeDir, ".claude", "emacs"), 0o555)
	newFakeGit(t, removal, fails(128, "fatal: prune refused\n", "worktree", "prune"))

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if !errors.Is(err, fs.ErrPermission) || !strings.Contains(err.Error(), "prune refused") {
		t.Fatalf("RemoveCleanWorktree = %v, want the link removal's failure and the prune's", err)
	}
}

func TestRemoveCleanWorktreeKeepsASurvivorWhoseShapeCannotBeJudged(t *testing.T) {
	// Arrange: the links' directory cannot be listed.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	_, removal := logLinkSurvivor(t, worktreeDir)
	chmodUntilCleanup(t, filepath.Join(worktreeDir, ".claude", "emacs"), 0o000)
	newFakeGit(t, removal, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !errors.Is(err, fs.ErrPermission) {
		t.Fatalf("RemoveCleanWorktree = %v, want git's failure joined with the judgment's", err)
	}
	if present, _ := pathPresent(worktreeDir); !present {
		t.Fatal("the tree is gone, want it kept")
	}
	if _, found := dlog.FindRecord(surfaces.records(), dlog.RecordQuery{
		Level: "error", Operation: "daemon.gitclient.remove_clean_worktree",
		Message: "could not tell whether the worktree git failed to remove holds only log links; it is kept",
	}); !found {
		t.Fatal("the failed judgment was not recorded at ERROR")
	}
}

func TestRemoveCleanWorktreeReportsATreeReMadeAfterItsLinksWereRemoved(t *testing.T) {
	// Arrange: a sink re-makes the log directory once more, after the links
	// were removed and before the postcondition looks.
	git, surfaces := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	_, removal := logLinkSurvivor(t, worktreeDir)
	newFakeGit(t, removal, gitFixture{Match: []string{"worktree", "prune"}, MakeDir: filepath.Join(worktreeDir, ".claude", "emacs")})
	const operation = "daemon.gitclient.remove_clean_worktree"

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("RemoveCleanWorktree = %v, want git's failure", err)
	}
	if _, found := dlog.FindRecord(surfaces.records(), dlog.RecordQuery{
		Level: "error", Operation: operation, Message: "the worktree survived `git worktree remove`",
	}); !found {
		t.Fatal("the survivor was not recorded at ERROR")
	}
	if r, found := recordFor(surfaces.records(), "info", operation); found {
		t.Fatalf("the removal was recorded as holding: %q", r.Message)
	}
}

func TestPruneWorktreesRunsThePrune(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("", "worktree", "prune"))

	// Act.
	if err := git.PruneWorktrees(context.Background(), "/repo"); err != nil {
		t.Fatalf("PruneWorktrees: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "prune")
}

func TestPruneWorktreesFailureIsReturnedAndLogged(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(1, "fatal: could not prune\n", "worktree", "prune"))

	// Act.
	err := git.PruneWorktrees(context.Background(), "/repo")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("PruneWorktrees = %v, want a *gitclient.Error", err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.prune_worktrees"); !found {
		t.Fatal("the prune failure was not recorded at ERROR")
	}
}

// --- ListWorktrees -------------------------------------------------------

func TestListWorktreesAsksForTheNULSeparatedPorcelain(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("worktree /repo\x00HEAD aaaa\x00branch refs/heads/main\x00\x00", "worktree", "list"))

	// Act.
	if _, err := git.ListWorktrees(context.Background(), "/repo"); err != nil {
		t.Fatalf("ListWorktrees: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "worktree", "list", "--porcelain", "-z")
}

func TestListWorktreesReadsEveryAttribute(t *testing.T) {
	cases := []struct {
		name   string
		record string
		want   Worktree
	}{
		{"branch", "worktree /wt\x00HEAD aaaa\x00branch refs/heads/feat/x\x00\x00",
			Worktree{Dir: "/wt", Head: "aaaa", Branch: "feat/x"}},
		{"detached", "worktree /wt\x00HEAD aaaa\x00detached\x00\x00",
			Worktree{Dir: "/wt", Head: "aaaa", Detached: true}},
		{"bare", "worktree /repo.git\x00bare\x00\x00",
			Worktree{Dir: "/repo.git", Bare: true}},
		{"locked with a reason", "worktree /wt\x00HEAD aaaa\x00branch refs/heads/x\x00locked on a usb stick\x00\x00",
			Worktree{Dir: "/wt", Head: "aaaa", Branch: "x", Locked: true, LockedReason: "on a usb stick"}},
		{"locked without a reason", "worktree /wt\x00HEAD aaaa\x00branch refs/heads/x\x00locked\x00\x00",
			Worktree{Dir: "/wt", Head: "aaaa", Branch: "x", Locked: true}},
		{"prunable", "worktree /wt\x00HEAD aaaa\x00branch refs/heads/x\x00prunable gitdir file points to non-existent location\x00\x00",
			Worktree{Dir: "/wt", Head: "aaaa", Branch: "x", Prunable: true, PrunableReason: "gitdir file points to non-existent location"}},
		{"a path with spaces", "worktree /a dir/wt\x00HEAD aaaa\x00branch refs/heads/x\x00\x00",
			Worktree{Dir: "/a dir/wt", Head: "aaaa", Branch: "x"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			git, _ := newTestClient(t)
			newFakeGit(t, ok(tc.record, "worktree", "list"))

			// Act.
			got, err := git.ListWorktrees(context.Background(), "/repo")

			// Assert.
			if err != nil {
				t.Fatalf("ListWorktrees: %v", err)
			}
			if len(got) != 1 || !reflect.DeepEqual(got[0], tc.want) {
				t.Fatalf("ListWorktrees = %+v, want [%+v]", got, tc.want)
			}
		})
	}
}

func TestListWorktreesKeepsGitsOrderMainFirst(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("worktree /repo\x00HEAD aaaa\x00branch refs/heads/main\x00\x00"+
		"worktree /wt\x00HEAD bbbb\x00branch refs/heads/x\x00\x00", "worktree", "list"))

	// Act.
	got, err := git.ListWorktrees(context.Background(), "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("ListWorktrees: %v", err)
	}
	if len(got) != 2 || got[0].Dir != "/repo" || got[1].Dir != "/wt" {
		t.Fatalf("ListWorktrees = %+v, want /repo then /wt", got)
	}
}

func TestListWorktreesRefusesAnUnknownAttribute(t *testing.T) {
	// Arrange: a newer git stating something new about a tree must not be
	// read as a tree with nothing to say.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok("worktree /wt\x00HEAD aaaa\x00frozen\x00\x00", "worktree", "list"))

	// Act.
	_, err := git.ListWorktrees(context.Background(), "/repo")

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "frozen") {
		t.Fatalf("ListWorktrees = %v, want a refusal naming the unknown attribute", err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.list_worktrees"); !found {
		t.Fatal("the unreadable listing was not recorded at ERROR")
	}
}

func TestListWorktreesRefusesAnUnterminatedRecord(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("worktree /wt\x00HEAD aaaa", "worktree", "list"))

	// Act.
	_, err := git.ListWorktrees(context.Background(), "/repo")

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "not terminated") {
		t.Fatalf("ListWorktrees = %v, want a refusal of the truncated record", err)
	}
}

func TestListWorktreesFailurePropagates(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository\n", "worktree", "list"))

	// Act.
	_, err := git.ListWorktrees(context.Background(), "/repo")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("ListWorktrees = %v, want a *gitclient.Error", err)
	}
}

// --- AdminDir / CommitterTime / TreeOf -----------------------------------

func TestAdminDirAsksTheWorktreeForItsAbsoluteGitDir(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("/repo/.git/worktrees/wt\n", "rev-parse"))

	// Act.
	got, err := git.AdminDir(context.Background(), "/wt")

	// Assert.
	if err != nil || got != "/repo/.git/worktrees/wt" {
		t.Fatalf("AdminDir = (%q, %v), want the per-worktree git dir", got, err)
	}
	if call := fake.only(); call.dashCDir() != "/wt" || !reflect.DeepEqual(call.subject(), []string{"rev-parse", "--absolute-git-dir"}) {
		t.Fatalf("AdminDir ran %v in %s, want rev-parse --absolute-git-dir in the worktree", call.subject(), call.dashCDir())
	}
}

func TestCommitterTimeReadsTheCommitterDate(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("2026-09-01T10:00:00+02:00\n", "show"))

	// Act.
	got, err := git.CommitterTime(context.Background(), "/repo", "abc")

	// Assert.
	if err != nil || !got.Equal(time.Date(2026, 9, 1, 8, 0, 0, 0, time.UTC)) {
		t.Fatalf("CommitterTime = (%v, %v), want 2026-09-01T08:00Z", got, err)
	}
	fake.assertSubject(0, "show", "--no-patch", "--format=%cI", "abc")
}

func TestCommitterTimeRefusesAnUnreadableDate(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, ok("yesterday\n", "show"))

	// Act.
	_, err := git.CommitterTime(context.Background(), "/repo", "abc")

	// Assert.
	if err == nil {
		t.Fatal("CommitterTime = nil error for an unreadable date, want a refusal")
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.committer_time"); !found {
		t.Fatal("the unreadable date was not recorded at ERROR")
	}
}

func TestTreeOfPeelsTheRefToItsTree(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("tttt\n", "rev-parse"))

	// Act.
	got, err := git.TreeOf(context.Background(), "/repo", "abc")

	// Assert.
	if err != nil || got != "tttt" {
		t.Fatalf("TreeOf = (%q, %v), want tttt", got, err)
	}
	fake.assertSubject(0, "rev-parse", "--verify", "--end-of-options", "abc^{tree}")
}

// --- MergeTree -----------------------------------------------------------

func TestMergeTreeWritesTheTreeWithoutMessages(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("tttt\n", "merge-tree"))

	// Act.
	if _, err := git.MergeTree(context.Background(), "/repo", "base", "other"); err != nil {
		t.Fatalf("MergeTree: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "merge-tree", "--write-tree", "--no-messages", "base", "other")
}

func TestMergeTreeAnswersACleanMergesTree(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("tttt\n", "merge-tree"))

	// Act.
	got, err := git.MergeTree(context.Background(), "/repo", "base", "other")

	// Assert.
	if err != nil || got != (MergeTreeOutcome{Tree: "tttt"}) {
		t.Fatalf("MergeTree = (%+v, %v), want the clean tree", got, err)
	}
}

func TestMergeTreeAnswersAConflictAsAnOutcome(t *testing.T) {
	// Arrange: exit 1 is git's "the merge would conflict", an answer.
	git, surfaces := newTestClient(t)
	newFakeGit(t, gitFixture{Match: []string{"merge-tree"}, Stdout: "cccc\n100644 aaaa 1\tf.txt\n", Exit: 1})

	// Act.
	got, err := git.MergeTree(context.Background(), "/repo", "base", "other")

	// Assert.
	if err != nil || got != (MergeTreeOutcome{Tree: "cccc", Conflicted: true}) {
		t.Fatalf("MergeTree = (%+v, %v), want the conflicted outcome", got, err)
	}
	if record, found := recordFor(surfaces.records(), "error", "daemon.gitclient.merge_tree"); found {
		t.Fatalf("a conflict was recorded at ERROR: %+v", record)
	}
}

func TestMergeTreeFailsOnAnyOtherExit(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: unknown option `write-tree'\n", "merge-tree"))

	// Act.
	_, err := git.MergeTree(context.Background(), "/repo", "base", "other")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("MergeTree = %v, want a *gitclient.Error", err)
	}
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.merge_tree"); !found {
		t.Fatal("the failure was not recorded at ERROR")
	}
}

func TestMergeTreeFailsWhenNoTreeIsPrinted(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("", "merge-tree"))

	// Act.
	_, err := git.MergeTree(context.Background(), "/repo", "base", "other")

	// Assert.
	if err == nil {
		t.Fatal("MergeTree = nil error with no tree printed, want a refusal")
	}
}

// --- DeleteBranchAt ------------------------------------------------------

func TestDeleteBranchAtComparesAndDeletes(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("", "update-ref"))

	// Act.
	if err := git.DeleteBranchAt(context.Background(), "/repo", "feat/x", "aaaa"); err != nil {
		t.Fatalf("DeleteBranchAt: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "update-ref", "-d", "refs/heads/feat/x", "aaaa")
}

func TestDeleteBranchAtMovedBranchIsARefusal(t *testing.T) {
	// Arrange: a commit landed on the branch after the caller judged it.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: cannot lock ref 'refs/heads/feat/x': is at bbbb but expected aaaa\n", "update-ref"))

	// Act.
	err := git.DeleteBranchAt(context.Background(), "/repo", "feat/x", "aaaa")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "expected aaaa") {
		t.Fatalf("DeleteBranchAt = %v, want git's refusal", err)
	}
}
func TestRecordCommitRunsTheCommitThenReadsHeadBack(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	sha, err := git.(*client).recordCommit(context.Background(), "op", "/repo", "commit", "-m", "x")

	// Assert.
	if err != nil {
		t.Fatalf("recordCommit: %v", err)
	}
	fake.assertSubject(0, "commit", "-m", "x")
	fake.assertSubject(1, "rev-parse", "HEAD")
	if sha != "aaaabbbbccccdddd" {
		t.Fatalf("recordCommit sha = %q, want the rev-parse answer", sha)
	}
}

func TestRecordCommitNeverReadsHeadAfterAFailedCommit(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, fails(1, "nothing to commit\n"))

	// Act.
	_, err := git.(*client).recordCommit(context.Background(), "op", "/repo", "commit", "-m", "x")

	// Assert.
	if err == nil {
		t.Fatalf("recordCommit = nil error, want the commit's failure")
	}
	fake.assertNever("rev-parse")
}

func TestStatusEmptyWithNoPathspecProbesTheWholeTree(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.(*client).statusEmpty(context.Background(), "op", "/repo"); err != nil {
		t.Fatalf("statusEmpty: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "--no-optional-locks", "status", "--porcelain")
}

func TestStatusEmptyIsFalseForAnyListedEntry(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(" M a.go\n"))

	// Act.
	clean, err := git.(*client).statusEmpty(context.Background(), "op", "/repo")

	// Assert.
	if err != nil {
		t.Fatalf("statusEmpty: %v", err)
	}
	if clean {
		t.Fatalf("statusEmpty = true for a listed entry, want false")
	}
}

func TestCommitSharesTheRecordCommitShape(t *testing.T) {
	// Arrange: Commit's argv is recordCommit's — the commit, then the
	// read-back — so a hand-rolled divergent commit path fails here.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	if _, err := git.Commit(context.Background(), "/repo", "m"); err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert.
	if n := len(fake.calls()); n != 2 {
		t.Fatalf("Commit issued %d gits, want the commit and its read-back", n)
	}
	fake.assertSubject(1, "rev-parse", "HEAD")
}

func TestIsCleanSharesTheStatusEmptyShape(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.IsClean(context.Background(), "/repo"); err != nil {
		t.Fatalf("IsClean: %v", err)
	}

	// Assert: the whole-tree probe, with no pathspec separator.
	fake.assertSubject(0, "--no-optional-locks", "status", "--porcelain")
}

func TestPathCleanProbesOnlyThePath(t *testing.T) {
	// Arrange: the probe is narrowed by a pathspec after `--`, so a path that
	// reads like a flag can never be taken for one.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if _, err := git.PathClean(context.Background(), "/repo", "/repo/prompts/a.md"); err != nil {
		t.Fatalf("PathClean: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "--no-optional-locks", "status", "--porcelain", "--", "/repo/prompts/a.md")
}

func TestPathCleanIsTrueForAnEmptyStatus(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(""))

	// Act.
	clean, err := git.PathClean(context.Background(), "/repo", "/repo/a.md")

	// Assert.
	if err != nil || !clean {
		t.Fatalf("PathClean = (%v, %v), want (true, nil)", clean, err)
	}
}

func TestPathCleanIsFalseForAModifiedPath(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok(" M a.md\n"))

	// Act.
	clean, err := git.PathClean(context.Background(), "/repo", "/repo/a.md")

	// Assert.
	if err != nil || clean {
		t.Fatalf("PathClean = (%v, %v), want (false, nil)", clean, err)
	}
}

func TestPathCleanIsFalseForAnUntrackedPath(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, ok("?? a.md\n"))

	// Act.
	clean, err := git.PathClean(context.Background(), "/repo", "/repo/a.md")

	// Assert.
	if err != nil || clean {
		t.Fatalf("PathClean = (%v, %v), want (false, nil)", clean, err)
	}
}

func TestPathCleanFailureCarriesGitsEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: not a git repository\n"))

	// Act.
	_, err := git.PathClean(context.Background(), "/repo", "/repo/a.md")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "not a git repository") {
		t.Fatalf("PathClean error = %v, want a *gitclient.Error with git's words", err)
	}
}

func TestCommitPathCommitsOnlyThePath(t *testing.T) {
	// Arrange: `--only` commits the path through a temporary index, so
	// nothing else staged rides along.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	if _, err := git.CommitPath(context.Background(), "/repo", "/repo/a.md", "update a"); err != nil {
		t.Fatalf("CommitPath: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "commit", "--only", "-m", "update a", "--", "/repo/a.md")
}

func TestCommitPathAnswersTheReadBackSha(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	sha, err := git.CommitPath(context.Background(), "/repo", "/repo/a.md", "update a")

	// Assert.
	if err != nil {
		t.Fatalf("CommitPath: %v", err)
	}
	fake.assertSubject(1, "rev-parse", "HEAD")
	if sha != "aaaabbbbccccdddd" {
		t.Fatalf("CommitPath sha = %q, want the rev-parse answer", sha)
	}
}

func TestCommitPathFailureCarriesGitsEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(1, "[merge-queue] REFUSED: master moves only through the agent-repl merge queue.\n"))

	// Act.
	_, err := git.CommitPath(context.Background(), "/repo", "/repo/a.md", "update a")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "REFUSED") {
		t.Fatalf("CommitPath error = %v, want a *gitclient.Error with git's words", err)
	}
}

// --- PreserveWorktree ----------------------------------------------------

func TestPreserveWorktreeSnapshotsThroughAPrivateIndexThenCreatesTheRef(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		ok("", "read-tree"),
		ok("", "add"),
		ok("tttt\n", "write-tree"),
		ok("ssss\n", "commit-tree"),
		ok("", "update-ref"),
	)

	// Act.
	sha, err := git.PreserveWorktree(context.Background(), "/repo", "/wt", "refs/agent-repl/reaped/wt/x", "reaped")

	// Assert.
	if err != nil || sha != "ssss" {
		t.Fatalf("PreserveWorktree = (%q, %v), want the snapshot commit", sha, err)
	}
	fake.assertSubject(0, "read-tree", "HEAD")
	fake.assertSubject(1, "add", "--all")
	fake.assertSubject(2, "write-tree")
	fake.assertSubject(3, "commit-tree", "tttt", "-p", "HEAD", "-m", "reaped")
	fake.assertSubject(4, "update-ref", "-m", "reaped", "refs/agent-repl/reaped/wt/x", "ssss", "")
	if dir := fake.call(4).dashCDir(); dir != "/repo" {
		t.Fatalf("update-ref ran in %s, want the repository", dir)
	}
}

func TestPreserveWorktreeStagesOnlyIntoThePrivateIndex(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	fake := newFakeGit(t,
		ok("", "read-tree"), ok("", "add"), ok("tttt\n", "write-tree"),
		ok("ssss\n", "commit-tree"), ok("", "update-ref"),
	)

	// Act.
	if _, err := git.PreserveWorktree(context.Background(), "/repo", "/wt", "refs/agent-repl/reaped/wt/x", "reaped"); err != nil {
		t.Fatalf("PreserveWorktree: %v", err)
	}

	// Assert: the three index-writing steps share one private index, which
	// is gone afterwards; the commit and the ref carry none.
	first := envValues(fake.call(0).Env, "GIT_INDEX_FILE")
	if len(first) != 1 {
		t.Fatalf("read-tree carried GIT_INDEX_FILE %v, want exactly one private index", first)
	}
	for n := 1; n <= 2; n++ {
		if got := envValues(fake.call(n).Env, "GIT_INDEX_FILE"); !reflect.DeepEqual(got, first) {
			t.Fatalf("call %d carried GIT_INDEX_FILE %v, want %v", n, got, first)
		}
	}
	for n := 3; n <= 4; n++ {
		if got := envValues(fake.call(n).Env, "GIT_INDEX_FILE"); len(got) != 0 {
			t.Fatalf("call %d carried GIT_INDEX_FILE %v, want none", n, got)
		}
	}
	scratch := filepath.Dir(strings.TrimPrefix(first[0], "GIT_INDEX_FILE="))
	if _, err := os.Stat(scratch); !os.IsNotExist(err) {
		t.Fatalf("the private index's directory %s survived (%v)", scratch, err)
	}
}

func TestPreserveWorktreeFailingStepCreatesNoRef(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	fake := newFakeGit(t,
		ok("", "read-tree"),
		fails(128, "fatal: unable to index file\n", "add"),
	)

	// Act.
	_, err := git.PreserveWorktree(context.Background(), "/repo", "/wt", "refs/agent-repl/reaped/wt/x", "reaped")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("PreserveWorktree = %v, want git's failure", err)
	}
	fake.assertNever("commit-tree")
	fake.assertNever("update-ref")
	if _, found := recordFor(surfaces.records(), "error", "daemon.gitclient.preserve_worktree"); !found {
		t.Fatal("the failed step was not recorded at ERROR")
	}
}

func TestPreserveWorktreeExistingRefIsARefusal(t *testing.T) {
	// Arrange: an earlier preservation already holds the ref.
	git, _ := newTestClient(t)
	newFakeGit(t,
		ok("", "read-tree"), ok("", "add"), ok("tttt\n", "write-tree"), ok("ssss\n", "commit-tree"),
		fails(128, "fatal: update_ref failed for ref 'refs/agent-repl/reaped/wt/x': reference already exists\n", "update-ref"),
	)

	// Act.
	_, err := git.PreserveWorktree(context.Background(), "/repo", "/wt", "refs/agent-repl/reaped/wt/x", "reaped")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) || !strings.Contains(failure.Stderr, "already exists") {
		t.Fatalf("PreserveWorktree = %v, want git's refusal", err)
	}
}

func TestPreserveWorktreeWithoutAPrivateIndexRunsNoGit(t *testing.T) {
	// Arrange: no temp directory can be made.
	git, surfaces := newTestClient(t)
	fake := newFakeGit(t)
	t.Setenv("TMPDIR", filepath.Join(t.TempDir(), "missing"))

	// Act.
	_, err := git.PreserveWorktree(context.Background(), "/repo", "/wt", "refs/agent-repl/reaped/wt/x", "reaped")

	// Assert.
	if err == nil {
		t.Fatal("PreserveWorktree = nil error without a private index, want a refusal")
	}
	if calls := fake.calls(); len(calls) != 0 {
		t.Fatalf("git ran %v without a private index", subjects(calls))
	}
	record, found := recordFor(surfaces.records(), "error", "daemon.gitclient.preserve_worktree")
	if !found || record.Context["worktree_dir"] != "/wt" || record.Context["ref"] != "refs/agent-repl/reaped/wt/x" {
		t.Fatalf("the refusal record = %v (found %v), want the worktree and ref", record, found)
	}
}

func TestFormattedRecordsAnswersNoRecordsForEmptyOutput(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)

	// Act.
	got, err := git.(*client).formattedRecords("op", "/repo", "\n", 2, nil)

	// Assert.
	if err != nil || got != nil {
		t.Fatalf("formattedRecords = %v, %v; want no records", got, err)
	}
}

func TestFormattedRecordsSplitsEveryLineIntoItsFields(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	out := strings.Join([]string{"a", "b"}, fieldSep) + "\n" + strings.Join([]string{"c", "d"}, fieldSep) + "\n"

	// Act.
	got, err := git.(*client).formattedRecords("op", "/repo", out, 2, nil)

	// Assert.
	if want := [][]string{{"a", "b"}, {"c", "d"}}; err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("formattedRecords = %v, %v; want %v", got, err, want)
	}
}

func TestFormattedRecordsRefusesALineWithAnotherFieldCount(t *testing.T) {
	// Arrange.
	git, surfaces := newTestClient(t)
	out := strings.Join([]string{"a", "b"}, fieldSep) + "\n" + "c\n"

	// Act.
	got, err := git.(*client).formattedRecords("op", "/repo", out, 2, dlog.Context{"tip": "t"})

	// Assert.
	if err == nil || got != nil || !strings.Contains(err.Error(), `unreadable commit line "c" in /repo`) {
		t.Fatalf("formattedRecords = %v, %v; want a refusal naming the line", got, err)
	}
	record, logged := recordFor(surfaces.records(), "error", "op")
	if !logged || record.Context["line"] != "c" || record.Context["fields"] != 1 || record.Context["dir"] != "/repo" || record.Context["tip"] != "t" {
		t.Fatalf("refusal record = %+v (logged %v), want an ERROR carrying the line, its field count, the dir and the caller's context", record, logged)
	}
}

func TestInitMakesTheSelectedDirectoryARepository(t *testing.T) {
	// Arrange: `-C dir` selects the directory, so the repository is made
	// exactly there.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok(""))

	// Act.
	if err := git.Init(context.Background(), "/projects/fresh"); err != nil {
		t.Fatalf("Init: %v", err)
	}

	// Assert.
	fake.assertSubject(0, "init")
	if got := fake.call(0).dashCDir(); got != "/projects/fresh" {
		t.Fatalf("-C dir = %q, want /projects/fresh", got)
	}
}

func TestInitFailureCarriesGitsEvidence(t *testing.T) {
	// Arrange.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "fatal: cannot mkdir .git: Permission denied\n"))

	// Act.
	err := git.Init(context.Background(), "/projects/fresh")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("Init error = %v (%T), want a *gitclient.Error", err, err)
	}
	if !strings.Contains(failure.Stderr, "Permission denied") {
		t.Fatalf("Stderr = %q, want git's own words as evidence", failure.Stderr)
	}
}

func TestCommitEmptyAllowsACommitWithNoChange(t *testing.T) {
	// Arrange: a new repository's index holds nothing, so the commit must be
	// allowed to be empty.
	git, _ := newTestClient(t)
	fake := newFakeGit(t, ok("aaaabbbbccccdddd", "rev-parse"), ok(""))

	// Act.
	sha, err := git.CommitEmpty(context.Background(), "/projects/fresh", "Initial commit")

	// Assert.
	if err != nil {
		t.Fatalf("CommitEmpty: %v", err)
	}
	fake.assertSubject(0, "commit", "--allow-empty", "-m", "Initial commit")
	fake.assertSubject(1, "rev-parse", "HEAD")
	if sha != "aaaabbbbccccdddd" {
		t.Fatalf("CommitEmpty sha = %q, want the rev-parse answer", sha)
	}
}

func TestCommitEmptyFailureCarriesGitsEvidence(t *testing.T) {
	// Arrange: a git with no identity configured refuses the commit.
	git, _ := newTestClient(t)
	newFakeGit(t, fails(128, "Author identity unknown\n"))

	// Act.
	_, err := git.CommitEmpty(context.Background(), "/projects/fresh", "Initial commit")

	// Assert.
	var failure *Error
	if !errors.As(err, &failure) {
		t.Fatalf("CommitEmpty error = %v (%T), want a *gitclient.Error", err, err)
	}
	if !strings.Contains(failure.Stderr, "Author identity unknown") {
		t.Fatalf("Stderr = %q, want git's own words as evidence", failure.Stderr)
	}
}

func TestRegisteredWorktreeReadsTheGitFile(t *testing.T) {
	// Arrange.
	cases := []struct {
		name string
		dir  string
		want bool
	}{
		{name: "a linked worktree holds a .git file", dir: existingWorktreeDir(t, "wt"), want: true},
		{name: "an orphan directory holds none", dir: existingDir(t, "orphan"), want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got, err := registeredWorktree(tc.dir)

			// Assert.
			if err != nil {
				t.Fatalf("registeredWorktree: %v", err)
			}
			if got != tc.want {
				t.Fatalf("registeredWorktree(%s) = %v, want %v", tc.dir, got, tc.want)
			}
		})
	}
}

func TestRemoveWorktreeRemovesADirectoryGitDoesNotRegister(t *testing.T) {
	// Arrange: the directory is on disk with content but holds no .git file,
	// so git registers no worktree there and would refuse both the move and
	// the remove (doom, 2026-12-14: the purge of offline-dispatch-queue-2
	// failed on every daemon boot). The forced removal takes it away itself
	// and asks git for nothing but the prune.
	git, surfaces := newTestClient(t)
	orphan := existingDir(t, "orphan")
	if err := os.WriteFile(filepath.Join(orphan, "CLAUDE.md"), []byte("left behind\n"), 0o644); err != nil {
		t.Fatalf("writing content: %v", err)
	}
	fake := newFakeGit(t, ok("", "worktree", "prune"))

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", orphan)

	// Assert.
	if err != nil {
		t.Fatalf("RemoveWorktree = %v, want success", err)
	}
	for _, path := range []string{orphan, asideDir(orphan)} {
		if present, _ := pathPresent(path); present {
			t.Fatalf("%s is still present after the removal", path)
		}
	}
	fake.assertNever("worktree", "move")
	fake.assertNever("worktree", "remove")
	fake.assertSubject(0, "worktree", "prune")
	if record, found := recordFor(surfaces.records(), "error", "daemon.gitclient.remove_worktree"); found {
		t.Fatalf("removing an unregistered directory logged an ERROR: %+v", record)
	}
	for _, message := range []string{
		"the directory is no worktree git registers; it is moved aside as a plain directory",
		"the directory is no worktree git registers; it is removed as a plain directory",
	} {
		if _, found := dlog.FindRecord(surfaces.records(), dlog.RecordQuery{Level: "info", Operation: "daemon.gitclient.remove_worktree", Message: message}); !found {
			t.Fatalf("no INFO record %q among %+v", message, surfaces.records())
		}
	}
}

func TestRemoveWorktreeRemovesAnOrphanAsideCopyAnEarlierRemovalLeft(t *testing.T) {
	// Arrange: an earlier removal moved a tree aside and lost its registration
	// before removing it. The aside copy holds no .git file, so it is removed
	// as a plain directory before the tree is moved aside.
	git, _ := newTestClient(t)
	worktreeDir := existingWorktreeDir(t, "wt")
	aside := asideDir(worktreeDir)
	if err := os.MkdirAll(filepath.Join(aside, "modules"), 0o755); err != nil {
		t.Fatalf("making the stale aside copy: %v", err)
	}
	fake := newFakeGit(t,
		movedAside(worktreeDir), gitFixture{Match: []string{"worktree", "remove"}, RemovePath: aside},
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveWorktree(context.Background(), "/repo", worktreeDir)

	// Assert.
	if err != nil {
		t.Fatalf("RemoveWorktree = %v, want success", err)
	}
	if present, _ := pathPresent(aside); present {
		t.Fatalf("the aside copy %s is still present", aside)
	}
	fake.assertSubject(0, "worktree", "prune")
	fake.assertSubject(1, "worktree", "move", worktreeDir, aside)
}

func TestRemoveCleanWorktreeLeavesADirectoryGitDoesNotRegister(t *testing.T) {
	// Arrange: the clean removal's premise is that git judges the tree, so an
	// unregistered directory still goes to git, whose refusal keeps it.
	git, _ := newTestClient(t)
	orphan := existingDir(t, "orphan")
	if err := os.WriteFile(filepath.Join(orphan, "CLAUDE.md"), []byte("left behind\n"), 0o644); err != nil {
		t.Fatalf("writing content: %v", err)
	}
	newFakeGit(t,
		fails(128, "fatal: '/x' is not a working tree\n", "worktree", "remove"),
		ok("", "worktree", "prune"),
	)

	// Act.
	err := git.RemoveCleanWorktree(context.Background(), "/repo", orphan)

	// Assert.
	if err == nil {
		t.Fatal("RemoveCleanWorktree succeeded, want git's refusal")
	}
	if present, _ := pathPresent(orphan); !present {
		t.Fatalf("the clean removal deleted %s, which only git may judge", orphan)
	}
}
