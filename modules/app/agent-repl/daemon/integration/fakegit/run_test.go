package fakegit

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// world builds a one-repository fixture rooted at a real directory, because the
// worktree commands have filesystem effects the daemon reads back.
func world(t *testing.T) (*State, *Repo, string) {
	t.Helper()
	dir := filepath.Join(t.TempDir(), "repo")
	if err := os.MkdirAll(filepath.Join(dir, ".git"), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	s := NewState()
	repo := &Repo{
		Dir:           dir,
		CommonDir:     filepath.Join(Canon(dir), ".git"),
		DefaultBranch: "main",
		BranchHeads:   map[string]string{},
		Worktrees:     []*Worktree{{Dir: dir, Branch: "main"}},
	}
	repo.AddBranch("main", "")
	s.Repos = append(s.Repos, repo)
	c := s.AddCommit(repo, "main", "add README.md", nil, []string{"README.md"})
	repo.Worktrees[0].Head = c.SHA
	return s, repo, dir
}

func TestRunRefusesADirectoryThatIsNotAFakeRepository(t *testing.T) {
	// Arrange.
	s, _, _ := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", t.TempDir(), "status", "--porcelain"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "not a git repository") {
		t.Fatalf("git in an unregistered directory = %+v, want a loud 128", got)
	}
}

func TestRunRefusesACommandWithNoFixture(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "push", "origin"})

	// Assert.
	if got.Exit == 0 || !strings.Contains(got.Stderr, "no fixture") {
		t.Fatalf("`git push` = %+v, want a loud refusal", got)
	}
}

func TestRunRecordsEveryInvocation(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	Run(s, "/tmp", []string{"-C", dir, "status", "--porcelain"})

	// Assert.
	if len(s.Calls) != 1 || s.Calls[0].Cwd != "/tmp" {
		t.Fatalf("recorded calls = %+v, want the one invocation with its cwd", s.Calls)
	}
}

func TestRunRecordsWhatAnAnsweredCommandPrinted(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	Run(s, "/tmp", []string{"-C", dir, "rev-parse", "--show-toplevel"})

	// Assert.
	if len(s.Calls) != 1 {
		t.Fatalf("recorded calls = %+v, want one", s.Calls)
	}
	if got, want := s.Calls[0].Stdout, Canon(dir)+"\n"; got != want {
		t.Fatalf("recorded stdout = %q, want %q", got, want)
	}
	if s.Calls[0].Exit != 0 {
		t.Fatalf("recorded exit = %d, want 0", s.Calls[0].Exit)
	}
}

func TestRunRecordsWhyARefusedCommandFailed(t *testing.T) {
	// Arrange.
	s, _, _ := world(t)
	absent := t.TempDir()

	// Act.
	Run(s, "/tmp", []string{"-C", absent, "rev-parse", "--show-toplevel"})

	// Assert.
	if len(s.Calls) != 1 {
		t.Fatalf("recorded calls = %+v, want one", s.Calls)
	}
	if s.Calls[0].Exit != 128 || !strings.Contains(s.Calls[0].Stderr, "not a git repository") {
		t.Fatalf("recorded answer = exit %d stderr %q, want a loud 128",
			s.Calls[0].Exit, s.Calls[0].Stderr)
	}
}

func TestClipRecordedBoundsAnAnswerTooLongToKeep(t *testing.T) {
	// Arrange.
	long := strings.Repeat("x", recordedOutputLimit+1)

	// Act.
	got := clipRecorded(long)

	// Assert.
	if want := strings.Repeat("x", recordedOutputLimit) + "...(clipped)"; got != want {
		t.Fatalf("clipRecorded of an over-long answer = %q, want it clipped at %d with the marker",
			got, recordedOutputLimit)
	}
}

func TestClipRecordedKeepsAnAnswerThatFits(t *testing.T) {
	// Arrange.
	short := strings.Repeat("x", recordedOutputLimit)

	// Act.
	got := clipRecorded(short)

	// Assert.
	if got != short {
		t.Fatalf("clipRecorded of an answer at the limit = %d bytes, want it kept whole", len(got))
	}
}

func TestSymbolicRefIsUnsetWithoutAnOriginHead(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "symbolic-ref", "--short", "refs/remotes/origin/HEAD"})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("symbolic-ref = %+v, want the unset answer", got)
	}
}

func TestSymbolicRefAnswersTheScriptedOriginHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.OriginHead = "origin/trunk"

	// Act.
	got := Run(s, "/", []string{"-C", dir, "symbolic-ref", "--short", "refs/remotes/origin/HEAD"})

	// Assert.
	if got.Exit != 0 || strings.TrimSpace(got.Stdout) != "origin/trunk" {
		t.Fatalf("symbolic-ref = %+v, want origin/trunk", got)
	}
}

func TestSymbolicRefRecordsTheOriginHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/staging"})

	// Assert.
	if got.Exit != 0 || repo.OriginHead != "origin/staging" {
		t.Fatalf("symbolic-ref = %+v, origin head %q; want origin/staging recorded", got, repo.OriginHead)
	}
}

func TestRemoteGetURL(t *testing.T) {
	tests := []struct {
		name     string
		origin   bool
		wantExit int
	}{
		{name: "a repository with an origin", origin: true},
		{name: "a repository with none", wantExit: 2},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			s, repo, dir := world(t)
			if tt.origin {
				repo.RemoteHeads = map[string]string{}
			}

			// Act.
			got := Run(s, "/", []string{"-C", dir, "remote", "get-url", "origin"})

			// Assert.
			if got.Exit != tt.wantExit {
				t.Fatalf("remote get-url = %+v, want exit %d", got, tt.wantExit)
			}
		})
	}
}

func TestLsRemoteNamesOriginsPrimaryBranch(t *testing.T) {
	tests := []struct {
		name       string
		originHead string
		want       string
	}{
		{name: "the branch origin/HEAD records", originHead: "origin/staging", want: "ref: refs/heads/staging\tHEAD"},
		{name: "the default branch while none is recorded", want: "ref: refs/heads/" + "main" + "\tHEAD"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			s, repo, dir := world(t)
			repo.RemoteHeads = map[string]string{}
			repo.OriginHead = tt.originHead

			// Act.
			got := Run(s, "/", []string{"-C", dir, "ls-remote", "--symref", "origin", "HEAD"})

			// Assert.
			if got.Exit != 0 || !strings.HasPrefix(got.Stdout, tt.want+"\n") {
				t.Fatalf("ls-remote = %+v, want it to open %q", got, tt.want)
			}
		})
	}
}

func TestConfigAnswersTheDefaultBranch(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "config", "--get", "init.defaultBranch"})

	// Assert.
	if strings.TrimSpace(got.Stdout) != "main" {
		t.Fatalf("config --get init.defaultBranch = %+v, want main", got)
	}
}

func TestShowRefVerifiesAnExistingBranch(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "show-ref", "--verify", "--quiet", "refs/heads/main"})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("show-ref of an existing branch = %+v, want exit 0", got)
	}
}

func TestShowRefRefusesAnAbsentBranch(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "show-ref", "--verify", "--quiet", "refs/heads/absent"})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("show-ref of an absent branch = %+v, want a nonzero exit", got)
	}
}

func TestRevParseResolvesABranchToItsHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "--verify", "--end-of-options", "main^{commit}"})

	// Assert.
	if strings.TrimSpace(got.Stdout) != repo.BranchHeads["main"] {
		t.Fatalf("rev-parse main = %+v, want %q", got, repo.BranchHeads["main"])
	}
}

func TestRevParseRefusesAnUnknownRef(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "--verify", "--end-of-options", "nope^{commit}"})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("rev-parse of an unknown ref = %+v, want a loud failure", got)
	}
}

func TestRevParseAnswersTheCommonDir(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "--git-common-dir"})

	// Assert.
	if strings.TrimSpace(got.Stdout) != repo.CommonDir {
		t.Fatalf("rev-parse --git-common-dir = %+v, want %q", got, repo.CommonDir)
	}
}

func TestRevParseAbbrevRefAnswersTheCheckedOutBranch(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "--abbrev-ref", "HEAD"})

	// Assert.
	if strings.TrimSpace(got.Stdout) != "main" {
		t.Fatalf("rev-parse --abbrev-ref HEAD = %+v, want main", got)
	}
}

func TestWorktreeAddCreatesTheTreeAndTheBranch(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("worktree add = %+v, want a success", got)
	}
	if _, err := os.Stat(target); err != nil {
		t.Fatalf("worktree add left no directory at %s: %v", target, err)
	}
	if !repo.HasBranch("feature") || repo.Worktree(target) == nil {
		t.Fatalf("worktree add registered branches=%v worktrees=%v", repo.Branches, repo.Worktrees)
	}
}

// Every form of `worktree add` leaves the new tree's admin files in place
// before the tree is listed, as real git does: a listed tree with no admin
// HEAD is one no real git shows.
func TestEveryWorktreeAddWritesTheTreesAdminFiles(t *testing.T) {
	tests := []struct {
		name     string
		args     func(target string) []string
		wantHead string
	}{
		{name: "a new branch", args: func(target string) []string { return []string{"add", "-b", "feature", target, "main"} }, wantHead: "ref: refs/heads/feature\n"},
		{name: "an existing branch", args: func(target string) []string { return []string{"add", target, "spare"} }, wantHead: "ref: refs/heads/spare\n"},
		{name: "a detached head", args: func(target string) []string { return []string{"add", "--detach", target, "main"} }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			s, repo, dir := world(t)
			repo.AddBranch("spare", repo.BranchHeads["main"])
			target := filepath.Join(filepath.Dir(dir), "wt")

			// Act.
			got := Run(s, "/", append([]string{"-C", dir, "worktree"}, tt.args(target)...))

			// Assert.
			if got.Exit != 0 {
				t.Fatalf("worktree %v = %+v, want a success", tt.args(target), got)
			}
			admin, ok := s.GitDirOf(target)
			if !ok {
				t.Fatalf("the new tree %s has no git dir", target)
			}
			want := tt.wantHead
			if want == "" {
				want = repo.Worktree(target).Head + "\n"
			}
			for name, body := range map[string]string{"HEAD": want, "commondir": "../..\n", "gitdir": filepath.Join(target, ".git") + "\n"} {
				raw, err := os.ReadFile(filepath.Join(admin, name))
				if err != nil || string(raw) != body {
					t.Fatalf("admin %s = %q (%v), want %q", name, raw, err, body)
				}
			}
		})
	}
}

func TestWorktreeAddRefusesAnExistingBranch(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "main", filepath.Join(filepath.Dir(dir), "wt"), "main"})

	// Assert.
	if got.Exit == 0 || !strings.Contains(got.Stderr, "already exists") {
		t.Fatalf("worktree add of an existing branch = %+v, want a refusal", got)
	}
}

func TestWorktreeRemoveTakesTheTreeOffDiskAndOutOfTheRegistry(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "remove", "--force", target})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("worktree remove = %+v, want a success", got)
	}
	if _, err := os.Stat(target); !os.IsNotExist(err) {
		t.Fatalf("worktree remove left %s behind (%v)", target, err)
	}
	if repo.Worktree(target) != nil {
		t.Fatalf("worktree remove left the registration %v", repo.Worktrees)
	}
}

func TestWorktreeMoveRenamesTheTreeAndItsRegistration(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	aside := filepath.Join(filepath.Dir(dir), ".wt.removing")
	Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "move", target, aside})

	// Assert.
	_, oldErr := os.Stat(target)
	_, newErr := os.Stat(aside)
	if got.Exit != 0 || !os.IsNotExist(oldErr) || newErr != nil || repo.Worktree(aside) == nil || repo.Worktree(target) != nil {
		t.Fatalf("worktree move = %+v (old %v, new %v, registrations %v), want the tree and its registration at the new path",
			got, oldErr, newErr, repo.Worktrees)
	}
}

func TestWorktreeMoveRefusesALockedTreeUnlessForcedTwice(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})
	repo.Worktree(target).Locked = true

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "move", target, filepath.Join(filepath.Dir(dir), "elsewhere")})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "cannot move a locked working tree") {
		t.Fatalf("worktree move of a locked tree = %+v, want git's refusal", got)
	}
}

func TestWorktreeMoveRefusesAnExistingDestination(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	taken := filepath.Join(filepath.Dir(dir), "taken")
	Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})
	if err := os.Mkdir(taken, 0o755); err != nil {
		t.Fatalf("Mkdir: %v", err)
	}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "move", target, taken})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "already exists") {
		t.Fatalf("worktree move onto an existing path = %+v, want git's refusal", got)
	}
}

func TestWorktreePruneDropsARegistrationWhoseTreeIsGone(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})
	if err := os.RemoveAll(target); err != nil {
		t.Fatalf("removing the tree: %v", err)
	}

	// Act.
	Run(s, "/", []string{"-C", dir, "worktree", "prune"})

	// Assert.
	if repo.Worktree(target) != nil {
		t.Fatalf("prune kept %v", repo.Worktrees)
	}
}

// rmWorktree arranges a worktree deleted with a plain `rm`: its directory is
// gone and git still registers it.
func rmWorktree(t *testing.T, s *State, dir, target string) {
	t.Helper()
	Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", target, "main"})
	if err := os.RemoveAll(target); err != nil {
		t.Fatalf("removing the tree: %v", err)
	}
}

func TestWorktreeAddRefusesAMissingButRegisteredPathAsGitDoes(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	rmWorktree(t, s, dir, target)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", target, "feature"})

	// Assert: git's check_candidate_path, word for word, and die's exit code.
	want := "fatal: '" + target + "' is a missing but already registered worktree;\nuse 'add -f' to override, or 'prune' or 'remove' to clear\n"
	if got.Exit != 128 || got.Stderr != want {
		t.Fatalf("worktree add over a missing registration = %+v, want exit 128 and %q", got, want)
	}
}

func TestWorktreeAddRefusesAMissingButLockedPathAsGitDoes(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	rmWorktree(t, s, dir, target)
	repo.Worktree(target).Locked = true

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", target, "feature"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "is a missing but locked worktree") {
		t.Fatalf("worktree add over a locked missing registration = %+v, want git's locked refusal", got)
	}
}

func TestWorktreeRemoveRetiresAMissingRegistration(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	rmWorktree(t, s, dir, target)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "remove", target})

	// Assert.
	if got.Exit != 0 || repo.Worktree(target) != nil {
		t.Fatalf("worktree remove of a missing tree = %+v, registrations %v, want it retired", got, repo.Worktrees)
	}
}

func TestWorktreeRemoveRefusesALockedTreeUnlessForcedTwice(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := filepath.Join(filepath.Dir(dir), "wt")
	rmWorktree(t, s, dir, target)
	repo.Worktree(target).Locked = true

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "remove", target})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "cannot remove a locked working tree") {
		t.Fatalf("worktree remove of a locked tree = %+v, want git's refusal", got)
	}
}

func TestBranchDeleteRemovesTheBranch(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.AddBranch("feature", repo.BranchHeads["main"])

	// Act.
	got := Run(s, "/", []string{"-C", dir, "branch", "-D", "feature"})

	// Assert.
	if got.Exit != 0 || repo.HasBranch("feature") {
		t.Fatalf("branch -D = %+v with branches %v", got, repo.Branches)
	}
}

func TestMergeNoFFLandsAMergeCommitWithTwoParents(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	s.AddCommit(repo, "feature", "feature work", []string{base}, []string{"f.txt"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("merge = %+v, want a landing", got)
	}
	head := s.Commits[repo.BranchHeads["main"]]
	if head == nil || len(head.Parents) != 2 {
		t.Fatalf("the merge commit = %+v, want two parents", head)
	}
}

func TestMergeNoFFLeavesAScriptedConflictStaged(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.AddBranch("feature", repo.BranchHeads["main"])
	s.Conflicts = append(s.Conflicts, &Conflict{Dir: dir, Branch: "feature", Paths: []string{"a.txt"}})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("a scripted conflict merged cleanly: %+v", got)
	}
	if paths := repo.Worktree(dir).Conflicted; len(paths) != 1 || paths[0] != "a.txt" {
		t.Fatalf("the conflicted index = %v, want a.txt", paths)
	}
}

func TestDiffDiffFilterUListsTheConflictedPaths(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktree(dir).Conflicted = []string{"a.txt", "b.txt"}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "diff", "--name-only", "--diff-filter=U", "-z"})

	// Assert.
	if got.Stdout != "a.txt\x00b.txt\x00" {
		t.Fatalf("conflicted files = %q, want the NUL-separated pair", got.Stdout)
	}
}

func TestMergeAbortClearsTheConflictedIndex(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktree(dir).Conflicted = []string{"a.txt"}

	// Act.
	Run(s, "/", []string{"-C", dir, "merge", "--abort"})

	// Assert.
	if len(repo.Worktree(dir).Conflicted) != 0 {
		t.Fatalf("merge --abort left %v", repo.Worktree(dir).Conflicted)
	}
}

func TestCommitRecordsTheStagedResolution(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktree(dir).Conflicted = []string{"a.txt"}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "commit", "--no-edit", "-m", "resolve"})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("commit = %+v, want a success", got)
	}
	if head := s.Commits[repo.BranchHeads["main"]]; head == nil || head.Subject != "resolve" {
		t.Fatalf("the new head = %+v, want the resolution commit", head)
	}
	if len(repo.Worktree(dir).Conflicted) != 0 {
		t.Fatalf("commit left the index conflicted: %v", repo.Worktree(dir).Conflicted)
	}
}

func TestRevertRecordsARevertCommit(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "revert", "-m", "1", "--no-edit", target})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("revert = %+v, want a success", got)
	}
	if head := s.Commits[repo.BranchHeads["main"]]; head == nil || !strings.HasPrefix(head.Subject, "Revert") {
		t.Fatalf("the new head = %+v, want a revert commit", head)
	}
}

func TestRevListWalksTheMergesSecondParentOldestFirst(t *testing.T) {
	// Arrange: two commits on feature, then a merge.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	first := s.AddCommit(repo, "feature", "first", []string{base}, []string{"a.txt"})
	second := s.AddCommit(repo, "feature", "second", []string{first.SHA}, []string{"b.txt"})
	Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge", "feature"})
	mergeSHA := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-list", "--reverse",
		"--format=%H" + FieldSep + "%s" + FieldSep + "%an" + FieldSep + "%aI",
		"--no-commit-header", mergeSHA + "^1.." + mergeSHA + "^2"})

	// Assert.
	lines := strings.Split(strings.TrimRight(got.Stdout, "\n"), "\n")
	if len(lines) != 2 {
		t.Fatalf("rev-list = %q, want the two feature commits", got.Stdout)
	}
	if !strings.HasPrefix(lines[0], first.SHA) || !strings.HasPrefix(lines[1], second.SHA) {
		t.Fatalf("rev-list order = %q, want oldest first", lines)
	}
}

func TestRevListCountsTheRange(t *testing.T) {
	// Arrange: two commits on feature beyond main.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	first := s.AddCommit(repo, "feature", "first", []string{base}, []string{"a.txt"})
	s.AddCommit(repo, "feature", "second", []string{first.SHA}, []string{"b.txt"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-list", "--count", "main..feature"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "2\n" {
		t.Fatalf("rev-list --count = %+v, want 2", got)
	}
}

func TestCherryMarksEachCommitByWhetherUpstreamHoldsItsPatch(t *testing.T) {
	tests := []struct {
		name string
		// landOnMain is the commit main gains after feature forks, "" for none.
		landOnMain string
		want       func(first, second string) string
	}{
		{name: "nothing landed: every commit is +", want: func(first, second string) string {
			return "+ " + first + "\n+ " + second + "\n"
		}},
		{name: "the first one's patch landed under another commit: it is -", landOnMain: "first", want: func(first, second string) string {
			return "- " + first + "\n+ " + second + "\n"
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: two commits on feature beyond main.
			s, repo, dir := world(t)
			base := repo.BranchHeads["main"]
			repo.AddBranch("feature", base)
			first := s.AddCommit(repo, "feature", "first", []string{base}, []string{"a.txt"})
			second := s.AddCommit(repo, "feature", "second", []string{first.SHA}, []string{"b.txt"})
			if tt.landOnMain != "" {
				s.AddCommit(repo, "main", tt.landOnMain, []string{base}, []string{"a.txt"})
			}

			// Act.
			got := Run(s, "/", []string{"-C", dir, "cherry", "--end-of-options", "main", "feature"})

			// Assert.
			if want := tt.want(first.SHA, second.SHA); got.Exit != 0 || got.Stdout != want {
				t.Fatalf("cherry = %+v, want %q", got, want)
			}
		})
	}
}

func TestCherryRefusesAnUnknownCommit(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "cherry", "--end-of-options", "main", "nowhere"})

	// Assert.
	if got.Exit != 128 || got.Stdout != "" {
		t.Fatalf("cherry = %+v, want git's unknown-commit failure", got)
	}
}

func TestDiffOverARangeListsTheChangedPaths(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	s.AddCommit(repo, "feature", "first", []string{base}, []string{"a.txt"})
	Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge", "feature"})
	mergeSHA := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "diff", "--name-only", "-z", mergeSHA + "^1.." + mergeSHA + "^2"})

	// Assert.
	if got.Stdout != "a.txt\x00" {
		t.Fatalf("changed paths = %q, want a.txt", got.Stdout)
	}
}

func TestStatusIsSilentForACleanTree(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "status", "--porcelain"})

	// Assert.
	if strings.TrimSpace(got.Stdout) != "" {
		t.Fatalf("status of a clean tree = %q, want nothing", got.Stdout)
	}
}

func TestStatusReportsAScriptedDirtyTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktree(dir).Dirty = true

	// Act.
	got := Run(s, "/", []string{"-C", dir, "status", "--porcelain"})

	// Assert.
	if strings.TrimSpace(got.Stdout) == "" {
		t.Fatalf("status of a dirty tree = %q, want content", got.Stdout)
	}
}

func TestShowRendersTheCommitTemplate(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	sha := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "show", "--no-patch",
		"--format=%H" + FieldSep + "%s" + FieldSep + "%an" + FieldSep + "%aI", "HEAD"})

	// Assert.
	fields := strings.Split(strings.TrimRight(got.Stdout, "\n"), FieldSep)
	if len(fields) != 4 || fields[0] != sha {
		t.Fatalf("show = %q, want the four fields of %s", got.Stdout, sha)
	}
}

func TestAScriptedFailurePreemptsTheCommand(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	s.Failures = append(s.Failures, &Failure{Match: []string{"status"}, Stderr: "scripted\n", Exit: 3})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "status", "--porcelain"})

	// Assert.
	if got.Exit != 3 || got.Stderr != "scripted\n" {
		t.Fatalf("a scripted failure = %+v, want exit 3", got)
	}
}

func TestAScriptedFailureIsConsumedOnce(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	s.Failures = append(s.Failures, &Failure{Match: []string{"status"}, Stderr: "scripted\n", Exit: 3})
	Run(s, "/", []string{"-C", dir, "status", "--porcelain"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "status", "--porcelain"})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("the second status = %+v, want the scripted failure spent", got)
	}
}

func TestAScriptedFailureOfOneRepositoryFailsOnlyItsOwnCommands(t *testing.T) {
	tests := []struct {
		name     string
		inOther  bool
		wantExit int
	}{
		{name: "a command in another repository passes the failure by", inOther: true, wantExit: 0},
		{name: "a command in the failure's repository spends it", inOther: false, wantExit: 3},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: two repositories in one world, the failure scripted
			// for the first.
			s, first, dir := world(t)
			other, _, otherDir := world(t)
			s.Repos = append(s.Repos, other.Repos...)
			s.Failures = append(s.Failures, &Failure{Repo: first.Dir, Match: []string{"status"}, Stderr: "scripted\n", Exit: 3})
			runIn := dir
			if tc.inOther {
				runIn = otherDir
			}

			// Act.
			got := Run(s, "/", []string{"-C", runIn, "status", "--porcelain"})

			// Assert.
			if got.Exit != tc.wantExit {
				t.Fatalf("status = %+v, want exit %d", got, tc.wantExit)
			}
			if spent := len(s.Failures) == 0; spent != !tc.inOther {
				t.Fatalf("the failure spent = %v, want %v", spent, !tc.inOther)
			}
		})
	}
}

func TestRunAnswersGitVersionOutsideAnyRepository(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "subcommand", args: []string{"version"}},
		{name: "flag", args: []string{"--version"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			s := NewState()

			// Act.
			got := Run(s, t.TempDir(), tt.args)

			// Assert.
			if got.Exit != 0 {
				t.Fatalf("exit %d, stderr %q; want 0", got.Exit, got.Stderr)
			}
			if got.Stdout != "git version 2.39.5\n" {
				t.Fatalf("stdout %q; want real git's shape", got.Stdout)
			}
		})
	}
}

// subdir registers a tracked subdirectory of the fixture worktree and answers
// its path, so the probes can be asked from below the top of the tree.
func subdir(t *testing.T, dir, name string) string {
	t.Helper()
	sub := filepath.Join(dir, name)
	if err := os.MkdirAll(sub, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	return sub
}

func TestRevParseAnswersOneShapeFlag(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	tests := []struct {
		name string
		flag string
		want string
	}{
		{name: "toplevel", flag: "--show-toplevel", want: Canon(dir) + "\n"},
		{name: "cdup at the top", flag: "--show-cdup", want: "\n"},
		{name: "git dir at the top", flag: "--git-dir", want: ".git\n"},
		{name: "absolute git dir", flag: "--absolute-git-dir", want: repo.CommonDir + "\n"},
		{name: "common dir", flag: "--git-common-dir", want: repo.CommonDir + "\n"},
		{name: "inside work tree", flag: "--is-inside-work-tree", want: "true\n"},
		{name: "bare", flag: "--is-bare-repository", want: "false\n"},
		{name: "inside git dir", flag: "--is-inside-git-dir", want: "false\n"},
		{name: "prefix at the top", flag: "--show-prefix", want: "\n"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := Run(s, dir, []string{"rev-parse", tt.flag})

			// Assert.
			if got.Exit != 0 || got.Stdout != tt.want {
				t.Fatalf("`rev-parse %s` = %+v, want stdout %q", tt.flag, got, tt.want)
			}
		})
	}
}

func TestRevParseAnswersEveryFlagOfOneCallInOrder(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"rev-parse", "--is-inside-work-tree", "--is-bare-repository", "--show-toplevel"})

	// Assert.
	want := "true\nfalse\n" + Canon(dir) + "\n"
	if got.Stdout != want {
		t.Fatalf("the combined probe = %q, want one line per flag in order: %q", got.Stdout, want)
	}
}

func TestRevParseAnswersCdupFromASubdirectory(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	sub := subdir(t, dir, filepath.Join("a", "b"))

	// Act.
	got := Run(s, sub, []string{"rev-parse", "--show-cdup"})

	// Assert.
	if got.Stdout != "../../\n" {
		t.Fatalf("`--show-cdup` two levels down = %q, want %q", got.Stdout, "../../\n")
	}
}

func TestRevParseAnswersPrefixFromASubdirectory(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	sub := subdir(t, dir, filepath.Join("a", "b"))

	// Act.
	got := Run(s, sub, []string{"rev-parse", "--show-prefix"})

	// Assert.
	if got.Stdout != "a/b/\n" {
		t.Fatalf("`--show-prefix` = %q, want %q", got.Stdout, "a/b/\n")
	}
}

func TestRevParseAnswersAnAbsoluteGitDirBelowTheTop(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	sub := subdir(t, dir, "a")

	// Act.
	got := Run(s, sub, []string{"rev-parse", "--git-dir"})

	// Assert.
	if got.Stdout != repo.CommonDir+"\n" {
		t.Fatalf("`--git-dir` below the top = %q, want the absolute %q", got.Stdout, repo.CommonDir)
	}
}

func TestRevParseAnswersALinkedWorktreesOwnGitDir(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	linked := filepath.Join(filepath.Dir(dir), "wt")
	if got := Run(s, dir, []string{"worktree", "add", "-b", "feature", linked, "main"}); got.Exit != 0 {
		t.Fatalf("worktree add = %+v", got)
	}

	// Act.
	got := Run(s, linked, []string{"rev-parse", "--git-dir"})

	// Assert.
	want := filepath.Join(repo.CommonDir, "worktrees", "wt") + "\n"
	if got.Stdout != want {
		t.Fatalf("a linked worktree's `--git-dir` = %q, want %q", got.Stdout, want)
	}
}

func TestRevParseStillResolvesARevision(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"rev-parse", "--verify", "HEAD"})

	// Assert.
	if got.Stdout != repo.BranchHeads["main"]+"\n" {
		t.Fatalf("`rev-parse --verify HEAD` = %+v, want the head sha", got)
	}
}

func TestSymbolicRefAnswersTheShortBranch(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"symbolic-ref", "--short", "HEAD"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "main\n" {
		t.Fatalf("`symbolic-ref --short HEAD` = %+v, want main", got)
	}
}

func TestSymbolicRefAnswersTheFullBranchRef(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"symbolic-ref", "HEAD"})

	// Assert.
	if got.Stdout != "refs/heads/main\n" {
		t.Fatalf("`symbolic-ref HEAD` = %+v, want refs/heads/main", got)
	}
}

func TestSymbolicRefRefusesADetachedHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Branch = ""

	// Act.
	got := Run(s, dir, []string{"symbolic-ref", "--short", "HEAD"})

	// Assert.
	if got.Exit != 128 || got.Stderr != "fatal: ref HEAD is not a symbolic ref\n" {
		t.Fatalf("a detached HEAD = %+v, want real git's 128", got)
	}
}

func TestSymbolicRefStillAnswersTheOriginHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.OriginHead = "refs/remotes/origin/main"

	// Act.
	got := Run(s, dir, []string{"symbolic-ref", "refs/remotes/origin/HEAD"})

	// Assert.
	if got.Stdout != "refs/remotes/origin/main\n" {
		t.Fatalf("the origin head probe = %+v, want it unchanged", got)
	}
}

func TestConfigAnswersCoreBare(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"config", "--get", "core.bare"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "false\n" {
		t.Fatalf("`config --get core.bare` = %+v, want false", got)
	}
}

func TestConfigReportsAnUnsetKeyAsRealGitDoes(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"config", "--get", "magit.nosuchkey"})

	// Assert.
	if got.Exit != 1 || got.Stdout != "" {
		t.Fatalf("an unset key = %+v, want an empty exit 1", got)
	}
}

func TestDescribeReportsNoNamesFound(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"describe", "--tags", "--exact-match", "HEAD"})

	// Assert.
	if got.Exit != 128 || got.Stderr != "fatal: No names found, cannot describe anything.\n" {
		t.Fatalf("`describe` with no tags = %+v, want real git's fatal", got)
	}
}

func TestLsFilesListsTheTrackedPathsNulTerminated(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Files = []string{"README.md", "src/main.go"}

	// Act.
	got := Run(s, dir, []string{"ls-files", "-zco", "--exclude-standard"})

	// Assert.
	if got.Stdout != "README.md\x00src/main.go\x00" {
		t.Fatalf("projectile's listing = %q, want NUL-terminated tracked paths", got.Stdout)
	}
}

func TestLsFilesTerminatesWithNewlinesWithoutTheZFlag(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Files = []string{"README.md", "src/main.go"}

	// Act.
	got := Run(s, dir, []string{"ls-files"})

	// Assert.
	if got.Stdout != "README.md\nsrc/main.go\n" {
		t.Fatalf("`ls-files` = %q, want newline-terminated paths", got.Stdout)
	}
}

func TestLsFilesAnswersRelativeToTheDirectoryItRanIn(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Files = []string{"README.md", "src/main.go"}
	sub := subdir(t, dir, "src")

	// Act.
	got := Run(s, sub, []string{"ls-files", "-z"})

	// Assert.
	if got.Stdout != "main.go\x00" {
		t.Fatalf("`ls-files` in a subdirectory = %q, want the path relative to it", got.Stdout)
	}
}

func TestLsFilesAnswersNothingForAWorktreeWithNoFixedPaths(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"ls-files", "-z"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "" {
		t.Fatalf("an unpopulated worktree = %+v, want an empty success", got)
	}
}

func TestStatusTerminatesEntriesWithNulUnderTheZFlag(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Dirty = true

	// Act.
	got := Run(s, dir, []string{"status", "--porcelain", "-z"})

	// Assert.
	if got.Stdout != " M dirty.txt\x00" {
		t.Fatalf("`status --porcelain -z` = %q, want a NUL terminator", got.Stdout)
	}
}

func TestStatusPrependsTheBranchHeader(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"status", "--porcelain", "--branch"})

	// Assert.
	if got.Stdout != "## main\n" {
		t.Fatalf("`status --porcelain --branch` = %q, want the branch header", got.Stdout)
	}
}

func TestStatusHeadsADetachedTreeAsRealGitDoes(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Branch = ""

	// Act.
	got := Run(s, dir, []string{"status", "--porcelain", "--branch"})

	// Assert.
	if got.Stdout != "## HEAD (no branch)\n" {
		t.Fatalf("a detached tree's header = %q, want real git's shape", got.Stdout)
	}
}

func TestStatusListsUntrackedFilesUnderUall(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Dirty = true

	// Act.
	got := Run(s, dir, []string{"status", "--porcelain", "-uall"})

	// Assert.
	if got.Stdout != " M dirty.txt\n" {
		t.Fatalf("`status --porcelain -uall` = %q, want the scripted dirty entry", got.Stdout)
	}
}

func TestRunSkipsGitGlobalOptionsBeforeTheSubcommand(t *testing.T) {
	tests := []struct {
		name string
		lead []string
	}{
		{name: "magit's prefix", lead: []string{"--no-pager", "--literal-pathspecs", "-c", "core.preloadIndex=true", "-c", "color.ui=false"}},
		{name: "-C after other options", lead: []string{"--no-pager", "-C"}},
		{name: "attached -c", lead: []string{"-ccolor.ui=false"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			s, _, dir := world(t)
			args := append([]string(nil), tt.lead...)
			if args[len(args)-1] == "-C" {
				args = append(args, dir, "rev-parse", "--show-toplevel")
				dir = t.TempDir()
			} else {
				args = append(args, "rev-parse", "--show-toplevel")
			}

			// Act.
			got := Run(s, dir, args)

			// Assert.
			if got.Exit != 0 {
				t.Fatalf("exit %d, stderr %q; want the subcommand dispatched", got.Exit, got.Stderr)
			}
			if !strings.HasSuffix(got.Stdout, "/repo\n") {
				t.Fatalf("stdout %q; want the toplevel", got.Stdout)
			}
		})
	}
}

func TestUpdateIndexRefreshIsSilentOnACleanTree(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"update-index", "--refresh"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "" {
		t.Fatalf("`update-index --refresh` = %+v, want real git's silent success", got)
	}
}

func TestUpdateIndexRefreshNamesAnUnsettledPathOnADirtyTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Dirty = true

	// Act.
	got := Run(s, dir, []string{"update-index", "--refresh"})

	// Assert.
	if got.Exit != 1 || got.Stdout != "dirty.txt: needs update\n" {
		t.Fatalf("`update-index --refresh` = %+v, want the unsettled path and exit 1", got)
	}
}

func TestConfigListSeparatesRecordsWithNulUnderTheZFlag(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"config", "--list", "-z"})

	// Assert.
	if !strings.Contains(got.Stdout, "core.bare\nfalse\x00") {
		t.Fatalf("`config --list -z` = %q, want key-newline-value records terminated by NUL", got.Stdout)
	}
}

func TestConfigListSeparatesRecordsWithEqualsWithoutTheZFlag(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"config", "--list"})

	// Assert.
	if !strings.Contains(got.Stdout, "core.bare=false\n") {
		t.Fatalf("`config --list` = %q, want key=value lines", got.Stdout)
	}
}

func TestConfigListCarriesTheDefaultBranchLowercased(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"config", "--list"})

	// Assert.
	if !strings.Contains(got.Stdout, "init.defaultbranch=main\n") {
		t.Fatalf("`config --list` = %q, want the default branch under real git's lowercased key", got.Stdout)
	}
}

func TestLogNoWalkPrintsOnlyTheNamedCommit(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := s.AddCommit(repo, "main", "add b.txt", []string{repo.BranchHeads["main"]}, []string{"b.txt"})

	// Act.
	got := Run(s, dir, []string{"log", "--no-walk", "--format=%h %s", "HEAD^{commit}", "--"})

	// Assert.
	if got.Stdout != s.Abbrev(head.SHA)+" add b.txt\n" {
		t.Fatalf("`log --no-walk` = %q, want only the named commit", got.Stdout)
	}
}

func TestLogWalksTheHistoryNewestFirst(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	s.AddCommit(repo, "main", "add b.txt", []string{repo.BranchHeads["main"]}, []string{"b.txt"})

	// Act.
	got := Run(s, dir, []string{"log", "--format=%s", "HEAD"})

	// Assert.
	if got.Stdout != "add b.txt\nadd README.md\n" {
		t.Fatalf("`log` = %q, want the history newest first", got.Stdout)
	}
}

func TestLogHonorsTheMaxCountCap(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	s.AddCommit(repo, "main", "add b.txt", []string{repo.BranchHeads["main"]}, []string{"b.txt"})

	// Act.
	got := Run(s, dir, []string{"log", "--format=%s", "-n1", "HEAD"})

	// Assert.
	if got.Stdout != "add b.txt\n" {
		t.Fatalf("`log -n1` = %q, want one commit", got.Stdout)
	}
}

func TestLogDecoratesTheCheckedOutBranchTip(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"log", "--format=%D", "--decorate=full", "HEAD"})

	// Assert.
	if got.Stdout != "HEAD -> refs/heads/main\n" {
		t.Fatalf("`log --format=%%D` = %q, want real git's decoration for the checked-out tip", got.Stdout)
	}
}

func TestLogExpandsGitsLiteralByteEscape(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"log", "--format=%x0c%s", "HEAD"})

	// Assert.
	if got.Stdout != "\x0cadd README.md\n" {
		t.Fatalf("`log --format=%%x0c` = %q, want the literal byte", got.Stdout)
	}
}

func TestLogRefusesAnUnknownRevision(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"log", "--format=%s", "nope"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "unknown revision") {
		t.Fatalf("`log nope` = %+v, want real git's unknown-revision refusal", got)
	}
}

func TestRevParseRefusesAnUpstreamTheFixtureHasNoRemoteFor(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"rev-parse", "--verify", "--abbrev-ref", "main@{upstream}"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "no upstream configured for branch 'main'") {
		t.Fatalf("`rev-parse main@{upstream}` = %+v, want real git's refusal", got)
	}
}

func TestRevParseAbbreviatesUnderTheShortFlag(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"rev-parse", "--short", "HEAD"})

	// Assert.
	if got.Stdout != s.Abbrev(repo.BranchHeads["main"])+"\n" {
		t.Fatalf("`rev-parse --short HEAD` = %q, want the abbreviated head", got.Stdout)
	}
}

func TestRevParseWalksAFirstParentAncestryStep(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	root := repo.BranchHeads["main"]
	s.AddCommit(repo, "main", "add b.txt", []string{root}, []string{"b.txt"})

	// Act.
	got := Run(s, dir, []string{"rev-parse", "HEAD~1"})

	// Assert.
	if got.Stdout != root+"\n" {
		t.Fatalf("`rev-parse HEAD~1` = %q, want the parent", got.Stdout)
	}
}

func TestRevParseRefusesAnAncestryStepPastTheRootCommit(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"rev-parse", "--verify", "HEAD~10"})

	// Assert.
	if got.Exit != 128 || got.Stderr != "fatal: Needed a single revision\n" {
		t.Fatalf("`rev-parse HEAD~10` = %+v, want real git's refusal", got)
	}
}

func TestMergeBaseAcceptsAnAncestor(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	s.AddCommit(repo, "main", "add b.txt", []string{repo.BranchHeads["main"]}, []string{"b.txt"})

	// Act.
	got := Run(s, dir, []string{"merge-base", "--is-ancestor", "HEAD~1", "main"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "" {
		t.Fatalf("`merge-base --is-ancestor` = %+v, want real git's silent success", got)
	}
}

func TestMergeBaseRejectsANonAncestor(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	side := s.AddCommit(repo, "", "side", nil, nil)
	repo.AddBranch("side", side.SHA)

	// Act.
	got := Run(s, dir, []string{"merge-base", "--is-ancestor", "side", "main"})

	// Assert.
	if got.Exit != 1 {
		t.Fatalf("`merge-base --is-ancestor` = %+v, want exit 1", got)
	}
}

func TestDescribeAlwaysFallsBackToTheAbbreviatedHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"describe", "--tags", "--dirty", "--always"})

	// Assert.
	if got.Exit != 0 || got.Stdout != s.Abbrev(repo.BranchHeads["main"])+"\n" {
		t.Fatalf("`describe --always` = %+v, want the abbreviated head", got)
	}
}

func TestDescribeContainsNamesTheCommitItCannotDescribe(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"describe", "--contains", "HEAD"})

	// Assert.
	want := "fatal: cannot describe '" + repo.BranchHeads["main"] + "'\n"
	if got.Exit != 128 || got.Stderr != want {
		t.Fatalf("`describe --contains HEAD` = %+v, want %q", got, want)
	}
}

func TestDiffOfACleanWorktreeIsEmpty(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, dir, []string{"diff", "--ita-visible-in-index", "--no-ext-diff", "--no-prefix", "--"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "" {
		t.Fatalf("worktree `diff` = %+v, want no output for a clean tree", got)
	}
}

func TestDiffOfADirtyWorktreeIsAUnifiedDiff(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Dirty = true

	// Act.
	got := Run(s, dir, []string{"diff", "--ita-visible-in-index", "--no-ext-diff", "--no-prefix", "--"})

	// Assert.
	if !strings.HasPrefix(got.Stdout, "diff --git dirty.txt dirty.txt\n") {
		t.Fatalf("worktree `diff` = %q, want real git's unified diff header", got.Stdout)
	}
}

func TestDiffCachedIsEmptyForAScriptedDirtyTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Worktrees[0].Dirty = true

	// Act.
	got := Run(s, dir, []string{"diff", "--cached", "--no-ext-diff", "--no-prefix", "--"})

	// Assert.
	if got.Stdout != "" {
		t.Fatalf("`diff --cached` = %q, want nothing staged", got.Stdout)
	}
}

func TestAbbrevGrowsPastAnAmbiguousPrefix(t *testing.T) {
	// Arrange.
	s := NewState()
	s.Commits["aaaaaaaa1"] = &Commit{SHA: "aaaaaaaa1"}
	s.Commits["aaaaaaaa2"] = &Commit{SHA: "aaaaaaaa2"}

	// Act.
	got := s.Abbrev("aaaaaaaa1")

	// Assert.
	if got != "aaaaaaaa1" {
		t.Fatalf("Abbrev = %q, want a prefix grown until it is unique", got)
	}
}

// --- the landed-worktree reaper's commands -----------------------------------

// addTree cuts a worktree off main in the world and answers its directory.
func addTree(t *testing.T, s *State, dir, name string) string {
	t.Helper()
	target := filepath.Join(filepath.Dir(dir), name)
	if got := Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", name, target, "main"}); got.Exit != 0 {
		t.Fatalf("worktree add = %+v", got)
	}
	return target
}

func TestWorktreeRemoveRefusesADirtyTreeUnlessForced(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := addTree(t, s, dir, "wt")
	repo.Worktree(target).Dirty = true

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "remove", target})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "modified or untracked") || repo.Worktree(target) == nil {
		t.Fatalf("worktree remove of a dirty tree = %+v, want git's refusal and the tree kept", got)
	}
}

func TestWorktreeListWithDashZEndsEveryAttributeWithNUL(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "list", "--porcelain", "-z"})

	// Assert.
	want := "worktree " + dir + "\x00HEAD " + repo.BranchHeads["main"] + "\x00branch refs/heads/main\x00\x00"
	if got.Stdout != want {
		t.Fatalf("worktree list -z = %q, want %q", got.Stdout, want)
	}
}

func TestWorktreeListStatesADetachedHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := addTree(t, s, dir, "wt")
	repo.Worktree(target).Branch = ""

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "list", "--porcelain"})

	// Assert.
	if !strings.Contains(got.Stdout, "worktree "+target+"\nHEAD "+repo.BranchHeads["main"]+"\ndetached\n") {
		t.Fatalf("worktree list = %q, want the detached tree stated", got.Stdout)
	}
}

func TestWorktreeListStatesALock(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	target := addTree(t, s, dir, "wt")
	repo.Worktree(target).Locked = true

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "list", "--porcelain"})

	// Assert.
	if !strings.Contains(got.Stdout, "branch refs/heads/wt\nlocked\n") {
		t.Fatalf("worktree list = %q, want the lock stated", got.Stdout)
	}
}

func TestRevParseAnswersACommitsTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "--verify", "--end-of-options", head + "^{tree}"})

	// Assert.
	if got.Exit != 0 || got.Stdout != s.Commits[head].TreeOf()+"\n" {
		t.Fatalf("rev-parse ^{tree} = %+v, want the commit's tree", got)
	}
}

func TestACommitsTreeIsItsOwnUnlessScripted(t *testing.T) {
	// Arrange.
	s, repo, _ := world(t)
	first := s.Commits[repo.BranchHeads["main"]]
	second := s.AddCommit(repo, "main", "more", []string{first.SHA}, nil)

	// Act, Assert.
	if first.TreeOf() == second.TreeOf() || first.TreeOf() == first.SHA {
		t.Fatalf("trees %q and %q, want each commit's tree distinct and not its sha", first.TreeOf(), second.TreeOf())
	}
	second.Tree = first.TreeOf()
	if second.TreeOf() != first.TreeOf() {
		t.Fatalf("a scripted tree = %q, want %q", second.TreeOf(), first.TreeOf())
	}
}

func TestMergeTreeOfAnAncestorIsTheBasesOwnTree(t *testing.T) {
	// Arrange: the branch's commit is already on main.
	s, repo, dir := world(t)
	branchHead := repo.BranchHeads["main"]
	next := s.AddCommit(repo, "main", "more", []string{branchHead}, nil)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge-tree", "--write-tree", "--no-messages", next.SHA, branchHead})

	// Assert.
	if got.Exit != 0 || got.Stdout != next.TreeOf()+"\n" {
		t.Fatalf("merge-tree of a landed commit = %+v, want main's own tree", got)
	}
}

func TestMergeTreeOfADescendantIsItsTree(t *testing.T) {
	// Arrange: the branch is ahead of main.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	ahead := s.AddCommit(nil, "", "ahead", []string{base}, nil)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge-tree", "--write-tree", base, ahead.SHA})

	// Assert.
	if got.Exit != 0 || got.Stdout != ahead.TreeOf()+"\n" {
		t.Fatalf("merge-tree of an unlanded commit = %+v, want the branch's tree", got)
	}
}

func TestMergeTreeOfDivergedLinesIsNeitherSidesTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	root := repo.BranchHeads["main"]
	left := s.AddCommit(nil, "", "left", []string{root}, nil)
	right := s.AddCommit(nil, "", "right", []string{root}, nil)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge-tree", "--write-tree", left.SHA, right.SHA})

	// Assert.
	tree := strings.TrimSpace(got.Stdout)
	if got.Exit != 0 || tree == left.TreeOf() || tree == right.TreeOf() || tree == "" {
		t.Fatalf("merge-tree of diverged lines = %+v, want a tree of its own", got)
	}
}

func TestMergeTreeRefusesWithoutWriteTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge-tree", head, head})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("merge-tree without --write-tree = %+v, want a refusal", got)
	}
}

func TestUpdateRefDeletesABranchAtItsHead(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.AddBranch("feature", repo.BranchHeads["main"])

	// Act.
	got := Run(s, "/", []string{"-C", dir, "update-ref", "-d", "refs/heads/feature", repo.BranchHeads["main"]})

	// Assert.
	if got.Exit != 0 || repo.HasBranch("feature") {
		t.Fatalf("update-ref -d = %+v, branches %v, want the branch gone", got, repo.Branches)
	}
}

func TestUpdateRefRefusesABranchThatMoved(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.AddBranch("feature", repo.BranchHeads["main"])

	// Act.
	got := Run(s, "/", []string{"-C", dir, "update-ref", "-d", "refs/heads/feature", "0123456789012345678901234567890123456789"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "but expected") || !repo.HasBranch("feature") {
		t.Fatalf("update-ref -d of a moved branch = %+v, want git's refusal and the branch kept", got)
	}
}

func TestRevParseResolvesAFullBranchRef(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "--verify", "--end-of-options", "refs/heads/main^{commit}"})

	// Assert.
	if got.Exit != 0 || got.Stdout != repo.BranchHeads["main"]+"\n" {
		t.Fatalf("rev-parse refs/heads/main = %+v, want main's head", got)
	}
}

func TestGitDirOfIsWhatRevParseReports(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	target := addTree(t, s, dir, "wt")
	reported := Run(s, "/", []string{"-C", target, "rev-parse", "--absolute-git-dir"})

	// Act.
	got, ok := s.GitDirOf(target)

	// Assert.
	if !ok || got+"\n" != reported.Stdout {
		t.Fatalf("GitDirOf = (%q, %v), want what rev-parse reported, %q", got, ok, reported.Stdout)
	}
}

// --- the merge queue's own tree ------------------------------------------

func TestWorktreeAddDetachChecksTheCommitOutWithNoBranch(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	tree := filepath.Join(t.TempDir(), "queue-tree")
	base := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", "--detach", tree, base})

	// Assert.
	wt := repo.Worktree(tree)
	if got.Exit != 0 || wt == nil || wt.Branch != "" || wt.Head != base {
		t.Fatalf("worktree add --detach = %+v, tree %+v; want a detached tree at %s", got, wt, base)
	}
}

func TestAMergeInADetachedTreeMovesOnlyThatTree(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	tree := filepath.Join(t.TempDir(), "queue-tree")
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	s.AddCommit(repo, "feature", "feature work", []string{base}, []string{"f.txt"})
	Run(s, "/", []string{"-C", dir, "worktree", "add", "--detach", tree, base})

	// Act.
	got := Run(s, "/", []string{"-C", tree, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})

	// Assert.
	if got.Exit != 0 || repo.Worktree(tree).Head == base || repo.BranchHeads["main"] != base {
		t.Fatalf("merge = %+v; tree head %s, main %s; want the tree moved and main untouched",
			got, repo.Worktree(tree).Head, repo.BranchHeads["main"])
	}
}

func TestMergeFFOnlyMovesTheBranchToADescendant(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	ahead := s.AddCommit(repo, "", "the queue's merge", []string{base}, nil)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge", "--ff-only", ahead.SHA})

	// Assert.
	if got.Exit != 0 || repo.BranchHeads["main"] != ahead.SHA || repo.Worktree(dir).Head != ahead.SHA {
		t.Fatalf("merge --ff-only = %+v; main %s; want main fast-forwarded to %s", got, repo.BranchHeads["main"], ahead.SHA)
	}
}

func TestMergeFFOnlyRefusesATargetThatMoved(t *testing.T) {
	// Arrange: the queue's merge was made on base; main moved on since.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	queued := s.AddCommit(repo, "", "the queue's merge", []string{base}, nil)
	s.AddCommit(repo, "main", "someone else's commit", []string{base}, nil)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge", "--ff-only", queued.SHA})

	// Assert.
	if got.Exit == 0 || !strings.Contains(got.Stderr, "Not possible to fast-forward") {
		t.Fatalf("merge --ff-only onto a moved branch = %+v, want git's refusal", got)
	}
}

func TestAScriptedConflictStandsWhileTheBranchDoesNotMove(t *testing.T) {
	// Arrange: a conflict met once.
	s, repo, dir := world(t)
	repo.AddBranch("feature", repo.BranchHeads["main"])
	s.Conflicts = append(s.Conflicts, &Conflict{Dir: dir, Branch: "feature", Paths: []string{"a.txt"}})
	Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})
	Run(s, "/", []string{"-C", dir, "merge", "--abort"})

	// Act: the same two histories merged again.
	got := Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("the same merge landed the second time: %+v, want the conflict again", got)
	}
}

func TestAScriptedConflictIsGoneOnceTheBranchMoved(t *testing.T) {
	// Arrange: a conflict met once, then resolved on the branch.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	s.Conflicts = append(s.Conflicts, &Conflict{Dir: dir, Branch: "feature", Paths: []string{"a.txt"}})
	Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})
	Run(s, "/", []string{"-C", dir, "merge", "--abort"})
	s.AddCommit(repo, "feature", "resolve the conflict", []string{base}, []string{"a.txt"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})

	// Assert.
	if got.Exit != 0 {
		t.Fatalf("the merge after the branch moved = %+v, want it to land", got)
	}
}

func TestAScriptedConflictAppliesToAnyTreeOfItsRepository(t *testing.T) {
	// Arrange: a conflict scripted on the main tree, merged in the queue's.
	s, repo, dir := world(t)
	tree := filepath.Join(t.TempDir(), "queue-tree")
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	s.Conflicts = append(s.Conflicts, &Conflict{Dir: dir, Branch: "feature", Paths: []string{"a.txt"}})
	Run(s, "/", []string{"-C", dir, "worktree", "add", "--detach", tree, base})

	// Act.
	got := Run(s, "/", []string{"-C", tree, "merge", "--no-ff", "--no-edit", "-m", "merge feature", "feature"})

	// Assert.
	if got.Exit == 0 {
		t.Fatalf("the queue tree's merge landed: %+v, want the repository's scripted conflict", got)
	}
}

func TestDiffOverAThreeDotRangeListsWhatTheBranchBrought(t *testing.T) {
	// Arrange: main moved on its own; the branch changed one file.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	repo.AddBranch("feature", base)
	s.AddCommit(repo, "feature", "the branch's work", []string{base}, []string{"b.txt"})
	s.AddCommit(repo, "main", "main's own work", []string{base}, []string{"m.txt"})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "diff", "--name-only", "-z", "main...feature"})

	// Assert.
	if got.Stdout != "b.txt\x00" {
		t.Fatalf("diff main...feature = %q, want only what the branch brought", got.Stdout)
	}
}

// branchWorld adds a branch `feature` two commits ahead of main, checked out in
// a linked worktree, and answers that worktree.
func branchWorld(t *testing.T, s *State, repo *Repo) string {
	t.Helper()
	wt := filepath.Join(t.TempDir(), "feature")
	if res := Run(s, "/", []string{"-C", repo.Dir, "worktree", "add", "-b", "feature", wt, "main"}); res.Exit != 0 {
		t.Fatalf("worktree add: %+v", res)
	}
	tree := repo.Worktree(wt)
	s.AddCommit(repo, "feature", "one", []string{tree.Head}, []string{"a.go"})
	s.AddCommit(repo, "feature", "two", []string{repo.BranchHeads["feature"]}, []string{"b.go"})
	return wt
}

func TestRebaseStopsAfterEachReplayedCommit(t *testing.T) {
	// Arrange: main moves, so feature is rebased onto its new tip.
	s, repo, dir := world(t)
	wt := branchWorld(t, s, repo)
	s.AddCommit(repo, "main", "main moved", []string{repo.BranchHeads["main"]}, []string{"c.go"})

	// Act.
	got := Run(s, "/", []string{"-C", wt, "rebase", "-i", "--empty=drop", repo.BranchHeads["main"]})

	// Assert.
	if got.Exit != 0 || repo.Worktree(wt).Rebase == nil || repo.Worktree(wt).Rebase.Done != 1 {
		t.Fatalf("rebase = %+v, rebase state %+v; want one commit replayed and the rebase stopped", got, repo.Worktree(wt).Rebase)
	}
	_ = dir
}

func TestRebaseAbortPutsTheWorktreeBackWhereItStood(t *testing.T) {
	// Arrange: a rebase stands stopped after its first replayed commit.
	s, repo, _ := world(t)
	wt := branchWorld(t, s, repo)
	before := repo.Worktree(wt).Head
	tip := s.AddCommit(repo, "main", "main moved", []string{repo.BranchHeads["main"]}, []string{"c.go"}).SHA
	Run(s, "/", []string{"-C", wt, "rebase", "-i", "--empty=drop", tip})

	// Act.
	got := Run(s, "/", []string{"-C", wt, "rebase", "--abort"})

	// Assert.
	if got.Exit != 0 || repo.Worktree(wt).Rebase != nil {
		t.Fatalf("abort = %+v, rebase state %+v; want the rebase gone", got, repo.Worktree(wt).Rebase)
	}
	if head := repo.Worktree(wt).Head; head != before {
		t.Fatalf("the worktree stands on %s after the abort, want %s", head, before)
	}
	if res := Run(s, "/", []string{"-C", wt, "rev-parse", "--git-path", "rebase-merge"}); res.Exit != 0 {
		t.Fatalf("rev-parse --git-path = %+v", res)
	} else if _, err := os.Stat(strings.TrimSpace(res.Stdout)); !os.IsNotExist(err) {
		t.Fatalf("the rebase-merge directory survived the abort: %v", err)
	}
}

func TestRebaseAbortWithNoRebaseFails(t *testing.T) {
	// Arrange.
	s, repo, _ := world(t)
	wt := branchWorld(t, s, repo)

	// Act.
	got := Run(s, "/", []string{"-C", wt, "rebase", "--abort"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "No rebase in progress") {
		t.Fatalf("abort = %+v, want git's refusal", got)
	}
}

func TestRebaseContinueFinishesAndMovesTheBranchOntoTheTip(t *testing.T) {
	// Arrange.
	s, repo, _ := world(t)
	wt := branchWorld(t, s, repo)
	tip := s.AddCommit(repo, "main", "main moved", []string{repo.BranchHeads["main"]}, []string{"c.go"}).SHA
	Run(s, "/", []string{"-C", wt, "rebase", "-i", "--empty=drop", tip})

	// Act.
	got := Run(s, "/", []string{"-C", wt, "rebase", "--continue"})

	// Assert.
	if got.Exit != 0 || repo.Worktree(wt).Rebase != nil {
		t.Fatalf("continue = %+v, want the rebase finished", got)
	}
	if !s.reachable(repo.BranchHeads["feature"])[tip] {
		t.Fatal("the rebased branch is not on the tip")
	}
	if res := Run(s, "/", []string{"-C", wt, "rev-parse", "--git-path", "rebase-merge"}); res.Exit != 0 {
		t.Fatalf("rev-parse --git-path = %+v", res)
	} else if _, err := os.Stat(strings.TrimSpace(res.Stdout)); !os.IsNotExist(err) {
		t.Fatalf("the rebase-merge directory survived the finished rebase: %v", err)
	}
}

func TestARebaseConflictStopsTheReplayInProgress(t *testing.T) {
	// Arrange.
	s, repo, _ := world(t)
	wt := branchWorld(t, s, repo)
	s.Conflicts = append(s.Conflicts, &Conflict{Dir: repo.Dir, Branch: "feature", Paths: []string{"a.go"}, RebaseCommit: 1})

	// Act.
	got := Run(s, "/", []string{"-C", wt, "rebase", "-i", "--empty=drop", repo.BranchHeads["main"]})

	// Assert.
	tree := repo.Worktree(wt)
	if got.Exit != 1 || tree.Rebase == nil || !tree.Rebase.Stopped || len(tree.Conflicted) != 1 {
		t.Fatalf("rebase = %+v, tree %+v; want a stopped rebase with a.go conflicted", got, tree)
	}
}

func TestARebaseContinueRefusesUnresolvedConflicts(t *testing.T) {
	// Arrange.
	s, repo, _ := world(t)
	wt := branchWorld(t, s, repo)
	s.Conflicts = append(s.Conflicts, &Conflict{Dir: repo.Dir, Branch: "feature", Paths: []string{"a.go"}, RebaseCommit: 1})
	Run(s, "/", []string{"-C", wt, "rebase", "-i", "--empty=drop", repo.BranchHeads["main"]})

	// Act.
	got := Run(s, "/", []string{"-C", wt, "rebase", "--continue"})

	// Assert.
	if got.Exit != 1 || repo.Worktree(wt).Rebase == nil {
		t.Fatalf("continue = %+v, want it refused with the rebase still standing", got)
	}
}

func TestAWorktreeOfAnExistingBranchChecksItOut(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.AddBranch("agent/fix", repo.BranchHeads["main"])
	wt := filepath.Join(t.TempDir(), "made")

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", wt, "agent/fix"})

	// Assert.
	if got.Exit != 0 || repo.Worktree(wt) == nil || repo.Worktree(wt).Branch != "agent/fix" {
		t.Fatalf("worktree add = %+v, want agent/fix checked out at %s", got, wt)
	}
}

// oneBranchFetch is the daemon's fetch of origin's BRANCH into its private ref.
func oneBranchFetch(dir, branch string) []string {
	return []string{"-C", dir, "fetch", "--no-tags", "--no-write-fetch-head", "--recurse-submodules=no", "--no-auto-maintenance",
		"origin", "+refs/heads/" + branch + ":refs/agent-repl/origin/" + branch}
}

func TestAOneBranchFetchWritesThePrivateRefItResolvesTo(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd"}

	// Act.
	fetched := Run(s, "/", oneBranchFetch(dir, "main"))
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "refs/agent-repl/origin/main"})

	// Assert.
	if fetched.Exit != 0 || strings.TrimSpace(got.Stdout) != repo.RemoteHeads["main"] {
		t.Fatalf("fetch %+v, rev-parse %+v; want the private ref at origin's main", fetched, got)
	}
}

func TestAWholeRemoteFetchLosesARaceOnAnUnrelatedRemoteRef(t *testing.T) {
	// Arrange: another fetch is writing origin/kimmy/x.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd", "kimmy/x": "1234561234561234561234561234561234561234"}
	repo.RacingRefs = []string{"refs/remotes/origin/kimmy/x"}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "fetch", "origin"})

	// Assert.
	if got.Exit != 1 || !strings.Contains(got.Stderr, "cannot lock ref 'refs/remotes/origin/kimmy/x'") {
		t.Fatalf("`fetch origin` = %+v, want real git's lost race", got)
	}
}

func TestAOneBranchFetchIsUntouchedByARaceOnAnotherRef(t *testing.T) {
	// Arrange: another fetch is writing origin/kimmy/x.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd", "kimmy/x": "1234561234561234561234561234561234561234"}
	repo.RacingRefs = []string{"refs/remotes/origin/kimmy/x"}

	// Act.
	got := Run(s, "/", oneBranchFetch(dir, "main"))

	// Assert.
	if got.Exit != 0 || repo.Refs["refs/agent-repl/origin/main"] != repo.RemoteHeads["main"] {
		t.Fatalf("one-branch fetch = %+v, refs %v; want the private ref written", got, repo.Refs)
	}
}

func TestAOneBranchFetchLosesARaceOnItsOwnRef(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd"}
	repo.RacingRefs = []string{"refs/agent-repl/origin/main"}

	// Act.
	got := Run(s, "/", oneBranchFetch(dir, "main"))

	// Assert.
	if got.Exit != 1 || len(repo.Refs) != 0 {
		t.Fatalf("one-branch fetch = %+v, refs %v; want the lost race and nothing written", got, repo.Refs)
	}
}

func TestAOneBranchFetchOfABranchOriginLacksFails(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{}

	// Act.
	got := Run(s, "/", oneBranchFetch(dir, "main"))

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "couldn't find remote ref refs/heads/main") || len(repo.Refs) != 0 {
		t.Fatalf("one-branch fetch = %+v, refs %v; want real git's refusal", got, repo.Refs)
	}
}

func TestAOneBranchFetchIntoAnyOtherRefIsUnmodeled(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd"}
	args := oneBranchFetch(dir, "main")
	args[len(args)-1] = "+refs/heads/main:refs/remotes/origin/main"

	// Act.
	got := Run(s, "/", args)

	// Assert.
	if got.Exit != 128 || len(repo.Refs) != 0 {
		t.Fatalf("fetch into refs/remotes = %+v, want it refused as unmodeled", got)
	}
}

func TestWorktreeAddCutsANewBranchFromAFetchedPrivateRef(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd"}
	Run(s, "/", oneBranchFetch(dir, "main"))
	wt := filepath.Join(t.TempDir(), "wt")

	// Act.
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", wt, "refs/agent-repl/origin/main"})

	// Assert.
	if got.Exit != 0 || repo.BranchHeads["feature"] != repo.RemoteHeads["main"] {
		t.Fatalf("worktree add = %+v, feature at %q; want it cut at origin's main", got, repo.BranchHeads["feature"])
	}
}

func TestAnUpstreamBranchResolvesToWhatTheFetchBringsIn(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.RemoteHeads = map[string]string{"main": "abcdefabcdefabcdefabcdefabcdefabcdefabcd"}

	// Act.
	fetched := Run(s, "/", []string{"-C", dir, "fetch", "origin"})
	got := Run(s, "/", []string{"-C", dir, "rev-parse", "refs/remotes/origin/main"})

	// Assert.
	if fetched.Exit != 0 || strings.TrimSpace(got.Stdout) != repo.RemoteHeads["main"] {
		t.Fatalf("fetch %+v, rev-parse %+v; want origin/main resolved", fetched, got)
	}
}

func TestUpdateRefCreatesANewRef(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := repo.BranchHeads["main"]

	// Act.
	got := Run(s, "/", []string{"-C", dir, "update-ref", "-m", "keep", "refs/agent-repl/reaped/x/1", head, ""})

	// Assert.
	if got.Exit != 0 || repo.Refs["refs/agent-repl/reaped/x/1"] != head {
		t.Fatalf("update-ref create = %+v, refs %v, want the ref at %s", got, repo.Refs, head)
	}
}

func TestUpdateRefCreateRefusesAnExistingRef(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := repo.BranchHeads["main"]
	Run(s, "/", []string{"-C", dir, "update-ref", "-m", "keep", "refs/agent-repl/reaped/x/1", head, ""})

	// Act.
	got := Run(s, "/", []string{"-C", dir, "update-ref", "-m", "keep", "refs/agent-repl/reaped/x/1", head, ""})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "already exists") {
		t.Fatalf("second update-ref create = %+v, want git's refusal", got)
	}
}

func TestUpdateRefCreateRefusesAnUnknownCommit(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "update-ref", "-m", "keep", "refs/agent-repl/reaped/x/1", "0123456789012345678901234567890123456789", ""})

	// Assert.
	if got.Exit != 128 || len(repo.Refs) != 0 {
		t.Fatalf("update-ref create of an unknown commit = %+v, refs %v, want a refusal", got, repo.Refs)
	}
}

func TestASnapshotCommitsOnTopOfHEAD(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := repo.BranchHeads["main"]

	// Act.
	read := Run(s, "/", []string{"-C", dir, "read-tree", "HEAD"})
	add := Run(s, "/", []string{"-C", dir, "add", "--all"})
	tree := Run(s, "/", []string{"-C", dir, "write-tree"})
	commit := Run(s, "/", []string{"-C", dir, "commit-tree", strings.TrimSpace(tree.Stdout), "-p", "HEAD", "-m", "snap"})

	// Assert.
	if read.Exit != 0 || add.Exit != 0 || tree.Exit != 0 || commit.Exit != 0 {
		t.Fatalf("snapshot steps = %+v %+v %+v %+v, want all to succeed", read, add, tree, commit)
	}
	c := s.Commits[strings.TrimSpace(commit.Stdout)]
	if c == nil || len(c.Parents) != 1 || c.Parents[0] != head || repo.BranchHeads["main"] != head {
		t.Fatalf("snapshot commit = %+v, main at %s, want a commit on top of %s that moved no branch", c, repo.BranchHeads["main"], head)
	}
}

func TestWriteTreeOfADirtyWorktreeDiffersFromHEADs(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	clean := Run(s, "/", []string{"-C", dir, "write-tree"})
	repo.Worktrees[0].Dirty = true

	// Act.
	dirty := Run(s, "/", []string{"-C", dir, "write-tree"})

	// Assert.
	if dirty.Exit != 0 || dirty.Stdout == clean.Stdout {
		t.Fatalf("write-tree dirty = %+v, clean = %+v, want a tree of its own", dirty, clean)
	}
}

func TestOnlyTheModeledSnapshotFormsAreAnswered(t *testing.T) {
	cases := [][]string{
		{"read-tree", "main"},
		{"add", "file.txt"},
		{"commit-tree", "tree", "-m", "x"},
	}
	for _, subject := range cases {
		t.Run(strings.Join(subject, " "), func(t *testing.T) {
			// Arrange.
			s, _, dir := world(t)

			// Act.
			got := Run(s, "/", append([]string{"-C", dir}, subject...))

			// Assert.
			if got.Exit != 128 {
				t.Fatalf("%v = %+v, want a refusal", subject, got)
			}
		})
	}
}

func TestForEachRefAnswersABranchWithNoUpstream(t *testing.T) {
	tests := []struct {
		name   string
		branch string
		want   string
	}{
		{name: "an existing branch tracks nothing", branch: "main", want: "refs/heads/main\x00\x00\x00\n"},
		{name: "a missing branch answers no line", branch: "gone", want: ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			s, _, dir := world(t)

			// Act.
			got := Run(s, "/", []string{"-C", dir, "for-each-ref", "--format=%(refname)", "refs/heads/" + tc.branch})

			// Assert.
			if got.Exit != 0 || got.Stdout != tc.want {
				t.Fatalf("for-each-ref = %+v, want exit 0 and %q", got, tc.want)
			}
		})
	}
}

func TestForEachRefListsEveryRefUnderAPrefix(t *testing.T) {
	tests := []struct {
		name   string
		prefix string
		want   string
	}{
		{name: "the refs under the prefix, sorted", prefix: "refs/agent-repl/expired/ws1/",
			want: "refs/agent-repl/expired/ws1/20261101T000000Z\nrefs/agent-repl/expired/ws1/20261110T000000Z\n"},
		{name: "a prefix no ref is under answers no line", prefix: "refs/agent-repl/expired/ws3/", want: ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: two workspaces' preservations, written out of order.
			s, repo, dir := world(t)
			repo.Refs = map[string]string{
				"refs/agent-repl/expired/ws1/20261110T000000Z": "c2",
				"refs/agent-repl/expired/ws1/20261101T000000Z": "c1",
				"refs/agent-repl/expired/ws2/20261105T000000Z": "c3",
			}

			// Act.
			got := Run(s, "/", []string{"-C", dir, "for-each-ref", "--format=%(refname)", "--sort=refname", tc.prefix})

			// Assert.
			if got.Exit != 0 || got.Stdout != tc.want {
				t.Fatalf("for-each-ref = %+v, want exit 0 and %q", got, tc.want)
			}
		})
	}
}

func TestForEachRefRefusesAnUnmodeledQuery(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "for-each-ref", "refs/tags"})

	// Assert.
	if got.Exit != 128 {
		t.Fatalf("for-each-ref = %+v, want the unmodeled refusal", got)
	}
}

func TestRunTagCreatesAnAnnotatedTagAndListsIt(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	head := repo.Worktrees[0].Head

	// Act.
	created := Run(s, "/", []string{"-C", dir, "tag", "--annotate", "--message", "Fix it", "--end-of-options", "0.0.2", "main"})
	merged := Run(s, "/", []string{"-C", dir, "tag", "--list", "--merged", "main"})
	at := Run(s, "/", []string{"-C", dir, "tag", "--list", "--points-at", head})

	// Assert.
	if created.Exit != 0 || repo.Tags["0.0.2"] == nil || *repo.Tags["0.0.2"] != (Tag{Commit: head, Message: "Fix it"}) {
		t.Fatalf("create = %+v, tags = %+v; want 0.0.2 on %s", created, repo.Tags, head)
	}
	if merged.Stdout != "0.0.2\n" || at.Stdout != "0.0.2\n" {
		t.Fatalf("merged = %q, points-at = %q; want 0.0.2 from both", merged.Stdout, at.Stdout)
	}
}

func TestRunTagListsOnlyWhatIsReachable(t *testing.T) {
	// Arrange: a tag on a commit main does not reach.
	s, repo, dir := world(t)
	repo.Tags = map[string]*Tag{"9.9.9": {Commit: "0000000000000000000000000000000000000009"}}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "tag", "--list", "--merged", "main"})

	// Assert.
	if got.Exit != 0 || got.Stdout != "" {
		t.Fatalf("tag --merged = %+v, want nothing reachable", got)
	}
}

func TestRunTagRefusesANameThatIsAlreadyATag(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	repo.Tags = map[string]*Tag{"0.0.2": {Commit: repo.Worktrees[0].Head, Message: "first"}}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "tag", "--annotate", "--message", "second", "--end-of-options", "0.0.2", "main"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "already exists") || repo.Tags["0.0.2"].Message != "first" {
		t.Fatalf("tag = %+v, tags = %+v; want the existing tag kept and the create refused", got, repo.Tags)
	}
}

func TestRerereRemainingAnswersEveryConflictedPath(t *testing.T) {
	tests := []struct {
		name       string
		conflicted []string
		want       string
	}{
		{name: "no conflict leaves nothing", want: ""},
		{name: "every conflicted path remains", conflicted: []string{"a.txt", "b.txt"}, want: "a.txt\nb.txt\n"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			wt := &Worktree{Conflicted: tt.conflicted}

			// Act
			got := rerere(wt, []string{"rerere", "remaining"})

			// Assert
			if got.Exit != 0 || got.Stdout != tt.want {
				t.Fatalf("rerere remaining = %+v, want %q", got, tt.want)
			}
		})
	}
}

func TestRerereRefusesWhatItDoesNotModel(t *testing.T) {
	// Act
	got := rerere(&Worktree{}, []string{"rerere", "status"})

	// Assert
	if got.Exit == 0 {
		t.Fatalf("rerere status = %+v, want a refusal", got)
	}
}

func TestConfigGlobalAnswersTheWorldsGlobalIdentity(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	name := Run(s, "/", []string{"-C", dir, "config", "--global", "user.name"})
	email := Run(s, "/", []string{"-C", dir, "config", "--global", "user.email"})

	// Assert.
	if name.Stdout != HarnessName+"\n" || email.Stdout != HarnessEmail+"\n" {
		t.Fatalf("config --global = %+v, %+v; want the harness identity", name, email)
	}
}

func TestConfigGlobalReportsAnUnsetIdentityAsRealGitDoes(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	s.Global = nil

	// Act.
	got := Run(s, "/", []string{"-C", dir, "config", "--global", "user.name"})

	// Assert.
	if got.Exit != 1 || got.Stdout != "" || got.Stderr != "" {
		t.Fatalf("config --global user.name = %+v, want an empty exit 1", got)
	}
}

func TestConfigGlobalReportsAnEmptyFieldAsUnset(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)
	s.Global = &Identity{Name: HarnessName}

	// Act.
	got := Run(s, "/", []string{"-C", dir, "config", "--global", "user.email"})

	// Assert.
	if got.Exit != 1 || got.Stdout != "" {
		t.Fatalf("config --global user.email = %+v, want an empty exit 1", got)
	}
}

func TestConfigGlobalRefusesAnUnmodeledKey(t *testing.T) {
	// Arrange.
	s, _, dir := world(t)

	// Act.
	got := Run(s, "/", []string{"-C", dir, "config", "--global", "core.editor"})

	// Assert.
	if got.Exit != 128 || !strings.Contains(got.Stderr, "only `config --global user.name|user.email` is modeled") {
		t.Fatalf("config --global core.editor = %+v, want a loud refusal", got)
	}
}

func TestTheGlobalIdentitySurvivesTheFixtureFile(t *testing.T) {
	// Arrange.
	path := filepath.Join(t.TempDir(), "state.json")
	s := NewState()
	s.Global = nil

	// Act.
	if err := Save(path, s); err != nil {
		t.Fatalf("Save: %v", err)
	}
	loaded, err := Load(path)

	// Assert.
	if err != nil || loaded.Global != nil {
		t.Fatalf("Load = %+v, %v; want the unset identity kept unset", loaded.Global, err)
	}
}

func TestRevListRendersEachCommitsAuthorAndCommitter(t *testing.T) {
	// Arrange.
	s, repo, dir := world(t)
	base := repo.BranchHeads["main"]
	harness := s.AddCommit(repo, "main", "harness", []string{base}, nil)
	scripted := s.AddCommit(repo, "main", "scripted", []string{harness.SHA}, nil)
	scripted.Author, scripted.AuthorEmail = "Test", "test@example.com"
	scripted.Committer, scripted.CommitterEmail = "Other", "other@example.com"

	// Act.
	got := Run(s, "/", []string{"-C", dir, "rev-list", "--reverse",
		"--format=%s" + FieldSep + "%an" + FieldSep + "%ae" + FieldSep + "%cn" + FieldSep + "%ce",
		"--no-commit-header", base + ".." + scripted.SHA})

	// Assert.
	want := strings.Join([]string{"harness", HarnessName, HarnessEmail, HarnessName, HarnessEmail}, FieldSep) + "\n" +
		strings.Join([]string{"scripted", "Test", "test@example.com", "Other", "other@example.com"}, FieldSep) + "\n"
	if got.Stdout != want {
		t.Fatalf("rev-list = %q, want %q", got.Stdout, want)
	}
}

func TestARebaseReplayKeepsItsAuthorAndIsCommittedByTheHarness(t *testing.T) {
	// Arrange: feature's one commit is an outside contributor's.
	s, repo, _ := world(t)
	wt := filepath.Join(t.TempDir(), "feature")
	if res := Run(s, "/", []string{"-C", repo.Dir, "worktree", "add", "-b", "feature", wt, "main"}); res.Exit != 0 {
		t.Fatalf("worktree add: %+v", res)
	}
	original := s.AddCommit(repo, "feature", "contribution", []string{repo.Worktree(wt).Head}, []string{"a.go"})
	original.Author, original.AuthorEmail = "Outside Contributor", "oc@example.org"
	tip := s.AddCommit(repo, "main", "main moved", []string{repo.BranchHeads["main"]}, []string{"c.go"}).SHA

	// Act.
	Run(s, "/", []string{"-C", wt, "rebase", "-i", "--empty=drop", tip})

	// Assert.
	replayed := s.Commits[repo.Worktree(wt).Head]
	if replayed == nil || replayed.SHA == original.SHA {
		t.Fatalf("no replayed commit stands in the worktree")
	}
	name, email := replayed.committer()
	if replayed.Author != "Outside Contributor" || replayed.authorEmail() != "oc@example.org" || name != HarnessName || email != HarnessEmail {
		t.Fatalf("replayed = %+v, want the contributor's author and the harness's committer", replayed)
	}
}

func TestAWorktreeAddLinksTheRepositorysCheckedInFiles(t *testing.T) {
	// Arrange: the main checkout holds a checked-in script.
	s, repo, dir := world(t)
	if err := os.MkdirAll(filepath.Join(dir, "bin"), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "bin", "test-all.sh"), []byte("#!/bin/bash\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	repo.CheckedIn = []string{"bin/test-all.sh"}
	linked := filepath.Join(filepath.Dir(dir), "repo-feature")

	// Act
	got := Run(s, "/", []string{"-C", dir, "worktree", "add", "-b", "feature", linked, "main"})

	// Assert
	if got.Exit != 0 {
		t.Fatalf("worktree add = %+v, want success", got)
	}
	if target, err := os.Readlink(filepath.Join(linked, "bin", "test-all.sh")); err != nil || target != filepath.Join(dir, "bin", "test-all.sh") {
		t.Fatalf("the new worktree's bin/test-all.sh links to %q (%v), want the main checkout's", target, err)
	}
}

func TestForEachRefAnswersATagsCreatorDate(t *testing.T) {
	tests := []struct {
		name string
		tag  string
		date string
		want string
	}{
		{name: "a tag with no scripted date answers the default", tag: "0.0.2", want: TagDate + "\n"},
		{name: "a tag with a scripted date answers it", tag: "0.0.2", date: "2026-12-14T09:00:00-05:00", want: "2026-12-14T09:00:00-05:00\n"},
		{name: "a tag that does not exist answers no line", tag: "9.9.9", want: ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			s, repo, dir := world(t)
			repo.Tags = map[string]*Tag{"0.0.2": {Commit: repo.Worktrees[0].Head, Date: tc.date}}

			// Act.
			got := Run(s, "/", []string{"-C", dir, "for-each-ref", "--format=%(creatordate:iso-strict)", "refs/tags/" + tc.tag})

			// Assert.
			if got.Exit != 0 || got.Stdout != tc.want {
				t.Fatalf("for-each-ref = %+v, want exit 0 and %q", got, tc.want)
			}
		})
	}
}
