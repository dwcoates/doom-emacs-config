package workspace

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"

	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/refusalarm"
)

// projectDir is where a project NAME of the personal kind is made in F.
func personalProjectDir(f *fixture, name string) string {
	return filepath.Join(f.home, PersonalProjectsDir, name)
}

// assertAbsent fails when anything stands at DIR.
func assertAbsent(t *testing.T, dir string) {
	t.Helper()
	if _, err := os.Lstat(dir); !errors.Is(err, os.ErrNotExist) {
		t.Fatalf("%s still stands (lstat err %v), want nothing left half made", dir, err)
	}
}

// assertNoGit fails when the verb reached git.
func assertNoGit(t *testing.T, f *fixture) {
	t.Helper()
	if len(f.git.inits) != 0 || len(f.git.emptyCommits) != 0 {
		t.Fatalf("git inits %v, empty commits %v, want git never reached", f.git.inits, f.git.emptyCommits)
	}
}

func TestCreateProjectMakesAPersonalProjectUnderTheHomeWorkspaceTree(t *testing.T) {
	// Arrange: the home has no ~/workspace yet, so the tree is made too.
	f := newFixture(t)
	dir := personalProjectDir(f, "fresh-idea")

	// Act.
	created, err := f.verbs.CreateProject(context.Background(), "fresh-idea", ProjectPersonal)

	// Assert.
	if err != nil {
		t.Fatalf("CreateProject: %v", err)
	}
	normalized, err := normalizeDir(dir)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	if created.Repository.Dir != normalized || created.Workspace.Dir != normalized {
		t.Fatalf("repository dir %q, workspace dir %q, want both %q", created.Repository.Dir, created.Workspace.Dir, normalized)
	}
}

func TestCreateProjectMakesAWorkProjectUnderTheMultiRepoRoot(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	created, err := f.verbs.CreateProject(context.Background(), "client-app", ProjectWork)

	// Assert.
	if err != nil {
		t.Fatalf("CreateProject: %v", err)
	}
	want, err := normalizeDir(filepath.Join(f.multiRepoRoot, "client-app"))
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	if created.Repository.Dir != want {
		t.Fatalf("repository dir = %q, want %q under $MULTI_REPO_ROOT", created.Repository.Dir, want)
	}
}

func TestCreateProjectInitsTheDirectoryThenRecordsAnEmptyFirstCommit(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := personalProjectDir(f, "steps")

	// Act.
	if _, err := f.verbs.CreateProject(context.Background(), "steps", ProjectPersonal); err != nil {
		t.Fatalf("CreateProject: %v", err)
	}

	// Assert.
	if len(f.git.inits) != 1 || f.git.inits[0] != dir {
		t.Fatalf("git inits = %v, want exactly %q", f.git.inits, dir)
	}
	if len(f.git.emptyCommits) != 1 || f.git.emptyCommits[0] != dir+": "+FirstCommitMessage {
		t.Fatalf("empty commits = %v, want one %q in %q", f.git.emptyCommits, FirstCommitMessage, dir)
	}
}

func TestCreateProjectRegistersTheRepositoryAsANewOpenWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	created, err := f.verbs.CreateProject(context.Background(), "registered", ProjectPersonal)

	// Assert.
	if err != nil {
		t.Fatalf("CreateProject: %v", err)
	}
	if created.RepositoryAlreadyKnown || created.WorkspaceAlreadyKnown {
		t.Fatalf("already known = %v / %v, want a fresh repository and workspace", created.RepositoryAlreadyKnown, created.WorkspaceAlreadyKnown)
	}
	if created.Workspace.ID == "" || created.Workspace.Repo != created.Repository.ID {
		t.Fatalf("workspace %+v, want one registered under repository %q", created.Workspace, created.Repository.ID)
	}
}

func TestCreateProjectRefusesAnInvalidName(t *testing.T) {
	names := []struct {
		label string
		name  string
	}{
		{"empty", ""},
		{"parent directory", ".."},
		{"path separator", "a/b"},
		{"climbing out", "../escape"},
		{"hidden", ".hidden"},
		{"flag-like", "-rf"},
		{"space", "has space"},
		{"non-ascii", "café"},
	}
	for _, tc := range names {
		t.Run(tc.label, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)

			// Act.
			_, err := f.verbs.CreateProject(context.Background(), tc.name, ProjectPersonal)

			// Assert.
			refusal := asRefusal(t, err, ArmInvalidName)
			if refusal.Rpc != rpcCreateProject || refusal.Fields["name"] != tc.name {
				t.Fatalf("refusal rpc %q fields %v, want CreateProject naming %q", refusal.Rpc, refusal.Fields, tc.name)
			}
			assertNoGit(t, f)
			assertAbsent(t, filepath.Join(f.home, PersonalProjectsDir))
		})
	}
}

func TestCreateProjectRefusesADirectoryThatAlreadyExistsAndLeavesItAlone(t *testing.T) {
	// Arrange: someone's checkout already stands there.
	f := newFixture(t)
	dir := personalProjectDir(f, "taken")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	kept := filepath.Join(dir, "notes.txt")
	if err := os.WriteFile(kept, []byte("mine\n"), 0o644); err != nil {
		t.Fatalf("write: %v", err)
	}

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "taken", ProjectPersonal)

	// Assert.
	refusal := asRefusal(t, err, ArmDirectoryExists)
	if refusal.Fields["dir"] != dir {
		t.Fatalf("refusal dir = %v, want %q", refusal.Fields["dir"], dir)
	}
	if _, statErr := os.Stat(kept); statErr != nil {
		t.Fatalf("the existing directory's file is gone (%v), want it untouched", statErr)
	}
	assertNoGit(t, f)
}

func TestCreateProjectRefusesAWorkProjectWithNoMultiRepoRoot(t *testing.T) {
	// Arrange: a daemon launched without $MULTI_REPO_ROOT.
	f := newFixture(t)
	f.verbs.(*verbs).deps.MultiRepoRoot = ""

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "client-app", ProjectWork)

	// Assert.
	asRefusal(t, err, ArmMultiRepoRootUnset)
	assertNoGit(t, f)
}

func TestCreateProjectAnswersAFailedInitAsGitFailedAndRemovesTheDirectory(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.initErr = &gitclient.Error{Args: []string{"init"}, ExitCode: 128, Stderr: "fatal: cannot mkdir .git\n"}
	dir := personalProjectDir(f, "doomed")

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "doomed", ProjectPersonal)

	// Assert.
	refusal := asRefusal(t, err, ArmGitFailed)
	if refusal.Fields["step"] != refusalarm.Nested("init") || refusal.Fields["dir"] != dir || refusal.Fields["detail"] != "fatal: cannot mkdir .git\n" {
		t.Fatalf("refusal fields = %v, want the init step, the dir and git's words", refusal.Fields)
	}
	if len(f.git.emptyCommits) != 0 {
		t.Fatalf("empty commits = %v, want none after a failed init", f.git.emptyCommits)
	}
	assertAbsent(t, dir)
}

func TestCreateProjectAnswersAFailedFirstCommitAsGitFailedAndRemovesTheDirectory(t *testing.T) {
	// Arrange: a git with no identity refuses the commit.
	f := newFixture(t)
	f.git.commitEmptyErr = &gitclient.Error{Args: []string{"commit"}, ExitCode: 128, Stderr: "Author identity unknown\n"}
	dir := personalProjectDir(f, "anonymous")

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "anonymous", ProjectPersonal)

	// Assert.
	refusal := asRefusal(t, err, ArmGitFailed)
	if refusal.Fields["step"] != refusalarm.Nested("first_commit") || refusal.Fields["detail"] != "Author identity unknown\n" {
		t.Fatalf("refusal fields = %v, want the first_commit step and git's words", refusal.Fields)
	}
	assertAbsent(t, dir)
}

func TestCreateProjectCarriesAGitFailureThatIsNotGitsOwnAsItsDetail(t *testing.T) {
	// Arrange: git could not be run at all, so there are no git words.
	f := newFixture(t)
	f.git.initErr = errFake

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "unrun", ProjectPersonal)

	// Assert.
	refusal := asRefusal(t, err, ArmGitFailed)
	if refusal.Fields["detail"] != errFake.Error() {
		t.Fatalf("detail = %v, want the failure's own account %q", refusal.Fields["detail"], errFake.Error())
	}
}

func TestCreateProjectAnswersARegistrationRefusalUnderItsOwnNameAndRemovesTheDirectory(t *testing.T) {
	// Arrange: the registry refuses a directory inside a temporary one.
	f := newFixture(t)
	f.db.registerErr = insideTemp
	dir := personalProjectDir(f, "scratch")

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "scratch", ProjectPersonal)

	// Assert.
	refusal := asRefusal(t, err, ArmInsideTemporaryDirectory)
	if refusal.Rpc != rpcCreateProject {
		t.Fatalf("refusal rpc = %q, want %q", refusal.Rpc, rpcCreateProject)
	}
	assertAbsent(t, dir)
}

func TestCreateProjectSurfacesARegistrationFailureAndRemovesTheDirectory(t *testing.T) {
	// Arrange: the default branch cannot be read, which is a failure.
	f := newFixture(t)
	f.git.defaultErr = errFake
	dir := personalProjectDir(f, "unreadable")

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "unreadable", ProjectPersonal)

	// Assert.
	if _, refused := AsRefusal(err); refused || !errors.Is(err, errFake) {
		t.Fatalf("CreateProject = %v, want the registration's failure surfaced", err)
	}
	assertAbsent(t, dir)
}

func TestCreateProjectSurfacesAHalfMadeProjectItCouldNotRemove(t *testing.T) {
	// Arrange: the project tree turns read-only after init, so the failed
	// commit's cleanup cannot remove the directory.
	f := newFixture(t)
	tree := filepath.Join(f.home, PersonalProjectsDir)
	f.git.onInit = func(string) {
		if err := os.Chmod(tree, 0o555); err != nil {
			t.Fatalf("chmod: %v", err)
		}
	}
	t.Cleanup(func() { _ = os.Chmod(tree, 0o755) })
	f.git.commitEmptyErr = errFake

	// Act.
	_, err := f.verbs.CreateProject(context.Background(), "stuck", ProjectPersonal)

	// Assert: a failure, not the refusal it followed, so the leftover is loud.
	if _, refused := AsRefusal(err); refused || err == nil {
		t.Fatalf("CreateProject = %v, want a failure naming the leftover directory", err)
	}
	awaitRecord(t, f, "error", opCreateProject)
}

func TestCreateProjectRecordsEachRefusalOnceWithItsContext(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := personalProjectDir(f, "taken")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}

	// Act.
	_, _ = f.verbs.CreateProject(context.Background(), "taken", ProjectPersonal)

	// Assert.
	awaitRecord(t, f, "info", opRefusal)
	var found int
	for _, r := range f.log.logger.Records() {
		if r.Operation != opRefusal {
			continue
		}
		found++
		if r.Context["name"] != "taken" || r.Context["kind"] != "personal" || r.Context["dir"] != dir || r.Context["arm"] != ArmDirectoryExists {
			t.Fatalf("refusal record context = %v, want the name, kind, dir and arm", r.Context)
		}
	}
	if found != 1 {
		t.Fatalf("%d refusal records, want exactly one", found)
	}
}

func TestCreateProjectPanicsOnAKindTheServerNeverMaps(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	defer func() {
		// Assert.
		if recover() == nil {
			t.Fatal("CreateProject accepted kind 0, want the invariant to fail hard")
		}
	}()

	// Act.
	_, _ = f.verbs.CreateProject(context.Background(), "nowhere", ProjectKind(0))
}
