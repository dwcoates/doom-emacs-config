package workspace

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"testing"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// forgettableRepository registers a repository of its own at a fresh main
// worktree under parent (a fresh directory when empty), with its OPEN main
// worktree workspace and `linked' more open workspaces, and answers the
// repository and its workspaces, main worktree first.
func forgettableRepository(t *testing.T, f *fixture, id ids.RepoID, parent string, linked int) (wsm.Repository, []wsm.Workspace) {
	t.Helper()
	dir := worktreeDir(t)
	if parent != "" {
		dir = filepath.Join(parent, string(id))
	}
	repo := wsm.Repository{ID: id, Dir: dir}
	f.db.repositories = append(f.db.repositories, repo)
	workspaces := []wsm.Workspace{{ID: ids.WorkspaceID(string(id) + "-main"), Dir: dir, Repo: id, Name: string(id)}}
	for i := 0; i < linked; i++ {
		workspaces = append(workspaces, wsm.Workspace{
			ID: ids.WorkspaceID(fmt.Sprintf("%s-linked-%d", id, i)), Dir: worktreeDir(t), Repo: id, Name: fmt.Sprintf("%s-linked-%d", id, i),
		})
	}
	for _, ws := range workspaces {
		f.db.with(ws)
	}
	f.hasSession = false
	return repo, workspaces
}

// pointGitAt makes the fixture's git resolve every path to the main worktree
// DIR, as it would for a path inside that repository.
func pointGitAt(f *fixture, dir string) {
	f.git.mainWorktree = dir
}

func TestForgetRepositoryDeletesTheRepositoryAndAnswersItsWorkspaces(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, workspaces := forgettableRepository(t, f, "repo-a", "", 2)
	pointGitAt(f, repo.Dir)

	// Act
	forgotten, err := f.verbs.ForgetRepository(context.Background(), repoFile(t, repo.Dir))

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}
	if !slices.Equal(f.db.forgottenRepositories, []ids.RepoID{"repo-a"}) {
		t.Fatalf("forgotten repositories = %v, want repo-a", f.db.forgottenRepositories)
	}
	if forgotten.Repository.ID != repo.ID || len(forgotten.Workspaces) != len(workspaces) {
		t.Fatalf("ForgetRepository = %+v, want repo-a and its %d workspaces", forgotten, len(workspaces))
	}
	requireRecord(t, f, "info", opForgetRepository, "forgot the repository; no file was touched")
}

func TestForgetRepositoryTellsTheMergeQueueEachForgottenWorkspaceEnded(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, workspaces := forgettableRepository(t, f, "repo-a", "", 2)
	pointGitAt(f, repo.Dir)

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), repoFile(t, repo.Dir))

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}
	if len(f.merge.finished) != len(workspaces) {
		t.Fatalf("the merge queue was told of %v, want one end for each of the %d forgotten workspaces", f.merge.finished, len(workspaces))
	}
}

func TestForgetRepositoryTouchesNoFile(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, _ := forgettableRepository(t, f, "repo-a", "", 1)
	pointGitAt(f, repo.Dir)

	// Act
	if _, err := f.verbs.ForgetRepository(context.Background(), repo.Dir); err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}

	// Assert
	if len(f.git.nuked) != 0 {
		t.Fatalf("git nukes = %+v, want none", f.git.nuked)
	}
}

func TestForgetRepositoryRepublishesTheRosterAndEvictsEachWorkspacesSinks(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, workspaces := forgettableRepository(t, f, "repo-a", "", 1)
	pointGitAt(f, repo.Dir)

	// Act
	if _, err := f.verbs.ForgetRepository(context.Background(), repo.Dir); err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}

	// Assert
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republishes = %d, want exactly one", len(f.sidebar.registries))
	}
	for _, ws := range workspaces {
		if !slices.Contains(f.log.evicted, ws.Dir) {
			t.Fatalf("evicted = %v, want %s's sinks evicted", f.log.evicted, ws.Dir)
		}
	}
}

func TestForgetRepositorySurvivesAFailedSinkEviction(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, _ := forgettableRepository(t, f, "repo-a", "", 0)
	pointGitAt(f, repo.Dir)
	f.log.evictErr = errors.New("sink busy")

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), repo.Dir)

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository = %v, want the forget carried out", err)
	}
	requireRecord(t, f, "warn", opForgetRepository, "could not evict a forgotten workspace's log sinks")
}

func TestForgetRepositoryStandsDownEveryLiveSessionAndNoOther(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, workspaces := forgettableRepository(t, f, "repo-a", "", 2)
	pointGitAt(f, repo.Dir)
	f.fleet.live[workspaces[0].ID] = true
	f.fleet.live[workspaces[2].ID] = true

	// Act
	if _, err := f.verbs.ForgetRepository(context.Background(), repo.Dir); err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}

	// Assert
	var stopped []ids.WorkspaceID
	for _, stop := range f.fleet.stopped {
		if !stop.Force {
			t.Fatalf("stop of %s was not forced", stop.WS)
		}
		stopped = append(stopped, stop.WS)
	}
	// The registry lists workspaces in no promised order, so the stops are
	// compared as sets.
	want := []ids.WorkspaceID{workspaces[0].ID, workspaces[2].ID}
	slices.Sort(stopped)
	slices.Sort(want)
	if !slices.Equal(stopped, want) {
		t.Fatalf("stopped = %v, want exactly the live sessions %v", stopped, want)
	}
}

func TestForgetRepositoryFencesEveryWorkspacesStartsUntilTheRecordsAreGone(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, workspaces := forgettableRepository(t, f, "repo-a", "", 1)
	pointGitAt(f, repo.Dir)
	recordsAtRelease := false
	f.fleet.onRelease = func() {
		if _, err := f.db.Workspace(context.Background(), workspaces[0].ID); err == nil {
			recordsAtRelease = true
		}
	}

	// Act
	if _, err := f.verbs.ForgetRepository(context.Background(), repo.Dir); err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}

	// Assert
	// The registry lists workspaces in no promised order, and the forget
	// promises only that every fence is taken before any release, so the
	// fences and the releases are each compared as sets.
	if len(f.fleet.fences) != 4 {
		t.Fatalf("fences = %v, want both workspaces fenced, then released", f.fleet.fences)
	}
	fenced, released := slices.Clone(f.fleet.fences[:2]), slices.Clone(f.fleet.fences[2:])
	wantFenced := []string{"fence " + string(workspaces[0].ID), "fence " + string(workspaces[1].ID)}
	wantReleased := []string{"release " + string(workspaces[0].ID), "release " + string(workspaces[1].ID)}
	for _, l := range [][]string{fenced, released, wantFenced, wantReleased} {
		slices.Sort(l)
	}
	if !slices.Equal(fenced, wantFenced) || !slices.Equal(released, wantReleased) {
		t.Fatalf("fences = %v, want both workspaces fenced, then released", f.fleet.fences)
	}
	if recordsAtRelease {
		t.Fatal("a fence was released while the workspace's record still stood")
	}
}

func TestForgetRepositoryStandsDownAWorkspaceRegisteredWhileItWasForgotten(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, _ := forgettableRepository(t, f, "repo-a", "", 0)
	pointGitAt(f, repo.Dir)
	f.db.lateWorkspaces = []ids.WorkspaceID{"late"}

	// Act
	if _, err := f.verbs.ForgetRepository(context.Background(), repo.Dir); err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}

	// Assert
	if len(f.fleet.stopped) != 1 || f.fleet.stopped[0].WS != "late" {
		t.Fatalf("stopped = %+v, want the late workspace stood down", f.fleet.stopped)
	}
	requireRecord(t, f, "warn", opForgetRepository, "a workspace registered while its repository was being forgotten went with it; standing its session down")
}

// A space's lead runs a session like any workspace, so a forget stands a live
// one down before the records go, and its deletion is no late arrival.
func TestForgetRepositoryStandsDownASubsectionLeadsLiveSession(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, _ := forgettableRepository(t, f, "repo-a", "", 0)
	pointGitAt(f, repo.Dir)
	lead := wsm.Workspace{ID: "later-lead", Dir: worktreeDir(t), Repo: repo.ID, Name: "later", Leads: wsm.SpaceSubsection}
	f.db.with(lead)
	f.fleet.live[lead.ID] = true

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), repo.Dir)

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}
	if len(f.fleet.stopped) != 1 || f.fleet.stopped[0].WS != lead.ID {
		t.Fatalf("stopped = %+v, want the lead's live session stood down", f.fleet.stopped)
	}
	for _, r := range f.log.logger.Records() {
		if r.Level == "warn" && r.Operation == opForgetRepository {
			t.Fatalf("record = %+v, want no late arrival warned of", r)
		}
	}
}

func TestForgetRepositoryRefusesARepositoryItDoesNotKnow(t *testing.T) {
	// Arrange
	f := newFixture(t)
	dir := worktreeDir(t)
	pointGitAt(f, dir)

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), dir)

	// Assert
	refusal := asRefusal(t, err, ArmUnknownRepository)
	if refusal.Fields["dir"] != dir {
		t.Fatalf("refusal dir = %v, want %s", refusal.Fields["dir"], dir)
	}
}

func TestForgetRepositoryRefusesAPathOutsideEveryRepository(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.git.outsideEveryRepository = true

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), repoFile(t, t.TempDir()))

	// Assert
	asRefusal(t, err, ArmNotInARepository)
}

// TestForgetRepositoryRefusalsChangeNothing pins that every refusal is judged
// before any session is stood down or any record deleted.
func TestForgetRepositoryRefusalsChangeNothing(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture, ws wsm.Workspace)
		arm     string
	}{
		{name: "a merge the driver is running", arm: ArmMergePending, arrange: func(f *fixture, ws wsm.Workspace) {
			f.merge.facts[ws.ID] = footer.MergeFacts{State: "merging"}
		}},
		{name: "a merge standing on its queue", arm: ArmMergePending, arrange: func(f *fixture, ws wsm.Workspace) {
			f.db.mergeQueues = map[wsm.RepoKey][]wsm.MergeQueueEntry{"/repo/.git": {{Workspace: ws.ID, State: wsm.MergeAdmitted}}}
		}},
		{name: "a workspace handed to a successor", arm: ArmTransferringAway, arrange: func(f *fixture, _ wsm.Workspace) {
			f.owner.standing = StandingTransferringAway
		}},
		{name: "a workspace not yet adopted", arm: ArmNotYetAdopted, arrange: func(f *fixture, _ wsm.Workspace) {
			f.owner.standing = StandingNotYetAdopted
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			repo, workspaces := forgettableRepository(t, f, "repo-a", "", 1)
			pointGitAt(f, repo.Dir)
			f.fleet.live[workspaces[0].ID] = true
			tt.arrange(f, workspaces[1])

			// Act
			_, err := f.verbs.ForgetRepository(context.Background(), repo.Dir)

			// Assert
			asRefusal(t, err, tt.arm)
			if len(f.fleet.stopped) != 0 || len(f.fleet.fences) != 0 || len(f.db.forgottenRepositories) != 0 {
				t.Fatalf("stopped %v, fenced %v, forgot %v; want nothing changed", f.fleet.stopped, f.fleet.fences, f.db.forgottenRepositories)
			}
		})
	}
}

func TestForgetRepositoryNamesThePendingMergesWorkspace(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, workspaces := forgettableRepository(t, f, "repo-a", "", 0)
	pointGitAt(f, repo.Dir)
	f.merge.facts[workspaces[0].ID] = footer.MergeFacts{State: "queued"}

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), repo.Dir)

	// Assert
	refusal := asRefusal(t, err, ArmMergePending)
	if refusal.Fields["merge_state"] != "queued" || refusal.Fields["workspace"] == nil {
		t.Fatalf("refusal fields = %+v, want the workspace and its merge state", refusal.Fields)
	}
}

func TestForgetRepositoryAnswersAMergeTheDeletionRefusedAsMergePending(t *testing.T) {
	// Arrange
	f := newFixture(t)
	repo, _ := forgettableRepository(t, f, "repo-a", "", 0)
	pointGitAt(f, repo.Dir)
	f.db.forgetRepositoryErr = fmt.Errorf("wsm: repository repo-a has 1 merge-queue entries: %w", wsm.ErrRepositoryInUse)

	// Act
	_, err := f.verbs.ForgetRepository(context.Background(), repo.Dir)

	// Assert
	asRefusal(t, err, ArmMergePending)
}

func TestForgetRepositoryFailuresKeepTheRepositoryAndSaySo(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture, ws wsm.Workspace)
		message string
	}{
		{name: "the registered repositories cannot be read", message: "could not read the registered repositories; nothing was forgotten", arrange: func(f *fixture, _ wsm.Workspace) {
			f.db.listRepositoriesErr = errFake
		}},
		{name: "the registered workspaces cannot be read", message: "could not read the registered workspaces; nothing was forgotten", arrange: func(f *fixture, _ wsm.Workspace) {
			f.db.listWorkspacesErr = errFake
		}},
		{name: "the merge queues cannot be read", message: "could not read whether the workspace has a merge pending; nothing was forgotten", arrange: func(f *fixture, _ wsm.Workspace) {
			f.db.mergeQueuesErr = errFake
		}},
		{name: "a start under way will not end", message: "a workspace's start under way did not end; the repository was not forgotten", arrange: func(f *fixture, _ wsm.Workspace) {
			f.fleet.fenceErr = errFake
		}},
		{name: "a session will not stand down", message: "the workspace's session could not be stood down; the repository was not forgotten", arrange: func(f *fixture, ws wsm.Workspace) {
			f.fleet.live[ws.ID] = true
			f.fleet.stopErr = errFake
		}},
		{name: "the registry deletion fails", message: "could not delete the repository's records; it is still registered", arrange: func(f *fixture, _ wsm.Workspace) {
			f.db.forgetRepositoryErr = errFake
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			repo, workspaces := forgettableRepository(t, f, "repo-a", "", 0)
			pointGitAt(f, repo.Dir)
			tt.arrange(f, workspaces[0])

			// Act
			_, err := f.verbs.ForgetRepository(context.Background(), repo.Dir)

			// Assert
			if !errors.Is(err, errFake) {
				t.Fatalf("ForgetRepository = %v, want the failure wrapped", err)
			}
			if _, refused := AsRefusal(err); refused {
				t.Fatalf("ForgetRepository = refusal %v, want a failure", err)
			}
			if len(f.db.forgottenRepositories) != 0 {
				t.Fatalf("forgot %v, want the repository kept", f.db.forgottenRepositories)
			}
			requireRecord(t, f, "error", opForgetRepository, tt.message)
		})
	}
}

func TestForgetRepositoriesUnderForgetsEveryRepositoryUnderTheDirectoryAndNoOther(t *testing.T) {
	// Arrange
	f := newFixture(t)
	root := worktreeDir(t)
	sibling := root + "-sibling"
	forgettableRepository(t, f, "inside-a", root, 1)
	forgettableRepository(t, f, "inside-b", root, 0)
	forgettableRepository(t, f, "outside", sibling, 0)

	// Act
	forgotten, err := f.verbs.ForgetRepositoriesUnder(context.Background(), root)

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepositoriesUnder: %v", err)
	}
	if want := []ids.RepoID{"inside-a", "inside-b"}; !slices.Equal(f.db.forgottenRepositories, want) {
		t.Fatalf("forgotten = %v, want %v", f.db.forgottenRepositories, want)
	}
	if len(forgotten) != 2 || len(forgotten[0].Workspaces) != 2 || len(forgotten[1].Workspaces) != 1 {
		t.Fatalf("ForgetRepositoriesUnder = %+v, want both repositories with their workspaces", forgotten)
	}
}

func TestForgetRepositoriesUnderAnEmptyDirectoryForgetsNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	forgettableRepository(t, f, "elsewhere", "", 0)

	// Act
	forgotten, err := f.verbs.ForgetRepositoriesUnder(context.Background(), t.TempDir())

	// Assert
	if err != nil || len(forgotten) != 0 || len(f.db.forgottenRepositories) != 0 {
		t.Fatalf("ForgetRepositoriesUnder = (%v, %v), forgot %v; want nothing", forgotten, err, f.db.forgottenRepositories)
	}
	requireRecord(t, f, "info", opForgetRepository, "no registered repository lies under the directory; nothing was forgotten")
}

func TestForgetRepositoriesUnderARelativeDirectoryIsUnreadable(t *testing.T) {
	// Arrange: a relative directory is never resolved against the daemon's
	// working directory.
	f := newFixture(t)

	// Act
	_, err := f.verbs.ForgetRepositoriesUnder(context.Background(), "ChessCom")

	// Assert
	asRefusal(t, err, ArmUnreadablePath)
}

func TestForgetRepositoriesUnderAMissingDirectoryForgetsNothing(t *testing.T) {
	// Arrange: a directory that is not there holds no registered repository,
	// which is an answer rather than a refusal.
	f := newFixture(t)

	// Act
	forgotten, err := f.verbs.ForgetRepositoriesUnder(context.Background(), filepath.Join(t.TempDir(), "absent"))

	// Assert
	if err != nil || len(forgotten) != 0 {
		t.Fatalf("ForgetRepositoriesUnder = (%v, %v), want nothing forgotten", forgotten, err)
	}
}

// TestForgetRepositoriesUnderARefusalAnywhereForgetsNothing pins that a
// refusal of the LAST repository keeps the first from being forgotten too.
func TestForgetRepositoriesUnderARefusalAnywhereForgetsNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	root := worktreeDir(t)
	_, first := forgettableRepository(t, f, "inside-a", root, 0)
	_, second := forgettableRepository(t, f, "inside-b", root, 0)
	f.fleet.live[first[0].ID] = true
	f.merge.facts[second[0].ID] = footer.MergeFacts{State: "merging"}

	// Act
	_, err := f.verbs.ForgetRepositoriesUnder(context.Background(), root)

	// Assert
	asRefusal(t, err, ArmMergePending)
	if len(f.db.forgottenRepositories) != 0 || len(f.fleet.stopped) != 0 {
		t.Fatalf("forgot %v, stopped %v; want nothing changed", f.db.forgottenRepositories, f.fleet.stopped)
	}
}

func TestDirIsUnder(t *testing.T) {
	tests := []struct {
		dir, root string
		want      bool
	}{
		{"/a/b", "/a/b", true},
		{"/a/b/c", "/a/b", true},
		{"/a/b/c", "/a/b/", true},
		{"/a/bc", "/a/b", false},
		{"/a", "/a/b", false},
	}
	for _, tt := range tests {
		t.Run(tt.dir+" under "+tt.root, func(t *testing.T) {
			// Act
			got := dirIsUnder(tt.dir, tt.root)

			// Assert
			if got != tt.want {
				t.Fatalf("dirIsUnder(%q, %q) = %v, want %v", tt.dir, tt.root, got, tt.want)
			}
		})
	}
}
