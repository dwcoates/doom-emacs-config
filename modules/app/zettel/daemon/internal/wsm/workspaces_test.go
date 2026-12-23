package wsm

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/sqlrows"
)

func TestNormalizeDirCollapsesEverySpelling(t *testing.T) {
	base := t.TempDir()
	canonical, err := normalizeDir(base)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	if err := os.MkdirAll(filepath.Join(base, "sub"), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	tests := []struct {
		name    string
		spelled string
	}{
		{name: "plain", spelled: base},
		{name: "trailing slash", spelled: base + string(filepath.Separator)},
		{name: "dot element", spelled: filepath.Join(base, ".")},
		{name: "parent element", spelled: filepath.Join(base, "sub", "..")},
		{name: "doubled separator", spelled: base + string(filepath.Separator) + string(filepath.Separator)},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange / Act
			got, err := normalizeDir(tc.spelled)

			// Assert
			if err != nil {
				t.Fatalf("normalizeDir(%q): %v", tc.spelled, err)
			}
			if got != canonical {
				t.Fatalf("normalizeDir(%q) = %q, want %q", tc.spelled, got, canonical)
			}
		})
	}
}

func TestNormalizeDirResolvesASymlink(t *testing.T) {
	// Arrange
	base := t.TempDir()
	real := filepath.Join(base, "real")
	if err := os.Mkdir(real, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	link := filepath.Join(base, "link")
	if err := os.Symlink(real, link); err != nil {
		t.Fatalf("symlink: %v", err)
	}

	// Act
	viaLink, err := normalizeDir(link)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	viaReal, err := normalizeDir(real)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}

	// Assert
	if viaLink != viaReal {
		t.Fatalf("normalizeDir via symlink = %q, want %q", viaLink, viaReal)
	}
}

func TestNormalizeDirResolvesASymlinkedAncestorOfAnAbsentLeaf(t *testing.T) {
	// Arrange
	base := t.TempDir()
	real := filepath.Join(base, "real")
	if err := os.Mkdir(real, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	link := filepath.Join(base, "link")
	if err := os.Symlink(real, link); err != nil {
		t.Fatalf("symlink: %v", err)
	}
	resolvedReal, err := normalizeDir(real)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}

	// Act
	got, err := normalizeDir(filepath.Join(link, "absent"))

	// Assert
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	if want := filepath.Join(resolvedReal, "absent"); got != want {
		t.Fatalf("normalizeDir = %q, want %q", got, want)
	}
}

func TestNormalizeDirRefusesAnEmptyPath(t *testing.T) {
	// Arrange / Act
	_, err := normalizeDir("")

	// Assert
	if err == nil {
		t.Fatalf("normalizeDir(\"\") succeeded")
	}
}

func TestRegisterWorkspaceMintsIdentitiesOnFirstSight(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	dir := t.TempDir()

	// Act
	ws, created, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{Name: "one", Branch: "b", ParentBranch: "master", RepoDir: dir})

	// Assert
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if !created {
		t.Fatalf("created = false on first sight")
	}
	if len(ws.ID) != IDLength || len(ws.Repo) != IDLength {
		t.Fatalf("minted ids = %q/%q, want %d characters each", ws.ID, ws.Repo, IDLength)
	}
}

func TestRegisterWorkspaceRecordsTheParentWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	parentDir := t.TempDir()
	parent, _, err := s.RegisterWorkspace(context.Background(), parentDir, RegisterFacts{Branch: "parent", RepoDir: parentDir})
	if err != nil {
		t.Fatalf("RegisterWorkspace(parent): %v", err)
	}
	childDir := t.TempDir()

	// Act
	child, _, err := s.RegisterWorkspace(context.Background(), childDir, RegisterFacts{
		Branch: "child", RepoDir: parentDir, Parent: &parent.ID, RequestedBy: &parent.ID})
	if err != nil {
		t.Fatalf("RegisterWorkspace(child): %v", err)
	}
	loaded, err := s.Workspace(context.Background(), child.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}

	// Assert
	if loaded.Parent == nil || *loaded.Parent != parent.ID {
		t.Fatalf("parent = %v, want %q", loaded.Parent, parent.ID)
	}
}

func TestRegisterWorkspaceLeavesTheParentUnsetWhenNoneIsNamed(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	dir := t.TempDir()

	// Act
	ws, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{Branch: "b", RepoDir: dir})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	loaded, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}

	// Assert
	if loaded.Parent != nil {
		t.Fatalf("parent = %q, want none for a workspace spawned from nothing", *loaded.Parent)
	}
}

func TestRegisterWorkspaceLeavesLastActivityUnset(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	dir := t.TempDir()

	// Act — a freshly registered workspace has taken no turn yet.
	ws, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{Branch: "b", RepoDir: dir})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	loaded, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}

	// Assert — nil last activity, which the when-column reads as "fall back to
	// created", never a zero instant.
	if loaded.LastActivityAt != nil {
		t.Fatalf("last activity = %v, want none for a never-active workspace", loaded.LastActivityAt)
	}
}

func TestRegisterWorkspaceIsIdempotentAcrossDirSpellings(t *testing.T) {
	base := t.TempDir()
	if err := os.MkdirAll(filepath.Join(base, "sub"), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	tests := []struct {
		name    string
		spelled string
	}{
		{name: "trailing slash", spelled: base + string(filepath.Separator)},
		{name: "dot element", spelled: filepath.Join(base, ".")},
		{name: "parent element", spelled: filepath.Join(base, "sub", "..")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			first, _, err := s.RegisterWorkspace(context.Background(), base, RegisterFacts{RepoDir: base})
			if err != nil {
				t.Fatalf("RegisterWorkspace: %v", err)
			}

			// Act
			again, created, err := s.RegisterWorkspace(context.Background(), tc.spelled, RegisterFacts{RepoDir: base})

			// Assert
			if err != nil {
				t.Fatalf("RegisterWorkspace(%q): %v", tc.spelled, err)
			}
			if created {
				t.Fatalf("created = true for %q, want the existing record", tc.spelled)
			}
			if again.ID != first.ID {
				t.Fatalf("id = %q, want %q", again.ID, first.ID)
			}
		})
	}
}

func TestRegisterWorkspaceSharesOneRepoAcrossWorktrees(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := t.TempDir()
	main := registerMain(t, s, repo)

	// Act
	first, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{RepoDir: repo})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	second, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{RepoDir: repo})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}

	// Assert
	if first.Repo != main.Repo || second.Repo != main.Repo {
		t.Fatalf("repo ids = %q, %q and %q, want one shared identity", main.Repo, first.Repo, second.Repo)
	}
}

func TestRegisteringTheMainWorktreeMintsTheRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := t.TempDir()

	// Act
	main, created, err := s.RegisterWorkspace(context.Background(), repo, RegisterFacts{RepoDir: repo, DefaultBranch: "main"})

	// Assert
	if err != nil || !created {
		t.Fatalf("RegisterWorkspace(main worktree) = created %v, %v; want a minted workspace", created, err)
	}
	if got := scalar[string](t, s, `SELECT default_branch FROM repositories WHERE id = ?`, main.Repo); got != "main" {
		t.Fatalf("repository default branch = %q, want main", got)
	}
}

func TestALinkedWorktreeOfAnUnknownRepositoryIsRefusedWritingNothing(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{RepoDir: t.TempDir()})

	// Assert
	if !errors.Is(err, ErrMainWorktreeUnregistered) {
		t.Fatalf("RegisterWorkspace(linked worktree, unknown repository) = %v, want ErrMainWorktreeUnregistered", err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM repositories`); n != 0 {
		t.Fatalf("repository rows = %d after the refusal, want none", n)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspaces`); n != 0 {
		t.Fatalf("workspace rows = %d after the refusal, want none", n)
	}
}

func TestAWorkspaceBornClosedCarriesItsCloseRecord(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := t.TempDir()
	registerMain(t, s, repo)
	closure := Finish{At: instant, By: FinishByDaemon, Outcome: OutcomeAbandoned}

	// Act: a linked worktree, since a repository's lead is never closed.
	got, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{RepoDir: repo, Branch: "feature", ParentBranch: "master", Finish: &closure})

	// Assert
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	stored, err := s.Workspace(context.Background(), got.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	for name, ws := range map[string]Workspace{"answered": got, "stored": stored} {
		if !ws.Finished || ws.Finish == nil || ws.Finish.By != FinishByDaemon || !ws.Finish.At.Equal(instant) {
			t.Fatalf("%s workspace = closed %v closure %+v, want closed by the daemon at %v", name, ws.Finished, ws.Finish, instant)
		}
	}
}

func TestABornClosedRegistrationWithAnUndeclaredCauseIsRefusedWritingNothing(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := t.TempDir()

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), repo, RegisterFacts{RepoDir: repo, Finish: &Finish{At: instant, By: "nobody", Outcome: OutcomeAbandoned}})

	// Assert
	if err == nil {
		t.Fatal("RegisterWorkspace with an undeclared close cause succeeded")
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspaces`); n != 0 {
		t.Fatalf("workspace rows = %d after the refusal, want none", n)
	}
}

func TestAnAnnouncementOfAnOpenWorkspaceIgnoresABornClosedFact(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := t.TempDir()
	open, _, err := s.RegisterWorkspace(context.Background(), repo, RegisterFacts{RepoDir: repo})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}

	// Act
	again, created, err := s.RegisterWorkspace(context.Background(), repo, RegisterFacts{RepoDir: repo, Finish: &Finish{At: instant, By: FinishByDaemon, Outcome: OutcomeAbandoned}})

	// Assert
	if err != nil || created || again.ID != open.ID || again.Finished {
		t.Fatalf("RegisterWorkspace again = %+v created %v err %v, want the open row answered unchanged", again, created, err)
	}
}

func TestRegisterWorkspaceNamesTheMainWorktreeAfterItsRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	dir := filepath.Join(t.TempDir(), "derived")
	if err := os.Mkdir(dir, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}

	// Act
	ws, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{RepoDir: dir})

	// Assert
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if ws.Name != "main (derived)" {
		t.Fatalf("name = %q, want %q", ws.Name, "main (derived)")
	}
}

func TestRegisterWorkspaceDerivesALinkedWorktreesNameFromItsDir(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	root := t.TempDir()
	main := filepath.Join(root, "repo")
	linked := filepath.Join(root, "linked")
	for _, dir := range []string{main, linked} {
		if err := os.Mkdir(dir, 0o755); err != nil {
			t.Fatalf("mkdir: %v", err)
		}
	}
	if _, _, err := s.RegisterWorkspace(context.Background(), main, RegisterFacts{RepoDir: main}); err != nil {
		t.Fatalf("RegisterWorkspace main: %v", err)
	}

	// Act
	ws, _, err := s.RegisterWorkspace(context.Background(), linked, RegisterFacts{RepoDir: main})

	// Assert
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if ws.Name != "linked" {
		t.Fatalf("name = %q, want %q", ws.Name, "linked")
	}
}

func TestRegisterWorkspaceRefusesAnEmptyDir(t *testing.T) {
	// Arrange
	s, log := testStore(t)

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), "", RegisterFacts{RepoDir: t.TempDir()})

	// Assert
	if err == nil {
		t.Fatalf("RegisterWorkspace with no dir succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.register_workspace", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestWorkspaceRefusesAnUnknownId(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.Workspace(context.Background(), WorkspaceID("absent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Workspace = %v, want ErrNotFound", err)
	}
}

func TestWorkspaceRoundTripsEveryFact(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	registered := testWorkspace(t, s)

	// Act
	got, err := s.Workspace(context.Background(), registered.ID)

	// Assert
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Dir != registered.Dir || got.Name != "sample" || got.Branch != "feature" || got.ParentBranch != "master" {
		t.Fatalf("workspace = %+v, want the registered facts", got)
	}
}

func TestWorkspaceByDirFindsAnyDirSpelling(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	registered := testWorkspace(t, s)

	// Act
	got, err := s.WorkspaceByDir(context.Background(), registered.Dir+string(filepath.Separator))

	// Assert
	if err != nil {
		t.Fatalf("WorkspaceByDir: %v", err)
	}
	if got.ID != registered.ID {
		t.Fatalf("id = %q, want %q", got.ID, registered.ID)
	}
}

func TestWorkspaceByDirRefusesAnUnregisteredDir(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.WorkspaceByDir(context.Background(), t.TempDir())

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("WorkspaceByDir = %v, want ErrNotFound", err)
	}
}

func TestListWorkspacesLoadsEveryRecord(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	testWorkspace(t, s)
	testWorkspace(t, s)

	// Act
	got, err := s.ListWorkspaces(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("ListWorkspaces: %v", err)
	}
	// The two workspaces, and the merge queue lead and the one-shots lead each
	// of their repositories carries.
	if len(got) != 6 {
		t.Fatalf("loaded %d workspaces, want 6", len(got))
	}
}

func TestListWorkspacesFailsWholeOnACorruptRow(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	testWorkspace(t, s)
	broken := testWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET priority = 99 WHERE id = ?`, broken.ID)

	// Act
	got, err := s.ListWorkspaces(context.Background())

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Table != "workspaces" || refusal.Field != "priority" {
		t.Fatalf("ListWorkspaces = %v, want a *DecodeError naming workspaces.priority", err)
	}
	if got != nil {
		t.Fatalf("loaded %d workspaces alongside the refusal, want none", len(got))
	}
	if !loggedOperation(log, "daemon.wsm.list_workspaces", "error") {
		t.Fatalf("the decode failure was not logged at error: %v", log.Records())
	}
}

func TestListRepositoriesLoadsEveryRecord(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	testWorkspace(t, s)
	testWorkspace(t, s)

	// Act
	got, err := s.ListRepositories(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("ListRepositories: %v", err)
	}
	if len(got) != 2 {
		t.Fatalf("loaded %d repositories, want 2", len(got))
	}
}

func TestMarkClosedRecordsTheTeardown(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)

	// Act
	if err := s.MarkFinished(context.Background(), ws.ID, Finish{At: time.Now(), By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if !got.Finished {
		t.Fatalf("closed = false after MarkFinished")
	}
}

func TestMarkClosedRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.MarkFinished(context.Background(), WorkspaceID("absent"), Finish{At: time.Now(), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("MarkFinished = %v, want ErrNotFound", err)
	}
}

func TestCloseAndReopenOwnership(t *testing.T) {
	claimed := NewInstanceID()
	tests := []struct {
		name      string
		write     func(ctx context.Context, s *store, id WorkspaceID) error
		wantOwner *InstanceID // the serving owner the write leaves
		wantPID   bool        // whether the spawned shim pid survives the write
	}{
		{
			name: "a close releases serving and clears the spawned shim pid",
			write: func(ctx context.Context, s *store, id WorkspaceID) error {
				return s.MarkFinished(ctx, id, Finish{At: time.Now(), By: FinishByUser, Outcome: OutcomeAbandoned})
			},
			wantOwner: nil,
			wantPID:   false,
		},
		{
			name:      "a reopen of an open row claims serving for the reopener and keeps the spawned shim pid",
			write:     func(ctx context.Context, s *store, id WorkspaceID) error { return s.Reopen(ctx, id, testServing) },
			wantOwner: ptr(testServing),
			wantPID:   true,
		},
		{
			name: "a reopen of a closed row claims back the serving its close released",
			write: func(ctx context.Context, s *store, id WorkspaceID) error {
				if err := s.MarkFinished(ctx, id, Finish{At: time.Now(), By: FinishByDaemon, Outcome: OutcomeAbandoned}); err != nil {
					return err
				}
				return s.Reopen(ctx, id, testServing)
			},
			wantOwner: ptr(testServing),
			wantPID:   false,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			ctx := context.Background()
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			if err := s.ClaimServing(ctx, ws.ID, claimed); err != nil {
				t.Fatalf("ClaimServing: %v", err)
			}
			spawn := ProcessIdentity{PID: 63777, StartUnixMicros: 1795284061244774}
			if err := s.SetSpawnedShim(ctx, ws.ID, &spawn); err != nil {
				t.Fatalf("SetSpawnedShim: %v", err)
			}

			// Act
			if err := tt.write(ctx, s, ws.ID); err != nil {
				t.Fatalf("write: %v", err)
			}

			// Assert
			owner, err := s.Serving(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Serving: %v", err)
			}
			got, err := s.Workspace(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if describeOwner(owner) != describeOwner(tt.wantOwner) {
				t.Fatalf("serving owner = %s, want %s", describeOwner(owner), describeOwner(tt.wantOwner))
			}
			if (got.SpawnedShim != nil) != tt.wantPID {
				t.Fatalf("spawned shim = %v, want present=%v", got.SpawnedShim, tt.wantPID)
			}
		})
	}
}

// describeOwner spells a serving owner for a comparison and its failure.
func describeOwner(owner *InstanceID) string {
	if owner == nil {
		return "none"
	}
	return string(*owner)
}

func TestReopenRefusesAnEmptyServingInstance(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, log := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Act
	err := s.Reopen(ctx, ws.ID, "")

	// Assert
	if err == nil {
		t.Fatalf("Reopen with no instance succeeded, want a refusal")
	}
	if !loggedOperation(log, "daemon.wsm.reopen", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	got, err := s.Workspace(ctx, ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if !got.Finished {
		t.Fatalf("the refused re-open opened the row")
	}
}

func TestSetAttentionRecordsTheMarker(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	if err := s.SetAttention(context.Background(), ws.ID, true); err != nil {
		t.Fatalf("SetAttention: %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if !got.Attention {
		t.Fatalf("attention = false after SetAttention(true)")
	}
}

func TestSetMergedAtPersistsTheInstant(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	if err := s.SetMergedAt(context.Background(), ws.ID, instant, nil); err != nil {
		t.Fatalf("SetMergedAt: %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.MergedAt == nil || !got.MergedAt.Equal(instant) {
		t.Fatalf("merged at = %v, want %v", got.MergedAt, instant)
	}
}

func TestSetPriorityStoresADeclaredArm(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	want := PriorityP1

	// Act
	if err := s.SetPriority(context.Background(), ws.ID, &want); err != nil {
		t.Fatalf("SetPriority: %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Priority == nil || *got.Priority != want {
		t.Fatalf("priority = %v, want %v", got.Priority, want)
	}
}

func TestSetPriorityClearsIt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	set := PriorityP2
	if err := s.SetPriority(context.Background(), ws.ID, &set); err != nil {
		t.Fatalf("SetPriority: %v", err)
	}

	// Act
	if err := s.SetPriority(context.Background(), ws.ID, nil); err != nil {
		t.Fatalf("SetPriority(nil): %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Priority != nil {
		t.Fatalf("priority = %v after clearing, want nil", *got.Priority)
	}
}

func TestSetPriorityRefusesAnUndeclaredArm(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	bogus := Priority(99)

	// Act
	err := s.SetPriority(context.Background(), ws.ID, &bogus)

	// Assert
	if err == nil {
		t.Fatalf("SetPriority with an undeclared arm succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.set_priority", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestANewWorkspaceIsShown(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	ws := testWorkspace(t, s)

	// Assert
	if ws.Backlogged {
		t.Fatalf("a newly registered workspace is backlogged")
	}
}

func TestSetBackloggedIsReadBack(t *testing.T) {
	tests := []struct {
		name   string
		writes []bool
		want   bool
	}{
		{name: "hiding a workspace", writes: []bool{true}, want: true},
		{name: "showing a backlogged workspace again", writes: []bool{true, false}, want: false},
		{name: "hiding a backlogged workspace again", writes: []bool{true, true}, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)

			// Act
			for _, backlogged := range tt.writes {
				if err := s.SetBacklogged(context.Background(), ws.ID, backlogged, time.Unix(1_700_000_000, 0)); err != nil {
					t.Fatalf("SetBacklogged(%v): %v", backlogged, err)
				}
			}

			// Assert
			got, err := s.Workspace(context.Background(), ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if got.Backlogged != tt.want {
				t.Fatalf("backlogged = %v, want %v", got.Backlogged, tt.want)
			}
		})
	}
}

func TestSetBackloggedRecordsWhenTheWorkspaceWasBacklogged(t *testing.T) {
	first, second := time.Unix(1_700_000_000, 0), time.Unix(1_700_000_600, 0)
	tests := []struct {
		name   string
		writes []struct {
			backlogged bool
			at         time.Time
		}
		want *time.Time
	}{
		{name: "hiding stamps the instant", writes: []struct {
			backlogged bool
			at         time.Time
		}{{true, first}}, want: &first},
		{name: "hiding again re-stamps the latest hide", writes: []struct {
			backlogged bool
			at         time.Time
		}{{true, first}, {true, second}}, want: &second},
		{name: "showing clears the instant", writes: []struct {
			backlogged bool
			at         time.Time
		}{{true, first}, {false, second}}, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)

			// Act
			for _, w := range tt.writes {
				if err := s.SetBacklogged(context.Background(), ws.ID, w.backlogged, w.at); err != nil {
					t.Fatalf("SetBacklogged(%v): %v", w.backlogged, err)
				}
			}

			// Assert
			got, err := s.Workspace(context.Background(), ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if (got.BackloggedAt == nil) != (tt.want == nil) || got.BackloggedAt != nil && !got.BackloggedAt.Equal(*tt.want) {
				t.Fatalf("backlogged at = %v, want %v", got.BackloggedAt, tt.want)
			}
		})
	}
}

func TestABackloggedRowWithNoHideInstantIsCorrupt(t *testing.T) {
	// Arrange: a row backlogged with no instant, which no write path produces.
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if _, err := s.db().Exec(`UPDATE workspaces SET backlogged = 1, backlogged_at = NULL WHERE id = ?`, ws.ID); err != nil {
		t.Fatalf("corrupting the row: %v", err)
	}

	// Act
	_, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "backlogged_at" {
		t.Fatalf("Workspace = %v, want a backlogged_at DecodeError", err)
	}
}

func TestSetBackloggedRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, log := testStore(t)

	// Act
	err := s.SetBacklogged(context.Background(), WorkspaceID("no-such-workspace"), true, time.Unix(1_700_000_000, 0))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetBacklogged on an unknown workspace = %v, want ErrNotFound", err)
	}
	if !loggedOperation(log, "daemon.wsm.set_backlogged", "debug") {
		t.Fatalf("the missed write was not recorded under its operation: %v", log.Records())
	}
}

func TestSetCurrentSelectsExactlyOneWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	first := testWorkspace(t, s)
	second := testWorkspace(t, s)
	if err := s.SetCurrent(context.Background(), first.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Act
	if err := s.SetCurrent(context.Background(), second.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Assert
	got, err := s.Current(context.Background())
	if err != nil {
		t.Fatalf("Current: %v", err)
	}
	if got == nil || *got != second.ID {
		t.Fatalf("current = %v, want %q", got, second.ID)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE is_current = 1`); n != 1 {
		t.Fatalf("%d workspaces are current, want exactly 1", n)
	}
}

func TestWorkspaceReadsWhetherItIsCurrent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	first := testWorkspace(t, s)
	second := testWorkspace(t, s)
	if err := s.SetCurrent(context.Background(), first.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Act
	if err := s.SetCurrent(context.Background(), second.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Assert
	gotFirst, err := s.Workspace(context.Background(), first.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	gotSecond, err := s.Workspace(context.Background(), second.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if gotFirst.Current || !gotSecond.Current {
		t.Fatalf("Current = %v, %v; want false, true", gotFirst.Current, gotSecond.Current)
	}
}

func TestSetCurrentStampsLastSelected(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	if err := s.SetCurrent(context.Background(), ws.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.LastSelectedAt == nil || !got.LastSelectedAt.Equal(instant) {
		t.Fatalf("last selected at = %v, want %v", got.LastSelectedAt, instant)
	}
}

func TestSetCurrentKeepingLastSelectedLeavesTheInstant(t *testing.T) {
	tests := []struct {
		name  string
		prior *time.Time
	}{
		{"a stamped workspace keeps its instant", &instant},
		{"a never-selected workspace stays unstamped", nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			other := testWorkspace(t, s)
			if tt.prior != nil {
				if err := s.SetCurrent(context.Background(), ws.ID, *tt.prior); err != nil {
					t.Fatalf("SetCurrent: %v", err)
				}
			}
			if err := s.SetCurrent(context.Background(), other.ID, instant.Add(time.Hour)); err != nil {
				t.Fatalf("SetCurrent: %v", err)
			}

			// Act
			if err := s.SetCurrentKeepingLastSelected(context.Background(), ws.ID, instant.Add(2*time.Hour)); err != nil {
				t.Fatalf("SetCurrentKeepingLastSelected: %v", err)
			}

			// Assert
			got, err := s.Workspace(context.Background(), ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if !got.Current {
				t.Fatal("the walked-onto workspace is not current")
			}
			switch {
			case tt.prior == nil && got.LastSelectedAt != nil:
				t.Fatalf("last selected = %v, want unstamped", got.LastSelectedAt)
			case tt.prior != nil && (got.LastSelectedAt == nil || !got.LastSelectedAt.Equal(*tt.prior)):
				t.Fatalf("last selected = %v, want the standing %v", got.LastSelectedAt, *tt.prior)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE is_current = 1`); n != 1 {
				t.Fatalf("%d workspaces are current, want exactly 1", n)
			}
		})
	}
}

func TestSetCurrentKeepingLastSelectedRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	kept := testWorkspace(t, s)
	if err := s.SetCurrent(context.Background(), kept.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Act
	err := s.SetCurrentKeepingLastSelected(context.Background(), WorkspaceID("absent"), instant)

	// Assert — the refusal rolls back the clear, and is recorded under its own operation.
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetCurrentKeepingLastSelected = %v, want ErrNotFound", err)
	}
	got, err := s.Current(context.Background())
	if err != nil {
		t.Fatalf("Current: %v", err)
	}
	if got == nil || *got != kept.ID {
		t.Fatalf("current = %v after the refusal, want %q", got, kept.ID)
	}
	if !loggedOperation(log, "daemon.wsm.set_current_keeping_last_selected", "debug") {
		t.Fatalf("the missed write was not recorded under its operation: %v", log.Records())
	}
}

func TestSetCurrentRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	kept := testWorkspace(t, s)
	if err := s.SetCurrent(context.Background(), kept.ID, instant); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}

	// Act
	err := s.SetCurrent(context.Background(), WorkspaceID("absent"), instant)

	// Assert — the refusal rolls back the clear, so the standing selection holds.
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetCurrent = %v, want ErrNotFound", err)
	}
	got, err := s.Current(context.Background())
	if err != nil {
		t.Fatalf("Current: %v", err)
	}
	if got == nil || *got != kept.ID {
		t.Fatalf("current = %v after the refusal, want %q", got, kept.ID)
	}
}

func TestCurrentReportsNoneWhenNothingIsSelected(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	testWorkspace(t, s)

	// Act
	got, err := s.Current(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Current: %v", err)
	}
	if got != nil {
		t.Fatalf("current = %q, want none", *got)
	}
}

func TestForgetDeletesEveryDependentRecord(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutCreationJob(context.Background(), CreationJob{Workspace: ws.ID, CreatedAt: instant}); err != nil {
		t.Fatalf("PutCreationJob: %v", err)
	}
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	for _, query := range []string{
		`SELECT count(*) FROM workspaces WHERE id = ?`,
		`SELECT count(*) FROM creation_jobs WHERE workspace_id = ?`,
		`SELECT count(*) FROM sessions WHERE workspace_id = ?`,
	} {
		if n := scalar[int](t, s, query, ws.ID); n != 0 {
			t.Fatalf("%q left %d rows, want none", query, n)
		}
	}
}

func TestForgetRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.Forget(context.Background(), WorkspaceID("absent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Forget = %v, want ErrNotFound", err)
	}
}

func TestRegisterWorkspaceRecordsTheRepositoryDefaultBranch(t *testing.T) {
	// Arrange.
	s, _ := testStore(t)
	dir := t.TempDir()

	// Act.
	if _, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{
		Branch: "feature", ParentBranch: "main", RepoDir: dir, DefaultBranch: "main",
	}); err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}

	// Assert.
	repos, err := s.ListRepositories(context.Background())
	if err != nil {
		t.Fatalf("ListRepositories: %v", err)
	}
	if len(repos) != 1 || repos[0].DefaultBranch != "main" {
		t.Fatalf("repositories = %+v, want one whose default branch is main", repos)
	}
}

func TestRegisterWorkspaceKeepsAKnownDefaultBranchWhenNoneIsSupplied(t *testing.T) {
	// Arrange: the first announcement records the branch; the second omits it,
	// which means "not looked up", never "no default branch".
	s, _ := testStore(t)
	repoDir := t.TempDir()
	if _, _, err := s.RegisterWorkspace(context.Background(), repoDir, RegisterFacts{
		RepoDir: repoDir, DefaultBranch: "main",
	}); err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	second := filepath.Join(repoDir, "second")
	if err := os.MkdirAll(second, 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}

	// Act.
	if _, _, err := s.RegisterWorkspace(context.Background(), second, RegisterFacts{RepoDir: repoDir}); err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}

	// Assert.
	repos, err := s.ListRepositories(context.Background())
	if err != nil {
		t.Fatalf("ListRepositories: %v", err)
	}
	if len(repos) != 1 || repos[0].DefaultBranch != "main" {
		t.Fatalf("repositories = %+v, want the recorded default branch kept", repos)
	}
}

// registerUnder registers one workspace at its own directory but under a NAMED
// repository, which is the arrangement every repository-disposition case needs
// and testWorkspace cannot make: it registers each workspace as its own
// repository.
// registerMain registers repoDir's main worktree, idempotently, as the
// repository's open lead: the one registration that mints the repository,
// made first as the daemon makes it when a linked worktree is announced. A
// repository's lead is never closed (leadstaysopen.go).
func registerMain(t *testing.T, s *store, repoDir string) Workspace {
	t.Helper()
	ws, _, err := s.RegisterWorkspace(context.Background(), repoDir, RegisterFacts{
		Branch: "master", ParentBranch: "master", RepoDir: repoDir, DefaultBranch: "master",
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace(main worktree %s): %v", repoDir, err)
	}
	return ws
}

// registerUnder registers a linked worktree under repoDir, after its main
// worktree.
func registerUnder(t *testing.T, s *store, repoDir string) Workspace {
	t.Helper()
	registerMain(t, s, repoDir)
	ws, created, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{
		Name: "sample", Branch: "feature", ParentBranch: "master", RepoDir: repoDir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if !created {
		t.Fatalf("RegisterWorkspace reported an existing record for a fresh dir")
	}
	return ws
}

func TestForgetDisposesOfTheRepositoryOnlyWithItsMainWorktree(t *testing.T) {
	tests := []struct {
		name string
		// forgetMain forgets the main worktree's workspace rather than the
		// linked one, after the linked one is gone.
		forgetMain bool
		// wantRepoRows is how many repository rows survive the forget.
		wantRepoRows int
	}{
		{name: "a linked workspace leaves the repository to its main worktree", forgetMain: false, wantRepoRows: 1},
		{name: "the main worktree as the last workspace takes its repository with it", forgetMain: true, wantRepoRows: 0},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repoDir := t.TempDir()
			linked := registerUnder(t, s, repoDir)
			target := linked
			if test.forgetMain {
				if _, err := s.Forget(context.Background(), linked.ID); err != nil {
					t.Fatalf("Forget(linked): %v", err)
				}
				target = registerMain(t, s, repoDir)
			}

			// Act
			report, err := s.Forget(context.Background(), target.ID)

			// Assert
			if err != nil {
				t.Fatalf("Forget: %v", err)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM repositories WHERE id = ?`, linked.Repo); n != test.wantRepoRows {
				t.Fatalf("repository rows = %d, want %d", n, test.wantRepoRows)
			}
			if reported := report.Repository == linked.Repo; reported != test.forgetMain {
				t.Fatalf("report.Repository = %q, want reported = %v", report.Repository, test.forgetMain)
			}
		})
	}
}

func TestForgetRefusesTheMainWorktreeWhileTheRepositoryHasOtherWorkspaces(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := t.TempDir()
	linked := registerUnder(t, s, repoDir)
	main := registerMain(t, s, repoDir)

	// Act
	_, err := s.Forget(context.Background(), main.ID)

	// Assert
	if !errors.Is(err, ErrMainWorktreeInUse) {
		t.Fatalf("Forget(main worktree) = %v, want ErrMainWorktreeInUse", err)
	}
	for _, kept := range []Workspace{main, linked} {
		if _, err := s.Workspace(context.Background(), kept.ID); err != nil {
			t.Fatalf("Workspace(%s) after the refusal: %v, want it kept", kept.Name, err)
		}
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM repositories WHERE id = ?`, main.Repo); n != 1 {
		t.Fatalf("repository rows = %d after the refusal, want 1", n)
	}
}

func TestForgetTakesTheRepositorysMemberlessLeadsWithItsLead(t *testing.T) {
	// Arrange: a repository with its one-shots space and an empty subsection,
	// and nothing else registered.
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	linked := registerIn(t, s, repoDir, "linked", nil)
	sub := mustSubsection(t, s, linked.Repo, "Empty")
	if _, err := s.Forget(context.Background(), linked.ID); err != nil {
		t.Fatalf("Forget(linked): %v", err)
	}
	main, err := s.WorkspaceByDir(context.Background(), repoDir)
	if err != nil {
		t.Fatalf("WorkspaceByDir(main): %v", err)
	}

	// Act
	report, err := s.Forget(context.Background(), main.ID)

	// Assert
	if err != nil || report.Repository != main.Repo {
		t.Fatalf("Forget(main) = %+v, %v; want the repository forgotten with it", report, err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, main.Repo); n != 0 {
		t.Fatalf("%d workspace rows survive, want the one-shots and %s leads gone too", n, sub.Name)
	}
}

func TestForgetRefusesTheRepositorysLeadWhileASpaceHoldsAMember(t *testing.T) {
	tests := []struct {
		name string
		// file puts MEMBER in one of the repository's spaces.
		file func(t *testing.T, s *store, member Workspace)
	}{
		{name: "a subsection's member", file: func(t *testing.T, s *store, member Workspace) {
			sub := mustSubsection(t, s, member.Repo, "Held")
			mustPlace(t, s, member.ID, &sub.ID, AtEnd{})
		}},
		{name: "a one-shot in the one-shots space", file: func(t *testing.T, s *store, member Workspace) {
			shots, err := oneShotsSubsection(context.Background(), s.db(), member.Repo)
			if err != nil {
				t.Fatalf("oneShotsSubsection: %v", err)
			}
			mustPlace(t, s, member.ID, &shots.ID, AtEnd{})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repoDir := arrangeRepo(t, "repo")
			member := registerIn(t, s, repoDir, "member", nil)
			tt.file(t, s, member)
			main, err := s.WorkspaceByDir(context.Background(), repoDir)
			if err != nil {
				t.Fatalf("WorkspaceByDir(main): %v", err)
			}
			before := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, main.Repo)

			// Act
			_, err = s.Forget(context.Background(), main.ID)

			// Assert: refused, and nothing deleted, the memberless leads included.
			if !errors.Is(err, ErrMainWorktreeInUse) {
				t.Fatalf("Forget(main) = %v, want ErrMainWorktreeInUse", err)
			}
			if after := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, main.Repo); after != before {
				t.Fatalf("workspace rows = %d after the refusal, want the %d before it", after, before)
			}
		})
	}
}

func TestForgetReportsTheForgottenRepositoryDir(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := t.TempDir()
	ws := registerMain(t, s, repoDir)
	want := scalar[string](t, s, `SELECT dir FROM repositories WHERE id = ?`, ws.Repo)

	// Act
	report, err := s.Forget(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Forget: %v", err)
	}
	if report.RepositoryDir != want {
		t.Fatalf("report.RepositoryDir = %q, want %q", report.RepositoryDir, want)
	}
}

func TestForgetLeavesTheOtherWorkspacesAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := t.TempDir()
	ws := registerUnder(t, s, repoDir)
	kept := registerUnder(t, s, repoDir)
	elsewhere := testWorkspace(t, s)

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	for _, survivor := range []Workspace{kept, elsewhere} {
		got, err := s.Workspace(context.Background(), survivor.ID)
		if err != nil {
			t.Fatalf("Workspace(%q): %v", survivor.ID, err)
		}
		if got.Dir != survivor.Dir || got.Repo != survivor.Repo {
			t.Fatalf("workspace %q = %+v, want it unchanged from %+v", survivor.ID, got, survivor)
		}
	}
}

func TestForgetLeavesAnotherRepositoryAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	other := testWorkspace(t, s)

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	if n := scalar[int](t, s, `SELECT count(*) FROM repositories WHERE id = ?`, other.Repo); n != 1 {
		t.Fatalf("the other workspace's repository rows = %d, want 1", n)
	}
}

func TestForgetDeletesTheRepositorysMergeQueuePauseRow(t *testing.T) {
	// Arrange — the pause row is keyed by the repository's DIR, so no foreign
	// key cascade can reach it when the repository record goes.
	s, _ := testStore(t)
	repoDir := t.TempDir()
	ws := registerMain(t, s, repoDir)
	key := RepoKey(scalar[string](t, s, `SELECT dir FROM repositories WHERE id = ?`, ws.Repo))
	if err := s.SetMergeQueuePaused(context.Background(), key, testPause()); err != nil {
		t.Fatalf("SetMergeQueuePaused: %v", err)
	}

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	if n := scalar[int](t, s, `SELECT count(*) FROM merge_queue_repos WHERE repo_key = ?`, string(key)); n != 0 {
		t.Fatalf("merge_queue_repos left %d rows, want none", n)
	}
}

func TestForgetLeavesAReferencedRepositorysPauseRow(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := t.TempDir()
	ws := registerUnder(t, s, repoDir)
	registerUnder(t, s, repoDir)
	key := RepoKey(scalar[string](t, s, `SELECT dir FROM repositories WHERE id = ?`, ws.Repo))
	if err := s.SetMergeQueuePaused(context.Background(), key, testPause()); err != nil {
		t.Fatalf("SetMergeQueuePaused: %v", err)
	}

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	if n := scalar[int](t, s, `SELECT count(*) FROM merge_queue_repos WHERE repo_key = ?`, string(key)); n != 1 {
		t.Fatalf("merge_queue_repos rows = %d, want the referenced repository's row kept", n)
	}
}

func TestForgetWritesNothingWhenTheWorkspaceIsUnknown(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	_, err := s.Forget(context.Background(), WorkspaceID("absent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Forget = %v, want ErrNotFound", err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM repositories WHERE id = ?`, ws.Repo); n != 1 {
		t.Fatalf("a refused Forget removed %d repository rows, want none removed", 1-n)
	}
}

// testSpawn is a recorded spawn's identity.
var testSpawn = ProcessIdentity{PID: 4242, StartUnixMicros: 1795284061244774}

// TestSetSpawnedShimRecordsTheForksIdentityWithoutASession pins the fact the
// whole starting-shim adoption rests on: the spawn is durable, pid and start
// stamp, for a workspace that has NO session row at all, which is exactly the
// state a registered workspace is in when its first shim is forked.
func TestSetSpawnedShimRecordsTheForksIdentityWithoutASession(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	spawn := testSpawn

	// Act
	if err := s.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
		t.Fatalf("SetSpawnedShim: %v", err)
	}
	got, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.SpawnedShim == nil || *got.SpawnedShim != testSpawn {
		t.Fatalf("spawned shim = %v, want %v", got.SpawnedShim, testSpawn)
	}
}

// TestSetSpawnedShimClearsTheRecordedSpawn pins the retraction a stopped
// spawn performs: a record left behind makes the next boot wait out its whole
// adoption bound for a process that is gone.
func TestSetSpawnedShimClearsTheRecordedSpawn(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	spawn := testSpawn
	if err := s.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
		t.Fatalf("SetSpawnedShim: %v", err)
	}

	// Act
	if err := s.SetSpawnedShim(context.Background(), ws.ID, nil); err != nil {
		t.Fatalf("SetSpawnedShim(nil): %v", err)
	}
	got, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.SpawnedShim != nil {
		t.Fatalf("spawned shim = %v, want nil after the spawn was stood down", *got.SpawnedShim)
	}
}

// TestSetSpawnedShimRefusesANonPositivePid pins the refusal: the value is
// handed to the kernel, where 0 and negatives address process groups.
func TestSetSpawnedShimRefusesANonPositivePid(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	zero := ProcessIdentity{PID: 0, StartUnixMicros: 1}

	// Act
	err := s.SetSpawnedShim(context.Background(), ws.ID, &zero)

	// Assert
	if err == nil {
		t.Fatalf("SetSpawnedShim accepted a non-positive pid")
	}
	if !hasRecord(log, "error", "daemon.wsm.set_spawned_shim", "refused a non-positive spawned shim pid") {
		t.Fatalf("no refusal record; records: %v", log.Records())
	}
	got, readErr := s.Workspace(context.Background(), ws.ID)
	if readErr != nil || got.SpawnedShim != nil {
		t.Fatalf("spawned shim = %v (%v), want none written", got.SpawnedShim, readErr)
	}
}

// TestSetSpawnedShimRefusesAnUnknownWorkspace pins that a write matching no
// row is a refusal rather than a silent success.
func TestSetSpawnedShimRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	spawn := testSpawn

	// Act
	err := s.SetSpawnedShim(context.Background(), WorkspaceID("no-such-workspace"), &spawn)

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetSpawnedShim on an unknown workspace = %v, want ErrNotFound", err)
	}
}

// TestRetireSpawnedShim pins the retirement at the shim's announcement: the
// record is cleared only while it still names the announcing spawn, so a
// record another spawn wrote since is that spawn's and stands.
func TestRetireSpawnedShim(t *testing.T) {
	other := ProcessIdentity{PID: testSpawn.PID, StartUnixMicros: testSpawn.StartUnixMicros + 1}
	tests := []struct {
		name        string
		recorded    *ProcessIdentity
		retire      ProcessIdentity
		wantRetired bool
		wantLeft    *ProcessIdentity
	}{
		{name: "the announcing spawn's own record is retired", recorded: &testSpawn, retire: testSpawn,
			wantRetired: true, wantLeft: nil},
		{name: "a record of the same pid with another stamp stands", recorded: &other, retire: testSpawn,
			wantRetired: false, wantLeft: &other},
		{name: "no record retires nothing", recorded: nil, retire: testSpawn,
			wantRetired: false, wantLeft: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			ctx := context.Background()
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			if err := s.SetSpawnedShim(ctx, ws.ID, tt.recorded); err != nil {
				t.Fatalf("SetSpawnedShim: %v", err)
			}

			// Act
			retired, err := s.RetireSpawnedShim(ctx, ws.ID, tt.retire)

			// Assert
			if err != nil {
				t.Fatalf("RetireSpawnedShim: %v", err)
			}
			if retired != tt.wantRetired {
				t.Fatalf("retired = %v, want %v", retired, tt.wantRetired)
			}
			got, err := s.Workspace(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if (got.SpawnedShim == nil) != (tt.wantLeft == nil) || (got.SpawnedShim != nil && *got.SpawnedShim != *tt.wantLeft) {
				t.Fatalf("spawned shim left = %v, want %v", got.SpawnedShim, tt.wantLeft)
			}
		})
	}
}

// TestWorkspaceReadsAPidWithNoStartStampAsNoSpawn pins the read of a record a
// build that kept no stamp wrote: its pid names no process this build can
// tell from a reused pid, so it is no spawn (2026-11-21: such a pid named a
// root daemon and the workspace waited on it forever).
func TestWorkspaceReadsAPidWithNoStartStampAsNoSpawn(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET spawned_shim_pid = 57583, spawned_shim_start = NULL WHERE id = ?`, ws.ID)

	// Act
	got, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.SpawnedShim != nil {
		t.Fatalf("spawned shim = %v, want none for a pid with no start stamp", *got.SpawnedShim)
	}
}

// TestWorkspaceRefusesACorruptSpawnedShimPid pins the decode: a non-positive
// pid on disk is a corrupt row, never a silently dropped value.
func TestWorkspaceRefusesACorruptSpawnedShimPid(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET spawned_shim_pid = 0 WHERE id = ?`, ws.ID)

	// Act
	_, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	var decodeErr *DecodeError
	if !errors.As(err, &decodeErr) {
		t.Fatalf("Workspace = %v, want a DecodeError for a non-positive recorded pid", err)
	}
}

func TestSetResultStoresTheLastTurnResult(t *testing.T) {
	tests := []struct {
		name string
		want TurnResult
	}{
		{name: "a done", want: TurnResult{End: TurnResultDone}},
		{name: "an interrupted", want: TurnResult{End: TurnResultInterrupted}},
		{name: "a failed turn", want: TurnResult{End: TurnResultFailed}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)

			// Act
			if err := s.SetResult(context.Background(), ws.ID, &tt.want); err != nil {
				t.Fatalf("SetResult: %v", err)
			}

			// Assert
			got, err := s.Workspace(context.Background(), ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if got.Result == nil || *got.Result != tt.want {
				t.Fatalf("result = %v, want %v", got.Result, tt.want)
			}
		})
	}
}

func TestSetResultClearsIt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.SetResult(context.Background(), ws.ID, &TurnResult{End: TurnResultDone}); err != nil {
		t.Fatalf("SetResult: %v", err)
	}

	// Act
	if err := s.SetResult(context.Background(), ws.ID, nil); err != nil {
		t.Fatalf("SetResult(nil): %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Result != nil {
		t.Fatalf("result = %v, want none", got.Result)
	}
}

func TestANewWorkspaceHasNoResult(t *testing.T) {
	// Arrange / Act
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Result != nil {
		t.Fatalf("result = %v, want none", got.Result)
	}
}

func TestSetResultRefusesAnUndeclaredArm(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.SetResult(context.Background(), ws.ID, &TurnResult{End: "sideways"})

	// Assert
	if err == nil {
		t.Fatal("SetResult with an undeclared arm succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.set_result", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Result != nil {
		t.Fatalf("result = %v, want nothing stored by a refused write", got.Result)
	}
}

func TestSetResultOfAnUnknownWorkspaceIsNotFound(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.SetResult(context.Background(), "no-such", &TurnResult{End: TurnResultDone})

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetResult = %v, want ErrNotFound", err)
	}
}

func TestACorruptStoredResultFailsTheDecode(t *testing.T) {
	// Arrange: a row whose stored arm this build does not declare.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if _, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET result_end = 'sideways' WHERE id = ?`, ws.ID); err != nil {
		t.Fatalf("corrupt the row: %v", err)
	}

	// Act
	_, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "result_end" {
		t.Fatalf("Workspace = %v, want a result_end decode failure", err)
	}
}

// TestScanRepositoryReadsEveryRepositoryColumn covers the one column list
// both repository reads share: a registered repository reads back whole
// through the single read and the list alike.
func TestScanRepositoryReadsEveryRepositoryColumn(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	listed, err := s.ListRepositories(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("ListRepositories: %v", err)
	}
	if len(listed) != 1 || listed[0].ID != ws.Repo || listed[0].Dir == "" || listed[0].Name == "" {
		t.Fatalf("repositories = %+v, want the workspace's repository read whole", listed)
	}
}

func TestSetRepositoryFoldedIsReadBack(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
	}{{"collapsed", true}, {"expanded", false}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			if err := s.SetRepositoryFolded(context.Background(), ws.Repo, !tt.folded); err != nil {
				t.Fatalf("SetRepositoryFolded: %v", err)
			}

			// Act
			err := s.SetRepositoryFolded(context.Background(), ws.Repo, tt.folded)

			// Assert
			if err != nil {
				t.Fatalf("SetRepositoryFolded: %v", err)
			}
			listed, _ := s.ListRepositories(context.Background())
			if len(listed) != 1 || listed[0].Folded != tt.folded {
				t.Fatalf("repositories = %+v, want folded=%v", listed, tt.folded)
			}
		})
	}
}

func TestANewRepositoryIsExpanded(t *testing.T) {
	// Arrange, Act
	s, _ := testStore(t)
	testWorkspace(t, s)

	// Assert
	listed, _ := s.ListRepositories(context.Background())
	if len(listed) != 1 || listed[0].Folded {
		t.Fatalf("repositories = %+v, want a new repository expanded", listed)
	}
}

func TestSetRepositoryFoldedRefusesAnUnknownRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.SetRepositoryFolded(context.Background(), RepoID("absent"), true)

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetRepositoryFolded = %v, want ErrNotFound", err)
	}
}

// TestTheMigrationsLeaveNoRepositoriesFoldedColumn pins the layout-244
// contract: the repository's fold is its lead's children_folded.
func TestTheMigrationsLeaveNoRepositoriesFoldedColumn(t *testing.T) {
	// Arrange — a file the build at layout 16 left.
	path := fixtureAt(t, 16)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-16 database: %v", err)
	}
	defer handle.Close()

	// Assert
	got := scalar[int](t, handle.(*store), `SELECT count(*) FROM pragma_table_info('repositories') WHERE name = 'folded'`)
	if got != 0 {
		t.Fatalf("repositories carries the folded column %d times after the migrations, want 0", got)
	}
}

// selectionFoldWorld is a workspace in a subsection of its repository, a child
// of it, and a workspace of another repository, every fold collapsed.
type selectionFoldWorld struct {
	root, child, other Workspace
	sub                Subsection
}

func newSelectionFoldWorld(t *testing.T, s *store) selectionFoldWorld {
	t.Helper()
	ctx := context.Background()
	repo := arrangeRepo(t, "repo")
	root := registerIn(t, s, repo, "root", nil)
	child := registerChild(t, s, repo, "child", root.ID)
	other := registerIn(t, s, arrangeRepo(t, "other"), "other", nil)
	sub := mustSubsection(t, s, root.Repo, "later")
	mustPlace(t, s, root.ID, &sub.ID, AtEnd{})
	for _, repo := range []RepoID{root.Repo, other.Repo} {
		if err := s.SetRepositoryFolded(ctx, repo, true); err != nil {
			t.Fatalf("SetRepositoryFolded: %v", err)
		}
	}
	if err := s.SetSubsectionFolded(ctx, sub.ID, true); err != nil {
		t.Fatalf("SetSubsectionFolded: %v", err)
	}
	return selectionFoldWorld{root: root, child: child, other: other, sub: sub}
}

// repositoryFolded reads whether REPO's section is collapsed: the fold its
// own lead holds.
func repositoryFolded(t *testing.T, s *store, repo RepoID) bool {
	t.Helper()
	return scalar[bool](t, s, `SELECT children_folded FROM workspaces WHERE repo_id = ? AND leads = 'repository'`, repo)
}

func TestSelectingAWorkspaceLeavesTheFoldsHoldingItCollapsed(t *testing.T) {
	tests := []struct {
		name string
		pick func(selectionFoldWorld) Workspace
		act  func(*store, WorkspaceID) error
	}{
		{
			name: "a selection leaves the root's repository and subsection collapsed",
			pick: func(w selectionFoldWorld) Workspace { return w.root },
			act: func(s *store, id WorkspaceID) error {
				return s.SetCurrent(context.Background(), id, instant)
			},
		},
		{
			name: "a selection leaves a child's family subsection collapsed",
			pick: func(w selectionFoldWorld) Workspace { return w.child },
			act: func(s *store, id WorkspaceID) error {
				return s.SetCurrent(context.Background(), id, instant)
			},
		},
		{
			name: "a recency walk's step leaves them collapsed too",
			pick: func(w selectionFoldWorld) Workspace { return w.root },
			act: func(s *store, id WorkspaceID) error {
				return s.SetCurrentKeepingLastSelected(context.Background(), id, instant)
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			w := newSelectionFoldWorld(t, s)
			ws := tt.pick(w)

			// Act
			err := tt.act(s, ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("select: %v", err)
			}
			if !repositoryFolded(t, s, ws.Repo) {
				t.Fatal("the selection opened the selected workspace's repository")
			}
			if !subsectionNow(t, s, w.sub.ID).Folded {
				t.Fatal("the selection opened the selected workspace's subsection")
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Message: "the selection expanded the collapsed folds holding the workspace"}); ok {
				t.Fatalf("a selection recorded an expansion it no longer makes: %v", log.Records())
			}
		})
	}
}

func TestSelectingAWorkspaceInExpandedFoldsRecordsNoExpansion(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.SetCurrent(context.Background(), ws.ID, instant)

	// Assert
	if err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}
	if repositoryFolded(t, s, ws.Repo) {
		t.Fatal("an expanded repository was collapsed by the selection")
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Message: "the selection expanded the collapsed folds holding the workspace"}); ok {
		t.Fatalf("a selection that expanded nothing recorded an expansion: %v", log.Records())
	}
}

// affected is a sql.Result answering N rows affected, or ERR.
type affected struct {
	n   int64
	err error
}

func (affected) LastInsertId() (int64, error)   { return 0, errors.New("not asked") }
func (a affected) RowsAffected() (int64, error) { return a.n, a.err }

func TestTouchedRow(t *testing.T) {
	failed := errors.New("rows affected unreadable")
	tests := []struct {
		name    string
		res     affected
		want    bool
		wantErr error
	}{
		{"no row is untouched", affected{n: 0}, false, nil},
		{"one row is touched", affected{n: 1}, true, nil},
		{"many rows are touched", affected{n: 3}, true, nil},
		{"an unreadable count is the error", affected{err: failed}, false, failed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := sqlrows.TouchedRow(tt.res)

			// Assert
			if !errors.Is(err, tt.wantErr) {
				t.Fatalf("touchedRow err = %v, want %v", err, tt.wantErr)
			}
			if got != tt.want {
				t.Fatalf("touchedRow = %v, want %v", got, tt.want)
			}
		})
	}
}

// THE MERGE TURN START is derived on read: the newest start of the
// workspace's own turns at or before its own merge-queue entry was enqueued.
func TestTheWorkspaceReadAnswersTheStartOfTheTurnThatAskedForItsMerge(t *testing.T) {
	type turnSpec struct {
		other bool
		start time.Duration
	}
	hour := time.Hour
	twoHours := 2 * time.Hour
	tests := []struct {
		name    string
		turns   []turnSpec
		queueAt *time.Duration
		want    *time.Duration
	}{
		{name: "a turn but no queued merge", turns: []turnSpec{{start: 0}}, want: nil},
		{name: "a queued merge with no turn before it", turns: []turnSpec{{start: twoHours}}, queueAt: &hour, want: nil},
		{name: "the turn that asked for the merge", turns: []turnSpec{{start: 0}, {start: 30 * time.Minute}}, queueAt: &hour, want: ptrDuration(30 * time.Minute)},
		{name: "a turn the merge runs after it was queued", turns: []turnSpec{{start: 0}, {start: twoHours}}, queueAt: &hour, want: ptrDuration(0)},
		{name: "a turn started at the enqueue instant", turns: []turnSpec{{start: hour}}, queueAt: &hour, want: &hour},
		{name: "another workspace's later turn", turns: []turnSpec{{start: 0}, {other: true, start: 50 * time.Minute}}, queueAt: &hour, want: ptrDuration(0)},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			ctx := context.Background()
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			other := testWorkspaceNamed(t, s, "other")
			for _, spec := range tc.turns {
				owner := ws.ID
				if spec.other {
					owner = other.ID
				}
				if err := s.PutTurn(ctx, Turn{ID: NewTurnID(), Workspace: owner, Text: "go", Origin: "emacs", StartedAt: instant.Add(spec.start)}); err != nil {
					t.Fatalf("PutTurn: %v", err)
				}
			}
			if tc.queueAt != nil {
				queued(t, s, RepoKey(t.TempDir()), ws.ID, instant.Add(*tc.queueAt))
			}

			// Act.
			got, err := s.Workspace(ctx, ws.ID)

			// Assert.
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			switch {
			case tc.want == nil && got.MergeTurnStartedAt != nil:
				t.Fatalf("merge turn start = %v, want none", got.MergeTurnStartedAt)
			case tc.want != nil && (got.MergeTurnStartedAt == nil || !got.MergeTurnStartedAt.Equal(instant.Add(*tc.want))):
				t.Fatalf("merge turn start = %v, want %v", got.MergeTurnStartedAt, instant.Add(*tc.want))
			}
		})
	}
}

func ptrDuration(d time.Duration) *time.Duration { return &d }

// createdFacts is the registration a create makes of its fresh worktree under
// repoDir, after recording the creation job it keyed on JOB.
func createdFacts(repoDir string, job WorkspaceID) RegisterFacts {
	return RegisterFacts{Name: "created", Branch: "created", ParentBranch: "master", RepoDir: repoDir, DefaultBranch: "master", CreationJob: job}
}

func TestRegisterWorkspaceWithACreationJobTakesItsIDAndMarksItMaterialized(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	main := testWorkspaceNamed(t, s, "main")
	job := NewWorkspaceID()
	if err := s.PutCreationJob(context.Background(), CreationJob{Workspace: job,
		Layout: MergeLayout{SourceBranch: "created", SourceDir: "/wt/created", TargetDir: main.Dir, Origin: "create"}, CreatedAt: instant}); err != nil {
		t.Fatalf("PutCreationJob: %v", err)
	}

	// Act
	ws, created, err := s.RegisterWorkspace(context.Background(), t.TempDir(), createdFacts(main.Dir, job))

	// Assert
	if err != nil || !created {
		t.Fatalf("RegisterWorkspace = created %v, %v; want a minted row", created, err)
	}
	if ws.ID != job {
		t.Fatalf("registered id = %s, want the creation job's %s", ws.ID, job)
	}
	got, found, err := s.CreationJob(context.Background(), ws.ID)
	if err != nil || !found {
		t.Fatalf("CreationJob = found %v, %v; want the job under the registered id", found, err)
	}
	if !got.Materialized || got.Layout.TargetDir != main.Dir {
		t.Fatalf("job = %+v, want it materialized with its geometry", got)
	}
}

func TestRegisterWorkspaceWithAMissingCreationJobWritesNothing(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	main := testWorkspaceNamed(t, s, "main")
	dir := t.TempDir()

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), dir, createdFacts(main.Dir, NewWorkspaceID()))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("RegisterWorkspace = %v, want the missing job's ErrNotFound", err)
	}
	if _, err := s.WorkspaceByDir(context.Background(), dir); !errors.Is(err, ErrNotFound) {
		t.Fatalf("WorkspaceByDir = %v, want no row for a registration refused whole", err)
	}
}

func TestRegisterWorkspaceWithACreationJobRefusesARegisteredDir(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	main := testWorkspaceNamed(t, s, "main")
	held, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{Name: "held", Branch: "held", ParentBranch: "master", RepoDir: main.Dir})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	job := NewWorkspaceID()
	if err := s.PutCreationJob(context.Background(), CreationJob{Workspace: job, CreatedAt: instant}); err != nil {
		t.Fatalf("PutCreationJob: %v", err)
	}

	// Act
	_, _, err = s.RegisterWorkspace(context.Background(), held.Dir, createdFacts(main.Dir, job))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "already registered as workspace "+string(held.ID)) {
		t.Fatalf("RegisterWorkspace = %v, want the collision naming %s", err, held.ID)
	}
	if got, _, _ := s.CreationJob(context.Background(), job); got.Materialized {
		t.Fatalf("job = %+v, want it left unmaterialized", got)
	}
	if got, err := s.WorkspaceByDir(context.Background(), held.Dir); err != nil || got.ID != held.ID {
		t.Fatalf("WorkspaceByDir = (%+v, %v), want the unlanded %s still holding its directory", got, err, held.ID)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.wsm.register_workspace", Message: "refused the write"})
	cause, _ := record.Context["error"].(string)
	if !ok || record.Context["dir"] != held.Dir || !strings.Contains(cause, string(held.ID)) {
		t.Fatalf("records = %+v, want one ERROR refusal naming %s at %s", log.Records(), held.ID, held.Dir)
	}
}

// TestRegisterWorkspaceWithACreationJobClaimsALandedDir covers a create at
// the directory a LANDED workspace held (its name reused, or its holder
// retired so the name could be): the create is registered there, and the
// landed row moves off it to VacatedDir in the same write, its id intact,
// recorded at INFO.
func TestRegisterWorkspaceWithACreationJobClaimsALandedDir(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ctx := context.Background()
	main := testWorkspaceNamed(t, s, "main")
	landed, _, err := s.RegisterWorkspace(ctx, t.TempDir(), RegisterFacts{Name: "held", Branch: "held", ParentBranch: "master", RepoDir: main.Dir})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if err := s.SetMergedAt(ctx, landed.ID, instant, nil); err != nil {
		t.Fatalf("SetMergedAt: %v", err)
	}
	job := NewWorkspaceID()
	if err := s.PutCreationJob(ctx, CreationJob{Workspace: job, CreatedAt: instant}); err != nil {
		t.Fatalf("PutCreationJob: %v", err)
	}

	// Act
	created, fresh, err := s.RegisterWorkspace(ctx, landed.Dir, createdFacts(main.Dir, job))

	// Assert
	if err != nil || !fresh || created.ID != job || created.Dir != landed.Dir {
		t.Fatalf("RegisterWorkspace = (%+v, %v, %v), want %s registered fresh at %s", created, fresh, err, job, landed.Dir)
	}
	if got, err := s.WorkspaceByDir(ctx, landed.Dir); err != nil || got.ID != job {
		t.Fatalf("WorkspaceByDir = (%+v, %v), want the create %s", got, err, job)
	}
	moved, err := s.Workspace(ctx, landed.ID)
	if err != nil || moved.Dir != VacatedDir(landed.Dir, landed.ID) || moved.MergedAt == nil {
		t.Fatalf("Workspace(%s) = (%+v, %v), want it kept, landed, at %s", landed.ID, moved, err, VacatedDir(landed.Dir, landed.ID))
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.wsm.register_workspace",
		Message: "a create claimed a landed workspace's directory; the landed row moved off it"})
	if !ok || record.Context["landed_workspace"] != string(landed.ID) || record.Context["workspace"] != string(job) {
		t.Fatalf("records = %+v, want one INFO record naming %s and %s", log.Records(), landed.ID, job)
	}
}

func TestVacatedDir(t *testing.T) {
	tests := []struct {
		name        string
		dir         string
		wantVacated bool
	}{
		{name: "a vacated directory is recognized", dir: VacatedDir("/wt/deploy-mediator", "186c556887fa4c56"), wantVacated: true},
		{name: "an ordinary directory is not", dir: "/wt/deploy-mediator"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := IsVacatedDir(tt.dir)

			// Assert
			if got != tt.wantVacated {
				t.Fatalf("IsVacatedDir(%q) = %v, want %v", tt.dir, got, tt.wantVacated)
			}
		})
	}
}

func TestHideColumns(t *testing.T) {
	at := time.Unix(1_700_000_000, 0).UTC()
	tests := []struct {
		name       string
		backlogged bool
		want       []workspaceColumn
	}{
		{name: "a hide stamps its instant and clears the lapse", backlogged: true, want: []workspaceColumn{
			{name: "backlogged", value: true},
			{name: "backlogged_at", value: sqlrows.Nanos(at)},
			{name: "cache_lapses_at", value: nil},
			{name: "cache_lapse_gated_tokens", value: nil},
			{name: "backlogged_with", value: nil},
		}},
		{name: "a show clears its instant and the lapse", backlogged: false, want: []workspaceColumn{
			{name: "backlogged", value: false},
			{name: "backlogged_at", value: nil},
			{name: "cache_lapses_at", value: nil},
			{name: "cache_lapse_gated_tokens", value: nil},
			{name: "backlogged_with", value: nil},
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := hideColumns(tt.backlogged, at)

			// Assert
			if len(got) != len(tt.want) {
				t.Fatalf("hideColumns = %v, want %v", got, tt.want)
			}
			for i := range got {
				if got[i] != tt.want[i] {
					t.Fatalf("hideColumns[%d] = %v, want %v", i, got[i], tt.want[i])
				}
			}
		})
	}
}

// selectionReadBack reads, outside any write, what Select's answer claims:
// each answered row, the repository and the subsection as the store holds
// them now.
func selectionReadBack(t *testing.T, s *store, sel Selection) Selection {
	t.Helper()
	ctx := context.Background()
	arrangement, err := s.ReadArrangement(ctx)
	if err != nil {
		t.Fatalf("ReadArrangement: %v", err)
	}
	out := Selection{Current: sel.Current, Again: sel.Again, Previous: sel.Previous}
	for _, answered := range sel.Workspaces {
		row, err := s.Workspace(ctx, answered.ID)
		if err != nil {
			t.Fatalf("Workspace: %v", err)
		}
		out.Workspaces = append(out.Workspaces, row)
	}
	for _, repo := range arrangement.Repositories {
		if repo.ID == sel.Repository.ID {
			out.Repository = repo
		}
	}
	if sel.Subsection != nil {
		read := subsectionNow(t, s, sel.Subsection.ID)
		out.Subsection = &read
	}
	return out
}

func TestSelectAnswersTheRowsItChangedAsTheStoreHoldsThem(t *testing.T) {
	walked := instant.Add(time.Hour)
	tests := []struct {
		name string
		// arrange readies the world and answers the workspace to select, the
		// write, and the workspaces the answer must carry, in order.
		arrange func(t *testing.T, s *store, w selectionFoldWorld) (WorkspaceID, SelectionWrite, []WorkspaceID)
		// wantAgain and wantPrevious are the answer's re-selection facts.
		wantAgain    bool
		wantPrevious func(w selectionFoldWorld) *WorkspaceID
	}{
		{
			name: "a recorded selection answers the new current and the one it left",
			arrange: func(t *testing.T, s *store, w selectionFoldWorld) (WorkspaceID, SelectionWrite, []WorkspaceID) {
				mustSetCurrent(t, s, w.other.ID, instant)
				return w.root.ID, SelectRecording, []WorkspaceID{w.root.ID, w.other.ID}
			},
			wantPrevious: func(w selectionFoldWorld) *WorkspaceID { return &w.other.ID },
		},
		{
			name: "a first selection answers only the new current",
			arrange: func(t *testing.T, s *store, w selectionFoldWorld) (WorkspaceID, SelectionWrite, []WorkspaceID) {
				return w.root.ID, SelectRecording, []WorkspaceID{w.root.ID}
			},
			wantPrevious: func(selectionFoldWorld) *WorkspaceID { return nil },
		},
		{
			name: "a recency walk's step answers its rows with the instant kept",
			arrange: func(t *testing.T, s *store, w selectionFoldWorld) (WorkspaceID, SelectionWrite, []WorkspaceID) {
				mustSetCurrent(t, s, w.other.ID, instant)
				return w.child.ID, SelectKeepingHistory, []WorkspaceID{w.child.ID, w.other.ID}
			},
			wantPrevious: func(w selectionFoldWorld) *WorkspaceID { return &w.other.ID },
		},
		{
			name: "a recorded selection leaving a walk's landing answers the committed landing once",
			arrange: func(t *testing.T, s *store, w selectionFoldWorld) (WorkspaceID, SelectionWrite, []WorkspaceID) {
				mustSetCurrent(t, s, w.other.ID, instant)
				if err := s.SetCurrentKeepingLastSelected(context.Background(), w.child.ID, walked); err != nil {
					t.Fatalf("SetCurrentKeepingLastSelected: %v", err)
				}
				return w.root.ID, SelectRecording, []WorkspaceID{w.root.ID, w.child.ID}
			},
			wantPrevious: func(w selectionFoldWorld) *WorkspaceID { return &w.child.ID },
		},
		{
			name: "a re-selection answers only the current row, flagged again",
			arrange: func(t *testing.T, s *store, w selectionFoldWorld) (WorkspaceID, SelectionWrite, []WorkspaceID) {
				mustSetCurrent(t, s, w.root.ID, instant)
				return w.root.ID, SelectRecording, []WorkspaceID{w.root.ID}
			},
			wantAgain:    true,
			wantPrevious: func(selectionFoldWorld) *WorkspaceID { return nil },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			w := newSelectionFoldWorld(t, s)
			id, write, wantRows := tt.arrange(t, s, w)
			if err := s.SetAttention(context.Background(), id, true); err != nil {
				t.Fatalf("SetAttention: %v", err)
			}

			// Act
			got, err := s.Select(context.Background(), id, write, nil, instant.Add(2*time.Hour))

			// Assert
			if err != nil {
				t.Fatalf("Select: %v", err)
			}
			var rows []WorkspaceID
			for _, row := range got.Workspaces {
				rows = append(rows, row.ID)
			}
			if !slices.Equal(rows, wantRows) {
				t.Fatalf("answered rows = %v, want %v", rows, wantRows)
			}
			if got.Again != tt.wantAgain {
				t.Fatalf("Again = %v, want %v", got.Again, tt.wantAgain)
			}
			if want := tt.wantPrevious(w); (got.Previous == nil) != (want == nil) || (want != nil && *got.Previous != *want) {
				t.Fatalf("Previous = %v, want %v", got.Previous, want)
			}
			if got.Workspaces[0].Attention || !got.Workspaces[0].Current {
				t.Fatalf("the selected row = %+v, want it current with no attention", got.Workspaces[0])
			}
			if want := selectionReadBack(t, s, got); !reflect.DeepEqual(got, want) {
				t.Fatalf("Select answered\n%+v\nthe store holds\n%+v", got, want)
			}
		})
	}
}

func TestSelectAnswersTheFoldsAsTheyStand(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	w := newSelectionFoldWorld(t, s)

	// Act
	got, err := s.Select(context.Background(), w.child.ID, SelectRecording, nil, instant)

	// Assert
	if err != nil {
		t.Fatalf("Select: %v", err)
	}
	if got.Repository.ID != w.child.Repo || !got.Repository.Folded {
		t.Fatalf("Repository = %+v, want the child's repository still collapsed", got.Repository)
	}
	if got.Subsection == nil || got.Subsection.ID != w.sub.ID || !got.Subsection.Folded {
		t.Fatalf("Subsection = %+v, want the family's subsection %q still collapsed", got.Subsection, w.sub.ID)
	}
}

func TestSelectAnswersOnlyTheSelectedRowWhenAParentsChildrenFoldStands(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	w := newSelectionFoldWorld(t, s)
	if err := s.SetChildrenFolded(context.Background(), w.root.ID, true); err != nil {
		t.Fatalf("SetChildrenFolded: %v", err)
	}

	// Act
	got, err := s.Select(context.Background(), w.child.ID, SelectRecording, nil, instant)

	// Assert
	if err != nil {
		t.Fatalf("Select: %v", err)
	}
	var rows []WorkspaceID
	for _, row := range got.Workspaces {
		rows = append(rows, row.ID)
	}
	if !slices.Equal(rows, []WorkspaceID{w.child.ID}) {
		t.Fatalf("answered rows = %v, want only the child, the parent's fold being untouched", rows)
	}
	if !childrenFoldedOf(t, s, w.root.ID) {
		t.Fatal("the selection opened the parent's children fold")
	}
	if want := selectionReadBack(t, s, got); !reflect.DeepEqual(got, want) {
		t.Fatalf("Select answered\n%+v\nthe store holds\n%+v", got, want)
	}
}

func TestSelectAnswersNoSubsectionForAWorkspaceInNone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	got, err := s.Select(context.Background(), ws.ID, SelectRecording, nil, instant)

	// Assert
	if err != nil {
		t.Fatalf("Select: %v", err)
	}
	if got.Subsection != nil {
		t.Fatalf("Subsection = %+v, want none", got.Subsection)
	}
}

func TestSelectRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, log := testStore(t)

	// Act
	_, err := s.Select(context.Background(), "nobody", SelectRecording, nil, instant)

	// Assert -- a refusal the caller answers, recorded as every write
	// naming no record is.
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Select err = %v, want ErrNotFound", err)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Operation: "daemon.wsm.select", Message: "the write named no such record"})
	if !ok || rec.Context["workspace"] != "nobody" || rec.Context["write"] != "recording" {
		t.Fatalf("the refusal's record = %+v (found %v), want it naming the workspace and the write", rec, ok)
	}
}

func TestSelectIsAtomicWithItsAttentionClear(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	w := newSelectionFoldWorld(t, s)
	mustSetCurrent(t, s, w.other.ID, instant)
	corrupt(t, s, `CREATE TRIGGER fail_the_clear BEFORE UPDATE OF attention ON workspaces
		BEGIN SELECT RAISE(ABORT, 'the clear failed'); END`)

	// Act
	_, err := s.Select(context.Background(), w.root.ID, SelectRecording, nil, instant.Add(time.Hour))

	// Assert -- the failed clear rolls the selection back with it.
	if err == nil {
		t.Fatal("Select succeeded through a failed attention clear")
	}
	got, err := s.Current(context.Background())
	if err != nil {
		t.Fatalf("Current: %v", err)
	}
	if got == nil || *got != w.other.ID {
		t.Fatalf("current = %v after the failure, want %q", got, w.other.ID)
	}
	if !repositoryFolded(t, s, w.root.Repo) {
		t.Fatal("a fold was expanded by a select that failed")
	}
	if !loggedOperation(log, "daemon.wsm.select", "error") {
		t.Fatalf("the failed select was not logged at error: %v", log.Records())
	}
}

func TestSelectingAnotherWorkspaceLeavesTheFirstsAttentionSet(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	w := newSelectionFoldWorld(t, s)
	if err := s.SetAttention(context.Background(), w.root.ID, true); err != nil {
		t.Fatalf("SetAttention: %v", err)
	}
	if err := s.SetAttention(context.Background(), w.other.ID, true); err != nil {
		t.Fatalf("SetAttention: %v", err)
	}

	// Act
	if _, err := s.Select(context.Background(), w.other.ID, SelectRecording, nil, instant); err != nil {
		t.Fatalf("Select: %v", err)
	}

	// Assert
	first, err := s.Workspace(context.Background(), w.root.ID)
	if err != nil {
		t.Fatalf("Workspace(root): %v", err)
	}
	if !first.Attention {
		t.Fatal("selecting another workspace cleared the first's attention marker")
	}
	selected, err := s.Workspace(context.Background(), w.other.ID)
	if err != nil {
		t.Fatalf("Workspace(other): %v", err)
	}
	if selected.Attention {
		t.Fatal("the selected workspace kept its attention marker")
	}
	current, err := s.Current(context.Background())
	if err != nil {
		t.Fatalf("Current: %v", err)
	}
	if current == nil || *current != w.other.ID {
		t.Fatalf("current = %v, want %q", current, w.other.ID)
	}
}

func TestSelectionWriteNamesEachValue(t *testing.T) {
	tests := []struct {
		write SelectionWrite
		want  string
	}{
		{SelectRecording, "recording"},
		{SelectKeepingHistory, "keeping_history"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := tt.write.String()

			// Assert
			if got != tt.want {
				t.Fatalf("String = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestSelectPanicsOnAnUnknownWrite(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("Select took an unknown write")
		}
	}()

	// Act
	_, _ = s.Select(context.Background(), ws.ID, SelectionWrite(99), nil, instant)
}

// mustSetCurrent makes ID current at AT.
func mustSetCurrent(t *testing.T, s *store, id WorkspaceID, at time.Time) {
	t.Helper()
	if err := s.SetCurrent(context.Background(), id, at); err != nil {
		t.Fatalf("SetCurrent: %v", err)
	}
}

func TestOptionalWorkspaceID(t *testing.T) {
	tests := []struct {
		name    string
		query   string
		want    WorkspaceID // "" for nil
		wantErr bool
	}{
		{name: "a selected id", query: `SELECT 'w-1'`, want: "w-1"},
		{name: "no row is nil", query: `SELECT id FROM workspaces WHERE 0`},
		{name: "a broken query fails", query: `SELECT id FROM no_such_table`, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)

			// Act
			got, err := optionalWorkspaceID(context.Background(), s.db(), tt.query)

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("err = %v, want failure %v", err, tt.wantErr)
			}
			switch {
			case tt.want == "" && got != nil:
				t.Fatalf("got %q, want nil", *got)
			case tt.want != "" && (got == nil || *got != tt.want):
				t.Fatalf("got %v, want %q", got, tt.want)
			}
		})
	}
}

func TestARegisteredWorkspaceIsEmojiAckExactlyWhenTheEmojiAckSystemCreatedIt(t *testing.T) {
	tests := []struct {
		name       string
		originator string
		want       bool
	}{
		{name: "the emoji-ack system", originator: "emoji_ack", want: true},
		{name: "the user or a workspace", originator: "user_or_workspace", want: false},
		{name: "nothing created it", originator: "", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			dir := t.TempDir()

			// Act
			registered, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{
				Name: "made", Branch: "made", ParentBranch: "master", RepoDir: dir, Originator: tt.originator,
			})

			// Assert
			if err != nil {
				t.Fatalf("RegisterWorkspace: %v", err)
			}
			read, err := s.Workspace(context.Background(), registered.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if registered.EmojiAck != tt.want || read.EmojiAck != tt.want {
				t.Fatalf("EmojiAck registered %v, read back %v; want %v", registered.EmojiAck, read.EmojiAck, tt.want)
			}
		})
	}
}

func TestTheStoredEmojiAckSpellingIsTheLifecycleConfigs(t *testing.T) {
	// Arrange
	want := lifecycleconfig.OriginatorEmojiAck.String()

	// Act
	got := OriginatorEmojiAck

	// Assert
	if got != want {
		t.Fatalf("OriginatorEmojiAck = %q, want lifecycleconfig's %q", got, want)
	}
}

func TestARegistrationWhoseOriginatorCannotBeRecordedRegistersNothing(t *testing.T) {
	// Arrange: the originators table is replaced by one that refuses every
	// row, so the insert's own transaction fails at the originator.
	s, log := testStore(t)
	corrupt(t, s, `DROP TABLE workspace_originators`)
	corrupt(t, s, `CREATE TABLE workspace_originators (workspace_id TEXT PRIMARY KEY, originator TEXT NOT NULL CHECK (originator = 'never'))`)
	dir := t.TempDir()

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{
		Name: "made", Branch: "made", ParentBranch: "master", RepoDir: dir, Originator: "emoji_ack",
	})

	// Assert
	if err == nil {
		t.Fatal("RegisterWorkspace = nil, want the originator's failure")
	}
	if n := scalar[int](t, s, `SELECT COUNT(*) FROM workspaces`); n != 0 {
		t.Fatalf("workspaces = %d, want none: the failed registration wrote its row", n)
	}
	var logged bool
	for _, r := range log.Records() {
		if r.Level == "error" && r.Operation == "daemon.wsm.register_workspace" && r.Context["originator"] == "emoji_ack" {
			logged = true
		}
	}
	if !logged {
		t.Fatalf("no error record under daemon.wsm.register_workspace naming the originator; got %+v", log.Records())
	}
}

func TestReadRegistryReadsEveryWorkspaceWithItsRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "w", nil)

	// Act
	got, err := s.ReadRegistry(context.Background())

	// Assert: every workspace read names a repository the same read holds.
	if err != nil {
		t.Fatalf("ReadRegistry: %v", err)
	}
	if len(got.Repositories) != 1 || got.Repositories[0].ID != ws.Repo {
		t.Fatalf("repositories = %+v, want the one repository %q", got.Repositories, ws.Repo)
	}
	if len(got.Workspaces) != 4 {
		t.Fatalf("workspaces = %+v, want the workspace, its main worktree and its merge queue and one-shots leads", got.Workspaces)
	}
	for _, w := range got.Workspaces {
		if w.Repo != ws.Repo {
			t.Fatalf("workspace %s names repository %q, want %q", w.ID, w.Repo, ws.Repo)
		}
	}
}

// unparentRecord finds the record of WS being unparented from FORMER by OP.
func unparentRecord(log *dlog.TestLogger, op string, ws, former WorkspaceID) (dlog.Record, bool) {
	return dlog.FindRecord(log.Records(), dlog.RecordQuery{
		Level: "info", Operation: op, Message: "unparented a workspace moved into the backlog; it is top-level from now on",
		Match: func(r dlog.Record) bool {
			return r.Context["workspace"] == string(ws) && r.Context["former_parent"] == string(former)
		},
	})
}

// backlogStamp is the instant the backlog tests move a workspace into the backlog.
var backlogStamp = time.Unix(1_700_200_000, 0).UTC()

// EVERY MOVE INTO THE BACKLOG UNPARENTS THE WORKSPACE (backlogRow), whichever
// write makes it, and records it once committed.
func TestEveryMoveIntoTheBacklogUnparentsTheWorkspace(t *testing.T) {
	tests := []struct {
		name string
		op   string
		// backlog moves a child of PARENT into the backlog and answers it.
		backlog func(t *testing.T, s *store, repoDir string, parent WorkspaceID) WorkspaceID
	}{
		{name: "a hide", op: "daemon.wsm.set_backlogged", backlog: func(t *testing.T, s *store, repoDir string, parent WorkspaceID) WorkspaceID {
			child := registerChild(t, s, repoDir, "child", parent)
			mustHide(t, s, child.ID)
			return child.ID
		}},
		{name: "a re-stamp of a child backlogged behind the rules' back", op: "daemon.wsm.set_backlogged", backlog: func(t *testing.T, s *store, repoDir string, parent WorkspaceID) WorkspaceID {
			child := registerChild(t, s, repoDir, "child", parent)
			legacyHide(t, s, child.ID)
			mustHide(t, s, child.ID)
			return child.ID
		}},
		{name: "a family hide of the child", op: "daemon.wsm.hide_family", backlog: func(t *testing.T, s *store, repoDir string, parent WorkspaceID) WorkspaceID {
			child := registerChild(t, s, repoDir, "child", parent)
			if _, err := s.HideFamily(context.Background(), child.ID, backlogStamp); err != nil {
				t.Fatalf("HideFamily: %v", err)
			}
			return child.ID
		}},
		{name: "a child born backlogged", op: "daemon.wsm.register_workspace", backlog: func(t *testing.T, s *store, repoDir string, parent WorkspaceID) WorkspaceID {
			ws, _, err := s.RegisterWorkspace(context.Background(), filepath.Join(t.TempDir(), "child"), RegisterFacts{
				Name: "child", Branch: "child", ParentBranch: "master", RepoDir: repoDir, Parent: &parent, Backlogged: true,
			})
			if err != nil {
				t.Fatalf("RegisterWorkspace: %v", err)
			}
			if ws.Parent != nil {
				t.Fatalf("the registered record names parent %v, want none", *ws.Parent)
			}
			return ws.ID
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			repoDir := arrangeRepo(t, "repo")
			parent := registerIn(t, s, repoDir, "parent", nil)

			// Act
			child := tt.backlog(t, s, repoDir, parent.ID)

			// Assert
			got := workspaceNow(t, s, child)
			if !got.Backlogged || got.Parent != nil {
				t.Fatalf("backlogged = %v, parent = %v; want backlogged with no parent", got.Backlogged, got.Parent)
			}
			if _, ok := unparentRecord(log, tt.op, child, parent.ID); !ok {
				t.Fatalf("records = %v, want the unparenting recorded by %s with the former parent", log.Records(), tt.op)
			}
		})
	}
}

func TestBackloggingATopLevelWorkspaceRecordsNoUnparenting(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testLinkedWorkspace(t, s)

	// Act
	mustHide(t, s, ws.ID)

	// Assert
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Message: "unparented a workspace moved into the backlog; it is top-level from now on"}); ok {
		t.Fatal("a workspace with no parent was recorded as unparented")
	}
}

func TestShowingAnUnparentedWorkspaceLeavesItTopLevel(t *testing.T) {
	// Arrange
	f := newFamily(t)
	mustHide(t, f.s, f.child.ID)

	// Act
	err := f.s.SetBacklogged(context.Background(), f.child.ID, false, time.Unix(20, 0))

	// Assert
	if got := workspaceNow(t, f.s, f.child.ID); err != nil || got.Backlogged || got.Parent != nil {
		t.Fatalf("SetBacklogged = %v, backlogged = %v, parent = %v; want shown with no parent", err, got.Backlogged, got.Parent)
	}
}

func TestABackloggedFormerChildNoLongerHoldsItsParentOpen(t *testing.T) {
	// Arrange
	f := newFamily(t)
	mustHide(t, f.s, f.child.ID)

	// Act
	err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(10, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	if err != nil || !workspaceNow(t, f.s, f.parent.ID).Finished {
		t.Fatalf("MarkFinished = %v; want the parent closed past its backlogged former child", err)
	}
}

func TestHideFamilyUnparentsEveryMember(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	grandparent := registerIn(t, s, repoDir, "grandparent", nil)
	root := registerChild(t, s, repoDir, "root", grandparent.ID)
	child := registerChild(t, s, repoDir, "child", root.ID)

	// Act
	if _, err := s.HideFamily(context.Background(), root.ID, backlogStamp); err != nil {
		t.Fatalf("HideFamily: %v", err)
	}

	// Assert
	for _, u := range []unparenting{{workspace: root.ID, formerParent: grandparent.ID}, {workspace: child.ID, formerParent: root.ID}} {
		if got := workspaceNow(t, s, u.workspace); got.Parent != nil {
			t.Fatalf("%s keeps parent %v, want none", u.workspace, *got.Parent)
		}
		if _, ok := unparentRecord(log, "daemon.wsm.hide_family", u.workspace, u.formerParent); !ok {
			t.Fatalf("records = %v, want %s's unparenting from %s recorded", log.Records(), u.workspace, u.formerParent)
		}
	}
}

func TestABackloggingThatFailsWritesAndRecordsNoUnparenting(t *testing.T) {
	// Arrange: the clear of the child's parent fails after its hide's
	// columns were written in the same transaction.
	s, log := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	parent := registerIn(t, s, repoDir, "parent", nil)
	child := registerChild(t, s, repoDir, "child", parent.ID)
	if _, err := s.db().Exec(`CREATE TRIGGER refuse_unparent BEFORE UPDATE OF parent_id ON workspaces WHEN NEW.parent_id IS NOT OLD.parent_id
		BEGIN SELECT RAISE(ABORT, 'unparent refused'); END`); err != nil {
		t.Fatal(err)
	}

	// Act
	err := s.SetBacklogged(context.Background(), child.ID, true, backlogStamp)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "unparent refused") {
		t.Fatalf("SetBacklogged = %v, want the clear's failure surfaced", err)
	}
	if got := workspaceNow(t, s, child.ID); got.Backlogged || got.Parent == nil || *got.Parent != parent.ID {
		t.Fatalf("backlogged = %v, parent = %v; want the child left shown under %s", got.Backlogged, got.Parent, parent.ID)
	}
	if _, ok := unparentRecord(log, "daemon.wsm.set_backlogged", child.ID, parent.ID); ok {
		t.Fatal("an aborted backlogging was recorded as an unparenting")
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.set_backlogged",
		Match: func(r dlog.Record) bool { return r.Context["workspace"] == string(child.ID) }}); !ok {
		t.Fatalf("records = %v, want the failed write recorded at error with its workspace", log.Records())
	}
}

func TestSelectRecordsTheKeysNarrowingBesideTheSelection(t *testing.T) {
	tests := []struct {
		name     string
		before   *WorkspaceID
		narrowed func(w selectionFoldWorld) *WorkspaceID
	}{
		{name: "a narrowing", narrowed: func(w selectionFoldWorld) *WorkspaceID { return &w.root.ID }},
		{name: "no narrowing clears the last", narrowed: func(selectionFoldWorld) *WorkspaceID { return nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			w := newSelectionFoldWorld(t, s)
			if _, err := s.Select(context.Background(), w.other.ID, SelectRecording, &w.other.ID, instant); err != nil {
				t.Fatalf("Select: %v", err)
			}
			want := tt.narrowed(w)

			// Act
			got, err := s.Select(context.Background(), w.child.ID, SelectRecording, want, instant.Add(time.Minute))

			// Assert
			if err != nil {
				t.Fatalf("Select: %v", err)
			}
			if !reflect.DeepEqual(got.KeysNarrowedTo, want) {
				t.Fatalf("Selection.KeysNarrowedTo = %v, want %v", got.KeysNarrowedTo, want)
			}
			view, err := s.SidebarView(context.Background())
			if err != nil {
				t.Fatalf("SidebarView: %v", err)
			}
			if !reflect.DeepEqual(view.KeysNarrowedTo, want) {
				t.Fatalf("the stored narrowing = %v, want %v", view.KeysNarrowedTo, want)
			}
		})
	}
}

func TestAReselectionStillRecordsTheKeysNarrowing(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	w := newSelectionFoldWorld(t, s)
	if _, err := s.Select(context.Background(), w.child.ID, SelectRecording, nil, instant); err != nil {
		t.Fatalf("Select: %v", err)
	}

	// Act: a shift-click on the selection narrows to it.
	got, err := s.Select(context.Background(), w.child.ID, SelectRecording, &w.child.ID, instant.Add(time.Minute))

	// Assert
	if err != nil {
		t.Fatalf("Select: %v", err)
	}
	if !got.Again || got.KeysNarrowedTo == nil || *got.KeysNarrowedTo != w.child.ID {
		t.Fatalf("Selection = again %v, narrowed %v, want a re-selection narrowed to %s", got.Again, got.KeysNarrowedTo, w.child.ID)
	}
}

// deparentFamily is a parent with two open children: "lander" lands into
// the parent, and "peer" only nests under it, landing on the primary branch.
func deparentFamily(t *testing.T, s *store) parentFamily {
	t.Helper()
	f := newParentFamily(t, s, "parent", "lander", "peer")
	f.retarget(t, s, "lander", "parent")
	if _, err := s.SetParent(context.Background(), f.byName["peer"].ID, ToParent(f.id("parent"))); err != nil {
		t.Fatalf("SetParent(peer): %v", err)
	}
	return f
}

// finishDeparenting finishes ID as the user, de-parenting its open children.
func finishDeparenting(s *store, id WorkspaceID) ([]FamilyRef, error) {
	return s.FinishDeparentingChildren(context.Background(), id, Finish{At: time.Unix(20, 0), By: FinishByUser, Outcome: OutcomeAbandoned})
}

func TestFinishDeparentingChildrenFinishesTheParentAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := deparentFamily(t, s)

	// Act
	_, err := finishDeparenting(s, *f.id("parent"))

	// Assert
	if err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}
	if parent := workspaceNow(t, s, *f.id("parent")); !parent.Finished || parent.Finish == nil || parent.Finish.Outcome != OutcomeAbandoned {
		t.Fatalf("parent = finished %v record %+v, want finished as abandoned", parent.Finished, parent.Finish)
	}
	for _, name := range []string{"lander", "peer"} {
		if workspaceNow(t, s, *f.id(name)).Finished {
			t.Fatalf("%s is finished, want it left open", name)
		}
	}
}

func TestFinishDeparentingChildrenFilesEachOpenChildInItsRepositorySpace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := deparentFamily(t, s)
	lead := repositoryLeadOf(t, s, f.byName["parent"].Repo)

	// Act
	deparented, err := finishDeparenting(s, *f.id("parent"))

	// Assert
	if err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}
	want := familyInPlaceOrder(t, s, f, "lander", "peer")
	if !reflect.DeepEqual(deparented, want) {
		t.Fatalf("deparented = %+v, want %+v", deparented, want)
	}
	for _, name := range []string{"lander", "peer"} {
		if parent, follows := storedParentOf(t, s, *f.id(name)); parent != string(lead) || follows {
			t.Fatalf("%s's stored parent = %q (follows %v), want the repository's lead %q followed by nobody", name, parent, follows, lead)
		}
		if got := workspaceNow(t, s, *f.id(name)).Parent; got != nil {
			t.Fatalf("%s's parent = %s, want none", name, *got)
		}
	}
}

func TestFinishDeparentingChildrenKeepsWhereEachChildLands(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := deparentFamily(t, s)

	// Act
	if _, err := finishDeparenting(s, *f.id("parent")); err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}

	// Assert
	if into := workspaceNow(t, s, *f.id("lander")).LandsInto; into == nil || *into != *f.id("parent") {
		t.Fatalf("lander lands into %v, want the finished parent kept", into)
	}
	if into := workspaceNow(t, s, *f.id("peer")).LandsInto; into != nil {
		t.Fatalf("peer lands into %s, want the primary branch kept", *into)
	}
}

func TestFinishDeparentingChildrenLeavesAGrandchildUnderItsOpenParent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child", "grandchild")
	f.retarget(t, s, "child", "parent")
	f.retarget(t, s, "grandchild", "child")

	// Act
	deparented, err := finishDeparenting(s, *f.id("parent"))

	// Assert
	if err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}
	if !reflect.DeepEqual(deparented, []FamilyRef{f.byName["child"].FamilyRef()}) {
		t.Fatalf("deparented = %+v, want the child alone", deparented)
	}
	if got := workspaceNow(t, s, *f.id("grandchild")).Parent; got == nil || *got != *f.id("child") {
		t.Fatalf("grandchild's parent = %v, want the child kept", got)
	}
}

func TestFinishDeparentingChildrenReachesAnOpenGrandchildUnderAFinishedChild(t *testing.T) {
	// Arrange: a legacy family, its child finished by the daemon over an
	// open grandchild.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child", "grandchild")
	f.retarget(t, s, "child", "parent")
	f.retarget(t, s, "grandchild", "child")
	mustClose(t, s, *f.id("child"), FinishByDaemon)

	// Act
	deparented, err := finishDeparenting(s, *f.id("parent"))

	// Assert
	if err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}
	if !reflect.DeepEqual(deparented, []FamilyRef{f.byName["grandchild"].FamilyRef()}) {
		t.Fatalf("deparented = %+v, want the open grandchild alone", deparented)
	}
	if got := workspaceNow(t, s, *f.id("grandchild")).Parent; got != nil {
		t.Fatalf("grandchild's parent = %s, want none", *got)
	}
}

func TestFinishDeparentingChildrenRefusesALanderWhoseMergeStandsAndWritesNothing(t *testing.T) {
	// Arrange: the lander's own merge, into the parent, stands in its queue.
	s, _ := testStore(t)
	f := deparentFamily(t, s)
	if err := s.RequestMerge(context.Background(), RepoKey(t.TempDir()), *f.id("lander"), MergeSource{Kind: MergeSourceOwnBranch}, time.Unix(10, 0)); err != nil {
		t.Fatalf("RequestMerge(lander): %v", err)
	}

	// Act
	_, err := finishDeparenting(s, *f.id("parent"))

	// Assert
	var refused *HasOpenChildrenError
	if !errors.As(err, &refused) {
		t.Fatalf("FinishDeparentingChildren = %v, want a HasOpenChildrenError", err)
	}
	if len(refused.Children) != 0 || !reflect.DeepEqual(refused.LandingInto, []FamilyRef{f.byName["lander"].FamilyRef()}) {
		t.Fatalf("refusal = children %+v landing into %+v, want the lander alone", refused.Children, refused.LandingInto)
	}
	if workspaceNow(t, s, *f.id("parent")).Finished {
		t.Fatal("the parent is finished after a refused finish, want it open")
	}
	for _, name := range []string{"lander", "peer"} {
		if got := workspaceNow(t, s, *f.id(name)).Parent; got == nil || *got != *f.id("parent") {
			t.Fatalf("%s's parent = %v after a refused finish, want the parent kept", name, got)
		}
	}
}

func TestFinishDeparentingChildrenRecordsEachDeparentedChild(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	f := deparentFamily(t, s)

	// Act
	if _, err := finishDeparenting(s, *f.id("parent")); err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}

	// Assert
	var children []string
	for _, rec := range log.Records() {
		if rec.Level == "info" && rec.Operation == "daemon.wsm.finish_deparenting_children" && rec.Context["child"] != nil {
			children = append(children, rec.Context["child_name"].(string))
		}
	}
	var want []string
	for _, ref := range familyInPlaceOrder(t, s, f, "lander", "peer") {
		want = append(want, ref.Name)
	}
	if !reflect.DeepEqual(children, want) {
		t.Fatalf("recorded de-parented children %v, want %v", children, want)
	}
}

func TestFinishDeparentingChildrenRefusesAFinishNoUserOrAgentAsked(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	f := deparentFamily(t, s)

	// Act
	_, err := s.FinishDeparentingChildren(context.Background(), *f.id("parent"), Finish{At: time.Unix(20, 0), By: FinishByDaemon, Outcome: OutcomeAbandoned})

	// Assert
	if err == nil {
		t.Fatal("FinishDeparentingChildren by the daemon = nil, want a refusal")
	}
	if workspaceNow(t, s, *f.id("parent")).Finished {
		t.Fatal("the parent is finished after a refused finish, want it open")
	}
	recorded := slices.ContainsFunc(log.Records(), func(rec dlog.Record) bool {
		return rec.Level == "error" && rec.Operation == "daemon.wsm.finish_deparenting_children" && rec.Context["finish_by"] == string(FinishByDaemon)
	})
	if !recorded {
		t.Fatalf("the refusal was not recorded at ERROR with its cause: %v", log.Records())
	}
}

func TestMarkFinishedStillRefusesAParentWithOpenChildren(t *testing.T) {
	// Arrange: the finish every build before the de-parenting finish made.
	s, _ := testStore(t)
	f := deparentFamily(t, s)

	// Act
	err := s.MarkFinished(context.Background(), *f.id("parent"), Finish{At: time.Unix(20, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	var refused *HasOpenChildrenError
	if !errors.As(err, &refused) || len(refused.Children) != 2 {
		t.Fatalf("MarkFinished = %v, want a HasOpenChildrenError naming both children", err)
	}
	if got := workspaceNow(t, s, *f.id("peer")).Parent; got == nil || *got != *f.id("parent") {
		t.Fatalf("peer's parent = %v, want the parent kept", got)
	}
}
