package wsm

import (
	"context"
	"errors"
	"strings"
	"testing"

	"agent-repld/internal/dlog"
)

func TestRegisteredLeads(t *testing.T) {
	tests := []struct {
		name         string
		dir, repoDir string
		want         SpaceKind
	}{
		{name: "the workspace on the main checkout leads its repository", dir: "/src/repo", repoDir: "/src/repo", want: SpaceRepository},
		{name: "a linked worktree leads nothing", dir: "/src/repo-feature", repoDir: "/src/repo", want: LeadsNothing},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := registeredLeads(tt.dir, tt.repoDir)

			// Assert
			if got != tt.want {
				t.Fatalf("registeredLeads(%q, %q) = %q, want %q", tt.dir, tt.repoDir, got, tt.want)
			}
		})
	}
}

func TestParseSpaceKind(t *testing.T) {
	for _, stored := range []string{"", "repository", "subsection", "merge_queue", "one_shots"} {
		t.Run("reads "+stored, func(t *testing.T) {
			// Act
			got, err := parseSpaceKind(stored)

			// Assert
			if err != nil || string(got) != stored {
				t.Fatalf("parseSpaceKind(%q) = %q, %v", stored, got, err)
			}
		})
	}
	t.Run("refuses a kind no build writes", func(t *testing.T) {
		// Act
		_, err := parseSpaceKind("queue")

		// Assert
		if err == nil {
			t.Fatal("parseSpaceKind(\"queue\") answered no error")
		}
	})
}

func TestLeadsASubsection(t *testing.T) {
	tests := []struct {
		leads SpaceKind
		want  bool
	}{
		{leads: LeadsNothing}, {leads: SpaceRepository}, {leads: SpaceMergeQueue},
		{leads: SpaceSubsection, want: true}, {leads: SpaceOneShots, want: true},
	}
	for _, tt := range tests {
		t.Run(string(tt.leads), func(t *testing.T) {
			// Act
			got := Workspace{Leads: tt.leads}.LeadsASubsection()

			// Assert
			if got != tt.want {
				t.Fatalf("LeadsASubsection() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAWorkspaceReadsTheSpaceItLeads(t *testing.T) {
	tests := []struct {
		name string
		// arrange registers the workspace under test and answers it.
		arrange        func(t *testing.T, s *store) Workspace
		wantLeads      SpaceKind
		wantProduction bool
		wantRole       MediatorRole
	}{
		{name: "the main worktree's workspace leads its repository", arrange: func(t *testing.T, s *store) Workspace {
			return testWorkspace(t, s)
		}, wantLeads: SpaceRepository, wantRole: NotMediator},
		{name: "a linked worktree leads nothing", arrange: func(t *testing.T, s *store) Workspace {
			return testLinkedWorkspace(t, s)
		}, wantLeads: LeadsNothing, wantRole: NotMediator},
		{name: "the recorded deploy mediator leads the merge queue", arrange: func(t *testing.T, s *store) Workspace {
			ws := testLinkedWorkspace(t, s)
			if err := s.RecordDeployMediator(context.Background(), RepoKey(t.TempDir()), ws.ID); err != nil {
				t.Fatalf("RecordDeployMediator: %v", err)
			}
			return ws
		}, wantLeads: SpaceMergeQueue, wantRole: MediatorDeploy},
		{name: "the recorded production mediator leads no space", arrange: func(t *testing.T, s *store) Workspace {
			ws := testLinkedWorkspace(t, s)
			if err := s.RecordStandingMediator(context.Background(), MediatorProduction, RepoKey(t.TempDir()), ws.ID); err != nil {
				t.Fatalf("RecordStandingMediator: %v", err)
			}
			return ws
		}, wantLeads: LeadsNothing, wantProduction: true, wantRole: MediatorProduction},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := tt.arrange(t, s)

			// Act
			got, err := s.Workspace(context.Background(), ws.ID)
			inTx, txErr := workspaceLeads(context.Background(), s.q(context.Background()), ws.ID)

			// Assert
			if err != nil || got.Leads != tt.wantLeads || got.ProductionMediator != tt.wantProduction || got.MediatorRole() != tt.wantRole {
				t.Fatalf("Workspace = leads %q, production %v, role %q, %v; want leads %q, production %v, role %q",
					got.Leads, got.ProductionMediator, got.MediatorRole(), err, tt.wantLeads, tt.wantProduction, tt.wantRole)
			}
			if got.LeadsRepository() != (tt.wantLeads == SpaceRepository) || got.IsMediator() != (tt.wantRole != NotMediator) {
				t.Fatalf("LeadsRepository = %v, IsMediator = %v; want them to follow leads %q and role %q", got.LeadsRepository(), got.IsMediator(), tt.wantLeads, tt.wantRole)
			}
			if txErr != nil || inTx != tt.wantLeads {
				t.Fatalf("workspaceLeads = %q, %v; want %q, as the whole row reads", inTx, txErr, tt.wantLeads)
			}
		})
	}
}

func TestResolveLeads(t *testing.T) {
	tests := []struct {
		name           string
		stored         string
		deployMediator bool
		want           SpaceKind
		wantErr        bool
	}{
		{name: "a stored kind is read as stored", stored: "repository", want: SpaceRepository},
		{name: "the recorded deploy mediator leads the merge queue", deployMediator: true, want: SpaceMergeQueue},
		{name: "a workspace that leads nothing leads nothing", want: LeadsNothing},
		{name: "a stored kind and a deploy mediator record are refused", stored: "repository", deployMediator: true, wantErr: true},
		{name: "a stored kind no build writes is refused", stored: "queue", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := resolveLeads(tt.stored, tt.deployMediator)

			// Assert
			if (err != nil) != tt.wantErr || got != tt.want {
				t.Fatalf("resolveLeads(%q, %v) = %q, %v; want %q (error %v)", tt.stored, tt.deployMediator, got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestAWorkspaceLeadingTwoSpacesIsRefusedOnRead(t *testing.T) {
	// Arrange: the main worktree's workspace, recorded as a deploy mediator.
	s, _ := testStore(t)
	ctx := context.Background()
	ws := testWorkspace(t, s)
	if err := s.RecordDeployMediator(ctx, RepoKey(t.TempDir()), ws.ID); err != nil {
		t.Fatalf("RecordDeployMediator: %v", err)
	}

	// Act
	_, err := s.Workspace(ctx, ws.ID)
	_, txErr := workspaceLeads(ctx, s.q(ctx), ws.ID)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "leads" || decode.Row != string(ws.ID) {
		t.Fatalf("Workspace = %v, want a decode error naming the workspace's leads", err)
	}
	if !errors.As(txErr, &decode) || decode.Field != "leads" {
		t.Fatalf("workspaceLeads = %v, want a decode error naming the workspace's leads", txErr)
	}
}

func TestARepositoryHasOneLeadOfEachSpace(t *testing.T) {
	for _, kind := range []string{"repository", "merge_queue", "one_shots"} {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "first", "second")
			// The repository's lead stands already: its main workspace.
			if kind != "repository" {
				corrupt(t, s, `UPDATE workspaces SET leads = ? WHERE id = ?`, kind, *f.id("first"))
			}

			// Act
			_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET leads = ? WHERE id = ?`, kind, *f.id("second"))

			// Assert
			if err == nil || !strings.Contains(strings.ToLower(err.Error()), "unique") {
				t.Fatalf("a second %s lead = %v, want the index to refuse it", kind, err)
			}
		})
	}
}

func TestAStoredKindNoBuildWritesIsRefused(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)

	// Act
	_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET leads = 'queue' WHERE id = ?`, ws.ID)

	// Assert
	if err == nil || !strings.Contains(strings.ToLower(err.Error()), "check") {
		t.Fatalf("an unknown kind = %v, want the check constraint to refuse it", err)
	}
}

func TestWorkspaceLeadsOfAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()

	// Act
	_, err := workspaceLeads(ctx, s.q(ctx), "ws-unknown")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("workspaceLeads = %v, want ErrNotFound", err)
	}
}

// TestAWorkspaceReadsItsStoredKindWithoutItsRepository pins that the space
// a workspace leads is read off its own row alone: a workspace whose
// repository row is gone (written by a handle that did not enforce foreign
// keys, which the boot reports: TestOpenReportsAWorkspaceWhoseRepositoryIsUnregistered)
// still reads the kind it was registered with, never one guessed from a
// second table.
func TestAWorkspaceReadsItsStoredKindWithoutItsRepository(t *testing.T) {
	// Arrange
	path := orphanFixture(t)
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	defer handle.Close()
	s := handle.(*store)
	id := scalar[string](t, s, `SELECT id FROM workspaces`)

	// Act
	got, err := s.Workspace(context.Background(), WorkspaceID(id))

	// Assert
	if err != nil || got.Leads != SpaceRepository {
		t.Fatalf("Workspace = leads %q, %v; want the repository's lead it was registered as", got.Leads, err)
	}
}

func TestTheSpaceKindsStepMarksEachRepositoryLead(t *testing.T) {
	// Arrange: a layout-239 file with a main checkout's workspace, a deploy
	// mediator and a linked workspace.
	path := fixtureAt(t, 239)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	for _, id := range []string{"repo", "repo-mediator", "repo-feature"} {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', 0, 0, 0, 1)`, "ws-"+id, id, id, id)
	}
	execRaw(t, path, `INSERT INTO deploy_mediators (repo_key, workspace_id) VALUES ('/tmp/repo', 'ws-repo-mediator')`)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open on a layout-239 database: %v", err)
	}
	handle.Close()

	// Assert
	// The deploy mediator stores no kind: it is read off deploy_mediators.
	for id, want := range map[string]string{"ws-repo": "repository", "ws-repo-mediator": "", "ws-repo-feature": ""} {
		if got := rawScalar[string](t, path, `SELECT leads FROM workspaces WHERE id = ?`, id); got != want {
			t.Errorf("%s leads %q, want %q", id, got, want)
		}
	}
}

func TestTheSpaceKindsStepIsAdditive(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 240)

	// Assert
	if step.Name != "space_kinds" || step.Kind != MigrationAdditive || step.DDL == "" || step.Rewrite != nil {
		t.Fatalf("migration 240 = %s (%v), want space_kinds, additive, DDL alone", step.Name, step.Kind)
	}
}
