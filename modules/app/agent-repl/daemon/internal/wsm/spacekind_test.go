package wsm

import (
	"context"
	"database/sql"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
)

func TestLeadsOf(t *testing.T) {
	tests := []struct {
		name           string
		dir, repoDir   string
		deployMediator bool
		want           SpaceKind
		wantErr        bool
	}{
		{name: "the workspace on the main checkout leads its repository", dir: "/src/repo", repoDir: "/src/repo", want: SpaceRepository},
		{name: "a linked worktree recorded as the deploy mediator leads the merge queue", dir: "/src/repo-mediator", repoDir: "/src/repo", deployMediator: true, want: SpaceMergeQueue},
		{name: "a linked worktree recorded as nothing leads nothing", dir: "/src/repo-feature", repoDir: "/src/repo", want: LeadsNothing},
		{name: "the main checkout recorded as the deploy mediator is refused", dir: "/src/repo", repoDir: "/src/repo", deployMediator: true, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := leadsOf(tt.dir, tt.repoDir, tt.deployMediator)

			// Assert
			if (err != nil) != tt.wantErr || got != tt.want {
				t.Fatalf("leadsOf(%q, %q, %v) = %q, %v; want %q (error %v)", tt.dir, tt.repoDir, tt.deployMediator, got, err, tt.want, tt.wantErr)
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

func TestWorkspaceLeadsOfAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()

	// Act
	_, err := workspaceLeads(ctx, s.q(ctx), "ws-unknown")

	// Assert
	if !errors.Is(err, sql.ErrNoRows) {
		t.Fatalf("workspaceLeads = %v, want no row", err)
	}
}

// TestAWorkspaceWhoseRepositoryIsMissingIsRefusedOnRead pins that the space a
// workspace leads is never guessed: a workspace whose repository row is gone
// (written by a handle that did not enforce foreign keys) fails its read
// loudly, so no caller can mistake the repository's lead for a linked
// workspace.
func TestAWorkspaceWhoseRepositoryIsMissingIsRefusedOnRead(t *testing.T) {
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
	_, err = s.Workspace(context.Background(), WorkspaceID(id))

	// Assert
	if err == nil || errors.Is(err, ErrNotFound) {
		t.Fatalf("Workspace = %v, want a failed read", err)
	}
}
