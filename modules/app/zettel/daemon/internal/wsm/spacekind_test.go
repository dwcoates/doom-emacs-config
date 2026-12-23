package wsm

import (
	"context"
	"testing"

	"zettel/daemon/internal/dlog"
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

func TestAWorkspaceReadsTheSpaceItLeads(t *testing.T) {
	tests := []struct {
		name string
		// arrange registers the workspace under test and answers it.
		arrange   func(t *testing.T, s *store) Workspace
		wantLeads SpaceKind
	}{
		{name: "the main worktree's workspace leads its repository", arrange: func(t *testing.T, s *store) Workspace {
			return testWorkspace(t, s)
		}, wantLeads: SpaceRepository},
		{name: "a linked worktree leads nothing", arrange: func(t *testing.T, s *store) Workspace {
			return testLinkedWorkspace(t, s)
		}, wantLeads: LeadsNothing},
		{name: "the recorded merge queue lead leads the merge queue", arrange: func(t *testing.T, s *store) Workspace {
			ws := testLinkedWorkspace(t, s)
			if err := s.RecordMergeQueueLead(context.Background(), RepoKey(repoDirOf(t, s, ws)), ws.ID); err != nil {
				t.Fatalf("RecordMergeQueueLead: %v", err)
			}
			return ws
		}, wantLeads: SpaceMergeQueue},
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
			if err != nil || got.Leads != tt.wantLeads {
				t.Fatalf("Workspace = leads %q, %v; want %q", got.Leads, err, tt.wantLeads)
			}
			if got.LeadsRepository() != (tt.wantLeads == SpaceRepository) || got.LeadsMergeQueue() != (tt.wantLeads == SpaceMergeQueue) {
				t.Fatalf("LeadsRepository = %v, LeadsMergeQueue = %v; want them to follow leads %q", got.LeadsRepository(), got.LeadsMergeQueue(), tt.wantLeads)
			}
			if txErr != nil || inTx != tt.wantLeads {
				t.Fatalf("workspaceLeads = %q, %v; want %q, as the whole row reads", inTx, txErr, tt.wantLeads)
			}
		})
	}
}

func TestTheSpaceKindsStepMarksEachRepositoryLead(t *testing.T) {
	// Arrange: a layout-239 file with a main checkout's workspace, a deploy
	// lead and a linked workspace.
	path := fixtureAt(t, 239)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	for _, id := range []string{"repo", "repo-lead", "repo-feature"} {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', 0, 0, 0, 1)`, "ws-"+id, id, id, id)
	}
	execRaw(t, path, `INSERT INTO deploy_mediators (repo_key, workspace_id) VALUES ('/tmp/repo', 'ws-repo-lead')`)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open on a layout-239 database: %v", err)
	}
	handle.Close()

	// Assert
	// The merge queue lead stores no kind at layout 240; layout 245 stores it
	// as its repository's merge queue lead (leads.go).
	for id, want := range map[string]string{"ws-repo": "repository", "ws-repo-lead": "merge_queue", "ws-repo-feature": ""} {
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

func TestMadeWithItsSpace(t *testing.T) {
	tests := []struct {
		kind SpaceKind
		want bool
	}{
		{kind: LeadsNothing, want: false},
		{kind: SpaceRepository, want: false},
		{kind: SpaceSubsection, want: true},
		{kind: SpaceOneShots, want: true},
		{kind: SpaceMergeQueue, want: true},
	}
	for _, tt := range tests {
		t.Run(string(tt.kind), func(t *testing.T) {
			// Act
			got := tt.kind.MadeWithItsSpace()

			// Assert
			if got != tt.want {
				t.Fatalf("%q.MadeWithItsSpace() = %v, want %v", tt.kind, got, tt.want)
			}
		})
	}
}

func TestOwnName(t *testing.T) {
	tests := []struct {
		name  string
		leads SpaceKind
		named bool
	}{
		{name: "an ordinary workspace is addressed by its name", leads: LeadsNothing, named: true},
		{name: "a repository's lead is addressed by its name", leads: SpaceRepository, named: true},
		{name: "a subsection's lead has its space's name, not its own", leads: SpaceSubsection},
		{name: "the one-shots' lead has its space's name, not its own", leads: SpaceOneShots},
		{name: "a merge queue's lead has its space's name, not its own", leads: SpaceMergeQueue},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, named := Workspace{Name: "n", Leads: tt.leads}.OwnName()

			// Assert
			want := ""
			if tt.named {
				want = "n"
			}
			if got != want || named != tt.named {
				t.Fatalf("OwnName = %q, %v; want %q, %v", got, named, want, tt.named)
			}
		})
	}
}
