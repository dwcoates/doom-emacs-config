package wsm

import (
	"context"
	"database/sql"
	"errors"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
)

func TestCreatedEdgeFollowsOnlyAnAgentsCreate(t *testing.T) {
	parent, asker := WorkspaceID("ws-parent"), WorkspaceID("ws-asker")
	tests := []struct {
		name                string
		parent, requestedBy *WorkspaceID
		want                ParentEdge
	}{
		{name: "an agent's create under a parent is followed", parent: &parent, requestedBy: &asker, want: ParentEdge{Parent: &parent, Follows: true}},
		{name: "the parent's own create is followed", parent: &parent, requestedBy: &parent, want: ParentEdge{Parent: &parent, Follows: true}},
		{name: "the user's create under a parent is quiet", parent: &parent, want: ParentEdge{Parent: &parent}},
		{name: "an agent's top-level create follows nothing", requestedBy: &asker, want: TopLevel},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := createdEdge(tt.parent, tt.requestedBy)

			// Assert
			if !sameEdge(got, tt.want) {
				t.Fatalf("createdEdge = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestMovedEdgeFollowsOnlyAnAdoption(t *testing.T) {
	parent, other := WorkspaceID("ws-parent"), WorkspaceID("ws-other")
	tests := []struct {
		name          string
		parent, asker *WorkspaceID
		want          ParentEdge
	}{
		{name: "an agent adopting under itself is followed", parent: &parent, asker: &parent, want: ParentEdge{Parent: &parent, Follows: true}},
		{name: "an agent filing under another workspace is quiet", parent: &parent, asker: &other, want: ParentEdge{Parent: &parent}},
		{name: "the user's move is quiet", parent: &parent, want: ParentEdge{Parent: &parent}},
		{name: "an agent's move to the top level follows nothing", asker: &other, want: TopLevel},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := movedEdge(tt.parent, tt.asker)

			// Assert
			if !sameEdge(got, tt.want) {
				t.Fatalf("movedEdge = %+v, want %+v", got, tt.want)
			}
		})
	}
}

// sameEdge compares two edges by the parent they name.
func sameEdge(a, b ParentEdge) bool {
	return a.Follows == b.Follows && (a.Parent == nil) == (b.Parent == nil) && (a.Parent == nil || *a.Parent == *b.Parent)
}

func TestParentEdgeCheckRefusesAFollowingWithNoParent(t *testing.T) {
	parent := WorkspaceID("ws-parent")
	tests := []struct {
		name    string
		edge    ParentEdge
		wantErr bool
	}{
		{name: "a followed parent", edge: ParentEdge{Parent: &parent, Follows: true}},
		{name: "a quiet parent", edge: ParentEdge{Parent: &parent}},
		{name: "the top level", edge: TopLevel},
		{name: "a following with no parent", edge: ParentEdge{Follows: true}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := tt.edge.check("ws-child")

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("check = %v, want an error %v", err, tt.wantErr)
			}
		})
	}
}

func TestRegisterRecordsWhetherTheParentFollows(t *testing.T) {
	tests := []struct {
		name          string
		withParent    bool
		withRequester bool
		want          bool
	}{
		{name: "an agent's create under a parent", withParent: true, withRequester: true, want: true},
		{name: "the user's create under a parent", withParent: true},
		{name: "an agent's top-level create", withRequester: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "owner", "asker")
			var facts RegisterFacts
			if tt.withParent {
				facts.Parent = f.id("owner")
			}
			if tt.withRequester {
				facts.RequestedBy = f.id("asker")
			}

			// Act
			ws, err := registerDerived(t, s, f.repoDir, "derived", facts)
			if err != nil {
				t.Fatalf("RegisterWorkspace: %v", err)
			}
			got, err := s.Workspace(context.Background(), ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if got.ParentFollows != tt.want || ws.ParentFollows != tt.want {
				t.Fatalf("ParentFollows = %v (registered %v), want %v", got.ParentFollows, ws.ParentFollows, tt.want)
			}
		})
	}
}

func TestSetParentRecordsWhetherTheNewParentFollows(t *testing.T) {
	tests := []struct {
		name string
		// act retargets "child" and answers the change.
		act         func(t *testing.T, s *store, f parentFamily) ParentChange
		wantFollows bool
	}{
		{name: "an agent adopting the workspace under itself", act: func(t *testing.T, s *store, f parentFamily) ParentChange {
			return f.moveAskedBy(t, s, "child", "parent", "parent")
		}, wantFollows: true},
		{name: "an agent filing the workspace under another", act: func(t *testing.T, s *store, f parentFamily) ParentChange {
			return f.moveAskedBy(t, s, "child", "parent", "other")
		}},
		{name: "the user moving the workspace", act: func(t *testing.T, s *store, f parentFamily) ParentChange {
			return f.retarget(t, s, "child", "parent")
		}},
		{name: "a landing-only retarget keeps an adoption's following", act: func(t *testing.T, s *store, f parentFamily) ParentChange {
			f.moveAskedBy(t, s, "child", "parent", "parent")
			change, err := s.SetParent(context.Background(), *f.id("child"), Retarget{KeepParent: true, Landing: &LandingChoice{}})
			if err != nil {
				t.Fatalf("SetParent(keep): %v", err)
			}
			return change
		}, wantFollows: true},
		{name: "a move to the top level follows nothing", act: func(t *testing.T, s *store, f parentFamily) ParentChange {
			f.moveAskedBy(t, s, "child", "parent", "parent")
			return f.retarget(t, s, "child", "")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "child", "parent", "other")

			// Act
			change := tt.act(t, s, f)

			// Assert
			got, err := s.Workspace(context.Background(), *f.id("child"))
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if got.ParentFollows != tt.wantFollows || change.After.ParentFollows != tt.wantFollows {
				t.Fatalf("ParentFollows = %v (change after %v), want %v", got.ParentFollows, change.After.ParentFollows, tt.wantFollows)
			}
		})
	}
}

func TestRestoreParentPutsTheFollowingBack(t *testing.T) {
	// Arrange: adopted under "parent", then moved by the user under "other".
	s, _ := testStore(t)
	f := newParentFamily(t, s, "child", "parent", "other")
	f.moveAskedBy(t, s, "child", "parent", "parent")
	change := f.retarget(t, s, "child", "other")

	// Act
	stale, err := s.RestoreParent(context.Background(), change)

	// Assert
	if err != nil || stale {
		t.Fatalf("RestoreParent = stale %v, %v", stale, err)
	}
	got, err := s.Workspace(context.Background(), *f.id("child"))
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Parent == nil || *got.Parent != *f.id("parent") || !got.ParentFollows {
		t.Fatalf("restored to parent %v following %v, want the adopting parent, following", got.Parent, got.ParentFollows)
	}
}

func TestAParentGoingAwayTakesItsFollowingWithIt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "child", "parent")
	f.moveAskedBy(t, s, "child", "parent", "parent")
	parent := *f.id("parent")

	// Act: the parent is forgotten, which files the child into its space.
	_, err := s.Forget(context.Background(), parent)
	got, readErr := s.Workspace(context.Background(), *f.id("child"))

	// Assert
	if err != nil || readErr != nil {
		t.Fatalf("Forget = %v, Workspace = %v", err, readErr)
	}
	if got.Parent != nil || got.ParentFollows {
		t.Fatalf("parent %v following %v, want neither", got.Parent, got.ParentFollows)
	}
}

func TestAParentsRowNeverGoesAheadOfItsChild(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "child", "parent")
	f.moveAskedBy(t, s, "child", "parent", "parent")
	parent := *f.id("parent")
	corrupt(t, s, `DELETE FROM creation_jobs WHERE workspace_id = ?`, parent)

	// Act: a raw delete, whose ON DELETE SET NULL would orphan the child.
	_, err := s.db().ExecContext(context.Background(), `DELETE FROM workspaces WHERE id = ?`, parent)

	// Assert: the space tree refuses it.
	if err == nil || !strings.Contains(err.Error(), "sits in a space") {
		t.Fatalf("delete = %v, want the space tree to refuse orphaning the child", err)
	}
}

func TestAFollowingWithNoParentIsRefusedOnRead(t *testing.T) {
	// Arrange: the repository's lead, which has no parent, with a following
	// written behind the trigger's back (it fires only when parent_id is
	// written).
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET parent_follows = 1 WHERE id = ?`, ws.ID)

	// Act
	_, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "parent_follows" {
		t.Fatalf("Workspace = %v, want a decode error naming parent_follows", err)
	}
}

func TestWriteParentRefusesAFollowingWithNoParent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)

	// Act
	err := s.write(context.Background(), "test", dlog.Context{}, func(ctx context.Context, tx *sql.Tx) error {
		return writeParent(ctx, tx, ws.ID, ParentEdge{Follows: true})
	})

	// Assert
	if err == nil {
		t.Fatal("writeParent wrote a following with no parent")
	}
	if got := scalar[int](t, s, `SELECT parent_follows FROM workspaces WHERE id = ?`, ws.ID); got != 0 {
		t.Fatalf("parent_follows = %d, want nothing written", got)
	}
}

func TestTheParentFollowsStepIsAdditive(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 239)

	// Assert
	if step.Name != "parent_follows" || step.Kind != MigrationAdditive || step.DDL == "" || step.Rewrite != nil {
		t.Fatalf("migration 239 = %s (%v), want parent_follows, additive, DDL alone", step.Name, step.Kind)
	}
}

func TestTheParentFollowsStepKeepsAgentMadeChildrenFollowed(t *testing.T) {
	// Arrange: a layout-238 file with a parent, an agent-made child, a
	// user-made child and a top-level workspace an agent asked for.
	path := fixtureAt(t, 238)
	insert := func(id string, parent, requestedBy any) {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, requested_by, closed, attention, is_current, created_at)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', ?, ?, 0, 0, 0, 1)`, id, id, id, id, parent, requestedBy)
	}
	insert("ws-parent", nil, nil)
	insert("ws-agent-made", "ws-parent", "ws-parent")
	insert("ws-user-made", "ws-parent", nil)
	insert("ws-top", nil, "ws-parent")

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open on a layout-238 database: %v", err)
	}
	handle.Close()

	// Assert
	for id, want := range map[string]int{"ws-agent-made": 1, "ws-user-made": 0, "ws-top": 0, "ws-parent": 0} {
		if got := rawScalar[int](t, path, `SELECT parent_follows FROM workspaces WHERE id = ?`, id); got != want {
			t.Errorf("%s parent_follows = %d, want %d", id, got, want)
		}
	}
}
