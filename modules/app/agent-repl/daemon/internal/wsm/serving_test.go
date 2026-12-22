package wsm

import (
	"context"
	"errors"
	"slices"
	"testing"

	"agent-repld/internal/dlog"
	"agentrepl/logging/logsite"
)

func TestClaimServingRecordsTheOwner(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	instance := NewInstanceID()

	// Act
	if err := s.ClaimServing(context.Background(), ws.ID, instance); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}
	got, err := s.Serving(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Serving: %v", err)
	}
	if got == nil || *got != instance {
		t.Fatalf("serving = %v, want %q", got, instance)
	}
}

func TestClaimServingTransfersOwnership(t *testing.T) {
	// Arrange — the handover's per-workspace transfer: the successor claims a
	// workspace the incumbent still names.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	incumbent := NewInstanceID()
	successor := NewInstanceID()
	if err := s.ClaimServing(context.Background(), ws.ID, incumbent); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	if err := s.ClaimServing(context.Background(), ws.ID, successor); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Assert
	got, err := s.Serving(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Serving: %v", err)
	}
	if got == nil || *got != successor {
		t.Fatalf("serving = %v, want %q", got, successor)
	}
}

func TestClaimServingRefusesAnEmptyInstance(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.ClaimServing(context.Background(), ws.ID, InstanceID(""))

	// Assert
	if err == nil {
		t.Fatalf("ClaimServing with no instance succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.claim_serving", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestClaimServingRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.ClaimServing(context.Background(), WorkspaceID("absent"), NewInstanceID())

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("ClaimServing = %v, want ErrNotFound", err)
	}
}

func TestServingReportsNoneWhenUnclaimed(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	got, err := s.Serving(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Serving: %v", err)
	}
	if got != nil {
		t.Fatalf("serving = %q, want none", *got)
	}
}

func TestServingRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.Serving(context.Background(), WorkspaceID("absent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Serving = %v, want ErrNotFound", err)
	}
}

func TestReleaseServingGivesUpOwnership(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	instance := NewInstanceID()
	if err := s.ClaimServing(context.Background(), ws.ID, instance); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	if err := s.ReleaseServing(context.Background(), ws.ID, instance); err != nil {
		t.Fatalf("ReleaseServing: %v", err)
	}

	// Assert
	got, err := s.Serving(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Serving: %v", err)
	}
	if got != nil {
		t.Fatalf("serving = %q after release, want none", *got)
	}
}

func TestReleaseServingRefusesABystander(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	owner := NewInstanceID()
	bystander := NewInstanceID()
	if err := s.ClaimServing(context.Background(), ws.ID, owner); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	err := s.ReleaseServing(context.Background(), ws.ID, bystander)

	// Assert
	var refusal *ServingError
	if !errors.As(err, &refusal) {
		t.Fatalf("ReleaseServing = %v, want a *ServingError", err)
	}
	if refusal.Holder != owner || refusal.Claimant != bystander {
		t.Fatalf("refusal = %+v, want the real owner named", refusal)
	}
	if !loggedOperation(log, "daemon.wsm.release_serving", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestReleaseServingRefusesAnUnservedWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.ReleaseServing(context.Background(), ws.ID, NewInstanceID())

	// Assert
	var refusal *ServingError
	if !errors.As(err, &refusal) || refusal.Holder != "" {
		t.Fatalf("ReleaseServing = %v, want a *ServingError naming no holder", err)
	}
}

func TestClaimUnownedServing(t *testing.T) {
	claimant := NewInstanceID()
	other := NewInstanceID()
	tests := []struct {
		name        string
		standing    *InstanceID
		wantClaimed bool
		wantHolder  InstanceID
		wantOwner   InstanceID
	}{
		{name: "an unowned workspace is claimed", standing: nil, wantClaimed: true, wantOwner: claimant},
		{name: "a workspace the claimant already serves stays claimed", standing: &claimant, wantClaimed: true, wantOwner: claimant},
		{name: "a workspace another instance serves is not taken", standing: &other, wantClaimed: false, wantHolder: other, wantOwner: other},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			if tt.standing != nil {
				if err := s.ClaimServing(context.Background(), ws.ID, *tt.standing); err != nil {
					t.Fatalf("ClaimServing: %v", err)
				}
			}

			// Act
			claimed, holder, err := s.ClaimUnownedServing(context.Background(), ws.ID, claimant)

			// Assert
			if err != nil {
				t.Fatalf("ClaimUnownedServing: %v", err)
			}
			if claimed != tt.wantClaimed || holder != tt.wantHolder {
				t.Fatalf("ClaimUnownedServing = (%v, %q), want (%v, %q)", claimed, holder, tt.wantClaimed, tt.wantHolder)
			}
			got, err := s.Serving(context.Background(), ws.ID)
			if err != nil {
				t.Fatalf("Serving: %v", err)
			}
			if got == nil || *got != tt.wantOwner {
				t.Fatalf("serving = %v, want %q", got, tt.wantOwner)
			}
		})
	}
}

func TestClaimUnownedServingRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, _, err := s.ClaimUnownedServing(context.Background(), WorkspaceID("absent"), NewInstanceID())

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("ClaimUnownedServing on an unknown workspace = %v, want ErrNotFound", err)
	}
}

func TestRequireInstance(t *testing.T) {
	tests := []struct {
		name    string
		daemon  InstanceID
		wantErr bool
	}{
		{name: "an instance passes", daemon: "instance-a", wantErr: false},
		{name: "no instance is refused at error", daemon: "", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)

			// Act
			err := s.requireInstance("daemon.wsm.test_write", dlog.Context{"workspace": "w1"}, tt.daemon, logsite.Msg("refused a test write with no instance"))

			// Assert
			if gotErr := err != nil; gotErr != tt.wantErr {
				t.Fatalf("requireInstance = %v, want an error %v", err, tt.wantErr)
			}
			if tt.wantErr && !errors.Is(err, errEmptyInstance) {
				t.Fatalf("requireInstance = %v, want errEmptyInstance", err)
			}
			if got := loggedOperation(log, "daemon.wsm.test_write", "error"); got != tt.wantErr {
				t.Fatalf("logged at error = %v, want %v: %v", got, tt.wantErr, log.Records())
			}
		})
	}
}

func TestClaimServingRecordsTakingAnotherInstancesRow(t *testing.T) {
	tests := []struct {
		name       string
		holder     func(claimer InstanceID) InstanceID
		wantRecord bool
	}{
		{name: "a row another instance holds", holder: func(InstanceID) InstanceID { return NewInstanceID() }, wantRecord: true},
		{name: "a row the claimer already holds", holder: func(claimer InstanceID) InstanceID { return claimer }, wantRecord: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ws := testWorkspace(t, s)
			claimer := NewInstanceID()
			if err := s.ClaimServing(context.Background(), ws.ID, tt.holder(claimer)); err != nil {
				t.Fatalf("ClaimServing: %v", err)
			}

			// Act
			if err := s.ClaimServing(context.Background(), ws.ID, claimer); err != nil {
				t.Fatalf("ClaimServing: %v", err)
			}

			// Assert
			_, recorded := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.wsm.claim_serving", Message: "took the workspace's serving ownership from another instance"})
			if recorded != tt.wantRecord {
				t.Fatalf("take-over recorded = %v, want %v", recorded, tt.wantRecord)
			}
		})
	}
}

func TestServingOfAnswersEachWorkspacesOwnerInOneRead(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	served := testWorkspace(t, s)
	unserved := testWorkspace(t, s)
	instance := NewInstanceID()
	if err := s.ClaimServing(context.Background(), served.ID, instance); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	got, err := s.ServingOf(context.Background(), []WorkspaceID{served.ID, unserved.ID})

	// Assert
	if err != nil {
		t.Fatalf("ServingOf: %v", err)
	}
	if owner := got[served.ID]; owner == nil || *owner != instance {
		t.Fatalf("served owner = %v, want %q", owner, instance)
	}
	if owner, held := got[unserved.ID]; !held || owner != nil {
		t.Fatalf("unserved = %v (held %v), want present with no owner", owner, held)
	}
}

func TestServingOfLeavesAnUnknownWorkspaceOutOfItsAnswer(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	got, err := s.ServingOf(context.Background(), []WorkspaceID{ws.ID, "absent"})

	// Assert
	if err != nil {
		t.Fatalf("ServingOf = %v, want no refusal for one unknown workspace", err)
	}
	if _, held := got["absent"]; held || len(got) != 1 {
		t.Fatalf("answer = %v, want only the known workspace", got)
	}
}

func TestServingOfAnswersNothingForNoWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	got, err := s.ServingOf(context.Background(), nil)

	// Assert
	if err != nil || len(got) != 0 {
		t.Fatalf("ServingOf(nil) = %v, %v; want an empty answer", got, err)
	}
}

// TestReleaseOthersServing pins the release a daemon that runs alone makes at
// its boot: every row naming another instance is cleared and answered, and
// this daemon's own rows and the unserved rows stand.
func TestReleaseOthersServing(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, _ := testStore(t)
	self, gone := NewInstanceID(), NewInstanceID()
	mine := testWorkspaceNamed(t, s, "mine")
	theirs := testWorkspaceNamed(t, s, "theirs")
	unserved := testWorkspaceNamed(t, s, "unserved")
	if err := s.ClaimServing(ctx, mine.ID, self); err != nil {
		t.Fatalf("ClaimServing(mine): %v", err)
	}
	if err := s.ClaimServing(ctx, theirs.ID, gone); err != nil {
		t.Fatalf("ClaimServing(theirs): %v", err)
	}

	listed, err := s.ServedByOthers(ctx, self)
	if err != nil {
		t.Fatalf("ServedByOthers: %v", err)
	}

	// Act
	released, err := s.ReleaseOthersServing(ctx, self)
	if err != nil {
		t.Fatalf("ReleaseOthersServing: %v", err)
	}
	owners, err := s.ServingOf(ctx, []WorkspaceID{mine.ID, theirs.ID, unserved.ID})
	if err != nil {
		t.Fatalf("ServingOf: %v", err)
	}

	// Assert
	t.Run("it answers exactly the rows that named another instance", func(t *testing.T) {
		if len(released) != 1 || released[0] != (ServingRelease{Workspace: theirs.ID, Instance: gone}) {
			t.Fatalf("released = %+v, want only %s from %s", released, theirs.ID, gone)
		}
	})
	t.Run("the listing before the release names the same rows", func(t *testing.T) {
		if !slices.Equal(listed, released) {
			t.Fatalf("ServedByOthers = %+v, ReleaseOthersServing released %+v; want the same rows", listed, released)
		}
	})
	t.Run("a row naming another instance is cleared", func(t *testing.T) {
		if owners[theirs.ID] != nil {
			t.Fatalf("serving = %q, want none", *owners[theirs.ID])
		}
	})
	t.Run("this daemon's own row stands", func(t *testing.T) {
		if owners[mine.ID] == nil || *owners[mine.ID] != self {
			t.Fatalf("serving = %v, want %s", owners[mine.ID], self)
		}
	})
	t.Run("an unserved row stays unserved", func(t *testing.T) {
		if owners[unserved.ID] != nil {
			t.Fatalf("serving = %q, want none", *owners[unserved.ID])
		}
	})
	t.Run("a second release finds nothing left", func(t *testing.T) {
		again, err := s.ReleaseOthersServing(ctx, self)
		if err != nil || len(again) != 0 {
			t.Fatalf("ReleaseOthersServing again = (%+v, %v), want nothing", again, err)
		}
	})
}

func TestReleaseOthersServingRefusesNoInstance(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	gone := NewInstanceID()
	if err := s.ClaimServing(ctx, ws.ID, gone); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	_, err := s.ReleaseOthersServing(ctx, "")

	// Assert
	if !errors.Is(err, errEmptyInstance) {
		t.Fatalf("ReleaseOthersServing = %v, want errEmptyInstance", err)
	}
	if !loggedOperation(log, "daemon.wsm.release_others_serving", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	owner, err := s.Serving(ctx, ws.ID)
	if err != nil || owner == nil || *owner != gone {
		t.Fatalf("serving after the refusal = (%v, %v), want %s kept", owner, err, gone)
	}
}

// TestReleasedServingContext pins the one log context of a release: the row
// count, every workspace, and each named instance once.
func TestReleasedServingContext(t *testing.T) {
	tests := []struct {
		name          string
		released      []ServingRelease
		wantWorkspace []string
		wantInstances []string
	}{
		{name: "no row", released: nil, wantWorkspace: []string{}, wantInstances: []string{}},
		{
			name:          "two rows of one instance name it once",
			released:      []ServingRelease{{Workspace: "ws-a", Instance: "gone"}, {Workspace: "ws-b", Instance: "gone"}},
			wantWorkspace: []string{"ws-a", "ws-b"},
			wantInstances: []string{"gone"},
		},
		{
			name:          "rows of two instances name both in row order",
			released:      []ServingRelease{{Workspace: "ws-a", Instance: "older"}, {Workspace: "ws-b", Instance: "old"}},
			wantWorkspace: []string{"ws-a", "ws-b"},
			wantInstances: []string{"older", "old"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := ReleasedServingContext(tt.released)

			// Assert
			if got["released"] != len(tt.released) {
				t.Fatalf("released = %v, want %d", got["released"], len(tt.released))
			}
			if ws, _ := got["workspaces"].([]string); !slices.Equal(ws, tt.wantWorkspace) {
				t.Fatalf("workspaces = %v, want %v", got["workspaces"], tt.wantWorkspace)
			}
			if in, _ := got["gone_instances"].([]string); !slices.Equal(in, tt.wantInstances) {
				t.Fatalf("gone_instances = %v, want %v", got["gone_instances"], tt.wantInstances)
			}
		})
	}
}
