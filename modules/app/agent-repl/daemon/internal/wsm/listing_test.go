package wsm

import (
	"context"
	"testing"
	"time"
)

// listingOf answers the registry listing's records by id.
func listingOf(t *testing.T, s *store) map[WorkspaceID]Workspace {
	t.Helper()
	registry, err := s.ReadRegistry(context.Background())
	if err != nil {
		t.Fatalf("ReadRegistry: %v", err)
	}
	out := map[WorkspaceID]Workspace{}
	for _, ws := range registry.Workspaces {
		out[ws.ID] = ws
	}
	return out
}

func TestTheRegistryListingCarriesEveryKindOfLead(t *testing.T) {
	leadOf := func(kind SpaceKind) string {
		return `SELECT id FROM workspaces WHERE repo_id = ? AND leads = '` + string(kind) + `'`
	}
	tests := []struct {
		name     string
		kind     SpaceKind
		finished bool
	}{
		{name: "a repository's lead", kind: SpaceRepository},
		{name: "a subsection's lead", kind: SpaceSubsection},
		{name: "a finished subsection's lead", kind: SpaceSubsection, finished: true},
		{name: "the one-shots' lead, holding no member", kind: SpaceOneShots},
		{name: "a merge queue's lead", kind: SpaceMergeQueue},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			ws := registerIn(t, s, t.TempDir(), "member", nil)
			sub := mustSubsection(t, s, ws.Repo, "grouped")
			queue := registerIn(t, s, t.TempDir(), "queue", nil)
			if tt.kind == SpaceMergeQueue {
				if err := s.RecordMergeQueueLead(ctx, RepoKey(t.TempDir()), queue.ID); err != nil {
					t.Fatalf("RecordMergeQueueLead: %v", err)
				}
				ws = queue
			}
			if tt.finished {
				if err := s.DeleteSubsection(ctx, sub.ID); err != nil {
					t.Fatalf("DeleteSubsection: %v", err)
				}
			}
			id := WorkspaceID(scalar[string](t, s, leadOf(tt.kind), ws.Repo))

			// Act
			lead, ok := listingOf(t, s)[id]

			// Assert
			if !ok || lead.Leads != tt.kind || lead.Finished != tt.finished {
				t.Fatalf("listing[%s] = %+v, %v; want the %s lead, finished %v", id, lead, ok, tt.kind, tt.finished)
			}
		})
	}
}

func TestTheRegistryListingHoldsEveryWorkspaceALeadIsReferencedBy(t *testing.T) {
	// Arrange: a workspace a subsection's lead asked for, and the lead's own
	// parent.
	s, _ := testStore(t)
	ws := registerIn(t, s, t.TempDir(), "member", nil)
	sub := mustSubsection(t, s, ws.Repo, "grouped")
	corrupt(t, s, `UPDATE workspaces SET requested_by = ? WHERE id = ?`, sub.ID, ws.ID)

	// Act
	listed := listingOf(t, s)

	// Assert
	for _, record := range listed {
		for name, ref := range map[string]*WorkspaceID{"parent": record.Parent, "requested_by": record.RequestedBy} {
			if ref == nil {
				continue
			}
			if _, ok := listed[*ref]; !ok {
				t.Fatalf("workspace %s names %s as its %s, which the listing does not hold", record.ID, *ref, name)
			}
		}
	}
	if by := listed[ws.ID].RequestedBy; by == nil || *by != WorkspaceID(sub.ID) {
		t.Fatalf("requested_by = %v, want the subsection's lead %s", by, sub.ID)
	}
}

func TestAFinishedSubsectionsLeadIsPurgedAndItsMembersRefiled(t *testing.T) {
	// Arrange: a finished subsection's lead with a finished member still under it.
	s, _ := testStore(t)
	ctx := context.Background()
	ws := registerIn(t, s, t.TempDir(), "member", nil)
	sub := mustSubsection(t, s, ws.Repo, "grouped")
	lead := WorkspaceID(sub.ID)
	mustPlace(t, s, ws.ID, &sub.ID, AtEnd{})
	finish := Finish{At: time.UnixMilli(1_000), By: FinishByUser, Outcome: OutcomeAbandoned}
	for _, id := range []WorkspaceID{ws.ID, lead} {
		if err := s.MarkFinished(ctx, id, finish); err != nil {
			t.Fatalf("MarkFinished(%s): %v", id, err)
		}
	}

	// Act
	err := s.OwePurge(ctx, lead, time.UnixMilli(2_000))
	if err == nil {
		_, err = s.Forget(ctx, lead)
	}

	// Assert
	if err != nil {
		t.Fatalf("purge of the lead: %v", err)
	}
	listed := listingOf(t, s)
	if _, held := listed[lead]; held || !listed[ws.ID].Finished {
		t.Fatalf("listing = %+v, want the lead gone and its finished member kept", listed)
	}
}
