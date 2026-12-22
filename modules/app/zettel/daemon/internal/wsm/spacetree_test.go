package wsm

import (
	"context"
	"slices"
	"testing"
)

// spaceTree is a repository arranged as the space tree stores it: "lead"
// leads a subsection, "member" is filed in it (its lead's quiet child),
// "nested" is the member's own child, "dispatched" is a child the lead
// followed, and "loose" is filed into the repository's own space (its main
// workspace's quiet child).
func spaceTree(t *testing.T, s *store) parentFamily {
	t.Helper()
	f := newParentFamily(t, s, "lead", "member", "nested", "dispatched", "loose")
	main := scalar[string](t, s, `SELECT id FROM workspaces WHERE leads = 'repository'`)
	corrupt(t, s, `UPDATE workspaces SET leads = 'subsection' WHERE id = ?`, *f.id("lead"))
	edges := []struct {
		child, parent string
		follows       bool
	}{
		{"member", string(*f.id("lead")), false},
		{"nested", string(*f.id("member")), true},
		{"dispatched", string(*f.id("lead")), true},
		{"loose", main, false},
	}
	for _, e := range edges {
		corrupt(t, s, `UPDATE workspaces SET parent_id = ?, parent_follows = ? WHERE id = ?`, e.parent, e.follows, *f.id(e.child))
	}
	return f
}

func TestTheSpaceTreeReadsAsItWasDrawnBefore(t *testing.T) {
	tests := []struct {
		name           string
		ws             string
		wantParent     string
		wantSubsection string
	}{
		{name: "a member of a subsection reads as its root", ws: "member", wantSubsection: "lead"},
		{name: "a member's own child keeps its parent and sits in the subsection", ws: "nested", wantParent: "member", wantSubsection: "lead"},
		{name: "a child the lead followed keeps the lead as its parent", ws: "dispatched", wantParent: "lead"},
		{name: "a member of the repository's own space reads as a root in no subsection", ws: "loose"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := spaceTree(t, s)

			// Act
			got, err := s.Workspace(context.Background(), *f.id(tt.ws))

			// Assert
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if wantParent := f.id(tt.wantParent); (got.Parent == nil) != (wantParent == nil) || (got.Parent != nil && *got.Parent != *wantParent) {
				t.Errorf("Parent = %v, want %v", got.Parent, wantParent)
			}
			wantSubsection := (*SubsectionID)(nil)
			if tt.wantSubsection != "" {
				id := SubsectionID(*f.id(tt.wantSubsection))
				wantSubsection = &id
			}
			if (got.Subsection == nil) != (wantSubsection == nil) || (got.Subsection != nil && *got.Subsection != *wantSubsection) {
				t.Errorf("Subsection = %v, want %v", got.Subsection, wantSubsection)
			}
		})
	}
}

func TestARootStoringItsSubsectionStillReadsIt(t *testing.T) {
	// Arrange: today's shape, a root that stores its subsection.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "root")
	sub, err := s.CreateSubsection(context.Background(), f.byName["root"].Repo, "Stored")
	if err != nil {
		t.Fatalf("CreateSubsection: %v", err)
	}
	if err := s.PlaceWorkspaces(context.Background(), []WorkspaceID{*f.id("root")}, &sub.ID, AtEnd{}); err != nil {
		t.Fatalf("PlaceWorkspaces: %v", err)
	}

	// Act
	got, err := s.Workspace(context.Background(), *f.id("root"))

	// Assert
	if err != nil || got.Subsection == nil || *got.Subsection != sub.ID || got.Parent != nil {
		t.Fatalf("Workspace = subsection %v, parent %v, %v; want the stored subsection %s at the top", got.Subsection, got.Parent, err, sub.ID)
	}
}

func TestTheArrangementDrawsASubsectionsLeadAsItsSubsection(t *testing.T) {
	for _, kind := range []string{"subsection", "one_shots"} {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := spaceTree(t, s)
			if kind == "one_shots" {
				// The repository's own one-shots space stands aside first.
				corrupt(t, s, `UPDATE workspaces SET leads = '' WHERE leads = 'one_shots'`)
			}
			corrupt(t, s, `UPDATE workspaces SET leads = ? WHERE id = ?`, kind, *f.id("lead"))

			// Act
			got, err := s.ReadArrangement(context.Background())

			// Assert
			if err != nil {
				t.Fatalf("ReadArrangement: %v", err)
			}
			if slices.ContainsFunc(got.Workspaces, func(ws Workspace) bool { return ws.ID == *f.id("lead") }) {
				t.Fatalf("the arrangement's workspaces hold the %s lead", kind)
			}
			if !slices.ContainsFunc(got.Workspaces, func(ws Workspace) bool { return ws.ID == *f.id("member") }) {
				t.Fatal("the arrangement's workspaces lost the lead's member")
			}
		})
	}
}

func TestAWorkspaceReadsWhetherItOwesItsWorktree(t *testing.T) {
	tests := []struct {
		name    string
		owedAt  any
		want    bool
		wantArg int64
	}{
		{name: "a workspace with its worktree owes nothing"},
		{name: "a lead written before its worktree owes it", owedAt: int64(5), want: true, wantArg: 5},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			corrupt(t, s, `UPDATE workspaces SET worktree_owed_at = ? WHERE id = ?`, tt.owedAt, ws.ID)

			// Act
			got, err := s.Workspace(context.Background(), ws.ID)

			// Assert
			if err != nil || got.WorktreeOwed() != tt.want {
				t.Fatalf("WorktreeOwed() = %v, %v; want %v", got.WorktreeOwed(), err, tt.want)
			}
			if tt.want && got.WorktreeOwedAt.UnixNano() != tt.wantArg {
				t.Fatalf("WorktreeOwedAt = %v, want %d ns", got.WorktreeOwedAt, tt.wantArg)
			}
		})
	}
}

func TestTheArrangementCarriesEverySubsectionAWorkspaceNames(t *testing.T) {
	tests := []struct {
		name      string
		keepOpen  bool
		wantInOne bool
	}{
		{name: "a closed one-shot of an emptied one-shots space reads in no subsection"},
		{name: "a closed one-shot beside an open one reads the standing space", keepOpen: true, wantInOne: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repoDir := oneShotsRepo(t, s, "repo")
			closed := registerUserOneShot(t, s, repoDir, "closed")
			open := registerUserOneShot(t, s, repoDir, "open")
			space := *closed.Subsection
			if !tt.keepOpen {
				closeWorkspace(t, s, open.ID)
			}
			closeWorkspace(t, s, closed.ID)

			// Act
			got, err := s.ReadArrangement(context.Background())

			// Assert
			if err != nil {
				t.Fatalf("ReadArrangement: %v", err)
			}
			for _, ws := range got.Workspaces {
				if ws.Subsection != nil && !slices.ContainsFunc(got.Subsections, func(sub Subsection) bool { return sub.ID == *ws.Subsection }) {
					t.Fatalf("workspace %s names subsection %s, which the arrangement does not carry", ws.ID, *ws.Subsection)
				}
			}
			at := slices.IndexFunc(got.Workspaces, func(ws Workspace) bool { return ws.ID == closed.ID })
			if at < 0 {
				t.Fatal("the arrangement lost the closed one-shot")
			}
			inOne := got.Workspaces[at].Subsection != nil && *got.Workspaces[at].Subsection == space
			if inOne != tt.wantInOne || (!tt.wantInOne && got.Workspaces[at].Subsection != nil) {
				t.Fatalf("the closed one-shot reads subsection %v, want in the one-shots space %v", got.Workspaces[at].Subsection, tt.wantInOne)
			}
		})
	}
}
