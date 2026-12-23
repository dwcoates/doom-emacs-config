package wsmtest

import (
	"slices"
	"testing"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

func leadIDs(leads []wsm.Workspace) []string {
	var out []string
	for _, ws := range leads {
		out = append(out, string(ws.ID)+":"+string(ws.Leads))
	}
	return out
}

func TestSpaceLeads(t *testing.T) {
	repo := wsm.Repository{ID: "r1", Dir: "/src/one", Name: "one", DefaultBranch: "main"}
	tests := []struct {
		name         string
		workspaces   []wsm.Workspace
		repositories []wsm.Repository
		subsections  []wsm.Subsection
		want         []string
	}{
		{name: "a repository with no lead gains one, and its merge queue lead", repositories: []wsm.Repository{repo}, want: []string{"lead-r1:repository", "merge-queue-lead-r1:merge_queue"}},
		{
			name:         "a repository whose lead is listed gains only its merge queue lead",
			workspaces:   []wsm.Workspace{{ID: "main", Repo: "r1", Leads: wsm.SpaceRepository}},
			repositories: []wsm.Repository{repo},
			want:         []string{"merge-queue-lead-r1:merge_queue"},
		},
		{
			name:         "a repository whose leads are both listed gains none",
			workspaces:   []wsm.Workspace{{ID: "main", Repo: "r1", Leads: wsm.SpaceRepository}, {ID: "mq", Repo: "r1", Leads: wsm.SpaceMergeQueue}},
			repositories: []wsm.Repository{repo},
		},
		{name: "a repository listed twice gains one lead of each kind", repositories: []wsm.Repository{repo, repo}, want: []string{"lead-r1:repository", "merge-queue-lead-r1:merge_queue"}},
		{
			name:         "a subsection gains its lead under its own id",
			workspaces:   []wsm.Workspace{{ID: "main", Repo: "r1", Leads: wsm.SpaceRepository}},
			repositories: []wsm.Repository{repo},
			subsections:  []wsm.Subsection{{ID: "s1", Repo: "r1", Name: "later"}},
			want:         []string{"merge-queue-lead-r1:merge_queue", "s1:subsection"},
		},
		{
			name:         "the one-shots subsection's lead leads the one-shots",
			workspaces:   []wsm.Workspace{{ID: "main", Repo: "r1", Leads: wsm.SpaceRepository}},
			repositories: []wsm.Repository{repo},
			subsections:  []wsm.Subsection{{ID: "s1", Repo: "r1", Name: "One-shots", OneShots: true}},
			want:         []string{"merge-queue-lead-r1:merge_queue", "s1:one_shots"},
		},
		{
			name:         "a subsection whose lead is listed gains none",
			workspaces:   []wsm.Workspace{{ID: "main", Repo: "r1", Leads: wsm.SpaceRepository}, {ID: "s1", Repo: "r1", Leads: wsm.SpaceSubsection}},
			repositories: []wsm.Repository{repo},
			subsections:  []wsm.Subsection{{ID: "s1", Repo: "r1", Name: "later"}},
			want:         []string{"merge-queue-lead-r1:merge_queue"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := leadIDs(SpaceLeads(tt.workspaces, tt.repositories, tt.subsections))

			// Assert
			if !slices.Equal(got, tt.want) {
				t.Fatalf("SpaceLeads = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestARepositorysLeadIsFoldedAndNamedAsItsRepository(t *testing.T) {
	// Arrange
	repo := wsm.Repository{ID: "r1", Dir: "/src/one", Name: "one", DefaultBranch: "main", Folded: true}

	// Act
	leads := SpaceLeads(nil, []wsm.Repository{repo}, nil)

	// Assert
	lead := leads[0]
	if !lead.ChildrenFolded || lead.Name != wsm.MainWorkspaceName("one") || lead.Dir != "/src/one" || lead.ID != RepositoryLeadID("r1") {
		t.Fatalf("lead = %+v, want folded, named and placed as its repository's main workspace", lead)
	}
}

func TestASubsectionsLeadIsFoldedAndNamedAsItsSubsection(t *testing.T) {
	// Arrange
	sub := wsm.Subsection{ID: "s1", Repo: "r1", Name: "later", Folded: true}

	// Act
	leads := SpaceLeads([]wsm.Workspace{{ID: "main", Repo: "r1", Leads: wsm.SpaceRepository}}, nil, []wsm.Subsection{sub})

	// Assert
	if lead := leads[0]; !lead.ChildrenFolded || lead.Name != "later" || lead.ID != ids.WorkspaceID("s1") || lead.Repo != "r1" {
		t.Fatalf("lead = %+v, want the subsection's id, name, repository and fold", lead)
	}
}

func TestEveryLeadMadeWithItsSpaceOwesItsWorktree(t *testing.T) {
	// Arrange
	repo := wsm.Repository{ID: "r1", Dir: "/src/one", Name: "one", DefaultBranch: "main"}
	subs := []wsm.Subsection{{ID: "s1", Repo: "r1", Name: "later"}, {ID: "s2", Repo: "r1", Name: "One-shots", OneShots: true}}

	// Act
	leads := SpaceLeads(nil, []wsm.Repository{repo}, subs)

	// Assert
	for _, lead := range leads {
		if owes := lead.WorktreeOwed(); owes != lead.Leads.MadeWithItsSpace() {
			t.Errorf("lead %s (%s) owes its worktree %v, want %v", lead.ID, lead.Leads, owes, lead.Leads.MadeWithItsSpace())
		}
	}
}
