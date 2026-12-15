package wsm

import (
	"slices"
	"testing"
)

func TestFoldMembers(t *testing.T) {
	sub := SubsectionID("sub-1")
	other := SubsectionID("sub-2")
	filed := map[WorkspaceID]RepoID{"w": "repo-1", "x": "repo-2"}
	family := SectionRepos([]Workspace{{ID: "p", Repo: "repo-1"}, child("c", "repo-2", "p")})
	tests := []struct {
		name    string
		members FoldMembers
		ws      Workspace
		member  bool
		stands  bool
	}{
		{"a repository holds its workspace in no subsection", RepositoryMembers(filed, "repo-1"), Workspace{ID: "w", Repo: "repo-1"}, true, true},
		{"a repository holds its workspace in a subsection", RepositoryMembers(filed, "repo-1"), Workspace{ID: "w", Repo: "repo-1", Subsection: &sub}, true, true},
		{"a repository does not hold another repository's workspace", RepositoryMembers(filed, "repo-1"), Workspace{ID: "x", Repo: "repo-2"}, false, false},
		{"a repository holds a cross-repository child of its own workspace", RepositoryMembers(family, "repo-1"), child("c", "repo-2", "p"), true, true},
		{"a repository does not hold its own workspace filed under another's", RepositoryMembers(family, "repo-2"), child("c", "repo-2", "p"), false, false},
		{"a repository holds no workspace the filing does not carry", RepositoryMembers(filed, "repo-1"), Workspace{ID: "unfiled", Repo: "repo-1"}, false, false},
		{"a subsection holds the workspace sitting in it", SubsectionMembers(sub), Workspace{Repo: "repo-1", Subsection: &sub}, true, true},
		{"a subsection does not hold a workspace in another subsection", SubsectionMembers(sub), Workspace{Repo: "repo-1", Subsection: &other}, false, false},
		{"a subsection does not hold a workspace in no subsection", SubsectionMembers(sub), Workspace{Repo: "repo-1"}, false, false},
		{"a closed member is not stood down", RepositoryMembers(filed, "repo-1"), Workspace{ID: "w", Repo: "repo-1", Finished: true}, true, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			member, stands := tt.members(tt.ws), tt.members.StandsDown(tt.ws)
			// Assert
			if member != tt.member || stands != tt.stands {
				t.Fatalf("member, stands down = %v, %v; want %v, %v", member, stands, tt.member, tt.stands)
			}
		})
	}
}

func TestFoldMembersHoldsCurrent(t *testing.T) {
	filed := map[WorkspaceID]RepoID{"w": "repo-1", "x": "repo-2"}
	tests := []struct {
		name    string
		current *Workspace
		want    bool
	}{
		{"no current workspace is held by no section", nil, false},
		{"an open current member is held", &Workspace{ID: "w", Repo: "repo-1"}, true},
		{"a closed current member is not held", &Workspace{ID: "w", Repo: "repo-1", Finished: true}, false},
		{"a current workspace of another repository is not held", &Workspace{ID: "x", Repo: "repo-2"}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			if got := RepositoryMembers(filed, "repo-1").HoldsCurrent(tt.current); got != tt.want {
				t.Fatalf("HoldsCurrent = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestWorkspaceFoldSpare(t *testing.T) {
	tests := []struct {
		name   string
		ws     Workspace
		want   FoldSpare
		spared bool
	}{
		{"an ordinary open workspace is spared nothing", Workspace{}, "", false},
		{"a one-shot is spared", Workspace{OneShot: true}, FoldSpareOneShot, true},
		{"a workspace with a merge pending is spared", Workspace{MergePending: true}, FoldSpareMergePending, true},
		{"a one-shot with a merge pending is spared as a one-shot", Workspace{OneShot: true, MergePending: true}, FoldSpareOneShot, true},
		{"a backlogged one-shot is spared nothing", Workspace{OneShot: true, Backlogged: true}, "", false},
		{"a closed one-shot is spared nothing", Workspace{OneShot: true, Finished: true}, "", false},
		{"a backlogged workspace with a merge pending is spared nothing", Workspace{MergePending: true, Backlogged: true}, "", false},
		{"a closed workspace with a merge pending is spared nothing", Workspace{MergePending: true, Finished: true}, "", false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, spared := tt.ws.FoldSpare()
			// Assert
			if got != tt.want || spared != tt.spared {
				t.Fatalf("FoldSpare = %q, %v; want %q, %v", got, spared, tt.want, tt.spared)
			}
		})
	}
}

func TestSpaceFoldOf(t *testing.T) {
	sub := SubsectionID("s1")
	all := []Workspace{
		{ID: "main", Repo: "r1", Leads: SpaceRepository},
		{ID: "loose", Repo: "r1"},
		{ID: "filed", Repo: "r1", Subsection: &sub},
		child("kid", "r1", "loose"),
	}
	tests := []struct {
		name        string
		lead        Workspace
		wantMembers []WorkspaceID
		wantOpened  OpenedFold
	}{
		{
			name: "a repository's space folds its workspaces, never its lead", lead: all[0],
			wantMembers: []WorkspaceID{"loose", "filed", "kid"},
			wantOpened:  OpenedFold{Kind: AttentionOpenedRepository, Target: "r1"},
		},
		{
			name: "a subsection's space folds its members", lead: Workspace{ID: "s1", Repo: "r1", Leads: SpaceSubsection},
			wantMembers: []WorkspaceID{"filed"},
			wantOpened:  OpenedFold{Kind: AttentionOpenedSubsection, Target: "s1"},
		},
		{
			name: "the one-shots' space folds its members", lead: Workspace{ID: "s1", Repo: "r1", Leads: SpaceOneShots},
			wantMembers: []WorkspaceID{"filed"},
			wantOpened:  OpenedFold{Kind: AttentionOpenedSubsection, Target: "s1"},
		},
		{
			name: "a parent's space folds its descendants", lead: all[1],
			wantMembers: []WorkspaceID{"kid"},
			wantOpened:  OpenedFold{Kind: AttentionOpenedChildren, Target: "loose"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			fold := SpaceFoldOf(tt.lead, all)

			// Assert
			var got []WorkspaceID
			for _, ws := range all {
				if fold.Members(ws) {
					got = append(got, ws.ID)
				}
			}
			if !slices.Equal(got, tt.wantMembers) {
				t.Fatalf("members = %v, want %v", got, tt.wantMembers)
			}
			if fold.Opened != tt.wantOpened {
				t.Fatalf("opened = %+v, want %+v", fold.Opened, tt.wantOpened)
			}
		})
	}
}
