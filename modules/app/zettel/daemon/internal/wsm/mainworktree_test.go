package wsm

import (
	"testing"
)

func TestIsMainWorktree(t *testing.T) {
	tests := []struct {
		name         string
		workspaceDir string
		repoDir      string
		want         bool
	}{
		{name: "the repository's own directory is its main worktree", workspaceDir: "/src/repo", repoDir: "/src/repo", want: true},
		{name: "a sibling linked worktree is not", workspaceDir: "/src/repo-feature", repoDir: "/src/repo", want: false},
		{name: "a directory inside the main worktree is not", workspaceDir: "/src/repo/sub", repoDir: "/src/repo", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := IsMainWorktree(tt.workspaceDir, tt.repoDir)

			// Assert
			if got != tt.want {
				t.Fatalf("IsMainWorktree(%q, %q) = %v, want %v", tt.workspaceDir, tt.repoDir, got, tt.want)
			}
		})
	}
}

func TestMainWorkspaceName(t *testing.T) {
	// Arrange
	repository := "doom"

	// Act
	got := MainWorkspaceName(repository)

	// Assert
	if got != "main (doom)" {
		t.Fatalf("MainWorkspaceName(%q) = %q, want %q", repository, got, "main (doom)")
	}
}

func TestLeadDisplayName(t *testing.T) {
	cases := []struct {
		name string
		ws   Workspace
		want string
	}{
		{"repository lead", Workspace{Name: "main (doom)", Leads: SpaceRepository}, "Production Mediator (doom)"},
		{"merge queue lead", Workspace{Name: MergeQueueLeadName, Leads: SpaceMergeQueue}, "Merge Queue (doom)"},
		{"subsection lead", Workspace{Name: "docs", Leads: SpaceSubsection}, "docs (doom)"},
		{"one-shots lead", Workspace{Name: "One-shots", Leads: SpaceOneShots}, "One-shots (doom)"},
		{"ordinary workspace", Workspace{Name: "fix-it"}, "fix-it"},
	}
	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			// Act
			got := LeadDisplayName(c.ws, "doom")

			// Assert
			if got != c.want {
				t.Fatalf("LeadDisplayName = %q, want %q", got, c.want)
			}
		})
	}
}
