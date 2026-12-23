//go:build integration

package integration

import (
	"testing"

	"zettel/daemon/integration/harness"
)

// TestRegisteringALinkedWorktreeRegistersItsMainWorktreeAsTheRepositorysLead drives the
// main-worktree guarantee through the daemon: announcing a LINKED worktree of
// a repository nothing has registered leaves the repository's main worktree a
// registered workspace too, drawn as the repository's lead.
func TestRegisteringALinkedWorktreeRegistersItsMainWorktreeAsTheRepositorysLead(t *testing.T) {
	t.Parallel()
	// Arrange
	d := canonicalView(t)
	repo := harness.NewRepo(t)
	linked := repo.AddWorktree("feature")

	// Act
	harness.Register(t, d, linked)

	// Assert
	if got := repositoryLeadOf(t, d, repo.Dir).GetDir(); got != repo.Dir {
		t.Fatalf("the repository's lead = %q, want its main worktree %q", got, repo.Dir)
	}
}
