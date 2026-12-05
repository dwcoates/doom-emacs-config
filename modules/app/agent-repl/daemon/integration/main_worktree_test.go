//go:build integration

package integration

import (
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/integration/harness"

	"connectrpc.com/connect"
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

// TestForgetRefusesTheMainWorktreeWhileALinkedWorktreeIsRegistered pins the
// other half: the main worktree's workspace stands while the repository has
// another workspace, and the refusal is the contract's main_worktree arm.
func TestForgetRefusesTheMainWorktreeWhileALinkedWorktreeIsRegistered(t *testing.T) {
	t.Parallel()
	// Arrange
	d := canonicalView(t)
	repo := harness.NewRepo(t)
	linked := repo.AddWorktree("feature")
	harness.Register(t, d, linked)
	main := repositoryLeadOf(t, d, repo.Dir)

	// Act
	resp, err := d.Client().ForgetWorkspace(d.Ctx(), connect.NewRequest(&agentreplv1.ForgetWorkspaceRequest{
		Workspace: main,
	}))

	// Assert
	if err != nil {
		t.Fatalf("ForgetWorkspace = transport error %v, want an in-band answer", err)
	}
	if got := resp.Msg.GetError().GetMainWorktree(); got == nil || got.GetOtherWorkspaces() != 1 {
		t.Fatalf("ForgetWorkspace = %v, want main_worktree naming the one linked workspace", resp.Msg)
	}
}
