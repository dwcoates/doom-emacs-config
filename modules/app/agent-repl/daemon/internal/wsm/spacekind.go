package wsm

import (
	"context"
	"fmt"
)

// SpaceKind is the kind of space a workspace LEADS (owner rulings,
// 2026-12-04; docs/PLAN-sidebar-spaces-and-leads.md). A space is what the
// sidebar draws as a thing that holds workspaces: a repository, a subsection,
// the merge queue, the one-shots. Its lead is the one workspace that belongs
// to it, a normal workspace the daemon makes, and the zero value is a
// workspace that leads no space.
type SpaceKind string

// The kinds of space a workspace may lead.
const (
	// LeadsNothing is an ordinary workspace, which leads no space.
	LeadsNothing SpaceKind = ""
	// SpaceRepository is the repository's own space. Its lead is the
	// workspace on the repository's main checkout.
	SpaceRepository SpaceKind = "repository"
	// SpaceSubsection is a subsection's space.
	SpaceSubsection SpaceKind = "subsection"
	// SpaceMergeQueue is the repository's merge queue. Its lead is the
	// workspace that checks each landing and holds the queue until it
	// decides.
	SpaceMergeQueue SpaceKind = "merge_queue"
	// SpaceOneShots is the repository's one-shots space.
	SpaceOneShots SpaceKind = "one_shots"
)

// leadsOf derives the kind of space the workspace at DIR leads, of the
// repository at REPODIR, given whether it is recorded as its queue's deploy
// mediator. It is the ONE place a workspace's standing is read off the main
// checkout rule (IsMainWorktree): every reader of a registered workspace asks
// its Leads, never the rule.
//
// A WORKSPACE LEADS AT MOST ONE SPACE. One on the main checkout that is also
// recorded as a deploy mediator is corrupt state, answered as an error and
// never as either kind.
func leadsOf(dir, repoDir string, deployMediator bool) (SpaceKind, error) {
	main := IsMainWorktree(dir, repoDir)
	switch {
	case main && deployMediator:
		return LeadsNothing, fmt.Errorf("the workspace at %s leads its repository and is recorded as its queue's deploy mediator; a workspace leads at most one space", dir)
	case main:
		return SpaceRepository, nil
	case deployMediator:
		return SpaceMergeQueue, nil
	}
	return LeadsNothing, nil
}

// leadsRepositoryDirColumn, leadsDeployMediatorColumn and
// productionMediatorColumn are the three derived columns a workspace read
// selects to resolve Workspace.Leads and Workspace.ProductionMediator: the
// directory of the workspace's repository, whether the workspace is recorded
// as its queue's deploy mediator, and whether it is recorded as its
// production mediator. Every read selects FROM workspaces unaliased.
const (
	leadsRepositoryDirColumn  = `(SELECT repositories.dir FROM repositories WHERE repositories.id = workspaces.repo_id)`
	leadsDeployMediatorColumn = `EXISTS (SELECT 1 FROM deploy_mediators WHERE deploy_mediators.workspace_id = workspaces.id)`
	productionMediatorColumn  = `EXISTS (SELECT 1 FROM production_mediators WHERE production_mediators.workspace_id = workspaces.id)`
)

// workspaceLeads reads the kind of space workspace ID leads, for the writes
// that decide on it inside their own transaction. A workspace the registry
// does not hold answers sql.ErrNoRows.
func workspaceLeads(ctx context.Context, q rowQuerier, id WorkspaceID) (SpaceKind, error) {
	var (
		dir, repoDir string
		deploy       bool
	)
	err := q.QueryRowContext(ctx,
		`SELECT dir, `+leadsRepositoryDirColumn+`, `+leadsDeployMediatorColumn+` FROM workspaces WHERE id = ?`, id).Scan(&dir, &repoDir, &deploy)
	if err != nil {
		return LeadsNothing, err
	}
	leads, err := leadsOf(dir, repoDir, deploy)
	if err != nil {
		return LeadsNothing, &DecodeError{Table: "workspaces", Row: string(id), Field: "leads", Err: err}
	}
	return leads, nil
}
