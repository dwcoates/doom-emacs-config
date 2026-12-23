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

// MadeWithItsSpace reports whether a lead of this kind is made with its
// space (insertLead): a workspace the daemon writes at its planned worktree,
// on a branch of its own cut at the repository's default branch
// (plannedLeadWorktree). The repository's lead is its main checkout, and an
// ordinary workspace leads nothing.
func (k SpaceKind) MadeWithItsSpace() bool {
	return k == SpaceSubsection || k == SpaceOneShots || k == SpaceMergeQueue
}

// OwnName answers the name the workspace is addressed by as itself, false for
// the lead of a space made with its lead: such a lead's name is its SPACE's,
// by which it is addressed only as that space, within its repository
// (SpaceLeadHeadsNamed, the rule WorkspaceHeadsNamed keeps). Every match of a
// name against the listing goes through it, so two repositories' same-named
// spaces never collide and a space never holds a workspace's name.
func (w Workspace) OwnName() (string, bool) {
	if w.Leads.MadeWithItsSpace() {
		return "", false
	}
	return w.Name, true
}

// spaceKindsDDL is the layout-240 addition: the kind of space each workspace
// leads, STORED (workspaces.leads), and the moment a lead's worktree began to
// be owed (workspaces.worktree_owed_at, worktreeowed.go).
//
//   - The repository's lead is the workspace on its main checkout: the step
//     marks each, and registration marks every later one (registeredLeads,
//     the ONE place the main checkout rule decides a standing).
//   - The merge queue's lead was the recorded merge queue lead, read off
//     deploy_mediators until layout 245 stored it here (leads.go).
//   - A repository has at most one lead of the repository, of its merge
//     queue and of its one-shots, which the index holds.
//
// IT IS ADDITIVE: two defaulted columns and an index the previous build never
// names. A workspace the previous build registers during a handover leads
// nothing until this build's registration marks the next one; the previous
// build registers no repository's main checkout once its repository is
// known, so none goes unmarked.
const spaceKindsDDL = `
ALTER TABLE workspaces ADD COLUMN leads TEXT NOT NULL DEFAULT '' CHECK (leads IN ('', 'repository', 'subsection', 'merge_queue', 'one_shots'));
ALTER TABLE workspaces ADD COLUMN worktree_owed_at INTEGER;
UPDATE workspaces SET leads = 'repository'
 WHERE kind = 'repository' AND dir = (SELECT repositories.dir FROM repositories WHERE repositories.id = workspaces.repo_id);
CREATE UNIQUE INDEX workspaces_one_lead_per_space ON workspaces(repo_id, leads) WHERE leads IN ('repository', 'merge_queue', 'one_shots');
`

// registeredLeads is the kind of space a workspace registered at DIR, of the
// repository at REPODIR, leads from its registration on. It is the ONE place
// a workspace's standing is read off the main checkout rule (IsMainWorktree,
// ruling B34): every reader of a registered workspace asks its stored Leads,
// never the rule.
func registeredLeads(dir, repoDir string) SpaceKind {
	if IsMainWorktree(dir, repoDir) {
		return SpaceRepository
	}
	return LeadsNothing
}

// parseSpaceKind reads a stored kind, refusing one no build writes.
func parseSpaceKind(stored string) (SpaceKind, error) {
	switch k := SpaceKind(stored); k {
	case LeadsNothing, SpaceRepository, SpaceSubsection, SpaceMergeQueue, SpaceOneShots:
		return k, nil
	}
	return LeadsNothing, fmt.Errorf("no space kind is %q", stored)
}

// workspaceLeads reads the kind of space workspace ID leads, for the writes
// that decide on it inside their own transaction. A workspace the registry
// does not hold answers ErrNotFound.
func workspaceLeads(ctx context.Context, q rowQuerier, id WorkspaceID) (SpaceKind, error) {
	var stored string
	if err := scanWorkspaceRow(ctx, q, id, `leads`, &stored); err != nil {
		return LeadsNothing, err
	}
	leads, err := parseSpaceKind(stored)
	if err != nil {
		return LeadsNothing, &DecodeError{Table: "workspaces", Row: string(id), Field: "leads", Err: err}
	}
	return leads, nil
}
