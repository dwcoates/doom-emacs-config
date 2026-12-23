package wsm

import (
	"context"
	"database/sql"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// childrenFoldedDDL is the layout-108 addition: whether a workspace's
// children are folded (frontend.v1.RosterOpenRow.children_fold).
//
// IT IS ADDITIVE: the previous build names no such column, so a workspace it
// registers takes 0, expanded, which is what every row drew as before.
const childrenFoldedDDL = `
ALTER TABLE workspaces ADD COLUMN children_folded INTEGER NOT NULL DEFAULT 0;
`

// SetChildrenFolded records whether workspace ID's children are folded. A
// folded workspace's open descendants are hidden in the sidebar and their
// tabs are folded off the tab bar, as a folded subsection's are
// (resolve/sidebar's openTree). An unknown workspace is refused (ErrNotFound),
// never a write that touched nothing.
func (s *store) SetChildrenFolded(ctx context.Context, id WorkspaceID, folded bool) error {
	return s.write(ctx, "daemon.wsm.set_children_folded", dlog.Context{"workspace": string(id), "folded": folded},
		func(ctx context.Context, tx *sql.Tx) error {
			res, err := tx.ExecContext(ctx, `UPDATE workspaces SET children_folded = ? WHERE id = ?`, folded, id)
			if err != nil {
				return err
			}
			return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
		})
}

// OpenedFold is one fold an expand opened: the stamp kind and target the
// user's open of it is recorded under (AttentionKind).
type OpenedFold struct {
	Kind   AttentionKind
	Target string
}

// ExpandChildrenWithAncestry records workspace ID's children as expanded and
// expands every fold above it in the same write, so the row the user
// expanded is drawn: the children fold of each ancestor, the subsection fold
// its family's root sits in, and the repository section fold of that root. A
// row a fold covers is drawn only while it is selected, working or unviewed
// (Visibilities), so expanding only its own children shows nothing. It
// answers the folds above ID that were folded and are now open, nearest
// ancestor first, then the subsection, then the repository: ID's own fold is
// the caller's. An unknown workspace is refused (ErrNotFound) and writes
// nothing; a parent chain that cycles is a broken store and fails the write.
func (s *store) ExpandChildrenWithAncestry(ctx context.Context, id WorkspaceID) ([]OpenedFold, error) {
	var opened []OpenedFold
	var walked []ancestorStep
	err := s.write(ctx, "daemon.wsm.expand_children_with_ancestry", dlog.Context{"workspace": string(id)},
		func(ctx context.Context, tx *sql.Tx) error {
			opened, walked = nil, nil
			res, err := tx.ExecContext(ctx, `UPDATE workspaces SET children_folded = 0 WHERE id = ?`, id)
			if err != nil {
				return err
			}
			if err := requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id)); err != nil {
				return err
			}
			// EVERY FOLD ABOVE IS A LEAD'S OR A PARENT'S CHILDREN FOLD
			// (spaces.go): the stored parents lead up through the subsection's
			// lead to the repository's, each opened as the fold it is drawn as.
			var parent sql.NullString
			if err := scanWorkspaceRow(ctx, tx, id, "parent_id", &parent); err != nil {
				return err
			}
			seen := map[string]bool{string(id): true}
			for parent.Valid {
				if seen[parent.String] {
					return fmt.Errorf("wsm: the recorded parents above workspace %s cycle at %s", id, parent.String)
				}
				seen[parent.String] = true
				ancestor := parent.String
				var (
					folded bool
					leads  string
					repo   RepoID
				)
				if err := scanWorkspaceRow(ctx, tx, WorkspaceID(ancestor), "parent_id, children_folded, leads, repo_id", &parent, &folded, &leads, &repo); err != nil {
					return err
				}
				walked = append(walked, ancestorStep{id: WorkspaceID(ancestor), leads: leads, wasFolded: folded})
				if !folded {
					continue
				}
				if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET children_folded = 0 WHERE id = ?`, ancestor); err != nil {
					return err
				}
				opened = append(opened, openedFoldOf(WorkspaceID(ancestor), SpaceKind(leads), repo))
			}
			return nil
		})
	if err != nil {
		return nil, err
	}
	s.logAncestryWalk(id, walked)
	return opened, nil
}

// ancestorStep is one ancestor ExpandChildrenWithAncestry walked: its id,
// what it leads, and whether its fold was closed before the write.
type ancestorStep struct {
	id        WorkspaceID
	leads     string
	wasFolded bool
}

// logAncestryWalk records, once the write committed, the parent chain walked
// above workspace ID: one record per ancestor, naming its id and leads kind,
// and whether its fold was opened by this write or already open, so a fold
// that changed is tied to the expand that changed it.
func (s *store) logAncestryWalk(id WorkspaceID, walked []ancestorStep) {
	const op = "daemon.wsm.expand_children_with_ancestry"
	chain := make([]string, len(walked))
	for i, step := range walked {
		chain[i] = string(step.id)
	}
	for _, step := range walked {
		fields := dlog.Context{"workspace": string(id), "ancestor": string(step.id), "leads": step.leads, "parent_chain": chain}
		if step.wasFolded {
			s.log.Info(op, "opened the fold of an ancestor of the expanded workspace", fields)
		} else {
			s.log.Info(op, "the fold of an ancestor of the expanded workspace was already open", fields)
		}
	}
}

// openedFoldOf is the fold a lead's or a parent's children fold is drawn as,
// opened: a repository's section, a subsection, or a parent's children.
func openedFoldOf(id WorkspaceID, leads SpaceKind, repo RepoID) OpenedFold {
	switch leads {
	case SpaceRepository:
		return OpenedFold{Kind: AttentionOpenedRepository, Target: string(repo)}
	case SpaceSubsection, SpaceOneShots:
		return OpenedFold{Kind: AttentionOpenedSubsection, Target: string(id)}
	}
	return OpenedFold{Kind: AttentionOpenedChildren, Target: string(id)}
}
