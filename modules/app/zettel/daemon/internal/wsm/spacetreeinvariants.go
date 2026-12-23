package wsm

import (
	"context"
	"database/sql"
	"fmt"
	"strings"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// THE DATABASE HOLDS THE SPACE TREE'S SHAPE (stage 1 of the spaces plan,
// docs/PLAN-sidebar-spaces-and-leads.md, its section 2b.3), so no write can
// leave a workspace outside it:
//
//   - every workspace but a repository's lead and a chat sits in a space: it
//     has a parent (workspaces_sit_in_a_space);
//   - a repository's lead has none (workspaces_repository_lead_is_the_root);
//   - a subsection's lead and the one-shots lead are their repository lead's
//     children (workspaces_space_lead_under_its_repository);
//   - a space's member is of the space's own repository
//     (workspaces_member_of_its_own_repository).
//
// A DELETED PARENT NEVER LEAVES A CHILD WITHOUT ONE: the parent edge's
// ON DELETE SET NULL would, so every delete of a workspace files its children
// into their spaces first (fileChildrenOf), and a repository's workspaces go
// children first (deleteWorkspacesOf). The triggers refuse the SET NULL
// outright, so a delete that skipped the filing fails rather than orphans.

// spaceTreeStragglersStep is layout 242's rewrite: the rows the previous
// layout's build wrote in the old shape during the handover that brought in
// the space tree, filed into it. A root it filed into a subsection
// (workspaces.subsection_id) becomes that subsection's lead's quiet member, or
// its repository lead's when the subsection has since ended; a root it left
// top-level becomes its repository lead's. A root whose repository has no
// lead to file it under (its repository's row gone, or never registered with
// its main checkout) is a broken store the boot reports, as it reports a
// workspace naming no repository (repoinvariant.go): recorded at ERROR as an
// invariant violation, the root left where it stands.
//
// IT IS ADDITIVE: the incumbent reads the tree in both shapes, and writes
// only the tree.
//
// IT READS ONLY LAYOUT 241'S SCHEMA, through SQL frozen here.
func fileSpaceTreeStragglers(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	res, err := tx.ExecContext(ctx, `UPDATE workspaces SET parent_follows = 0,
		parent_id = COALESCE(
		  (SELECT lead.id FROM workspaces AS lead WHERE lead.id = workspaces.subsection_id AND lead.leads IN ('subsection', 'one_shots') AND NOT lead.closed),
		  (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'repository')),
		subsection_id = NULL
		WHERE subsection_id IS NOT NULL`)
	if err != nil {
		return fmt.Errorf("wsm: file the roots stored in a subsection: %w", err)
	}
	sectioned, err := res.RowsAffected()
	if err != nil {
		return err
	}
	res, err = tx.ExecContext(ctx, `UPDATE workspaces SET parent_follows = 0,
		parent_id = (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'repository')
		WHERE parent_id IS NULL AND kind <> 'thread' AND leads <> 'repository'`)
	if err != nil {
		return fmt.Errorf("wsm: file the top-level roots: %w", err)
	}
	topLevel, err := res.RowsAffected()
	if err != nil {
		return err
	}
	orphans, err := sqlrows.ListRows(ctx, tx, `SELECT id FROM workspaces WHERE parent_id IS NULL AND kind <> 'thread' AND leads <> 'repository'`,
		func(row interface{ Scan(...any) error }) (string, error) {
			var id string
			return id, row.Scan(&id)
		})
	if err != nil {
		return fmt.Errorf("wsm: read the roots left with no space: %w", err)
	}
	if len(orphans) > 0 {
		log.Error("daemon.wsm.open", "workspaces sit in repositories with no lead to file them under", dlog.Context{
			"workspaces": len(orphans), "rows": strings.Join(orphans, ","),
			"invariant_violation": "every workspace but a repository's lead and a chat sits in a space",
			"remediation":         "forget the workspaces, or register their repository's main checkout and restart the daemon",
		})
	}
	log.Info("daemon.wsm.open", "filed the roots the previous build wrote in the old shape into the space tree", dlog.Context{
		"from_subsections": sectioned, "from_top_level": topLevel,
	})
	return nil
}

// spaceTreeInvariantsDDL is the layout-243 addition: the triggers that hold
// the space tree's shape. IT IS ADDITIVE: the incumbent writes only the tree.
const spaceTreeInvariantsDDL = `
CREATE TRIGGER workspaces_sit_in_a_space_insert BEFORE INSERT ON workspaces
WHEN NEW.parent_id IS NULL AND NEW.leads <> 'repository' AND NEW.kind <> 'thread'
BEGIN
  SELECT RAISE(ABORT, 'wsm: every workspace but a repository''s lead and a chat sits in a space');
END;
CREATE TRIGGER workspaces_sit_in_a_space_update BEFORE UPDATE OF parent_id, leads, kind ON workspaces
WHEN NEW.parent_id IS NULL AND NEW.leads <> 'repository' AND NEW.kind <> 'thread'
BEGIN
  SELECT RAISE(ABORT, 'wsm: every workspace but a repository''s lead and a chat sits in a space');
END;
CREATE TRIGGER workspaces_repository_lead_is_the_root_insert BEFORE INSERT ON workspaces
WHEN NEW.leads = 'repository' AND NEW.parent_id IS NOT NULL
BEGIN
  SELECT RAISE(ABORT, 'wsm: a repository''s lead has no parent');
END;
CREATE TRIGGER workspaces_repository_lead_is_the_root_update BEFORE UPDATE OF parent_id, leads ON workspaces
WHEN NEW.leads = 'repository' AND NEW.parent_id IS NOT NULL
BEGIN
  SELECT RAISE(ABORT, 'wsm: a repository''s lead has no parent');
END;
CREATE TRIGGER workspaces_space_lead_under_its_repository_insert BEFORE INSERT ON workspaces
WHEN NEW.leads IN ('subsection', 'one_shots')
 AND NEW.parent_id IS NOT (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = NEW.repo_id AND lead.leads = 'repository')
BEGIN
  SELECT RAISE(ABORT, 'wsm: a subsection''s lead is its repository lead''s child');
END;
CREATE TRIGGER workspaces_space_lead_under_its_repository_update BEFORE UPDATE OF parent_id, leads, repo_id ON workspaces
WHEN NEW.leads IN ('subsection', 'one_shots')
 AND NEW.parent_id IS NOT (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = NEW.repo_id AND lead.leads = 'repository')
BEGIN
  SELECT RAISE(ABORT, 'wsm: a subsection''s lead is its repository lead''s child');
END;
CREATE TRIGGER workspaces_member_of_its_own_repository_insert BEFORE INSERT ON workspaces
WHEN NOT NEW.parent_follows
 AND EXISTS (SELECT 1 FROM workspaces AS space WHERE space.id = NEW.parent_id AND space.leads <> '' AND space.repo_id <> NEW.repo_id)
BEGIN
  SELECT RAISE(ABORT, 'wsm: a workspace sits only in a space of its own repository');
END;
CREATE TRIGGER workspaces_member_of_its_own_repository_update BEFORE UPDATE OF parent_id, parent_follows, repo_id ON workspaces
WHEN NOT NEW.parent_follows
 AND EXISTS (SELECT 1 FROM workspaces AS space WHERE space.id = NEW.parent_id AND space.leads <> '' AND space.repo_id <> NEW.repo_id)
BEGIN
  SELECT RAISE(ABORT, 'wsm: a workspace sits only in a space of its own repository');
END;
`

// retiredSubsectionStorageDDL is the layout-244 contract: the shapes the
// space tree replaced, which no build from layout 242 on reads: the
// subsections table and the triggers that held a workspace's stored
// subsection, workspaces.subsection_id, and the repository's own fold.
const retiredSubsectionStorageDDL = `
DROP TRIGGER workspaces_subsection_same_repo_insert;
DROP TRIGGER workspaces_subsection_same_repo_update;
DROP TRIGGER workspaces_child_stores_no_subsection_insert;
DROP TRIGGER workspaces_child_stores_no_subsection_update;
ALTER TABLE workspaces DROP COLUMN subsection_id;
DROP TABLE subsections;
ALTER TABLE repositories DROP COLUMN folded;
`

// fileChildrenOf files every child of workspace ID into the space it sits
// in, as a retarget to the top does (writeParent), so ID can go without
// leaving one of them with no parent.
func fileChildrenOf(ctx context.Context, tx *sql.Tx, id WorkspaceID) error {
	children, err := idsByPlace[WorkspaceID](ctx, tx, `SELECT id FROM workspaces WHERE parent_id = ? ORDER BY place`, id)
	if err != nil {
		return err
	}
	for _, child := range children {
		if err := writeParent(ctx, tx, child, TopLevel); err != nil {
			return fmt.Errorf("wsm: file %s's child %s into its space: %w", id, child, err)
		}
	}
	return nil
}

// deleteWorkspacesOf deletes every workspace of repository REPO inside TX,
// children before their parents, after filing each child of another
// repository into its own repository's space, so no parent goes before a
// child of it. A parent chain that cycles leaves rows no pass deletes, which
// is a broken store, refused.
func deleteWorkspacesOf(ctx context.Context, tx *sql.Tx, repo RepoID) error {
	foreign, err := idsByPlace[WorkspaceID](ctx, tx, `SELECT child.id FROM workspaces AS child
		JOIN workspaces AS parent ON parent.id = child.parent_id
		WHERE parent.repo_id = ? AND child.repo_id <> ? ORDER BY child.place`, repo, repo)
	if err != nil {
		return err
	}
	for _, child := range foreign {
		if err := writeParent(ctx, tx, child, TopLevel); err != nil {
			return fmt.Errorf("wsm: file %s, a child of another repository's workspace, into its own space: %w", child, err)
		}
	}
	for {
		res, err := tx.ExecContext(ctx, `DELETE FROM workspaces WHERE repo_id = ?
			AND NOT EXISTS (SELECT 1 FROM workspaces AS child WHERE child.parent_id = workspaces.id)`, repo)
		if err != nil {
			return err
		}
		deleted, err := res.RowsAffected()
		if err != nil {
			return err
		}
		var left int
		if err := tx.QueryRowContext(ctx, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, repo).Scan(&left); err != nil {
			return err
		}
		if left == 0 {
			return nil
		}
		if deleted == 0 {
			return fmt.Errorf("wsm: the recorded parents of %d workspaces of repository %s cycle, so none can go before another", left, repo)
		}
	}
}
