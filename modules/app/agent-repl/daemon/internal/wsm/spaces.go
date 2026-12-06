package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"path/filepath"
	"strings"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
	"agent-repld/internal/worktreedir"
)

// EVERY SPACE IS ITS LEAD'S ROW (stage 1 of the spaces plan,
// docs/PLAN-sidebar-spaces-and-leads.md, ruling B32). A subsection is the
// workspace that leads it (SpaceSubsection, SpaceOneShots), its id the lead's,
// its name the lead's name, its fold the lead's children fold, and its
// members the lead's quiet children. The repository's own space is the
// workspace on its main checkout, and every workspace filed in no subsection
// is that lead's quiet child.
//
// A LEAD IS A NORMAL WORKSPACE (B3), written in the same transaction as its
// space at its planned directory under `<repository>-worktrees`, owing that
// worktree (worktreeowed.go) until the daemon makes it through the ordinary
// create machinery.
//
// A SPACE ENDS BY CLOSING ITS LEAD like any workspace (closeLead): it stays
// findable as a closed workspace, and the worktree it made stands, as every
// closed workspace's does.

// ErrNoRepositoryLead is a repository whose own space has no lead: the
// workspace on its main checkout, registered with the repository itself, is
// missing. It is a broken store, never an ordinary answer.
var ErrNoRepositoryLead = errors.New("wsm: the repository has no lead of its own space")

// BuiltIn reports whether a space of this kind is a repository's BUILT-IN
// space: one the repository always has, made once with it and never removed,
// and drawn only while it holds a member (owner ruling, 2026-12-04). The
// one-shots space is one; the merge queue's is the other once every
// repository has one (stage 6 of the spaces plan).
func (k SpaceKind) BuiltIn() bool {
	return k == SpaceOneShots || k == SpaceMergeQueue
}

// repositoryLead answers the workspace that leads REPO's own space.
func repositoryLead(ctx context.Context, q rowQuerier, repo RepoID) (WorkspaceID, error) {
	id, err := optionalWorkspaceID(ctx, q, `SELECT id FROM workspaces WHERE repo_id = ? AND leads = 'repository'`, repo)
	if err != nil {
		return "", err
	}
	if id == nil {
		return "", fmt.Errorf("wsm: repository %s: %w", repo, ErrNoRepositoryLead)
	}
	return *id, nil
}

// spaceSlug is a space's name as a branch and directory component: lower
// case, every run of other characters one dash, "space" when nothing is left.
func spaceSlug(name string) string {
	var b strings.Builder
	dash := false
	for _, r := range strings.ToLower(name) {
		if (r >= 'a' && r <= 'z') || (r >= '0' && r <= '9') {
			b.WriteRune(r)
			dash = false
			continue
		}
		if !dash && b.Len() > 0 {
			b.WriteByte('-')
			dash = true
		}
	}
	if slug := strings.Trim(b.String(), "-"); slug != "" {
		return slug
	}
	return "space"
}

// plannedLeadWorktree answers the branch and directory the lead ID of a space
// named NAME, of the repository whose main checkout is REPODIR, makes its
// worktree at: `space-<slug>-<id prefix>`, under the repository's sibling
// `<repository>-worktrees` (worktreedir), so no other workspace's branch or
// directory can share them.
func plannedLeadWorktree(repoDir, name string, id WorkspaceID) (branch, dir string) {
	short := string(id)
	if len(short) > 8 {
		short = short[:8]
	}
	branch = "space-" + spaceSlug(name) + "-" + short
	dir = filepath.Join(filepath.Dir(repoDir), filepath.Base(repoDir)+worktreedir.Suffix, branch)
	return branch, dir
}

// insertLead writes the lead of a new space of KIND, named NAME, of REPO,
// created by CREATOR's agent (nil: the user or the daemon), inside TX: a
// workspace owing its worktree at its planned directory, the repository's
// lead's quiet child, placed after every other workspace. It answers the
// lead's id, which is its space's.
func insertLead(ctx context.Context, tx *sql.Tx, repo RepoID, kind SpaceKind, name string, creator *WorkspaceID, at time.Time) (WorkspaceID, error) {
	if kind != SpaceSubsection && kind != SpaceOneShots && kind != SpaceMergeQueue {
		return "", fmt.Errorf("wsm: a %q space's lead is not made with its space", kind)
	}
	var repoDir, defaultBranch string
	if err := tx.QueryRowContext(ctx, `SELECT dir, default_branch FROM repositories WHERE id = ?`, repo).Scan(&repoDir, &defaultBranch); err != nil {
		if errors.Is(err, sql.ErrNoRows) {
			return "", fmt.Errorf("wsm: repository %s: %w", repo, ErrUnknownRepository)
		}
		return "", err
	}
	parent, err := repositoryLead(ctx, tx, repo)
	if err != nil {
		return "", err
	}
	id := NewWorkspaceID()
	branch, dir := plannedLeadWorktree(repoDir, name, id)
	_, err = tx.ExecContext(ctx,
		`INSERT INTO workspaces (id, kind, repo_id, dir, name, branch, parent_branch, parent_id, parent_follows, leads, closed, attention, is_current, created_at, place, requested_by, worktree_owed_at)
		 VALUES (?, 'repository', ?, ?, ?, ?, ?, ?, 0, ?, 0, 0, 0, ?, 0, ?, ?)`,
		id, repo, dir, name, branch, defaultBranch, parent, string(kind), sqlrows.Nanos(at), nullableID(creator), sqlrows.Nanos(at))
	return id, err
}

// closeLead ends the space ID leads by closing its lead inside TX, with the
// one close write every workspace's close takes (markClosedInTx), as the
// daemon's own close.
func closeLead(ctx context.Context, tx *sql.Tx, id WorkspaceID, at time.Time) error {
	_, err := markClosedInTx(ctx, tx, id, Closure{At: at, By: CloseByDaemon})
	return err
}

// leadSubsectionColumns is every column a Subsection is read from, off its
// lead's row aliased `w`, in scanLeadSubsection's order.
const leadSubsectionColumns = `w.id, w.repo_id, w.name, w.place, w.children_folded, w.requested_by, w.leads`

// openSubsectionLeadW is whether the open lead aliased `w` leads a subsection
// that STANDS: every subsection does, and a built-in space (SpaceKind.BuiltIn)
// only while it holds an open member (owner ruling, 2026-12-04). It is THE
// ONE STATEMENT of when a built-in space is drawn.
const openSubsectionLeadW = `(w.leads = 'subsection' OR EXISTS (SELECT 1 FROM workspaces AS m WHERE m.parent_id = w.id AND NOT m.closed))`

// openLeadOfASubsectionW is whether the row aliased `w` is the open lead of a
// subsection, standing or not: every write sees it.
const openLeadOfASubsectionW = `w.leads IN ('subsection', 'one_shots') AND NOT w.closed`

// openSubsectionLeadsWhere selects, over `workspaces AS w`, the open leads of
// the subsections that stand (openSubsectionLeadW).
const openSubsectionLeadsWhere = openLeadOfASubsectionW + ` AND ` + openSubsectionLeadW

// scanLeadSubsection reads a Subsection, all but its Slot, from a row of
// leadSubsectionColumns and openSubsectionLeadW, its Place the lead's own.
func scanLeadSubsection(row interface{ Scan(...any) error }) (Subsection, error) {
	var (
		sub       Subsection
		createdBy sql.NullString
		leads     string
	)
	if err := row.Scan(&sub.ID, &sub.Repo, &sub.Name, &sub.Place, &sub.Folded, &createdBy, &leads, &sub.stands); err != nil {
		return Subsection{}, err
	}
	if createdBy.Valid {
		by := WorkspaceID(createdBy.String)
		sub.CreatedBy = &by
	}
	sub.OneShots = SpaceKind(leads) == SpaceOneShots
	return sub, nil
}

// unsectionedRootPlaceAfterQuery answers the place of a repository's first
// root in no subsection whose place is past a given one: where a subsection
// standing at that place stands in the walk (Subsection.Slot).
const unsectionedRootPlaceAfterQuery = `SELECT MIN(place) FROM workspaces
  WHERE repo_id = ? AND place > ? AND kind = 'repository' AND leads NOT IN ('subsection', 'one_shots', 'merge_queue')
  AND ` + readParentColumn + ` IS NULL AND ` + rootSubsectionColumn + ` IS NULL`

// spaceQuerier reads rows and single rows: a transaction or the store's
// handle.
type spaceQuerier interface {
	sqlrows.Querier
	rowQuerier
}

// leadSubsections loads the subsections whose leads WHERE selects (over
// `workspaces AS w`, with ARGS), ordered by repository and then by each
// repository's order, each read off its lead's row: its Slot the place of
// the first unsectioned root after its lead, and its Place its ordinal among
// its repository's standing subsections (0 for a built-in space that does not
// stand, holding no member).
func leadSubsections(ctx context.Context, q spaceQuerier, where string, args ...any) ([]Subsection, error) {
	subs, err := sqlrows.ListRows(ctx, q, `SELECT `+leadSubsectionColumns+`, `+openSubsectionLeadW+` FROM workspaces AS w WHERE `+where+` ORDER BY w.repo_id, w.place`, scanLeadSubsection, args...)
	if err != nil {
		return nil, err
	}
	for i := range subs {
		var slot sql.NullInt64
		if err := q.QueryRowContext(ctx, unsectionedRootPlaceAfterQuery, subs[i].Repo, subs[i].Place).Scan(&slot); err != nil {
			return nil, fmt.Errorf("wsm: read where subsection %s stands: %w", subs[i].ID, err)
		}
		if slot.Valid {
			subs[i].Slot = &slot.Int64
		}
		var ordinal int64
		if subs[i].stands {
			if err := q.QueryRowContext(ctx, `SELECT COUNT(*) FROM workspaces AS w WHERE w.repo_id = ? AND w.place <= ? AND `+openSubsectionLeadsWhere,
				subs[i].Repo, subs[i].Place).Scan(&ordinal); err != nil {
				return nil, fmt.Errorf("wsm: read subsection %s's place: %w", subs[i].ID, err)
			}
		}
		subs[i].Place = ordinal
	}
	return subs, nil
}

// listSubsections loads every standing subsection through Q, all-or-nothing.
func listSubsections(ctx context.Context, q spaceQuerier) ([]Subsection, error) {
	return leadSubsections(ctx, q, openSubsectionLeadsWhere)
}

// leadSubsection reads the subsection open lead ID leads, standing or not (a
// built-in space with no member does not stand), ErrUnknownSubsection when no
// open lead of a subsection carries the id.
func leadSubsection(ctx context.Context, q spaceQuerier, id SubsectionID) (Subsection, error) {
	subs, err := leadSubsections(ctx, q, `w.id = ? AND `+openLeadOfASubsectionW, id)
	if err != nil {
		return Subsection{}, err
	}
	if len(subs) == 0 {
		return Subsection{}, &UnknownSubsectionError{ID: id}
	}
	return subs[0], nil
}

// subsectionRow reads one STANDING subsection, ErrUnknownSubsection when none
// carries the id.
func subsectionRow(ctx context.Context, q spaceQuerier, id SubsectionID) (Subsection, error) {
	sub, err := leadSubsection(ctx, q, id)
	if err != nil {
		return Subsection{}, err
	}
	if !sub.stands {
		return Subsection{}, &UnknownSubsectionError{ID: id}
	}
	return sub, nil
}

// ErrRepositoryLeadInSubsection refuses filing a repository's lead into a
// subsection: it leads the space every subsection sits in, so it can sit in
// none (a family's root is filed whole, so a placement that names a member of
// its family is refused too). It answers the arrangement's
// main_workspace_not_sortable arm (errors.Is), which the sidebar already
// draws. Nothing is written.
var ErrRepositoryLeadInSubsection = fmt.Errorf("wsm: a repository's lead never sits in a subsection: %w", ErrMainWorkspaceNotSortable)

// repositoryLeadCrossesSpace reports whether two roots A and B, each leading
// its kind of space and filed in the space its stored parent leads (ASPACE,
// BSPACE), would carry a repository's lead into a subsection were they to
// exchange tabs: one of them leads its repository, and the other is filed
// elsewhere than in that lead's own space.
func repositoryLeadCrossesSpace(a WorkspaceID, aLeads SpaceKind, aSpace sql.NullString, b WorkspaceID, bLeads SpaceKind, bSpace sql.NullString) bool {
	switch {
	case aLeads == SpaceRepository:
		return bSpace.String != string(a)
	case bLeads == SpaceRepository:
		return aSpace.String != string(b)
	}
	return false
}

// SetRepositoryFolded records whether a repository's roster section is
// collapsed. An unknown repository is refused (ErrNotFound), never a write
// that touched nothing.
func (s *store) SetRepositoryFolded(ctx context.Context, id RepoID, folded bool) error {
	return s.write(ctx, "daemon.wsm.set_repository_folded", dlog.Context{"repo_id": string(id), "folded": folded},
		func(ctx context.Context, tx *sql.Tx) error {
			res, err := tx.ExecContext(ctx, `UPDATE workspaces SET children_folded = ? WHERE repo_id = ? AND leads = 'repository'`, folded, id)
			if err != nil {
				return err
			}
			return requireOneRow(res, fmt.Sprintf("wsm: repository %s", id))
		})
}
