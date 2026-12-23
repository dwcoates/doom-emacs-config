package wsm

import (
	"context"
	"database/sql"
	"fmt"
	"sort"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// THE LAYOUT-241 STEP FILES EVERY WORKSPACE INTO THE SPACE TREE (stage 1 of
// the spaces plan, spaces.go):
//
//   - each subsection gets its lead, a row carrying the subsection's own id,
//     name, fold and creator, owing its worktree at its planned directory, a
//     quiet child of its repository's lead (the one-shots subsection's lead
//     leads the one-shots space);
//   - every repository with a lead and no one-shots subsection gets its
//     one-shots space, built in (SpaceKind.BuiltIn);
//   - each root filed in a subsection becomes its lead's quiet child, and
//     every other root (the repository's lead and chats aside) its
//     repository's lead's;
//   - the repository's fold becomes its lead's children fold;
//   - every workspace's place is renumbered, keeping every existing order,
//     so each lead stands in its repository's walk where its subsection
//     stood (its slot).
//
// IT IS ADDITIVE: the subsections table, workspaces.subsection_id and
// repositories.folded keep what they held, so the previous build, which
// reads the space tree in both shapes (spacetree.go), draws the same picture
// through the handover; it sees each lead as its subsection, never as a row,
// and leaves a lead that owes its worktree to its owed create. The retired
// shapes go with a later contract step.
//
// IT READS ONLY LAYOUT 240'S SCHEMA, through SQL frozen here, never the live
// reads (a step runs against its own layout).

// spaceTreeSubsection is one subsection as layout 240 stored it.
type spaceTreeSubsection struct {
	id, repo, name   string
	folded, oneShots bool
	createdBy        sql.NullString
	place            int64
	slot             sql.NullInt64
}

// spaceTreeRepository is one repository with a lead, as layout 240 stored it.
type spaceTreeRepository struct {
	id, dir, defaultBranch, lead string
	folded                       bool
}

// fileIntoSpaceTree is layout 241's rewrite.
func fileIntoSpaceTree(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	now := time.Now().UTC()
	repos, err := sqlrows.ListRows(ctx, tx, `SELECT r.id, r.dir, r.default_branch, lead.id, r.folded
		FROM repositories AS r JOIN workspaces AS lead ON lead.repo_id = r.id AND lead.leads = 'repository'`,
		func(row interface{ Scan(...any) error }) (spaceTreeRepository, error) {
			var r spaceTreeRepository
			return r, row.Scan(&r.id, &r.dir, &r.defaultBranch, &r.lead, &r.folded)
		})
	if err != nil {
		return fmt.Errorf("wsm: read the repositories' leads: %w", err)
	}
	byID := map[string]spaceTreeRepository{}
	for _, r := range repos {
		byID[r.id] = r
	}
	subs, err := sqlrows.ListRows(ctx, tx, `SELECT id, repo_id, name, folded, one_shots, created_by, place, slot FROM subsections ORDER BY repo_id, place`,
		func(row interface{ Scan(...any) error }) (spaceTreeSubsection, error) {
			var s spaceTreeSubsection
			return s, row.Scan(&s.id, &s.repo, &s.name, &s.folded, &s.oneShots, &s.createdBy, &s.place, &s.slot)
		})
	if err != nil {
		return fmt.Errorf("wsm: read the subsections: %w", err)
	}
	insert := func(id string, r spaceTreeRepository, kind SpaceKind, name string, folded bool, createdBy sql.NullString) error {
		branch, dir := plannedLeadWorktree(r.dir, name, WorkspaceID(id))
		_, err := tx.ExecContext(ctx,
			`INSERT INTO workspaces (id, kind, repo_id, dir, name, branch, parent_branch, parent_id, parent_follows, leads, closed, attention, is_current, created_at, place, requested_by, worktree_owed_at, children_folded)
			 VALUES (?, 'repository', ?, ?, ?, ?, ?, ?, 0, ?, 0, 0, 0, ?, 0, ?, ?, ?)`,
			id, r.id, dir, name, branch, r.defaultBranch, r.lead, string(kind), sqlrows.Nanos(now), createdBy, sqlrows.Nanos(now), folded)
		if err != nil {
			return fmt.Errorf("wsm: write the lead of %s space %s: %w", kind, id, err)
		}
		return nil
	}
	oneShots := map[string]bool{}
	for _, s := range subs {
		r, ok := byID[s.repo]
		if !ok {
			return fmt.Errorf("wsm: subsection %s sits in repository %s, which has no lead", s.id, s.repo)
		}
		kind := SpaceSubsection
		if s.oneShots {
			kind, oneShots[s.repo] = SpaceOneShots, true
		}
		if err := insert(s.id, r, kind, s.name, s.folded, s.createdBy); err != nil {
			return err
		}
	}
	made := 0
	for _, r := range repos {
		if oneShots[r.id] {
			continue
		}
		if err := insert(string(NewWorkspaceID()), r, SpaceOneShots, OneShotsSubsectionName, false, sql.NullString{}); err != nil {
			return err
		}
		made++
	}
	filed, err := tx.ExecContext(ctx, `UPDATE workspaces SET parent_id = subsection_id, parent_follows = 0, subsection_id = NULL
		WHERE subsection_id IS NOT NULL AND parent_id IS NULL`)
	if err != nil {
		return fmt.Errorf("wsm: file the subsections' roots under their leads: %w", err)
	}
	inSubsections, err := filed.RowsAffected()
	if err != nil {
		return err
	}
	filed, err = tx.ExecContext(ctx, `UPDATE workspaces SET parent_follows = 0,
		parent_id = (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'repository')
		WHERE parent_id IS NULL AND kind = 'repository' AND leads = ''
		  AND EXISTS (SELECT 1 FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'repository')`)
	if err != nil {
		return fmt.Errorf("wsm: file the repositories' roots under their leads: %w", err)
	}
	inRepositories, err := filed.RowsAffected()
	if err != nil {
		return err
	}
	if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET children_folded = (SELECT r.folded FROM repositories AS r WHERE r.id = workspaces.repo_id)
		WHERE leads = 'repository'`); err != nil {
		return fmt.Errorf("wsm: carry the repositories' folds onto their leads: %w", err)
	}
	if err := placeLeadsAtTheirSlots(ctx, tx, subs); err != nil {
		return err
	}
	log.Info("daemon.wsm.open", "filed every workspace into the space tree", dlog.Context{
		"subsection_leads": len(subs), "one_shots_spaces_made": made,
		"filed_in_subsections": inSubsections, "filed_in_repositories": inRepositories,
	})
	return nil
}

// placeLeadsAtTheirSlots renumbers every workspace's place 1, 2, ... keeping
// the order every existing row held, with each subsection's lead (written
// last, with SUBS' ids) placed where its subsection stood in its
// repository's walk: just before the first of its repository's roots in no
// subsection whose place is at least its slot, or after every one when it has
// none, subsections at one point in their own order.
func placeLeadsAtTheirSlots(ctx context.Context, tx *sql.Tx, subs []spaceTreeSubsection) error {
	type placed struct {
		id  string
		key float64
	}
	leads := map[string]bool{}
	for _, s := range subs {
		leads[s.id] = true
	}
	rows, err := sqlrows.ListRows(ctx, tx, `SELECT id, place FROM workspaces`,
		func(row interface{ Scan(...any) error }) (placed, error) {
			var p placed
			var at int64
			err := row.Scan(&p.id, &at)
			p.key = float64(at)
			return p, err
		})
	if err != nil {
		return fmt.Errorf("wsm: read the places: %w", err)
	}
	// The last place of each repository's roots: a subsection with no slot
	// stands after every one of them.
	lastRoot := map[string]float64{}
	ends, err := sqlrows.ListRows(ctx, tx, `SELECT repo_id, MAX(place) FROM workspaces
		WHERE kind = 'repository' AND leads NOT IN ('subsection', 'one_shots') GROUP BY repo_id`,
		func(row interface{ Scan(...any) error }) (placed, error) {
			var p placed
			var at int64
			err := row.Scan(&p.id, &at)
			p.key = float64(at)
			return p, err
		})
	if err != nil {
		return fmt.Errorf("wsm: read the repositories' last places: %w", err)
	}
	for _, e := range ends {
		lastRoot[e.id] = e.key
	}
	keys := map[string]float64{}
	for i, s := range subs {
		// Subsections at one point keep their own order: each a smaller step
		// short of the point than the one after it.
		step := float64(i+1) / float64(len(subs)+1)
		if s.slot.Valid {
			keys[s.id] = float64(s.slot.Int64) - 1 + step
			continue
		}
		keys[s.id] = lastRoot[s.repo] + step
	}
	for i := range rows {
		if leads[rows[i].id] {
			rows[i].key = keys[rows[i].id]
		}
	}
	sort.SliceStable(rows, func(i, j int) bool { return rows[i].key < rows[j].key })
	order := make([]string, 0, len(rows))
	for _, r := range rows {
		order = append(order, r.id)
	}
	for i, id := range order {
		if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET place = ? WHERE id = ?`, -(i + 1), id); err != nil {
			return fmt.Errorf("wsm: renumber the places: %w", err)
		}
	}
	if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET place = -place WHERE place < 0`); err != nil {
		return fmt.Errorf("wsm: renumber the places: %w", err)
	}
	return nil
}
