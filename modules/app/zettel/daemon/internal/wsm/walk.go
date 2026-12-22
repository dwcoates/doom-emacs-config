package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"slices"
	"sort"
)

// THE REPOSITORY WALK is one order of a repository's entries: its ROOT
// workspaces in no subsection (its LOOSE ROWS), then its SUBSECTIONS. A
// REPOSITORY ALWAYS DRAWS ITS LOOSE ROWS BEFORE ALL ITS SUBSECTIONS
// (coordinator ruling, 2026-12-07): it is a rule of the order itself, so no
// stored value can put a row after a subsection, and a workspace created
// later joins the rows, never past a subsection once dragged among them. The
// sidebar draws a repository's section in it and the tab bar walks it, a
// subsection's own workspaces where the subsection stands.
//
// IT IS HELD BY THE REGISTRY PLACES AND NO THIRD ORDER. The loose rows keep
// their registry place (place.go) among themselves, and the subsections their
// leads' places among themselves; a lead's place says nothing about where it
// stands among the rows. So an order an earlier build stored with a
// subsection among the rows reads rows first, each kind keeping its own
// order, and needs no migration. Every arrangement write goes through ONE
// pair, readWalk and writeWalk, which permutes the repository's roots over
// the places they already held; no other workspace's place moves.
//
// A PLACEMENT ASKED FOR AGAINST THE RULE IS REFUSED (ErrRowsBeforeSubsections):
// a subsection moved before a loose row, or a loose row placed before any
// subsection but the first (before the first is the end of the rows).

// subsectionSlotsDDL is the layout-66 addition, a subsection's `slot`: where
// it once stood among its repository's unsectioned workspaces. NOTHING READS
// IT NOW: the walk draws every loose row before every subsection by rule. The
// column stays, as every stored layout's does.
//
// IT IS ADDITIVE: every existing subsection takes NULL.
const subsectionSlotsDDL = `
ALTER TABLE subsections ADD COLUMN slot INTEGER;
`

// WalkEntry is one entry of a repository's walk: a root in no subsection
// (Subsection nil), or a subsection.
type WalkEntry[R any] struct {
	Root       R
	Subsection *Subsection
}

// Walk orders ROOTS, one repository's roots in no subsection, and SUBS, its
// subsections, into the repository's walk: the roots in ascending PLACE,
// then the subsections in ascending Place. THE ONE STATEMENT OF THE ORDER:
// the store's writes and the roster's drawing both read it here. It sorts
// copies.
func Walk[R any](roots []R, place func(R) int64, subs []Subsection) []WalkEntry[R] {
	rs := slices.Clone(roots)
	sort.SliceStable(rs, func(i, j int) bool { return place(rs[i]) < place(rs[j]) })
	ss := slices.Clone(subs)
	sort.SliceStable(ss, func(i, j int) bool { return ss[i].Place < ss[j].Place })
	out := make([]WalkEntry[R], 0, len(rs)+len(ss))
	for _, r := range rs {
		out = append(out, WalkEntry[R]{Root: r})
	}
	for k := range ss {
		out = append(out, WalkEntry[R]{Subsection: &ss[k]})
	}
	return out
}

// Anchor is where an arrangement puts something among a list's entries:
// BeforeWorkspace, BeforeSubsection, or AtEnd.
type Anchor interface{ anchor() }

// BeforeWorkspace is just before root workspace ID.
type BeforeWorkspace struct{ ID WorkspaceID }

// BeforeSubsection is just before subsection ID.
type BeforeSubsection struct{ ID SubsectionID }

// AtEnd is after every entry of the list.
type AtEnd struct{}

func (BeforeWorkspace) anchor()  {}
func (BeforeSubsection) anchor() {}
func (AtEnd) anchor()            {}

// walkStep is one entry of a stored walk: a root in no subsection, or a
// subsection and its roots in registry order.
type walkStep struct {
	root    WorkspaceID
	sub     *Subsection
	members []WorkspaceID
}

// repoWalk is one repository's stored walk, read and written whole.
type repoWalk []walkStep

// rootAt is one root workspace and its registry place.
type rootAt struct {
	id    WorkspaceID
	place int64
}

// readWalk reads REPO's walk off the space tree: its roots in no subsection
// (every workspace that reads as top-level and as in no subsection, closed
// ones included: a closed root keeps its point, and its open children are
// drawn there), the repository's lead among them, and then its standing
// subsections, each with its members, each kind ordered by place (Walk).
func readWalk(ctx context.Context, tx *sql.Tx, repo RepoID) (repoWalk, error) {
	rows, err := tx.QueryContext(ctx,
		`SELECT id, place, `+rootSubsectionColumn+` FROM workspaces
		 WHERE repo_id = ? AND kind = 'repository' AND leads NOT IN ('subsection', 'one_shots', 'merge_queue') AND `+readParentColumn+` IS NULL
		 ORDER BY place`, repo)
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var unsectioned []rootAt
	members := map[SubsectionID][]WorkspaceID{}
	for rows.Next() {
		var root rootAt
		var sub sql.NullString
		if err := rows.Scan(&root.id, &root.place, &sub); err != nil {
			return nil, err
		}
		if sub.Valid {
			members[SubsectionID(sub.String)] = append(members[SubsectionID(sub.String)], root.id)
			continue
		}
		unsectioned = append(unsectioned, root)
	}
	if err := rows.Err(); err != nil {
		return nil, err
	}
	// EVERY OPEN LEAD'S SUBSECTION IS IN THE WALK, a built-in space that
	// does not stand yet included (spaces.go): a write files into it.
	subs, err := leadSubsections(ctx, tx, `w.repo_id = ? AND `+openLeadOfASubsectionW, repo)
	if err != nil {
		return nil, err
	}
	var out repoWalk
	for _, entry := range Walk(unsectioned, func(r rootAt) int64 { return r.place }, subs) {
		if entry.Subsection == nil {
			out = append(out, walkStep{root: entry.Root.id})
			continue
		}
		out = append(out, walkStep{sub: entry.Subsection, members: members[entry.Subsection.ID]})
	}
	return out, nil
}

// roots answers every root of the walk in its order, a subsection's where it
// stands.
func (w repoWalk) roots() []WorkspaceID {
	var out []WorkspaceID
	for _, step := range w {
		if step.sub == nil {
			out = append(out, step.root)
			continue
		}
		out = append(out, step.members...)
	}
	return out
}

// without answers the walk less root workspaces IDS, wherever they stand.
func (w repoWalk) without(ids []WorkspaceID) repoWalk {
	out := make(repoWalk, 0, len(w))
	for _, step := range w {
		if step.sub == nil {
			if !slices.Contains(ids, step.root) {
				out = append(out, step)
			}
			continue
		}
		step.members = slices.DeleteFunc(slices.Clone(step.members), func(id WorkspaceID) bool { return slices.Contains(ids, id) })
		out = append(out, step)
	}
	return out
}

// subsectionIndex answers the index of subsection ID's step, -1 when the walk
// holds none.
func (w repoWalk) subsectionIndex(id SubsectionID) int {
	return slices.IndexFunc(w, func(step walkStep) bool { return step.sub != nil && step.sub.ID == id })
}

// rootIndex answers the index of unsectioned root ID's step, -1 when the
// walk holds none.
func (w repoWalk) rootIndex(id WorkspaceID) int {
	return slices.IndexFunc(w, func(step walkStep) bool { return step.sub == nil && step.root == id })
}

// rootSteps answers one unsectioned step per root of IDS.
func rootSteps(ids []WorkspaceID) []walkStep {
	out := make([]walkStep, 0, len(ids))
	for _, id := range ids {
		out = append(out, walkStep{root: id})
	}
	return out
}

// errAnchorKind is an anchor no list of the arrangement takes.
var errAnchorKind = errors.New("wsm: an anchor of no known kind")

// rowsEnd answers the index of the walk's first subsection: the end of its
// loose rows, len(w) when it holds no subsection.
func (w repoWalk) rowsEnd() int {
	if i := slices.IndexFunc(w, func(step walkStep) bool { return step.sub != nil }); i >= 0 {
		return i
	}
	return len(w)
}

// rowIndex answers where in W a loose row placed at AT goes: before an
// unsectioned root (ErrAnchorElsewhere when it is none), before the
// repository's FIRST drawn subsection, which is the end of the loose rows
// (ErrUnknownSubsection when the walk holds none: the caller has already
// refused another repository's; ErrRowsBeforeSubsections before any later
// one), or at the end of the loose rows. A built-in space that does not stand
// is drawn nowhere, so it is no subsection the anchor must be first of.
func (w repoWalk) rowIndex(at Anchor) (int, error) {
	switch a := at.(type) {
	case BeforeWorkspace:
		i := w.rootIndex(a.ID)
		if i < 0 {
			return 0, ErrAnchorElsewhere
		}
		return i, nil
	case BeforeSubsection:
		i := w.subsectionIndex(a.ID)
		if i < 0 {
			return 0, &UnknownSubsectionError{ID: a.ID}
		}
		if slices.ContainsFunc(w[:i], func(step walkStep) bool { return step.sub != nil && step.sub.stands }) {
			return 0, ErrRowsBeforeSubsections
		}
		return w.rowsEnd(), nil
	case AtEnd:
		return w.rowsEnd(), nil
	default:
		return 0, fmt.Errorf("%w: %T", errAnchorKind, at)
	}
}

// subsectionSlot answers where in W a subsection moved to AT goes: before
// another subsection (ErrUnknownSubsection when the walk holds none: the
// caller has already refused another repository's), or after every
// subsection. Before a workspace is ErrAnchorElsewhere when it is no
// unsectioned root, and ErrRowsBeforeSubsections when it is one: a
// subsection never stands before a loose row.
func (w repoWalk) subsectionSlot(at Anchor) (int, error) {
	switch a := at.(type) {
	case BeforeWorkspace:
		if w.rootIndex(a.ID) < 0 {
			return 0, ErrAnchorElsewhere
		}
		return 0, ErrRowsBeforeSubsections
	case BeforeSubsection:
		i := w.subsectionIndex(a.ID)
		if i < 0 {
			return 0, &UnknownSubsectionError{ID: a.ID}
		}
		return i, nil
	case AtEnd:
		return len(w), nil
	default:
		return 0, fmt.Errorf("%w: %T", errAnchorKind, at)
	}
}

// writeWalk stores W, a reordering of a walk readWalk answered, on the space
// tree: the walk's workspaces, each subsection's lead standing where its
// subsection does and its members after it, take in that order the places
// they already held, ascending; each root in no subsection becomes its
// repository's lead's quiet child (the lead itself excepted), and each
// subsection's member its subsection's lead's. No workspace outside the walk
// moves.
func writeWalk(ctx context.Context, tx *sql.Tx, repo RepoID, w repoWalk) error {
	var order []WorkspaceID
	for _, step := range w {
		if step.sub == nil {
			order = append(order, step.root)
			continue
		}
		order = append(append(order, WorkspaceID(step.sub.ID)), step.members...)
	}
	if _, err := permutePlaces(ctx, tx, order); err != nil {
		return err
	}
	lead, err := repositoryLead(ctx, tx, repo)
	if err != nil {
		return err
	}
	file := func(id, space WorkspaceID) error {
		return writeFamilyEdge(ctx, tx, id, sql.NullString{String: string(space), Valid: true}, false)
	}
	for _, step := range w {
		if step.sub == nil {
			if step.root == lead {
				continue
			}
			if err := file(step.root, lead); err != nil {
				return err
			}
			continue
		}
		for _, id := range step.members {
			if err := file(id, WorkspaceID(step.sub.ID)); err != nil {
				return err
			}
		}
	}
	return nil
}

// permutePlaces gives the workspaces of ORDER the places they already hold
// between them, ascending, in ORDER's order, and answers each one's new
// place. Every other workspace keeps its own. Every row goes through a
// negative place first, so the unique index never sees two rows on one
// place mid-way.
func permutePlaces(ctx context.Context, tx *sql.Tx, order []WorkspaceID) (map[WorkspaceID]int64, error) {
	held := make([]int64, 0, len(order))
	for _, id := range order {
		var at int64
		if err := scanWorkspaceRow(ctx, tx, id, "place", &at); err != nil {
			return nil, err
		}
		held = append(held, at)
	}
	slices.Sort(held)
	out := make(map[WorkspaceID]int64, len(order))
	for i, id := range order {
		out[id] = held[i]
		if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET place = ? WHERE id = ?`, -held[i], id); err != nil {
			return nil, err
		}
	}
	_, err := tx.ExecContext(ctx, `UPDATE workspaces SET place = -place WHERE place < 0`)
	return out, err
}

// standing answers the workspace the sidebar draws ID's row AS, which is the
// one a tab move (MoveWorkspace, SwapPlaces) moves: ID itself when it has no
// recorded parent or its parent is open, otherwise the same answer for its
// parent. A workspace whose parent is not open (closed, backlogged, a withheld
// merge workspace) is drawn in its parent's place, at that parent's depth,
// so its tab stands for its parent's: a tab drawn at the top level stands
// for its stored root.
//
// A recorded parent chain that cycles is a broken store (ordinary creation
// cannot make one); it is refused rather than guessed at.
func standing(ctx context.Context, tx *sql.Tx, id WorkspaceID) (WorkspaceID, error) {
	seen := map[WorkspaceID]bool{}
	at := id
	for {
		if seen[at] {
			return "", fmt.Errorf("wsm: the recorded parents of workspace %s cycle", id)
		}
		seen[at] = true
		var parent sql.NullString
		if err := scanWorkspaceRow(ctx, tx, at, readParentColumn, &parent); err != nil {
			return "", err
		}
		if !parent.Valid {
			return at, nil
		}
		up, err := scanWorkspace(tx.QueryRowContext(ctx, `SELECT `+workspaceColumns+` FROM workspaces WHERE id = ?`, parent.String))
		if err != nil {
			return "", fmt.Errorf("wsm: the recorded parent %s of workspace %s: %w", parent.String, at, err)
		}
		if up.ListedOpen() {
			return at, nil
		}
		at = up.ID
	}
}

// familyRoot answers the root of ID's family: the ancestor with no recorded
// parent, ID itself when it has none. A FAMILY MOVES WHOLE in the
// arrangement (owner request, 2026-10-20): a child dragged into a
// subsection takes its ancestors, and so every descendant of its root, as
// a parent dragged takes its descendants. A recorded parent chain that
// cycles is a broken store, refused rather than guessed at.
func familyRoot(ctx context.Context, tx *sql.Tx, id WorkspaceID) (WorkspaceID, error) {
	seen := map[WorkspaceID]bool{}
	at := id
	for {
		if seen[at] {
			return "", fmt.Errorf("wsm: the recorded parents of workspace %s cycle", id)
		}
		seen[at] = true
		var parent sql.NullString
		if err := scanWorkspaceRow(ctx, tx, at, readParentColumn, &parent); err != nil {
			return "", err
		}
		if !parent.Valid {
			return at, nil
		}
		at = WorkspaceID(parent.String)
	}
}

// familyRoots answers IDS each resolved to its family's root, in order,
// each root once: two members of one family place it once.
func familyRoots(ctx context.Context, tx *sql.Tx, ids []WorkspaceID) ([]WorkspaceID, error) {
	var out []WorkspaceID
	for _, id := range ids {
		root, err := familyRoot(ctx, tx, id)
		if err != nil {
			return nil, err
		}
		if !slices.Contains(out, root) {
			out = append(out, root)
		}
	}
	return out, nil
}

// rootAnchor answers AT with a workspace anchor resolved to its family's
// root, which is the entry a family stands at; any other anchor as it is.
func rootAnchor(ctx context.Context, tx *sql.Tx, at Anchor) (Anchor, error) {
	before, ok := at.(BeforeWorkspace)
	if !ok {
		return at, nil
	}
	root, err := familyRoot(ctx, tx, before.ID)
	if err != nil {
		return nil, err
	}
	return BeforeWorkspace{ID: root}, nil
}

// standingPair answers WS and TARGET each resolved through standing, for a
// move of one tab onto another. Two tabs that stand for one family are
// refused: neither can take the other's place.
func standingPair(ctx context.Context, tx *sql.Tx, ws, target WorkspaceID) (WorkspaceID, WorkspaceID, error) {
	from, err := standing(ctx, tx, ws)
	if err != nil {
		return "", "", err
	}
	to, err := standing(ctx, tx, target)
	if err != nil {
		return "", "", err
	}
	if from == to {
		return "", "", fmt.Errorf("wsm: workspaces %s and %s stand for one family, %s", ws, target, from)
	}
	return from, to, nil
}
