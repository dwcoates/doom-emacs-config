package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"slices"
	"strings"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// A FAMILY STAYS IN ONE LIST OF THE ROSTER (agentrepl.v1 family.proto). A
// child workspace merges into its parent's worktree and is drawn and tabbed
// right after it, so a parent never leaves the Open section while a child is
// open, and no open child is made under a parent outside it. The rules, each
// checked here IN THE SAME TRANSACTION AS THE WRITE IT GUARDS, so no race
// between a parent's close and a child's creation can leave an open child
// under a closed parent:
//
//   - A WORKSPACE WITH OPEN CHILDREN STAYS OPEN (refuseOpenChildren): it is
//     not closed by the user or an agent (MarkFinished), or
//     queued for a merge whose landing closes it (requestMerge). An open
//     workspace whose merge LANDS INTO it (Workspace.LandsInto) holds it open
//     the same way, child or not: its branch is where that work goes.
//   - A CHILD IS ONLY EVER OPEN UNDER AN OPEN PARENT (requireOpenParent): it
//     is not registered (RegisterWorkspace), re-parented (SetParent),
//     re-opened (Reopen) or shown (SetBacklogged) under a parent that is backlogged,
//     closed, or CLOSING (a merge waiting in its queue closes it on landing).
//
// A BACKLOGGED WORKSPACE IS NO ONE'S CHILD: moving a workspace into the
// backlog clears its parent for good (backlogRow, owner ruling 2026-12-01),
// so a hidden former child never holds its former parent open. A row hidden
// behind the rules' back that still names a parent counts as open, as any
// open descendant does. A HIDE OF A PARENT HIDES ITS OPEN FAMILY WITH IT
// (HideFamily), and its show brings back the members that hide took
// (ShowFamily); only the store's own SetBacklogged still refuses a parent
// with open children.
//
// The daemon's own closes (CloseByMerge, CloseByDaemon) are not refused: they
// record what already happened (a branch landed, a directory vanished). A
// family that broke the rules before they existed keeps drawing by the old
// rule: an open workspace whose parent is not open takes its parent's place
// (resolve/sidebar's openTree).

// FamilyRef names one workspace in a family refusal: its id, its dir and its
// name, as the registry holds them.
type FamilyRef struct {
	ID  WorkspaceID
	Dir string
	// Name is the workspace's name, which every sentence a refusal is stated
	// in names it by: an id identifies nothing to a reader.
	Name string
}

// String names the workspace for a sentence: its name, then its id.
func (r FamilyRef) String() string {
	return fmt.Sprintf("%s (%s)", r.Name, r.ID)
}

// HasOpenChildrenError refuses a write that would take Parent out of the Open
// section while Children are open. Nothing was written.
type HasOpenChildrenError struct {
	// Parent is the workspace the write would have taken out of Open.
	Parent FamilyRef
	// Children is every open descendant of Parent, backlogged ones included, in
	// place order. Empty only when LandingInto is not.
	Children []FamilyRef
	// LandingInto is every open workspace, not among Children, whose merge
	// lands into Parent's branch, in place order. Empty only when Children is
	// not.
	LandingInto []FamilyRef
}

// Error implements error.
func (e *HasOpenChildrenError) Error() string {
	names := make([]string, 0, len(e.Children)+len(e.LandingInto))
	for _, ref := range append(slices.Clone(e.Children), e.LandingInto...) {
		names = append(names, ref.String())
	}
	return fmt.Sprintf("wsm: workspace %s still has open children or workspaces landing into it: %s", e.Parent, strings.Join(names, ", "))
}

// ParentState is why a parent is not open.
type ParentState int

// The states ParentNotOpenError names.
const (
	// ParentBacklogged is a parent in the backlog, or a hidden merge
	// workspace.
	ParentBacklogged ParentState = iota + 1
	// ParentFinished is a finished parent.
	ParentFinished
	// ParentFinishing is an open parent a merge waiting in its repository's
	// queue finishes once it lands.
	ParentFinishing
)

// String names the state for records, as the contract's arm does.
func (s ParentState) String() string {
	switch s {
	case ParentBacklogged:
		return "backlogged"
	case ParentFinished:
		return "finished"
	case ParentFinishing:
		return "finishing"
	}
	return fmt.Sprintf("ParentState(%d)", int(s))
}

// ParentNotOpenError refuses a write that would make an open child of a
// parent outside the Open section. Nothing was written.
type ParentNotOpenError struct {
	// Parent is the parent that blocks the write.
	Parent FamilyRef
	// State is why it is not open.
	State ParentState
}

// Error implements error.
func (e *ParentNotOpenError) Error() string {
	return fmt.Sprintf("wsm: parent %s is %s", e.Parent, e.State)
}

// IsFamilyRefusal reports whether err is one of the family rules refusing a
// write: an answer to what was asked, never a store failure.
func IsFamilyRefusal(err error) bool {
	var children *HasOpenChildrenError
	var parent *ParentNotOpenError
	return errors.As(err, &children) || errors.As(err, &parent) || errors.Is(err, ErrRepositoryLeadStaysOpen)
}

// ErrRepositoryLeadStaysOpen refuses taking a repository's lead out of the
// Open section: a repository's lead is never backlogged or closed, whoever
// asks (owner ruling, 2026-12-05). A repository is put away by folding its
// section, which keeps its lead open. The database refuses it too
// (repositoryLeadStaysOpenDDL), so no write that misses this rule can store
// one.
var ErrRepositoryLeadStaysOpen = errors.New("wsm: a repository's lead is never backlogged or closed")

// refuseRepositoryLead answers ErrRepositoryLeadStaysOpen when ID leads its
// repository, nil when it leads no repository.
func refuseRepositoryLead(ctx context.Context, q rowQuerier, id WorkspaceID) error {
	var leads string
	if err := scanWorkspaceRow(ctx, q, id, "leads", &leads); err != nil {
		return err
	}
	if SpaceKind(leads) == SpaceRepository {
		return fmt.Errorf("wsm: workspace %s leads its repository: %w", id, ErrRepositoryLeadStaysOpen)
	}
	return nil
}

// openChildSQL is the SQL spelling of an OPEN CHILD, over a workspaces row
// aliased `w`: not closed, and no space's lead. A lead is the structure of a
// space its parent files workspaces in, never a workspace the parent
// coordinates, so it holds its parent open no more than the parent's own
// space does; the members filed beneath it still do.
const openChildSQL = `w.closed = 0 AND w.leads = ''`

// familyRefColumns is the columns every family list selects, over a
// workspaces row aliased `w`, in the order scanFamilyRef reads them.
const familyRefColumns = `w.id, w.dir, w.name`

// scanFamilyRef reads one family member's familyRefColumns.
func scanFamilyRef(row interface{ Scan(...any) error }) (FamilyRef, error) {
	var ref FamilyRef
	return ref, row.Scan(&ref.ID, &ref.Dir, &ref.Name)
}

// openDescendants answers every open descendant of ID (openChildSQL), at
// every depth, in place order. A closed child's own open children count: the
// rule is about the parent's whole family, legacy rows included.
func openDescendants(ctx context.Context, q sqlrows.Querier, id WorkspaceID) ([]FamilyRef, error) {
	return sqlrows.ListRows(ctx, q, `WITH RECURSIVE family(id) AS (
			SELECT w.id FROM workspaces AS w WHERE `+familyParentW+` = ?
			UNION
			SELECT w.id FROM workspaces AS w JOIN family f ON `+familyParentW+` = f.id
		)
		SELECT `+familyRefColumns+` FROM workspaces w JOIN family f ON w.id = f.id
		WHERE `+openChildSQL+` ORDER BY w.place`,
		scanFamilyRef, id)
}

// openLandersSQL selects familyRefColumns of every open workspace
// (openChildSQL) whose merge lands into the workspace its one placeholder
// names -- whose creation job's target directory is that workspace's worktree
// -- other than the workspace itself. A repository's main workspace has none
// (openLanders). Every list of the workspaces landing into one is read
// through it, ordered or narrowed by its caller.
const openLandersSQL = `SELECT ` + familyRefColumns + ` FROM workspaces w
		JOIN creation_jobs c ON c.workspace_id = w.id
		JOIN workspaces target ON target.dir = c.target_dir
		JOIN repositories r ON r.id = target.repo_id
		WHERE target.id = ? AND w.id != target.id AND target.dir != r.dir AND ` + openChildSQL

// openLanders answers every open workspace (openChildSQL) whose merge lands
// into ID's branch -- whose creation job's target directory is ID's worktree --
// and that is not among ID's open descendants, in place order. A repository's
// main workspace has none: a merge onto the primary branch lands in the main
// checkout without landing into the workspace registered there
// (landsIntoColumn reads the same way).
func openLanders(ctx context.Context, q sqlrows.Querier, id WorkspaceID, descendants []FamilyRef) ([]FamilyRef, error) {
	landers, err := sqlrows.ListRows(ctx, q, openLandersSQL+` ORDER BY w.place`, scanFamilyRef, id)
	if err != nil {
		return nil, err
	}
	return slices.DeleteFunc(landers, func(ref FamilyRef) bool {
		return slices.ContainsFunc(descendants, func(d FamilyRef) bool { return d.ID == ref.ID })
	}), nil
}

// OpenChildren answers PARENT's open direct children (openChildSQL), in place
// order: the workspaces it coordinates (agentrepl.v1.WorkspaceStatus.children).
func (s *store) OpenChildren(ctx context.Context, parent WorkspaceID) ([]FamilyRef, error) {
	var out []FamilyRef
	err := s.read(ctx, "daemon.wsm.open_children", dlog.Context{"parent": string(parent)}, func(ctx context.Context) error {
		var err error
		out, err = sqlrows.ListRows(ctx, s.q(ctx), `SELECT `+familyRefColumns+` FROM workspaces w WHERE `+familyParentW+` = ? AND w.id != `+familyParentW+` AND `+openChildSQL+` ORDER BY w.place`,
			scanFamilyRef, parent)
		return err
	})
	return out, err
}

// DescendsFrom answers whether WS is ANCESTOR itself or lies beneath it,
// following recorded parents upward (descendsFrom).
func (s *store) DescendsFrom(ctx context.Context, ws, ancestor WorkspaceID) (bool, error) {
	var out bool
	err := s.read(ctx, "daemon.wsm.descends_from", dlog.Context{"workspace": string(ws), "ancestor": string(ancestor)}, func(ctx context.Context) error {
		var err error
		out, err = descendsFrom(ctx, s.q(ctx), ws, ancestor)
		return err
	})
	return out, err
}

// familyQuerier is what a family rule reads through: the write's own
// transaction, or the handle for a verb's read ahead of it.
type familyQuerier interface {
	sqlrows.Querier
	rowQuerier
}

// refuseOpenChildren answers HasOpenChildrenError when ID has an open
// descendant or an open workspace landing into it, nil when it has neither.
func refuseOpenChildren(ctx context.Context, q familyQuerier, id WorkspaceID) error {
	children, err := openDescendants(ctx, q, id)
	if err != nil {
		return err
	}
	landers, err := openLanders(ctx, q, id, children)
	if err != nil {
		return err
	}
	if len(children) == 0 && len(landers) == 0 {
		return nil
	}
	parent := FamilyRef{ID: id}
	if err := scanWorkspaceRow(ctx, q, id, "dir, name", &parent.Dir, &parent.Name); err != nil {
		return err
	}
	return &HasOpenChildrenError{Parent: parent, Children: children, LandingInto: landers}
}

// ChildrenPolicy is what a user's or an agent's finish does with the
// workspace's open family (agentrepl.v1.FinishWorkspaceDelivered
// .deparent_children).
type ChildrenPolicy int

// The policies a finish names.
const (
	// ChildrenHold is the finish every build before the policy made: an open
	// descendant, or an open workspace landing into the workspace, holds it
	// open (refuseOpenChildren), so the finish is refused or waits.
	ChildrenHold ChildrenPolicy = iota
	// ChildrenDeparent finishes the workspace alone: its open children stay
	// open and lose their parent, each filed in its repository's own space
	// with no parent and followed by nobody (deparentOpenChildren). A
	// workspace landing into the finished one KEEPS that landing, and its own
	// landing is refused from then on (refuseFinishedLandingTarget).
	ChildrenDeparent
)

// String names the policy for records.
func (p ChildrenPolicy) String() string {
	switch p {
	case ChildrenHold:
		return "hold"
	case ChildrenDeparent:
		return "deparent"
	}
	return fmt.Sprintf("ChildrenPolicy(%d)", int(p))
}

// refuseFamilyFinish is THE ONE FAMILY RULE a user's or an agent's finish of
// ID under POLICY applies, read ahead of the finish (RefuseFamilyFinish) and
// again in the finish's own transaction (markFinishedInTx):
//
//   - HOLD refuses any open descendant or open workspace landing into ID
//     (refuseOpenChildren).
//   - DEPARENT refuses only an open workspace landing into ID whose merge
//     stands in its repository's queue, off it, or deploying
//     (refuseLandingMerges): that merge was asked for into a branch the
//     finish removes, so it would deploy into nothing. Everything else of the
//     family is left open.
func refuseFamilyFinish(ctx context.Context, q familyQuerier, id WorkspaceID, policy ChildrenPolicy) error {
	switch policy {
	case ChildrenHold:
		return refuseOpenChildren(ctx, q, id)
	case ChildrenDeparent:
		return refuseLandingMerges(ctx, q, id)
	}
	panic(fmt.Sprintf("wsm: finish of %s under %s: every caller names a declared policy", id, policy))
}

// RefuseFamilyFinish answers refuseFamilyFinish's refusal for a finish of ID
// under POLICY, nil when the family lets it go ahead: the read a verb makes
// BEFORE work it could not undo (a session ended, a worktree removed). The
// finish checks again in its own transaction, which is the guarantee.
func (s *store) RefuseFamilyFinish(ctx context.Context, id WorkspaceID, policy ChildrenPolicy) error {
	return s.familyRead(ctx, "daemon.wsm.refuse_family_finish", dlog.Context{"workspace": string(id), "children": policy.String()}, func(ctx context.Context) error {
		return refuseFamilyFinish(ctx, s.q(ctx), id, policy)
	})
}

// mergeStandsSQL is whether the workspace row aliased `w` holds a merge in
// any standing: in its queue in any state, off it, or deploying.
const mergeStandsSQL = `(EXISTS (SELECT 1 FROM merge_queue q WHERE q.workspace_id = w.id)
	OR EXISTS (SELECT 1 FROM off_queue_merges o WHERE o.workspace_id = w.id)
	OR EXISTS (SELECT 1 FROM deploying_merges d WHERE d.workspace = w.id))`

// refuseLandingMerges answers HasOpenChildrenError naming every open
// workspace landing into ID (its descendants among them) whose merge stands
// (mergeStandsSQL), nil when none does.
func refuseLandingMerges(ctx context.Context, q familyQuerier, id WorkspaceID) error {
	landing, err := sqlrows.ListRows(ctx, q, openLandersSQL+` AND `+mergeStandsSQL+` ORDER BY w.place`, scanFamilyRef, id)
	if err != nil || len(landing) == 0 {
		return err
	}
	parent := FamilyRef{ID: id}
	if err := scanWorkspaceRow(ctx, q, id, "dir, name", &parent.Dir, &parent.Name); err != nil {
		return err
	}
	return &HasOpenChildrenError{Parent: parent, LandingInto: landing}
}

// openChildFrontier answers the open descendants of ID that have no open
// workspace between them and ID (openChildSQL), in place order: the open
// children, and the open children of a closed child, at any depth. They are
// the members a de-parenting finish takes out of ID's family; their own
// open descendants stay under them.
func openChildFrontier(ctx context.Context, q sqlrows.Querier, id WorkspaceID) ([]FamilyRef, error) {
	return sqlrows.ListRows(ctx, q, `WITH RECURSIVE frontier(id, open) AS (
			SELECT w.id, (`+openChildSQL+`) FROM workspaces AS w WHERE `+familyParentW+` = ? AND w.id != ?
			UNION
			SELECT w.id, (`+openChildSQL+`) FROM workspaces AS w JOIN frontier f ON `+familyParentW+` = f.id WHERE NOT f.open
		)
		SELECT `+familyRefColumns+` FROM workspaces w JOIN frontier f ON w.id = f.id
		WHERE f.open ORDER BY w.place`,
		scanFamilyRef, id, id)
}

// deparentOpenChildren takes every member of ID's open child frontier
// (openChildFrontier) out of ID's family, inside the finish's transaction:
// each is filed in its repository's own space, with no parent and followed by
// nobody, exactly as a peer created there stands (writeRepositorySpaceEdge).
// Where each lands is NOT touched: a workspace landing into ID keeps landing
// there (refuseFinishedLandingTarget refuses that landing from then on). It
// answers the members it took out, for the records the finish leaves.
func deparentOpenChildren(ctx context.Context, tx *sql.Tx, id WorkspaceID) ([]FamilyRef, error) {
	children, err := openChildFrontier(ctx, tx, id)
	if err != nil {
		return nil, err
	}
	for _, child := range children {
		if err := writeRepositorySpaceEdge(ctx, tx, child.ID); err != nil {
			return nil, err
		}
	}
	return children, nil
}

// refuseFinishedLandingTarget answers ParentNotOpenError (ParentFinished)
// naming the workspace ID lands into when that workspace is finished, nil
// when ID lands on its repository's main branch or into an open workspace. A
// finish that de-parented its children (ChildrenDeparent) leaves such a
// landing behind on purpose: it is never silently moved to the main branch,
// which could carry abandoned work there, so the landing is refused until the
// workspace is retargeted (SetParent) or its target reopened.
func refuseFinishedLandingTarget(ctx context.Context, q rowQuerier, id WorkspaceID) error {
	var (
		target       sql.NullString
		dir, name    sql.NullString
		targetClosed sql.NullBool
	)
	err := q.QueryRowContext(ctx, `SELECT target.id, target.dir, target.name, target.closed FROM workspaces
		LEFT JOIN workspaces AS target ON target.id = `+landsIntoColumn+`
		WHERE workspaces.id = ?`, id).Scan(&target, &dir, &name, &targetClosed)
	if errors.Is(err, sql.ErrNoRows) {
		return fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
	}
	if err != nil {
		return err
	}
	if !target.Valid || !targetClosed.Bool {
		return nil
	}
	return &ParentNotOpenError{Parent: FamilyRef{ID: WorkspaceID(target.String), Dir: dir.String, Name: name.String}, State: ParentFinished}
}

// RequireOpenLandingTarget answers refuseFinishedLandingTarget's refusal for
// ID's landing: the read a merge request makes BEFORE work it could not undo
// (held prompts flushed into the session). The request's own transaction
// checks again, which is the guarantee.
func (s *store) RequireOpenLandingTarget(ctx context.Context, id WorkspaceID) error {
	return s.familyRead(ctx, "daemon.wsm.require_open_landing_target", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		return refuseFinishedLandingTarget(ctx, s.q(ctx), id)
	})
}

// closingSQL is the SQL spelling of MergeSource.Closes over every merge in
// the queue, in any state: whether one of them closes the workspace once it
// lands. Its placeholders are, in order: the workspace, the own-branch kind,
// the workspace kind, the workspace, the own-branch kind, the workspace
// (closingArgs).
// TestClosingSQLAgreesWithMergeSourceCloses holds the two spellings together.
const closingSQL = `SELECT EXISTS (SELECT 1 FROM merge_queue q LEFT JOIN workspaces r ON r.id = q.workspace_id WHERE
		(q.workspace_id = ? AND q.source_kind = ? AND q.source_keep_open = 0)
		OR (q.source_kind = ? AND q.source_workspace = ?)
		OR (q.source_kind = ? AND r.landing_close_after = ?))`

// closingArgs binds closingSQL for workspace ID.
func closingArgs(id WorkspaceID) []any {
	return []any{id, int(MergeSourceOwnBranch), int(MergeSourceWorkspace), id, int(MergeSourceOwnBranch), id}
}

// isClosing reports whether a merge in the queue, in any state, closes ID
// once it lands.
func isClosing(ctx context.Context, q rowQuerier, id WorkspaceID) (bool, error) {
	var closing bool
	err := q.QueryRowContext(ctx, closingSQL, closingArgs(id)...).Scan(&closing)
	return closing, err
}

// requireOpenParent answers ParentNotOpenError when PARENT is backlogged,
// closed, or closing, nil when it is open. An unknown
// parent is ErrNotFound.
func requireOpenParent(ctx context.Context, q rowQuerier, parent WorkspaceID) error {
	var (
		ref                = FamilyRef{ID: parent}
		closed, backlogged bool
	)
	err := q.QueryRowContext(ctx, `SELECT w.dir, w.name, w.closed, w.backlogged FROM workspaces w WHERE w.id = ?`, parent).
		Scan(&ref.Dir, &ref.Name, &closed, &backlogged)
	if errors.Is(err, sql.ErrNoRows) {
		return fmt.Errorf("wsm: parent %s: %w", parent, ErrNotFound)
	}
	if err != nil {
		return err
	}
	switch {
	case closed:
		return &ParentNotOpenError{Parent: ref, State: ParentFinished}
	case backlogged:
		return &ParentNotOpenError{Parent: ref, State: ParentBacklogged}
	}
	closing, err := isClosing(ctx, q, parent)
	if err != nil {
		return err
	}
	if closing {
		return &ParentNotOpenError{Parent: ref, State: ParentFinishing}
	}
	return nil
}

// requireOpenParentOf answers requireOpenParent for ID's own read parent
// (readParentColumn), nil for a top-level workspace: a member filed in a
// space has the space's lead above it, which is no parent to keep open.
func requireOpenParentOf(ctx context.Context, tx *sql.Tx, id WorkspaceID) error {
	var parent sql.NullString
	if err := scanWorkspaceRow(ctx, tx, id, readParentColumn, &parent); err != nil {
		return err
	}
	if !parent.Valid {
		return nil
	}
	return requireOpenParent(ctx, tx, WorkspaceID(parent.String))
}

// RequireOpenParent answers ParentNotOpenError when PARENT is not open, nil
// when it is: the read a verb makes BEFORE work it could not undo (a worktree
// materialized for a child, a session brought up for a re-open). The write
// checks again in its own transaction, which is the guarantee; this read only
// spares the work.
func (s *store) RequireOpenParent(ctx context.Context, parent WorkspaceID) error {
	return s.familyRead(ctx, "daemon.wsm.require_open_parent", dlog.Context{"parent": string(parent)}, func(ctx context.Context) error {
		return requireOpenParent(ctx, s.q(ctx), parent)
	})
}

// RequireNoOpenChildren answers HasOpenChildrenError for the first of IDS
// with an open descendant, nil when none has: the read a verb makes BEFORE
// work it could not undo (a merge's held prompts flushed into the session).
// The write checks again in its own transaction, which is the guarantee.
func (s *store) RequireNoOpenChildren(ctx context.Context, ids ...WorkspaceID) error {
	return s.familyRead(ctx, "daemon.wsm.require_no_open_children", dlog.Context{"workspaces": len(ids)}, func(ctx context.Context) error {
		for _, id := range ids {
			if err := refuseOpenChildren(ctx, s.q(ctx), id); err != nil {
				return err
			}
		}
		return nil
	})
}

// familyRead runs a family rule's read ahead of a write. The rule refusing is
// an ANSWER, handed back to the caller to state at its own level; only a read
// that failed is a failure, and read records it.
func (s *store) familyRead(ctx context.Context, op string, fields dlog.Context, rule func(context.Context) error) error {
	var refusal error
	err := s.read(ctx, op, fields, func(ctx context.Context) error {
		err := rule(ctx)
		if IsFamilyRefusal(err) {
			refusal = err
			return nil
		}
		return err
	})
	if err != nil {
		return err
	}
	return refusal
}

// LandingCloses answers what a merge of this source closes once it lands,
// REQUESTER being the workspace whose queue entry it is and EFFECTS the
// requester's own landing effects (nil for none):
//
//   - CLOSES, the workspace the source itself concludes: the requester for an
//     own-branch merge that does not keep it open and for a branch already
//     merged upstream, the other workspace for a workspace source, none for a
//     named branch;
//   - ALSO, the other workspace a one-shot was created to close once it lands
//     (LandingEffects.CloseAfter), which its own-branch merge closes as well.
//
// The merge run reads its subject's closes from here, so the family rules and
// the landing can never disagree about what a merge closes.
func (m MergeSource) LandingCloses(requester WorkspaceID, effects *LandingEffects) (closes, also WorkspaceID) {
	switch m.Kind {
	case MergeSourceOwnBranch:
		if !m.KeepOpen {
			closes = requester
		}
		if effects != nil {
			also = effects.CloseAfter
		}
	case MergeSourceWorkspace:
		closes = m.Workspace
	}
	return closes, also
}

// Closes answers every workspace a merge of this source closes once it lands:
// LandingCloses's two, each once, none empty. closingSQL is its SQL spelling.
func (m MergeSource) Closes(requester WorkspaceID, effects *LandingEffects) []WorkspaceID {
	closes, also := m.LandingCloses(requester, effects)
	var out []WorkspaceID
	for _, ws := range []WorkspaceID{closes, also} {
		if ws != "" && !slices.Contains(out, ws) {
			out = append(out, ws)
		}
	}
	return out
}

// landingEffectsOf answers workspace ID's landing effects, nil for none. An
// unknown workspace is ErrNotFound.
func landingEffectsOf(ctx context.Context, tx *sql.Tx, id WorkspaceID) (*LandingEffects, error) {
	ws, err := scanWorkspace(tx.QueryRowContext(ctx, `SELECT `+workspaceColumns+` FROM workspaces WHERE id = ?`, id))
	if errors.Is(err, sql.ErrNoRows) {
		return nil, fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
	}
	if err != nil {
		return nil, err
	}
	return ws.Effects, nil
}
