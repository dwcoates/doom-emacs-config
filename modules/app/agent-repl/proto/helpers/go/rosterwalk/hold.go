package rosterwalk

import (
	"errors"
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"
)

// ErrGap is the error Hold answers for a change it cannot apply: its base
// revision is not the held roster's revision, or no roster is held at all. A
// reader that gets it reopens the stream, whose first push is whole
// (frontend.v1.RosterPush).
var ErrGap = errors.New("a roster change does not apply to the roster held")

// Hold answers the roster HELD with the wire PUSH applied, in its JOINED form:
// every open and backlogged row of the workspaces tree carries its whole
// content, and the answer carries neither a basis nor `rows`. It is the ONE
// place a Go reader of the roster stream folds a push into what it holds.
//
//   - A WHOLE push replaces everything: it must carry every stream, and every
//     tree row must have its content in `rows`.
//   - A CHANGE push applies only to the roster held at its base revision, or
//     it is an ErrGap. Each stream it carries replaces the one held, every
//     stream it leaves out is kept as held, and each row it carries replaces
//     the content held for its identity.
//
// HELD is not changed, so a value taken from an earlier push stays as it was.
// A nil HELD holds nothing yet. A push with no basis, a whole push missing a
// stream or a row, and a change naming a row no tree holds are breaches, each
// an error naming it, never a partial fold.
func Hold(held, push *frontendv1.RosterPush) (*frontendv1.RosterPush, error) {
	switch basis := push.GetBasis().(type) {
	case *frontendv1.RosterPush_Whole:
		return holdWhole(push)
	case *frontendv1.RosterPush_Change:
		if held.GetWorkspaces() == nil || held.GetRevision() != basis.Change.GetBaseRevision() {
			return nil, fmt.Errorf("%w: the change at revision %d applies to revision %d, and the roster held is %s",
				ErrGap, push.GetRevision(), basis.Change.GetBaseRevision(), heldRevision(held))
		}
		return holdChange(held, push)
	default:
		return nil, fmt.Errorf("the roster push at revision %d has no basis", push.GetRevision())
	}
}

func heldRevision(held *frontendv1.RosterPush) string {
	if held.GetWorkspaces() == nil {
		return "nothing"
	}
	return fmt.Sprintf("revision %d", held.GetRevision())
}

func holdWhole(push *frontendv1.RosterPush) (*frontendv1.RosterPush, error) {
	if push.Workspaces == nil || push.MergeQueue == nil || push.RecentlyMerged == nil || push.Closed == nil {
		return nil, fmt.Errorf("the whole roster push at revision %d leaves a stream unset", push.GetRevision())
	}
	tree, err := Join(push.Workspaces, RowsByID(push.GetRows()))
	if err != nil {
		return nil, fmt.Errorf("the whole roster push at revision %d: %w", push.GetRevision(), err)
	}
	return &frontendv1.RosterPush{
		Revision:       push.GetRevision(),
		Workspaces:     tree,
		MergeQueue:     push.MergeQueue,
		RecentlyMerged: push.RecentlyMerged,
		Closed:         push.Closed,
	}, nil
}

func holdChange(held, push *frontendv1.RosterPush) (*frontendv1.RosterPush, error) {
	out := &frontendv1.RosterPush{
		Revision:       push.GetRevision(),
		Workspaces:     held.GetWorkspaces(),
		MergeQueue:     held.GetMergeQueue(),
		RecentlyMerged: held.GetRecentlyMerged(),
		Closed:         held.GetClosed(),
	}
	if q := push.GetMergeQueue(); q != nil {
		out.MergeQueue = q
	}
	if m := push.GetRecentlyMerged(); m != nil {
		out.RecentlyMerged = m
	}
	if c := push.GetClosed(); c != nil {
		out.Closed = c
	}
	changed := RowsByID(push.GetRows())
	tree := push.GetWorkspaces()
	if tree == nil {
		tree = StripRows(held.GetWorkspaces())
	}
	rows := RowsByID(Rows(held.GetWorkspaces()))
	for id, row := range changed {
		rows[id] = row
	}
	if err := requireInTree(changed, tree); err != nil {
		return nil, fmt.Errorf("the roster change at revision %d: %w", push.GetRevision(), err)
	}
	joined, err := Join(tree, rows)
	if err != nil {
		return nil, fmt.Errorf("the roster change at revision %d: %w", push.GetRevision(), err)
	}
	out.Workspaces = joined
	return out, nil
}

// requireInTree fails when CHANGED carries content for a workspace the tree
// does not list: a row is named only while its node stands.
func requireInTree(changed map[string]*frontendv1.RosterRow, tree *frontendv1.WorkspaceRoster) error {
	listed := RowsByID(Rows(tree))
	for id := range changed {
		if _, ok := listed[id]; !ok {
			return fmt.Errorf("it carries a row for workspace %s, which its tree does not list", id)
		}
	}
	return nil
}
