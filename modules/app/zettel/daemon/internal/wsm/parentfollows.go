package wsm

import "fmt"

// A PARENT FOLLOWS ONLY THE CHILDREN AN AGENT PUT UNDER IT (owner rulings B17,
// B28, B32 and 2026-12-04). Whether a workspace's parent follows it -- is given
// its one update (ParentFollowedEvents) and the derived-workspace notices
// (internal/workspacenotice) -- is one stored fact of the parent edge,
// workspaces.parent_follows, written in the same statement as parent_id
// (writeParent, and the register INSERT), so a parent edge whose following
// nobody decided cannot be written:
//
//   - FOLLOWED: an agent's create put the child there, whichever agent asked
//     (RegisterFacts.RequestedBy), or an agent adopted the workspace under
//     itself (Retarget.Asker naming the new parent).
//   - QUIET: the user made the workspace there or moved it there, or an agent
//     filed it under another workspace. A quiet child tells its parent
//     nothing unless the parent subscribed by hand.
//
// MEMBERSHIP IS NOT FOLLOWING. Drawing, the footer's children panel and the
// close rule's open-children blocker read parent_id alone: a quiet child is
// still its parent's child.
//
// A WORKSPACE WITH NO PARENT FOLLOWS NOTHING. parentFollowsDDL's trigger clears
// the fact whenever parent_id goes NULL, the forgotten parent's ON DELETE SET
// NULL included, so a row never holds following without a parent; reading one
// is corruption (scanWorkspace).

// parentFollowsDDL is the layout-239 addition: the parent edge's following.
// Existing agent-made children keep today's behavior (followed where an agent
// asked for the create); every other child is quiet.
//
// IT IS ADDITIVE: the previous build's writes name none of it. A child it
// creates or moves during a handover takes the default (quiet) or keeps its
// fact, until this build next writes its parent.
const parentFollowsDDL = `
ALTER TABLE workspaces ADD COLUMN parent_follows INTEGER NOT NULL DEFAULT 0;
UPDATE workspaces SET parent_follows = 1 WHERE parent_id IS NOT NULL AND requested_by IS NOT NULL;
CREATE TRIGGER workspaces_parentless_follows_nothing AFTER UPDATE OF parent_id ON workspaces
WHEN NEW.parent_id IS NULL AND NEW.parent_follows != 0
BEGIN
  UPDATE workspaces SET parent_follows = 0 WHERE id = NEW.id;
END;
`

// ParentEdge is a workspace's recorded parent and whether that parent follows
// it. The zero value is a top-level workspace.
type ParentEdge struct {
	// Parent is the recorded parent, nil for a top-level workspace.
	Parent *WorkspaceID
	// Follows is whether Parent follows the workspace. Never set without a
	// Parent.
	Follows bool
}

// TopLevel is the edge of a workspace with no parent.
var TopLevel = ParentEdge{}

// check fails a following with no parent, which no write may store.
func (e ParentEdge) check(id WorkspaceID) error {
	if e.Follows && e.Parent == nil {
		return fmt.Errorf("wsm: workspace %s: a parent edge that follows with no parent", id)
	}
	return nil
}

// createdEdge is the edge a create records: followed when an agent asked for
// the create (REQUESTEDBY), quiet when the user did.
func createdEdge(parent, requestedBy *WorkspaceID) ParentEdge {
	return ParentEdge{Parent: parent, Follows: parent != nil && requestedBy != nil}
}

// movedEdge is the edge a retarget to PARENT records: followed only when the
// asking agent (ASKER, nil for the user) adopts the workspace under itself.
func movedEdge(parent, asker *WorkspaceID) ParentEdge {
	return ParentEdge{Parent: parent, Follows: parent != nil && asker != nil && *asker == *parent}
}
