// Package rosterwalk is THE ONE WALK over the rows of a frontend.v1.RosterPush's
// streams. A child workspace's row nests under its parent's in the open
// rows' own type (RosterOpenRow.children), so a reader
// that hand-rolls its own loop can miss every child while the others see
// them -- the merge-queue verb once refused a child's own merge that way.
// Every Go reader of the roster, in every module, walks through here.
package rosterwalk

import (
	frontendv1 "agentrepl/proto/frontend/v1"
)

// FlattenOpen lists every open row of a region depth-first, each row before
// its nested family (OpenFamily). It is the Open section's drawn order, and
// so the tab bar's.
func FlattenOpen(rows []*frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, row := range rows {
		out = append(out, row)
		out = append(out, FlattenOpen(OpenFamily(row))...)
	}
	return out
}

// OpenFamily lists ROW's open children in drawn order: its own-repository
// children, then each repository block's rows, block by block
// (frontend.v1.RosterOpenRow.repository_blocks). A reader that took only
// `children` would miss every child of another repository.
func OpenFamily(row *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	out := append([]*frontendv1.RosterOpenRow(nil), row.GetChildren()...)
	for _, block := range row.GetRepositoryBlocks() {
		out = append(out, block.GetRows()...)
	}
	return out
}

// OpenRows lists every open row of the roster in the Open section's walk --
// repository by repository, each repository's lead (its space's header)
// before its members, every row before its family. It is the tab bar's
// order, folded tabs and untabbed headers included.
func OpenRows(roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterOpenRow {
	return FlattenOpen(roster.GetRepository().GetSpaces())
}

// Members lists SPACE's members, workspace rows and member spaces' headers
// alike, in drawn order. It is the one read of a space's children list, so
// MemberRows and MemberSpaces and every caller that needs both kinds in their
// drawn order share it.
func Members(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	return space.GetChildren()
}

// MemberRows lists SPACE's members that are workspace rows, not a space's
// header, in drawn order: a repository's rows in no subsection, a
// subsection's rows.
func MemberRows(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, child := range Members(space) {
		if child.GetSpace() == nil {
			out = append(out, child)
		}
	}
	return out
}

// MemberSpaces lists SPACE's members that are a space's header (a
// subsection, the one-shots, the merge queue), in drawn order.
func MemberSpaces(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, child := range Members(space) {
		if child.GetSpace() != nil {
			out = append(out, child)
		}
	}
	return out
}

// MemberSubsections lists SPACE's members that are a subsection's header,
// in drawn order: MemberSpaces without the spaces every repository draws of
// itself (the one-shots, the merge queue).
func MemberSubsections(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, child := range MemberSpaces(space) {
		if child.GetSpace().GetSubsection() != nil {
			out = append(out, child)
		}
	}
	return out
}

// WorkspaceRows lists every row of ROWS' walk (FlattenOpen) that is a
// workspace's own row, no space's header among them.
func WorkspaceRows(rows []*frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, row := range FlattenOpen(rows) {
		if row.GetSpace() == nil {
			out = append(out, row)
		}
	}
	return out
}

// BacklogRows lists every row of the backlog, flattened.
func BacklogRows(roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterRow {
	var out []*frontendv1.RosterRow
	for _, backlog := range roster.GetBacklog().GetBacklogRows().GetRows() {
		out = append(out, backlog.GetRow())
	}
	return out
}

// ClosedRows lists every row of the closed stream's snapshot
// (frontend.v1.RosterPush.closed).
func ClosedRows(closed *frontendv1.RosterFinishedRows) []*frontendv1.RosterRow {
	var out []*frontendv1.RosterRow
	for _, row := range closed.GetRows() {
		out = append(out, row.GetRow())
	}
	return out
}

// AllRows lists every row a push's streams carry -- the workspaces stream's
// Open section walk and backlog, then the closed stream. Each
// workspace appears once. A MERGED WORKSPACE IS IN NO STREAM
// (agentrepl.v1.ListMergedWorkspaces pages its row), so none is listed. The
// push must hold every stream: a subscription's first push does, and so does
// every value the daemon's topic carries; a later wire push leaves out the
// streams it did not change.
func AllRows(push *frontendv1.RosterPush) []*frontendv1.RosterRow {
	var out []*frontendv1.RosterRow
	for _, open := range OpenRows(push.GetWorkspaces()) {
		out = append(out, open.GetRow())
	}
	out = append(out, BacklogRows(push.GetWorkspaces())...)
	return append(out, ClosedRows(push.GetFinished())...)
}

// FindOpen answers the open row of workspace ID among ROWS and their
// families, at any depth, nil when none is drawn.
func FindOpen(rows []*frontendv1.RosterOpenRow, id string) *frontendv1.RosterOpenRow {
	for _, row := range FlattenOpen(rows) {
		if RowID(row.GetRow()) == id {
			return row
		}
	}
	return nil
}

// SpaceHolds reports whether workspace ID stands in SPACE: it is the row
// itself (the space's lead) or a row of its family at any depth, its
// repository blocks' rows included. It is THE ONE reading of "inside a
// space" for the number keys' narrowing, at the select and at the roster's
// numbering alike.
func SpaceHolds(space *frontendv1.RosterOpenRow, id string) bool {
	return RowID(space.GetRow()) == id || FindOpen(OpenFamily(space), id) != nil
}
