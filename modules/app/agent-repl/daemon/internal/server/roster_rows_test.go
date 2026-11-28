package server

import (
	"slices"
	"testing"

	"google.golang.org/protobuf/proto"

	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
	"agentrepl/protohelpers/rosterwalk"
)

// rowNamed is a whole roster row for workspace ID carrying NAME.
func rowNamed(id, name string) *frontendv1.RosterRow {
	return &frontendv1.RosterRow{
		Workspace: &frontendv1.RosterRowWorkspace{Workspace: &workspacev1.WorkspaceRef{Id: id}},
		Name:      &frontendv1.RosterRowName{Text: name},
	}
}

// openNode is an open row of ROW with tab NUMBER.
func openNode(row *frontendv1.RosterRow, number uint32) *frontendv1.RosterOpenRow {
	return &frontendv1.RosterOpenRow{
		Row: row,
		Tab: &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Numbered{Numbered: &frontendv1.RosterOpenRowTabNumbered{Number: number}}},
	}
}

// rosterOf is a joined push at REVISION whose open section holds NODES in one
// repository section, every other stream the shared ones.
func rosterOf(revision uint64, nodes ...*frontendv1.RosterOpenRow) *frontendv1.RosterPush {
	push := wholePush(revision)
	push.Workspaces = &frontendv1.WorkspaceRoster{
		Repository: &frontendv1.RosterRepositoryView{Sections: []*frontendv1.RosterRepoSection{{Entries: rosterwalk.RowEntries(nodes)}}},
	}
	return push
}

func rowIDs(rows []*frontendv1.RosterRow) []string {
	var out []string
	for _, r := range rows {
		out = append(out, rosterwalk.RowID(r))
	}
	return out
}

func baseOf(t *testing.T, push *frontendv1.RosterPush) uint64 {
	t.Helper()
	change, ok := push.GetBasis().(*frontendv1.RosterPush_Change)
	if !ok {
		t.Fatalf("the push at revision %d is not a change: %v", push.GetRevision(), push.GetBasis())
	}
	return change.Change.GetBaseRevision()
}

func TestRosterRowsTheFirstFrameIsWholeWithTheTreeCutToIdentities(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	push := rosterOf(1, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B"), 2))

	// Act
	frame := sent.unsent(push)

	// Assert
	if _, ok := frame.GetBasis().(*frontendv1.RosterPush_Whole); !ok {
		t.Fatalf("the first frame's basis = %v, want whole", frame.GetBasis())
	}
	if got := rowIDs(frame.Rows); !slices.Equal(got, []string{"a", "b"}) {
		t.Errorf("rows = %v, want every row in tree order", got)
	}
	for _, r := range rosterwalk.Rows(frame.Workspaces) {
		if r.Name != nil {
			t.Errorf("tree row %s carries content", rosterwalk.RowID(r))
		}
	}
	if got := carried(frame); !slices.Equal(got, everyStream) {
		t.Errorf("carried %v, want every stream", got)
	}
}

func TestRosterRowsAChangeToOneRowCarriesThatRowAlone(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	first := rosterOf(1, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B"), 2))
	sent.unsent(first)
	second := rosterOf(2, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B renamed"), 2))
	second.MergeQueue, second.RecentlyMerged, second.Closed = first.MergeQueue, first.RecentlyMerged, first.Closed

	// Act
	frame := sent.unsent(second)

	// Assert
	if got := rowIDs(frame.Rows); !slices.Equal(got, []string{"b"}) {
		t.Errorf("rows = %v, want only b", got)
	}
	if frame.Workspaces != nil {
		t.Errorf("a row-only change resent the tree: %v", frame.Workspaces)
	}
	if base := baseOf(t, frame); base != 1 {
		t.Errorf("base revision = %d, want 1", base)
	}
	if got := carried(frame); len(got) != 0 {
		t.Errorf("streams carried %v, want none", got)
	}
}

func TestRosterRowsAStructureChangeCarriesTheTreeAndNoUnchangedRow(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	first := rosterOf(1, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B"), 2))
	sent.unsent(first)
	second := rosterOf(2, openNode(rowNamed("b", "B"), 1), openNode(rowNamed("a", "A"), 2))
	second.MergeQueue, second.RecentlyMerged, second.Closed = first.MergeQueue, first.RecentlyMerged, first.Closed

	// Act
	frame := sent.unsent(second)

	// Assert
	if frame.Workspaces == nil {
		t.Fatalf("a reorder carried no tree")
	}
	if got := rowIDs(rosterwalk.Rows(frame.Workspaces)); !slices.Equal(got, []string{"b", "a"}) {
		t.Errorf("tree order = %v, want b then a", got)
	}
	if len(frame.Rows) != 0 {
		t.Errorf("a reorder resent rows %v", rowIDs(frame.Rows))
	}
}

func TestRosterRowsANewRowRidesBesideTheTreeThatListsIt(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	first := rosterOf(1, openNode(rowNamed("a", "A"), 1))
	sent.unsent(first)
	second := rosterOf(2, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("c", "C"), 2))

	// Act
	frame := sent.unsent(second)

	// Assert
	if frame.Workspaces == nil || !slices.Equal(rowIDs(frame.Rows), []string{"c"}) {
		t.Fatalf("frame tree %v rows %v, want the grown tree and row c alone", frame.Workspaces, rowIDs(frame.Rows))
	}
}

func TestRosterRowsARemovedRowIsDroppedWithItsNodeAndNeverNamed(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	first := rosterOf(1, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B"), 2))
	sent.unsent(first)
	second := rosterOf(2, openNode(rowNamed("a", "A"), 1))

	// Act
	frame := sent.unsent(second)

	// Assert
	if frame.Workspaces == nil || len(frame.Rows) != 0 {
		t.Fatalf("frame tree %v rows %v, want the shrunk tree and no row", frame.Workspaces, rowIDs(frame.Rows))
	}
}

func TestRosterRowsAnUnchangedRosterCarriesNeitherTreeNorRows(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	first := rosterOf(1, openNode(rowNamed("a", "A"), 1))
	sent.unsent(first)

	// Act
	frame := sent.unsent(rosterOf(2, openNode(rowNamed("a", "A"), 1)))

	// Assert
	if frame.Workspaces != nil || len(frame.Rows) != 0 {
		t.Fatalf("frame tree %v rows %v, want neither", frame.Workspaces, rowIDs(frame.Rows))
	}
}

func TestRosterRowsEachChangeIsBasedOnTheRevisionLastSentNotLastResolved(t *testing.T) {
	// Arrange: the subscription is never sent revision 2 (the topic coalesced it).
	sent := &rosterStreams{}
	sent.unsent(rosterOf(1, openNode(rowNamed("a", "A"), 1)))
	third := rosterOf(3, openNode(rowNamed("a", "A3"), 1))

	// Act
	frame := sent.unsent(third)
	next := sent.unsent(rosterOf(4, openNode(rowNamed("a", "A4"), 1)))

	// Assert
	if base := baseOf(t, frame); base != 1 {
		t.Errorf("after a skipped revision the base = %d, want the last sent, 1", base)
	}
	if base := baseOf(t, next); base != 3 {
		t.Errorf("the next base = %d, want 3", base)
	}
}

func TestRosterRowsAWireFrameFoldsBackToTheTopicRoster(t *testing.T) {
	// Arrange
	sent := &rosterStreams{}
	first := rosterOf(1, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B"), 2))
	second := rosterOf(2, openNode(rowNamed("a", "A"), 1), openNode(rowNamed("b", "B2"), 2))
	second.MergeQueue, second.RecentlyMerged, second.Closed = first.MergeQueue, first.RecentlyMerged, first.Closed

	// Act: fold both frames the way every Go reader does.
	held, err := rosterwalk.Hold(nil, sent.unsent(first))
	if err != nil {
		t.Fatal(err)
	}
	held, err = rosterwalk.Hold(held, sent.unsent(second))
	if err != nil {
		t.Fatal(err)
	}

	// Assert
	if !proto.Equal(held.Workspaces, second.Workspaces) {
		t.Fatalf("the folded roster differs from the topic's:\n%v\n%v", held.Workspaces, second.Workspaces)
	}
}
