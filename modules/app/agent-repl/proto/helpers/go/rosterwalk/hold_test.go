package rosterwalk

import (
	"errors"
	"slices"
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"

	frontendv1 "agentrepl/proto/frontend/v1"
)

// named is a whole row for id carrying a display name, so a test tells one
// version of a row's content from another.
func named(id, name string) *frontendv1.RosterRow {
	r := row(id)
	r.Name = &frontendv1.RosterRowName{Text: name}
	return r
}

// openNamed is an open row of a whole row for id with name, and a tab.
func openNamed(id, name string, children ...*frontendv1.RosterOpenRow) *frontendv1.RosterOpenRow {
	return &frontendv1.RosterOpenRow{
		Row:      named(id, name),
		Tab:      &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Folded{Folded: &frontendv1.RosterOpenRowTabFolded{}}},
		Children: children,
	}
}

// tree is a workspaces tree: one repository section holding ROWS as top-level
// rows and one subsection holding SUB, and a backlog of BACKLOG.
func tree(rows []*frontendv1.RosterOpenRow, sub []*frontendv1.RosterOpenRow, backlog ...*frontendv1.RosterBacklogRow) *frontendv1.WorkspaceRoster {
	entries := RowEntries(rows)
	if len(sub) > 0 {
		entries = append(entries, &frontendv1.RosterRepoEntry{Entry: &frontendv1.RosterRepoEntry_Subsection{
			Subsection: &frontendv1.RosterSubsection{OpenRows: &frontendv1.RosterOpenRows{Rows: sub}},
		}})
	}
	return &frontendv1.WorkspaceRoster{
		Repository: &frontendv1.RosterRepositoryView{Sections: []*frontendv1.RosterRepoSection{{Entries: entries}}},
		Backlog:    &frontendv1.RosterBacklogSection{BacklogRows: &frontendv1.RosterBacklogRows{Rows: backlog}},
		Current:    &frontendv1.RosterCurrentWorkspace{},
	}
}

func queueStreams(push *frontendv1.RosterPush) *frontendv1.RosterPush {
	push.MergeQueue = &frontendv1.RosterMergeQueueSection{}
	push.RecentlyMerged = &frontendv1.RosterMergedSection{}
	push.Closed = &frontendv1.RosterClosedRows{}
	return push
}

func sampleTree() *frontendv1.WorkspaceRoster {
	return tree(
		[]*frontendv1.RosterOpenRow{openNamed("a", "A", openNamed("a1", "A1")), openNamed("b", "B")},
		[]*frontendv1.RosterOpenRow{openNamed("s", "S")},
		&frontendv1.RosterBacklogRow{Row: named("k", "K"), Children: []*frontendv1.RosterBacklogRow{{Row: named("k1", "K1")}}},
	)
}

func TestSplitReducesEveryRowToItsIdentityAndKeepsTheContentInTreeOrder(t *testing.T) {
	// Arrange
	whole := sampleTree()

	// Act
	stripped, rows := Split(whole)

	// Assert
	if got, want := ids(rows), []string{"a", "a1", "b", "s", "k", "k1"}; !slices.Equal(got, want) {
		t.Fatalf("Split rows = %v, want %v", got, want)
	}
	for _, r := range Rows(stripped) {
		if r.Name != nil {
			t.Errorf("a stripped row %s still carries its name", RowID(r))
		}
		if RowID(r) == "" {
			t.Errorf("a stripped row lost its identity: %v", r)
		}
	}
	if whole.GetRepository().GetSections()[0].GetEntries()[0].GetRow().GetRow().Name == nil {
		t.Errorf("Split changed the tree it was given")
	}
	if stripped.GetCurrent() != whole.GetCurrent() {
		t.Errorf("Split copied a part of the tree it does not reduce")
	}
}

func TestJoinRestoresTheTreeSplitReduced(t *testing.T) {
	// Arrange
	whole := sampleTree()
	stripped, rows := Split(whole)

	// Act
	joined, err := Join(stripped, RowsByID(rows))

	// Assert
	if err != nil {
		t.Fatalf("Join: %v", err)
	}
	if !proto.Equal(joined, whole) {
		t.Fatalf("Join(Split(tree)) != tree:\n%v\n%v", joined, whole)
	}
}

func TestJoinRefusesATreeWithARowNoContentCarries(t *testing.T) {
	// Arrange
	stripped, rows := Split(sampleTree())
	byID := RowsByID(rows)
	delete(byID, "b")

	// Act
	joined, err := Join(stripped, byID)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "b") {
		t.Fatalf("Join = %v, %v; want an error naming workspace b", joined, err)
	}
	if joined != nil {
		t.Errorf("Join answered a partly joined tree: %v", joined)
	}
}

func wholePush(revision uint64, whole *frontendv1.WorkspaceRoster) *frontendv1.RosterPush {
	stripped, rows := Split(whole)
	return queueStreams(&frontendv1.RosterPush{
		Revision:   revision,
		Workspaces: stripped,
		Rows:       rows,
		Basis:      &frontendv1.RosterPush_Whole{Whole: &frontendv1.RosterPushWhole{}},
	})
}

func changePush(revision, base uint64) *frontendv1.RosterPush {
	return &frontendv1.RosterPush{
		Revision: revision,
		Basis:    &frontendv1.RosterPush_Change{Change: &frontendv1.RosterPushChange{BaseRevision: base}},
	}
}

func nameOf(push *frontendv1.RosterPush, id string) string {
	return RowsByID(Rows(push.GetWorkspaces()))[id].GetName().GetText()
}

func TestHoldAWholePushJoinsItsRows(t *testing.T) {
	// Arrange
	push := wholePush(3, sampleTree())

	// Act
	held, err := Hold(nil, push)

	// Assert
	if err != nil {
		t.Fatalf("Hold: %v", err)
	}
	if held.Revision != 3 || held.Basis != nil || len(held.Rows) != 0 {
		t.Errorf("Hold kept the wire form: revision %d basis %v rows %d", held.Revision, held.Basis, len(held.Rows))
	}
	if !proto.Equal(held.Workspaces, sampleTree()) {
		t.Errorf("Hold did not join the whole tree: %v", held.Workspaces)
	}
}

func TestHoldAWholePushMissingAStreamIsABreach(t *testing.T) {
	// Arrange
	push := wholePush(3, sampleTree())
	push.Closed = nil

	// Act
	_, err := Hold(nil, push)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "unset") {
		t.Fatalf("Hold err = %v, want a refusal naming the unset stream", err)
	}
}

func TestHoldAWholePushMissingARowIsABreach(t *testing.T) {
	// Arrange
	push := wholePush(3, sampleTree())
	push.Rows = push.Rows[1:]

	// Act
	_, err := Hold(nil, push)

	// Assert
	if err == nil || errors.Is(err, ErrGap) {
		t.Fatalf("Hold err = %v, want a refusal naming the row, not a gap", err)
	}
}

func TestHoldARowOnlyChangeReplacesOnlyThatRow(t *testing.T) {
	// Arrange
	held, err := Hold(nil, wholePush(3, sampleTree()))
	if err != nil {
		t.Fatal(err)
	}
	change := changePush(4, 3)
	change.Rows = []*frontendv1.RosterRow{named("a1", "A1 renamed")}

	// Act
	next, err := Hold(held, change)

	// Assert
	if err != nil {
		t.Fatalf("Hold: %v", err)
	}
	if next.Revision != 4 {
		t.Errorf("revision = %d, want 4", next.Revision)
	}
	if got := nameOf(next, "a1"); got != "A1 renamed" {
		t.Errorf("a1 = %q, want the changed content", got)
	}
	for id, want := range map[string]string{"a": "A", "b": "B", "s": "S", "k": "K", "k1": "K1"} {
		if got := nameOf(next, id); got != want {
			t.Errorf("%s = %q, want %q (unchanged)", id, got, want)
		}
	}
	if nameOf(held, "a1") != "A1" {
		t.Errorf("Hold changed the roster it was given")
	}
	if next.MergeQueue != held.MergeQueue || next.Closed != held.Closed {
		t.Errorf("a stream the change left out was not kept as held")
	}
}

func TestHoldAStructureChangeTakesTheNewTreeAndKeepsTheRowsItDoesNotCarry(t *testing.T) {
	// Arrange
	held, err := Hold(nil, wholePush(3, sampleTree()))
	if err != nil {
		t.Fatal(err)
	}
	reordered := tree(
		[]*frontendv1.RosterOpenRow{openNamed("b", "B"), openNamed("n", "N")},
		nil,
	)
	stripped, _ := Split(reordered)
	change := changePush(4, 3)
	change.Workspaces = stripped
	change.Rows = []*frontendv1.RosterRow{named("n", "N")}

	// Act
	next, err := Hold(held, change)

	// Assert
	if err != nil {
		t.Fatalf("Hold: %v", err)
	}
	if got, want := ids(Rows(next.Workspaces)), []string{"b", "n"}; !slices.Equal(got, want) {
		t.Errorf("tree rows = %v, want %v", got, want)
	}
	if nameOf(next, "b") != "B" || nameOf(next, "n") != "N" {
		t.Errorf("rows were not joined: b=%q n=%q", nameOf(next, "b"), nameOf(next, "n"))
	}
}

func TestHoldAChangeWhoseBaseIsNotTheHeldRevisionIsAGap(t *testing.T) {
	// Arrange
	held, err := Hold(nil, wholePush(3, sampleTree()))
	if err != nil {
		t.Fatal(err)
	}
	cases := []struct {
		name string
		held *frontendv1.RosterPush
		push *frontendv1.RosterPush
	}{
		{"an older base", held, changePush(6, 2)},
		{"a base the held roster has not reached", held, changePush(6, 5)},
		{"nothing held", nil, changePush(4, 3)},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := Hold(tc.held, tc.push)

			// Assert
			if !errors.Is(err, ErrGap) || got != nil {
				t.Fatalf("Hold = %v, %v; want ErrGap and nothing", got, err)
			}
		})
	}
}

func TestHoldAChangeNamingARowTheTreeDoesNotListIsABreach(t *testing.T) {
	// Arrange
	held, err := Hold(nil, wholePush(3, sampleTree()))
	if err != nil {
		t.Fatal(err)
	}
	change := changePush(4, 3)
	change.Rows = []*frontendv1.RosterRow{named("ghost", "Ghost")}

	// Act
	_, err = Hold(held, change)

	// Assert
	if err == nil || errors.Is(err, ErrGap) || !strings.Contains(err.Error(), "ghost") {
		t.Fatalf("Hold err = %v, want a breach naming ghost", err)
	}
}

func TestHoldAPushWithNoBasisIsABreach(t *testing.T) {
	// Act
	_, err := Hold(nil, &frontendv1.RosterPush{Revision: 1})

	// Assert
	if err == nil || !strings.Contains(err.Error(), "no basis") {
		t.Fatalf("Hold err = %v, want a refusal naming the missing basis", err)
	}
}
