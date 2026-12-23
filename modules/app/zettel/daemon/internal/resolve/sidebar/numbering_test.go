package sidebar_test

import (
	"fmt"
	"testing"

	"zettel/protohelpers/rosterwalk"

	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// openRowsAndNumbers answers the Open section's rows top to bottom, as the
// sidebar draws them and the tab bar walks them (a folded repository's left
// out), and each one's tab number.
func openRowsAndNumbers(roster *frontendv1.WorkspaceRoster) (rows, numbers []string) {
	rows, numbers = []string{}, []string{}
	for _, open := range rosterwalk.WorkspaceRows(roster.GetRepository().GetSpaces()) {
		if open.GetTab().GetFolded() != nil {
			continue
		}
		rows = append(rows, open.GetRow().GetWorkspace().GetWorkspace().GetId())
		numbers = append(numbers, fmt.Sprint(open.GetTab().GetNumbered().GetNumber()))
	}
	return rows, numbers
}

// numberingRegistry is two repositories whose workspaces interleave in the
// registry, a subsection, a family placed apart, a backlogged workspace, a closed
// one, a merged and reopened one, and a folded repository's workspace.
func numberingRegistry() sidebar.Registry {
	later := subsection("sub-later", "later", 1)
	b1 := placed(workspace("b1", "b1"), 2)
	b1.Repo = otherRepo.ID
	parent := placed(workspace("p", "parent"), 6)
	kid := placed(workspace("k", "kid"), 1)
	kid.Parent = &parent.ID
	reopened := placed(workspace("m", "reopened"), 9)
	reopened.MergedAt = at(0)
	closed := placed(workspace("x", "closed"), 4)
	closed.Finished = true
	folded := wsm.Repository{ID: "repo-3", Dir: "/repos/three", Name: "gamma", DefaultBranch: "main", Folded: true, Place: 3}
	c1 := placed(workspace("c1", "c1"), 8)
	c1.Repo = folded.ID
	reg := registry(placed(workspace("a1", "a1"), 3), b1, in(placed(workspace("a2", "a2"), 5), later), parent, kid,
		placed(backloggedWorkspace("h", "h"), 7), c1, reopened, closed)
	reg.Repositories = append(reg.Repositories, otherRepo, folded)
	reg.Subsections = []wsm.Subsection{later}
	return reg
}

func TestNumbersMatchTheOpenRowsDrawnOrder(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(numberingRegistry())
	liveRegistry(r, numberingRegistry())

	// Assert: read down the Open section, the rows are numbered 1, 2, 3, ...
	// with no gap, so tab N is the row drawn immediately before tab N+1.
	rows, numbers := openRowsAndNumbers(latest(t, r))
	if want := []string{"a1", "p", "k", "m", "a2", "b1"}; !equal(rows, want) {
		t.Fatalf("open rows = %v, want %v", rows, want)
	}
	if want := []string{"1", "2", "3", "4", "5", "6"}; !equal(numbers, want) {
		t.Fatalf("numbers = %v, want %v", numbers, want)
	}
}

func TestAFoldedRepositorysOpenRowsHaveAFoldedTab(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(numberingRegistry())
	liveRegistry(r, numberingRegistry())

	// Assert.
	for _, open := range rosterwalk.WorkspaceRows(latest(t, r).GetRepository().GetSpaces()) {
		if open.GetRow().GetWorkspace().GetWorkspace().GetId() == "c1" && open.GetTab().GetFolded() == nil {
			t.Fatalf("c1's tab = %v, want folded", open.GetTab())
		}
	}
}

func TestEveryWorkspaceIsInOneList(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(numberingRegistry())

	// Assert: the backlogged one only under Backlog, the reopened merge under Open
	// (OPEN BEATS MERGED), the closed one only under Closed.
	push := latestPush(t, r)
	roster := push.GetWorkspaces()
	seen := map[string]int{}
	for _, row := range append(rosterwalk.AllRows(push), mergedRows(t, r)...) {
		seen[row.GetWorkspace().GetWorkspace().GetId()]++
	}
	for id, n := range seen {
		if n != 1 {
			t.Fatalf("%s is listed %d times, want once", id, n)
		}
	}
	if rowFor(backlogRows(roster), "h") == nil || rowFor(mergedRows(t, r), "m") != nil || rowFor(rosterwalk.ClosedRows(push.GetFinished()), "x") == nil {
		t.Fatalf("lists = %v, want h backlogged, m open, x closed", seen)
	}
}

func TestAnOpenChildOfAClosedParentTakesItsParentsPlace(t *testing.T) {
	// Arrange: a family that predates the rule against closing a parent with
	// open children.
	r, _ := newResolver(t)
	first := placed(workspace("first", "first"), 1)
	parent := placed(workspace("p", "parent"), 2)
	parent.Finished = true
	kid := placed(workspace("k", "kid"), 9)
	kid.Parent = &parent.ID
	last := placed(workspace("last", "last"), 3)

	// Act.
	r.SetRegistry(registry(first, parent, kid, last))

	// Assert.
	if rows, _ := openRowsAndNumbers(latest(t, r)); !equal(rows, []string{"first", "k", "last"}) {
		t.Fatalf("open rows = %v, want the kid where its closed parent stood", rows)
	}
}

// foldedSubsectionRegistry is numberingRegistry with its subsection collapsed.
func foldedSubsectionRegistry() sidebar.Registry {
	reg := numberingRegistry()
	reg.Subsections[0].Folded = true
	return reg
}

func TestAFoldedSubsectionsOpenRowsHaveAFoldedTabAndTheRestRunUnbroken(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(foldedSubsectionRegistry())
	liveRegistry(r, foldedSubsectionRegistry())

	// Assert: a2 (in the folded subsection) is off the bar, its open row
	// carrying a folded tab, and the numbers still run 1..N with no gap.
	rows, numbers := openRowsAndNumbers(latest(t, r))
	if want := []string{"a1", "p", "k", "m", "b1"}; !equal(rows, want) {
		t.Fatalf("numbered rows = %v, want %v", rows, want)
	}
	if want := []string{"1", "2", "3", "4", "5"}; !equal(numbers, want) {
		t.Fatalf("numbers = %v, want %v", numbers, want)
	}
	folded := false
	for _, open := range rosterwalk.WorkspaceRows(latest(t, r).GetRepository().GetSpaces()) {
		if open.GetRow().GetWorkspace().GetWorkspace().GetId() == "a2" {
			folded = open.GetTab().GetFolded() != nil
		}
	}
	if !folded {
		t.Fatal("a2's open row has no folded tab, want its tab folded under the collapsed subsection")
	}
}

func TestASubsectionStatesItsOwnFold(t *testing.T) {
	tests := []struct {
		name     string
		registry func() sidebar.Registry
		want     string
	}{
		{name: "expanded", registry: numberingRegistry, want: "expanded"},
		{name: "collapsed", registry: foldedSubsectionRegistry, want: "collapsed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)

			// Act.
			r.SetRegistry(tt.registry())

			// Assert.
			var got []string
			for _, section := range latest(t, r).GetRepository().GetSpaces() {
				for _, sub := range rosterwalk.MemberSubsections(section) {
					switch {
					case sub.GetChildrenFold().GetExpanded() != nil:
						got = append(got, "expanded")
					case sub.GetChildrenFold().GetCollapsed() != nil:
						got = append(got, "collapsed")
					default:
						got = append(got, "unset")
					}
				}
			}
			if !equal(got, []string{tt.want}) {
				t.Fatalf("subsection folds = %v, want [%s]", got, tt.want)
			}
		})
	}
}

func TestAFoldedSubsectionsTabsAreWithheldCollapsed(t *testing.T) {
	// Arrange.
	reg := foldedSubsectionRegistry()

	// Act.
	tabs := sidebar.Tabs(withSpaceLeads(reg), dlog.NewTestLogger())

	// Assert.
	for _, tab := range tabs {
		want := wsm.Drawn
		if tab.Workspace.ID == "a2" || tab.Workspace.ID == "c1" {
			want = wsm.WithheldCollapsed
		}
		if tab.Withheld != want {
			t.Fatalf("%s's tab = %v, want %v", tab.Workspace.ID, tab.Withheld, want)
		}
	}
}
