package sidebar_test

import (
	"strings"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"
)

// subsection builds one of repo's subsections at PLACE.
func subsection(id, name string, place int64) wsm.Subsection {
	return wsm.Subsection{ID: ids.SubsectionID(id), Repo: repo.ID, Name: name, Place: place}
}

// in puts WS into subsection SUB.
func in(ws wsm.Workspace, sub wsm.Subsection) wsm.Workspace {
	id := sub.ID
	ws.Subsection = &id
	return ws
}

// arrangedRegistry is the owner's example: three workspaces of one
// repository, the FIRST of them moved into a subsection at the bottom, and a
// second, empty subsection placed BEFORE it.
func arrangedRegistry() sidebar.Registry {
	later := subsection("sub-later", "later", 2)
	empty := subsection("sub-empty", "empty", 1)
	reg := registry(
		in(placed(workspace("w1", "first"), 1), later),
		placed(workspace("w2", "second"), 2),
		placed(workspace("w3", "third"), 3),
	)
	reg.Subsections = []wsm.Subsection{later, empty}
	return reg
}

// subsectionNamesOf is SECTION's subsections' labels and row names.
func subsectionNamesOf(section *frontendv1.RosterOpenRow) []string {
	var out []string
	for _, sub := range rosterwalk.MemberSubsections(section) {
		out = append(out, sub.GetSpace().GetName().GetText()+"="+joinNames(rowNames(innerRows(sub.GetChildren()))))
	}
	return out
}

func joinNames(names []string) string {
	out := ""
	for i, name := range names {
		if i > 0 {
			out += ","
		}
		out += name
	}
	return out
}

func TestTheRepositorySectionDrawsSubsectionsWithNoSlotBelowItsRows(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(arrangedRegistry())

	// Assert
	section := latest(t, r).GetRepository().GetSpaces()[0]
	if got := rowNames(innerRows(rosterwalk.MemberRows(section))); !equal(got, []string{"second", "third"}) {
		t.Fatalf("unsectioned rows = %v, want [second third]", got)
	}
	if got := subsectionNamesOf(section); !equal(got, []string{"empty=", "later=first"}) {
		t.Fatalf("subsections = %v, want the empty one, then later holding first", got)
	}
}

func TestASubsectionCarriesItsKeyAndCount(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(arrangedRegistry())

	// Assert
	later := rosterwalk.MemberSpaces(latest(t, r).GetRepository().GetSpaces()[0])[1]
	if got := later.GetSpace().GetSubsection().GetKey().GetSubsectionId(); got != "sub-later" {
		t.Fatalf("key = %q, want sub-later", got)
	}
	if got := spaceCount(later).GetWorkspaces(); got != 1 {
		t.Fatalf("count = %d, want 1", got)
	}
}

func TestTheRepositorySectionsCountsCoverItsSubsections(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(arrangedRegistry())

	// Assert
	roster := latest(t, r)
	if got := roster.GetRepository().GetOpenCount().GetWorkspaces(); got != 3 {
		t.Fatalf("section count = %d, want 3", got)
	}
	if got := roster.GetRepository().GetOpenCount().GetWorkspaces(); got != 3 {
		t.Fatalf("open count = %d, want 3", got)
	}
}

func TestTheTabBarPutsASubsectionWithNoSlotsWorkspacesAfterTheUnsectionedOnes(t *testing.T) {
	// Arrange -- the owner's example: the first workspace, dragged into a
	// subsection at the bottom of its repository, becomes the last tab.
	reg := arrangedRegistry()

	// Act
	got := sidebar.Tabs(withSpaceLeads(reg), dlog.NewTestLogger())

	// Assert
	var ids []string
	for _, tab := range got {
		ids = append(ids, string(tab.Workspace.ID))
	}
	if !equal(ids, []string{"w2", "w3", "w1"}) {
		t.Fatalf("tabs = %v, want [w2 w3 w1]", ids)
	}
}

func TestTheTabBarWalksSubsectionsInTheirPlace(t *testing.T) {
	// Arrange
	a, b := subsection("sub-a", "a", 2), subsection("sub-b", "b", 1)
	reg := registry(in(placed(workspace("w1", "one"), 1), a), in(placed(workspace("w2", "two"), 2), b))
	reg.Subsections = []wsm.Subsection{a, b}

	// Act
	got := sidebar.Tabs(withSpaceLeads(reg), dlog.NewTestLogger())

	// Assert
	if len(got) != 2 || got[0].Workspace.ID != "w2" || got[1].Workspace.ID != "w1" {
		t.Fatalf("tabs = %+v, want w2 (subsection b) then w1 (subsection a)", got)
	}
}

func TestASubsectionNestsAChildUnderItsParent(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	later := subsection("sub-later", "later", 1)
	parent := in(placed(workspace("w-p", "parent"), 1), later)
	child := in(placed(workspace("w-k", "child"), 2), later)
	child.Parent = &parent.ID
	reg := registry(parent, child)
	reg.Subsections = []wsm.Subsection{later}

	// Act
	r.SetRegistry(reg)

	// Assert
	rows := rosterwalk.MemberSpaces(latest(t, r).GetRepository().GetSpaces()[0])[0].GetChildren()
	if len(rows) != 1 || rowNames(innerRows(rows[0].GetChildren())) == nil || rowNames(innerRows(rows[0].GetChildren()))[0] != "child" {
		t.Fatalf("subsection rows = %v, want parent with child nested", rowNames(innerRows(rows)))
	}
}

func TestASubsectionNestsAChildOfAnotherRepositoryUnderItsParent(t *testing.T) {
	// Arrange: the child reads its subsection from its root (wsm's
	// rootSubsectionColumn), a subsection of its parent's repository.
	r, _ := newResolver(t)
	later := subsection("sub-later", "later", 1)
	parent := in(placed(workspace("w-p", "parent"), 1), later)
	child := in(placed(workspace("w-k", "child"), 2), later)
	child.Repo, child.Dir = otherRepo.ID, "/repos/two/w-k"
	child.Parent = &parent.ID
	reg := registry(parent, child)
	reg.Repositories = append(reg.Repositories, otherRepo)
	reg.Subsections = []wsm.Subsection{later}

	// Act
	r.SetRegistry(reg)

	// Assert
	rows := rosterwalk.MemberSpaces(latest(t, r).GetRepository().GetSpaces()[0])[0].GetChildren()
	if len(rows) != 1 || !equal(rowNames(innerRows(rosterwalk.OpenFamily(rows[0]))), []string{"child"}) {
		t.Fatalf("subsection rows = %v, want parent with the other repository's child nested", rowNames(innerRows(rows)))
	}
}

func TestSetRegistryRefusesAnArrangementItCannotDraw(t *testing.T) {
	foreign := wsm.Subsection{ID: "sub-foreign", Repo: otherRepo.ID, Name: "foreign", Place: 1}
	tests := []struct {
		name    string
		reg     func() sidebar.Registry
		message string
	}{
		{
			name: "a workspace naming a subsection the registry does not carry",
			reg: func() sidebar.Registry {
				return registry(in(placed(workspace("w1", "one"), 1), subsection("sub-gone", "gone", 1)))
			},
			message: "a workspace names a subsection the registry does not carry",
		},
		{
			name: "a workspace in another repository's subsection",
			reg: func() sidebar.Registry {
				reg := registry(in(placed(workspace("w1", "one"), 1), foreign))
				reg.Repositories = append(reg.Repositories, otherRepo)
				reg.Subsections = []wsm.Subsection{foreign}
				return reg
			},
			message: "a workspace sits in another repository's subsection",
		},
		{
			name: "a child of another repository in its own repository's subsection, not its family's",
			reg: func() sidebar.Registry {
				parent := placed(workspace("w-p", "parent"), 1)
				child := in(placed(workspace("w-k", "child"), 2), foreign)
				child.Repo, child.Dir = otherRepo.ID, "/repos/two/w-k"
				child.Parent = &parent.ID
				reg := registry(parent, child)
				reg.Repositories = append(reg.Repositories, otherRepo)
				reg.Subsections = []wsm.Subsection{foreign}
				return reg
			},
			message: "a workspace sits in another repository's subsection",
		},
		{
			name: "a subsection of an unregistered repository",
			reg: func() sidebar.Registry {
				reg := registry()
				reg.Subsections = []wsm.Subsection{foreign}
				return reg
			},
			message: "a subsection names a repository the registry does not carry",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, surfaces := newResolver(t)
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("the registry was installed, not refused")
				}
				if _, ok := dlog.FindRecord(surfaces.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.set_registry", Message: tt.message}); !ok {
					t.Fatalf("no %q error record: %v", tt.message, surfaces.Records())
				}
			}()

			// Act
			r.SetRegistry(tt.reg())
		})
	}
}

func TestTheTabBarKeepsAFamilyContiguous(t *testing.T) {
	// Arrange: the parent's sibling sits between its children in the registry.
	parent := placed(workspace("w-p", "parent"), 1)
	sibling := placed(workspace("w-s", "sibling"), 2)
	first := placed(workspace("w-k1", "first"), 3)
	first.Parent = &parent.ID
	grandchild := placed(workspace("w-g", "grand"), 4)
	grandchild.Parent = &first.ID
	second := placed(workspace("w-k2", "second"), 5)
	second.Parent = &parent.ID

	// Act
	got := sidebar.Tabs(withSpaceLeads(registry(second, sibling, grandchild, first, parent)), dlog.NewTestLogger())

	// Assert
	var tabs []string
	for _, tab := range got {
		tabs = append(tabs, string(tab.Workspace.ID))
	}
	if !equal(tabs, []string{"w-p", "w-k1", "w-g", "w-k2", "w-s"}) {
		t.Fatalf("tabs = %v, want the family depth-first, then the sibling", tabs)
	}
}

func TestTheTabBarPutsAClosedParentsChildrenInItsPlace(t *testing.T) {
	// Arrange: the sidebar hoists a closed parent's live child into its place.
	parent := placed(workspace("w-p", "parent"), 1)
	parent.Finished = true
	sibling := placed(workspace("w-s", "sibling"), 2)
	child := placed(workspace("w-k", "child"), 3)
	child.Parent = &parent.ID

	// Act
	got := sidebar.Tabs(withSpaceLeads(registry(parent, sibling, child)), dlog.NewTestLogger())

	// Assert
	if len(got) != 2 || got[0].Workspace.ID != "w-k" || got[1].Workspace.ID != "w-s" {
		t.Fatalf("tabs = %+v, want the hoisted child before the sibling", got)
	}
}

func TestTheTabBarMatchesTheSidebarsRowOrder(t *testing.T) {
	// Arrange: a family split across the registry, in a subsection too.
	later := subsection("sub-later", "later", 1)
	parent := placed(workspace("w-p", "parent"), 4)
	child := placed(workspace("w-k", "child"), 1)
	child.Parent = &parent.ID
	other := placed(workspace("w-o", "other"), 2)
	moved := in(placed(workspace("w-m", "moved"), 3), later)
	reg := registry(parent, child, other, moved)
	reg.Subsections = []wsm.Subsection{later}
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(reg)

	// Assert
	rows, numbers := openRowsAndNumbers(latest(t, r))
	if want := []string{"w-o", "w-p", "w-k", "w-m"}; !equal(rows, want) || !equal(numbers, []string{"1", "2", "3", "4"}) {
		t.Fatalf("open rows %v numbered %v, want %v numbered 1..4", rows, numbers, want)
	}
}

func TestArrangedListsEachRunsFamiliesInDrawnOrder(t *testing.T) {
	// Arrange
	later := subsection("sub-later", "later", 1)
	parent := placed(workspace("w-p", "parent"), 1)
	child := placed(workspace("w-k", "child"), 2)
	child.Parent = &parent.ID
	moved := in(placed(workspace("w-m", "moved"), 3), later)
	reg := registry(child, moved, parent)
	reg.Subsections = []wsm.Subsection{later}

	// Act
	got := sidebar.Arranged(reg, dlog.NewTestLogger())

	// Assert
	if len(got) != 1 {
		t.Fatalf("repositories = %+v, want one", got)
	}
	if shape, want := arrangedShape(got[0]), []string{"lead-repo-1", "w-p(w-k)", "[sub-later: w-m]"}; !equal(shape, want) {
		t.Fatalf("entries = %v, want %v", shape, want)
	}
}

// arrangedShape spells an arranged repository's entries: a family as
// root(child child), a subsection as [id: family family].
func arrangedShape(repo sidebar.ArrangedRepository) []string {
	var family func(ws sidebar.ArrangedWorkspace) string
	family = func(ws sidebar.ArrangedWorkspace) string {
		out := string(ws.Workspace.ID)
		if len(ws.Children) == 0 {
			return out
		}
		var kids []string
		for _, child := range ws.Children {
			kids = append(kids, family(child))
		}
		return out + "(" + strings.Join(kids, " ") + ")"
	}
	var out []string
	for _, entry := range repo.Entries {
		if entry.Subsection == nil {
			out = append(out, family(entry.Workspace))
			continue
		}
		parts := []string{string(entry.Subsection.Subsection.ID) + ":"}
		for _, ws := range entry.Subsection.Workspaces {
			parts = append(parts, family(ws))
		}
		out = append(out, "["+strings.Join(parts, " ")+"]")
	}
	return out
}

func TestArrangedListsTheRowsBeforeASubsection(t *testing.T) {
	// Arrange -- w1, [later: w-m], w3 by place: the subsection's member
	// between two rows.
	later := subsection("sub-later", "later", 1)
	reg := registry(placed(workspace("w1", "one"), 1), in(placed(workspace("w-m", "moved"), 2), later), placed(workspace("w3", "three"), 3))
	reg.Subsections = []wsm.Subsection{later}

	// Act
	got := sidebar.Arranged(reg, dlog.NewTestLogger())

	// Assert
	if shape, want := arrangedShape(got[0]), []string{"lead-repo-1", "w1", "w3", "[sub-later: w-m]"}; !equal(shape, want) {
		t.Fatalf("entries = %v, want %v", shape, want)
	}
}

func TestArrangedListsAnEmptySubsection(t *testing.T) {
	// Arrange
	reg := registry()
	reg.Subsections = []wsm.Subsection{subsection("sub-empty", "empty", 1)}

	// Act
	got := sidebar.Arranged(reg, dlog.NewTestLogger())

	// Assert
	if len(got) != 1 || !equal(arrangedShape(got[0]), []string{"lead-repo-1", "[sub-empty:]"}) {
		t.Fatalf("got %+v, want one empty subsection", got)
	}
}

func TestArrangedLeavesOutClosedAndMergedWorkspacesAndHoistsAClosedParentsChildren(t *testing.T) {
	// Arrange
	parent := placed(workspace("w-p", "parent"), 1)
	parent.Finished = true
	child := placed(workspace("w-k", "child"), 2)
	child.Parent = &parent.ID
	merged := placed(workspace("w-m", "merged"), 3)
	merged.MergedAt = at(0)
	merged.Finished = true
	backlogged := placed(backloggedWorkspace("w-h", "hidden"), 4)

	// Act
	got := sidebar.Arranged(registry(parent, child, merged, backlogged), dlog.NewTestLogger())

	// Assert
	if ids := arrangedShape(got[0]); !equal(ids, []string{"lead-repo-1", "w-k", "w-h"}) {
		t.Fatalf("listed = %v, want the hoisted child and the backlogged one", ids)
	}
}

// interleavedRegistry is an order an earlier build stored: subsection
// members' places among the rows' (a, d, b, e, c, g), subsection bar (place
// 1) holding the last of them and foo (place 2) the others.
func interleavedRegistry() sidebar.Registry {
	bar := subsection("sub-bar", "bar", 1)
	foo := subsection("sub-foo", "foo", 2)
	reg := registry(
		placed(workspace("w-a", "a"), 1),
		in(placed(workspace("w-d", "d"), 2), foo),
		placed(workspace("w-b", "b"), 3),
		in(placed(workspace("w-e", "e"), 4), foo),
		placed(workspace("w-c", "c"), 5),
		in(placed(workspace("w-g", "g"), 6), bar),
	)
	reg.Subsections = []wsm.Subsection{foo, bar}
	return reg
}

func TestTheRepositorySectionDrawsAStoredInterleavedOrderRowsFirst(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(interleavedRegistry())

	// Assert -- the rows first, then the subsections, each kind in its order.
	section := latest(t, r).GetRepository().GetSpaces()[0]
	if got, want := entryShape(section), withEmptyQueue([]string{"a", "b", "c", "[bar: g]", "[foo: d e]"}); !equal(got, want) {
		t.Fatalf("entries = %v, want %v", got, want)
	}
}

func TestTheTabBarWalksTheRowsBeforeTheSubsections(t *testing.T) {
	// Arrange
	reg := interleavedRegistry()

	// Act
	got := sidebar.Tabs(withSpaceLeads(reg), dlog.NewTestLogger())

	// Assert
	var ids []string
	for _, tab := range got {
		ids = append(ids, string(tab.Workspace.ID))
	}
	if !equal(ids, []string{"w-a", "w-b", "w-c", "w-g", "w-d", "w-e"}) {
		t.Fatalf("tabs = %v, want [w-a w-b w-c w-g w-d w-e]", ids)
	}
}

func TestTheSidebarNumbersTheRowsBeforeTheSubsections(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(interleavedRegistry())

	// Assert
	rows, numbers := openRowsAndNumbers(latest(t, r))
	if want := []string{"w-a", "w-b", "w-c", "w-g", "w-d", "w-e"}; !equal(rows, want) || !equal(numbers, []string{"1", "2", "3", "4", "5", "6"}) {
		t.Fatalf("open rows %v numbered %v, want %v numbered 1..6", rows, numbers, want)
	}
}

func TestAClosedRowsHoistedChildrenStandWhereItStood(t *testing.T) {
	// Arrange -- a closed root keeps its point among the rows: its open
	// child is drawn there, above the subsection.
	foo := subsection("sub-foo", "foo", 1)
	parent := placed(workspace("w-p", "parent"), 1)
	parent.Finished = true
	child := placed(workspace("w-k", "child"), 4)
	child.Parent = &parent.ID
	reg := registry(parent, child, in(placed(workspace("w-d", "d"), 2), foo), placed(workspace("w-b", "b"), 3))
	reg.Subsections = []wsm.Subsection{foo}
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(reg)

	// Assert
	section := latest(t, r).GetRepository().GetSpaces()[0]
	if got, want := entryShape(section), withEmptyQueue([]string{"child", "b", "[foo: d]"}); !equal(got, want) {
		t.Fatalf("entries = %v, want %v", got, want)
	}
}

// marked is WS marked a one-shot.
func marked(ws wsm.Workspace) wsm.Workspace {
	ws.OneShot = true
	return ws
}

// closedWorkspace is WS closed.
func closedWorkspace(ws wsm.Workspace) wsm.Workspace {
	ws.Finished = true
	return ws
}

// childOf records PARENT as WS's parent.
func childOf(ws, parent wsm.Workspace) wsm.Workspace {
	ws.Parent = &parent.ID
	return ws
}

func TestAOneShotIsDrawnWhereItIsArranged(t *testing.T) {
	// A one-shot files itself like any other workspace, so its mark draws it
	// in no subsection of its own (owner request, 2026-11-03).
	later := subsection("sub-later", "later", 1)
	cases := []struct {
		name       string
		workspaces []wsm.Workspace
		want       []string
	}{
		{
			name:       "a marked workspace in no subsection stays among the unsectioned rows",
			workspaces: []wsm.Workspace{marked(placed(workspace("w1", "one"), 1)), in(placed(workspace("w2", "two"), 2), later)},
			want:       []string{"one", "[later: two]"},
		},
		{
			name:       "a marked workspace stays in its named subsection",
			workspaces: []wsm.Workspace{placed(workspace("w1", "one"), 1), marked(in(placed(workspace("w2", "two"), 2), later))},
			want:       []string{"one", "[later: two]"},
		},
		{
			name: "a marked child stays nested under its parent where the parent is arranged",
			workspaces: []wsm.Workspace{
				in(placed(workspace("w-p", "parent"), 1), later), childOf(marked(in(placed(workspace("w-k", "child"), 2), later)), workspace("w-p", "parent")), placed(workspace("w-b", "bystander"), 3),
			},
			want: []string{"bystander", "[later: parent]"},
		},
		{
			name: "the main workspace's one-shot child is its space's first member",
			workspaces: []wsm.Workspace{
				mainWorkspace(placed(workspace("w-m", "main"), 1)), childOf(marked(placed(workspace("w-k", "child"), 2)), workspace("w-m", "main")), placed(workspace("w-b", "bystander"), 3),
			},
			want: []string{"child", "bystander", "[later:]"},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := registry(tc.workspaces...)
			reg.Subsections = []wsm.Subsection{later}

			// Act
			r.SetRegistry(reg)

			// Assert
			if got := entryShape(latest(t, r).GetRepository().GetSpaces()[0]); !equal(got, withEmptyQueue(tc.want)) {
				t.Fatalf("entries = %v, want %v", got, withEmptyQueue(tc.want))
			}
		})
	}
}

func TestAOneShotKeepsItsMarkWhereverItIsArranged(t *testing.T) {
	oneShots := subsection("sub-one-shots", wsm.OneShotsSubsectionName, 1)
	oneShots.OneShots = true
	cases := []struct {
		name       string
		workspaces []wsm.Workspace
		subs       []wsm.Subsection
		want       []string
	}{
		{
			name:       "filed in the one-shots subsection",
			workspaces: []wsm.Workspace{placed(workspace("w-a", "a"), 1), marked(in(placed(workspace("w-s", "shot"), 2), oneShots))},
			subs:       []wsm.Subsection{oneShots},
			want:       []string{"a", "[" + wsm.OneShotsSubsectionName + ": shot]"},
		},
		{
			name:       "dragged out to the end of the unsectioned rows",
			workspaces: []wsm.Workspace{placed(workspace("w-a", "a"), 1), marked(placed(workspace("w-s", "shot"), 2))},
			want:       []string{"a", "shot"},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := registry(tc.workspaces...)
			reg.Subsections = tc.subs

			// Act
			r.SetRegistry(reg)

			// Assert: drawn where it is arranged, still marked a one-shot.
			roster := latest(t, r)
			if got := entryShape(roster.GetRepository().GetSpaces()[0]); !equal(got, withEmptyQueue(tc.want)) {
				t.Fatalf("entries = %v, want %v", got, withEmptyQueue(tc.want))
			}
			var shot *frontendv1.RosterRow
			for _, open := range rosterwalk.WorkspaceRows(roster.GetRepository().GetSpaces()) {
				if open.GetRow().GetWorkspace().GetWorkspace().GetId() == "w-s" {
					shot = open.GetRow()
				}
			}
			if shot.GetOneShot() == nil {
				t.Fatalf("the one-shot's row = %v, want its one-shot mark", shot)
			}
		})
	}
}

func TestTheMainWorkspacesOneShotChildIsAMemberOfItsRepositorysSpace(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	reg := registry(
		mainWorkspace(placed(workspace("w-m", "main"), 1)),
		childOf(marked(placed(workspace("w-k", "child"), 2)), workspace("w-m", "main")),
	)

	// Act
	r.SetRegistry(reg)

	// Assert
	space := latest(t, r).GetRepository().GetSpaces()[0]
	if got := space.GetRow().GetWorkspace().GetWorkspace().GetId(); got != "w-m" {
		t.Fatalf("the repository's header is %q's row, want the main workspace's", got)
	}
	if got := entryShape(space); !equal(got, withEmptyQueue([]string{"child"})) {
		t.Fatalf("the repository's members = %v, want [child], the main workspace's own child", got)
	}
}

func TestSettingAndClearingTheMarkLeavesTheRowWhereItIsArranged(t *testing.T) {
	// Arrange -- each registry read redraws, and the mark moves nothing.
	later := subsection("sub-later", "later", 1)
	unmarked := in(placed(workspace("w1", "one"), 1), later)
	at := func(ws wsm.Workspace) sidebar.Registry {
		reg := registry(ws, placed(workspace("w2", "two"), 2))
		reg.Subsections = []wsm.Subsection{later}
		return reg
	}
	r, _ := newResolver(t)
	r.SetRegistry(at(unmarked))

	steps := []struct {
		name string
		reg  sidebar.Registry
	}{
		{name: "setting the mark leaves the row in its subsection", reg: at(marked(unmarked))},
		{name: "clearing the mark leaves the row in its subsection", reg: at(unmarked)},
	}
	for _, step := range steps {
		t.Run(step.name, func(t *testing.T) {
			// Act
			r.SetRegistry(step.reg)

			// Assert
			if got, want := entryShape(latest(t, r).GetRepository().GetSpaces()[0]), withEmptyQueue([]string{"two", "[later: one]"}); !equal(got, want) {
				t.Fatalf("entries = %v, want %v", got, want)
			}
		})
	}
}

func TestTheTabBarWalksAOneShotWhereItIsArranged(t *testing.T) {
	// Arrange
	later := subsection("sub-later", "later", 1)
	reg := registry(marked(placed(workspace("w1", "one"), 1)), in(placed(workspace("w2", "two"), 2), later), placed(workspace("w3", "three"), 3))
	reg.Subsections = []wsm.Subsection{later}

	// Act
	got := sidebar.Tabs(withSpaceLeads(reg), dlog.NewTestLogger())

	// Assert
	var order []string
	for _, tab := range got {
		order = append(order, string(tab.Workspace.ID))
	}
	if !equal(order, []string{"w1", "w3", "w2"}) {
		t.Fatalf("tabs = %v, want [w1 w3 w2]", order)
	}
}

func TestArrangedListsAOneShotWhereItIsArranged(t *testing.T) {
	// Arrange
	later := subsection("sub-later", "later", 1)
	reg := registry(marked(in(placed(workspace("w1", "one"), 1), later)), placed(workspace("w2", "two"), 2))
	reg.Subsections = []wsm.Subsection{later}

	// Act
	got := sidebar.Arranged(reg, dlog.NewTestLogger())

	// Assert
	if shape, want := arrangedShape(got[0]), []string{"lead-repo-1", "w2", "[sub-later: w1]"}; !equal(shape, want) {
		t.Fatalf("entries = %v, want %v", shape, want)
	}
}

// mainWorkspace makes WS its repository's main workspace: the worktree whose
// directory is the repository's, which leads the repository's own space
// (wsm.Workspace.LeadsRepository).
func mainWorkspace(ws wsm.Workspace) wsm.Workspace {
	ws.Dir = repo.Dir
	ws.Leads = wsm.SpaceRepository
	return ws
}
