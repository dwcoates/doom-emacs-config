package sidebar_test

import (
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"
)

// The number keys' narrowing (keysnarrowing.go): the roster numbers only
// the narrowed space's members, and a select's rule says which space that is.

// narrowedRegistry holds one repository with w1 in no subsection, and the
// subsection sub-1 holding w2 and w3; the keys are narrowed to NARROWED.
func narrowedRegistry(narrowed *ids.WorkspaceID, folded bool) sidebar.Registry {
	sub := subsection("sub-1", "later", 2)
	sub.Folded = folded
	reg := registry(placed(workspace("w1", "one"), 1), in(placed(workspace("w2", "two"), 2), sub), in(placed(workspace("w3", "three"), 3), sub))
	reg.Subsections = []wsm.Subsection{sub}
	reg.View.KeysNarrowedTo = narrowed
	return reg
}

// openTabs draws every open row's tab in walk order as "name#tab".
func openTabs(roster *frontendv1.WorkspaceRoster) []string {
	return legacyRows(roster.GetRepository().GetSpaces())
}

// rowWorkspace is the row's workspace element for ID.
func rowWorkspace(id string) *frontendv1.RosterRowWorkspace {
	return &frontendv1.RosterRowWorkspace{Workspace: &workspacev1.WorkspaceRef{Id: id}}
}

// narrowedTo is ID as a narrowing.
func narrowedTo(id string) *ids.WorkspaceID {
	out := ids.WorkspaceID(id)
	return &out
}

func TestTheNarrowedSpacesMembersAreNumberedFromOne(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	reg := narrowedRegistry(narrowedTo("sub-1"), false)

	// Act
	r.SetRegistrySelected(reg, "w3", sidebar.SelectStamp{})
	liveRegistry(r, reg)

	// Assert: the subsection's members count from 1, the row outside it is
	// drawn unnumbered, and the headers keep taking no tab.
	roster := latest(t, r)
	lead := roster.GetRepository().GetSpaces()[0].GetRow().GetName().GetText()
	want := []string{lead + "#*frontendv1.RosterOpenRowTab_Untabbed", "one#*frontendv1.RosterOpenRowTab_Unnumbered",
		"later#*frontendv1.RosterOpenRowTab_Untabbed", "two#1", "three#2"}
	if got := openTabs(roster); !equal(got, want) {
		t.Fatalf("tabs = %v, want %v", got, want)
	}
	if got := roster.GetRepository().GetOpenCount(); got.GetWorkspaces() != 3 || got.GetUnfolded() != 3 {
		t.Fatalf("the open count = %v, want 3 rows all unfolded: an unnumbered row is drawn", got)
	}
}

func TestTheNarrowingAppliesOnlyWhileItHoldsTheSelectionUnfoldedWithMembers(t *testing.T) {
	tests := []struct {
		name     string
		narrowed *ids.WorkspaceID
		folded   bool
		selected ids.WorkspaceID
	}{
		{name: "no narrowing", selected: "w2"},
		{name: "the selection is outside the narrowed space", narrowed: narrowedTo("sub-1"), selected: "w1"},
		{name: "the narrowed space is folded", narrowed: narrowedTo("sub-1"), folded: true, selected: "sub-1"},
		{name: "the narrowed workspace has no members", narrowed: narrowedTo("w1"), selected: "w1"},
		{name: "the narrowed workspace is not drawn", narrowed: narrowedTo("gone"), selected: "w1"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := narrowedRegistry(tt.narrowed, tt.folded)

			// Act
			r.SetRegistrySelected(reg, tt.selected, sidebar.SelectStamp{})
			liveRegistry(r, reg)

			// Assert: no row is unnumbered, and the first numbered row is 1.
			for _, row := range rosterwalk.FlattenOpen(latest(t, r).GetRepository().GetSpaces()) {
				if row.GetTab().GetUnnumbered() != nil {
					t.Fatalf("%s is unnumbered, want the whole walk numbered", row.GetRow().GetName().GetText())
				}
			}
			if got := openRowOf(t, latest(t, r), "w1").GetTab().GetNumbered().GetNumber(); got != 1 {
				t.Fatalf("one's number = %d, want 1 in the whole walk", got)
			}
		})
	}
}

func TestTheNarrowedNumberingLeavesTheOldShapeNumberedWhole(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	reg := narrowedRegistry(narrowedTo("sub-1"), false)

	// Act
	r.SetRegistrySelected(reg, "w2", sidebar.SelectStamp{})
	liveRegistry(r, reg)

	// Assert: the build before spaces knows no narrowing.
	roster := latest(t, r)
	lead := roster.GetRepository().GetSpaces()[0].GetRow().GetName().GetText()
	want := []string{lead + "#1", "one#2", "[later(sub-1): two#3 three#4]"}
	if got := legacyShape(onlySection(t, roster)); !equal(got, want) {
		t.Fatalf("the old shape = %v, want %v", got, want)
	}
}

func TestASelectNarrowsByTheSelectionsOneRule(t *testing.T) {
	tests := []struct {
		name     string
		narrowed *ids.WorkspaceID
		selected ids.WorkspaceID
		narrow   bool
		want     string
	}{
		{name: "no narrowing: the selection narrows to itself", selected: "sub-1", want: "sub-1"},
		{name: "a member of the narrowed space keeps it", narrowed: narrowedTo("sub-1"), selected: "w2", want: "sub-1"},
		{name: "the narrowed space's own lead keeps it", narrowed: narrowedTo("sub-1"), selected: "sub-1", want: "sub-1"},
		{name: "a selection outside narrows to itself", narrowed: narrowedTo("sub-1"), selected: "w1", want: "w1"},
		{name: "a shift-click inside narrows to the clicked", narrowed: narrowedTo(string(repositoryLeadID(repo))), selected: "sub-1", narrow: true, want: "sub-1"},
		{name: "a narrowing no longer drawn holds nothing", narrowed: narrowedTo("gone"), selected: "w2", want: "w2"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetRegistry(narrowedRegistry(tt.narrowed, false))
			latest(t, r)

			// Act
			got := r.KeysNarrowedAfter(tt.selected, tt.narrow)

			// Assert
			if got == nil || string(*got) != tt.want {
				t.Fatalf("KeysNarrowedAfter(%s, %v) = %v, want %s", tt.selected, tt.narrow, got, tt.want)
			}
		})
	}
}

func TestNarrowingATabWithNoArmFailsHard(t *testing.T) {
	// Arrange
	numbered := &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Numbered{Numbered: &frontendv1.RosterOpenRowTabNumbered{Number: 1}}}
	expanded := &frontendv1.RosterOpenRowChildrenFold{Fold: &frontendv1.RosterOpenRowChildrenFold_Expanded{Expanded: &frontendv1.RosterOpenRowChildrenExpanded{}}}
	member := &frontendv1.RosterOpenRow{Row: &frontendv1.RosterRow{Workspace: rowWorkspace("m")}, Tab: numbered}
	space := &frontendv1.RosterOpenRow{Row: &frontendv1.RosterRow{Workspace: rowWorkspace("s")}, Tab: numbered, ChildrenFold: expanded,
		Children: []*frontendv1.RosterOpenRow{member, {Row: &frontendv1.RosterRow{Workspace: rowWorkspace("bare")}}}}
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("narrowTabs returned, want it to panic on a row with no tab arm")
		}
	}()

	// Act
	sidebar.NarrowTabs([]*frontendv1.RosterOpenRow{space}, narrowedTo("s"), narrowedTo("m"), dlog.NewTestLogger())
}
