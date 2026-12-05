package sidebar_test

import (
	"fmt"
	"strings"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"
)

// The shape the build before spaces reads (legacy_sections.go): the one space
// tree projected onto frontend.v1.RosterRepositoryView.sections, served for
// one release so that build draws and folds through a handover.

// legacyTab draws ROW's tab in the old shape: its number, "folded", or what
// else it carries.
func legacyTab(row *frontendv1.RosterOpenRow) string {
	switch tab := row.GetTab().GetTab().(type) {
	case *frontendv1.RosterOpenRowTab_Numbered:
		return fmt.Sprint(tab.Numbered.GetNumber())
	case *frontendv1.RosterOpenRowTab_Folded:
		return "folded"
	default:
		return fmt.Sprintf("%T", tab)
	}
}

// legacyRows draws ROWS and their families in walk order as "name#tab".
func legacyRows(rows []*frontendv1.RosterOpenRow) []string {
	var out []string
	for _, row := range rosterwalk.FlattenOpen(rows) {
		out = append(out, row.GetRow().GetName().GetText()+"#"+legacyTab(row))
	}
	return out
}

// legacyShape draws SECTION's body: each row in no subsection and its family
// as "name#tab", and each subsection as "[name(key): rows]".
func legacyShape(section *frontendv1.RosterRepoSection) []string {
	var out []string
	for _, entry := range section.GetEntries() {
		if row := entry.GetRow(); row != nil {
			out = append(out, legacyRows([]*frontendv1.RosterOpenRow{row})...)
			continue
		}
		sub := entry.GetSubsection()
		head := fmt.Sprintf("%s(%s):", sub.GetHeader().GetLabel().GetText(), sub.GetNamed().GetKey().GetSubsectionId())
		out = append(out, "["+strings.Join(append([]string{head}, legacyRows(sub.GetOpenRows().GetRows())...), " ")+"]")
	}
	return out
}

// onlySection reads the roster's one old-shape section.
func onlySection(t *testing.T, roster *frontendv1.WorkspaceRoster) *frontendv1.RosterRepoSection {
	t.Helper()
	sections := roster.GetRepository().GetSections()
	if len(sections) != 1 {
		t.Fatalf("the repository view carried %d sections, want exactly 1", len(sections))
	}
	return sections[0]
}

// everySpaceRegistry holds one of each kind of space: a row in no
// subsection, a subsection, the one-shots and the merge queue's lead with a
// fix it dispatched.
func everySpaceRegistry() (reg sidebar.Registry) {
	later := subsection("sub-later", "later", 1)
	shots := subsection("sub-shots", "One-shots", 2)
	shots.OneShots = true
	mediator := leadOf(placed(workspace("w-mq", "deploy-mediator"), 5), wsm.SpaceMergeQueue)
	reg = registry(placed(workspace("w1", "one"), 1), in(placed(workspace("w2", "two"), 2), later),
		in(placed(workspace("w3", "three"), 3), shots), mediator, childOf(placed(workspace("w-fix", "fix"), 6), mediator))
	reg.Subsections = []wsm.Subsection{later, shots}
	return reg
}

func TestTheOldShapeDrawsEverySpaceAsTheBuildBeforeSpacesDid(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(everySpaceRegistry())

	// Assert: the lead is an ordinary row ahead of its members, numbered
	// first; the subsections are subsections keyed by their leads; the merge
	// queue's lead is an ordinary row holding its fix; the tabs run 1 to N in
	// the section's walk.
	roster := latest(t, r)
	lead := roster.GetRepository().GetSpaces()[0].GetRow().GetName().GetText()
	want := []string{lead + "#1", "one#2", "[later(sub-later): two#3]", "[One-shots(sub-shots): three#4]", "deploy-mediator#5", "fix#6"}
	if got := legacyShape(onlySection(t, roster)); !equal(got, want) {
		t.Fatalf("the old shape = %v, want %v", got, want)
	}
}

func TestTheOldShapesSectionCarriesTheRepositorysKeyNameAndDivergence(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(registry(workspace("w1", "one")))

	// Assert
	section := onlySection(t, latest(t, r))
	if got := section.GetKey().GetRepository().GetId(); got != string(repo.ID) {
		t.Errorf("the section's key = %q, want %q", got, repo.ID)
	}
	if got := section.GetHeader().GetLabel().GetText(); got != repo.Name {
		t.Errorf("the section's label = %q, want the repository's %q", got, repo.Name)
	}
	if section.GetDivergence().GetPending() == nil {
		t.Errorf("the section's divergence = %v, want pending", section.GetDivergence())
	}
	if got := section.GetHeader().GetCount(); got.GetWorkspaces() != 2 || got.GetUnfolded() != 2 {
		t.Errorf("the section's count = %v, want 2 rows, both unfolded: the lead counts as a row", got)
	}
}

func TestTheOldShapesFoldsFollowTheSpaces(t *testing.T) {
	tests := []struct {
		name          string
		foldRepo      bool
		foldSub       bool
		wantSection   string
		wantSub       string
		wantSubHidden uint32
	}{
		{name: "both expanded, each collapsible", wantSection: "collapsible", wantSub: "collapsible"},
		{name: "a folded repository", foldRepo: true, wantSection: "collapsed", wantSub: "collapsible"},
		{name: "a folded subsection", foldSub: true, wantSection: "collapsible", wantSub: "collapsed", wantSubHidden: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			later := subsection("sub-later", "later", 2)
			later.Folded = tt.foldSub
			reg := registry(placed(workspace("w1", "one"), 1), in(placed(workspace("w2", "two"), 3), later))
			reg.Subsections = []wsm.Subsection{later}
			reg.Repositories[0].Folded = tt.foldRepo
			reg = withSpaceLeads(reg)

			// Act
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Assert
			section := onlySection(t, latest(t, r))
			if got := legacySectionFold(section); got != tt.wantSection {
				t.Errorf("the section's fold = %s, want %s", got, tt.wantSection)
			}
			for _, entry := range section.GetEntries() {
				sub := entry.GetSubsection()
				if sub == nil {
					continue
				}
				if got := legacySubsectionFold(sub); got != tt.wantSub {
					t.Errorf("the subsection's fold = %s, want %s", got, tt.wantSub)
				}
				if got := sub.GetHeader().GetFoldHides().GetWorkspaces(); got != tt.wantSubHidden {
					t.Errorf("the subsection's fold indicator = %d, want %d", got, tt.wantSubHidden)
				}
			}
		})
	}
}

func TestTheOldShapesFoldedRowStaysFoldedAndTakesNoNumber(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	reg := registry(placed(workspace("w1", "one"), 1), placed(workspace("w2", "two"), 2))
	reg.Repositories[0].Folded = true
	reg = withSpaceLeads(reg)

	// Act
	r.SetRegistry(reg)
	liveRegistry(r, reg)

	// Assert: the lead is drawn as its header whatever folds its space, so its
	// ordinary row keeps the first number; the members the fold hides are
	// folded and numbered nothing.
	roster := latest(t, r)
	lead := roster.GetRepository().GetSpaces()[0].GetRow().GetName().GetText()
	want := []string{lead + "#1", "one#folded", "two#folded"}
	if got := legacyShape(onlySection(t, roster)); !equal(got, want) {
		t.Fatalf("the old shape = %v, want %v", got, want)
	}
}

func TestAnExpandedChildrenFoldIsCollapsible(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	parent := placed(workspace("w1", "one"), 1)

	// Act
	r.SetRegistry(registry(parent, childOf(placed(workspace("w2", "two"), 2), parent)))

	// Assert
	row := openRowOf(t, latest(t, r), "w1")
	if row.GetChildrenFold().GetExpanded().GetCollapsible() == nil {
		t.Fatalf("the parent's children fold = %v, want expanded and collapsible", row.GetChildrenFold())
	}
}

func TestProjectingTheOldShapeLeavesTheSpacesUntouched(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(everySpaceRegistry())

	// Assert: the repository's header keeps its space and its untabbed tab,
	// the subsection's header its space, and the members their numbers in the
	// spaces' own walk.
	space := latest(t, r).GetRepository().GetSpaces()[0]
	if space.GetSpace() == nil || space.GetTab().GetUntabbed() == nil {
		t.Fatalf("the repository's header = space %v, tab %v, want its space and untabbed", space.GetSpace(), space.GetTab())
	}
	if got := spaceKindName(openRowOf(t, latest(t, r), "sub-later")); got != "subsection" {
		t.Errorf("the subsection's header kind = %s, want subsection", got)
	}
	if got := legacyTab(openRowOf(t, latest(t, r), "w1")); got != "1" {
		t.Errorf("one's tab on the spaces = %s, want 1: the lead takes no number there", got)
	}
}

// legacySectionFold names SECTION's fold arm, and its collapse arm when
// expanded.
func legacySectionFold(section *frontendv1.RosterRepoSection) string {
	switch {
	case section.GetCollapsed() != nil:
		return "collapsed"
	case section.GetExpanded().GetCollapsible() != nil:
		return "collapsible"
	default:
		return fmt.Sprintf("%v", section.GetFold())
	}
}

// legacySubsectionFold names SUB's fold arm, and its collapse arm when
// expanded.
func legacySubsectionFold(sub *frontendv1.RosterSubsection) string {
	switch {
	case sub.GetCollapsed() != nil:
		return "collapsed"
	case sub.GetExpanded().GetCollapsible() != nil:
		return "collapsible"
	default:
		return fmt.Sprintf("%v", sub.GetFold())
	}
}

func TestTheOldShapesProjectionFailsHardOnABrokenTree(t *testing.T) {
	numbered := &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Numbered{Numbered: &frontendv1.RosterOpenRowTabNumbered{Number: 1}}}
	repositoryHeader := func(children ...*frontendv1.RosterOpenRow) *frontendv1.RosterOpenRow {
		return &frontendv1.RosterOpenRow{Tab: numbered, Children: children, Space: &frontendv1.RosterOpenRowSpace{
			Kind: &frontendv1.RosterOpenRowSpace_Repository{Repository: &frontendv1.RosterOpenRowSpaceRepository{}}}}
	}
	tests := []struct {
		name   string
		spaces []*frontendv1.RosterOpenRow
	}{
		{name: "a root that is no repository's header", spaces: []*frontendv1.RosterOpenRow{{Tab: numbered}}},
		{name: "a member drawn as a header of no kind", spaces: []*frontendv1.RosterOpenRow{
			repositoryHeader(&frontendv1.RosterOpenRow{Tab: numbered, Space: &frontendv1.RosterOpenRowSpace{}})}},
		{name: "a row with no tab arm", spaces: []*frontendv1.RosterOpenRow{repositoryHeader(&frontendv1.RosterOpenRow{})}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("the projection returned, want it to panic")
				}
			}()

			// Act
			sidebar.LegacySections(tt.spaces)
		})
	}
}
