package sidebar_test

import (
	"testing"

	frontendv1 "zettel/proto/frontend/v1"
	"zettel/protohelpers/rosterwalk"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// The space tree (taborder.go's openTree): every space is its lead's row,
// drawn as its header, its members its children.

// leadOf is WS leading a space of KIND.
func leadOf(ws wsm.Workspace, kind wsm.SpaceKind) wsm.Workspace {
	ws.Leads = kind
	return ws
}

// openRowOf finds workspace ID's open row in ROSTER, failing when it has none.
func openRowOf(t *testing.T, roster *frontendv1.WorkspaceRoster, id ids.WorkspaceID) *frontendv1.RosterOpenRow {
	t.Helper()
	for _, row := range rosterwalk.OpenRows(roster) {
		if rosterwalk.RowID(row.GetRow()) == string(id) {
			return row
		}
	}
	t.Fatalf("workspace %s has no open row", id)
	return nil
}

// spaceKindName names a header's kind arm, "none" for a standard row.
func spaceKindName(row *frontendv1.RosterOpenRow) string {
	switch row.GetSpace().GetKind().(type) {
	case nil:
		if row.GetSpace() == nil {
			return "none"
		}
		return "unset"
	case *frontendv1.RosterOpenRowSpace_Repository:
		return "repository"
	case *frontendv1.RosterOpenRowSpace_Subsection:
		return "subsection"
	case *frontendv1.RosterOpenRowSpace_OneShots:
		return "one_shots"
	case *frontendv1.RosterOpenRowSpace_MergeQueue:
		return "merge_queue"
	default:
		return "unknown"
	}
}

func TestTheRepositorysLeadIsDrawnAsItsHeader(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(registry(workspace("w1", "one")))

	// Assert
	space := latest(t, r).GetRepository().GetSpaces()[0]
	if got := rosterwalk.RowID(space.GetRow()); got != string(repositoryLeadID(repo)) {
		t.Fatalf("the repository's row is %q's, want its lead's", got)
	}
	if got := spaceKindName(space); got != "repository" {
		t.Fatalf("the header's kind = %s, want repository", got)
	}
	if got := space.GetSpace().GetName().GetText(); got != repo.Name {
		t.Fatalf("the header's name = %q, want the repository's %q, never the lead's own", got, repo.Name)
	}
	if got := space.GetSpace().GetRepository().GetKey().GetRepository().GetId(); got != string(repo.ID) {
		t.Fatalf("the header's key = %q, want %q", got, repo.ID)
	}
	if space.GetSpace().GetRepository().GetDivergence() == nil {
		t.Fatal("the repository's header carries no divergence, want the pending arm at least")
	}
}

func TestASpacesHeaderTakesNoTab(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	later := subsection("sub-later", "later", 1)
	reg := registry(placed(workspace("w1", "one"), 1), in(placed(workspace("w2", "two"), 2), later))
	reg.Subsections = []wsm.Subsection{later}

	// Act
	r.SetRegistry(reg)

	// Assert: both headers are untabbed and uncovered, and the members number
	// from 1 with no gap.
	roster := latest(t, r)
	for _, id := range []ids.WorkspaceID{repositoryLeadID(repo), "sub-later"} {
		header := openRowOf(t, roster, id)
		if header.GetTab().GetUntabbed() == nil {
			t.Errorf("%s's header tab = %v, want untabbed", id, header.GetTab())
		}
		if got := foldCoverName(header); got != "uncovered" {
			t.Errorf("%s's header cover = %s, want uncovered", id, got)
		}
	}
	for id, want := range map[ids.WorkspaceID]uint32{"w1": 1, "w2": 2} {
		if got := openRowOf(t, roster, id).GetTab().GetNumbered().GetNumber(); got != want {
			t.Errorf("%s's tab = %d, want %d", id, got, want)
		}
	}
}

func TestTheTabBarHoldsNoLead(t *testing.T) {
	// Arrange
	later := subsection("sub-later", "later", 1)
	reg := registry(in(workspace("w1", "one"), later))
	reg.Subsections = []wsm.Subsection{later}

	// Act
	tabs := sidebar.Tabs(withSpaceLeads(reg), dlog.NewTestLogger())

	// Assert
	if len(tabs) != 1 || tabs[0].Workspace.ID != "w1" {
		t.Fatalf("tabs = %v, want w1's alone", tabs)
	}
}

func TestASubsectionsLeadIsDrawnAsItsHeaderHoldingItsMembers(t *testing.T) {
	tests := []struct {
		name     string
		oneShots bool
		want     string
	}{
		{name: "a subsection", want: "subsection"},
		{name: "the one-shots space", oneShots: true, want: "one_shots"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			sub := subsection("sub-1", "Release notes", 1)
			sub.OneShots = tt.oneShots
			reg := registry(in(workspace("w1", "one"), sub))
			reg.Subsections = []wsm.Subsection{sub}

			// Act
			r.SetRegistry(reg)

			// Assert
			header := openRowOf(t, latest(t, r), "sub-1")
			if got := spaceKindName(header); got != tt.want {
				t.Fatalf("the header's kind = %s, want %s", got, tt.want)
			}
			if got := header.GetSpace().GetName().GetText(); got != "Release notes" {
				t.Fatalf("the header's name = %q, want the subsection's", got)
			}
			key := header.GetSpace().GetSubsection().GetKey()
			if tt.oneShots {
				key = header.GetSpace().GetOneShots().GetKey()
			}
			if got := key.GetSubsectionId(); got != "sub-1" {
				t.Fatalf("the header's key = %q, want the lead's id sub-1", got)
			}
			if got := rowNames(innerRows(header.GetChildren())); !equal(got, []string{"one"}) {
				t.Fatalf("the header's members = %v, want [one]", got)
			}
		})
	}
}

func TestTheWorkspacesALeadCreatedComeFirstInItsSpace(t *testing.T) {
	// Arrange: the repository's lead created w-own; w-loose was filed there.
	r, _ := newResolver(t)
	lead := leadOf(placed(workspace("w-lead", "main"), 1), wsm.SpaceRepository)
	reg := registry(lead, placed(workspace("w-loose", "loose"), 2), childOf(placed(workspace("w-own", "own"), 3), lead))

	// Act
	r.SetRegistry(reg)

	// Assert
	if got := entryShape(latest(t, r).GetRepository().GetSpaces()[0]); !equal(got, []string{"own", "loose"}) {
		t.Fatalf("the repository's members = %v, want [own loose]: the lead's own first", got)
	}
}

func TestTheMergeQueuesLeadIsDrawnOnlyWhileItHoldsRows(t *testing.T) {
	tests := []struct {
		name      string
		withFix   bool
		wantShape []string
	}{
		{name: "with a fix it dispatched, at the bottom of its repository", withFix: true, wantShape: []string{"one", "[Merge queue: fix]"}},
		{name: "with no member, no header at all", wantShape: []string{"one"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			mediator := leadOf(placed(workspace("w-mq", "deploy-mediator"), 1), wsm.SpaceMergeQueue)
			workspaces := []wsm.Workspace{mediator, placed(workspace("w1", "one"), 2)}
			if tt.withFix {
				workspaces = append(workspaces, childOf(placed(workspace("w-fix", "fix"), 3), mediator))
			}

			// Act
			r.SetRegistry(registry(workspaces...))

			// Assert
			space := latest(t, r).GetRepository().GetSpaces()[0]
			if got := entryShape(space); !equal(got, tt.wantShape) {
				t.Fatalf("the repository's members = %v, want %v", got, tt.wantShape)
			}
			if !tt.withFix {
				return
			}
			if got := spaceKindName(openRowOf(t, latest(t, r), "w-mq")); got != "merge_queue" {
				t.Fatalf("the mediator's header kind = %s, want merge_queue", got)
			}
		})
	}
}

func TestASubsectionsHeaderIsDrawnUnderAFoldedRepository(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	later := subsection("sub-later", "later", 2)
	reg := registry(placed(workspace("w1", "one"), 1), in(placed(workspace("w2", "two"), 3), later))
	reg.Subsections = []wsm.Subsection{later}
	reg.Repositories[0].Folded = true
	r.SetRegistry(reg)

	// Act
	liveRegistry(r, withSpaceLeads(reg))

	// Assert: the folded repository hides w1, and neither the header nor its
	// member answers to the repository's fold.
	roster := latest(t, r)
	for id, want := range map[ids.WorkspaceID]string{"w1": "hidden", "sub-later": "uncovered", "w2": "uncovered"} {
		if got := foldCoverName(openRowOf(t, roster, id)); got != want {
			t.Errorf("%s's cover = %s, want %s", id, got, want)
		}
	}
}

func TestASubsectionWithNoVisibleMembersIsDrawnOnlyUnderAnUnfoldedRepository(t *testing.T) {
	sub := func(id string, folded bool) wsm.Subsection {
		s := subsection(id, id, 1)
		s.Folded = folded
		return s
	}
	tests := []struct {
		name       string
		repoFolded bool
		sub        wsm.Subsection
		members    func(sub wsm.Subsection) []wsm.Workspace
		want       []string
	}{
		{name: "an empty subsection under an unfolded repository is drawn", sub: sub("notes", false), want: []string{"[notes:]"}},
		{name: "an empty subsection under a folded repository is hidden", repoFolded: true, sub: sub("notes", false), want: nil},
		{
			name: "a folded subsection whose members are all hidden under a folded repository is hidden", repoFolded: true, sub: sub("notes", true),
			members: func(s wsm.Subsection) []wsm.Workspace { return []wsm.Workspace{in(workspace("wa", "wa"), s)} },
			want:    nil,
		},
		{
			name: "a folded subsection whose members are all hidden under an unfolded repository is drawn", sub: sub("notes", true),
			members: func(s wsm.Subsection) []wsm.Workspace { return []wsm.Workspace{in(workspace("wa", "wa"), s)} },
			want:    []string{"[notes: wa]"},
		},
		{
			name: "a subsection with a visible member under a folded repository is drawn", repoFolded: true, sub: sub("notes", false),
			members: func(s wsm.Subsection) []wsm.Workspace { return []wsm.Workspace{in(workspace("wa", "wa"), s)} },
			want:    []string{"[notes: wa]"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			var members []wsm.Workspace
			if tt.members != nil {
				members = tt.members(tt.sub)
			}
			reg := registry(members...)
			reg.Subsections = []wsm.Subsection{tt.sub}
			reg.Repositories[0].Folded = tt.repoFolded

			// Act
			r.SetRegistry(reg)
			liveRegistry(r, withSpaceLeads(reg))

			// Assert
			if got := entryShape(latest(t, r).GetRepository().GetSpaces()[0]); !equal(got, tt.want) {
				t.Fatalf("the repository's members = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAFoldedSubsectionHidesItsMembers(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	later := subsection("sub-later", "later", 1)
	later.Folded = true
	reg := registry(in(workspace("w1", "one"), later))
	reg.Subsections = []wsm.Subsection{later}
	r.SetRegistry(reg)

	// Act
	liveRegistry(r, withSpaceLeads(reg))

	// Assert
	header := openRowOf(t, latest(t, r), "sub-later")
	if header.GetChildrenFold().GetCollapsed() == nil {
		t.Fatalf("the header's fold = %v, want collapsed", header.GetChildrenFold())
	}
	if got := header.GetFoldHides().GetWorkspaces(); got != 1 {
		t.Fatalf("the header's fold indicator = %d, want 1", got)
	}
	if got := foldCoverName(openRowOf(t, latest(t, r), "w1")); got != "hidden" {
		t.Fatalf("w1's cover = %s, want hidden", got)
	}
}

func TestAnUnselectedLeadOfAnUnfoldedRepositoryIsVisibleAndASelectedOneIsSelected(t *testing.T) {
	tests := []struct {
		name     string
		selected ids.WorkspaceID
		want     string
	}{
		{name: "unselected", selected: "w1", want: "unselected_visible"},
		{name: "selected", selected: repositoryLeadID(repo), want: "selected"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := registry(workspace("w1", "one"))

			// Act
			r.SetRegistrySelected(reg, tt.selected, sidebar.SelectStamp{})
			liveRegistry(r, reg)

			// Assert
			if got := visibilities(t, r)[string(repositoryLeadID(repo))]; got != tt.want {
				t.Fatalf("the lead's visibility = %s, want %s", got, tt.want)
			}
		})
	}
}

func TestARepositoryLeadIsDrawnAsItsHeaderWhateverItsOwnState(t *testing.T) {
	tests := []struct {
		name string
		mark func(ws *wsm.Workspace)
	}{
		{name: "backlogged", mark: func(ws *wsm.Workspace) { ws.Backlogged = true }},
		{name: "closed", mark: func(ws *wsm.Workspace) { ws.Finished = true }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			lead := leadOf(workspace("w-lead", "main"), wsm.SpaceRepository)
			tt.mark(&lead)

			// Act
			r.SetRegistry(registry(lead, workspace("w1", "one")))

			// Assert
			push := latestPush(t, r)
			if got := spaceKindName(openRowOf(t, push.GetWorkspaces(), "w-lead")); got != "repository" {
				t.Fatalf("the lead's row kind = %s, want the repository's header", got)
			}
			if rowFor(backlogRows(push.GetWorkspaces()), "w-lead") != nil {
				t.Fatal("the lead is listed in the backlog too")
			}
			if rowFor(rosterwalk.ClosedRows(push.GetFinished()), "w-lead") != nil {
				t.Fatal("the lead is listed in the closed stream too")
			}
		})
	}
}

func TestARepositoryWithNoLeadFailsHard(t *testing.T) {
	// Arrange: a registry the store can never hold, its repository leaderless.
	reg := sidebar.Registry{Workspaces: []wsm.Workspace{workspace("w1", "one")}, Repositories: []wsm.Repository{repo}}
	log := dlog.NewTestSurfaces()
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("Tabs drew a repository with no lead, want a panic")
		}
		if !hasError(log.Records(), "daemon.sidebar.tabs") {
			t.Fatal("the broken tree was not recorded at error")
		}
	}()

	// Act
	sidebar.Tabs(reg, log.Global())
}

func TestTheOpenCountLeavesOutTheHeaders(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	later := subsection("sub-later", "later", 1)
	reg := registry(workspace("w1", "one"), in(workspace("w2", "two"), later))
	reg.Subsections = []wsm.Subsection{later}

	// Act
	r.SetRegistry(reg)

	// Assert
	if got := latest(t, r).GetRepository().GetOpenCount().GetWorkspaces(); got != 2 {
		t.Fatalf("open count = %d, want 2 workspaces, no header among them", got)
	}
}

func TestTheOneShotsSpaceStandsAtTheBottomOfItsRepository(t *testing.T) {
	// Arrange: the one-shots space arranged first, a subsection and a row after it.
	r, _ := newResolver(t)
	shots := subsection("sub-shots", "One-shots", 1)
	shots.OneShots = true
	later := subsection("sub-later", "later", 2)
	mediator := leadOf(placed(workspace("w-mq", "deploy-mediator"), 5), wsm.SpaceMergeQueue)
	reg := registry(in(placed(workspace("w1", "one"), 1), shots), in(placed(workspace("w2", "two"), 2), later),
		placed(workspace("w3", "three"), 3), mediator, childOf(placed(workspace("w-fix", "fix"), 6), mediator))
	reg.Subsections = []wsm.Subsection{shots, later}

	// Act
	r.SetRegistry(reg)

	// Assert
	// A subsection with no slot stands below the rows (wsm.Walk).
	want := []string{"three", "[later: two]", "[One-shots: one]", "[Merge queue: fix]"}
	if got := entryShape(latest(t, r).GetRepository().GetSpaces()[0]); !equal(got, want) {
		t.Fatalf("the repository's members = %v, want %v", got, want)
	}
}

func TestASubsectionsHeaderCountsItsHiddenWorkspaces(t *testing.T) {
	sub := func(folded bool) wsm.Subsection {
		s := subsection("sub-notes", "Release notes", 1)
		s.Folded = folded
		return s
	}
	member := func(id string, folded bool) wsm.Workspace {
		return in(workspace(id, id), sub(folded))
	}
	child := func(id string, parent ids.WorkspaceID, folded bool) wsm.Workspace {
		ws := member(id, folded)
		ws.Parent = &parent
		return ws
	}
	foldedMember := func(id string, folded bool) wsm.Workspace {
		ws := member(id, folded)
		ws.ChildrenFolded = true
		return ws
	}
	tests := []struct {
		name    string
		folded  bool
		members func(folded bool) []wsm.Workspace
		working []ids.WorkspaceID
		want    uint32
	}{
		{name: "an empty subsection counts none", members: func(bool) []wsm.Workspace { return nil }},
		{
			name:    "an unfolded subsection whose members are all drawn counts none",
			members: func(f bool) []wsm.Workspace { return []wsm.Workspace{member("wa", f), member("wb", f)} },
		},
		{
			name:   "a folded subsection counts every member its fold hides",
			folded: true,
			members: func(f bool) []wsm.Workspace {
				return []wsm.Workspace{member("wa", f), member("wb", f), member("wc", f)}
			},
			want: 3,
		},
		{
			name:   "a folded subsection does not count the members it still draws",
			folded: true,
			members: func(f bool) []wsm.Workspace {
				return []wsm.Workspace{member("wa", f), member("wb", f), member("wc", f), member("wd", f), member("we", f)}
			},
			working: []ids.WorkspaceID{"wa", "wb"},
			want:    3,
		},
		{
			name:   "a folded subsection counts the hidden children of a member it draws",
			folded: true,
			members: func(f bool) []wsm.Workspace {
				return []wsm.Workspace{member("wa", f), child("wa-kid", "wa", f), member("wb", f)}
			},
			working: []ids.WorkspaceID{"wa"},
			want:    2,
		},
		{
			name:   "an unfolded subsection counts what a folded member hides",
			folded: false,
			members: func(f bool) []wsm.Workspace {
				return []wsm.Workspace{foldedMember("wa", f), child("wa-kid", "wa", f), child("wa-kid2", "wa", f), member("wb", f)}
			},
			want: 2,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := arrange(t)
			reg := func() sidebar.Registry {
				reg := registry(tt.members(tt.folded)...)
				reg.Subsections = []wsm.Subsection{sub(tt.folded)}
				return reg
			}
			r.SetRegistry(reg())
			liveRegistry(r, reg())

			// Act
			for _, ws := range tt.working {
				working(r, ws)
			}

			// Assert
			header := openRowOf(t, latest(t, r), "sub-notes").GetSpace().GetSubsection()
			if header.GetCount() == nil || header.GetCount().GetHidden() != tt.want {
				t.Fatalf("the subsection's count = %v, want %d hidden", header.GetCount(), tt.want)
			}
		})
	}
}

func TestTheOneShotsHeaderCountsItsHiddenWorkspaces(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
		want   uint32
	}{
		{name: "an unfolded one-shots space counts none", want: 0},
		{name: "a folded one-shots space counts its hidden members", folded: true, want: 2},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := arrange(t)
			shots := subsection("sub-shots", "One-shots", 1)
			shots.OneShots = true
			shots.Folded = tt.folded
			reg := registry(in(placed(workspace("w1", "one"), 1), shots), in(placed(workspace("w2", "two"), 2), shots))
			reg.Subsections = []wsm.Subsection{shots}

			// Act
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Assert
			header := openRowOf(t, latest(t, r), ids.WorkspaceID(shots.ID)).GetSpace().GetOneShots()
			if header.GetCount() == nil || header.GetCount().GetHidden() != tt.want {
				t.Fatalf("the one-shots count = %v, want %d hidden", header.GetCount(), tt.want)
			}
		})
	}
}

func TestARowSaysWhetherItIsDrawnInsideTheOneShotsSpace(t *testing.T) {
	tests := []struct {
		name string
		ws   ids.WorkspaceID
		want bool
	}{
		{name: "a one-shot inside the space", ws: "w-inside", want: true},
		{name: "a workspace nested under a member", ws: "w-nested", want: true},
		{name: "a one-shot placed outside the space", ws: "w-outside", want: false},
		{name: "a workspace in no space", ws: "w-plain", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			shots := subsection("sub-shots", "One-shots", 1)
			shots.OneShots = true
			inside := in(placed(workspace("w-inside", "inside"), 1), shots)
			inside.OneShot = true
			outside := placed(workspace("w-outside", "outside"), 2)
			outside.OneShot = true
			reg := registry(inside, in(childOf(placed(workspace("w-nested", "nested"), 3), inside), shots), outside, placed(workspace("w-plain", "plain"), 4))
			reg.Subsections = []wsm.Subsection{shots}

			// Act
			r.SetRegistry(reg)

			// Assert
			if got := openRowOf(t, latest(t, r), tt.ws).GetRow().GetOneShotsMember() != nil; got != tt.want {
				t.Fatalf("one_shots_member present = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestARowLeavingTheOneShotsSpaceDropsItsMemberMarker(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	shots := subsection("sub-shots", "One-shots", 1)
	shots.OneShots = true
	member := in(placed(workspace("w-shot", "shot"), 1), shots)
	member.OneShot = true
	other := in(placed(workspace("w-other", "other"), 2), shots)
	reg := registry(member, other)
	reg.Subsections = []wsm.Subsection{shots}
	r.SetRegistry(reg)

	// Act
	moved := placed(workspace("w-shot", "shot"), 1)
	moved.OneShot = true
	after := registry(moved, other)
	after.Subsections = []wsm.Subsection{shots}
	r.SetRegistry(after)

	// Assert
	if got := openRowOf(t, latest(t, r), "w-shot").GetRow().GetOneShotsMember(); got != nil {
		t.Fatalf("one_shots_member = %v after the row left the space, want none", got)
	}
}

func TestAnEmptyRepositoryStatesItsFoldAndItsLeadsPageFollowsIt(t *testing.T) {
	tests := []struct {
		name           string
		folded         bool
		wantFold       string
		wantVisibility string
	}{
		{name: "unfolded keeps its lead loaded", folded: false, wantFold: "expanded", wantVisibility: "unselected_visible"},
		{name: "folded lets its lead unload", folded: true, wantFold: "collapsed", wantVisibility: "not_visible"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := registry()
			reg.Repositories[0].Folded = tt.folded

			// Act
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Assert
			lead := repositoryLeadID(repo)
			fold := openRowOf(t, latestPush(t, r).GetWorkspaces(), lead).GetChildrenFold()
			got := "none"
			switch {
			case fold.GetCollapsed() != nil:
				got = "collapsed"
			case fold.GetExpanded() != nil:
				got = "expanded"
			}
			if got != tt.wantFold {
				t.Fatalf("the empty repository's fold = %s, want %s", got, tt.wantFold)
			}
			if got := visibilities(t, r)[string(lead)]; got != tt.wantVisibility {
				t.Fatalf("the lead's visibility = %s, want %s", got, tt.wantVisibility)
			}
		})
	}
}
