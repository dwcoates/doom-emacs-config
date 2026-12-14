package rosterwalk

import (
	"slices"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
)

// row is a shared roster row for id.
func row(id string) *frontendv1.RosterRow {
	return &frontendv1.RosterRow{Workspace: &frontendv1.RosterRowWorkspace{Workspace: &workspacev1.WorkspaceRef{Id: id}}}
}

// open is an open row for id with children.
func open(id string, children ...*frontendv1.RosterOpenRow) *frontendv1.RosterOpenRow {
	return &frontendv1.RosterOpenRow{Row: row(id), Children: children}
}

// withBlocks is ROW with one repository block per entry of BLOCKS, each the
// rows given, in order.
func withBlocks(row *frontendv1.RosterOpenRow, blocks ...[]*frontendv1.RosterOpenRow) *frontendv1.RosterOpenRow {
	for _, rows := range blocks {
		row.RepositoryBlocks = append(row.RepositoryBlocks, &frontendv1.RosterOpenRowRepositoryBlock{Rows: rows})
	}
	return row
}

// backlogRow is a backlogged row for id.
func backlogRow(id string) *frontendv1.RosterBacklogRow {
	return &frontendv1.RosterBacklogRow{Row: row(id)}
}

// ids names the workspace ids of rows, in order.
func ids(rows []*frontendv1.RosterRow) []string {
	var out []string
	for _, r := range rows {
		out = append(out, r.GetWorkspace().GetWorkspace().GetId())
	}
	return out
}

// openIDs names the workspace ids of open rows, in order.
func openIDs(rows []*frontendv1.RosterOpenRow) []string {
	var out []string
	for _, r := range rows {
		out = append(out, r.GetRow().GetWorkspace().GetWorkspace().GetId())
	}
	return out
}

// spaces is a roster whose repository view holds the repository leads ROWS,
// each a space with its members as children.
func spaces(rows ...*frontendv1.RosterOpenRow) *frontendv1.WorkspaceRoster {
	return &frontendv1.WorkspaceRoster{Repository: &frontendv1.RosterRepositoryView{Spaces: rows}}
}

func TestFlattenOpen(t *testing.T) {
	cases := []struct {
		name string
		rows []*frontendv1.RosterOpenRow
		want []string
	}{
		{name: "an empty region lists nothing", rows: nil, want: nil},
		{name: "flat rows keep their order", rows: []*frontendv1.RosterOpenRow{open("a"), open("b")}, want: []string{"a", "b"}},
		{name: "a child follows its parent, before the parent's next sibling",
			rows: []*frontendv1.RosterOpenRow{open("a", open("a1")), open("b")}, want: []string{"a", "a1", "b"}},
		{name: "a grandchild is listed at its depth",
			rows: []*frontendv1.RosterOpenRow{open("a", open("a1", open("a1x")), open("a2"))}, want: []string{"a", "a1", "a1x", "a2"}},
		{name: "a block's rows follow the own-repository children, block by block",
			rows: []*frontendv1.RosterOpenRow{withBlocks(open("a", open("a1")),
				[]*frontendv1.RosterOpenRow{open("x1"), open("x2")}, []*frontendv1.RosterOpenRow{open("y1")}), open("b")},
			want: []string{"a", "a1", "x1", "x2", "y1", "b"}},
		{name: "a block row's own family is listed under it",
			rows: []*frontendv1.RosterOpenRow{withBlocks(open("a"), []*frontendv1.RosterOpenRow{open("x1", open("x1c"))})},
			want: []string{"a", "x1", "x1c"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := openIDs(FlattenOpen(tc.rows))

			// Assert.
			if !slices.Equal(got, tc.want) {
				t.Fatalf("FlattenOpen = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestOpenFamilyListsChildrenThenEveryBlocksRows(t *testing.T) {
	// Arrange.
	parent := withBlocks(open("p", open("own")), []*frontendv1.RosterOpenRow{open("x")}, []*frontendv1.RosterOpenRow{open("y")})

	// Act.
	got := openIDs(OpenFamily(parent))

	// Assert.
	if want := []string{"own", "x", "y"}; !slices.Equal(got, want) {
		t.Fatalf("OpenFamily = %v, want %v", got, want)
	}
}

func TestOpenRowsWalksTheSpacesInOrder(t *testing.T) {
	// Arrange.
	roster := spaces(open("repo-a", open("a"), open("sub", open("b"))), open("repo-c", open("c")))

	// Act / Assert.
	if got, want := openIDs(OpenRows(roster)), []string{"repo-a", "a", "sub", "b", "repo-c", "c"}; !slices.Equal(got, want) {
		t.Fatalf("OpenRows = %v, want %v", got, want)
	}
}

func TestAllRows(t *testing.T) {
	tests := []struct {
		name string
		push *frontendv1.RosterPush
		want []string
	}{
		{
			name: "open then backlogged then closed, each open family under its parent",
			push: &frontendv1.RosterPush{
				Workspaces: &frontendv1.WorkspaceRoster{
					Repository: &frontendv1.RosterRepositoryView{Spaces: []*frontendv1.RosterOpenRow{open("o", open("o1"))}},
					Backlog:    &frontendv1.RosterBacklogSection{BacklogRows: &frontendv1.RosterBacklogRows{Rows: []*frontendv1.RosterBacklogRow{backlogRow("h"), backlogRow("h1")}}},
				},
				Finished: &frontendv1.RosterFinishedRows{Rows: []*frontendv1.RosterFinishedRow{{Row: row("c")}}},
			},
			want: []string{"o", "o1", "h", "h1", "c"},
		},
		{
			name: "a push with no closed stream lists the workspaces stream alone",
			push: &frontendv1.RosterPush{Workspaces: &frontendv1.WorkspaceRoster{
				Repository: &frontendv1.RosterRepositoryView{Spaces: []*frontendv1.RosterOpenRow{open("o")}},
			}},
			want: []string{"o"},
		},
		{
			name: "a push with no workspaces stream lists the closed stream alone",
			push: &frontendv1.RosterPush{Finished: &frontendv1.RosterFinishedRows{Rows: []*frontendv1.RosterFinishedRow{{Row: row("c")}}}},
			want: []string{"c"},
		},
		{
			name: "the merged summary contributes no row",
			push: &frontendv1.RosterPush{RecentlyMerged: &frontendv1.RosterMergedSection{Groups: []*frontendv1.RosterMergedRepoGroup{{}}}},
			want: nil,
		},
		{name: "an empty push lists none", push: &frontendv1.RosterPush{}, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := ids(AllRows(tt.push))

			// Assert.
			if !slices.Equal(got, tt.want) {
				t.Fatalf("AllRows = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestClosedRowsListsTheClosedStreamInOrder(t *testing.T) {
	// Arrange.
	closed := &frontendv1.RosterFinishedRows{Rows: []*frontendv1.RosterFinishedRow{{Row: row("a")}, {Row: row("b")}}}

	// Act / Assert.
	if got, want := ids(ClosedRows(closed)), []string{"a", "b"}; !slices.Equal(got, want) {
		t.Fatalf("ClosedRows = %v, want %v", got, want)
	}
}

// header is an open row for id drawn as a subsection's header.
func header(id string, children ...*frontendv1.RosterOpenRow) *frontendv1.RosterOpenRow {
	row := open(id, children...)
	row.Space = &frontendv1.RosterOpenRowSpace{Kind: &frontendv1.RosterOpenRowSpace_Subsection{Subsection: &frontendv1.RosterOpenRowSpaceSubsection{}}}
	return row
}

func TestMembersListsEveryMemberRowAndHeaderInDrawnOrder(t *testing.T) {
	// Arrange
	space := open("repo", open("a", open("a1")), header("sub", open("b")), open("c"))

	// Act / Assert
	if got, want := openIDs(Members(space)), []string{"a", "sub", "c"}; !slices.Equal(got, want) {
		t.Fatalf("Members = %v, want %v", got, want)
	}
}

func TestMemberRowsListsTheMembersThatAreNoHeader(t *testing.T) {
	// Arrange
	space := open("repo", open("a", open("a1")), header("sub", open("b")), open("c"))

	// Act / Assert
	if got, want := openIDs(MemberRows(space)), []string{"a", "c"}; !slices.Equal(got, want) {
		t.Fatalf("MemberRows = %v, want %v", got, want)
	}
}

func TestMemberSpacesListsTheMembersThatAreHeaders(t *testing.T) {
	// Arrange
	space := open("repo", open("a"), header("sub", open("b")), header("one-shots"))

	// Act / Assert
	if got, want := openIDs(MemberSpaces(space)), []string{"sub", "one-shots"}; !slices.Equal(got, want) {
		t.Fatalf("MemberSpaces = %v, want %v", got, want)
	}
}

// mergeQueueHeader is a merge queue space's header holding CHILDREN.
func mergeQueueHeader(id string, children ...*frontendv1.RosterOpenRow) *frontendv1.RosterOpenRow {
	row := open(id, children...)
	row.Space = &frontendv1.RosterOpenRowSpace{Kind: &frontendv1.RosterOpenRowSpace_MergeQueue{MergeQueue: &frontendv1.RosterOpenRowSpaceMergeQueue{}}}
	return row
}

func TestMemberSubsectionsListsOnlyTheSubsectionHeaders(t *testing.T) {
	tests := []struct {
		name  string
		space *frontendv1.RosterOpenRow
		want  []string
	}{
		{name: "subsections in drawn order, the merge queue left out",
			space: open("repo", open("a"), header("sub", open("b")), header("later"), mergeQueueHeader("queue")), want: []string{"sub", "later"}},
		{name: "an empty merge queue alone is no subsection", space: open("repo", open("a"), mergeQueueHeader("queue"))},
		{name: "no member space", space: open("repo", open("a"))},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := openIDs(MemberSubsections(tt.space))

			// Assert
			if !slices.Equal(got, tt.want) {
				t.Fatalf("MemberSubsections = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestWorkspaceRowsWalksEveryRowButTheHeaders(t *testing.T) {
	// Arrange
	rows := []*frontendv1.RosterOpenRow{header("repo", open("a", open("a1")), header("sub", open("b")))}

	// Act / Assert
	if got, want := openIDs(WorkspaceRows(rows)), []string{"a", "a1", "b"}; !slices.Equal(got, want) {
		t.Fatalf("WorkspaceRows = %v, want %v", got, want)
	}
}

func TestFindOpenFindsARowAtAnyDepth(t *testing.T) {
	tree := []*frontendv1.RosterOpenRow{open("lead", withBlocks(open("sub", open("deep")), []*frontendv1.RosterOpenRow{open("x")}))}
	tests := []struct {
		name string
		id   string
		want string
	}{
		{"a root", "lead", "lead"},
		{"a child", "sub", "sub"},
		{"a grandchild", "deep", "deep"},
		{"a block's row", "x", "x"},
		{"no such row", "gone", ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := FindOpen(tree, tt.id)

			// Assert.
			if RowID(got.GetRow()) != tt.want {
				t.Fatalf("FindOpen(%q) = %q, want %q", tt.id, RowID(got.GetRow()), tt.want)
			}
		})
	}
}

func TestSpaceHoldsItsLeadAndItsFamilyAtAnyDepth(t *testing.T) {
	space := withBlocks(open("sub", open("member", open("child"))), []*frontendv1.RosterOpenRow{open("x")})
	tests := []struct {
		name string
		id   string
		want bool
	}{
		{"its lead", "sub", true},
		{"a member", "member", true},
		{"a member's child", "child", true},
		{"a block's row", "x", true},
		{"a row outside", "outside", false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := SpaceHolds(space, tt.id)

			// Assert.
			if got != tt.want {
				t.Fatalf("SpaceHolds(%q) = %v, want %v", tt.id, got, tt.want)
			}
		})
	}
}
