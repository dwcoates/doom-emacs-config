package wsm

import (
	"context"
	"database/sql"
	"errors"
	"slices"
	"testing"

	"agent-repld/internal/dlog"
)

// storedParentOf reads WS's stored parent and whether that parent follows it.
func storedParentOf(t *testing.T, s *store, ws WorkspaceID) (string, bool) {
	t.Helper()
	var parent sql.NullString
	var follows bool
	if err := s.db().QueryRowContext(context.Background(), `SELECT parent_id, parent_follows FROM workspaces WHERE id = ?`, ws).Scan(&parent, &follows); err != nil {
		t.Fatalf("read %s's parent: %v", ws, err)
	}
	return parent.String, follows
}

// repositoryLeadOf reads the lead of REPO's own space.
func repositoryLeadOf(t *testing.T, s *store, repo RepoID) WorkspaceID {
	t.Helper()
	lead, err := repositoryLead(context.Background(), s.db(), repo)
	if err != nil {
		t.Fatalf("repositoryLead: %v", err)
	}
	return lead
}

func TestSpaceSlug(t *testing.T) {
	tests := []struct{ name, want string }{
		{name: "Sidebar", want: "sidebar"},
		{name: "GR Monthly Limit", want: "gr-monthly-limit"},
		{name: "  --Mixed__Case 42!  ", want: "mixed-case-42"},
		{name: "!!!", want: "space"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := spaceSlug(tt.name)

			// Assert
			if got != tt.want {
				t.Fatalf("spaceSlug(%q) = %q, want %q", tt.name, got, tt.want)
			}
		})
	}
}

func TestPlannedLeadWorktree(t *testing.T) {
	// Act
	branch, dir := plannedLeadWorktree("/src/doom", "One-shots", "84ec83038d9348c3")

	// Assert: under the repository's sibling worktrees directory, named so no
	// other workspace's branch or directory can share it.
	if branch != "space-one-shots-84ec8303" || dir != "/src/doom-worktrees/space-one-shots-84ec8303" {
		t.Fatalf("plannedLeadWorktree = %q, %q", branch, dir)
	}
}

func TestBuiltInSpaces(t *testing.T) {
	for kind, want := range map[SpaceKind]bool{
		LeadsNothing: false, SpaceRepository: false, SpaceSubsection: false, SpaceMergeQueue: true, SpaceOneShots: true,
	} {
		t.Run(string(kind), func(t *testing.T) {
			// Act / Assert
			if got := kind.BuiltIn(); got != want {
				t.Fatalf("BuiltIn() = %v, want %v", got, want)
			}
		})
	}
}

func TestCreateSubsectionWritesItsLeadOwingItsWorktree(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	ws := registerIn(t, s, repoDir, "one", nil)

	// Act
	sub := mustSubsection(t, s, ws.Repo, "Sidebar")

	// Assert
	lead, err := s.Workspace(context.Background(), WorkspaceID(sub.ID))
	if err != nil {
		t.Fatalf("Workspace(lead): %v", err)
	}
	repos, err := s.ListRepositories(context.Background())
	if err != nil || len(repos) != 1 {
		t.Fatalf("ListRepositories = %+v, %v", repos, err)
	}
	branch, dir := plannedLeadWorktree(repos[0].Dir, "Sidebar", lead.ID)
	if lead.Leads != SpaceSubsection || lead.Name != "Sidebar" || !lead.WorktreeOwed() || lead.Branch != branch || lead.Dir != dir || lead.ParentBranch != "master" {
		t.Fatalf("lead = %+v, want a subsection lead named Sidebar owing its worktree at %s on %s", lead, dir, branch)
	}
	if parent, follows := storedParentOf(t, s, lead.ID); parent != string(repositoryLeadOf(t, s, ws.Repo)) || follows {
		t.Fatalf("lead's parent = %s (follows %v), want its repository lead's quiet child", parent, follows)
	}
	if listed, ok := listedSubsection(t, s, sub.ID); !ok || listed.Name != "Sidebar" || listed.Place != 1 {
		t.Fatalf("listed = %+v (present %v), want Sidebar first", listed, ok)
	}
}

func TestRenameSubsectionRenamesItsLead(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)
	sub := mustSubsection(t, s, ws.Repo, "Old")

	// Act
	err := s.RenameSubsection(context.Background(), sub.ID, " New ")

	// Assert
	lead, readErr := s.Workspace(context.Background(), WorkspaceID(sub.ID))
	if err != nil || readErr != nil || lead.Name != "New" {
		t.Fatalf("RenameSubsection = %v; lead = %q, %v; want the lead named New", err, lead.Name, readErr)
	}
}

func TestRenameSubsectionRefusesAnUnknownSubsection(t *testing.T) {
	// Arrange: an ordinary workspace's id is no subsection's.
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)

	// Act
	err := s.RenameSubsection(context.Background(), SubsectionID(ws.ID), "New")

	// Assert
	if !errors.Is(err, ErrUnknownSubsection) {
		t.Fatalf("RenameSubsection = %v, want ErrUnknownSubsection", err)
	}
}

func TestDeleteSubsectionClosesItsLeadAndFilesItsMembersInTheRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)
	sub := mustSubsection(t, s, ws.Repo, "Sidebar")
	mustPlace(t, s, ws.ID, &sub.ID, AtEnd{})

	// Act
	err := s.DeleteSubsection(context.Background(), sub.ID)

	// Assert
	if err != nil {
		t.Fatalf("DeleteSubsection: %v", err)
	}
	lead, err := s.Workspace(context.Background(), WorkspaceID(sub.ID))
	if err != nil || !lead.Closed || lead.Closure == nil || lead.Closure.By != CloseByDaemon {
		t.Fatalf("lead = closed %v (%+v), %v; want it closed by the daemon, findable", lead.Closed, lead.Closure, err)
	}
	if parent, follows := storedParentOf(t, s, ws.ID); parent != string(repositoryLeadOf(t, s, ws.Repo)) || follows {
		t.Fatalf("member's parent = %s (follows %v), want its repository lead's quiet child", parent, follows)
	}
	if got := subsectionOf(t, s, ws.ID); got != nil {
		t.Fatalf("member sits in subsection %s, want none", *got)
	}
	if _, ok := listedSubsection(t, s, sub.ID); ok {
		t.Fatal("the deleted subsection is still listed")
	}
}

func TestAnEmptiedAgentSubsectionClosesItsLead(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	creator := registerIn(t, s, repoDir, "creator", nil)
	member := registerIn(t, s, repoDir, "member", nil)
	sub, err := s.CreateAgentSubsection(context.Background(), creator.ID, "Agent's", []WorkspaceID{member.ID})
	if err != nil {
		t.Fatalf("CreateAgentSubsection: %v", err)
	}

	// Act
	closeWorkspaceBy(t, s, member.ID, CloseByAgent)

	// Assert
	lead, err := s.Workspace(context.Background(), WorkspaceID(sub.ID))
	if err != nil || !lead.Closed {
		t.Fatalf("lead = closed %v, %v; want the pruned subsection's lead closed", lead.Closed, err)
	}
	if lead.RequestedBy == nil || *lead.RequestedBy != creator.ID {
		t.Fatalf("lead's creator = %v, want %s", lead.RequestedBy, creator.ID)
	}
}

func TestListSubsectionsReadsEachSubsectionsPlaceAndSlotOffItsLead(t *testing.T) {
	// Arrange: a, then subsection First, then b, then subsection Second.
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	a := registerIn(t, s, repoDir, "a", nil)
	b := registerIn(t, s, repoDir, "b", nil)
	first := mustSubsection(t, s, a.Repo, "First")
	second := mustSubsection(t, s, a.Repo, "Second")
	if err := s.MoveSubsection(context.Background(), first.ID, BeforeWorkspace{ID: b.ID}); err != nil {
		t.Fatalf("MoveSubsection: %v", err)
	}

	// Act
	got, err := s.ListSubsections(context.Background())

	// Assert
	if err != nil || len(got) != 2 {
		t.Fatalf("ListSubsections = %+v, %v; want two", got, err)
	}
	bAt, err := s.Workspace(context.Background(), b.ID)
	if err != nil {
		t.Fatalf("Workspace(b): %v", err)
	}
	if got[0].ID != first.ID || got[0].Place != 1 || got[0].Slot == nil || *got[0].Slot != bAt.Place {
		t.Fatalf("first = %+v, want place 1 standing before b (place %d)", got[0], bAt.Place)
	}
	if got[1].ID != second.ID || got[1].Place != 2 || got[1].Slot != nil {
		t.Fatalf("second = %+v, want place 2 after every root", got[1])
	}
}

func TestTheRepositoryLeadNeverSitsInASubsection(t *testing.T) {
	tests := []struct {
		name string
		// act tries to carry the repository's lead into the subsection.
		act     func(s *store, main, member Workspace, sub Subsection) error
		wantErr error
	}{
		{name: "a placement into it", act: func(s *store, main, _ Workspace, sub Subsection) error {
			return s.PlaceWorkspaces(context.Background(), []WorkspaceID{main.ID}, &sub.ID, AtEnd{})
		}, wantErr: ErrMainWorkspaceNotSortable},
		{name: "a swap with one of its members", act: func(s *store, main, member Workspace, _ Subsection) error {
			return s.SwapPlaces(context.Background(), main.ID, member.ID)
		}, wantErr: ErrNotSiblings},
		{name: "a move onto one of its members' tabs", act: func(s *store, main, member Workspace, _ Subsection) error {
			return s.MoveWorkspace(context.Background(), main.ID, member.ID)
		}, wantErr: ErrNotSiblings},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repoDir := arrangeRepo(t, "repo")
			member := registerIn(t, s, repoDir, "member", nil)
			main, err := s.WorkspaceByDir(context.Background(), repoDir)
			if err != nil {
				t.Fatalf("WorkspaceByDir(main): %v", err)
			}
			sub := mustSubsection(t, s, member.Repo, "Sub")
			mustPlace(t, s, member.ID, &sub.ID, AtEnd{})

			// Act
			err = tt.act(s, main, member, sub)

			// Assert
			if !errors.Is(err, tt.wantErr) {
				t.Fatalf("err = %v, want %v", err, tt.wantErr)
			}
			if parent, _ := storedParentOf(t, s, main.ID); parent != "" {
				t.Fatalf("the repository's lead has parent %s, want none", parent)
			}
		})
	}
}

func TestSwappingTheRepositoryLeadWithARootKeepsItWithoutAParent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	root := registerIn(t, s, repoDir, "root", nil)
	main, err := s.WorkspaceByDir(context.Background(), repoDir)
	if err != nil {
		t.Fatalf("WorkspaceByDir(main): %v", err)
	}

	// Act
	err = s.SwapPlaces(context.Background(), main.ID, root.ID)

	// Assert
	if err != nil {
		t.Fatalf("SwapPlaces: %v", err)
	}
	if parent, _ := storedParentOf(t, s, main.ID); parent != "" {
		t.Fatalf("the repository's lead has parent %s, want none", parent)
	}
	if parent, follows := storedParentOf(t, s, root.ID); parent != string(main.ID) || follows {
		t.Fatalf("root's parent = %s (follows %v), want the repository lead's quiet child", parent, follows)
	}
}

func TestSwappingRootsOfTwoSpacesExchangesTheirSpaces(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	in := registerIn(t, s, repoDir, "in", nil)
	out := registerIn(t, s, repoDir, "out", nil)
	sub := mustSubsection(t, s, in.Repo, "Sub")
	mustPlace(t, s, in.ID, &sub.ID, AtEnd{})

	// Act
	err := s.SwapPlaces(context.Background(), in.ID, out.ID)

	// Assert
	if err != nil {
		t.Fatalf("SwapPlaces: %v", err)
	}
	if got := subsectionOf(t, s, out.ID); got == nil || *got != sub.ID {
		t.Fatalf("out sits in %v, want subsection %s", got, sub.ID)
	}
	if got := subsectionOf(t, s, in.ID); got != nil {
		t.Fatalf("in sits in subsection %s, want none", *got)
	}
}

func TestARetargetToTheTopFilesTheWorkspaceInItsFamilysSpace(t *testing.T) {
	tests := []struct {
		name string
		// inSubsection files the parent's family in a subsection first.
		inSubsection bool
	}{
		{name: "a family in a subsection", inSubsection: true},
		{name: "a family in the repository's own space"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "parent", "child")
			f.retarget(t, s, "child", "parent")
			space := string(repositoryLeadOf(t, s, f.byName["parent"].Repo))
			if tt.inSubsection {
				sub := mustSubsection(t, s, f.byName["parent"].Repo, "Sub")
				mustPlace(t, s, *f.id("parent"), &sub.ID, AtEnd{})
				space = string(sub.ID)
			}

			// Act
			f.retarget(t, s, "child", "")

			// Assert
			if parent, follows := storedParentOf(t, s, *f.id("child")); parent != space || follows {
				t.Fatalf("child's parent = %s (follows %v), want %s's quiet member", parent, follows, space)
			}
			got, err := s.Workspace(context.Background(), *f.id("child"))
			if err != nil || got.Parent != nil {
				t.Fatalf("child reads parent %v, %v; want top-level", got.Parent, err)
			}
		})
	}
}

func TestRegisterFilesAWorkspaceNamingNoParentInItsRepositorysSpace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")

	// Act
	ws := registerIn(t, s, repoDir, "one", nil)

	// Assert
	main, err := s.WorkspaceByDir(context.Background(), repoDir)
	if err != nil {
		t.Fatalf("WorkspaceByDir(main): %v", err)
	}
	if parent, follows := storedParentOf(t, s, ws.ID); parent != string(main.ID) || follows {
		t.Fatalf("parent = %s (follows %v), want the repository lead's quiet member", parent, follows)
	}
	if ws.Parent != nil {
		t.Fatalf("the registered record reads parent %s, want top-level", *ws.Parent)
	}
	if parent, _ := storedParentOf(t, s, main.ID); parent != "" {
		t.Fatalf("the repository's lead has parent %s, want none", parent)
	}
}

func TestTheSubsectionAndRepositoryFoldsAreTheirLeads(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)
	sub := mustSubsection(t, s, ws.Repo, "Sub")
	ctx := context.Background()

	// Act
	subErr := s.SetSubsectionFolded(ctx, sub.ID, true)
	repoErr := s.SetRepositoryFolded(ctx, ws.Repo, true)

	// Assert
	if subErr != nil || repoErr != nil {
		t.Fatalf("SetSubsectionFolded = %v, SetRepositoryFolded = %v", subErr, repoErr)
	}
	if !scalar[bool](t, s, `SELECT children_folded FROM workspaces WHERE id = ?`, sub.ID) {
		t.Fatal("the subsection's lead is not folded")
	}
	if !scalar[bool](t, s, `SELECT children_folded FROM workspaces WHERE id = ?`, repositoryLeadOf(t, s, ws.Repo)) {
		t.Fatal("the repository's lead is not folded")
	}
	repos, err := s.ListRepositories(ctx)
	if err != nil || len(repos) != 1 || !repos[0].Folded {
		t.Fatalf("repositories = %+v, %v; want the repository read folded", repos, err)
	}
	if listed, ok := listedSubsection(t, s, sub.ID); !ok || !listed.Folded {
		t.Fatalf("listed = %+v (present %v), want the subsection read folded", listed, ok)
	}
}

func TestExpandChildrenWithAncestryOpensEachFoldAsItIsDrawn(t *testing.T) {
	// Arrange: a child, under a parent filed in a subsection, all folded.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child")
	f.moveAskedBy(t, s, "child", "parent", "parent")
	repo := f.byName["parent"].Repo
	sub := mustSubsection(t, s, repo, "Sub")
	mustPlace(t, s, *f.id("parent"), &sub.ID, AtEnd{})
	ctx := context.Background()
	for _, folded := range []error{
		s.SetChildrenFolded(ctx, *f.id("parent"), true),
		s.SetSubsectionFolded(ctx, sub.ID, true),
		s.SetRepositoryFolded(ctx, repo, true),
	} {
		if folded != nil {
			t.Fatalf("fold: %v", folded)
		}
	}

	// Act
	opened, err := s.ExpandChildrenWithAncestry(ctx, *f.id("child"))

	// Assert
	want := []OpenedFold{
		{Kind: AttentionOpenedChildren, Target: string(*f.id("parent"))},
		{Kind: AttentionOpenedSubsection, Target: string(sub.ID)},
		{Kind: AttentionOpenedRepository, Target: string(repo)},
	}
	if err != nil || !slices.Equal(opened, want) {
		t.Fatalf("ExpandChildrenWithAncestry = %+v, %v; want %+v", opened, err, want)
	}
}

func TestTheOwedWorktreesAreTheOpenUnfailedDebts(t *testing.T) {
	// Arrange: the repository's one-shots lead and merge queue lead owe their
	// worktrees; a failed lead and a closed one owe theirs too.
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)
	failed := mustSubsection(t, s, ws.Repo, "Failed")
	closed := mustSubsection(t, s, ws.Repo, "Closed")
	ctx := context.Background()
	if err := s.SettleOwedWorktree(ctx, WorkspaceID(failed.ID), "refused"); err != nil {
		t.Fatalf("SettleOwedWorktree(failed): %v", err)
	}
	if err := s.DeleteSubsection(ctx, closed.ID); err != nil {
		t.Fatalf("DeleteSubsection: %v", err)
	}
	oneShots, err := oneShotsSubsection(ctx, s.db(), ws.Repo)
	if err != nil {
		t.Fatalf("oneShotsSubsection: %v", err)
	}

	// Act
	owed, err := s.OwedWorktrees(ctx)

	// Assert
	owedIDs := map[WorkspaceID]bool{}
	for _, lead := range owed {
		owedIDs[lead.ID] = true
	}
	queueLead := WorkspaceID(scalar[string](t, s, `SELECT id FROM workspaces WHERE repo_id = ? AND leads = 'merge_queue'`, ws.Repo))
	if err != nil || len(owed) != 2 || !owedIDs[WorkspaceID(oneShots.ID)] || !owedIDs[queueLead] {
		t.Fatalf("OwedWorktrees = %+v, %v; want only the one-shots lead and the merge queue lead", owed, err)
	}
}

func TestSettleOwedWorktree(t *testing.T) {
	tests := []struct {
		name        string
		failure     string
		wantOwed    bool
		wantFailure string
	}{
		{name: "made: the debt is cleared"},
		{name: "failed: the debt stands with why", failure: "refused", wantOwed: true, wantFailure: "refused"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)
			sub := mustSubsection(t, s, ws.Repo, "Sub")

			// Act
			err := s.SettleOwedWorktree(context.Background(), WorkspaceID(sub.ID), tt.failure)

			// Assert
			lead, readErr := s.Workspace(context.Background(), WorkspaceID(sub.ID))
			if err != nil || readErr != nil || lead.WorktreeOwed() != tt.wantOwed || lead.WorktreeOwedFailure != tt.wantFailure {
				t.Fatalf("SettleOwedWorktree = %v; lead owes %v (%q), %v; want owes %v (%q)", err, lead.WorktreeOwed(), lead.WorktreeOwedFailure, readErr, tt.wantOwed, tt.wantFailure)
			}
		})
	}
}

func TestSettleOwedWorktreeRefusesAWorkspaceOwingNone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)

	// Act
	err := s.SettleOwedWorktree(context.Background(), ws.ID, "")

	// Assert
	if err == nil {
		t.Fatal("SettleOwedWorktree settled a workspace that owes no worktree")
	}
}

func TestTheSpaceTreeStepIsAdditive(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 241)

	// Assert
	if step.Name != "space_tree" || step.Kind != MigrationAdditive || step.DDL == "" || step.Rewrite == nil {
		t.Fatalf("migration 241 = %s (%v), want space_tree, additive, a column and a row rewrite", step.Name, step.Kind)
	}
}

func TestTheSpaceTreeStepFilesEveryWorkspaceIntoItsSpace(t *testing.T) {
	// Arrange: a layout-240 repository with a lead, roots a and b, a child of
	// a, subsection Sub (folded, standing before b) holding c, a one-shots
	// subsection holding d, and a second repository with no one-shots one.
	path := fixtureAt(t, 240)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place, folded) VALUES ('repo-1', '/src/one', 'one', 'master', 1, 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir, folded = 1`)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place, folded) VALUES ('repo-2', '/src/two', 'two', 'master', 2, 0)`)
	row := func(id, repo, dir string, place int, parent, subsection any, leads string) {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, subsection_id, leads, closed, attention, is_current, created_at, place)
			VALUES (?, ?, ?, ?, ?, 'master', ?, ?, ?, 0, 0, 0, 1, ?)`, id, repo, dir, id, id, parent, subsection, leads, place)
	}
	execRaw(t, path, `INSERT INTO subsections (id, repo_id, name, place, folded, slot, one_shots) VALUES ('ws-sub', 'repo-1', 'Sub', 1, 1, 104, 0)`)
	execRaw(t, path, `INSERT INTO subsections (id, repo_id, name, place, folded, slot, one_shots, created_by) VALUES ('ws-shots', 'repo-1', 'One-shots', 2, 0, NULL, 1, NULL)`)
	row("ws-main", "repo-1", "/src/one", 101, nil, nil, "repository")
	row("ws-a", "repo-1", "/src/a", 102, nil, nil, "")
	row("ws-a-child", "repo-1", "/src/ac", 103, "ws-a", nil, "")
	row("ws-b", "repo-1", "/src/b", 104, nil, nil, "")
	row("ws-c", "repo-1", "/src/c", 105, nil, "ws-sub", "")
	row("ws-d", "repo-1", "/src/d", 106, nil, "ws-shots", "")
	row("ws-main-2", "repo-2", "/src/two", 107, nil, nil, "repository")

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open on a layout-240 database: %v", err)
	}
	defer handle.Close()
	s := handle.(*store)

	// Assert: the leads, carrying the subsections' ids, names and folds.
	for id, want := range map[string]string{"ws-sub": "subsection", "ws-shots": "one_shots"} {
		lead, err := s.Workspace(context.Background(), WorkspaceID(id))
		if err != nil || string(lead.Leads) != want || !lead.WorktreeOwed() {
			t.Fatalf("%s = leads %q, owed %v, %v; want a %s lead owing its worktree", id, lead.Leads, lead.WorktreeOwed(), err, want)
		}
		if parent, follows := storedParentOf(t, s, lead.ID); parent != "ws-main" || follows {
			t.Fatalf("%s's parent = %s (follows %v), want the repository lead's quiet child", id, parent, follows)
		}
	}
	if !scalar[bool](t, s, `SELECT children_folded FROM workspaces WHERE id = 'ws-sub'`) {
		t.Fatal("Sub's lead lost the subsection's fold")
	}
	if !scalar[bool](t, s, `SELECT children_folded FROM workspaces WHERE id = 'ws-main'`) {
		t.Fatal("the repository's lead lost the repository's fold")
	}
	// The members, each its space's quiet member.
	for id, space := range map[string]string{"ws-a": "ws-main", "ws-b": "ws-main", "ws-c": "ws-sub", "ws-d": "ws-shots", "ws-a-child": "ws-a"} {
		if parent, _ := storedParentOf(t, s, WorkspaceID(id)); parent != space {
			t.Errorf("%s's parent = %s, want %s", id, parent, space)
		}
	}
	// The second repository gets its one-shots space.
	if _, err := oneShotsSubsection(context.Background(), s.db(), "repo-2"); err != nil {
		t.Fatalf("repo-2's one-shots space: %v", err)
	}
	// The walk draws what it drew: the fixture's own workspace, main, a,
	// Sub (c), b, One-shots (d).
	walk, err := s.snapshotWalk(t, "repo-1")
	if err != nil {
		t.Fatalf("read the walk: %v", err)
	}
	want := []string{"ws-layout3", "ws-main", "ws-a", "sub:ws-sub", "ws-b", "sub:ws-shots"}
	if !slices.Equal(walk, want) {
		t.Fatalf("walk = %v, want %v", walk, want)
	}
}

// snapshotWalk reads REPO's walk as names: a root's id, a subsection's id
// after "sub:".
func (s *store) snapshotWalk(t *testing.T, repo RepoID) ([]string, error) {
	t.Helper()
	tx, err := s.db().BeginTx(context.Background(), &sql.TxOptions{ReadOnly: true})
	if err != nil {
		return nil, err
	}
	defer tx.Rollback()
	w, err := readWalk(context.Background(), tx, repo)
	if err != nil {
		return nil, err
	}
	var out []string
	for _, step := range w {
		if step.sub != nil {
			out = append(out, "sub:"+string(step.sub.ID))
			continue
		}
		out = append(out, string(step.root))
	}
	return out, nil
}
