package sidebar_test

import (
	"fmt"
	"maps"
	"slices"
	"testing"
	"time"
	"zettel/protohelpers/rosterwalk"

	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/repodivergence"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"

	"google.golang.org/protobuf/proto"
)

func TestRepoSectionCarriesTheRepositoryJoinKey(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(workspace("w1", "one")))

	// Assert.
	key := latest(t, r).GetRepository().GetSpaces()[0].GetSpace().GetRepository().GetKey().GetRepository()
	if key.GetId() != string(repo.ID) || key.GetDir() != repo.Dir {
		t.Fatalf("repo key = %v, want the registry's identity and dir", key)
	}
}

func TestRepoSectionDrawsEvenWithNoRows(t *testing.T) {
	// Arrange: a registered repository whose only workspace merged.
	r, _ := newResolver(t)
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Finished = true

	// Act.
	r.SetRegistry(registry(merged))

	// Assert: a section that vanished would make the grouping flicker.
	sections := latest(t, r).GetRepository().GetSpaces()
	if len(sections) != 1 || len(innerRows(rosterwalk.MemberRows(sections[0]))) != 0 {
		t.Fatal("a repository section with no rows did not draw")
	}
}

// TestRepoSectionDrawsForARepositoryWithNoWorkspaceAtAll is the
// just-registered repository: RegisterRepository mints a repository row on its
// own, with nothing under it, and the section is the ONLY thing that says the
// registration worked. It is a different case from the section whose workspaces
// merged -- that one had rows once -- so it gets its own test.
func TestRepoSectionDrawsForARepositoryWithNoWorkspaceAtAll(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry())

	// Assert.
	sections := latest(t, r).GetRepository().GetSpaces()
	if len(sections) != 1 {
		t.Fatalf("the repository view carried %d sections, want the registered repository's own", len(sections))
	}
	if got := sections[0].GetSpace().GetRepository().GetKey().GetRepository().GetId(); got != string(repo.ID) {
		t.Fatalf("section key = %q, want the registered repository %q", got, repo.ID)
	}
	if rows := innerRows(rosterwalk.MemberRows(sections[0])); len(rows) != 0 {
		t.Fatalf("the section drew %d rows, want none", len(rows))
	}
}

func TestRecentlyMergedHoistsOutOfTheRepositoryGrouping(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Finished = true

	// Act.
	r.SetRegistry(registry(merged, workspace("w-live", "live")))

	// Assert.
	got := rowNames(repoRows(t, latest(t, r)))
	if !equal(got, []string{"live"}) {
		t.Fatalf("repo rows = %v, want the merged workspace hoisted out", got)
	}
}

func TestRecentlyMergedCarriesTheMergedRow(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Finished = true

	// Act.
	r.SetRegistry(registry(merged))

	// Assert.
	got := rowNames(mergedRows(t, r))
	if !equal(got, []string{"merged"}) {
		t.Fatalf("merged rows = %v, want the merged workspace", got)
	}
}

func TestTheSplitSectionsComposeTheirHeadings(t *testing.T) {
	tests := []struct {
		name    string
		section func(*frontendv1.RosterPush) *frontendv1.RosterSectionHeader
		want    string
		// wantCount is the header's count, nil for none.
		wantCount *uint32
	}{
		{"the Recently Merged section counts its merges, none here", func(r *frontendv1.RosterPush) *frontendv1.RosterSectionHeader {
			return r.GetRecentlyMerged().GetHeader()
		}, "Recently Merged", ptr(uint32(0))},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)

			// Act.
			r.SetRegistry(registry())

			// Assert: the section's one label, and its count.
			header := tt.section(latestPush(t, r))
			if got := header.GetLabel().GetText(); got != tt.want {
				t.Fatalf("heading = %q, want %q", got, tt.want)
			}
			if (header.GetCount() == nil) != (tt.wantCount == nil) || (tt.wantCount != nil && header.GetCount().GetWorkspaces() != *tt.wantCount) {
				t.Fatalf("count = %v, want %v", header.GetCount(), tt.wantCount)
			}
		})
	}
}

func TestRosterRecordsAWorkspaceNamingAnUnregisteredRepository(t *testing.T) {
	// Arrange.
	r, surfaces := newResolver(t)
	stray := workspace("w-stray", "stray")
	stray.Repo = ids.RepoID("repo-missing")

	// Act.
	r.SetRegistry(registry(stray))

	// Assert.
	if !hasError(surfaces.Records(), "daemon.sidebar.repository_view") {
		t.Fatal("a workspace naming an unregistered repository was not recorded")
	}
}

// dirsInRoster walks the roster's streams exactly as the sidecar's log
// forwarder does -- the repository sections, the backlog and the
// closed rows, each row and its children -- and then the merged pages, and
// answers every workspace directory it can resolve a ref for.
func dirsInRoster(t *testing.T, r sidebar.Resolver) map[string]bool {
	t.Helper()
	out := map[string]bool{}
	for _, row := range append(rosterwalk.AllRows(latestPush(t, r)), mergedRows(t, r)...) {
		if ref := row.GetWorkspace().GetWorkspace(); ref.GetId() != "" && ref.GetDir() != "" {
			out[ref.GetDir()] = true
		}
	}
	return out
}

// TestEveryRegisteredWorkspaceIsResolvableFromTheRoster pins the guarantee the
// LOG PLANE rests on. The sidecar resolves a record's workspace by walking the
// delivered roster, and a registered workspace the roster does not name is one
// whose file-scoped records fall back to the global sink with
// `forward_undelivered`. So the roster's completeness is not a rendering
// nicety: every registry row must be findable there, whatever state it is in.
func TestEveryRegisteredWorkspaceIsResolvableFromTheRoster(t *testing.T) {
	task := wsm.Task{ID: ids.TaskID("task-1"), Title: "the task", CreatedAt: epoch}
	assign := func(ws wsm.Workspace) wsm.Workspace {
		id := task.ID
		ws.Task = &id
		return ws
	}
	close := func(ws wsm.Workspace) wsm.Workspace {
		ws.Finished = true
		return ws
	}
	merge := func(ws wsm.Workspace) wsm.Workspace {
		at := epoch
		ws.MergedAt = &at
		ws.Finished = true
		return ws
	}

	tests := []struct {
		name string
		ws   wsm.Workspace
	}{
		{name: "an ordinary open workspace", ws: workspace("w-open", "open")},
		{name: "a workspace assigned to no task", ws: workspace("w-unassigned", "unassigned")},
		{name: "a workspace assigned to a task", ws: assign(workspace("w-assigned", "assigned"))},
		{name: "a closed workspace", ws: close(workspace("w-closed", "closed"))},
		{name: "a merged workspace", ws: merge(workspace("w-merged", "merged"))},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			reg := registry(tt.ws)
			reg.Tasks = []wsm.Task{task}

			// Act.
			r.SetRegistry(reg)

			// Assert.
			if !dirsInRoster(t, r)[tt.ws.Dir] {
				t.Fatalf("the roster names no ref for %q; its records cannot be forwarded file-scoped", tt.ws.Dir)
			}
		})
	}
}

// The remediation the roster's assertion names is the one the state store's
// own boot check names. A person who meets the violation in either log is told
// the same thing to do about it.
func TestTheRosterAssertionNamesTheSameRemedyAsTheStore(t *testing.T) {
	// Arrange.
	r, surfaces := newResolver(t)
	stray := workspace("w-stray", "stray")
	stray.Repo = ids.RepoID("repo-missing")

	// Act.
	r.SetRegistry(registry(stray))

	// Assert.
	const want = "re-register the workspace's directory, which mints its repository row, or forget the workspace"
	for _, rec := range surfaces.Records() {
		if rec.Operation != "daemon.sidebar.repository_view" || rec.Level != "error" {
			continue
		}
		if rec.Context["remediation"] != want {
			t.Fatalf("remediation = %v, want %q", rec.Context["remediation"], want)
		}
		return
	}
	t.Fatal("the roster recorded no repository-invariant assertion")
}

// With the invariant held, the repo grouping DRAWS EVERY WORKSPACE and records
// nothing. It is the positive half of the assertion above: the drop the
// assertion reports is a defect, so a good registry must never take one.
func TestTheRepoGroupingDrawsEveryWorkspaceOfAGoodRegistry(t *testing.T) {
	// Arrange.
	r, surfaces := newResolver(t)
	one, two, three := workspace("w-1", "one"), workspace("w-2", "two"), workspace("w-3", "three")

	// Act.
	r.SetRegistry(registry(one, two, three))

	// Assert.
	got := rowNames(repoRows(t, latest(t, r)))
	// The order is the roster's own; the subject is that nothing is MISSING.
	if !equal(got, []string{"one", "two", "three"}) {
		t.Fatalf("repo grouping rows = %v, want every workspace", got)
	}
	if hasError(surfaces.Records(), "daemon.sidebar.repository_view") {
		t.Fatal("a good registry recorded a repository-invariant assertion")
	}
}

func TestRepositorySectionStatesItsFold(t *testing.T) {
	tests := []struct {
		name          string
		folded        bool
		wantCollapsed bool
	}{
		{"an expanded repository", false, false},
		{"a collapsed repository", true, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			reg := registry(workspace("w1", "one"))
			reg.Repositories[0].Folded = tt.folded

			// Act.
			r.SetRegistry(reg)

			// Assert: the arm is always set, and it is the recorded fold.
			section := latest(t, r).GetRepository().GetSpaces()[0]
			if (section.GetChildrenFold().GetCollapsed() != nil) != tt.wantCollapsed || (section.GetChildrenFold().GetExpanded() != nil) == tt.wantCollapsed {
				t.Fatalf("fold = %v, want collapsed=%v", section.GetChildrenFold(), tt.wantCollapsed)
			}
		})
	}
}

func TestMergedSectionStatesItsFold(t *testing.T) {
	tests := []struct {
		name          string
		folded        bool
		wantCollapsed bool
	}{
		{"an expanded band", false, false},
		{"a collapsed band", true, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			reg := registry(workspace("w1", "one"))
			reg.View.MergedFolded = tt.folded

			// Act.
			r.SetRegistry(reg)

			// Assert: the arm is always set, and it is the recorded fold.
			section := latestPush(t, r).GetRecentlyMerged()
			if (section.GetCollapsed() != nil) != tt.wantCollapsed || (section.GetExpanded() != nil) == tt.wantCollapsed {
				t.Fatalf("fold = %v, want collapsed=%v", section.GetFold(), tt.wantCollapsed)
			}
		})
	}
}

func TestRepoSectionCountsEveryRowItsRegionCarries(t *testing.T) {
	// Arrange: two unrelated workspaces.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	got := latest(t, r).GetRepository().GetOpenCount().GetWorkspaces()
	if got != 2 {
		t.Fatalf("count = %d, want 2", got)
	}
}

func TestRepoSectionCountIncludesANestedFamilyRow(t *testing.T) {
	// Arrange: a child nested under its recorded parent.
	r, _ := newResolver(t)
	parent := workspace("w-parent", "parent")
	child := workspace("w-child", "child")
	child.Parent = &parent.ID

	// Act.
	r.SetRegistry(registry(parent, child))

	// Assert: one top-level row, two workspaces.
	section := latest(t, r).GetRepository().GetSpaces()[0]
	if top := len(rosterwalk.MemberRows(section)); top != 1 {
		t.Fatalf("top-level rows = %d, want the child nested under its parent", top)
	}
	got := spaceCount(section).GetWorkspaces()
	if got != 2 {
		t.Fatalf("count = %d, want 2 (the nested child counted)", got)
	}
}

func TestRepoSectionCountLeavesOutAClosedRow(t *testing.T) {
	// Arrange: one live workspace and one closed one, which rides the wire but
	// no client draws.
	r, _ := newResolver(t)
	closed := workspace("w-closed", "closed")
	closed.Finished = true

	// Act.
	r.SetRegistry(registry(workspace("w-live", "live"), closed))

	// Assert: the count is the rows the unfolded section shows.
	got := latest(t, r).GetRepository().GetOpenCount().GetWorkspaces()
	if got != 1 {
		t.Fatalf("count = %d, want 1 (the closed row is not drawn)", got)
	}
}

func TestRepoSectionCountKeepsALiveChildOfAClosedParent(t *testing.T) {
	// Arrange: a live child nested under a closed parent, which the client
	// drops while hoisting the child into its place.
	r, _ := newResolver(t)
	parent := workspace("w-parent", "parent")
	parent.Finished = true
	child := workspace("w-child", "child")
	child.Parent = &parent.ID

	// Act.
	r.SetRegistry(registry(parent, child))

	// Assert.
	got := latest(t, r).GetRepository().GetOpenCount().GetWorkspaces()
	if got != 1 {
		t.Fatalf("count = %d, want 1 (the hoisted live child)", got)
	}
}

func TestAnEmptyRepoSectionStatesACountOfZero(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry())

	// Assert: always set, even at zero.
	count := latest(t, r).GetRepository().GetOpenCount()
	if count == nil || count.GetWorkspaces() != 0 {
		t.Fatalf("count = %v, want set to 0", count)
	}
}

func TestTheRecentlyMergedHeaderCountsEveryMerge(t *testing.T) {
	// Arrange: two merges, whose rows the section draws, and no queue.
	r, _ := newResolver(t)
	first := workspace("w-a", "a")
	first.MergedAt = at(0)
	first.Finished = true
	second := workspace("w-b", "b")
	second.MergedAt = at(1)
	second.Finished = true

	// Act.
	r.SetRegistry(registry(first, second, workspace("w-live", "live")))

	// Assert: both merges are paged, and the header counts both.
	roster := latestPush(t, r)
	if got := rowNames(mergedRows(t, r)); len(got) != 2 {
		t.Fatalf("merged rows = %v, want both merges", got)
	}
	if got := roster.GetRecentlyMerged().GetHeader(); got.GetCount().GetWorkspaces() != 2 || got.GetLabel().GetText() != sidebar.MergedSectionLabel {
		t.Fatalf("header = %v, want the label and a count of 2", got)
	}
}

// backloggedWorkspace is a registered workspace the user hid at the epoch.
func backloggedWorkspace(id, name string) wsm.Workspace {
	return backloggedAt(workspace(id, name), 0)
}

// backloggedAt is WS backlogged D after the epoch: backlogged and its instant, together,
// as wsm records them.
func backloggedAt(ws wsm.Workspace, d time.Duration) wsm.Workspace {
	ws.Backlogged = true
	ws.BackloggedAt = at(d)
	return ws
}

func TestABackloggedWorkspaceHoistsOutOfTheRepositorySections(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	reg := registry(backloggedWorkspace("w-hidden", "hidden"), workspace("w-live", "live"))

	// Act.
	r.SetRegistry(reg)

	// Assert.
	if got := rowNames(repoRows(t, latest(t, r))); !equal(got, []string{"live"}) {
		t.Fatalf("repo rows = %v, want the backlogged workspace hoisted out", got)
	}
}

func TestTheBacklogCarriesTheBackloggedRow(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(backloggedWorkspace("w-hidden", "hidden"), workspace("w-live", "live")))

	// Assert.
	section := latest(t, r).GetBacklog()
	if got := rowNames(topBacklog(latest(t, r))); !equal(got, []string{"hidden"}) {
		t.Fatalf("backlogged rows = %v, want the one backlogged workspace", got)
	}
	if got := section.GetHeader().GetLabel().GetText(); got != sidebar.BacklogSectionLabel {
		t.Fatalf("backlogged label = %q, want %q", got, sidebar.BacklogSectionLabel)
	}
	if got := section.GetHeader().GetCount().GetWorkspaces(); got != 1 {
		t.Fatalf("backlogged count = %d, want 1", got)
	}
}

func TestEveryBacklogRowIsTopLevel(t *testing.T) {
	// Arrange: two backlogged rows, one still naming the other as its
	// parent, as a row the store backlogged before a hide cleared its parent.
	r, _ := newResolver(t)
	parent := backloggedAt(placed(workspace("w-parent", "parent"), 0), 0)
	child := backloggedAt(placed(workspace("w-child", "child"), 1), time.Minute)
	parentID := ids.WorkspaceID("w-parent")
	child.Parent = &parentID

	// Act.
	r.SetRegistry(registry(parent, child))

	// Assert: both rows are listed, the latest hide first; the backlog's
	// rows cannot nest (frontend.v1.RosterBacklogRow is a row alone).
	if got := rowNames(topBacklog(latest(t, r))); !equal(got, []string{"child", "parent"}) {
		t.Fatalf("backlog rows = %v, want child then parent, both top-level", got)
	}
	if got := latest(t, r).GetBacklog().GetHeader().GetCount().GetWorkspaces(); got != 2 {
		t.Fatalf("backlog count = %d, want 2", got)
	}
}

func TestTheBacklogIsOnTheWireWithNothingBacklogged(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(workspace("w-live", "live")))

	// Assert.
	section := latest(t, r).GetBacklog()
	if section == nil || section.GetHeader() == nil || section.GetFold() == nil {
		t.Fatalf("backlog = %v, want it whole with no rows", section)
	}
	if len(section.GetBacklogRows().GetRows()) != 0 || section.GetHeader().GetCount().GetWorkspaces() != 0 {
		t.Fatalf("backlog = %v, want no rows and a zero count", section)
	}
}

func TestAClosedBackloggedWorkspaceIsInNoSection(t *testing.T) {
	// Arrange: a closed workspace is listed nowhere but recently merged.
	r, _ := newResolver(t)
	closed := backloggedWorkspace("w-closed", "closed")
	closed.Finished = true

	// Act.
	r.SetRegistry(registry(closed, backloggedWorkspace("w-open", "open")))

	// Assert.
	section := latest(t, r).GetBacklog()
	if got := rowNames(topBacklog(latest(t, r))); !equal(got, []string{"open"}) {
		t.Fatalf("backlogged rows = %v, want only the open one", got)
	}
	if got := section.GetHeader().GetCount().GetWorkspaces(); got != 1 {
		t.Fatalf("backlogged count = %d, want 1", got)
	}
}

func TestAMergedBackloggedWorkspaceFilesUnderRecentlyMerged(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	merged := backloggedWorkspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Finished = true

	// Act.
	r.SetRegistry(registry(merged))

	// Assert.
	roster := latestPush(t, r)
	if len(topBacklog(roster.GetWorkspaces())) != 0 {
		t.Fatal("a merged workspace was filed under the backlog")
	}
	if got := rowNames(mergedRows(t, r)); !equal(got, []string{"merged"}) {
		t.Fatalf("merged rows = %v, want the merged workspace", got)
	}
}

func TestBacklogStatesItsFold(t *testing.T) {
	tests := []struct {
		name          string
		folded        bool
		wantCollapsed bool
	}{
		{"an expanded section", false, false},
		{"a collapsed section", true, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			reg := registry(backloggedWorkspace("w1", "one"))
			reg.View.BacklogFolded = tt.folded

			// Act.
			r.SetRegistry(reg)

			// Assert: the arm is always set, and it is the recorded fold.
			section := latest(t, r).GetBacklog()
			if (section.GetCollapsed() != nil) != tt.wantCollapsed || (section.GetExpanded() != nil) == tt.wantCollapsed {
				t.Fatalf("fold = %v, want collapsed=%v", section.GetFold(), tt.wantCollapsed)
			}
		})
	}
}

// mergedIn is a workspace of REPOSITORY merged at offset D.
func mergedIn(id string, repository wsm.Repository, d time.Duration) wsm.Workspace {
	ws := workspace(id, id)
	ws.Repo = repository.ID
	ws.MergedAt = at(d)
	ws.Finished = true
	return ws
}

func TestRecentlyMergedGroupsByRepositoryInTheRepositoryGroupingsOrder(t *testing.T) {
	// Arrange: beta is listed first, alpha's place is first.
	r, _ := newResolver(t)
	reg := twoRepoRegistry(mergedIn("b1", otherRepo, 0), mergedIn("a1", repo, 0))
	reg.Repositories = []wsm.Repository{otherRepo, repo}

	// Act.
	r.SetRegistry(reg)

	// Assert.
	groups := latestPush(t, r).GetRecentlyMerged().GetGroups()
	var got []string
	for _, g := range groups {
		got = append(got, g.GetHeader().GetLabel().GetText()+"="+g.GetKey().GetRepository().GetId())
	}
	want := []string{"alpha=" + string(repo.ID), "beta=" + string(otherRepo.ID)}
	if !equal(got, want) {
		t.Fatalf("groups = %v, want %v", got, want)
	}
}

func TestRecentlyMergedGroupKeepsTheRepositoryDir(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(mergedIn("a1", repo, 0)))

	// Assert: the key is the repository section's own join key.
	group := latestPush(t, r).GetRecentlyMerged().GetGroups()[0]
	section := latest(t, r).GetRepository().GetSpaces()[0]
	if !proto.Equal(group.GetKey(), section.GetSpace().GetRepository().GetKey()) {
		t.Fatalf("group key = %v, want the repository section's %v", group.GetKey(), section.GetSpace().GetRepository().GetKey())
	}
}

func TestRecentlyMergedGroupOrdersItsRowsByMergeTime(t *testing.T) {
	// Arrange: the later merge holds the later place.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(placed(mergedIn("older", repo, 0), 1), placed(mergedIn("newer", repo, time.Minute), 2)))

	// Assert: the latest merge first (owner request, 2026-10-13).
	got := rowNames(mergedRows(t, r))
	if !equal(got, []string{"newer", "older"}) {
		t.Fatalf("group rows = %v, want the latest merge first", got)
	}
}

func TestRecentlyMergedLeavesARepositoryWithNoMergeWithoutAGroup(t *testing.T) {
	// Arrange: beta has only a live workspace.
	r, _ := newResolver(t)
	live := workspace("b-live", "b-live")
	live.Repo = otherRepo.ID
	reg := twoRepoRegistry(live, mergedIn("a1", repo, 0))

	// Act.
	r.SetRegistry(reg)

	// Assert.
	groups := latestPush(t, r).GetRecentlyMerged().GetGroups()
	if len(groups) != 1 || groups[0].GetKey().GetRepository().GetId() != string(repo.ID) {
		t.Fatalf("groups = %v, want only alpha's", groups)
	}
}

func TestAQueueWithNoMergeHasNoRecentlyMergedGroup(t *testing.T) {
	// Arrange: a merge in line and nothing landed.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert.
	roster := latestPush(t, r)
	if groups := roster.GetRecentlyMerged().GetGroups(); len(groups) != 0 {
		t.Fatalf("merged groups = %v, want none", groups)
	}
}

func TestRecentlyMergedKeepsACollapsedRepositorysRowsOnTheWire(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	reg := registry(mergedIn("a1", repo, 0))
	reg.Repositories[0].Folded = true

	// Act.
	r.SetRegistry(reg)

	// Assert.
	if got := rowNames(mergedRows(t, r)); !equal(got, []string{"a1"}) {
		t.Fatalf("merged rows = %v, want the collapsed repository's merge still carried", got)
	}
}

func TestRecentlyMergedRecordsAMergeNamingAnUnregisteredRepository(t *testing.T) {
	// Arrange.
	r, surfaces := newResolver(t)
	stray := mergedIn("stray", wsm.Repository{ID: ids.RepoID("repo-missing")}, 0)

	// Act.
	r.SetRegistry(registry(stray, mergedIn("a1", repo, 0)))

	// Assert: recorded once with its diagnosis, and the band keeps the rest.
	var found []dlog.Record
	for _, rec := range surfaces.Records() {
		if rec.Level == "error" && rec.Operation == "daemon.sidebar.merged_section" {
			found = append(found, rec)
		}
	}
	if len(found) != 1 || found[0].Context["repo_id"] != "repo-missing" || found[0].Context["workspaces"] != 1 {
		t.Fatalf("records = %v, want one naming repo-missing and its 1 workspace", found)
	}
	if got := rowNames(mergedRows(t, r)); !equal(got, []string{"a1"}) {
		t.Fatalf("merged rows = %v, want the registered repository's merge", got)
	}
}

func TestRepoSectionNeverMeasuredIsPending(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry())

	// Assert.
	divergence := latest(t, r).GetRepository().GetSpaces()[0].GetSpace().GetRepository().GetDivergence()
	if divergence.GetPending() == nil {
		t.Fatalf("divergence = %v, want the pending arm", divergence)
	}
}

func TestRepoSectionDrawsItsDivergenceMeasure(t *testing.T) {
	tests := []struct {
		name    string
		measure repodivergence.Measure
		want    *frontendv1.RosterRepoDivergence
	}{
		{
			name:    "counted",
			measure: repodivergence.Counted{Branch: "master", Upstream: "origin/master", Ahead: 3, Behind: 9},
			want: &frontendv1.RosterRepoDivergence{State: &frontendv1.RosterRepoDivergence_Counted{
				Counted: &frontendv1.RosterRepoDivergenceCounted{Branch: "master", Upstream: "origin/master", Ahead: 3, Behind: 9}}},
		},
		{
			name:    "no upstream",
			measure: repodivergence.NoUpstream{Branch: "main"},
			want: &frontendv1.RosterRepoDivergence{State: &frontendv1.RosterRepoDivergence_NoUpstream{
				NoUpstream: &frontendv1.RosterRepoDivergenceNoUpstream{Branch: "main"}}},
		},
		{
			name:    "failed",
			measure: repodivergence.Failed{Reason: "fetching origin failed: offline"},
			want: &frontendv1.RosterRepoDivergence{State: &frontendv1.RosterRepoDivergence_Failed{
				Failed: &frontendv1.RosterRepoDivergenceFailed{Reason: "fetching origin failed: offline"}}},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			r.SetRegistry(registry())

			// Act.
			r.SetRepoDivergence(repo.ID, tc.measure)

			// Assert: the measure is pushed on its own, not on the next registry.
			got := latest(t, r).GetRepository().GetSpaces()[0].GetSpace().GetRepository().GetDivergence()
			if !proto.Equal(got, tc.want) {
				t.Fatalf("divergence = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestRepoDivergenceMeasuredBeforeTheRegistryIsDrawnOnceItArrives(t *testing.T) {
	// Arrange: the startup sweep can finish before the first registry.
	r, _ := newResolver(t)
	r.SetRepoDivergence(repo.ID, repodivergence.NoUpstream{Branch: "main"})

	// Act.
	r.SetRegistry(registry())

	// Assert.
	if got := latest(t, r).GetRepository().GetSpaces()[0].GetSpace().GetRepository().GetDivergence().GetNoUpstream().GetBranch(); got != "main" {
		t.Fatalf("no-upstream branch = %q, want the measure taken before the registry", got)
	}
}

func TestRepoDivergenceRefusesAMissingMeasure(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	r.SetRegistry(registry())
	defer func() {
		// Assert.
		if recover() == nil {
			t.Fatal("a nil measure was accepted; it is a caller's broken invariant")
		}
	}()

	// Act.
	r.SetRepoDivergence(repo.ID, nil)
}

func TestTheBacklogIsLabelledBacklog(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(backloggedWorkspace("w-hidden", "hidden")))

	// Assert.
	if got := latest(t, r).GetBacklog().GetHeader().GetLabel().GetText(); got != "Backlog" {
		t.Fatalf("backlogged label = %q, want %q", got, "Backlog")
	}
}

func TestABackloggedRowCountsFromItsLastTurnEndAsAnOpenRowDoes(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	ws := backloggedAt(workspace("w1", "one"), time.Hour)
	ended := at(time.Minute)
	ws.LastTurnEndedAt = ended

	// Act.
	r.SetRegistry(registry(ws))

	// Assert: the standard row's column (A17), never the hide.
	got := topBacklog(latest(t, r))[0].GetWhen().GetNoTurnRunning()
	if got == nil || got.GetLastTurnEndedAtMs() != ended.UnixMilli() {
		t.Fatalf("when = %v, want the last turn's end", topBacklog(latest(t, r))[0].GetWhen())
	}
}

func TestAMergedBackloggedRowCountsFromItsMerge(t *testing.T) {
	// Arrange: merged wins over backlogged, as it files under Recently Merged.
	r, _ := newResolver(t)
	ws := backloggedAt(workspace("w1", "one"), time.Hour)
	ws.MergedAt = at(2 * time.Hour)
	ws.Finished = true

	// Act.
	r.SetRegistry(registry(ws))

	// Assert.
	rows := mergedRows(t, r)
	if len(rows) != 1 || rows[0].GetWhen().GetMerged() == nil {
		t.Fatalf("merged rows = %v, want one counting from its merge", rows)
	}
}

func TestTheOpenSectionIsLabelledOpen(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(workspace("w1", "one")))

	// Assert.
	if got := latest(t, r).GetOpen().GetLabel().GetText(); got != "Open" {
		t.Fatalf("open label = %q, want %q", got, "Open")
	}
}

func TestOpenSectionStatesItsFold(t *testing.T) {
	tests := []struct {
		name          string
		folded        bool
		wantCollapsed bool
	}{
		{"an expanded section", false, false},
		{"a collapsed section", true, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			reg := registry(workspace("w1", "one"))
			reg.View.OpenFolded = tt.folded

			// Act.
			r.SetRegistry(reg)

			// Assert: the arm is always set, and it is the recorded fold.
			section := latest(t, r).GetOpen()
			if (section.GetCollapsed() != nil) != tt.wantCollapsed || (section.GetExpanded() != nil) == tt.wantCollapsed {
				t.Fatalf("fold = %v, want collapsed=%v", section.GetFold(), tt.wantCollapsed)
			}
		})
	}
}

func TestTheOpenCountCountsTheRowsTheOpenSectionLists(t *testing.T) {
	// Arrange: a family of two, a workspace in another repository, a closed
	// one, a backlogged one and a merged one.
	r, _ := newResolver(t)
	parent := workspace("w-parent", "parent")
	child := workspace("w-child", "child")
	child.Parent = &parent.ID
	other := workspace("w-other", "other")
	other.Repo = otherRepo.ID
	closed := workspace("w-closed", "closed")
	closed.Finished = true
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Finished = true
	reg := twoRepoRegistry(parent, child, other, closed, backloggedWorkspace("w-hidden", "hidden"), merged)

	// Act.
	r.SetRegistry(reg)

	// Assert: the nested child counts; the closed, backlogged and merged do not.
	if got := latest(t, r).GetRepository().GetOpenCount().GetWorkspaces(); got != 3 {
		t.Fatalf("open count = %d, want 3", got)
	}
}

func TestTheOpenCountIsTheSumOfTheSectionCounts(t *testing.T) {
	// Arrange: a folded repository section still counts toward the open count.
	r, _ := newResolver(t)
	reg := twoRepoRegistry(workspace("w1", "one"), func() wsm.Workspace {
		ws := workspace("w2", "two")
		ws.Repo = otherRepo.ID
		return ws
	}())
	reg.Repositories[1].Folded = true

	// Act.
	r.SetRegistry(reg)

	// Assert.
	view := latest(t, r).GetRepository()
	var sum uint32
	for _, section := range view.GetSpaces() {
		sum += spaceCount(section).GetWorkspaces()
	}
	if got := view.GetOpenCount().GetWorkspaces(); got != sum || got != 2 {
		t.Fatalf("open count = %d, want the sections' sum %d (2)", got, sum)
	}
}

func TestTheOpenCountsUnfoldedIsTheSumOfTheSectionsUnfolded(t *testing.T) {
	// Arrange: a folded repository section's rows are listed but folded.
	r, _ := newResolver(t)
	reg := twoRepoRegistry(workspace("w1", "one"), func() wsm.Workspace {
		ws := workspace("w2", "two")
		ws.Repo = otherRepo.ID
		return ws
	}())
	reg.Repositories[1].Folded = true

	// Act.
	r.SetRegistry(reg)
	liveRegistry(r, reg)

	// Assert.
	view := latest(t, r).GetRepository()
	var sum uint32
	for _, section := range view.GetSpaces() {
		sum += spaceCount(section).GetUnfolded()
	}
	if got := view.GetOpenCount().GetUnfolded(); got != sum || got != 1 {
		t.Fatalf("open unfolded = %d, want the sections' sum %d (1)", got, sum)
	}
}

func TestTheOpenSectionsOwnFoldMovesNoCount(t *testing.T) {
	// Arrange: the Open section folds sidebar rows only, never a tab.
	r, _ := newResolver(t)
	reg := registry(workspace("w1", "one"), workspace("w2", "two"))
	reg.View.OpenFolded = true

	// Act.
	r.SetRegistry(reg)

	// Assert.
	count := latest(t, r).GetRepository().GetOpenCount()
	if count.GetWorkspaces() != 2 || count.GetUnfolded() != 2 {
		t.Fatalf("open count = %v, want 2 unfolded of 2", count)
	}
}

func TestAnOpenHeadersUnfoldedCountsTheRowsNoFoldHides(t *testing.T) {
	sub := subsection("sub", "sub", 1)
	child := func(id, name string, parent ids.WorkspaceID) wsm.Workspace {
		ws := workspace(id, name)
		ws.Parent = &parent
		return ws
	}
	tests := []struct {
		name string
		reg  func() sidebar.Registry
		// wantRepo and wantSub are "unfolded/workspaces"; wantSub is empty
		// for a section with no subsection.
		wantRepo string
		wantSub  string
	}{
		{
			name:     "no fold",
			reg:      func() sidebar.Registry { return registry(workspace("w1", "one"), workspace("w2", "two")) },
			wantRepo: "2/2",
		},
		{
			name: "a folded repository",
			reg: func() sidebar.Registry {
				reg := registry(workspace("w1", "one"), workspace("w2", "two"))
				reg.Repositories[0].Folded = true
				return reg
			},
			wantRepo: "0/2",
		},
		{
			name: "a folded subsection",
			reg: func() sidebar.Registry {
				folded := sub
				folded.Folded = true
				reg := registry(in(workspace("w1", "one"), folded), workspace("w2", "two"))
				reg.Subsections = []wsm.Subsection{folded}
				return reg
			},
			wantRepo: "1/2",
			wantSub:  "0/1",
		},
		{
			name: "an expanded subsection",
			reg: func() sidebar.Registry {
				reg := registry(in(workspace("w1", "one"), sub), workspace("w2", "two"))
				reg.Subsections = []wsm.Subsection{sub}
				return reg
			},
			wantRepo: "2/2",
			wantSub:  "1/1",
		},
		{
			name: "a parent's folded children",
			reg: func() sidebar.Registry {
				parent := workspace("w-p", "parent")
				parent.ChildrenFolded = true
				return registry(parent, child("w-a", "a", parent.ID), child("w-b", "b", parent.ID))
			},
			wantRepo: "1/3",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)

			// Act.
			r.SetRegistry(tt.reg())
			liveRegistry(r, tt.reg())

			// Assert.
			section := latest(t, r).GetRepository().GetSpaces()[0]
			if got := countText(spaceCount(section)); got != tt.wantRepo {
				t.Errorf("repository count = %s, want %s", got, tt.wantRepo)
			}
			subs := rosterwalk.MemberSubsections(section)
			if tt.wantSub == "" {
				if len(subs) != 0 {
					t.Fatalf("subsections = %d, want none", len(subs))
				}
				return
			}
			if len(subs) != 1 {
				t.Fatalf("subsections = %d, want 1", len(subs))
			}
			if got := countText(spaceCount(subs[0])); got != tt.wantSub {
				t.Errorf("subsection count = %s, want %s", got, tt.wantSub)
			}
		})
	}
}

func TestAFoldIndicatorCountsOnlyTheWorkspacesItsFoldHides(t *testing.T) {
	child := func(id, name string, parent ids.WorkspaceID) wsm.Workspace {
		ws := workspace(id, name)
		ws.Parent = &parent
		return ws
	}
	foldedParent := func() wsm.Workspace {
		parent := workspace("w-p", "parent")
		parent.ChildrenFolded = true
		return parent
	}
	foldedSub := func() wsm.Subsection {
		sub := subsection("sub", "sub", 1)
		sub.Folded = true
		return sub
	}
	tests := []struct {
		name    string
		reg     func() sidebar.Registry
		working []ids.WorkspaceID
		// wantRepo, wantSub and wantParent are each box's indicator, 0 for
		// none; wantSub is read only when the section has a subsection, and
		// wantParent only when it holds w-p.
		wantRepo, wantSub, wantParent uint32
	}{
		{
			name: "an empty folded subsection draws none",
			reg: func() sidebar.Registry {
				reg := registry(workspace("w1", "one"))
				reg.Subsections = []wsm.Subsection{foldedSub()}
				return reg
			},
		},
		{
			name: "a folded parent whose children are all visible draws none",
			reg: func() sidebar.Registry {
				return registry(foldedParent(), child("w-a", "a", "w-p"), child("w-b", "b", "w-p"))
			},
			working: []ids.WorkspaceID{"w-a", "w-b"},
		},
		{
			name: "a folded parent with two of three children visible hides one",
			reg: func() sidebar.Registry {
				return registry(foldedParent(), child("w-a", "a", "w-p"), child("w-b", "b", "w-p"), child("w-c", "c", "w-p"))
			},
			working:    []ids.WorkspaceID{"w-a", "w-b"},
			wantParent: 1,
		},
		{
			name: "a folded parent counts its hidden grandchild",
			reg: func() sidebar.Registry {
				return registry(foldedParent(), child("w-a", "a", "w-p"), child("w-b", "b", "w-p"), child("w-c", "c", "w-p"),
					child("w-d", "d", "w-c"))
			},
			working:    []ids.WorkspaceID{"w-a", "w-b"},
			wantParent: 2,
		},
		{
			name: "an expanded parent draws none",
			reg: func() sidebar.Registry {
				return registry(workspace("w-p", "parent"), child("w-a", "a", "w-p"))
			},
		},
		{
			name: "a folded subsection counts its hidden members",
			reg: func() sidebar.Registry {
				reg := registry(in(workspace("w1", "one"), foldedSub()), in(workspace("w2", "two"), foldedSub()), workspace("w3", "three"))
				reg.Subsections = []wsm.Subsection{foldedSub()}
				return reg
			},
			working: []ids.WorkspaceID{"w1"},
			wantSub: 1,
		},
		{
			name: "a folded subsection whose members are all visible draws none",
			reg: func() sidebar.Registry {
				reg := registry(in(workspace("w1", "one"), foldedSub()))
				reg.Subsections = []wsm.Subsection{foldedSub()}
				return reg
			},
			working: []ids.WorkspaceID{"w1"},
		},
		{
			name: "a folded repository counts its hidden workspaces at every depth",
			reg: func() sidebar.Registry {
				reg := registry(workspace("w-p", "parent"), child("w-a", "a", "w-p"), child("w-b", "b", "w-p"), workspace("w1", "one"))
				reg.Repositories[0].Folded = true
				return reg
			},
			working:  []ids.WorkspaceID{"w1"},
			wantRepo: 3,
		},
		{
			name: "a folded repository whose workspaces are all visible draws none",
			reg: func() sidebar.Registry {
				reg := registry(workspace("w1", "one"), workspace("w2", "two"))
				reg.Repositories[0].Folded = true
				return reg
			},
			working: []ids.WorkspaceID{"w1", "w2"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r := arrange(t)
			r.SetRegistry(tt.reg())
			liveRegistry(r, tt.reg())

			// Act.
			for _, ws := range tt.working {
				working(r, ws)
			}

			// Assert.
			section := latest(t, r).GetRepository().GetSpaces()[0]
			if got := section.GetFoldHides().GetWorkspaces(); got != tt.wantRepo {
				t.Errorf("repository fold indicator = %d, want %d", got, tt.wantRepo)
			}
			for _, sub := range rosterwalk.MemberSubsections(section) {
				if got := sub.GetFoldHides().GetWorkspaces(); got != tt.wantSub {
					t.Errorf("subsection fold indicator = %d, want %d", got, tt.wantSub)
				}
			}
			for _, row := range rosterwalk.WorkspaceRows(section.GetChildren()) {
				want := uint32(0)
				if row.GetRow().GetWorkspace().GetWorkspace().GetId() == "w-p" {
					want = tt.wantParent
				}
				if got := row.GetFoldHides().GetWorkspaces(); got != want {
					t.Errorf("row %s fold indicator = %d, want %d", row.GetRow().GetWorkspace().GetWorkspace().GetId(), got, want)
				}
			}
		})
	}
}

// countText is COUNT as "unfolded/workspaces".
func countText(count *frontendv1.RosterOpenCount) string {
	return fmt.Sprintf("%d/%d", count.GetUnfolded(), count.GetWorkspaces())
}

func TestOpenCountPanicsOnARowWithNoTabArm(t *testing.T) {
	// Arrange: a row the resolver never numbered.
	row := &frontendv1.RosterOpenRow{Tab: &frontendv1.RosterOpenRowTab{}}

	// Act.
	defer func() {
		// Assert.
		if recover() == nil {
			t.Fatal("openCount counted a row with no tab arm, want a panic")
		}
	}()
	sidebar.OpenCount([]*frontendv1.RosterOpenRow{row})
}

// foldArms is SPACE's own fold arm, then each subsection's, as "expanded",
// "collapsed", or "none" for a space with no member.
func foldArms(space *frontendv1.RosterOpenRow) []string {
	arm := func(row *frontendv1.RosterOpenRow) string {
		switch fold := row.GetChildrenFold(); {
		case fold == nil:
			return "none"
		case fold.GetCollapsed() != nil:
			return "collapsed"
		case fold.GetExpanded() != nil:
			return "expanded"
		default:
			return "unset"
		}
	}
	out := []string{arm(space)}
	for _, sub := range rosterwalk.MemberSubsections(space) {
		out = append(out, arm(sub))
	}
	return out
}

func TestEverySpacesFoldIsItsLeadsChildrenFoldWhateverIsCurrent(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(reg *sidebar.Registry)
		// want is the repository's arm, then the empty subsection's when it is
		// drawn, then later's.
		want []string
	}{
		{name: "nothing is current", arrange: func(*sidebar.Registry) {}, want: []string{"expanded", "none", "expanded"}},
		{
			name:    "the current workspace sits in no subsection",
			arrange: func(reg *sidebar.Registry) { current := ids.WorkspaceID("w2"); reg.Current = &current },
			want:    []string{"expanded", "none", "expanded"},
		},
		{
			name:    "the current workspace sits in a subsection",
			arrange: func(reg *sidebar.Registry) { current := ids.WorkspaceID("w1"); reg.Current = &current },
			want:    []string{"expanded", "none", "expanded"},
		},
		{
			name:    "a folded repository's own fold is collapsed and its subsections keep theirs",
			arrange: func(reg *sidebar.Registry) { reg.Repositories[0].Folded = true },
			// The empty subsection has no visible member, so a folded
			// repository does not draw it.
			want: []string{"collapsed", "expanded"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := arrangedRegistry()
			tt.arrange(&reg)

			// Act
			r.SetRegistry(reg)

			// Assert
			if got := foldArms(latest(t, r).GetRepository().GetSpaces()[0]); !equal(got, tt.want) {
				t.Fatalf("fold arms = %v, want %v", got, tt.want)
			}
		})
	}
}

// queueView is a registry carrying WS across the fixture repository and
// otherRepo.
func queueView(ws ...wsm.Workspace) sidebar.Registry {
	return twoRepoRegistry(ws...)
}

// inLine is a line of sync merges, each running in and credited to its own
// workspace, front first; the front is admitted.
func inLine(ws ...ids.WorkspaceID) []sidebar.QueueEntry {
	out := make([]sidebar.QueueEntry, 0, len(ws))
	for i, w := range ws {
		out = append(out, sidebar.QueueEntry{Workspace: w, Admitted: i == 0})
	}
	return out
}

// activeClock is the clock of a merge active since SINCE, epoch ms.
func activeClock(since int64) wsm.MergeClock {
	return wsm.MergeClock{Phase: wsm.MergeClockActive, Since: time.UnixMilli(since)}
}

// waitingClock is the clock of a merge waiting since SINCE, epoch ms, having
// waited WAITED before.
func waitingClock(since int64, waited time.Duration) wsm.MergeClock {
	return wsm.MergeClock{Phase: wsm.MergeClockWaiting, Since: time.UnixMilli(since), Waited: waited}
}

// pausedBy is a pause record the user wrote at epoch.
func pausedBy() *wsm.MergeQueuePause {
	return &wsm.MergeQueuePause{At: epoch, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser}}
}

func TestAQueuedMergeLeavesTheOpenCountsAlone(t *testing.T) {
	// Arrange: two merges on the fixture repository's queue, one on
	// otherRepo's.
	r, _ := newResolver(t)
	other := workspace("w-other", "other")
	other.Repo = otherRepo.ID
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1", "w2"}, Line: inLine("w1", "w2")})
	r.SetMergeQueue(wsm.RepoKey("/repos/two/.git"), sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w-other"}, Line: inLine("w-other")})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two"), workspace("w3", "three"), other))

	// Assert: Recently Merged counts no merge, and the repository section and
	// the open count still count the open workspaces.
	roster := latestPush(t, r)
	if got := roster.GetRecentlyMerged().GetHeader().GetCount(); got.GetWorkspaces() != 0 || got == nil {
		t.Fatalf("merged header count = %v, want set to 0", got)
	}
	if got := spaceCount(roster.GetWorkspaces().GetRepository().GetSpaces()[0]).GetWorkspaces(); got != 3 {
		t.Fatalf("repository's count = %d, want its 3 open workspaces", got)
	}
	if got := roster.GetWorkspaces().GetRepository().GetOpenCount().GetWorkspaces(); got != 4 {
		t.Fatalf("open count = %d, want the 4 open workspaces", got)
	}
}

func TestAMergeInLineTheRegistryDoesNotCarryIsRecorded(t *testing.T) {
	// Arrange.
	r, logs := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: inLine("w-gone", "w1")})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert.
	if !hasError(logs.Records(), "daemon.sidebar.queue_lines") {
		t.Fatal("the unregistered merge in line was not recorded at error")
	}
}

func TestAMergeOfAWorkspaceTheRegistryDoesNotCarryIsRecorded(t *testing.T) {
	// Arrange: the front is a workspace gone from the registry.
	r, logs := newResolver(t)
	line := inLine("w1", "w2")
	line[0].Workspace = "w-gone"
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: line})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	if !hasError(logs.Records(), "daemon.sidebar.queue_lines") {
		t.Fatal("the merge of an unregistered workspace was not recorded at error")
	}
}

func TestTwoQueuesOfOneRepositoryAreRecorded(t *testing.T) {
	// Arrange.
	r, logs := newResolver(t)
	r.SetMergeQueue(wsm.RepoKey("/a/.git"), sidebar.MergeQueue{Line: inLine("w1")})
	second := inLine("w2")
	second[0].Admitted = false
	r.SetMergeQueue(wsm.RepoKey("/b/.git"), sidebar.MergeQueue{Line: second})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	if !hasError(logs.Records(), "daemon.sidebar.queue_lines") {
		t.Fatal("two queues of one repository were not recorded at error")
	}
}

func TestAGithubStandingOfAWorkspaceNotInTheRegistryIsRecorded(t *testing.T) {
	// Arrange
	r, log := newResolver(t)
	r.SetGithubQueue([]sidebar.GithubQueueEntry{{Workspace: "gone", Place: 1, Total: 1}})

	// Act
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.queue_lines",
		Message: "a workspace standing in a GitHub merge queue is not in the registry, so it is not drawn"}); !ok {
		t.Fatalf("no error record of the unregistered standing")
	}
}

func TestEveryBandSectionStatesItsHeight(t *testing.T) {
	tests := []struct {
		name string
		set  func(*wsm.SidebarView, wsm.SectionHeight)
		read func(t *testing.T, r sidebar.Resolver) (fitted bool, lines uint32, sized bool)
	}{
		{
			name: "recently merged",
			set:  func(v *wsm.SidebarView, h wsm.SectionHeight) { v.MergedHeight = h },
			read: func(t *testing.T, r sidebar.Resolver) (bool, uint32, bool) {
				s := latestPush(t, r).GetRecentlyMerged()
				return s.GetFitted() != nil, s.GetSized().GetLines(), s.GetSized() != nil
			},
		},
		{
			name: "hidden",
			set:  func(v *wsm.SidebarView, h wsm.SectionHeight) { v.BacklogHeight = h },
			read: func(t *testing.T, r sidebar.Resolver) (bool, uint32, bool) {
				s := latest(t, r).GetBacklog()
				return s.GetFitted() != nil, s.GetSized().GetLines(), s.GetSized() != nil
			},
		},
	}
	heights := []struct {
		name   string
		height wsm.SectionHeight
	}{{"fitted", wsm.FittedHeight()}, {"sized to none", wsm.SizedHeight(0)}, {"sized to eight", wsm.SizedHeight(8)}}
	for _, tt := range tests {
		for _, h := range heights {
			t.Run(tt.name+" "+h.name, func(t *testing.T) {
				// Arrange.
				r, _ := newResolver(t)
				reg := registry(workspace("w1", "one"))
				tt.set(&reg.View, h.height)

				// Act.
				r.SetRegistry(reg)

				// Assert: exactly one arm is set, and it is the recorded height.
				fitted, lines, sized := tt.read(t, r)
				wantLines, wantSized := h.height.Lines()
				if fitted == sized || sized != wantSized || lines != wantLines {
					t.Fatalf("height = fitted %v, sized %v (%d lines); want sized %v (%d lines)", fitted, sized, lines, wantSized, wantLines)
				}
			})
		}
	}
}

// A broken hold is a fact of the queue the roster took, recorded once when
// the queue first holds it, never again for each render or republish of the
// same pair.
func TestABrokenHoldIsRecordedOncePerHold(t *testing.T) {
	deploying := &sidebar.QueueEntry{Workspace: "w-landed", Admitted: true}
	broken := func(front ids.WorkspaceID) sidebar.MergeQueue {
		return sidebar.MergeQueue{Deploying: deploying, Workspaces: []ids.WorkspaceID{"w2", "w3"}, Line: inLine(front)}
	}
	cleared := sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w2", "w3"}, Line: inLine("w2")}
	held := sidebar.MergeQueue{Deploying: deploying, Workspaces: []ids.WorkspaceID{"w2"}, Line: []sidebar.QueueEntry{{Workspace: "w2"}}}
	tests := []struct {
		name   string
		queues []sidebar.MergeQueue
		want   map[string]int
	}{
		{name: "the same broken hold republished and redrawn is recorded once",
			queues: []sidebar.MergeQueue{broken("w2"), broken("w2"), broken("w2")},
			want:   map[string]int{"w2": 1}},
		{name: "a different admitted front behind the same deploying merge is recorded again",
			queues: []sidebar.MergeQueue{broken("w2"), broken("w3")},
			want:   map[string]int{"w2": 1, "w3": 1}},
		{name: "the same broken hold returning after it cleared is recorded again",
			queues: []sidebar.MergeQueue{broken("w2"), cleared, broken("w2")},
			want:   map[string]int{"w2": 2}},
		{name: "a queue holding its head records nothing",
			queues: []sidebar.MergeQueue{held, held},
			want:   map[string]int{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, logs := newResolver(t)
			view := queueView(workspace("w-landed", "landed"), workspace("w2", "two"), workspace("w3", "three"))

			// Act
			for _, q := range tt.queues {
				r.SetMergeQueue(theRepo, q)
				r.SetRegistry(view)
				r.SetRegistry(view)
			}

			// Assert
			records := dlog.FilterRecords(logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.merge_queue",
				Message: "a merge in line was admitted while a landed merge still deploying held the head; the hold was broken"})
			got := map[string]int{}
			for _, rec := range records {
				if rec.Context["deploying"] != "w-landed" || rec.Context["repo"] != string(theRepo) {
					t.Fatalf("broken hold recorded with context %v, want deploying w-landed in repo %s", rec.Context, theRepo)
				}
				got[fmt.Sprint(rec.Context["admitted"])]++
			}
			if !maps.Equal(got, tt.want) {
				t.Fatalf("broken holds recorded per admitted front = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestOnQueueFilesEachPartWithItsQueuesHold(t *testing.T) {
	pause := &wsm.MergeQueuePause{Hard: true}
	tests := []struct {
		name      string
		entries   []sidebar.QueueEntry
		wantPause *wsm.MergeQueuePause
		wantLine  []ids.WorkspaceID
	}{
		{name: "no part files nothing", wantPause: nil},
		{name: "one part takes the queue's hold", entries: inLine("w1"), wantPause: pause, wantLine: []ids.WorkspaceID{"w1"}},
		{name: "a later part keeps the earlier ones", entries: inLine("w1", "w2"), wantPause: pause, wantLine: []ids.WorkspaceID{"w1", "w2"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			gotPause, gotLine := sidebar.OnQueueFiles("repo-1", pause, tt.entries)

			// Assert
			var line []ids.WorkspaceID
			for _, e := range gotLine {
				line = append(line, e.Workspace)
			}
			if gotPause != tt.wantPause || !slices.Equal(line, tt.wantLine) {
				t.Fatalf("filed pause %v line %v, want %v %v", gotPause, line, tt.wantPause, tt.wantLine)
			}
		})
	}
}

func TestHiddenOfCountsTheRowsNoFoldSurfaces(t *testing.T) {
	tests := []struct {
		name  string
		count *frontendv1.RosterOpenCount
		want  uint32
	}{
		{name: "no rows hide none", count: &frontendv1.RosterOpenCount{}, want: 0},
		{name: "every row drawn hides none", count: &frontendv1.RosterOpenCount{Workspaces: 3, Unfolded: 3}, want: 0},
		{name: "some rows drawn hide the rest", count: &frontendv1.RosterOpenCount{Workspaces: 5, Unfolded: 2}, want: 3},
		{name: "no row drawn hides every one", count: &frontendv1.RosterOpenCount{Workspaces: 4}, want: 4},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := sidebar.HiddenOf(tt.count)

			// Assert
			if got != tt.want {
				t.Fatalf("HiddenOf(%s) = %d, want %d", countText(tt.count), got, tt.want)
			}
		})
	}
}
