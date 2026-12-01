package sidebar_test

import (
	"agentrepl/protohelpers/rosterwalk"
	"fmt"
	"maps"
	"slices"
	"testing"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/repodivergence"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"

	"google.golang.org/protobuf/proto"
)

func TestRepoSectionCarriesTheRepositoryJoinKey(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(workspace("w1", "one")))

	// Assert.
	key := latest(t, r).GetRepository().GetSections()[0].GetKey().GetRepository()
	if key.GetId() != string(repo.ID) || key.GetDir() != repo.Dir {
		t.Fatalf("repo key = %v, want the registry's identity and dir", key)
	}
}

func TestRepoSectionDrawsEvenWithNoRows(t *testing.T) {
	// Arrange: a registered repository whose only workspace merged.
	r, _ := newResolver(t)
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Closed = true

	// Act.
	r.SetRegistry(registry(merged))

	// Assert: a section that vanished would make the grouping flicker.
	sections := latest(t, r).GetRepository().GetSections()
	if len(sections) != 1 || len(innerRows(rosterwalk.UnsectionedRows(sections[0]))) != 0 {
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
	sections := latest(t, r).GetRepository().GetSections()
	if len(sections) != 1 {
		t.Fatalf("the repository view carried %d sections, want the registered repository's own", len(sections))
	}
	if got := sections[0].GetKey().GetRepository().GetId(); got != string(repo.ID) {
		t.Fatalf("section key = %q, want the registered repository %q", got, repo.ID)
	}
	if rows := innerRows(rosterwalk.UnsectionedRows(sections[0])); len(rows) != 0 {
		t.Fatalf("the section drew %d rows, want none", len(rows))
	}
}

func TestRecentlyMergedHoistsOutOfTheRepositoryGrouping(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Closed = true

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
	merged.Closed = true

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
		{"the Merge Queue section carries no count", func(r *frontendv1.RosterPush) *frontendv1.RosterSectionHeader {
			return r.GetMergeQueue().GetHeader()
		}, "Merge Queue", nil},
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
		ws.Closed = true
		return ws
	}
	merge := func(ws wsm.Workspace) wsm.Workspace {
		at := epoch
		ws.MergedAt = &at
		ws.Closed = true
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
			section := latest(t, r).GetRepository().GetSections()[0]
			if (section.GetCollapsed() != nil) != tt.wantCollapsed || (section.GetExpanded() != nil) == tt.wantCollapsed {
				t.Fatalf("fold = %v, want collapsed=%v", section.GetFold(), tt.wantCollapsed)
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

func TestMergeQueueSectionStatesItsFold(t *testing.T) {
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
			reg.View.MergeQueueFolded = tt.folded

			// Act.
			r.SetRegistry(reg)

			// Assert: the arm is always set, and it is the recorded fold.
			section := latestPush(t, r).GetMergeQueue()
			if (section.GetCollapsed() != nil) != tt.wantCollapsed || (section.GetExpanded() != nil) == tt.wantCollapsed {
				t.Fatalf("fold = %v, want collapsed=%v", section.GetFold(), tt.wantCollapsed)
			}
		})
	}
}

func TestTheMergedFoldLeavesTheMergeQueueSectionsFoldAlone(t *testing.T) {
	// Arrange: only the Recently Merged section is folded.
	r, _ := newResolver(t)
	reg := registry(workspace("w1", "one"))
	reg.View.MergedFolded = true

	// Act.
	r.SetRegistry(reg)

	// Assert.
	roster := latestPush(t, r)
	if roster.GetRecentlyMerged().GetCollapsed() == nil || roster.GetMergeQueue().GetExpanded() == nil {
		t.Fatalf("folds = %v / %v, want merged collapsed and the queue expanded",
			roster.GetRecentlyMerged().GetFold(), roster.GetMergeQueue().GetFold())
	}
}

func TestRepoSectionCountsEveryRowItsRegionCarries(t *testing.T) {
	// Arrange: two unrelated workspaces.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	got := latest(t, r).GetRepository().GetSections()[0].GetHeader().GetCount().GetWorkspaces()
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
	section := latest(t, r).GetRepository().GetSections()[0]
	if top := len(rosterwalk.UnsectionedRows(section)); top != 1 {
		t.Fatalf("top-level rows = %d, want the child nested under its parent", top)
	}
	got := section.GetHeader().GetCount().GetWorkspaces()
	if got != 2 {
		t.Fatalf("count = %d, want 2 (the nested child counted)", got)
	}
}

func TestRepoSectionCountLeavesOutAClosedRow(t *testing.T) {
	// Arrange: one live workspace and one closed one, which rides the wire but
	// no client draws.
	r, _ := newResolver(t)
	closed := workspace("w-closed", "closed")
	closed.Closed = true

	// Act.
	r.SetRegistry(registry(workspace("w-live", "live"), closed))

	// Assert: the count is the rows the unfolded section shows.
	got := latest(t, r).GetRepository().GetSections()[0].GetHeader().GetCount().GetWorkspaces()
	if got != 1 {
		t.Fatalf("count = %d, want 1 (the closed row is not drawn)", got)
	}
}

func TestRepoSectionCountKeepsALiveChildOfAClosedParent(t *testing.T) {
	// Arrange: a live child nested under a closed parent, which the client
	// drops while hoisting the child into its place.
	r, _ := newResolver(t)
	parent := workspace("w-parent", "parent")
	parent.Closed = true
	child := workspace("w-child", "child")
	child.Parent = &parent.ID

	// Act.
	r.SetRegistry(registry(parent, child))

	// Assert.
	got := latest(t, r).GetRepository().GetSections()[0].GetHeader().GetCount().GetWorkspaces()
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
	count := latest(t, r).GetRepository().GetSections()[0].GetHeader().GetCount()
	if count == nil || count.GetWorkspaces() != 0 {
		t.Fatalf("count = %v, want set to 0", count)
	}
}

func TestTheRecentlyMergedHeaderCountsEveryMerge(t *testing.T) {
	// Arrange: two merges, whose rows the section draws, and no queue.
	r, _ := newResolver(t)
	first := workspace("w-a", "a")
	first.MergedAt = at(0)
	first.Closed = true
	second := workspace("w-b", "b")
	second.MergedAt = at(1)
	second.Closed = true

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

	// Assert: both rows are top-level, the latest hide first, and none nests.
	rows := latest(t, r).GetBacklog().GetBacklogRows().GetRows()
	if got := rowNames(topBacklog(latest(t, r))); !equal(got, []string{"child", "parent"}) {
		t.Fatalf("backlog rows = %v, want child then parent, both top-level", got)
	}
	for _, row := range rows {
		if len(row.GetChildren()) != 0 {
			t.Fatalf("backlog row %q nests %d rows, want none", row.GetRow().GetName(), len(row.GetChildren()))
		}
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
	closed.Closed = true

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
	merged.Closed = true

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
	ws.Closed = true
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
	section := latest(t, r).GetRepository().GetSections()[0]
	if !proto.Equal(group.GetKey(), section.GetKey()) {
		t.Fatalf("group key = %v, want the repository section's %v", group.GetKey(), section.GetKey())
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

func TestTheMergeQueueSectionListsOnlyAnActiveQueue(t *testing.T) {
	tests := []struct {
		name       string
		queue      sidebar.MergeQueue
		wantQueued bool
	}{
		{"a repository with only a merge has no queue group", sidebar.MergeQueue{}, false},
		{"a repository with a merge in line has a queue group", sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")}, true},
		{"a paused queue holding nothing has no queue group", sidebar.MergeQueue{Pause: pausedBy()}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			r.SetMergeQueue(theRepo, tt.queue)
			landed := workspace("w-merged", "merged")
			landed.MergedAt = at(0)
			landed.Closed = true

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one"), landed))

			// Assert: the merged row is always in Recently Merged, and the
			// queue group is listed exactly while the queue is active.
			roster := latestPush(t, r)
			if got := rowNames(mergedRows(t, r)); !equal(got, []string{"merged"}) {
				t.Fatalf("merged rows = %v, want the landed merge", got)
			}
			if got := len(roster.GetMergeQueue().GetGroups()) == 1; got != tt.wantQueued {
				t.Fatalf("queue groups = %v, want queued=%v", roster.GetMergeQueue().GetGroups(), tt.wantQueued)
			}
		})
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
	if queueGroup(roster, repo) == nil {
		t.Fatalf("queue groups = %v, want the queued repository's", roster.GetMergeQueue().GetGroups())
	}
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
	divergence := latest(t, r).GetRepository().GetSections()[0].GetDivergence()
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
			got := latest(t, r).GetRepository().GetSections()[0].GetDivergence()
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
	if got := latest(t, r).GetRepository().GetSections()[0].GetDivergence().GetNoUpstream().GetBranch(); got != "main" {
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

func TestABackloggedRowCountsFromItsHide(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)

	// Act.
	r.SetRegistry(registry(backloggedAt(workspace("w1", "one"), time.Hour)))

	// Assert.
	got := topBacklog(latest(t, r))[0].GetWhen().GetBacklogged()
	if got == nil || got.GetAtMs() != at(time.Hour).UnixMilli() {
		t.Fatalf("when = %v, want the hide instant", topBacklog(latest(t, r))[0].GetWhen())
	}
}

func TestAMergedBackloggedRowCountsFromItsMerge(t *testing.T) {
	// Arrange: merged wins over backlogged, as it files under Recently Merged.
	r, _ := newResolver(t)
	ws := backloggedAt(workspace("w1", "one"), time.Hour)
	ws.MergedAt = at(2 * time.Hour)
	ws.Closed = true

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
	closed.Closed = true
	merged := workspace("w-merged", "merged")
	merged.MergedAt = at(0)
	merged.Closed = true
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
	for _, section := range view.GetSections() {
		sum += section.GetHeader().GetCount().GetWorkspaces()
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
	for _, section := range view.GetSections() {
		sum += section.GetHeader().GetCount().GetUnfolded()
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
			section := latest(t, r).GetRepository().GetSections()[0]
			if got := countText(section.GetHeader().GetCount()); got != tt.wantRepo {
				t.Errorf("repository count = %s, want %s", got, tt.wantRepo)
			}
			subs := rosterwalk.Subsections(section)
			if tt.wantSub == "" {
				if len(subs) != 0 {
					t.Fatalf("subsections = %d, want none", len(subs))
				}
				return
			}
			if len(subs) != 1 {
				t.Fatalf("subsections = %d, want 1", len(subs))
			}
			if got := countText(subs[0].GetHeader().GetCount()); got != tt.wantSub {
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
			section := latest(t, r).GetRepository().GetSections()[0]
			if got := section.GetHeader().GetFoldHides().GetWorkspaces(); got != tt.wantRepo {
				t.Errorf("repository fold indicator = %d, want %d", got, tt.wantRepo)
			}
			for _, sub := range rosterwalk.Subsections(section) {
				if got := sub.GetHeader().GetFoldHides().GetWorkspaces(); got != tt.wantSub {
					t.Errorf("subsection fold indicator = %d, want %d", got, tt.wantSub)
				}
			}
			for _, row := range rosterwalk.FlattenOpen(rosterwalk.SectionOpenRows(section)) {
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

// collapseArms is SECTION's own collapse arm, then each subsection's, as
// "collapsible" or "holds_current" ("collapsed" for a collapsed one).
func collapseArms(section *frontendv1.RosterRepoSection) []string {
	var out []string
	switch {
	case section.GetCollapsed() != nil:
		out = append(out, "collapsed")
	case section.GetExpanded().GetHoldsCurrent() != nil:
		out = append(out, "holds_current")
	case section.GetExpanded().GetCollapsible() != nil:
		out = append(out, "collapsible")
	default:
		out = append(out, "unset")
	}
	for _, sub := range rosterwalk.Subsections(section) {
		switch {
		case sub.GetCollapsed() != nil:
			out = append(out, "collapsed")
		case sub.GetExpanded().GetHoldsCurrent() != nil:
			out = append(out, "holds_current")
		case sub.GetExpanded().GetCollapsible() != nil:
			out = append(out, "collapsible")
		default:
			out = append(out, "unset")
		}
	}
	return out
}

func TestAnExpandedSectionSaysWhetherItHoldsTheCurrentWorkspace(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(reg *sidebar.Registry)
		// want is the repository's arm, then the empty subsection's, then later's.
		want []string
	}{
		{
			name:    "nothing is current",
			arrange: func(*sidebar.Registry) {},
			want:    []string{"collapsible", "collapsible", "collapsible"},
		},
		{
			name:    "the current workspace sits in no subsection",
			arrange: func(reg *sidebar.Registry) { current := ids.WorkspaceID("w2"); reg.Current = &current },
			want:    []string{"holds_current", "collapsible", "collapsible"},
		},
		{
			name:    "the current workspace sits in a subsection",
			arrange: func(reg *sidebar.Registry) { current := ids.WorkspaceID("w1"); reg.Current = &current },
			// w2 stays selectable outside the subsection, so its collapse lands there.
			want: []string{"holds_current", "collapsible", "collapsible"},
		},
		{
			name: "a collapsed section states no collapse arm",
			arrange: func(reg *sidebar.Registry) {
				current := ids.WorkspaceID("w2")
				reg.Current = &current
				reg.Repositories[0].Folded = true
			},
			want: []string{"collapsed", "collapsible", "collapsible"},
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
			if got := collapseArms(latest(t, r).GetRepository().GetSections()[0]); !equal(got, tt.want) {
				t.Fatalf("collapse arms = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestASectionsCollapseArmFollowsASwitch(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	reg := arrangedRegistry()
	current := ids.WorkspaceID("w2")
	reg.Current = &current
	r.SetRegistry(reg)

	// Act
	r.SetSelected("w1")

	// Assert
	if got := collapseArms(latest(t, r).GetRepository().GetSections()[0]); !equal(got, []string{"holds_current", "collapsible", "collapsible"}) {
		t.Fatalf("collapse arms = %v, want later to stay collapsible because w2 is a landing target", got)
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
		clock := waitingClock(1, 0)
		if i == 0 {
			clock = activeClock(1)
		}
		out = append(out, sidebar.QueueEntry{Workspace: w, Admitted: i == 0, Clock: clock})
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

// repairClock is the clock a merge at REPAIR stands on: active at a repair,
// waiting while it awaits one.
func repairClock(repair sidebar.QueueRepair) wsm.MergeClock {
	if repair == sidebar.RepairAwaitingFixingTests {
		return waitingClock(1, 0)
	}
	return activeClock(1)
}

// queueSubjectIDs reads the workspace ids a queue group draws: its head's,
// then each waiting merge's.
func queueSubjectIDs(group *frontendv1.RosterMergeQueueRepoGroup) []string {
	queue := group.GetQueue()
	var out []string
	if head := queue.GetHead(); head != nil {
		out = append(out, head.GetSubject().GetWorkspace().GetId())
	}
	for _, waiting := range queue.GetWaiting() {
		out = append(out, waiting.GetSubject().GetWorkspace().GetId())
	}
	return out
}

// queueGroup reads REPO's Merge Queue group off the section while its queue
// is active, nil when the repository has no group.
func queueGroup(roster *frontendv1.RosterPush, repo wsm.Repository) *frontendv1.RosterMergeQueueRepoGroup {
	for _, group := range queuedGroups(roster) {
		if group.GetKey().GetRepository().GetId() == string(repo.ID) {
			return group
		}
	}
	return nil
}

// queuedGroups reads the Merge Queue section's groups, in drawn order.
func queuedGroups(roster *frontendv1.RosterPush) []*frontendv1.RosterMergeQueueRepoGroup {
	return roster.GetMergeQueue().GetGroups()
}

// firstQueue reads the fixture repository's merge queue.
func firstQueue(t *testing.T, r sidebar.Resolver) *frontendv1.RosterRepoMergeQueue {
	t.Helper()
	return queueGroup(latestPush(t, r), repo).GetQueue()
}

// pausedBy is a pause record the user wrote at epoch.
func pausedBy() *wsm.MergeQueuePause {
	return &wsm.MergeQueuePause{At: epoch, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser}}
}

func TestAPausedQueueCarriesItsRecord(t *testing.T) {
	at := epoch.UnixMilli()
	deployCheck := &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_DeployCheck{DeployCheck: &frontendv1.RosterMergeQueuePauserDeployCheck{}}}
	tests := []struct {
		name  string
		pause *wsm.MergeQueuePause
		hold  *sidebar.DeployCheckHold
		want  *frontendv1.RosterMergeQueuePaused
	}{
		{name: "the user's pause", pause: pausedBy(), want: &frontendv1.RosterMergeQueuePaused{PausedAtMs: &at,
			By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_User{User: &frontendv1.RosterMergeQueuePauserUser{}}}}},
		{name: "the host's pause for its fault", pause: &wsm.MergeQueuePause{At: epoch, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserHost, Cause: "too many open files in system"}},
			want: &frontendv1.RosterMergeQueuePaused{PausedAtMs: &at,
				By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_Host{Host: &frontendv1.RosterMergeQueuePauserHost{Cause: "too many open files in system"}}}}},
		{name: "a workspace's hard stop", pause: &wsm.MergeQueuePause{At: epoch, Hard: true, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserWorkspace, Name: "doom"}},
			want: &frontendv1.RosterMergeQueuePaused{PausedAtMs: &at, Hard: true,
				By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_Workspace{Workspace: &frontendv1.RosterMergeQueuePauserWorkspace{Name: "doom"}}}}},
		{name: "a pause recorded before its record was kept", pause: &wsm.MergeQueuePause{}, want: &frontendv1.RosterMergeQueuePaused{}},
		{name: "a queue its deploy check holds is paused by the deploy check since the hold began", hold: &sidebar.DeployCheckHold{Since: epoch},
			want: &frontendv1.RosterMergeQueuePaused{PausedAtMs: &at, By: deployCheck}},
		{name: "a deploy check's hold whose start is not known carries no instant", hold: &sidebar.DeployCheckHold{},
			want: &frontendv1.RosterMergeQueuePaused{By: deployCheck}},
		{name: "a real pause is drawn over the deploy check's hold", pause: pausedBy(), hold: &sidebar.DeployCheckHold{Since: epoch.Add(-time.Hour)},
			want: &frontendv1.RosterMergeQueuePaused{PausedAtMs: &at,
				By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_User{User: &frontendv1.RosterMergeQueuePauserUser{}}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Pause: tt.pause, DeployCheck: tt.hold, Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")})

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one")))

			// Assert.
			if got := firstQueue(t, r).GetPaused(); !proto.Equal(got, tt.want) {
				t.Fatalf("paused = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestTheMergeQueueSectionListsAQueueThatHoldsAMerge(t *testing.T) {
	tests := []struct {
		name   string
		queue  sidebar.MergeQueue
		listed bool
	}{
		{"no queue stated", sidebar.MergeQueue{}, false},
		{"a merge in line", sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")}, true},
		{"a paused queue holding nothing", sidebar.MergeQueue{Pause: pausedBy()}, false},
		{"a queue whose merge is only requested", sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			r.SetMergeQueue(theRepo, tt.queue)

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one")))

			// Assert: otherRepo's queue states nothing, so it is never listed.
			roster := latestPush(t, r)
			if got := queueGroup(roster, repo) != nil; got != tt.listed {
				t.Fatalf("fixture repository's queue listed = %v, want %v", got, tt.listed)
			}
			if got := len(queuedGroups(roster)); got != map[bool]int{true: 1, false: 0}[tt.listed] {
				t.Fatalf("queues listed = %d, want only the fixture repository's when it is listed", got)
			}
		})
	}
}

func TestAQueueGroupCarriesItsRepositorysKeyAndLabel(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert.
	group := queueGroup(latestPush(t, r), repo)
	if group.GetKey().GetRepository().GetDir() != repo.Dir || group.GetHeader().GetLabel().GetText() != repo.Name {
		t.Fatalf("group = %v, want the fixture repository's key and label", group)
	}
}

func TestAQueueGroupIsListedThoughItsRepositoryIsCollapsed(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")})
	reg := queueView(workspace("w1", "one"))
	reg.Repositories[0].Folded = true

	// Act.
	r.SetRegistry(reg)

	// Assert.
	if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, []string{"w1"}) {
		t.Fatalf("queue = %v, want the collapsed repository's merge drawn", got)
	}
}

func TestARepositoryWithAQueueAndAMergeHasAGroupInEachSection(t *testing.T) {
	// Arrange: the fixture repository has a merge in line and a merge
	// landed.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")})
	landed := workspace("w-merged", "merged")
	landed.MergedAt = at(0)
	landed.Closed = true

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), landed))

	// Assert: each section draws one group headed by the repository's label,
	// the queue in Merge Queue and the landed merge in Recently Merged.
	roster := latestPush(t, r)
	queues := roster.GetMergeQueue().GetGroups()
	merged := roster.GetRecentlyMerged().GetGroups()
	if len(queues) != 1 || len(merged) != 1 {
		t.Fatalf("groups = %d queued, %d merged, want one each", len(queues), len(merged))
	}
	for _, label := range []string{queues[0].GetHeader().GetLabel().GetText(), merged[0].GetHeader().GetLabel().GetText()} {
		if label != repo.Name {
			t.Fatalf("header = %q, want the repository's label %q", label, repo.Name)
		}
	}
	if got := queueSubjectIDs(queues[0]); !slices.Equal(got, []string{"w1"}) {
		t.Fatalf("queue = %v, want w1", got)
	}
	if got := merged[0].GetSummary().GetCount().GetMerges(); got != 1 {
		t.Fatalf("merged count = %d, want the landed merge", got)
	}
}

func TestTheMergeQueueSectionDrawsEachFrontAsItsHeadAndTheRestWaiting(t *testing.T) {
	// Arrange: three of the fixture repository's workspaces in line, the
	// running one first, and one of otherRepo's on its own queue.
	r, _ := newResolver(t)
	other := workspace("w-other", "other")
	other.Repo = otherRepo.ID
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{
		Workspaces: []ids.WorkspaceID{"w3", "w1", "w2"},
		Line:       inLine("w3", "w1", "w2"),
	})
	r.SetMergeQueue(wsm.RepoKey("/repos/two/.git"), sidebar.MergeQueue{
		Workspaces: []ids.WorkspaceID{"w-other"},
		Line:       inLine("w-other"),
	})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two"), workspace("w3", "three"), workspace("w-idle", "idle"), other))

	// Assert: the groups go in the repository sections' order.
	groups := queuedGroups(latestPush(t, r))
	if len(groups) != 2 {
		t.Fatalf("queue groups = %d, want one per repository with a merge", len(groups))
	}
	if got := groups[0].GetQueue().GetHead().GetSubject().GetName(); got != "three" {
		t.Fatalf("first group's head = %q, want the front, three", got)
	}
	if got, want := queueSubjectIDs(groups[0]), []string{"w3", "w1", "w2"}; !slices.Equal(got, want) {
		t.Fatalf("first group's queue = %v, want %v", got, want)
	}
	if got, want := queueSubjectIDs(groups[1]), []string{"w-other"}; !slices.Equal(got, want) {
		t.Fatalf("second group's queue = %v, want %v", got, want)
	}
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

	// Assert: the queue's header counts nothing, Recently Merged counts no
	// merge, and the repository section and the open count still count the
	// open workspaces.
	roster := latestPush(t, r)
	if got := roster.GetMergeQueue().GetHeader().GetCount(); got != nil {
		t.Fatalf("queue header count = %v, want none", got)
	}
	if got := roster.GetRecentlyMerged().GetHeader().GetCount(); got.GetWorkspaces() != 0 || got == nil {
		t.Fatalf("merged header count = %v, want set to 0", got)
	}
	if got := roster.GetWorkspaces().GetRepository().GetSections()[0].GetHeader().GetCount().GetWorkspaces(); got != 3 {
		t.Fatalf("repository header count = %d, want its 3 open workspaces", got)
	}
	if got := roster.GetWorkspaces().GetRepository().GetOpenCount().GetWorkspaces(); got != 4 {
		t.Fatalf("open count = %d, want the 4 open workspaces", got)
	}
}

func TestEachMergeInTheQueueIsDrawnUnderItsOwnName(t *testing.T) {
	type drawn struct {
		workspace, name string
	}
	tests := []struct {
		name       string
		line       []sidebar.QueueEntry
		workspaces []wsm.Workspace
		want       []drawn
	}{
		{
			name:       "a merge is drawn under the landing workspace's name",
			line:       []sidebar.QueueEntry{{Workspace: "w1", Admitted: true, Clock: activeClock(1)}},
			workspaces: []wsm.Workspace{workspace("w1", "one")},
			want:       []drawn{{workspace: "w1", name: "one"}},
		},
		{
			name: "several merges are each drawn under their own workspace's name",
			line: []sidebar.QueueEntry{
				{Workspace: "w1", Admitted: true, Clock: activeClock(1)},
				{Workspace: "w2", Clock: waitingClock(1, 0)},
			},
			workspaces: []wsm.Workspace{workspace("w1", "one"), workspace("w2", "two")},
			want:       []drawn{{workspace: "w1", name: "one"}, {workspace: "w2", name: "two"}},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: tc.line})

			// Act.
			r.SetRegistry(queueView(tc.workspaces...))

			// Assert.
			queue := firstQueue(t, r)
			subjects := []*frontendv1.RosterMergeQueueSubject{queue.GetHead().GetSubject()}
			for _, waiting := range queue.GetWaiting() {
				subjects = append(subjects, waiting.GetSubject())
			}
			got := make([]drawn, 0, len(subjects))
			for _, sub := range subjects {
				got = append(got, drawn{workspace: sub.GetWorkspace().GetId(), name: sub.GetName()})
			}
			if !slices.Equal(got, tc.want) {
				t.Fatalf("drawn = %+v, want %+v", got, tc.want)
			}
		})
	}
}

func TestEveryMergeInTheQueueCarriesTheBubbleItReveals(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	line := inLine("w1", "w2")
	line[0].Reveal = &frontendv1.FeedId{Value: "bubble-1"}
	line[1].Reveal = &frontendv1.FeedId{Value: "bubble-2"}
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1", "w2"}, Line: line})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	queue := firstQueue(t, r)
	if got := queue.GetHead().GetSubject().GetReveal().GetValue(); got != "bubble-1" {
		t.Fatalf("head reveal = %q, want bubble-1", got)
	}
	if got := queue.GetWaiting()[0].GetSubject().GetReveal().GetValue(); got != "bubble-2" {
		t.Fatalf("waiting reveal = %q, want bubble-2", got)
	}
}

func TestTheHeadStatesItsStanding(t *testing.T) {
	tests := []struct {
		name     string
		admitted bool
		facts    *footer.MergeFacts
		want     string
	}{
		{name: "a front not yet admitted waits", want: "waiting"},
		{name: "an admitted front merges", admitted: true, want: "merging"},
		{name: "an admitted front merges without naming the step its facts stand on", admitted: true, facts: &footer.MergeFacts{State: "merging", Step: footer.StepRebasing, Replayed: 3, Total: 7}, want: "merging"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			r.SetRegistry(queueView(workspace("w1", "one")))
			if tt.facts != nil {
				r.SetMerge("w1", *tt.facts)
			}

			// Act.
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"},
				Line: []sidebar.QueueEntry{{Workspace: "w1", Admitted: tt.admitted, Clock: activeClock(1)}}})

			// Assert.
			head := firstQueue(t, r).GetHead()
			switch tt.want {
			case "waiting":
				if waiting := head.GetWaiting(); waiting == nil || !proto.Equal(waiting, &frontendv1.RosterMergeQueueHeadWaiting{}) {
					t.Fatalf("head = %v, want waiting", head)
				}
			case "merging":
				if merging := head.GetMerging(); merging == nil || !proto.Equal(merging, &frontendv1.RosterMergeQueueHeadMerging{}) {
					t.Fatalf("head = %v, want merging", head)
				}
			}
		})
	}
}

func TestTheHeadCarriesItsStages(t *testing.T) {
	// Arrange.
	r, _ := newResolver(t)
	line := inLine("w1")
	line[0].Stages = []*frontendv1.RosterMergeQueueStage{{Label: "queue", Round: 1,
		State: &frontendv1.RosterMergeQueueStage_Live{Live: &frontendv1.RosterMergeQueueStageLive{StartedAtMs: 5}}}}
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: line})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert.
	if got := firstQueue(t, r).GetHead().GetStages(); len(got) != 1 || !proto.Equal(got[0], line[0].Stages[0]) {
		t.Fatalf("stages = %v, want the front's", got)
	}
}

func TestAWaitingMergeCarriesItsWaitingClock(t *testing.T) {
	// Arrange: w2 waits again after an active stretch, having waited 40
	// minutes before it.
	r, _ := newResolver(t)
	line := inLine("w1", "w2")
	line[1].Clock = waitingClock(9_000, 40*time.Minute)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1", "w2"}, Line: line})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	got := firstQueue(t, r).GetWaiting()[0].GetClock()
	want := &frontendv1.RosterMergeQueueWaitingClock{WaitingSinceMs: 9_000, WaitedBeforeMs: (40 * time.Minute).Milliseconds()}
	if !proto.Equal(got, want) {
		t.Fatalf("waiting clock = %v, want %v", got, want)
	}
}

func TestAPausedQueueSaysSo(t *testing.T) {
	tests := []struct {
		name   string
		paused bool
	}{
		{"a paused queue", true},
		{"a running queue", false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			queue := sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: inLine("w1")}
			if tt.paused {
				queue.Pause = pausedBy()
			}
			r.SetMergeQueue(theRepo, queue)

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one")))

			// Assert.
			if got := firstQueue(t, r).GetPaused() != nil; got != tt.paused {
				t.Fatalf("paused = %v, want %v", got, tt.paused)
			}
		})
	}
}

func TestAMergeOnlyRequestedIsNotInTheQueueView(t *testing.T) {
	// Arrange: w2 has a row on the queue but is not in line yet.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1", "w2"}, Line: inLine("w1")})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, []string{"w1"}) {
		t.Fatalf("queue = %v, want only the merge in line", got)
	}
}

func TestAQueueWhoseLineAloneIsSetIsKept(t *testing.T) {
	// Arrange: a queue stated with a line and nothing else.
	r, _ := newResolver(t)
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Act.
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: inLine("w1")})

	// Assert.
	if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, []string{"w1"}) {
		t.Fatalf("queue = %v, want the line's merge", got)
	}
}

func TestAMergeInLineTheRegistryDoesNotCarryIsRecordedAndNotDrawn(t *testing.T) {
	// Arrange.
	r, logs := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: inLine("w-gone", "w1")})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert.
	if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, []string{"w1"}) {
		t.Fatalf("queue = %v, want the registered merge alone", got)
	}
	if !hasError(logs.Records(), "daemon.sidebar.queue_lines") {
		t.Fatal("the unregistered merge in line was not recorded at error")
	}
}

func TestAMergeOfAWorkspaceTheRegistryDoesNotCarryIsRecordedAndNotDrawn(t *testing.T) {
	// Arrange: the front is a workspace gone from the registry.
	r, logs := newResolver(t)
	line := inLine("w1", "w2")
	line[0].Workspace = "w-gone"
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: line})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, []string{"w2"}) {
		t.Fatalf("queue = %v, want the registered merge alone", got)
	}
	if !hasError(logs.Records(), "daemon.sidebar.queue_lines") {
		t.Fatal("the merge of an unregistered workspace was not recorded at error")
	}
}

func TestTwoQueuesOfOneRepositoryAreRecordedAndBothDrawn(t *testing.T) {
	// Arrange.
	r, logs := newResolver(t)
	r.SetMergeQueue(wsm.RepoKey("/a/.git"), sidebar.MergeQueue{Line: inLine("w1")})
	// The second queue's head waits to be admitted, so it is drawn as one of
	// the merges waiting behind the first queue's head.
	second := inLine("w2")
	second[0].Admitted, second[0].Clock = false, waitingClock(1, 0)
	r.SetMergeQueue(wsm.RepoKey("/b/.git"), sidebar.MergeQueue{Line: second})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert: both, in queue-key order.
	if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, []string{"w1", "w2"}) {
		t.Fatalf("queue = %v, want both queues' merges", got)
	}
	if !hasError(logs.Records(), "daemon.sidebar.queue_lines") {
		t.Fatal("two queues of one repository were not recorded at error")
	}
}

func TestTheMergeQueueHeadCarriesItsClockInTheStretchItIsIn(t *testing.T) {
	cases := []struct {
		name     string
		admitted bool
		clock    wsm.MergeClock
		want     *frontendv1.RosterMergeQueueHeadClock
	}{
		{name: "an admitted head counts from when it became active", admitted: true, clock: activeClock(1_700_000_900_000),
			want: &frontendv1.RosterMergeQueueHeadClock{Stretch: &frontendv1.RosterMergeQueueHeadClock_Active{
				Active: &frontendv1.RosterMergeQueueActiveClock{ActiveSinceMs: 1_700_000_900_000}}}},
		{name: "a head waiting to be admitted counts its whole wait", clock: waitingClock(1_700_000_900_000, 3*time.Minute),
			want: &frontendv1.RosterMergeQueueHeadClock{Stretch: &frontendv1.RosterMergeQueueHeadClock_Waiting{
				Waiting: &frontendv1.RosterMergeQueueWaitingClock{WaitingSinceMs: 1_700_000_900_000, WaitedBeforeMs: (3 * time.Minute).Milliseconds()}}}},
		{name: "a head a restart returned to its place stays active", clock: activeClock(1_700_000_900_000),
			want: &frontendv1.RosterMergeQueueHeadClock{Stretch: &frontendv1.RosterMergeQueueHeadClock_Active{
				Active: &frontendv1.RosterMergeQueueActiveClock{ActiveSinceMs: 1_700_000_900_000}}}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r, _ := newResolver(t)
			line := inLine("w1")
			line[0].Admitted, line[0].Clock = tc.admitted, tc.clock
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w1"}, Line: line})

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one")))

			// Assert.
			if got := queuedGroups(latestPush(t, r))[0].GetQueue().GetHead().GetClock(); !proto.Equal(got, tc.want) {
				t.Fatalf("head clock = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestAMergeWhoseClockItsLineCannotCarryIsRecordedAndNotDrawn(t *testing.T) {
	cases := []struct {
		name  string
		queue func() sidebar.MergeQueue
		drawn func(*frontendv1.RosterRepoMergeQueue) bool
		phase string
		want  string
	}{
		{name: "a head counting nothing",
			queue: func() sidebar.MergeQueue {
				line := inLine("w1", "w2")
				line[0].Clock = wsm.MergeClock{}
				return sidebar.MergeQueue{Line: line}
			},
			drawn: func(q *frontendv1.RosterRepoMergeQueue) bool { return q.Head != nil }, phase: "none", want: "active or waiting"},
		{name: "a merge in line on an active clock",
			queue: func() sidebar.MergeQueue {
				line := inLine("w1", "w2")
				line[1].Clock = activeClock(1)
				return sidebar.MergeQueue{Line: line}
			},
			drawn: func(q *frontendv1.RosterRepoMergeQueue) bool { return len(q.Waiting) != 0 }, phase: "active", want: "waiting"},
		{name: "a merge fixing tests on a waiting clock",
			queue: func() sidebar.MergeQueue {
				return sidebar.MergeQueue{Line: inLine("w1"), Remediating: []sidebar.QueueEntry{
					{Workspace: "w2", Repair: sidebar.RepairFixingTests, Clock: waitingClock(1, 0)}}}
			},
			drawn: func(q *frontendv1.RosterRepoMergeQueue) bool { return q.FixingTests != nil }, phase: "waiting", want: "active"},
		{name: "a merge resolving conflicts on a waiting clock",
			queue: func() sidebar.MergeQueue {
				return sidebar.MergeQueue{Line: inLine("w1"), Remediating: []sidebar.QueueEntry{
					{Workspace: "w2", Repair: sidebar.RepairResolvingConflicts, Clock: waitingClock(1, 0)}}}
			},
			drawn: func(q *frontendv1.RosterRepoMergeQueue) bool { return len(q.ResolvingConflicts) != 0 }, phase: "waiting", want: "active"},
		{name: "a merge awaiting the fixing-tests slot on an active clock",
			queue: func() sidebar.MergeQueue {
				return sidebar.MergeQueue{Line: inLine("w1"), Remediating: []sidebar.QueueEntry{
					{Workspace: "w2", Repair: sidebar.RepairAwaitingFixingTests, Clock: activeClock(1)}}}
			},
			drawn: func(q *frontendv1.RosterRepoMergeQueue) bool { return len(q.AwaitingFixingTests) != 0 }, phase: "active", want: "waiting"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r, logs := newResolver(t)
			queue := tc.queue()
			queue.Workspaces = []ids.WorkspaceID{"w1", "w2"}
			r.SetMergeQueue(theRepo, queue)

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

			// Assert.
			if tc.drawn(queuedGroups(latestPush(t, r))[0].GetQueue()) {
				t.Fatalf("the merge on a clock its line cannot carry was drawn")
			}
			rec, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.merge_queue",
				Message: "a merge's clock is in a phase its line cannot carry, so it is not drawn"})
			if !ok || rec.Context["clock_phase"] != tc.phase || rec.Context["want_phase"] != tc.want {
				t.Fatalf("ERROR record = %+v (found %v), want clock_phase %q and want_phase %q", rec, ok, tc.phase, tc.want)
			}
		})
	}
}

func TestTheMergeQueueDrawsAMergeRemediatingOutOfLineAsItsSecondSpot(t *testing.T) {
	// Arrange: w2 heads the line; w1 stepped aside to fix its tests.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{
		Workspaces:  []ids.WorkspaceID{"w2", "w1"},
		Line:        inLine("w2"),
		Remediating: []sidebar.QueueEntry{{Workspace: "w1", Clock: activeClock(1_700_000_000_000), Repair: sidebar.RepairFixingTests}},
	})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert.
	queue := queuedGroups(latestPush(t, r))[0].GetQueue()
	if got := queue.GetHead().GetSubject().GetName(); got != "two" {
		t.Fatalf("head = %q, want two, the merge now at the head", got)
	}
	aside := queue.GetFixingTests()
	if aside.GetSubject().GetName() != "one" || aside.GetClock().GetActiveSinceMs() != 1_700_000_000_000 {
		t.Fatalf("fixing tests = %v, want one, active since 1700000000000", aside)
	}
}

func TestAMergeOutOfLineIsDrawnAtTheRepairSlotItHoldsOrAwaits(t *testing.T) {
	cases := []struct {
		name   string
		repair sidebar.QueueRepair
		want   func(*frontendv1.RosterRepoMergeQueue) string
	}{
		{name: "the merge holding the fixing-tests slot", repair: sidebar.RepairFixingTests,
			want: func(q *frontendv1.RosterRepoMergeQueue) string { return q.GetFixingTests().GetSubject().GetName() }},
		{name: "a merge resolving conflicts", repair: sidebar.RepairResolvingConflicts,
			want: func(q *frontendv1.RosterRepoMergeQueue) string {
				if len(q.GetResolvingConflicts()) != 1 {
					return ""
				}
				return q.GetResolvingConflicts()[0].GetSubject().GetName()
			}},
		{name: "a merge awaiting the fixing-tests slot", repair: sidebar.RepairAwaitingFixingTests,
			want: func(q *frontendv1.RosterRepoMergeQueue) string {
				if len(q.GetAwaitingFixingTests()) != 1 {
					return ""
				}
				return q.GetAwaitingFixingTests()[0].GetSubject().GetName()
			}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{
				Workspaces:  []ids.WorkspaceID{"w2", "w1"},
				Line:        inLine("w2"),
				Remediating: []sidebar.QueueEntry{{Workspace: "w1", Clock: repairClock(tc.repair), Repair: tc.repair}},
			})

			// Act
			r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

			// Assert
			if got := tc.want(queuedGroups(latestPush(t, r))[0].GetQueue()); got != "one" {
				t.Fatalf("drawn at %s: %q, want one", tc.name, got)
			}
		})
	}
}

func TestASecondHolderOfARepairSlotIsRecordedAndNotDrawn(t *testing.T) {
	// Arrange: two merges both claim the fixing-tests slot.
	r, log := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{
		Workspaces: []ids.WorkspaceID{"w1", "w2"},
		Remediating: []sidebar.QueueEntry{
			{Workspace: "w1", Clock: activeClock(1), Repair: sidebar.RepairFixingTests},
			{Workspace: "w2", Clock: activeClock(2), Repair: sidebar.RepairFixingTests},
		},
	})

	// Act
	r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two")))

	// Assert
	if got := queuedGroups(latestPush(t, r))[0].GetQueue().GetFixingTests().GetSubject().GetName(); got != "one" {
		t.Fatalf("fixing tests = %q, want the first holder, one", got)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.merge_queue",
		Message: "a second merge holds a repair slot of the queue, so it is not drawn"})
	if !ok || rec.Context["workspace_id"] != "w2" || rec.Context["repair"] != "fixing_tests" {
		t.Fatalf("ERROR record = %+v (found %v), want the second holder named with its slot", rec, ok)
	}
}

func TestAMergeOutOfLineNamingNoRepairSlotIsRecordedAndNotDrawn(t *testing.T) {
	// Arrange
	r, log := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{
		Workspaces:  []ids.WorkspaceID{"w1"},
		Remediating: []sidebar.QueueEntry{{Workspace: "w1", Clock: activeClock(1)}},
	})

	// Act
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert
	queue := queuedGroups(latestPush(t, r))[0].GetQueue()
	if queue.FixingTests != nil || len(queue.ResolvingConflicts) != 0 || len(queue.AwaitingFixingTests) != 0 {
		t.Fatalf("queue = %v, want the merge drawn at no slot", queue)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.merge_queue",
		Message: "a merge out of line names no repair slot, so it is not drawn"}); !ok {
		t.Fatal("no ERROR record of the merge naming no slot")
	}
}

func TestAQueueWhoseOnlyMergeRemediatesIsListedWithNoHead(t *testing.T) {
	// Arrange: the line is empty; w1 remediates out of line.
	r, _ := newResolver(t)
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{
		Workspaces:  []ids.WorkspaceID{"w1"},
		Remediating: []sidebar.QueueEntry{{Workspace: "w1", Clock: activeClock(1), Repair: sidebar.RepairResolvingConflicts}},
	})

	// Act.
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert.
	groups := queuedGroups(latestPush(t, r))
	if len(groups) != 1 {
		t.Fatalf("queue groups = %d, want the queue listed while a merge remediates", len(groups))
	}
	if queue := groups[0].GetQueue(); queue.Head != nil || queue.GetResolvingConflicts() == nil {
		t.Fatalf("queue = %v, want no head and the merge resolving conflicts", queue)
	}
}

func TestTheMergeQueueDrawsTheWorkspacesStandingInAGithubMergeQueue(t *testing.T) {
	cases := []struct {
		name     string
		agentRun bool
		wantHead string
	}{
		{name: "a queue holding only GitHub standings is listed with no head"},
		{name: "GitHub standings are drawn beside the merge agent-repl runs", agentRun: true, wantHead: "three"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: w1 stands third and w2 fifth of five in GitHub's queue.
			r, _ := newResolver(t)
			if tc.agentRun {
				r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w3"}, Line: inLine("w3")})
			}
			r.SetGithubQueue([]sidebar.GithubQueueEntry{
				{Workspace: "w1", Place: 3, Total: 5, QueuedAt: time.UnixMilli(1_700_000_000_000)},
				{Workspace: "w2", Place: 5, Total: 5, QueuedAt: time.UnixMilli(1_700_000_000_001)},
			})

			// Act
			r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two"), workspace("w3", "three")))

			// Assert
			groups := queuedGroups(latestPush(t, r))
			if len(groups) != 1 {
				t.Fatalf("queue groups = %d, want the repository's one", len(groups))
			}
			queue := groups[0].GetQueue()
			if got := queue.GetHead().GetSubject().GetName(); got != tc.wantHead {
				t.Fatalf("head = %q, want %q", got, tc.wantHead)
			}
			gh := queue.GetGithub()
			if len(gh) != 2 || gh[0].GetSubject().GetName() != "one" || gh[0].GetPlace().GetPlace() != 3 || gh[0].GetPlace().GetTotal() != 5 ||
				gh[0].GetQueuedAtMs() != 1_700_000_000_000 || gh[1].GetSubject().GetName() != "two" || gh[1].GetPlace().GetPlace() != 5 {
				t.Fatalf("github = %v, want one at 3 of 5 then two at 5 of 5", gh)
			}
		})
	}
}

func TestAGithubStandingOfAWorkspaceNotInTheRegistryIsRecordedAndNotDrawn(t *testing.T) {
	// Arrange
	r, log := newResolver(t)
	r.SetGithubQueue([]sidebar.GithubQueueEntry{{Workspace: "gone", Place: 1, Total: 1, QueuedAt: time.UnixMilli(1)}})

	// Act
	r.SetRegistry(queueView(workspace("w1", "one")))

	// Assert
	if groups := queuedGroups(latestPush(t, r)); len(groups) != 0 {
		t.Fatalf("queue groups = %v, want none", groups)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.queue_lines",
		Message: "a workspace standing in a GitHub merge queue is not in the registry, so it is not drawn"}); !ok {
		t.Fatalf("no error record of the unregistered standing")
	}
}

func TestTheMergeQueueDrawsTheDeployCheckItWaitsOnWithItsClickTarget(t *testing.T) {
	cases := []struct {
		name       string
		mediation  sidebar.QueueMediation
		wantLabel  string
		wantTarget string
	}{
		{name: "a repository's first deploy rolling out selects nothing", mediation: sidebar.QueueMediation{Stage: sidebar.MediationWaiting}, wantLabel: "waiting"},
		{name: "a later deploy rolling out selects the mediator", mediation: sidebar.QueueMediation{Stage: sidebar.MediationWaiting, Mediator: "w2"},
			wantLabel: "waiting", wantTarget: "w2"},
		{name: "an assessed deploy selects the mediator", mediation: sidebar.QueueMediation{Stage: sidebar.MediationChecking, Mediator: "w2"},
			wantLabel: "checking", wantTarget: "w2"},
		{name: "a fixed deploy selects the mediator", mediation: sidebar.QueueMediation{Stage: sidebar.MediationFixing, Mediator: "w2"},
			wantLabel: "fixing", wantTarget: "w2"},
		{name: "a fix under test selects the mediator standing by", mediation: sidebar.QueueMediation{Stage: sidebar.MediationTesting, Mediator: "w2"},
			wantLabel: "testing", wantTarget: "w2"},
		{name: "an escalated check selects the mediator", mediation: sidebar.QueueMediation{Stage: sidebar.MediationEscalated, Mediator: "w2"},
			wantLabel: "escalated", wantTarget: "w2"},
		{name: "an escalated check with no mediator recorded selects nothing", mediation: sidebar.QueueMediation{Stage: sidebar.MediationEscalated},
			wantLabel: "escalated"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: nothing in line; the deploy owes the repository a check.
			r, _ := newResolver(t)
			m := tc.mediation
			m.Repo = repo.ID
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Mediation: &m})

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "deploy-mediator")))

			// Assert.
			groups := queuedGroups(latestPush(t, r))
			if len(groups) != 1 {
				t.Fatalf("queue groups = %d, want the repository's queue listed while its deploy is checked", len(groups))
			}
			got := groups[0].GetQueue().GetMediation()
			label, target := "", ""
			switch standing := got.GetStanding().(type) {
			case *frontendv1.RosterMergeQueueMediation_Waiting:
				label, target = "waiting", standing.Waiting.GetTarget().GetWorkspace().GetId()
			case *frontendv1.RosterMergeQueueMediation_Checking:
				label, target = "checking", standing.Checking.GetTarget().GetWorkspace().GetId()
			case *frontendv1.RosterMergeQueueMediation_Fixing:
				label, target = "fixing", standing.Fixing.GetTarget().GetWorkspace().GetId()
			case *frontendv1.RosterMergeQueueMediation_Testing:
				label, target = "testing", standing.Testing.GetTarget().GetWorkspace().GetId()
			case *frontendv1.RosterMergeQueueMediation_Escalated:
				label, target = "escalated", standing.Escalated.GetTarget().GetWorkspace().GetId()
			}
			if label != tc.wantLabel || target != tc.wantTarget {
				t.Fatalf("label = %s selecting %q, want %s selecting %q", label, target, tc.wantLabel, tc.wantTarget)
			}
		})
	}
}

func TestAnEscalatedCheckIsDrawnFixingOnlyWhileItsMediatorIsMidTurn(t *testing.T) {
	cases := []struct {
		name      string
		turns     func(r sidebar.Resolver)
		wantLabel string
	}{
		{name: "a mediator with no turn leaves the check the user's", turns: func(sidebar.Resolver) {}, wantLabel: "escalated"},
		{name: "a mediator mid-turn draws the check as fixing", turns: func(r sidebar.Resolver) {
			r.SetTurn("w2", &footer.TurnStarted{At: time.UnixMilli(1), Act: footer.ActPrompt})
		}, wantLabel: "fixing"},
		{name: "a mediator's turn that ended with no finish leaves the check the user's again", turns: func(r sidebar.Resolver) {
			r.SetTurn("w2", &footer.TurnStarted{At: time.UnixMilli(1), Act: footer.ActPrompt})
			r.SetTurnEnded("w2", wsm.CloseCompleted)
		}, wantLabel: "escalated"},
		{name: "another workspace's turn does not draw the check as fixing", turns: func(r sidebar.Resolver) {
			r.SetTurn("w1", &footer.TurnStarted{At: time.UnixMilli(1), Act: footer.ActPrompt})
		}, wantLabel: "escalated"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the repository's deploy check is escalated to w2.
			r, _ := newResolver(t)
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Mediation: &sidebar.QueueMediation{Repo: repo.ID, Stage: sidebar.MediationEscalated, Mediator: "w2"}})
			r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "deploy-mediator")))

			// Act.
			tc.turns(r)

			// Assert.
			groups := queuedGroups(latestPush(t, r))
			if len(groups) != 1 {
				t.Fatalf("queue groups = %d, want the repository's queue listed", len(groups))
			}
			label, target := "", ""
			switch standing := groups[0].GetQueue().GetMediation().GetStanding().(type) {
			case *frontendv1.RosterMergeQueueMediation_Fixing:
				label, target = "fixing", standing.Fixing.GetTarget().GetWorkspace().GetId()
			case *frontendv1.RosterMergeQueueMediation_Escalated:
				label, target = "escalated", standing.Escalated.GetTarget().GetWorkspace().GetId()
			}
			if label != tc.wantLabel || target != "w2" {
				t.Fatalf("label = %s selecting %q, want %s selecting w2", label, target, tc.wantLabel)
			}
		})
	}
}

func TestADeployMediatorTheRegistryDoesNotCarryIsRecorded(t *testing.T) {
	cases := []struct {
		name      string
		stage     sidebar.MediationStage
		wantLabel bool
	}{
		{name: "rolling out, the label is drawn unclickable", stage: sidebar.MediationWaiting, wantLabel: true},
		{name: "assessing, no label is drawn without its target", stage: sidebar.MediationChecking},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			r, logs := newResolver(t)
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Mediation: &sidebar.QueueMediation{Repo: repo.ID, Stage: tc.stage, Mediator: "gone"}})

			// Act.
			r.SetRegistry(queueView(workspace("w1", "one")))

			// Assert.
			groups := queuedGroups(latestPush(t, r))
			if len(groups) != 1 || (groups[0].GetQueue().GetMediation() != nil) != tc.wantLabel {
				t.Fatalf("groups = %v, want a label drawn %v", groups, tc.wantLabel)
			}
			if _, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.merge_queue",
				Message: "the deploy mediator is one the registry does not carry, so the label selects nothing"}); !ok {
				t.Fatalf("records = %v, want the unregistered workspace at ERROR", logs.Records())
			}
		})
	}
}

func TestEveryBandSectionStatesItsHeight(t *testing.T) {
	tests := []struct {
		name string
		set  func(*wsm.SidebarView, wsm.SectionHeight)
		read func(t *testing.T, r sidebar.Resolver) (fitted bool, lines uint32, sized bool)
	}{
		{
			name: "merge queue",
			set:  func(v *wsm.SidebarView, h wsm.SectionHeight) { v.MergeQueueHeight = h },
			read: func(t *testing.T, r sidebar.Resolver) (bool, uint32, bool) {
				s := latestPush(t, r).GetMergeQueue()
				return s.GetFitted() != nil, s.GetSized().GetLines(), s.GetSized() != nil
			},
		},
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

func TestTheWaitingMergesAreNumberedInTheOrderTheQueueReports(t *testing.T) {
	tests := []struct {
		name string
		line []sidebar.QueueEntry
	}{
		{
			name: "a returner waiting first behind the head is numbered first",
			line: inLine("w1", "w2", "w3", "w4"),
		},
		{
			name: "a merge admitted behind the head is numbered at its place in line",
			line: []sidebar.QueueEntry{
				{Workspace: "w1", Admitted: true, Clock: activeClock(1)},
				{Workspace: "w3", Clock: waitingClock(1, 0)},
				{Workspace: "w2", Admitted: true, Clock: waitingClock(1, 0)},
				{Workspace: "w4", Clock: waitingClock(1, 0)},
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			var status []string
			var members []ids.WorkspaceID
			for _, entry := range tt.line {
				status = append(status, string(entry.Workspace))
				members = append(members, entry.Workspace)
			}
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Workspaces: members, Line: tt.line})

			// Act
			r.SetRegistry(queueView(workspace("w1", "one"), workspace("w2", "two"), workspace("w3", "three"), workspace("w4", "four")))

			// Assert: the head, then the waiting merges, whose numbers are
			// their places in the drawn list, read in the status's order.
			if got := queueSubjectIDs(queueGroup(latestPush(t, r), repo)); !slices.Equal(got, status) {
				t.Fatalf("drawn order = %v, want the status order %v", got, status)
			}
		})
	}
}

func TestTheMergeStillDeployingHeadsItsQueueUntilItsCheckEnds(t *testing.T) {
	deploying := &sidebar.QueueEntry{Workspace: "w-landed", Admitted: true, Clock: activeClock(1)}
	waiting := sidebar.QueueEntry{Workspace: "w2", Clock: waitingClock(1, 0)}
	tests := []struct {
		name        string
		queue       sidebar.MergeQueue
		wantHead    string
		wantWaiting []string
		wantBroken  bool
	}{
		{name: "alone, it heads its queue", wantHead: "landed",
			queue: sidebar.MergeQueue{Deploying: deploying}},
		{name: "the merges in line wait behind it", wantHead: "landed", wantWaiting: []string{"two"},
			queue: sidebar.MergeQueue{Deploying: deploying, Workspaces: []ids.WorkspaceID{"w2"}, Line: []sidebar.QueueEntry{waiting}}},
		{name: "a merge in line admitted beside it is a broken hold, and it still heads", wantHead: "landed", wantBroken: true,
			queue: sidebar.MergeQueue{Deploying: deploying, Workspaces: []ids.WorkspaceID{"w2"}, Line: inLine("w2")}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, logs := newResolver(t)
			r.SetMergeQueue(theRepo, tt.queue)

			// Act
			r.SetRegistry(queueView(workspace("w-landed", "landed"), workspace("w2", "two")))

			// Assert
			groups := queuedGroups(latestPush(t, r))
			if len(groups) != 1 {
				t.Fatalf("queue groups = %v, want the queue listed", groups)
			}
			queue := groups[0].GetQueue()
			if got := queue.GetHead().GetSubject().GetName(); got != tt.wantHead {
				t.Fatalf("head = %q, want %q", got, tt.wantHead)
			}
			var got []string
			for _, w := range queue.GetWaiting() {
				got = append(got, w.GetSubject().GetName())
			}
			if !slices.Equal(got, tt.wantWaiting) {
				t.Fatalf("waiting = %v, want %v", got, tt.wantWaiting)
			}
			_, broken := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.sidebar.merge_queue",
				Message: "a merge in line was admitted while a landed merge still deploying held the head; the hold was broken",
				Match:   func(r dlog.Record) bool { return r.Context["deploying"] == "w-landed" && r.Context["admitted"] == "w2" }})
			if broken != tt.wantBroken {
				t.Fatalf("broken hold recorded = %v, want %v: %+v", broken, tt.wantBroken, logs.Records())
			}
		})
	}
}

// A broken hold is a fact of the queue the roster took, recorded once when
// the queue first holds it, never again for each render or republish of the
// same pair.
func TestABrokenHoldIsRecordedOncePerHold(t *testing.T) {
	deploying := &sidebar.QueueEntry{Workspace: "w-landed", Admitted: true, Clock: activeClock(1)}
	broken := func(front ids.WorkspaceID) sidebar.MergeQueue {
		return sidebar.MergeQueue{Deploying: deploying, Workspaces: []ids.WorkspaceID{"w2", "w3"}, Line: inLine(front)}
	}
	cleared := sidebar.MergeQueue{Workspaces: []ids.WorkspaceID{"w2", "w3"}, Line: inLine("w2")}
	held := sidebar.MergeQueue{Deploying: deploying, Workspaces: []ids.WorkspaceID{"w2"}, Line: []sidebar.QueueEntry{{Workspace: "w2", Clock: waitingClock(1, 0)}}}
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
