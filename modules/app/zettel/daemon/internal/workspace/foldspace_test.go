package workspace

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
	"zettel/daemon/internal/wsm/wsmtest"
)

// foldRepository folds repository REPO's space through FoldSpace, naming its
// lead, which the fixture's store gains as the store always holds one.
func foldRepository(ctx context.Context, f *fixture, repo ids.RepoID, folded bool, requester FoldRequester) error {
	return f.verbs.FoldSpace(ctx, spaceLead(f, ids.WorkspaceID("lead-"+string(repo)), repo, wsm.SpaceRepository), folded, requester)
}

// foldSubsection folds subsection SUB's space through FoldSpace, naming its
// lead, whose id is the subsection's.
func foldSubsection(ctx context.Context, f *fixture, sub ids.SubsectionID, folded bool, requester FoldRequester) error {
	var repo ids.RepoID
	for _, s := range f.db.subsections {
		if s.ID == sub {
			repo = s.Repo
		}
	}
	return f.verbs.FoldSpace(ctx, spaceLead(f, ids.WorkspaceID(sub), repo, wsm.SpaceSubsection), folded, requester)
}

// spaceLead registers ID in the fixture's store as the lead of a space of
// KIND in REPO, unless it is there already, and answers it.
func spaceLead(f *fixture, id ids.WorkspaceID, repo ids.RepoID, kind wsm.SpaceKind) ids.WorkspaceID {
	if _, ok := f.db.workspaces[id]; !ok {
		lead := wsm.Workspace{ID: id, Repo: repo, Leads: kind}
		// A lead made with its space that the fixture makes no worktree for
		// owes it, as the store holds one (wsmtest.SpaceLeads).
		if kind.MadeWithItsSpace() {
			owed := wsmtest.LeadWorktreeOwedAt
			lead.WorktreeOwedAt = &owed
		}
		f.db.workspaces[id] = lead
	}
	return id
}

func TestFoldRepositoryRecordsTheFoldAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
	}{{"collapse", true}, {"expand", false}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Folded: !tt.folded})

			// Act
			err := foldRepository(context.Background(), f, "repo-1", tt.folded, testRequester)

			// Assert
			if err != nil {
				t.Fatalf("FoldSpace: %v", err)
			}
			if f.db.repositories[0].Folded != tt.folded {
				t.Fatalf("recorded fold = %v, want %v", f.db.repositories[0].Folded, tt.folded)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
		})
	}
}

func TestFoldRepositorySurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.db.setFoldedErr = errors.New("disk I/O error")

	// Act
	err := foldRepository(context.Background(), f, "repo-1", true, testRequester)

	// Assert
	if err == nil {
		t.Fatal("a failed fold write was answered as success")
	}
	if _, refused := AsRefusal(err); refused {
		t.Fatalf("a failed write was answered as a refusal: %v", err)
	}
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError && r.Operation == opFoldRepository {
			found = true
		}
	}
	if !found {
		t.Fatal("the failed write was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed fold", len(f.sidebar.registries))
	}
}

// inRepo files a fixture workspace under a repository.
func inRepo(f *fixture, ws ids.WorkspaceID, repo ids.RepoID, closed bool) {
	record := f.db.workspaces[ws]
	record.Repo, record.Finished = repo, closed
	f.db.workspaces[ws] = record
}

func TestCollapsingARepositoryStandsItsOpenWorkspacesDown(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-1", false)

	// Act
	if err := foldRepository(context.Background(), f, "repo-1", true, testRequester); err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}

	// Assert
	if !slices.Equal(f.standDowns, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("stand-downs = %v, want the section's workspace", f.standDowns)
	}
}

func TestCollapsingARepositoryLeavesAnotherRepositorysWorkspaces(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-2", false)

	// Act
	if err := foldRepository(context.Background(), f, "repo-1", true, testRequester); err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}

	// Assert
	if len(f.standDowns) != 0 {
		t.Fatalf("stand-downs = %v, want none outside the section", f.standDowns)
	}
}

// TestCollapsingARepositoryFoldsItsWorkspacesCrossRepositoryChildren pins the
// fold's membership to the tab bar's: a child of another repository is drawn
// under its parent, in the parent's section, so that section's collapse folds
// it and the child's own repository's does not.
func TestCollapsingARepositoryFoldsItsWorkspacesCrossRepositoryChildren(t *testing.T) {
	tests := []struct {
		name string
		repo ids.RepoID
		want []ids.WorkspaceID
	}{
		{name: "the parent's repository folds the child with its parent", repo: "repo-1", want: []ids.WorkspaceID{"c1", "p1"}},
		{name: "the child's own repository folds nothing", repo: "repo-2", want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"}, wsm.Repository{ID: "repo-2"})
			f.workspace("p1", t.TempDir())
			inRepo(f, "p1", "repo-1", false)
			f.workspace("c1", t.TempDir())
			inRepo(f, "c1", "repo-2", false)
			child := f.db.workspaces["c1"]
			parent := ids.WorkspaceID("p1")
			child.Parent = &parent
			f.db.workspaces["c1"] = child

			// Act
			if err := foldRepository(context.Background(), f, tt.repo, true, testRequester); err != nil {
				t.Fatalf("FoldSpace: %v", err)
			}

			// Assert
			got := slices.Clone(f.standDowns)
			slices.Sort(got)
			if !slices.Equal(got, tt.want) {
				t.Fatalf("stand-downs = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestCollapsingARepositoryLeavesItsClosedWorkspaces(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-1", true)

	// Act
	if err := foldRepository(context.Background(), f, "repo-1", true, testRequester); err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}

	// Assert
	if len(f.standDowns) != 0 {
		t.Fatalf("stand-downs = %v, want none for a closed workspace", f.standDowns)
	}
}

func TestExpandingARepositoryStandsNothingDown(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Folded: true})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-1", false)

	// Act
	if err := foldRepository(context.Background(), f, "repo-1", false, testRequester); err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}

	// Assert
	if len(f.standDowns) != 0 {
		t.Fatalf("stand-downs = %v, want none for an expand", f.standDowns)
	}
}

func TestCollapsingARepositoryWhoseWorkspacesCannotBeListedFailsLoudly(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.db.listWorkspacesErr = errors.New("disk I/O error")

	// Act
	err := foldRepository(context.Background(), f, "repo-1", true, testRequester)

	// Assert
	if err == nil {
		t.Fatal("a collapse whose workspaces could not be listed was answered as success")
	}
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError && r.Operation == opFoldRepository && strings.Contains(r.Message, "the collapse was not recorded") {
			found = true
		}
	}
	if !found {
		t.Fatal("the failed listing was not recorded at error")
	}
	if f.db.repositories[0].Folded || len(f.sidebar.registries) != 0 {
		t.Fatalf("folded = %v, republications = %d; want nothing recorded when the workspaces cannot be listed",
			f.db.repositories[0].Folded, len(f.sidebar.registries))
	}
}

// current marks a fixture workspace as the user's selection.
func current(f *fixture, ws ids.WorkspaceID) {
	record := f.db.workspaces[ws]
	record.Current = true
	f.db.workspaces[ws] = record
	f.db.current = &ws
}

func TestACollapseOverTheCurrentWorkspaceSelectsTheSpacesLeadAndFolds(t *testing.T) {
	tests := []struct {
		name   string
		lead   ids.WorkspaceID
		folded func(f *fixture) bool
		fold   func(f *fixture) error
	}{
		{
			name: "a repository", lead: "lead-repo-1",
			folded: func(f *fixture) bool { return f.db.repositories[0].Folded },
			fold:   func(f *fixture) error { return foldRepository(context.Background(), f, "repo-1", true, testRequester) },
		},
		{
			name: "a subsection", lead: "sub-1",
			folded: func(f *fixture) bool { return f.db.subsections[0].Folded },
			fold:   func(f *fixture) error { return foldSubsection(context.Background(), f, "sub-1", true, testRequester) },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			sub := ids.SubsectionID("sub-1")
			f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
			f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: sub, Repo: "repo-1", Name: "later", Place: 1})
			inside := f.workspace("inside", t.TempDir())
			inside.Repo, inside.Subsection = "repo-1", &sub
			f.db.with(inside)
			current(f, "inside")

			// Act
			err := tt.fold(f)

			// Assert
			if err != nil {
				t.Fatalf("FoldSpace: %v", err)
			}
			if f.db.current == nil || *f.db.current != tt.lead {
				t.Fatalf("current = %v, want the space's lead %s", f.db.current, tt.lead)
			}
			if !tt.folded(f) || !slices.Equal(f.standDowns, []ids.WorkspaceID{"inside"}) {
				t.Fatalf("folded = %v, stand-downs = %v; want the collapse recorded and the member stood down", tt.folded(f), f.standDowns)
			}
		})
	}
}

func TestACollapseNeverStandsDownItsOwnLead(t *testing.T) {
	// Arrange: the repository's lead is itself one of the repository's workspaces.
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-1", false)
	spaceLead(f, "lead-repo-1", "repo-1", wsm.SpaceRepository)

	// Act
	err := foldRepository(context.Background(), f, "repo-1", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !slices.Equal(f.standDowns, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("stand-downs = %v, want w1 alone, never the lead", f.standDowns)
	}
}

func TestFoldSpaceSurfacesAFailedReadOfItsLeadAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.workspaceErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.FoldSpace(context.Background(), "p1", true, testRequester)

	// Assert
	if err == nil {
		t.Fatal("a failed read of the lead was answered as success")
	}
	if _, refused := AsRefusal(err); refused {
		t.Fatalf("a failed read was answered as a refusal: %v", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opFoldChildren}); !ok {
		t.Fatal("the failed read was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none", len(f.sidebar.registries))
	}
}

func TestCollapsingARepositoryWhoseCurrentWorkspaceIsElsewhereSucceeds(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-1", false)
	f.workspace("w2", t.TempDir())
	inRepo(f, "w2", "repo-2", false)
	current(f, "w2")

	// Act
	err := foldRepository(context.Background(), f, "repo-1", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !f.db.repositories[0].Folded || !slices.Equal(f.standDowns, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("folded = %v, stand-downs = %v; want the collapse recorded and only w1 stood down", f.db.repositories[0].Folded, f.standDowns)
	}
}

func TestExpandingARepositoryHoldingTheCurrentWorkspaceSucceeds(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Folded: true})
	f.workspace("w1", t.TempDir())
	inRepo(f, "w1", "repo-1", false)
	current(f, "w1")

	// Act
	err := foldRepository(context.Background(), f, "repo-1", false, testRequester)

	// Assert
	if err != nil || f.db.repositories[0].Folded {
		t.Fatalf("FoldRepository = %v, folded = %v; want the expand recorded", err, f.db.repositories[0].Folded)
	}
}

func TestFoldTabs(t *testing.T) {
	errWrite := errors.New("disk I/O error")
	tests := []struct {
		name          string
		folded        bool
		writeErr      error
		wantArm       string
		wantErr       error
		wantRepublish int
		wantStandDown []ids.WorkspaceID
	}{
		{name: "a collapse stands down the open workspaces it holds", folded: true, wantRepublish: 1, wantStandDown: []ids.WorkspaceID{"held"}},
		{name: "an expand stands nothing down", folded: false, wantRepublish: 1},
		{name: "an unknown lead answers unknown_workspace", folded: true, writeErr: wsm.ErrNotFound, wantArm: ArmUnknownWorkspace},
		{name: "a failed write is surfaced", folded: true, writeErr: errWrite, wantErr: errWrite},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("held", t.TempDir())
			closed := f.workspace("closed-held", t.TempDir())
			closed.Finished = true
			f.db.with(closed)
			f.workspace("other", t.TempDir())
			log := f.log.logger

			// Act
			err := f.verbs.(*verbs).foldTabs(context.Background(), log, foldTabsSpec{
				op: "daemon.workspace.test", what: "thing", target: "t1", folded: tt.folded,
				write:   func() error { return tt.writeErr },
				members: func([]wsm.Workspace) wsm.FoldMembers { return func(ws wsm.Workspace) bool { return ws.ID != "other" } },
			})

			// Assert
			if tt.wantArm != "" {
				asRefusal(t, err, tt.wantArm)
			} else if !errors.Is(err, tt.wantErr) || (tt.wantErr == nil && err != nil) {
				t.Fatalf("foldTabs = %v, want %v", err, tt.wantErr)
			}
			if len(f.sidebar.registries) != tt.wantRepublish {
				t.Fatalf("roster republications = %d, want %d", len(f.sidebar.registries), tt.wantRepublish)
			}
			if !slices.Equal(f.standDowns, tt.wantStandDown) {
				t.Fatalf("stand-downs = %v, want %v", f.standDowns, tt.wantStandDown)
			}
			if failed := loggedAtError(f, "daemon.workspace.test"); failed != (tt.wantErr == errWrite) {
				t.Fatalf("recorded at ERROR = %v, want it only for the failed write", failed)
			}
		})
	}
}

func TestFoldSubsectionRecordsTheFoldAndStandsDownOnlyItsOwnWorkspaces(t *testing.T) {
	// Arrange
	f := newFixture(t)
	sub := ids.SubsectionID("sub-1")
	f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: sub, Repo: "repo-1", Name: "later", Place: 1})
	inside := f.workspace("inside", t.TempDir())
	inside.Subsection = &sub
	f.db.with(inside)
	f.workspace("outside", t.TempDir())

	// Act
	err := foldSubsection(context.Background(), f, sub, true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !f.db.subsections[0].Folded {
		t.Fatal("the subsection's fold was not recorded")
	}
	if !slices.Equal(f.standDowns, []ids.WorkspaceID{"inside"}) {
		t.Fatalf("stand-downs = %v, want only the subsection's workspace", f.standDowns)
	}
}

func TestACollapseIsWrittenUnderTheSelectionLock(t *testing.T) {
	tests := []struct {
		name       string
		folded     bool
		wantLocked bool
	}{
		{name: "a collapse holds the lock a select takes", folded: true, wantLocked: true},
		{name: "an expand does not", folded: false, wantLocked: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			v := f.verbs.(*verbs)
			locked := false

			// Act
			err := v.foldTabs(context.Background(), f.log.logger, foldTabsSpec{
				op: "daemon.workspace.test", what: "thing", target: "t1", folded: tt.folded,
				write: func() error {
					if v.selection.TryLock() {
						v.selection.Unlock()
					} else {
						locked = true
					}
					return nil
				},
				members: func(all []wsm.Workspace) wsm.FoldMembers {
					return wsm.RepositoryMembers(wsm.SectionRepos(all), "repo-1")
				},
			})

			// Assert
			if err != nil || locked != tt.wantLocked {
				t.Fatalf("foldTabs = %v, locked during the write = %v; want nil, %v", err, locked, tt.wantLocked)
			}
		})
	}
}

// testRequester is the requester every fold in these tests is asked by.
var testRequester = FoldRequester{RPC: "UpdateSidebarView", RequestID: "webhost-c1-7"}

func TestCollapsingARepositorySparesWhatTheRecordSpares(t *testing.T) {
	tests := []struct {
		name  string
		spare func(ws *wsm.Workspace)
	}{
		{"a one-shot", func(ws *wsm.Workspace) { ws.OneShot = true }},
		{"a merge pending", func(ws *wsm.Workspace) { ws.MergePending = true }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
			spared := f.workspace("spared", t.TempDir())
			spared.Repo = "repo-1"
			tt.spare(&spared)
			f.db.with(spared)
			f.workspace("idle", t.TempDir())
			inRepo(f, "idle", "repo-1", false)

			// Act
			if err := foldRepository(context.Background(), f, "repo-1", true, testRequester); err != nil {
				t.Fatalf("FoldSpace: %v", err)
			}

			// Assert
			if !slices.Equal(f.standDowns, []ids.WorkspaceID{"idle"}) {
				t.Fatalf("stand-downs = %v, want only the idle ordinary workspace", f.standDowns)
			}
		})
	}
}

func TestCollapsingARepositoryRecordsWhoAskedAndWhatItHid(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})
	oneShot := f.workspace("one-shot", t.TempDir())
	oneShot.Repo, oneShot.OneShot = "repo-1", true
	f.db.with(oneShot)
	queued := f.workspace("queued", t.TempDir())
	queued.Repo, queued.MergePending = "repo-1", true
	f.db.with(queued)
	f.workspace("idle", t.TempDir())
	inRepo(f, "idle", "repo-1", false)

	// Act
	if err := foldRepository(context.Background(), f, "repo-1", true, testRequester); err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}

	// Assert
	rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Operation: opFoldRepository,
		Message: "the collapsed repository's open workspaces are hidden; the spared keep running, the rest stand down once the fold's delay is over and they are free"})
	if !ok {
		t.Fatal("the collapse recorded nothing of what it hid")
	}
	if rec.Context["requested_by_rpc"] != testRequester.RPC || rec.Context["request_id"] != testRequester.RequestID {
		t.Fatalf("record names requester %v %v, want %+v", rec.Context["requested_by_rpc"], rec.Context["request_id"], testRequester)
	}
	hidden, _ := rec.Context["hidden"].([]string)
	slices.Sort(hidden)
	if !slices.Equal(hidden, []string{"idle", "one-shot", "queued"}) {
		t.Fatalf("hidden = %v, want every open workspace of the repository", rec.Context["hidden"])
	}
	spared, _ := rec.Context["spared"].(map[string]string)
	if spared["one-shot"] != string(wsm.FoldSpareOneShot) || spared["queued"] != string(wsm.FoldSpareMergePending) || len(spared) != 2 {
		t.Fatalf("spared = %v, want the one-shot and the queued workspace with their reasons", rec.Context["spared"])
	}
	if standing, _ := rec.Context["standing_down"].([]string); !slices.Equal(standing, []string{"idle"}) {
		t.Fatalf("standing_down = %v, want the idle workspace", rec.Context["standing_down"])
	}
}

// childFamily registers parent p1 with child c1 (whose own child is g1) and an
// unrelated workspace other.
func childFamily(t *testing.T, f *fixture) {
	f.workspace("p1", t.TempDir())
	f.workspace("c1", t.TempDir())
	f.workspace("g1", t.TempDir())
	f.workspace("other", t.TempDir())
	for child, parent := range map[ids.WorkspaceID]ids.WorkspaceID{"c1": "p1", "g1": "c1"} {
		record := f.db.workspaces[child]
		parentID := parent
		record.Parent = &parentID
		f.db.workspaces[child] = record
	}
}

func TestFoldChildrenCollapseRecordsTheFoldAndStandsDownOnlyTheDescendants(t *testing.T) {
	// Arrange
	f := newFixture(t)
	childFamily(t, f)

	// Act
	err := f.verbs.FoldSpace(context.Background(), "p1", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !f.db.workspaces["p1"].ChildrenFolded {
		t.Fatal("the children's fold was not recorded")
	}
	got := slices.Clone(f.standDowns)
	slices.Sort(got)
	if !slices.Equal(got, []ids.WorkspaceID{"c1", "g1"}) {
		t.Fatalf("stand-downs = %v, want the parent's descendants and neither the parent nor an unrelated workspace", got)
	}
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want 1", len(f.sidebar.registries))
	}
}

func TestFoldChildrenExpandRecordsTheFoldAndStandsNothingDown(t *testing.T) {
	// Arrange
	f := newFixture(t)
	childFamily(t, f)
	p := f.db.workspaces["p1"]
	p.ChildrenFolded = true
	f.db.workspaces["p1"] = p

	// Act
	err := f.verbs.FoldSpace(context.Background(), "p1", false, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if f.db.workspaces["p1"].ChildrenFolded || len(f.standDowns) != 0 {
		t.Fatalf("folded = %v, stand-downs = %v; want the expand recorded and nothing stood down", f.db.workspaces["p1"].ChildrenFolded, f.standDowns)
	}
}

func TestFoldChildrenCollapseOverTheCurrentDescendantSelectsTheParentAndFolds(t *testing.T) {
	// Arrange
	f := newFixture(t)
	childFamily(t, f)
	current(f, "g1")

	// Act
	err := f.verbs.FoldSpace(context.Background(), "p1", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !f.db.workspaces["p1"].Current || f.db.workspaces["g1"].Current {
		t.Fatalf("p1 current = %v, g1 current = %v; want the parent selected", f.db.workspaces["p1"].Current, f.db.workspaces["g1"].Current)
	}
	if !f.db.workspaces["p1"].ChildrenFolded {
		t.Fatal("the children's fold was not recorded")
	}
}

func TestFoldChildrenCollapseOverAnUnrelatedCurrentWorkspaceSelectsNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	childFamily(t, f)
	current(f, "other")

	// Act
	err := f.verbs.FoldSpace(context.Background(), "p1", true, testRequester)

	// Assert
	if err != nil || !f.db.workspaces["other"].Current || f.db.workspaces["p1"].Current {
		t.Fatalf("err = %v, other current = %v, p1 current = %v; want the selection untouched", err, f.db.workspaces["other"].Current, f.db.workspaces["p1"].Current)
	}
}

func TestFoldChildrenCollapseOfTheCurrentWorkspacesOwnChildrenSucceeds(t *testing.T) {
	// Arrange
	f := newFixture(t)
	childFamily(t, f)
	current(f, "p1")

	// Act
	err := f.verbs.FoldSpace(context.Background(), "p1", true, testRequester)

	// Assert
	if err != nil || !f.db.workspaces["p1"].ChildrenFolded {
		t.Fatalf("FoldChildren = %v, folded = %v; want the current workspace's own children folded", err, f.db.workspaces["p1"].ChildrenFolded)
	}
}

func TestFoldChildrenRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	f := newFixture(t)

	// Act
	err := f.verbs.FoldSpace(context.Background(), "absent", true, testRequester)

	// Assert
	asRefusal(t, err, ArmUnknownWorkspace)
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a refused fold", len(f.sidebar.registries))
	}
}

// landingFixture is a fixture whose current workspace "inside" sits in the
// subsection "sub-1", beside "before" (selected at 10:00) and "never"
// outside it, in registry order before, inside, never.
func landingFixture(t *testing.T) (*fixture, ids.SubsectionID) {
	t.Helper()
	f := newFixture(t)
	sub := ids.SubsectionID("sub-1")
	for i, id := range []ids.WorkspaceID{"before", "inside", "never"} {
		ws := f.workspace(id, filepath.Join(t.TempDir(), string(id)))
		ws.Place = int64(i + 1)
		if id == "inside" {
			ws.Subsection = &sub
			f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: sub, Repo: ws.Repo, Name: "later", Place: 1})
		}
		f.db.with(ws)
	}
	selected := time.Date(2026, 11, 9, 10, 0, 0, 0, time.UTC)
	before := f.db.workspaces["before"]
	before.LastSelectedAt = &selected
	f.db.workspaces["before"] = before
	current(f, "inside")
	return f, sub
}

func TestACollapseWhoseSelectionMovedUnderTheLockFailsAndWritesNothing(t *testing.T) {
	// Arrange
	f, sub := landingFixture(t)
	f.db.current = nil
	current(f, "inside")
	f.db.current = nil

	// Act
	err := foldSubsection(context.Background(), f, sub, true, testRequester)

	// Assert
	if err == nil {
		t.Fatal("a collapse whose selection moved under the lock was answered as success")
	}
	if f.db.subsections[0].Folded {
		t.Fatal("the collapse was recorded over a selection it could not move")
	}
}

func TestSelectingIntoAFoldLeavesItCollapsedAndStandsNothingDown(t *testing.T) {
	tests := []struct {
		name  string
		build func(*fixture)
		folds func(*fixture) bool
	}{
		{
			name: "a subsection",
			build: func(f *fixture) {
				sub := ids.SubsectionID("sub-1")
				f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: sub, Name: "later", Place: 1, Folded: true})
				ws := f.db.workspaces["target"]
				ws.Subsection = &sub
				f.db.with(ws)
			},
			folds: func(f *fixture) bool { return f.db.subsections[0].Folded },
		},
		{
			name: "a repository",
			build: func(f *fixture) {
				inRepo(f, "target", "repo-1", false)
				for i := range f.db.repositories {
					if f.db.repositories[i].ID == "repo-1" {
						f.db.repositories[i].Folded = true
					}
				}
			},
			folds: func(f *fixture) bool {
				for _, repo := range f.db.repositories {
					if repo.ID == "repo-1" {
						return repo.Folded
					}
				}
				return false
			},
		},
		{
			name: "a parent's children",
			build: func(f *fixture) {
				parent := f.workspace("parent", t.TempDir())
				parent.ChildrenFolded = true
				f.db.with(parent)
				ws := f.db.workspaces["target"]
				ws.Parent = &parent.ID
				f.db.with(ws)
			},
			folds: func(f *fixture) bool { return f.db.workspaces["parent"].ChildrenFolded },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("outside", t.TempDir())
			f.workspace("target", t.TempDir())
			tt.build(f)
			current(f, "outside")

			// Act
			err := f.verbs.Select(context.Background(), "target", Switch{History: RecordSelection})

			// Assert
			if err != nil {
				t.Fatalf("Select: %v", err)
			}
			if !tt.folds(f) {
				t.Error("the selection opened the fold")
			}
			if len(f.standDowns) != 0 {
				t.Errorf("stand-downs = %v, want none", f.standDowns)
			}
			if f.db.current == nil || *f.db.current != "target" {
				t.Errorf("current = %v, want target", f.db.current)
			}
		})
	}
}

// expandCase is one fold an expand of which the user made.
type expandCase struct {
	name   string
	kind   wsm.AttentionKind
	target string
	expand func(t *testing.T, f *fixture) error
}

func expandCases() []expandCase {
	ctx := context.Background()
	return []expandCase{
		{
			name: "a repository's section", kind: wsm.AttentionOpenedRepository, target: "repo-1",
			expand: func(t *testing.T, f *fixture) error {
				f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Folded: true})
				return foldRepository(ctx, f, "repo-1", false, testRequester)
			},
		},
		{
			name: "a subsection", kind: wsm.AttentionOpenedSubsection, target: "sub-1",
			expand: func(t *testing.T, f *fixture) error {
				f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: "sub-1", Repo: "repo-1", Name: "later", Place: 1, Folded: true})
				return foldSubsection(ctx, f, "sub-1", false, testRequester)
			},
		},
		{
			name: "a workspace's children", kind: wsm.AttentionOpenedChildren, target: "p1",
			expand: func(t *testing.T, f *fixture) error {
				childFamily(t, f)
				return f.verbs.FoldSpace(ctx, "p1", false, testRequester)
			},
		},
	}
}

func TestAnExpandStampsTheUsersOpenOfThatFold(t *testing.T) {
	for _, tt := range expandCases() {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)

			// Act
			err := tt.expand(t, f)

			// Assert
			if err != nil {
				t.Fatalf("expand: %v", err)
			}
			if len(f.db.userStamps) != 1 || f.db.userStamps[0].Kind != tt.kind || f.db.userStamps[0].Target != tt.target {
				t.Fatalf("stamps = %v, want one %s stamp on %s", f.db.userStamps, tt.kind, tt.target)
			}
		})
	}
}

func TestACollapseStampsNoOpen(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})

	// Act
	err := foldRepository(context.Background(), f, "repo-1", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if len(f.db.userStamps) != 0 {
		t.Fatalf("stamps = %v, want none for a collapse", f.db.userStamps)
	}
}

func TestAnExpandSurfacesAFailedOpenStamp(t *testing.T) {
	for _, tt := range expandCases() {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.stampErr = errors.New("disk I/O error")

			// Act
			err := tt.expand(t, f)

			// Assert
			if !errors.Is(err, f.db.stampErr) {
				t.Fatalf("err = %v, want the failed stamp surfaced", err)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError}); !ok {
				t.Fatal("the failed stamp was not recorded at error")
			}
		})
	}
}

// foldedAbove folds everything above g1 in childFamily's chain (g1 under c1
// under p1): both ancestors' children, the subsection sub-1 that p1's family
// sits in, and repository repo-1's section.
func foldedAbove(t *testing.T, f *fixture) {
	t.Helper()
	childFamily(t, f)
	for _, id := range []ids.WorkspaceID{"p1", "c1", "g1"} {
		record := f.db.workspaces[id]
		record.ChildrenFolded = id != "g1"
		if id == "p1" {
			sub := ids.SubsectionID("sub-1")
			record.Subsection = &sub
		}
		f.db.workspaces[id] = record
	}
	f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: "sub-1", Repo: "repo-1", Name: "later", Place: 1, Folded: true})
	for i := range f.db.repositories {
		f.db.repositories[i].Folded = true
	}
}

func TestFoldChildrenExpandAlsoExpandsEveryFoldAboveInOneRepublish(t *testing.T) {
	// Arrange
	f := newFixture(t)
	foldedAbove(t, f)
	f.db.workspaces["g1"] = func() wsm.Workspace { g := f.db.workspaces["g1"]; g.ChildrenFolded = true; return g }()

	// Act
	err := f.verbs.FoldSpace(context.Background(), "g1", false, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	open := []bool{
		!f.db.workspaces["g1"].ChildrenFolded, !f.db.workspaces["c1"].ChildrenFolded, !f.db.workspaces["p1"].ChildrenFolded,
		!f.db.subsections[0].Folded, !f.db.repositories[0].Folded,
	}
	if !slices.Equal(open, []bool{true, true, true, true, true}) {
		t.Fatalf("expanded (g1, c1, p1, sub-1, repo-1) = %v, want all", open)
	}
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want one", len(f.sidebar.registries))
	}
}

func TestFoldChildrenExpandStampsTheUsersOpenOfEveryFoldItOpens(t *testing.T) {
	// Arrange
	f := newFixture(t)
	foldedAbove(t, f)

	// Act
	err := f.verbs.FoldSpace(context.Background(), "g1", false, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	var got []string
	for _, stamp := range f.db.userStamps {
		got = append(got, string(stamp.Kind)+":"+stamp.Target)
	}
	want := []string{"opened_children:g1", "opened_children:c1", "opened_children:p1", "opened_subsection:sub-1", "opened_repository:repo-1"}
	if !slices.Equal(got, want) {
		t.Fatalf("stamps = %v, want %v", got, want)
	}
}

func TestFoldChildrenExpandStampsNothingForAFoldAboveItThatWasOpen(t *testing.T) {
	// Arrange
	f := newFixture(t)
	childFamily(t, f)

	// Act
	err := f.verbs.FoldSpace(context.Background(), "g1", false, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if len(f.db.userStamps) != 1 || f.db.userStamps[0].Target != "g1" {
		t.Fatalf("stamps = %v, want only g1's own", f.db.userStamps)
	}
}

func TestFoldChildrenCollapseLeavesEveryFoldAboveAsItWas(t *testing.T) {
	// Arrange
	f := newFixture(t)
	foldedAbove(t, f)
	for _, id := range []ids.WorkspaceID{"p1", "c1"} {
		record := f.db.workspaces[id]
		record.ChildrenFolded = false
		f.db.workspaces[id] = record
	}

	// Act
	err := f.verbs.FoldSpace(context.Background(), "c1", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !f.db.workspaces["c1"].ChildrenFolded || f.db.workspaces["p1"].ChildrenFolded || !f.db.subsections[0].Folded || !f.db.repositories[0].Folded {
		t.Fatalf("c1 folded = %v, p1 folded = %v, sub-1 folded = %v, repo-1 folded = %v; want only c1 collapsed",
			f.db.workspaces["c1"].ChildrenFolded, f.db.workspaces["p1"].ChildrenFolded, f.db.subsections[0].Folded, f.db.repositories[0].Folded)
	}
}

func TestFoldChildrenExpandRefusesAnUnknownWorkspaceAndWritesNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	foldedAbove(t, f)

	// Act
	err := f.verbs.FoldSpace(context.Background(), "absent", false, testRequester)

	// Assert
	asRefusal(t, err, ArmUnknownWorkspace)
	if !f.db.workspaces["c1"].ChildrenFolded || !f.db.subsections[0].Folded || len(f.db.userStamps) != 0 || len(f.sidebar.registries) != 0 {
		t.Fatalf("an unknown workspace's expand changed state: stamps = %v, republications = %d", f.db.userStamps, len(f.sidebar.registries))
	}
}

func TestACollapseNeitherHidesNorStandsDownAWorkspaceOfTopPriority(t *testing.T) {
	tests := []struct {
		name     string
		priority *wsm.Priority
		standing bool
	}{
		{name: "P0.5", priority: &[]wsm.Priority{wsm.PriorityP05}[0]},
		{name: "P1", priority: &[]wsm.Priority{wsm.PriorityP1}[0]},
		{name: "P2", priority: &[]wsm.Priority{wsm.PriorityP2}[0], standing: true},
		{name: "no priority", standing: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			childFamily(t, f)
			child := f.db.workspaces["c1"]
			child.Priority = tt.priority
			f.db.workspaces["c1"] = child

			// Act
			err := f.verbs.FoldSpace(context.Background(), "p1", true, testRequester)

			// Assert
			if err != nil {
				t.Fatalf("FoldSpace: %v", err)
			}
			if got := slices.Contains(f.standDowns, ids.WorkspaceID("c1")); got != tt.standing {
				t.Fatalf("stand-downs = %v, want c1 standing down = %v", f.standDowns, tt.standing)
			}
			if !slices.Contains(f.standDowns, ids.WorkspaceID("g1")) {
				t.Fatalf("stand-downs = %v, want the grandchild of no priority stood down", f.standDowns)
			}
		})
	}
}

// parentOf files child under parent in the fixture's store, drawn open.
func parentOf(f *fixture, parent, child ids.WorkspaceID) {
	record := f.db.workspaces[child]
	record.Parent = &parent
	f.db.workspaces[child] = record
}

// expandedParent registers ID as a parent workspace with one child, its
// children fold open unless folded.
func expandedParent(t *testing.T, f *fixture, id ids.WorkspaceID, folded bool) {
	f.workspace(id, t.TempDir())
	child := id + "-kid"
	f.workspace(child, t.TempDir())
	parentOf(f, id, child)
	record := f.db.workspaces[id]
	record.ChildrenFolded = folded
	f.db.workspaces[id] = record
}

func TestExpandingASpaceLeavesEveryOtherFoldUntouched(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		expand  ids.WorkspaceID
		// open reads whether the fold under test is open after the expand.
		open func(f *fixture) bool
	}{
		{
			name: "an expanded sibling parent workspace stays expanded",
			arrange: func(f *fixture) {
				expandedParent(t, f, "a", false)
				expandedParent(t, f, "b", true)
			},
			expand: "b",
			open:   func(f *fixture) bool { return !f.db.workspaces["a"].ChildrenFolded },
		},
		{
			name: "an expanded space below the expanded one stays expanded",
			arrange: func(f *fixture) {
				expandedParent(t, f, "a", false)
				expandedParent(t, f, "top", true)
				parentOf(f, "top", "a")
			},
			expand: "top",
			open:   func(f *fixture) bool { return !f.db.workspaces["a"].ChildrenFolded },
		},
		{
			name: "an expanded sibling repository stays expanded",
			arrange: func(f *fixture) {
				f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-a"}, wsm.Repository{ID: "repo-b", Folded: true})
				spaceLead(f, "lead-repo-a", "repo-a", wsm.SpaceRepository)
				spaceLead(f, "lead-repo-b", "repo-b", wsm.SpaceRepository)
			},
			expand: "lead-repo-b",
			open: func(f *fixture) bool {
				for _, r := range f.db.repositories {
					if r.ID == "repo-a" {
						return !r.Folded
					}
				}
				return false
			},
		},
		{
			name: "an expanded subsection stays expanded",
			arrange: func(f *fixture) {
				expandedParent(t, f, "b", true)
				f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: "sub-open", Repo: "repo-1", Name: "open", Place: 0})
			},
			expand: "b",
			open:   func(f *fixture) bool { return !f.db.subsections[0].Folded },
		},
		{
			name: "the expanded space's ancestor stays expanded while an unrelated one does too",
			arrange: func(f *fixture) {
				expandedParent(t, f, "top", false)
				expandedParent(t, f, "mid", true)
				parentOf(f, "top", "mid")
				expandedParent(t, f, "other", false)
			},
			expand: "mid",
			open:   func(f *fixture) bool { return !f.db.workspaces["other"].ChildrenFolded },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			tt.arrange(f)

			// Act
			err := f.verbs.FoldSpace(context.Background(), tt.expand, false, testRequester)

			// Assert
			if err != nil {
				t.Fatalf("FoldSpace: %v", err)
			}
			if !tt.open(f) {
				t.Fatal("an expand collapsed another fold")
			}
		})
	}
}

func TestExpandingASpaceNeverSelectsOrStandsDownAnyWorkspace(t *testing.T) {
	// Arrange
	f := newFixture(t)
	expandedParent(t, f, "a", false)
	expandedParent(t, f, "b", true)
	current := f.db.workspaces["a-kid"]
	current.Current = true
	f.db.workspaces["a-kid"] = current

	// Act
	err := f.verbs.FoldSpace(context.Background(), "b", false, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if !f.db.workspaces["a-kid"].Current {
		t.Fatal("the expand moved the selection off the current workspace")
	}
	if len(f.standDowns) != 0 {
		t.Fatalf("stand-downs = %v, want none", f.standDowns)
	}
}

func TestCollapsingASpaceTouchesNoOtherSpace(t *testing.T) {
	// Arrange
	f := newFixture(t)
	expandedParent(t, f, "a", false)
	expandedParent(t, f, "b", false)

	// Act
	err := f.verbs.FoldSpace(context.Background(), "b", true, testRequester)

	// Assert
	if err != nil {
		t.Fatalf("FoldSpace: %v", err)
	}
	if f.db.workspaces["a"].ChildrenFolded {
		t.Fatal("a collapse collapsed another space")
	}
}

func TestEveryFoldRecordCarriesTheFoldAskedAsItsFlag(t *testing.T) {
	tests := []struct {
		name string
		fold func(f *fixture, folded bool) error
		op   string
	}{
		{"a repository", func(f *fixture, folded bool) error {
			f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Folded: !folded})
			return foldRepository(context.Background(), f, "repo-1", folded, testRequester)
		}, opFoldRepository},
		{"a subsection", func(f *fixture, folded bool) error {
			f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: "sub-1", Repo: "repo-1", Name: "s", Place: 0})
			return foldSubsection(context.Background(), f, "sub-1", folded, testRequester)
		}, opFoldSubsection},
		{"a parent workspace's children", func(f *fixture, folded bool) error {
			expandedParent(t, f, "p", !folded)
			return f.verbs.FoldSpace(context.Background(), "p", folded, testRequester)
		}, opFoldChildren},
	}
	for _, tt := range tests {
		for _, folded := range []bool{true, false} {
			t.Run(fmt.Sprintf("%s folded=%v", tt.name, folded), func(t *testing.T) {
				// Arrange
				f := newFixture(t)

				// Act
				err := tt.fold(f, folded)

				// Assert
				if err != nil {
					t.Fatalf("fold: %v", err)
				}
				seen := 0
				for _, r := range f.log.logger.Records() {
					if r.Operation != tt.op {
						continue
					}
					seen++
					if got := r.Context["folded"]; got != folded {
						t.Errorf("record %q carries folded = %v, want %v", r.Message, got, folded)
					}
				}
				if seen == 0 {
					t.Fatalf("no %s record was written", tt.op)
				}
			})
		}
	}
}

func TestAFoldRecordsFlagIsNotShadowedByAnOuterContext(t *testing.T) {
	// Arrange
	f := newFixture(t)
	expandedParent(t, f, "p", false)
	outer := f.log.logger.With(dlog.Context{"folded": false})

	// Act
	err := f.verbs.(*verbs).foldTabs(context.Background(), outer, f.verbs.(*verbs).spaceFold(context.Background(), f.db.workspaces["p"], true))

	// Assert
	if err != nil {
		t.Fatalf("foldTabs: %v", err)
	}
	for _, r := range f.log.logger.Records() {
		if r.Operation == opFoldChildren && r.Context["folded"] != true {
			t.Errorf("record %q carries folded = %v, want true", r.Message, r.Context["folded"])
		}
	}
}
