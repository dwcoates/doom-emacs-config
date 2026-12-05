package wsm

import (
	"context"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
)

// leadsFixture is a store holding a repository's lead (its main workspace)
// and two linked workspaces of it, the repository's id, and a queue key of
// it: a git common directory, which the store never maps to the repository.
type leadsFixture struct {
	s                   *store
	logs                *dlog.TestLogger
	main, linked, other Workspace
	repo                RepoID
	key                 RepoKey
}

// leadsRepo builds a leadsFixture.
func leadsRepo(t *testing.T) leadsFixture {
	t.Helper()
	s, logs := testStore(t)
	linked := testLinkedWorkspace(t, s)
	repoDir := repoDirOf(t, s, linked)
	other, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{
		Name: "other", Branch: "other", ParentBranch: "master", RepoDir: repoDir,
	})
	if err != nil {
		t.Fatal(err)
	}
	main, err := s.WorkspaceByDir(context.Background(), repoDir)
	if err != nil {
		t.Fatal(err)
	}
	return leadsFixture{s: s, logs: logs, main: main, linked: linked, other: other, repo: main.Repo, key: RepoKey(t.TempDir())}
}

// testChildOf registers a workspace of PARENT's repository as PARENT's child,
// its parent following it when FOLLOWS (an agent's create under itself).
func testChildOf(t *testing.T, s *store, parent Workspace, name string, follows bool) Workspace {
	t.Helper()
	facts := RegisterFacts{Name: name, Branch: name, ParentBranch: "master", RepoDir: repoDirOf(t, s, parent), Parent: &parent.ID}
	if follows {
		facts.RequestedBy = &parent.ID
	}
	ws, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), facts)
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	return ws
}

// repoDirOf reads the main checkout directory of WS's repository.
func repoDirOf(t *testing.T, s *store, ws Workspace) string {
	t.Helper()
	var dir string
	if err := s.db().QueryRowContext(context.Background(), `SELECT dir FROM repositories WHERE id = ?`, ws.Repo).Scan(&dir); err != nil {
		t.Fatal(err)
	}
	return dir
}

func TestRecordMergeQueueLeadStoresTheKindUnbriefedInBothShapes(t *testing.T) {
	// Arrange
	f := leadsRepo(t)
	ctx := context.Background()

	// Act
	err := f.s.RecordMergeQueueLead(ctx, f.key, f.linked.ID)

	// Assert
	got, found, readErr := f.s.LeadOf(ctx, SpaceMergeQueue, f.repo)
	read, wsErr := f.s.Workspace(ctx, f.linked.ID)
	if err != nil || readErr != nil || wsErr != nil || !found || got != (Lead{Workspace: f.linked.ID}) || read.Leads != SpaceMergeQueue {
		t.Fatalf("RecordMergeQueueLead = %v, then (%+v, %v, %v), leads %q (%v); want the linked workspace unbriefed", err, got, found, readErr, read.Leads, wsErr)
	}
	if n := scalar[int64](t, f.s, `SELECT COUNT(*) FROM deploy_mediators WHERE workspace_id = ? AND briefed = 0`, f.linked.ID); n != 1 {
		t.Fatalf("deploy_mediators holds %d rows naming the lead unbriefed, want 1 for the previous build", n)
	}
}

func TestLeadOf(t *testing.T) {
	// The repository's lead is registered with it; the merge queue's exists
	// only once recorded.
	tests := []struct {
		name   string
		kind   SpaceKind
		record bool
		want   func(f leadsFixture) (WorkspaceID, bool)
	}{
		{name: "the repository's lead is its main workspace", kind: SpaceRepository,
			want: func(f leadsFixture) (WorkspaceID, bool) { return f.main.ID, true }},
		{name: "a repository with no merge queue lead answers none", kind: SpaceMergeQueue,
			want: func(leadsFixture) (WorkspaceID, bool) { return "", false }},
		{name: "the recorded merge queue lead is found", kind: SpaceMergeQueue, record: true,
			want: func(f leadsFixture) (WorkspaceID, bool) { return f.linked.ID, true }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)
			ctx := context.Background()
			if tt.record {
				if err := f.s.RecordMergeQueueLead(ctx, f.key, f.linked.ID); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			got, found, err := f.s.LeadOf(ctx, tt.kind, f.repo)

			// Assert
			wantWS, wantFound := tt.want(f)
			if err != nil || found != wantFound || got != (Lead{Workspace: wantWS}) {
				t.Fatalf("LeadOf = (%+v, %v, %v), want (%q, %v)", got, found, err, wantWS, wantFound)
			}
		})
	}
}

func TestLeadOfRefusesAKindThatRunsNoChecks(t *testing.T) {
	// Arrange
	f := leadsRepo(t)

	// Act
	_, _, err := f.s.LeadOf(context.Background(), SpaceSubsection, f.repo)

	// Assert
	if !errors.Is(err, ErrNoCheckingLead) {
		t.Fatalf("LeadOf = %v, want ErrNoCheckingLead", err)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.wsm.lead_of"}); !ok {
		t.Fatalf("no ERROR record of the refusal: %+v", f.logs.Records())
	}
}

func TestLeadRepoOf(t *testing.T) {
	tests := []struct {
		name      string
		kind      SpaceKind
		lead      func(f leadsFixture) WorkspaceID
		wantFound bool
	}{
		{name: "the merge queue lead answers its repository", kind: SpaceMergeQueue, lead: func(f leadsFixture) WorkspaceID { return f.linked.ID }, wantFound: true},
		{name: "the repository's lead answers its repository", kind: SpaceRepository, lead: func(f leadsFixture) WorkspaceID { return f.main.ID }, wantFound: true},
		{name: "a workspace leading no such space answers none", kind: SpaceMergeQueue, lead: func(f leadsFixture) WorkspaceID { return f.other.ID }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)
			ctx := context.Background()
			if err := f.s.RecordMergeQueueLead(ctx, f.key, f.linked.ID); err != nil {
				t.Fatal(err)
			}

			// Act
			got, found, err := f.s.LeadRepoOf(ctx, tt.kind, tt.lead(f))

			// Assert
			want := RepoID("")
			if tt.wantFound {
				want = f.repo
			}
			if err != nil || found != tt.wantFound || got != want {
				t.Fatalf("LeadRepoOf = (%q, %v, %v), want (%q, %v)", got, found, err, want, tt.wantFound)
			}
		})
	}
}

func TestReplacingTheMergeQueueLeadLeavesTheOldOneLeadingNothing(t *testing.T) {
	// Arrange
	f := leadsRepo(t)
	ctx := context.Background()
	if err := f.s.RecordMergeQueueLead(ctx, f.key, f.linked.ID); err != nil {
		t.Fatal(err)
	}
	if err := f.s.MarkLeadBriefed(ctx, SpaceMergeQueue, f.repo); err != nil {
		t.Fatal(err)
	}

	// Act
	err := f.s.RecordMergeQueueLead(ctx, f.key, f.other.ID)

	// Assert
	got, _, readErr := f.s.LeadOf(ctx, SpaceMergeQueue, f.repo)
	old, oldErr := f.s.Workspace(ctx, f.linked.ID)
	if err != nil || readErr != nil || oldErr != nil || got != (Lead{Workspace: f.other.ID}) || old.Leads != LeadsNothing {
		t.Fatalf("after the replace %+v (%v, %v), old leads %q (%v); want the new one unbriefed and the old leading nothing", got, err, readErr, old.Leads, oldErr)
	}
	if n := scalar[int64](t, f.s, `SELECT lead_briefed FROM workspaces WHERE id = ?`, f.linked.ID); n != 0 {
		t.Fatalf("the replaced lead keeps lead_briefed = %d, want 0", n)
	}
}

func TestRecordMergeQueueLeadRefusals(t *testing.T) {
	tests := []struct {
		name    string
		ws      func(f leadsFixture) WorkspaceID
		wantErr error
	}{
		{name: "the repository's own lead leads its space already", ws: func(f leadsFixture) WorkspaceID { return f.main.ID }, wantErr: ErrLeadsAnotherSpace},
		{name: "a workspace the registry does not hold", ws: func(leadsFixture) WorkspaceID { return "ws-elsewhere" }, wantErr: ErrNotFound},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)
			ctx := context.Background()

			// Act
			err := f.s.RecordMergeQueueLead(ctx, f.key, tt.ws(f))

			// Assert
			_, found, _ := f.s.LeadOf(ctx, SpaceMergeQueue, f.repo)
			if !errors.Is(err, tt.wantErr) || found {
				t.Fatalf("RecordMergeQueueLead = %v, recorded %v; want %v and nothing written", err, found, tt.wantErr)
			}
		})
	}
}

func TestRecordMergeQueueLeadWithNoWorkspaceIsRefused(t *testing.T) {
	// Arrange
	f := leadsRepo(t)

	// Act
	err := f.s.RecordMergeQueueLead(context.Background(), f.key, "")

	// Assert
	if err == nil {
		t.Fatal("RecordMergeQueueLead = nil, want an empty workspace refused")
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.wsm.record_merge_queue_lead"}); !ok {
		t.Fatalf("no ERROR record of the refusal: %+v", f.logs.Records())
	}
}

func TestMarkLeadBriefed(t *testing.T) {
	tests := []struct {
		name string
		kind SpaceKind
		// wantMediatorRow is whether deploy_mediators is marked too, for the
		// previous build.
		wantMediatorRow bool
	}{
		{name: "the merge queue lead", kind: SpaceMergeQueue, wantMediatorRow: true},
		{name: "the repository's lead", kind: SpaceRepository},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)
			ctx := context.Background()
			if err := f.s.RecordMergeQueueLead(ctx, f.key, f.linked.ID); err != nil {
				t.Fatal(err)
			}

			// Act
			err := f.s.MarkLeadBriefed(ctx, tt.kind, f.repo)

			// Assert
			got, _, readErr := f.s.LeadOf(ctx, tt.kind, f.repo)
			if err != nil || readErr != nil || !got.Briefed {
				t.Fatalf("MarkLeadBriefed = %v, then %+v (%v), want it briefed", err, got, readErr)
			}
			if n := scalar[int64](t, f.s, `SELECT COUNT(*) FROM deploy_mediators WHERE briefed = 1`); (n == 1) != tt.wantMediatorRow {
				t.Fatalf("deploy_mediators holds %d briefed rows, want the previous build's row marked = %v", n, tt.wantMediatorRow)
			}
		})
	}
}

func TestMarkLeadBriefedRefusesARepositoryWithNoSuchLead(t *testing.T) {
	// Arrange
	f := leadsRepo(t)

	// Act
	err := f.s.MarkLeadBriefed(context.Background(), SpaceMergeQueue, f.repo)

	// Assert
	if err == nil {
		t.Fatal("MarkLeadBriefed = nil, want the missing lead refused")
	}
}

func TestRetireProductionMediator(t *testing.T) {
	// Arrange: a production mediator an earlier build recorded, with two
	// children, one told of it and one quiet.
	f := leadsRepo(t)
	ctx := context.Background()
	corrupt(t, f.s, `INSERT INTO production_mediators (repo_key, workspace_id, briefed) VALUES (?, ?, 1)`, string(f.key), f.linked.ID)
	told := testChildOf(t, f.s, f.linked, "told", true)
	quiet := testChildOf(t, f.s, f.linked, "quiet", false)

	// Act
	lead, err := f.s.RetireProductionMediator(ctx, f.linked.ID)

	// Assert
	if err != nil || lead != f.main.ID {
		t.Fatalf("RetireProductionMediator = (%q, %v), want the repository's lead %q", lead, err, f.main.ID)
	}
	for _, child := range []struct {
		ws      Workspace
		follows bool
	}{{told, true}, {quiet, false}} {
		// THE STORED EDGE IS READ: a quiet child of a lead reads as a member
		// of its space, with no parent (readParentColumn).
		parent := scalar[string](t, f.s, `SELECT parent_id FROM workspaces WHERE id = ?`, child.ws.ID)
		follows := scalar[bool](t, f.s, `SELECT parent_follows FROM workspaces WHERE id = ?`, child.ws.ID)
		if parent != string(f.main.ID) || follows != child.follows {
			t.Fatalf("child %s: parent %q follows %v, want the lead %q, follows %v", child.ws.Name, parent, follows, f.main.ID, child.follows)
		}
	}
	if recorded, err := f.s.RecordedProductionMediators(ctx); err != nil || len(recorded) != 0 {
		t.Fatalf("RecordedProductionMediators = (%+v, %v), want none left", recorded, err)
	}
}

func TestRetireProductionMediatorNoLongerRecordedWritesNothing(t *testing.T) {
	// Arrange: a retirement already carried out; a child filed under the
	// workspace since must stay where it is.
	f := leadsRepo(t)
	child := testChildOf(t, f.s, f.linked, "later", true)

	// Act
	lead, err := f.s.RetireProductionMediator(context.Background(), f.linked.ID)

	// Assert
	got, readErr := f.s.Workspace(context.Background(), child.ID)
	if err != nil || readErr != nil || lead != f.main.ID || got.Parent == nil || *got.Parent != f.linked.ID {
		t.Fatalf("RetireProductionMediator = (%q, %v), child's parent %v (%v); want nothing moved", lead, err, got.Parent, readErr)
	}
}

func TestRetireProductionMediatorGoneFromTheRegistryIsNotFound(t *testing.T) {
	// Arrange
	f := leadsRepo(t)

	// Act
	_, err := f.s.RetireProductionMediator(context.Background(), "ws-gone")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("RetireProductionMediator = %v, want ErrNotFound", err)
	}
}

func TestRecordedProductionMediators(t *testing.T) {
	// Arrange
	f := leadsRepo(t)
	corrupt(t, f.s, `INSERT INTO production_mediators (repo_key, workspace_id, briefed) VALUES (?, ?, 0)`, string(f.key), f.linked.ID)

	// Act
	got, err := f.s.RecordedProductionMediators(context.Background())

	// Assert
	if err != nil || len(got) != 1 || got[0] != (RecordedProductionMediator{Repo: f.key, Workspace: f.linked.ID}) {
		t.Fatalf("RecordedProductionMediators = (%+v, %v), want the one recorded", got, err)
	}
}

func TestTheLeadsLayoutStoresEachDeployMediatorAsItsMergeQueueLead(t *testing.T) {
	// Arrange: a deploy mediator an earlier build recorded briefed under a
	// git common directory, whose workspace stores no kind yet.
	f := leadsRepo(t)
	corrupt(t, f.s, `INSERT INTO deploy_mediators (repo_key, workspace_id, briefed) VALUES (?, ?, 1)`, string(f.key)+"/.git", f.linked.ID)

	// Act
	if _, err := f.s.db().ExecContext(context.Background(), mergeQueueLeadsFromMediatorsDDL); err != nil {
		t.Fatalf("the layout's rewrite: %v", err)
	}

	// Assert
	got, found, err := f.s.LeadOf(context.Background(), SpaceMergeQueue, f.repo)
	if err != nil || !found || got != (Lead{Workspace: f.linked.ID, Briefed: true}) {
		t.Fatalf("LeadOf = (%+v, %v, %v), want the recorded mediator, briefed", got, found, err)
	}
	if read, err := f.s.Workspace(context.Background(), f.main.ID); err != nil || read.Leads != SpaceRepository {
		t.Fatalf("the repository's lead leads %q (%v), want its own space kept", read.Leads, err)
	}
}
