package wsm

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
)

// leadsFixture is a store holding a repository's lead (its main workspace)
// and two linked workspaces of it, the repository's id, and a queue key of
// it: a git common directory, which the store never maps to the repository.
type leadsFixture struct {
	s                   *store
	logs                *dlog.TestLogger
	main, linked, other Workspace
	// queueLead is the merge queue lead registering the repository filed.
	queueLead WorkspaceID
	repo      RepoID
	key       RepoKey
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
	queueLead := WorkspaceID(scalar[string](t, s, `SELECT id FROM workspaces WHERE repo_id = ? AND leads = 'merge_queue'`, main.Repo))
	return leadsFixture{s: s, logs: logs, main: main, linked: linked, other: other, queueLead: queueLead, repo: main.Repo, key: RepoKey(t.TempDir())}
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

func TestRecordMergeQueueLeadStoresTheKindUnbriefed(t *testing.T) {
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
}

func TestLeadOf(t *testing.T) {
	// The repository's lead and its merge queue lead are filed with it; a
	// recording replaces the merge queue's.
	tests := []struct {
		name   string
		kind   SpaceKind
		record bool
		want   func(f leadsFixture) (WorkspaceID, bool)
	}{
		{name: "the repository's lead is its main workspace", kind: SpaceRepository,
			want: func(f leadsFixture) (WorkspaceID, bool) { return f.main.ID, true }},
		{name: "registration filed the repository's merge queue lead", kind: SpaceMergeQueue,
			want: func(f leadsFixture) (WorkspaceID, bool) { return f.queueLead, true }},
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
			got, found, _ := f.s.LeadOf(ctx, SpaceMergeQueue, f.repo)
			if !errors.Is(err, tt.wantErr) || !found || got.Workspace != f.queueLead {
				t.Fatalf("RecordMergeQueueLead = %v, lead now %v (%v); want %v and the lead %v left as it was", err, got.Workspace, found, tt.wantErr, f.queueLead)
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
	}{
		{name: "the merge queue lead", kind: SpaceMergeQueue},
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
		})
	}
}

func TestMarkLeadBriefedRefusesARepositoryWithNoSuchLead(t *testing.T) {
	// Arrange
	f := leadsRepo(t)

	// Act
	err := f.s.MarkLeadBriefed(context.Background(), SpaceMergeQueue, RepoID("no-such-repository"))

	// Assert
	if err == nil {
		t.Fatal("MarkLeadBriefed = nil, want the missing lead refused")
	}
}

func TestTheLeadsStepsCarryWhatThePreviousBuildWroteAndDropTheMediatorTables(t *testing.T) {
	// Arrange: a layout-245 file holding a repository with its lead, a stored
	// merge queue lead the previous build then replaced in deploy_mediators, and
	// a repository lead whose retirement never ran, with a child of its
	// own repository.
	path := fixtureAt(t, 245)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
		VALUES ('ws-main', 'repo-1', '/tmp/repo', 'main', 'master', 'master', 0, 0, 0, 1, 'repository')`)
	for _, row := range [][3]string{{"ws-old", "old", "merge_queue"}, {"ws-new", "new", ""}, {"ws-prod", "prod", ""}} {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at, leads)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', 'ws-main', 0, 0, 0, 1, ?)`, row[0], row[1], row[1], row[1], row[2])
	}
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, parent_follows, closed, attention, is_current, created_at)
		VALUES ('ws-child', 'repo-1', '/tmp/child', 'child', 'child', 'master', 'ws-prod', 1, 0, 0, 0, 1)`)
	execRaw(t, path, `INSERT INTO deploy_mediators (repo_key, workspace_id, briefed) VALUES ('/tmp/repo/.git', 'ws-new', 1)`)
	execRaw(t, path, `INSERT INTO production_mediators (repo_key, workspace_id, briefed) VALUES ('/tmp/repo/.git', 'ws-prod', 0)`)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open on a layout-245 database: %v", err)
	}
	handle.Close()

	// Assert
	for id, want := range map[string]string{"ws-old": "", "ws-new": "merge_queue", "ws-prod": ""} {
		if got := rawScalar[string](t, path, `SELECT leads FROM workspaces WHERE id = ?`, id); got != want {
			t.Errorf("%s leads %q, want %q", id, got, want)
		}
	}
	if got := rawScalar[int](t, path, `SELECT lead_briefed FROM workspaces WHERE id = 'ws-new'`); got != 1 {
		t.Errorf("the carried lead is briefed %d, want 1 as the previous build recorded", got)
	}
	if got := rawScalar[string](t, path, `SELECT parent_id || ':' || parent_follows FROM workspaces WHERE id = 'ws-child'`); got != "ws-main:1" {
		t.Errorf("the repository lead's child is under %q, want the repository's lead, still followed", got)
	}
	if got := rawScalar[int](t, path, `SELECT COUNT(*) FROM sqlite_master WHERE name IN ('deploy_mediators', 'production_mediators')`); got != 0 {
		t.Errorf("%d lead tables stand, want both dropped", got)
	}
}

func TestTheLeadsStepsAreAdditiveThenAContract(t *testing.T) {
	// Arrange / Act
	stragglers, retired := migrationTo(t, 246), migrationTo(t, 247)

	// Assert
	if stragglers.Kind != MigrationAdditive || retired.Kind != MigrationContract {
		t.Fatalf("migrations 246 and 247 are %v and %v, want additive then a contract", stragglers.Kind, retired.Kind)
	}
}
