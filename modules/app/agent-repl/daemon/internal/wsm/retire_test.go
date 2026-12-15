package wsm

import (
	"context"
	"errors"
	"slices"
	"testing"
	"time"
)

// closedUnder registers a workspace under repoDir and closes it, which is the
// state every retirable workspace is in.
func closedUnder(t *testing.T, s *store, repoDir string) Workspace {
	t.Helper()
	ws := registerUnder(t, s, repoDir)
	if err := s.MarkFinished(context.Background(), ws.ID, Finish{At: time.Now(), By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	return ws
}

// mainRepository registers a fresh repository through its main worktree,
// its open lead, and answers the repository. A repository's lead never
// closes, and a retirement counts it as no open workspace.
func mainRepository(t *testing.T, s *store) Repository {
	t.Helper()
	main := registerMain(t, s, t.TempDir())
	repos, err := s.ListRepositories(context.Background())
	if err != nil {
		t.Fatalf("ListRepositories: %v", err)
	}
	repo, found := RepositoryWithID(repos, main.Repo)
	if !found {
		t.Fatalf("the main worktree's repository %s is not registered", main.Repo)
	}
	return repo
}

func TestRetireRepositoryRemovesTheRepositoryAndItsClosedWorkspaces(t *testing.T) {
	tests := []struct {
		name       string
		workspaces int
	}{
		{name: "a repository with only its main worktree", workspaces: 0},
		{name: "a repository with one closed linked workspace", workspaces: 1},
		{name: "a repository with two closed linked workspaces", workspaces: 2},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repo := mainRepository(t, s)
			for i := 0; i < test.workspaces; i++ {
				closedUnder(t, s, repo.Dir)
			}

			// Act
			report, err := s.RetireRepository(context.Background(), repo.ID)

			// Assert
			if err != nil {
				t.Fatalf("RetireRepository: %v", err)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM repositories WHERE id = ?`, repo.ID); n != 0 {
				t.Fatalf("repository rows = %d, want 0", n)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, repo.ID); n != 0 {
				t.Fatalf("workspace rows = %d, want 0", n)
			}
			if len(report.Workspaces) != test.workspaces+3 {
				t.Fatalf("report.Workspaces = %v, want the main worktree, its one-shots and merge queue leads and %d more", report.Workspaces, test.workspaces)
			}
		})
	}
}

func TestRetireRepositoryReportsTheRetiredDir(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := mainRepository(t, s)

	// Act
	report, err := s.RetireRepository(context.Background(), repo.ID)

	// Assert
	if err != nil {
		t.Fatalf("RetireRepository: %v", err)
	}
	if report.RepositoryDir != repo.Dir {
		t.Fatalf("report.RepositoryDir = %q, want %q", report.RepositoryDir, repo.Dir)
	}
}

func TestRetireRepositoryDeletesTheWorkspacesDependentRecords(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := t.TempDir()
	ws := closedUnder(t, s, repoDir)
	if err := s.PutCreationJob(context.Background(), CreationJob{Workspace: ws.ID, CreatedAt: instant}); err != nil {
		t.Fatalf("PutCreationJob: %v", err)
	}
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}

	// Act
	if _, err := s.RetireRepository(context.Background(), ws.Repo); err != nil {
		t.Fatalf("RetireRepository: %v", err)
	}

	// Assert
	for _, query := range []string{
		`SELECT count(*) FROM creation_jobs WHERE workspace_id = ?`,
		`SELECT count(*) FROM sessions WHERE workspace_id = ?`,
	} {
		if n := scalar[int](t, s, query, ws.ID); n != 0 {
			t.Fatalf("%q left %d rows, want none", query, n)
		}
	}
}

func TestRetireRepositoryDeletesTheMergeQueuePauseRow(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := closedUnder(t, s, t.TempDir())
	key := RepoKey(scalar[string](t, s, `SELECT dir FROM repositories WHERE id = ?`, ws.Repo))
	if err := s.SetMergeQueuePaused(context.Background(), key, testPause()); err != nil {
		t.Fatalf("SetMergeQueuePaused: %v", err)
	}

	// Act
	if _, err := s.RetireRepository(context.Background(), ws.Repo); err != nil {
		t.Fatalf("RetireRepository: %v", err)
	}

	// Assert
	if n := scalar[int](t, s, `SELECT count(*) FROM merge_queue_repos WHERE repo_key = ?`, string(key)); n != 0 {
		t.Fatalf("merge_queue_repos left %d rows, want none", n)
	}
}

func TestRetireRepositoryLeavesAnotherRepositoryAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	retired := closedUnder(t, s, t.TempDir())
	kept := closedUnder(t, s, t.TempDir())

	// Act
	if _, err := s.RetireRepository(context.Background(), retired.Repo); err != nil {
		t.Fatalf("RetireRepository: %v", err)
	}

	// Assert
	if _, err := s.Workspace(context.Background(), kept.ID); err != nil {
		t.Fatalf("Workspace(%q) = %v, want the other repository's workspace kept", kept.ID, err)
	}
}

func TestRetireRepositoryRefusesWhileLiveStateRemains(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, s *store, ws Workspace)
	}{
		{
			name: "an open workspace",
			arrange: func(t *testing.T, s *store, ws Workspace) {
				if err := s.Reopen(context.Background(), ws.ID, testServing); err != nil {
					t.Fatalf("Reopen: %v", err)
				}
			},
		},
		{
			name: "an undelivered held prompt",
			arrange: func(t *testing.T, s *store, ws Workspace) {
				if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
					Workspace: ws.ID, Turn: NewTurnID(), Said: said("parked"), Origin: "webapp", QueuedAt: instant,
				}); err != nil {
					t.Fatalf("PutHeldPrompt: %v", err)
				}
			},
		},
		{
			name: "a lease",
			arrange: func(t *testing.T, s *store, ws Workspace) {
				if _, err := s.AcquireLease(context.Background(), ws.ID, HolderMerge, PolicyRefuse); err != nil {
					t.Fatalf("AcquireLease: %v", err)
				}
			},
		},
		{
			name: "a merge-queue entry",
			arrange: func(t *testing.T, s *store, ws Workspace) {
				key := RepoKey(scalar[string](t, s, `SELECT dir FROM repositories WHERE id = ?`, ws.Repo))
				if err := s.RequestMerge(context.Background(), key, ws.ID, MergeSource{Kind: MergeSourceOwnBranch}, instant); err != nil {
					t.Fatalf("RequestMerge: %v", err)
				}
			},
		},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := closedUnder(t, s, t.TempDir())
			test.arrange(t, s, ws)

			// Act
			_, err := s.RetireRepository(context.Background(), ws.Repo)

			// Assert
			if !errors.Is(err, ErrRepositoryInUse) {
				t.Fatalf("RetireRepository = %v, want ErrRepositoryInUse", err)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE id = ?`, ws.ID); n != 1 {
				t.Fatalf("a refused retirement left %d workspace rows, want the workspace kept", n)
			}
		})
	}
}

func TestRetireRepositoryRefusesAnUnknownRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.RetireRepository(context.Background(), RepoID("absent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("RetireRepository = %v, want ErrNotFound", err)
	}
}

func TestRetireRepositoryRecordsARefusalBelowError(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := registerUnder(t, s, t.TempDir())

	// Act
	_, err := s.RetireRepository(context.Background(), ws.Repo)

	// Assert
	if !errors.Is(err, ErrRepositoryInUse) {
		t.Fatalf("RetireRepository = %v, want ErrRepositoryInUse", err)
	}
	for _, record := range log.Records() {
		if record.Level == "error" {
			t.Fatalf("a refused retirement logged ERROR %q; the caller states it at its own level", record.Message)
		}
	}
}

// openRepositoryWithRecords registers an OPEN repository, its main worktree
// and one open linked workspace, each holding the per-workspace records a
// forget must take with it, and a sidebar subsection of the repository's own.
func openRepositoryWithRecords(t *testing.T, s *store) (Workspace, Workspace) {
	t.Helper()
	ctx := context.Background()
	main := registerMain(t, s, t.TempDir())
	linked := registerUnder(t, s, main.Dir)
	for _, ws := range []Workspace{main, linked} {
		if err := s.Reopen(ctx, ws.ID, testServing); err != nil {
			t.Fatalf("Reopen: %v", err)
		}
		if _, err := s.SetWorkspaceLink(ctx, ws.ID, LinkSet{URL: "https://example.com/" + string(ws.ID), Label: "The ticket " + string(ws.ID)}); err != nil {
			t.Fatalf("SetWorkspaceLink: %v", err)
		}
		if err := s.PutWorkspaceSummary(ctx, ws.ID, WorkspaceSummary{Long: "Works on the thing.", Short: "Do the thing."}); err != nil {
			t.Fatalf("PutWorkspaceSummary: %v", err)
		}
		if err := s.PutHeldPrompt(ctx, HeldPrompt{
			Workspace: ws.ID, Turn: NewTurnID(), Said: said("parked"), Origin: "webapp", QueuedAt: instant,
		}); err != nil {
			t.Fatalf("PutHeldPrompt: %v", err)
		}
	}
	if _, err := s.SubscribeWorkspace(ctx, following(main.ID, linked.ID, WorkspaceEventDeployed)); err != nil {
		t.Fatalf("SubscribeWorkspace: %v", err)
	}
	if _, err := s.CreateSubsection(ctx, main.Repo, "Group"); err != nil {
		t.Fatalf("CreateSubsection: %v", err)
	}
	return main, linked
}

func TestForgetRepositoryDeletesAnOpenRepositoryAndEveryRecordOfIt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	main, linked := openRepositoryWithRecords(t, s)

	// Act
	report, err := s.ForgetRepository(context.Background(), main.Repo)

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}
	if len(report.Workspaces) != 5 || report.RepositoryDir != main.Dir {
		t.Fatalf("report = %+v, want both workspaces and the leads of the one-shots space, the merge queue and \"Group\" under %s", report, main.Dir)
	}
	for _, check := range []struct {
		query string
		arg   any
	}{
		{`SELECT count(*) FROM repositories WHERE id = ?`, main.Repo},
		{`SELECT count(*) FROM workspaces WHERE repo_id = ?`, main.Repo},
		{`SELECT count(*) FROM workspace_links WHERE workspace_id IN (?, '` + string(linked.ID) + `')`, main.ID},
		{`SELECT count(*) FROM workspace_summaries WHERE workspace_id IN (?, '` + string(linked.ID) + `')`, main.ID},
		{`SELECT count(*) FROM held_prompts WHERE workspace_id IN (?, '` + string(linked.ID) + `')`, main.ID},
		{`SELECT count(*) FROM workspace_subscriptions WHERE subscriber = ?`, main.ID},
	} {
		if n := scalar[int](t, s, check.query, check.arg); n != 0 {
			t.Fatalf("%q left %d rows, want none", check.query, n)
		}
	}
}

func TestForgetRepositoryReportsTheSpaceLeadsItDeleted(t *testing.T) {
	// Arrange: the repository's rows that lead a subsection or a one-shots
	// space, read before they go.
	s, _ := testStore(t)
	main, _ := openRepositoryWithRecords(t, s)
	var want []WorkspaceID
	rows, err := s.db().QueryContext(context.Background(), `SELECT id FROM workspaces WHERE repo_id = ? AND leads IN ('subsection', 'one_shots') ORDER BY id`, main.Repo)
	if err != nil {
		t.Fatalf("read the space leads: %v", err)
	}
	for rows.Next() {
		var id WorkspaceID
		if err := rows.Scan(&id); err != nil {
			t.Fatalf("scan a space lead: %v", err)
		}
		want = append(want, id)
	}
	if err := errors.Join(rows.Err(), rows.Close()); err != nil {
		t.Fatalf("read the space leads: %v", err)
	}

	// Act
	report, err := s.ForgetRepository(context.Background(), main.Repo)

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}
	if len(want) != 2 || !slices.Equal(report.SpaceLeads, want) {
		t.Fatalf("space leads = %v, want the one-shots and \"Group\" leads %v", report.SpaceLeads, want)
	}
	for _, lead := range report.SpaceLeads {
		if !slices.Contains(report.Workspaces, lead) {
			t.Fatalf("space lead %s is not among the deleted workspaces %v", lead, report.Workspaces)
		}
	}
}

func TestForgetRepositoryRefusesMergeWork(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, s *store, ws Workspace)
	}{
		{
			name: "a lease",
			arrange: func(t *testing.T, s *store, ws Workspace) {
				if _, err := s.AcquireLease(context.Background(), ws.ID, HolderMerge, PolicyRefuse); err != nil {
					t.Fatalf("AcquireLease: %v", err)
				}
			},
		},
		{
			name: "a merge-queue entry",
			arrange: func(t *testing.T, s *store, ws Workspace) {
				key := RepoKey(scalar[string](t, s, `SELECT dir FROM repositories WHERE id = ?`, ws.Repo))
				if err := s.RequestMerge(context.Background(), key, ws.ID, MergeSource{Kind: MergeSourceOwnBranch}, instant); err != nil {
					t.Fatalf("RequestMerge: %v", err)
				}
			},
		},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := registerUnder(t, s, t.TempDir())
			test.arrange(t, s, ws)

			// Act
			_, err := s.ForgetRepository(context.Background(), ws.Repo)

			// Assert
			if !errors.Is(err, ErrRepositoryInUse) {
				t.Fatalf("ForgetRepository = %v, want ErrRepositoryInUse", err)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE id = ?`, ws.ID); n != 1 {
				t.Fatalf("a refused forget left %d workspace rows, want the workspace kept", n)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM repositories WHERE id = ?`, ws.Repo); n != 1 {
				t.Fatalf("a refused forget left %d repository rows, want the repository kept", n)
			}
		})
	}
}

func TestForgetRepositoryRefusesAnUnknownRepository(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.ForgetRepository(context.Background(), RepoID("absent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("ForgetRepository = %v, want ErrNotFound", err)
	}
}

func TestForgetRepositoryLeavesAnotherRepositoryAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	forgotten := registerUnder(t, s, t.TempDir())
	kept := registerUnder(t, s, t.TempDir())

	// Act
	if _, err := s.ForgetRepository(context.Background(), forgotten.Repo); err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}

	// Assert
	if _, err := s.Workspace(context.Background(), kept.ID); err != nil {
		t.Fatalf("Workspace(%q) = %v, want the other repository's workspace kept", kept.ID, err)
	}
}

// TestBothRepositoryDeletionsShareOneBody pins that the boot's retirement and
// the user's forget remove the same records: on a repository both accept, the
// two answer the same report and leave the same empty tables.
func TestBothRepositoryDeletionsShareOneBody(t *testing.T) {
	deletions := []struct {
		name   string
		delete func(s *store, id RepoID) (RetireReport, error)
	}{
		{"retire", func(s *store, id RepoID) (RetireReport, error) { return s.RetireRepository(context.Background(), id) }},
		{"forget", func(s *store, id RepoID) (RetireReport, error) { return s.ForgetRepository(context.Background(), id) }},
	}
	for _, deletion := range deletions {
		t.Run(deletion.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repo := mainRepository(t, s)
			linked := closedUnder(t, s, repo.Dir)
			key := RepoKey(repo.Dir)
			if err := s.SetMergeQueuePaused(context.Background(), key, testPause()); err != nil {
				t.Fatalf("SetMergeQueuePaused: %v", err)
			}

			// Act
			report, err := deletion.delete(s, repo.ID)

			// Assert
			if err != nil {
				t.Fatalf("%s: %v", deletion.name, err)
			}
			if report.RepositoryDir != repo.Dir || len(report.Workspaces) != 4 {
				t.Fatalf("report = %+v, want %s, its two workspaces and its one-shots and merge queue leads", report, repo.Dir)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE id = ?`, linked.ID); n != 0 {
				t.Fatalf("the linked workspace's row survived")
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM merge_queue_repos WHERE repo_key = ?`, string(key)); n != 0 {
				t.Fatalf("merge_queue_repos left %d rows, want none", n)
			}
		})
	}
}
