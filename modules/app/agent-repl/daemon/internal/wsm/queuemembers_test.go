package wsm

import (
	"context"
	"errors"
	"reflect"
	"strings"
	"testing"

	"agent-repld/internal/dlog"
)

// queueFamily is a repository with a parent workspace and its followed
// child, the child's merge to be queued.
type queueFamily struct {
	repoDir       string
	repo          RepoKey
	parent, child Workspace
	lead          WorkspaceID
}

// newQueueFamily registers a repository, a parent in its own space and the
// parent's followed child.
func newQueueFamily(t *testing.T, s *store) queueFamily {
	t.Helper()
	repoDir := t.TempDir()
	parent := registerUnder(t, s, repoDir)
	child := registerChild(t, s, repoDir, "child", parent.ID)
	if _, err := s.db().Exec(`UPDATE workspaces SET parent_follows = 1 WHERE id = ?`, child.ID); err != nil {
		t.Fatalf("follow the child: %v", err)
	}
	return queueFamily{repoDir: repoDir, repo: RepoKey(repoDir), parent: parent, child: child, lead: mergeQueueLeadOf(t, s, parent.Repo)}
}

// mergeQueueLeadOf is REPO's merge queue lead, which registration makes.
func mergeQueueLeadOf(t *testing.T, s *store, repo RepoID) WorkspaceID {
	t.Helper()
	var id WorkspaceID
	if err := s.db().QueryRow(`SELECT id FROM workspaces WHERE repo_id = ? AND leads = 'merge_queue'`, repo).Scan(&id); err != nil {
		t.Fatalf("read the merge queue lead: %v", err)
	}
	return id
}

// queueColumns reads WS's queue columns: whether it joined its merge
// queue's space, the parent it kept, and whether that parent followed it.
func queueColumns(t *testing.T, s *store, ws WorkspaceID) (joined bool, keptParent string, keptFollows bool) {
	t.Helper()
	return scalar[bool](t, s, `SELECT queue_joined FROM workspaces WHERE id = ?`, ws),
		scalar[string](t, s, `SELECT COALESCE(queue_parent_id, '') FROM workspaces WHERE id = ?`, ws),
		scalar[bool](t, s, `SELECT queue_parent_follows FROM workspaces WHERE id = ?`, ws)
}

// assertInQueueSpace fails unless WS sits in the merge queue's space with
// its family edge kept: stored under the lead, quietly, read under PARENT.
func assertInQueueSpace(t *testing.T, s *store, f queueFamily) {
	t.Helper()
	parent, follows := storedEdge(t, s, f.child.ID)
	joined, kept, keptFollows := queueColumns(t, s, f.child.ID)
	if !joined || parent != string(f.lead) || follows || kept != string(f.parent.ID) || !keptFollows {
		t.Fatalf("stored edge = %s follows %v, queue columns = %v %s %v; want joined under lead %s, keeping parent %s followed",
			parent, follows, joined, kept, keptFollows, f.lead, f.parent.ID)
	}
	ws := workspaceNow(t, s, f.child.ID)
	if !ws.QueueJoined || ws.Parent == nil || *ws.Parent != f.parent.ID || !ws.ParentFollows {
		t.Fatalf("read workspace = joined %v parent %v follows %v, want joined, read under %s followed", ws.QueueJoined, ws.Parent, ws.ParentFollows, f.parent.ID)
	}
}

// assertBackWithParent fails unless WS sits under its own parent again.
func assertBackWithParent(t *testing.T, s *store, f queueFamily) {
	t.Helper()
	parent, follows := storedEdge(t, s, f.child.ID)
	joined, kept, keptFollows := queueColumns(t, s, f.child.ID)
	if joined || parent != string(f.parent.ID) || !follows || kept != "" || keptFollows {
		t.Fatalf("stored edge = %s follows %v, queue columns = %v %s %v; want back under %s followed, queue columns cleared",
			parent, follows, joined, kept, keptFollows, f.parent.ID)
	}
}

func TestMergeQueueRequestedStateIsStored(t *testing.T) {
	// Assert
	if mergeQueueRequestedState != "2" || int(MergeRequested) != 2 {
		t.Fatalf("MergeRequested = %d, the triggers spell %s", MergeRequested, mergeQueueRequestedState)
	}
}

func TestRegisteringARepositoryMakesItsMergeQueueLead(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	ws := registerUnder(t, s, t.TempDir())

	// Assert
	lead := workspaceNow(t, s, mergeQueueLeadOf(t, s, ws.Repo))
	if lead.Leads != SpaceMergeQueue || lead.Name != MergeQueueLeadName || !lead.WorktreeOwed() {
		t.Fatalf("merge queue lead = %+v, want a merge queue lead named %s owing its worktree", lead, MergeQueueLeadName)
	}
}

func TestARequestedMergeDoesNotJoinTheQueueSpace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)

	// Act
	if err := s.RequestMerge(context.Background(), f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch}, instant); err != nil {
		t.Fatalf("RequestMerge: %v", err)
	}

	// Assert
	assertBackWithParent(t, s, f)
}

func TestAQueuedMergeJoinsTheQueueSpaceKeepingItsFamily(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)

	// Act
	queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})

	// Assert
	assertInQueueSpace(t, s, f)
}

func TestTheLeadsOwnWorkspaceNeverJoins(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)
	fix := registerChild(t, s, f.repoDir, "fix", f.lead)
	if _, err := s.db().Exec(`UPDATE workspaces SET parent_follows = 1 WHERE id = ?`, fix.ID); err != nil {
		t.Fatalf("follow the fix: %v", err)
	}

	// Act
	queuedWith(t, s, f.repo, fix.ID, MergeSource{Kind: MergeSourceOwnBranch})

	// Assert
	parent, follows := storedEdge(t, s, fix.ID)
	if joined, _, _ := queueColumns(t, s, fix.ID); joined || parent != string(f.lead) || !follows {
		t.Fatalf("the lead's own fix: joined %v under %s follows %v; want its followed child, never joined", joined, parent, follows)
	}
}

func TestLeavingTheQueue(t *testing.T) {
	tests := []struct {
		name  string
		leave func(t *testing.T, s *store, f queueFamily)
		// stays is whether the workspace stays in the merge queue's space.
		stays bool
	}{
		{name: "a landing returns it to its parent", leave: func(t *testing.T, s *store, f queueFamily) {
			if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, MergeLeftLanded); err != nil {
				t.Fatalf("RemoveMergeQueueEntry: %v", err)
			}
		}},
		{name: "an eviction keeps it in the queue's space", stays: true, leave: func(t *testing.T, s *store, f queueFamily) {
			if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, "evicted"); err != nil {
				t.Fatalf("RemoveMergeQueueEntry: %v", err)
			}
		}},
		{name: "a discard after an eviction returns it to its parent", leave: func(t *testing.T, s *store, f queueFamily) {
			if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, "evicted"); err != nil {
				t.Fatalf("RemoveMergeQueueEntry: %v", err)
			}
			if err := s.DiscardOffQueueMerge(context.Background(), f.child.ID); err != nil {
				t.Fatalf("DiscardOffQueueMerge: %v", err)
			}
		}},
		{name: "a requeue after an eviction keeps it in the queue's space", stays: true, leave: func(t *testing.T, s *store, f queueFamily) {
			if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, "evicted"); err != nil {
				t.Fatalf("RemoveMergeQueueEntry: %v", err)
			}
			if _, err := s.RequeueOffQueueMerge(context.Background(), f.repo, f.child.ID, RequeuePlacement{}, "", instant); err != nil {
				t.Fatalf("RequeueOffQueueMerge: %v", err)
			}
			// The requeued request is in no line yet, and it still never left.
			assertInQueueSpace(t, s, f)
			if _, err := s.QueueMerge(context.Background(), f.repo, f.child.ID, NewLeaseID()); err != nil {
				t.Fatalf("QueueMerge: %v", err)
			}
		}},
		{name: "a landing still deploying keeps it in the queue's space", stays: true, leave: func(t *testing.T, s *store, f queueFamily) {
			landDeploying(t, s, f, f.child.ID)
		}},
		{name: "the end of its deploy's check returns it to its parent", leave: func(t *testing.T, s *store, f queueFamily) {
			landDeploying(t, s, f, f.child.ID)
			if _, err := s.EndDeployingMerge(context.Background(), f.repo, DeployingLanded); err != nil {
				t.Fatalf("EndDeployingMerge: %v", err)
			}
		}},
		{name: "a later landing's record replacing its own returns it to its parent", leave: func(t *testing.T, s *store, f queueFamily) {
			landDeploying(t, s, f, f.child.ID)
			next := registerChild(t, s, f.repoDir, "next", f.parent.ID)
			queuedWith(t, s, f.repo, next.ID, MergeSource{Kind: MergeSourceOwnBranch})
			landDeploying(t, s, f, next.ID)
		}},
		{name: "a close's removal from the line returns it to its parent", leave: func(t *testing.T, s *store, f queueFamily) {
			if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, MergeLeftWorkspaceClosed); err != nil {
				t.Fatalf("RemoveMergeQueueEntry: %v", err)
			}
		}},
		{name: "the close of an evicted merge returns it to its parent", leave: func(t *testing.T, s *store, f queueFamily) {
			if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, "evicted"); err != nil {
				t.Fatalf("RemoveMergeQueueEntry: %v", err)
			}
			if err := s.MarkClosed(context.Background(), f.child.ID, Closure{At: instant, By: CloseByUser}); err != nil {
				t.Fatalf("MarkClosed: %v", err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newQueueFamily(t, s)
			queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})

			// Act
			tt.leave(t, s, f)

			// Assert
			if tt.stays {
				assertInQueueSpace(t, s, f)
			} else {
				assertBackWithParent(t, s, f)
			}
		})
	}
}

func TestWritingAQueuedWorkspacesParentMovesItsFamilyEdgeOnly(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)
	other := registerChild(t, s, f.repoDir, "other", f.parent.ID)
	queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})

	// Act
	tx, err := s.db().BeginTx(context.Background(), nil)
	if err != nil {
		t.Fatalf("BeginTx: %v", err)
	}
	if err := writeParent(context.Background(), tx, f.child.ID, ParentEdge{Parent: &other.ID}); err != nil {
		t.Fatalf("writeParent: %v", err)
	}
	if err := tx.Commit(); err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert: still drawn in the queue, its family now OTHER, which it
	// returns to when it lands.
	parent, _ := storedEdge(t, s, f.child.ID)
	if joined, kept, _ := queueColumns(t, s, f.child.ID); !joined || parent != string(f.lead) || kept != string(other.ID) {
		t.Fatalf("after the retarget: joined %v under %s keeping %s; want under lead %s keeping parent %s", joined, parent, kept, f.lead, other.ID)
	}
	if ws := workspaceNow(t, s, f.child.ID); ws.Parent == nil || *ws.Parent != other.ID {
		t.Fatalf("read parent = %v, want %s", ws.Parent, other.ID)
	}
	if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, MergeLeftLanded); err != nil {
		t.Fatalf("RemoveMergeQueueEntry: %v", err)
	}
	parent, _ = storedEdge(t, s, f.child.ID)
	if joined, _, _ := queueColumns(t, s, f.child.ID); joined || parent != string(other.ID) {
		t.Fatalf("after landing: joined %v under %s; want back under %s", joined, parent, other.ID)
	}
}

func TestAnyOtherWriteOfAQueuedWorkspacesParentIsRefused(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)
	queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})

	// Act
	_, err := s.db().Exec(`UPDATE workspaces SET parent_id = ? WHERE id = ?`, f.parent.ID, f.child.ID)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "sits in the merge queue's space until it leaves the queue") {
		t.Fatalf("a raw move out of the queue's space = %v, want it refused", err)
	}
	assertInQueueSpace(t, s, f)
}

func TestTheParentOfAQueuedWorkspaceMayNotClose(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)
	queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})

	// Act
	err := s.RequireNoOpenChildren(context.Background(), f.parent.ID)

	// Assert
	var open *HasOpenChildrenError
	if !errors.As(err, &open) || len(open.Children) != 1 || open.Children[0].ID != f.child.ID {
		t.Fatalf("RequireNoOpenChildren = %v, want the queued child named", err)
	}
	children, err := s.OpenChildren(context.Background(), f.parent.ID)
	if err != nil || len(children) != 1 || children[0].ID != f.child.ID {
		t.Fatalf("OpenChildren = %+v, %v; want the queued child", children, err)
	}
}

func TestReplacingTheMergeQueueLeadMovesItsMembers(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newQueueFamily(t, s)
	queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})
	next := registerChild(t, s, f.repoDir, "next-lead", f.parent.ID)

	// Act
	if err := s.RecordMergeQueueLead(context.Background(), f.repo, next.ID); err != nil {
		t.Fatalf("RecordMergeQueueLead: %v", err)
	}

	// Assert
	f.lead = next.ID
	assertInQueueSpace(t, s, f)
}

func TestTheMigrationGivesEveryRepositoryItsLeadAndFilesItsMembers(t *testing.T) {
	// Arrange: the shape the previous layout stored: no merge queue lead in
	// one repository, and a queued merge still under its own parent.
	s, log := testStore(t)
	f := newQueueFamily(t, s)
	bare := registerUnder(t, s, t.TempDir())
	bareLead := mergeQueueLeadOf(t, s, bare.Repo)
	if _, err := s.db().Exec(`DELETE FROM workspaces WHERE id = ?`, bareLead); err != nil {
		t.Fatalf("delete the lead: %v", err)
	}
	queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})
	if _, err := s.db().Exec(`UPDATE workspaces SET queue_joined = 0, parent_id = ?, parent_follows = 1, queue_parent_id = NULL, queue_parent_follows = 0 WHERE id = ?`, f.parent.ID, f.child.ID); err != nil {
		t.Fatalf("unfile the member: %v", err)
	}

	// Act
	tx, err := s.db().BeginTx(context.Background(), nil)
	if err != nil {
		t.Fatalf("BeginTx: %v", err)
	}
	if err := fileMergeQueueMembers(context.Background(), tx, log); err != nil {
		t.Fatalf("fileMergeQueueMembers: %v", err)
	}
	if err := tx.Commit(); err != nil {
		t.Fatalf("Commit: %v", err)
	}

	// Assert
	if lead := workspaceNow(t, s, mergeQueueLeadOf(t, s, bare.Repo)); lead.Leads != SpaceMergeQueue || !lead.WorktreeOwed() {
		t.Fatalf("the made lead = %+v, want a merge queue lead owing its worktree", lead)
	}
	assertInQueueSpace(t, s, f)
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo,
		Message: "gave every repository its merge queue lead and filed the merges standing on each queue into its space"}); !ok {
		t.Fatalf("the filing was not recorded: %v", log.Records())
	}
}

func TestAQueuedWorkspaceIsFollowedByItsParentAndForItsEvictionByTheLead(t *testing.T) {
	tests := []struct {
		name      string
		evict     bool
		wantLead  bool
		closeLead bool
	}{
		{name: "in line, its parent and the lead follow it", wantLead: true},
		{name: "evicted, its parent and the lead still follow it", evict: true, wantLead: true},
		{name: "a closed lead follows nothing", closeLead: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newQueueFamily(t, s)
			queuedWith(t, s, f.repo, f.child.ID, MergeSource{Kind: MergeSourceOwnBranch})
			if tt.evict {
				if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, f.child.ID, "evicted"); err != nil {
					t.Fatalf("RemoveMergeQueueEntry: %v", err)
				}
			}
			if tt.closeLead {
				if _, err := s.db().Exec(`UPDATE workspaces SET closed = 1 WHERE id = ?`, f.lead); err != nil {
					t.Fatalf("close the lead: %v", err)
				}
			}

			// Act
			got := subscribersOf(t, s, f.child.ID)

			// Assert
			want := []WorkspaceSubscription{{Subscriber: f.parent.ID, Followed: f.child.ID, Events: NewWorkspaceEvents(WorkspaceEventTurnEnded), ParentFollows: true}}
			if tt.wantLead {
				want = withImplicitFollowing(want, WorkspaceSubscription{Subscriber: f.lead, Followed: f.child.ID,
					Events: NewWorkspaceEvents(WorkspaceEventEvicted), QueueLeadFollows: true})
			}
			if !reflect.DeepEqual(got, want) {
				t.Fatalf("subscribers = %+v, want %+v", got, want)
			}
		})
	}
}

func TestStandsNowhereIsOneConditionOverEitherRow(t *testing.T) {
	// Assert
	if got := strings.ReplaceAll(standsNowhereEntry, "OLD.workspace_id", "OLD.workspace"); got != standsNowhereDeploying {
		t.Fatalf("the two spellings differ:\n%s\n%s", got, standsNowhereDeploying)
	}
}

// landDeploying lands WS's merge as the teardown does when its queue checks
// its deploys: the deploying record first, then the queue row's removal.
func landDeploying(t *testing.T, s *store, f queueFamily, ws WorkspaceID) {
	t.Helper()
	if _, err := s.RecordDeployingMerge(context.Background(), DeployingMerge{Repo: f.repo, Workspace: ws, Lease: NewLeaseID(),
		Name: "child", Branch: "child", TargetDir: f.repoDir, ActiveSince: instant, DeployingSince: instant}); err != nil {
		t.Fatalf("RecordDeployingMerge: %v", err)
	}
	if err := s.RemoveMergeQueueEntry(context.Background(), f.repo, ws, MergeLeftLanded); err != nil {
		t.Fatalf("RemoveMergeQueueEntry: %v", err)
	}
}
