package wsm

import (
	"context"
	"database/sql"
	"errors"
	"path/filepath"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
	"zettel/daemon/internal/stateroot"
	"zettel/daemon/internal/watcherstore"
)

// prKey is the pull request every owner and follow case names, at ownedURL.
var prKey = PullRequestKey{Owner: "ChessCom", Repo: "explanation-engine", Number: 42}

const ownedURL = "https://github.com/ChessCom/explanation-engine/pull/42"

// ownedSet is an owned link to PR at URL.
func ownedSet(url string, pr PullRequestKey) LinkSet {
	return LinkSet{URL: url, Label: "the pull request", Owned: true, PullRequest: &pr}
}

func mustSetLink(t *testing.T, s *store, ws WorkspaceID, set LinkSet) []WorkspaceLink {
	t.Helper()
	links, err := s.SetWorkspaceLink(context.Background(), ws, set)
	if err != nil {
		t.Fatalf("SetWorkspaceLink: %v", err)
	}
	return links
}

func linksNow(t *testing.T, s *store, ws WorkspaceID) []WorkspaceLink {
	t.Helper()
	links, err := s.WorkspaceLinks(context.Background(), ws)
	if err != nil {
		t.Fatalf("WorkspaceLinks: %v", err)
	}
	return links
}

// ownersOf answers the workspace that owns PR in pull_request_owners, empty
// for none.
func ownersOf(t *testing.T, s *store, pr PullRequestKey) []WorkspaceID {
	t.Helper()
	owners, err := sqlrows.ListRows(context.Background(), s.db(), `SELECT workspace_id FROM pull_request_owners WHERE owner = ? AND repo = ? AND number = ?`,
		func(row interface{ Scan(...any) error }) (WorkspaceID, error) {
			var ws WorkspaceID
			err := row.Scan(&ws)
			return ws, err
		}, pr.Owner, pr.Repo, pr.Number)
	if err != nil {
		t.Fatal(err)
	}
	return owners
}

// watcherRig is a daemon store on a real file with the Watcher's file
// beside it, and the Watcher's own store over both, which writes what the
// daemon's views read through the attach.
type watcherRig struct {
	*store
	watcher     *watcherstore.Store
	watcherPath string
	log         *dlog.TestLogger
}

// withWatcher opens a fresh daemon store and a Watcher store over it.
func withWatcher(t *testing.T) *watcherRig {
	t.Helper()
	dir := t.TempDir()
	log := dlog.NewTestLogger()
	daemonPath, watcherPath := filepath.Join(dir, "wsm.db"), filepath.Join(dir, stateroot.WatcherDBName)
	handle, err := Open(context.Background(), daemonPath, WithLogger(log), WithUnsyncedWrites(), WithWatcherFile(watcherPath))
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	t.Cleanup(func() { handle.Close() })
	w, err := watcherstore.Open(context.Background(), watcherPath, daemonPath, dlog.Nowhere())
	if err != nil {
		t.Fatalf("watcherstore.Open: %v", err)
	}
	t.Cleanup(func() { w.Close() })
	return &watcherRig{store: handle.(*store), watcher: w, watcherPath: watcherPath, log: log}
}

// follow subscribes WS to prKey in the Watcher, at WS's current life.
func (r *watcherRig) follow(t *testing.T, ws WorkspaceID) {
	t.Helper()
	record, err := r.Workspace(context.Background(), ws)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := r.watcher.SubscribePullRequest(context.Background(), watcherstore.PullRequestSubscription{Subscriber: ws, PullRequest: prKey,
		Events: watcherstore.AllPullRequestEvents(), Origin: watcherstore.PullRequestOriginRequested, SubscribedAt: instant, Told: "a", Life: watcherstore.Life(record.Life)}); err != nil {
		t.Fatalf("SubscribePullRequest: %v", err)
	}
}

// end ends WS's follow of prKey in the Watcher, merged.
func (r *watcherRig) end(t *testing.T, ws WorkspaceID) {
	t.Helper()
	if applied, err := r.watcher.AdvancePullRequestTold(context.Background(), watcherstore.PullRequestAdvance{Subscriber: ws, PullRequest: prKey, From: "a", To: "b",
		End: &watcherstore.PullRequestEnd{Merged: true, MergeSHA: "abc"}, ReadAt: instant}); err != nil || !applied {
		t.Fatalf("AdvancePullRequestTold = %v, %v", applied, err)
	}
}

// watcherSlackKey is the thread subscribeSlack subscribes to.
var watcherSlackKey = watcherstore.SlackThreadKey{Channel: "C0439CR3S3A", ThreadTS: "1784225803.782699"}

// subscribeSlack subscribes WS to watcherSlackKey in the Watcher, at WS's
// current life.
func (r *watcherRig) subscribeSlack(t *testing.T, ws WorkspaceID) {
	t.Helper()
	record, err := r.Workspace(context.Background(), ws)
	if err != nil {
		t.Fatal(err)
	}
	if _, _, err := r.watcher.SubscribeSlackThread(context.Background(), watcherstore.SlackThreadSubscription{Subscriber: ws, Thread: watcherSlackKey,
		URL: "https://chesscom.slack.com/archives/C0439CR3S3A/p1784225803782699", Mode: watcherstore.SlackThreadModeListen, Origin: watcherstore.SlackThreadOriginRequested,
		SubscribedAt: instant, Source: watcherstore.SlackThreadSourceEchoPipe, Life: watcherstore.Life(record.Life)}); err != nil {
		t.Fatalf("SubscribeSlackThread: %v", err)
	}
}

func TestTheLayout230RewriteRecordsTheOwnerOfEveryOwnedFollow(t *testing.T) {
	// Arrange: an owned-link subscription and a requested one, as the
	// daemon's former table held them.
	s, log := testStore(t)
	owner, other := testWorkspace(t, s).ID, testWorkspaceNamed(t, s, "other").ID
	insert := func(ws WorkspaceID, number int, origin string) {
		corrupt(t, s, `INSERT INTO pull_request_subscriptions (subscriber, owner, repo, number, events, origin, subscribed_at, told) VALUES (?, ?, ?, ?, 2, ?, 0, 'a')`,
			ws, prKey.Owner, prKey.Repo, number, origin)
	}
	insert(owner, int(prKey.Number), "owned_link")
	insert(other, int(prKey.Number)+1, "requested")

	// Act
	err := s.write(context.Background(), "test", nil, func(ctx context.Context, tx *sql.Tx) error {
		return backfillPullRequestOwners(ctx, tx, s.log)
	})

	// Assert
	if err != nil {
		t.Fatalf("backfillPullRequestOwners: %v", err)
	}
	if got := ownersOf(t, s, prKey); len(got) != 1 || got[0] != owner {
		t.Fatalf("owners = %v, want the owned follow's subscriber", got)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM pull_request_owners`); n != 1 {
		t.Fatalf("owners recorded = %d, want the one owned follow alone", n)
	}
	if !hasRecord(log, "info", "daemon.wsm.migrate", "recorded the owner of every pull request an owned link follows") {
		t.Fatal("no record of the rewrite")
	}
}

func TestAnOwnedLinkMakesItsWorkspaceTheOwnerUntilItIsNoLongerOwned(t *testing.T) {
	tests := []struct {
		name    string
		release func(t *testing.T, s *store, ws WorkspaceID)
	}{
		{name: "a reference stored over it", release: func(t *testing.T, s *store, ws WorkspaceID) {
			mustSetLink(t, s, ws, LinkSet{URL: ownedURL, Label: "the pull request", PullRequest: &prKey})
		}},
		{name: "the link removed", release: func(t *testing.T, s *store, ws WorkspaceID) {
			if _, err := s.RemoveWorkspaceLink(context.Background(), ws, ownedURL); err != nil {
				t.Fatal(err)
			}
		}},
		{name: "every link cleared", release: func(t *testing.T, s *store, ws WorkspaceID) {
			if err := s.ClearWorkspaceLinks(context.Background(), ws); err != nil {
				t.Fatal(err)
			}
		}},
		{name: "the workspace closed", release: func(t *testing.T, s *store, ws WorkspaceID) {
			if err := s.MarkFinished(context.Background(), ws, Finish{At: instant, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
				t.Fatal(err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s).ID
			mustSetLink(t, s, ws, ownedSet(ownedURL, prKey))
			if got := ownersOf(t, s, prKey); len(got) != 1 || got[0] != ws {
				t.Fatalf("owners = %v, want the linking workspace", got)
			}

			// Act
			tt.release(t, s, ws)

			// Assert
			if got := ownersOf(t, s, prKey); len(got) != 0 {
				t.Fatalf("owners = %v, want none", got)
			}
		})
	}
}

func TestAReopenStartsTheWorkspacesNextLife(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s).ID
	if err := s.MarkFinished(context.Background(), ws, Finish{At: instant, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatal(err)
	}

	// Act
	err := s.Reopen(context.Background(), ws, "test-instance")

	// Assert
	record, rerr := s.Workspace(context.Background(), ws)
	if err != nil || rerr != nil || record.Life != 1 {
		t.Fatalf("Reopen = %v; workspace %+v, %v; want life 1", err, record, rerr)
	}
}

func TestTheWatchersViewsAreEmptyWhileItsFileIsAbsent(t *testing.T) {
	// Arrange: a daemon store naming a Watcher file no Watcher built.
	log := dlog.NewTestLogger()
	dir := t.TempDir()
	handle, err := Open(context.Background(), filepath.Join(dir, "wsm.db"), WithLogger(log), WithUnsyncedWrites(),
		WithWatcherFile(filepath.Join(dir, stateroot.WatcherDBName)))
	if err != nil {
		t.Fatal(err)
	}
	defer handle.Close()
	s := handle.(*store)
	ws := testWorkspace(t, s).ID
	mustSetLink(t, s, ws, ownedSet(ownedURL, prKey))

	// Act
	links := linksNow(t, s, ws)

	// Assert
	if len(links) != 1 || links[0].Follow != nil || links[0].State != "" {
		t.Fatalf("links = %+v, want the link with no follow and no state", links)
	}
	if !hasRecord(log, "info", "daemon.wsm.watcher", "the Watcher's state file is absent; links draw no pull-request state or follow until the Watcher builds it") {
		t.Fatal("no record of the absent file")
	}
}

func TestALinkDrawsItsFollowThroughTheAttach(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, r *watcherRig, ws WorkspaceID)
		want    *LinkFollow
	}{
		{name: "no follow", arrange: func(*testing.T, *watcherRig, WorkspaceID) {}},
		{name: "a standing follow", arrange: func(t *testing.T, r *watcherRig, ws WorkspaceID) { r.follow(t, ws) }, want: &LinkFollow{}},
		{name: "an ended follow", arrange: func(t *testing.T, r *watcherRig, ws WorkspaceID) {
			r.follow(t, ws)
			r.end(t, ws)
		}, want: &LinkFollow{Ended: &PullRequestEnd{Merged: true, MergeSHA: "abc"}}},
		{name: "a follow of the workspace's last life", arrange: func(t *testing.T, r *watcherRig, ws WorkspaceID) {
			r.follow(t, ws)
			if err := r.MarkFinished(context.Background(), ws, Finish{At: instant, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
				t.Fatal(err)
			}
			if err := r.Reopen(context.Background(), ws, "test-instance"); err != nil {
				t.Fatal(err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := withWatcher(t)
			ws := testLinkedWorkspace(t, r.store).ID
			mustSetLink(t, r.store, ws, LinkSet{URL: ownedURL, Label: "the pull request", PullRequest: &prKey})
			tt.arrange(t, r, ws)

			// Act
			links := linksNow(t, r.store, ws)

			// Assert
			if len(links) != 1 {
				t.Fatalf("links = %+v, want the one", links)
			}
			got := links[0].Follow
			if (got == nil) != (tt.want == nil) || (got != nil && (got.Ended == nil) != (tt.want.Ended == nil)) || (got != nil && got.Ended != nil && *got.Ended != *tt.want.Ended) {
				t.Fatalf("follow = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestALinkDrawsItsPullRequestsStateThroughTheAttach(t *testing.T) {
	// Arrange
	r := withWatcher(t)
	ws := testWorkspace(t, r.store).ID
	mustSetLink(t, r.store, ws, LinkSet{URL: ownedURL, Label: "the pull request", PullRequest: &prKey})
	if _, err := r.watcher.RecordPullRequestState(context.Background(), prKey, watcherstore.PullRequestStateMerged, "", instant); err != nil {
		t.Fatal(err)
	}

	// Act
	links := linksNow(t, r.store, ws)

	// Assert
	if len(links) != 1 || links[0].State != PullRequestStateMerged {
		t.Fatalf("links = %+v, want the merged state", links)
	}
}

func TestALinkDrawsItsPullRequestsTitleThroughTheAttach(t *testing.T) {
	// Arrange
	r := withWatcher(t)
	ws := testWorkspace(t, r.store).ID
	mustSetLink(t, r.store, ws, LinkSet{URL: ownedURL, Label: "the agent's label", PullRequest: &prKey})
	if _, err := r.watcher.RecordPullRequestState(context.Background(), prKey, watcherstore.PullRequestStateOpen, "Fix the backoff", instant); err != nil {
		t.Fatal(err)
	}

	// Act
	links := linksNow(t, r.store, ws)

	// Assert
	if len(links) != 1 || links[0].Title != "Fix the backoff" || links[0].Label != "the agent's label" {
		t.Fatalf("links = %+v, want the pull request's title beside the agent's label", links)
	}
}

func TestAServiceRequestAnswersTheWorkspaceItMade(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	req := &ServiceRequest{Service: ServiceWatcher, ID: "slack-intake-1"}
	dir := t.TempDir()
	registerMain(t, s, dir)
	ws, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{Name: "intake", Branch: "feature", ParentBranch: "master", RepoDir: dir, Intake: true, Request: req})
	if err != nil {
		t.Fatal(err)
	}

	// Act
	got, found, err := s.ServiceRequestWorkspace(context.Background(), ServiceWatcher, req.ID)
	_, unknown, uerr := s.ServiceRequestWorkspace(context.Background(), ServiceWatcher, "another")

	// Assert
	if err != nil || !found || got != ws.ID {
		t.Fatalf("ServiceRequestWorkspace = %v, %v, %v; want %s", got, found, err, ws.ID)
	}
	if uerr != nil || unknown {
		t.Fatalf("an unknown request answered found %v, %v", unknown, uerr)
	}
}

func TestASecondCreateOfOneServiceRequestIsRefused(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	req := &ServiceRequest{Service: ServiceWatcher, ID: "slack-intake-1"}
	repo := t.TempDir()
	registerMain(t, s, repo)
	if _, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{Name: "a", Branch: "a", ParentBranch: "master", RepoDir: repo, Intake: true, Request: req}); err != nil {
		t.Fatal(err)
	}

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{Name: "b", Branch: "b", ParentBranch: "master", RepoDir: repo, Intake: true, Request: req})

	// Assert
	if err == nil {
		t.Fatal("a second workspace was made for one request")
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE name = 'b'`); n != 0 {
		t.Fatalf("the refused create left %d rows", n)
	}
}

func TestClaimServiceRequestAnswersTrueOnceOnly(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID

	// Act
	first, err1 := s.ClaimServiceRequest(context.Background(), ServiceWatcher, "ended-1", ws)
	again, err2 := s.ClaimServiceRequest(context.Background(), ServiceWatcher, "ended-1", ws)
	_, err3 := s.ClaimServiceRequest(context.Background(), ServiceWatcher, "ended-2", "absent")

	// Assert
	if err1 != nil || err2 != nil || !first || again {
		t.Fatalf("claims = %v (%v), %v (%v); want the first alone", first, err1, again, err2)
	}
	if !errors.Is(err3, ErrNotFound) {
		t.Fatalf("a claim for an unknown workspace = %v, want ErrNotFound", err3)
	}
}

func TestAServiceRequestIsRecordedOnlyForAnIntake(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	dir := t.TempDir()

	// Act
	_, _, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{Name: "a", Branch: "a", ParentBranch: "master", RepoDir: dir,
		Request: &ServiceRequest{Service: ServiceWatcher, ID: "r1"}})

	// Assert
	if err == nil {
		t.Fatal("a service request was recorded for a workspace that is no intake")
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM service_requests`); n != 0 {
		t.Fatalf("the refused create left %d requests", n)
	}
}

func TestAReadOnlyHandleDrawsTheWatchersViewsAndStillWritesNothing(t *testing.T) {
	// Arrange: a link whose pull request the Watcher recorded merged.
	r := withWatcher(t)
	ws := testWorkspace(t, r.store).ID
	mustSetLink(t, r.store, ws, LinkSet{URL: ownedURL, Label: "the pull request", PullRequest: &prKey})
	if _, err := r.watcher.RecordPullRequestState(context.Background(), prKey, watcherstore.PullRequestStateMerged, "", instant); err != nil {
		t.Fatal(err)
	}
	path := filepath.Join(filepath.Dir(r.watcherPath), "wsm.db")
	handle, err := OpenReadOnly(context.Background(), path, WithWatcherFile(r.watcherPath))
	if err != nil {
		t.Fatalf("OpenReadOnly: %v", err)
	}
	defer handle.Close()
	ro := handle.(*store)

	// Act
	links := linksNow(t, ro, ws)

	// Assert
	if len(links) != 1 || links[0].State != PullRequestStateMerged {
		t.Fatalf("links = %+v, want the merged state read through the attach", links)
	}
	if _, err := ro.db().ExecContext(context.Background(), `UPDATE workspaces SET name = 'x'`); err == nil {
		t.Fatal("the read-only handle wrote after declaring the Watcher's views")
	}
}
