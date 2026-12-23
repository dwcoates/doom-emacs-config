package watcherstore

import (
	"context"
	"database/sql"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/stateroot"
	"zettel/daemon/internal/watcherstore/watcherstoretest"
)

func TestAReopenedWorkspaceHoldsNoneOfItsLastLifesFollows(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	mustSubscribePR(t, s, requested(ws, "a", PullRequestEventComment))
	closeWorkspace(t, s, ws)

	// Act
	reopenWorkspace(t, s, ws)

	// Assert
	if subs := subsOf(t, s, ws); len(subs) != 0 {
		t.Fatalf("subscriptions = %+v, want none: the reopen started a new life", subs)
	}
	if lifeOf(t, s, ws) != 1 {
		t.Fatalf("life = %d, want 1 after one reopen", lifeOf(t, s, ws))
	}
}

func TestASubscribeResolvedInAnEndedLifeIsRefused(t *testing.T) {
	tests := []struct {
		name  string
		after func(t *testing.T, s *rig, ws WorkspaceID)
	}{
		{name: "closed since", after: func(t *testing.T, s *rig, ws WorkspaceID) { closeWorkspace(t, s, ws) }},
		{name: "closed and reopened since", after: func(t *testing.T, s *rig, ws WorkspaceID) {
			closeWorkspace(t, s, ws)
			reopenWorkspace(t, s, ws)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s).ID
			resolved := lifeOf(t, s, ws)
			tt.after(t, s, ws)
			sub := requested(ws, "a", PullRequestEventComment)
			sub.Life = resolved

			// Act
			_, err := s.SubscribePullRequest(context.Background(), sub)

			// Assert
			if !errors.Is(err, ErrSubscriberClosed) {
				t.Fatalf("SubscribePullRequest = %v, want ErrSubscriberClosed", err)
			}
		})
	}
}

func TestASubscriptionInANewLifeTakesTheKeyADeadRowHeld(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	mustSubscribePR(t, s, requested(ws, "old", PullRequestEventComment))
	closeWorkspace(t, s, ws)
	reopenWorkspace(t, s, ws)
	sub := requested(ws, "new", PullRequestEventReview)
	sub.Life = lifeOf(t, s, ws)

	// Act
	replaced, err := s.SubscribePullRequest(context.Background(), sub)

	// Assert
	subs := subsOf(t, s, ws)
	if err != nil || replaced || len(subs) != 1 || subs[0].Told != "new" {
		t.Fatalf("SubscribePullRequest = %v, %v; subscriptions %+v; want a fresh subscription in the new life", replaced, err, subs)
	}
}

func TestSweepDeadDeletesOnlyTheRowsOfEndedLives(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	closing := testWorkspace(t, s).ID
	open := testWorkspaceNamed(t, s, "open").ID
	for _, ws := range []WorkspaceID{closing, open} {
		mustSubscribePR(t, s, requested(ws, "a", PullRequestEventComment))
	}
	closeWorkspace(t, s, closing)

	// Act
	swept, err := s.SweepDead(context.Background())

	// Assert
	if err != nil || swept != 1 {
		t.Fatalf("SweepDead = %d, %v; want the one dead row", swept, err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM main.pull_request_subscriptions`); n != 1 {
		t.Fatalf("rows left = %d, want the open workspace's alone", n)
	}
	if !hasRecord(log, "info", "watcher.store.sweep_dead", "deleted the rows of subscribers that closed or reopened") {
		t.Fatalf("no record of the sweep: %+v", log.Records())
	}
}

func TestSweepDeadDeletesADeadSlackSubscriptionsPendingMessagesAndPosts(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	sub := slackSub(ws, SlackThreadModeRespond)
	mustSubscribeSlack(t, s, sub)
	if err := s.ReserveSlackThreadPost(context.Background(), ws, sub.Thread, "n1", instant); err != nil {
		t.Fatalf("ReserveSlackThreadPost: %v", err)
	}
	if _, err := s.RecordSlackThreadMessages(context.Background(), SlackThreadRead{Subscriber: ws, Thread: sub.Thread, Messages: []SlackThreadMessage{msg("1.1", "hi")}, At: instant}); err != nil {
		t.Fatalf("RecordSlackThreadMessages: %v", err)
	}
	closeWorkspace(t, s, ws)

	// Act
	if _, err := s.SweepDead(context.Background()); err != nil {
		t.Fatalf("SweepDead: %v", err)
	}

	// Assert
	for _, table := range []string{"slack_thread_subscriptions", "slack_thread_pending", "slack_thread_posts"} {
		if n := scalar[int](t, s, `SELECT count(*) FROM main.`+table); n != 0 {
			t.Fatalf("%s holds %d rows, want none", table, n)
		}
	}
}

func TestAnOwedNoticeOfAClosedSubscriberIsOwedNoMore(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	mustSubscribePR(t, s, requested(ws, "a", PullRequestEventComment))
	if err := s.OwePullRequestNotice(context.Background(), ws, prKey, []string{"one."}); err != nil {
		t.Fatalf("OwePullRequestNotice: %v", err)
	}
	closeWorkspace(t, s, ws)

	// Act
	owed, err := s.OwedPullRequestNotices(context.Background())

	// Assert
	if err != nil || len(owed) != 0 {
		t.Fatalf("owed = %+v, %v; want none", owed, err)
	}
}

func TestAFreshFileIsBuiltWholeAndLeavesNothingHalfBuilt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	entries, err := os.ReadDir(s.dir)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	for _, e := range entries {
		if strings.Contains(e.Name(), ".building-") {
			t.Fatalf("the state directory holds %q, a leftover of the build", e.Name())
		}
	}
	if v := scalar[int](t, s, `SELECT version FROM main.layout`); v != LayoutVersion {
		t.Fatalf("layout = %d, want %d", v, LayoutVersion)
	}
}

func TestOpenRefusesAFileOfAnotherLayout(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	corrupt(t, s, `UPDATE main.layout SET version = ?`, LayoutVersion+1)
	s.Close()

	// Act
	_, err := Open(context.Background(), filepath.Join(s.dir, stateroot.WatcherDBName), filepath.Join(s.dir, "wsm.db"), dlog.Nowhere())

	// Assert
	if err == nil {
		t.Fatal("Open read a file of a later layout")
	}
}

func TestOpenCarriesALayoutOneFileForward(t *testing.T) {
	// Arrange: a file as the previous build left it, without the title column.
	s, logs := testStore(t)
	corrupt(t, s, `ALTER TABLE main.pull_request_states DROP COLUMN title`)
	corrupt(t, s, `INSERT INTO main.pull_request_states (owner, repo, number, state, read_at) VALUES ('ChessCom', 'doom', 7, 'open', 1)`)
	corrupt(t, s, `UPDATE main.layout SET version = 1`)
	s.Close()

	// Act
	got, err := Open(context.Background(), filepath.Join(s.dir, stateroot.WatcherDBName), filepath.Join(s.dir, "wsm.db"), logs)

	// Assert
	if err != nil {
		t.Fatalf("Open refused a layout one file: %v", err)
	}
	defer got.Close()
	rig := &rig{Store: got, dir: s.dir}
	if v := scalar[int](t, rig, `SELECT version FROM main.layout`); v != LayoutVersion {
		t.Fatalf("layout = %d, want %d", v, LayoutVersion)
	}
	if title := scalar[string](t, rig, `SELECT title FROM main.pull_request_states WHERE number = 7`); title != "" {
		t.Fatalf("title of the carried row = %q, want empty until the next read", title)
	}
	if !hasRecord(logs, "info", "watcher.store.migrate", "carried the Watcher's state file one layout forward") {
		t.Fatalf("no record of the step: %+v", logs.Records())
	}
}

func TestOpenRefusesAFileOfLayoutZero(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	corrupt(t, s, `UPDATE main.layout SET version = 0`)
	s.Close()

	// Act
	_, err := Open(context.Background(), filepath.Join(s.dir, stateroot.WatcherDBName), filepath.Join(s.dir, "wsm.db"), dlog.Nowhere())

	// Assert
	if err == nil {
		t.Fatal("Open read a file of layout zero")
	}
}

func TestOpenRefusesADaemonStateFileThatIsNotThere(t *testing.T) {
	// Act
	_, err := Open(context.Background(), filepath.Join(t.TempDir(), stateroot.WatcherDBName), filepath.Join(t.TempDir(), "absent.db"), dlog.Nowhere())

	// Assert
	if err == nil {
		t.Fatal("Open ran with no daemon state file to attach")
	}
}

func TestTheFirstBuildImportsTheDaemonsFormerRows(t *testing.T) {
	// Arrange: the daemon's former tables hold an open workspace's rows and a
	// closed one's.
	dir := t.TempDir()
	daemon, daemonPath := watcherstoretest.Daemon(t, dir)
	r := &rig{daemon: daemon, dir: dir}
	open := testWorkspace(t, r)
	closed := testWorkspaceNamed(t, r, "closed")
	closeWorkspace(t, r, open.ID)
	if err := daemon.Reopen(context.Background(), open.ID, "test-instance"); err != nil {
		t.Fatal(err)
	}
	closeWorkspace(t, r, closed.ID)
	daemon.Close()
	raw, err := sql.Open("sqlite", daemonPath)
	if err != nil {
		t.Fatal(err)
	}
	for _, ws := range []WorkspaceID{open.ID, closed.ID} {
		if _, err := raw.Exec(`INSERT INTO pull_request_subscriptions (subscriber, owner, repo, number, events, origin, subscribed_at, told) VALUES (?, 'o', 'r', 1, 2, 'requested', 0, 't')`, ws); err != nil {
			t.Fatal(err)
		}
	}
	if _, err := raw.Exec(`INSERT INTO slack_reaction_fired (dispatch_id, channel, ts, emoji, fired_at, baseline) VALUES ('d1', 'C1', '1.1', 'eyes', 0, 0)`); err != nil {
		t.Fatal(err)
	}
	raw.Close()
	log := dlog.NewTestLogger()

	// Act
	s, err := Open(context.Background(), filepath.Join(dir, stateroot.WatcherDBName), daemonPath, log)

	// Assert
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	defer s.Close()
	got := &rig{Store: s, dir: dir}
	if n := scalar[int](t, got, `SELECT count(*) FROM main.pull_request_subscriptions WHERE subscriber = ?`, closed.ID); n != 0 {
		t.Fatalf("the closed workspace's row was imported")
	}
	if life := scalar[int](t, got, `SELECT subscriber_life FROM main.pull_request_subscriptions WHERE subscriber = ?`, open.ID); life != 1 {
		t.Fatalf("the open workspace's row was stamped life %d, want its current 1", life)
	}
	if n := scalar[int](t, got, `SELECT count(*) FROM main.slack_reaction_fired`); n != 1 {
		t.Fatalf("the fired ledger was not imported")
	}
	if !hasRecord(log, "info", "watcher.store.create", "built the Watcher's state file and imported the daemon's former watcher rows") {
		t.Fatalf("no record of the build: %+v", log.Records())
	}
}

func TestAReactionRepositoryTheDaemonForgotReadsEmpty(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	corrupt(t, s, `INSERT INTO main.slack_reaction_settings (id, repo_id) VALUES (1, 'gone')`)

	// Act
	settings, err := s.SlackReactionSettings(context.Background())

	// Assert
	if err != nil || settings.RepoID != "" {
		t.Fatalf("settings = %+v, %v; want no repository", settings, err)
	}
}

func TestWorkspaceReadsTheDaemonsRegistry(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspaceNamed(t, s, "named")

	// Act
	got, err := s.Workspace(context.Background(), ws.ID)
	_, unknownErr := s.Workspace(context.Background(), "absent")

	// Assert
	if err != nil || got.Name != "named" || got.Closed || got.Life != 0 {
		t.Fatalf("Workspace = %+v, %v", got, err)
	}
	if !errors.Is(unknownErr, ErrNotFound) {
		t.Fatalf("Workspace of an unknown id = %v, want ErrNotFound", unknownErr)
	}
}
