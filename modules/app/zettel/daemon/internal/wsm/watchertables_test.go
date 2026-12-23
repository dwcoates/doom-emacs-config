package wsm

import (
	"context"
	"database/sql"
	"reflect"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// THE DAEMON'S FORMER WATCHER TABLES ARE HISTORY (watchertables.go): no build
// writes them, but every step that shaped them still runs on an older file,
// and the Watcher imports what they hold. Each case reads them raw.

// statePR is the pull request the layout-176 case links.
var statePR = PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 7}

func TestTheLayout208StepFollowsAnEarlierSubscriptionOnItsEchoPipe(t *testing.T) {
	// Arrange
	path := fixtureAt(t, 207)
	execRaw(t, path, `INSERT INTO slack_thread_subscriptions (subscriber, channel, thread_ts, thread_url, mode, origin, subscribed_at, cursor_seq)
		VALUES ('ws', 'C1', '1.1', 'https://chesscom.slack.com/archives/C1/p1100000', 'listen', 'requested', 1, 7)`)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-207 database: %v", err)
	}
	handle.Close()

	// Assert
	if got := rawScalar[string](t, path, `SELECT source || ':' || cursor_seq || ':' || cursor_ts FROM slack_thread_subscriptions`); got != "echo_pipe:7:" {
		t.Fatalf("the subscription = %q, want the echo pipe at cursor 7", got)
	}
}

func TestTheLayout213StepLeavesTheFirstSearchOwed(t *testing.T) {
	// Arrange
	path := fixtureAt(t, 212)
	execRaw(t, path, `INSERT INTO slack_reaction_settings (id, watch_user, baselined_at) VALUES (1, 'U7HH4U1J4', 5)`)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-212 database: %v", err)
	}
	handle.Close()

	// Assert
	if got := rawScalar[string](t, path, `SELECT watch_user || ':' || baselined_at || ':' || ifnull(searched_through, 'owed') FROM slack_reaction_settings`); got != "U7HH4U1J4:5:owed" {
		t.Fatalf("settings = %q, want the baseline kept and the first search owed", got)
	}
}

func TestTheLayout176RewriteKeysOldLinksAndSeedsEndedStates(t *testing.T) {
	// Arrange: a link stored before links recorded their pull request, one
	// that names none, and three ended subscriptions, two to one pull request.
	s, logs := testStore(t)
	ws, other := testWorkspaceNamed(t, s, "a"), testWorkspaceNamed(t, s, "b")
	const oldURL = "https://github.com/ChessCom/doom/pull/7/files"
	for _, set := range []LinkSet{{URL: oldURL, Label: "The old pull request"}, {URL: "https://example.com/doc", Label: "The design doc"}} {
		if _, err := s.SetWorkspaceLink(context.Background(), ws.ID, set); err != nil {
			t.Fatalf("SetWorkspaceLink: %v", err)
		}
	}
	ended := func(sub WorkspaceID, number int, origin, end string, lastRead any) {
		corrupt(t, s, `INSERT INTO pull_request_subscriptions (subscriber, owner, repo, number, events, origin, subscribed_at, told, ended, last_read)
			VALUES (?, 'ChessCom', 'doom', ?, 2, ?, 5, '', ?, ?)`, sub, number, origin, end, lastRead)
	}
	ended(ws.ID, 7, "owned_link", "closed", 20)
	ended(other.ID, 7, "requested", "merged", 10)
	ended(ws.ID, 9, "owned_link", "closed", nil)

	// Act
	err := s.write(context.Background(), "test", nil, func(ctx context.Context, tx *sql.Tx) error {
		return backfillPullRequestStates(ctx, tx, s.log)
	})

	// Assert
	if err != nil {
		t.Fatalf("backfillPullRequestStates: %v", err)
	}
	t.Run("the old link is keyed from its url", func(t *testing.T) {
		links, err := s.WorkspaceLinks(context.Background(), ws.ID)
		if err != nil {
			t.Fatalf("WorkspaceLinks: %v", err)
		}
		byURL := map[string]*PullRequestKey{}
		for _, l := range links {
			byURL[l.URL] = l.PullRequest
		}
		if got := byURL[oldURL]; got == nil || *got != statePR {
			t.Fatalf("old link's pull request = %v, want %v", got, statePR)
		}
		if got := byURL["https://example.com/doc"]; got != nil {
			t.Fatalf("the doc link names pull request %v, want none", got)
		}
	})
	t.Run("each ended pull request is seeded once, a merge winning", func(t *testing.T) {
		type seeded struct {
			Number int
			State  string
			ReadAt int64
		}
		got, err := sqlrows.ListRows(context.Background(), s.q(context.Background()), `SELECT number, state, read_at FROM pull_request_states ORDER BY number`,
			func(row interface{ Scan(...any) error }) (seeded, error) {
				var r seeded
				err := row.Scan(&r.Number, &r.State, &r.ReadAt)
				return r, err
			})
		if want := []seeded{{7, "merged", 20}, {9, "closed", 5}}; err != nil || !reflect.DeepEqual(got, want) {
			t.Fatalf("seeded = %+v, %v; want %+v", got, err, want)
		}
	})
	t.Run("the rewrite records what it did", func(t *testing.T) {
		rec, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.wsm.migrate"})
		if !ok || rec.Context["links_keyed"] != 1 || rec.Context["states_seeded"] != int64(2) {
			t.Fatalf("record = %+v, %v; want 1 link keyed and 2 states seeded", rec, ok)
		}
	})
}

func TestTheOnePullRequestOwnerStepKeepsTheEarliestOwner(t *testing.T) {
	// Arrange: the index dropped, as before the step, and two owners plus a
	// workspace owning through its link with only a requested subscription.
	s, _ := testStore(t)
	ctx := context.Background()
	first, second, third := testWorkspace(t, s), testWorkspaceNamed(t, s, "other"), testWorkspaceNamed(t, s, "third")
	other := PullRequestKey{Owner: "ChessCom", Repo: "explanation-engine", Number: 43}
	if _, err := s.db().ExecContext(ctx, `DROP INDEX pull_request_subscriptions_one_owner`); err != nil {
		t.Fatal(err)
	}
	insert := func(ws WorkspaceID, pr PullRequestKey, origin string, at int64) {
		t.Helper()
		if _, err := s.db().ExecContext(ctx,
			`INSERT INTO pull_request_subscriptions (subscriber, owner, repo, number, events, origin, subscribed_at, told) VALUES (?, ?, ?, ?, 2, ?, ?, 'a')`,
			ws, pr.Owner, pr.Repo, pr.Number, origin, at); err != nil {
			t.Fatal(err)
		}
	}
	insert(second.ID, prKey, "owned_link", 2)
	insert(first.ID, prKey, "owned_link", 1)
	insert(third.ID, other, "requested", 1)
	if _, err := s.db().ExecContext(ctx, `INSERT INTO workspace_links (workspace_id, url, label, set_seq, shown, owned, pr_owner, pr_repo, pr_number) VALUES (?, ?, 'the pull request', 1, 1, 1, ?, ?, ?)`,
		third.ID, "https://github.com/ChessCom/explanation-engine/pull/43", other.Owner, other.Repo, other.Number); err != nil {
		t.Fatal(err)
	}

	// Act
	_, err := s.db().ExecContext(ctx, onePullRequestOwnerDDL)

	// Assert
	if err != nil {
		t.Fatalf("the step: %v", err)
	}
	if got := scalar[string](t, s, `SELECT group_concat(subscriber) FROM pull_request_subscriptions WHERE origin = 'owned_link' AND number = ?`, prKey.Number); got != string(first.ID) {
		t.Fatalf("owners of %s = %v, want only the earliest, %s", prKey, got, first.ID)
	}
	if got := scalar[string](t, s, `SELECT origin FROM pull_request_subscriptions WHERE subscriber = ?`, second.ID); got != "requested" {
		t.Fatalf("the later owner's subscription = %s, want it demoted to requested", got)
	}
	var origin string
	var events int64
	if err := s.db().QueryRowContext(ctx, `SELECT origin, events FROM pull_request_subscriptions WHERE subscriber = ?`, third.ID).Scan(&origin, &events); err != nil {
		t.Fatal(err)
	}
	if origin != "owned_link" || events != eventsAtTheOwnerStep {
		t.Fatalf("the link owner's subscription = %s %d, want its requested one owned, asking for every event", origin, events)
	}
}

// eventsAtTheOwnerStep is every event declared when the layout-111 step ran,
// the bits its literal spells: the comment the requested subscription asked
// for is one of them.
const eventsAtTheOwnerStep = 126
