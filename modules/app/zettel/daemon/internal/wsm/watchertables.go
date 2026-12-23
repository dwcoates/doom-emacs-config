package wsm

import (
	"context"
	"database/sql"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/slacklink"
	"zettel/daemon/internal/watchkeys"
)

// THE WATCHER'S FORMER TABLES (watcherservice.go). Every table below lives in
// the Watcher service's own file now; this layout keeps the ones of the same
// names add-only, as the history a fresh file and every migration still
// create, and no build writes them. The Watcher's first boot imported their
// rows (watcherstore/import.go). What remains here besides is what the daemon
// itself still names: the keys (watchkeys) and a Slack link's subscription,
// read through the attach.

// PullRequestKey names one pull request on github.com (watchkeys).
type PullRequestKey = watchkeys.PullRequestKey

// ParsePullRequestKey reads a key spelled `owner/repo#number` (watchkeys).
func ParsePullRequestKey(text string) (PullRequestKey, error) {
	return watchkeys.ParsePullRequestKey(text)
}

// PullRequestEnd is how a followed pull request ended (watchkeys).
type PullRequestEnd = watchkeys.PullRequestEnd

// PullRequestState is how a pull request stands on GitHub (watchkeys).
type PullRequestState = watchkeys.PullRequestState

// The states. The zero value is a state never read.
const (
	PullRequestStateDraft  = watchkeys.PullRequestStateDraft
	PullRequestStateOpen   = watchkeys.PullRequestStateOpen
	PullRequestStateMerged = watchkeys.PullRequestStateMerged
	PullRequestStateClosed = watchkeys.PullRequestStateClosed
)

// GithubMergeQueueKey names one repository branch's merge queue on
// github.com (watchkeys).
type GithubMergeQueueKey = watchkeys.GithubMergeQueueKey

// GithubWorkflowRunKey names one GitHub Actions workflow run (watchkeys).
type GithubWorkflowRunKey = watchkeys.GithubWorkflowRunKey

// SlackThreadKey names one Slack thread: its channel and root timestamp
// (watchkeys).
type SlackThreadKey = watchkeys.SlackThreadKey

// SlackThreadMode is what a workspace subscribed to a Slack thread may do in
// it (watchkeys): what a create subscribes its workspace in.
type SlackThreadMode = watchkeys.SlackThreadMode

// The modes.
const (
	SlackThreadModeListen   = watchkeys.SlackThreadModeListen
	SlackThreadModeRespond  = watchkeys.SlackThreadModeRespond
	SlackThreadModeInteract = watchkeys.SlackThreadModeInteract
)

// SlackThreadSubscription is one workspace's subscription to one Slack
// thread, as the daemon reads it through the attach: which thread, and the
// link it was taken through.
type SlackThreadSubscription struct {
	Subscriber WorkspaceID
	Thread     SlackThreadKey
	URL        string
}

// FindSlackThreadSubscription answers the subscription of SUBS that follows
// the thread THREAD names (watchkeys.SlackThreadNamed, the one rule the
// Watcher's verbs find a subscription by too).
func FindSlackThreadSubscription(subs []SlackThreadSubscription, thread slacklink.Thread) (SlackThreadSubscription, bool) {
	for _, sub := range subs {
		if watchkeys.SlackThreadNamed(sub.Thread, sub.URL, thread) {
			return sub, true
		}
	}
	return SlackThreadSubscription{}, false
}

// pullRequestsDDL is the layout-96 addition: the subscriptions, their owed
// notices, the pull request each link names (a link's ownership is layout
// 92's, linkOwnershipDDL), and the failure of each repository's main sync
// last told (mainsync.go). The
// fresh-file schema appends this same text (schema.go), so a migrated file
// and a created one cannot differ.
const pullRequestsDDL = `
CREATE TABLE pull_request_subscriptions (
  subscriber        TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  owner             TEXT NOT NULL,
  repo              TEXT NOT NULL,
  number            INTEGER NOT NULL,
  events            INTEGER NOT NULL,
  origin            TEXT NOT NULL,
  subscribed_at     INTEGER NOT NULL,
  told              TEXT NOT NULL,
  ended             TEXT,
  ended_merge_sha   TEXT,
  last_read         INTEGER,
  failing_since     INTEGER,
  failure_kind      TEXT,
  failure_detail    TEXT,
  failure_resets_at INTEGER,
  PRIMARY KEY (subscriber, owner, repo, number)
);
CREATE TABLE pull_request_untold_notices (
  subscriber   TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  pull_request TEXT NOT NULL,
  turn_id      TEXT NOT NULL,
  sentences    TEXT NOT NULL,
  pending      TEXT NOT NULL DEFAULT '[]',
  status       TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (subscriber, pull_request)
);
CREATE TABLE main_sync_notices (
  repo_id      TEXT PRIMARY KEY REFERENCES repositories(id) ON DELETE CASCADE,
  upstream_sha TEXT NOT NULL,
  cause        TEXT NOT NULL,
  told_at      INTEGER NOT NULL
);
ALTER TABLE workspace_links ADD COLUMN pr_owner TEXT;
ALTER TABLE workspace_links ADD COLUMN pr_repo TEXT;
ALTER TABLE workspace_links ADD COLUMN pr_number INTEGER;
`

// githubMergeQueuesDDL is the layout-104 addition: the subscriptions and
// their owed notices. The fresh-file schema appends this same text
// (schema.go), so a migrated file and a created one cannot differ.
const githubMergeQueuesDDL = `
CREATE TABLE github_merge_queue_subscriptions (
  subscriber        TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  owner             TEXT NOT NULL,
  repo              TEXT NOT NULL,
  branch            TEXT NOT NULL,
  subscribed_at     INTEGER NOT NULL,
  told              TEXT NOT NULL,
  last_read         INTEGER,
  failing_since     INTEGER,
  failure_kind      TEXT,
  failure_detail    TEXT,
  failure_resets_at INTEGER,
  PRIMARY KEY (subscriber, owner, repo, branch)
);
CREATE TABLE github_merge_queue_untold_notices (
  subscriber   TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  merge_queue  TEXT NOT NULL,
  turn_id      TEXT NOT NULL,
  sentences    TEXT NOT NULL,
  pending      TEXT NOT NULL DEFAULT '[]',
  status       TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (subscriber, merge_queue)
);
`

// ownedLinksFollowTheMergeQueueDDL is the layout-105 step: every
// subscription taken for an owned link asks for every event
// (AllPullRequestEvents), which now includes PullRequestEventMergeQueue (bit
// 6, 64), so the ones taken before it gain it. IT IS BREAKING: the previous
// build refuses a row holding an event it does not declare
// (scanPullRequestSubscription), so it must be gone before the step runs.
const ownedLinksFollowTheMergeQueueDDL = `
UPDATE pull_request_subscriptions SET events = events | 64 WHERE origin = 'owned_link';
`

// githubWorkflowRunsDDL is the layout-184 addition: the subscriptions and
// their owed notices. The fresh-file schema appends this same text
// (schema.go), so a migrated file and a created one cannot differ.
const githubWorkflowRunsDDL = `
CREATE TABLE github_workflow_run_subscriptions (
  subscriber        TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  owner             TEXT NOT NULL,
  repo              TEXT NOT NULL,
  run_id            INTEGER NOT NULL,
  subscribed_at     INTEGER NOT NULL,
  last_read         INTEGER,
  failing_since     INTEGER,
  failure_kind      TEXT,
  failure_detail    TEXT,
  failure_resets_at INTEGER,
  PRIMARY KEY (subscriber, owner, repo, run_id)
);
CREATE TABLE github_workflow_run_untold_notices (
  subscriber    TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  workflow_run  TEXT NOT NULL,
  turn_id       TEXT NOT NULL,
  sentences     TEXT NOT NULL,
  pending       TEXT NOT NULL DEFAULT '[]',
  status        TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (subscriber, workflow_run)
);
`

// slackThreadsDDL is the layout-195 addition: the thread subscriptions and
// their pending messages and post nonces, and the reaction initiator's
// settings, bindings and fired ledger (slackreactions.go). The fresh-file
// schema appends this same text (schema.go), so a migrated file and a created
// one cannot differ. IT IS ADDITIVE: six new tables the previous build never
// names.
const slackThreadsDDL = `
CREATE TABLE slack_thread_subscriptions (
  subscriber      TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  channel         TEXT NOT NULL,
  thread_ts       TEXT NOT NULL,
  thread_url      TEXT NOT NULL,
  mode            TEXT NOT NULL,
  origin          TEXT NOT NULL,
  subscribed_at   INTEGER NOT NULL,
  cursor_seq      INTEGER NOT NULL,
  posts_made      INTEGER NOT NULL DEFAULT 0,
  failing_since   INTEGER,
  failure_detail  TEXT,
  untold_turn     TEXT NOT NULL DEFAULT '',
  untold_messages TEXT NOT NULL DEFAULT '[]',
  PRIMARY KEY (subscriber, channel, thread_ts)
);
CREATE TABLE slack_thread_pending (
  subscriber  TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  channel     TEXT NOT NULL,
  thread_ts   TEXT NOT NULL,
  ts          TEXT NOT NULL,
  author      TEXT NOT NULL,
  text        TEXT NOT NULL,
  urgent      INTEGER NOT NULL,
  received_at INTEGER NOT NULL,
  PRIMARY KEY (subscriber, channel, thread_ts, ts)
);
CREATE TABLE slack_thread_posts (
  subscriber TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  channel    TEXT NOT NULL,
  thread_ts  TEXT NOT NULL,
  nonce      TEXT NOT NULL,
  reserved_at INTEGER NOT NULL,
  posted_ts  TEXT,
  PRIMARY KEY (subscriber, channel, thread_ts, nonce)
);
CREATE TABLE slack_reaction_settings (
  id           INTEGER PRIMARY KEY CHECK (id = 1),
  watch_user   TEXT,
  repo_id      TEXT REFERENCES repositories(id) ON DELETE SET NULL,
  baselined_at INTEGER
);
CREATE TABLE slack_reaction_bindings (
  emoji    TEXT PRIMARY KEY,
  thread   TEXT NOT NULL,
  mode     TEXT NOT NULL DEFAULT '',
  one_shot INTEGER NOT NULL,
  priority INTEGER
);
CREATE TABLE slack_reaction_fired (
  dispatch_id TEXT PRIMARY KEY,
  channel     TEXT NOT NULL,
  ts          TEXT NOT NULL,
  emoji       TEXT NOT NULL,
  fired_at    INTEGER NOT NULL,
  baseline    INTEGER NOT NULL
);
`

// slackThreadPollDDL is the layout-208 addition: how a subscription's thread
// is followed (SlackThreadSource), and the cursor of one followed by polling
// it. Every row before was followed on its channel's echo pipe. IT IS
// ADDITIVE: two defaulted columns the previous build never names.
const slackThreadPollDDL = `
ALTER TABLE slack_thread_subscriptions ADD COLUMN source TEXT NOT NULL DEFAULT 'echo_pipe';
ALTER TABLE slack_thread_subscriptions ADD COLUMN cursor_ts TEXT NOT NULL DEFAULT '';
`

// slackReactionSearchedThroughDDL is the layout-213 addition: where the
// reaction initiator's next search of the watch user's messages reads on
// from (SlackReactionSettings.SearchedThrough). IT IS ADDITIVE: a new
// nullable column the previous build never names.
const slackReactionSearchedThroughDDL = `
ALTER TABLE slack_reaction_settings ADD COLUMN searched_through INTEGER;
`

// pullRequestStatesDDL is the layout-176 addition: the state of each linked
// pull request. IT IS ADDITIVE: one new table the previous build never names.
// The step's rewrite (backfillPullRequestStates) fills the link columns and
// seeds the states the store already knows.
const pullRequestStatesDDL = `
CREATE TABLE pull_request_states (
  owner   TEXT NOT NULL,
  repo    TEXT NOT NULL,
  number  INTEGER NOT NULL,
  state   TEXT NOT NULL CHECK (state IN ('draft', 'open', 'merged', 'closed')),
  read_at INTEGER NOT NULL,
  PRIMARY KEY (owner, repo, number)
);
`

// backfillPullRequestStates is the layout-176 rewrite. Every link stored
// before links recorded the pull request their url names has it filled from
// its url (pullrefs.ParseURL), so the watcher reads its state like any other
// link's; and every pull request a subscription saw merge or close is seeded
// with that end, the latest read the store already holds.
func backfillPullRequestStates(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	rows, err := tx.QueryContext(ctx, `SELECT rowid, url FROM workspace_links WHERE pr_number IS NULL`)
	if err != nil {
		return err
	}
	type unkeyed struct {
		rowid int64
		url   string
	}
	var links []unkeyed
	for rows.Next() {
		var l unkeyed
		if err := rows.Scan(&l.rowid, &l.url); err != nil {
			rows.Close()
			return err
		}
		links = append(links, l)
	}
	rows.Close()
	if err := rows.Err(); err != nil {
		return err
	}
	keyed := 0
	for _, l := range links {
		owner, repo, number, ok := pullrefs.ParseURL(l.url)
		if !ok {
			continue
		}
		if _, err := tx.ExecContext(ctx, `UPDATE workspace_links SET pr_owner = ?, pr_repo = ?, pr_number = ? WHERE rowid = ?`,
			owner, repo, number, l.rowid); err != nil {
			return err
		}
		keyed++
	}
	// A pull request two subscriptions saw end is merged when either saw it
	// merge: 'merged' sorts after 'closed', and a merge is final.
	res, err := tx.ExecContext(ctx, `INSERT INTO pull_request_states (owner, repo, number, state, read_at)
		SELECT owner, repo, number, MAX(ended), MAX(COALESCE(last_read, subscribed_at))
		FROM pull_request_subscriptions WHERE ended IS NOT NULL GROUP BY owner, repo, number`)
	if err != nil {
		return err
	}
	seeded, err := res.RowsAffected()
	if err != nil {
		return err
	}
	log.Info("daemon.wsm.migrate", "keyed the links stored before links recorded their pull request, and seeded the ended pull requests' states",
		dlog.Context{"links_keyed": keyed, "states_seeded": seeded})
	return nil
}
