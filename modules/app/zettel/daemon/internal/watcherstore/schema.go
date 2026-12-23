package watcherstore

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// LayoutVersion is this build's layout of the Watcher's file. A file built by
// a later build is refused rather than read wrongly. Every change to it is
// add-only outside a cleanup landing (AGENTS.md, "The `wsm schema version`
// goes up only for a breaking table change"), and a new version brings the
// step that carries an older file to it.
const LayoutVersion = 2

// schemaDDL is the whole layout of a fresh file. Every table that rows of a
// subscriber carries `subscriber_life`, the life the subscriber was open at
// when the row was written (store.go); the daemon owns no table here and no
// table here references one of the daemon's.
const schemaDDL = `
CREATE TABLE layout (
  version INTEGER NOT NULL
);
CREATE TABLE pull_request_subscriptions (
  subscriber        TEXT NOT NULL,
  subscriber_life   INTEGER NOT NULL,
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
CREATE UNIQUE INDEX pull_request_subscriptions_one_owner ON pull_request_subscriptions(owner, repo, number) WHERE origin = 'owned_link';
CREATE TABLE followed_pull_request_takes (
  subscriber      TEXT NOT NULL,
  subscriber_life INTEGER NOT NULL,
  owner           TEXT NOT NULL,
  repo            TEXT NOT NULL,
  number          INTEGER NOT NULL,
  taken_at        INTEGER NOT NULL,
  PRIMARY KEY (subscriber, owner, repo, number)
);
CREATE TABLE pull_request_untold_notices (
  subscriber      TEXT NOT NULL,
  subscriber_life INTEGER NOT NULL,
  pull_request    TEXT NOT NULL,
  turn_id         TEXT NOT NULL,
  sentences       TEXT NOT NULL,
  pending         TEXT NOT NULL DEFAULT '[]',
  status          TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (subscriber, pull_request)
);
CREATE TABLE pull_request_states (
  owner   TEXT NOT NULL,
  repo    TEXT NOT NULL,
  number  INTEGER NOT NULL,
  state   TEXT NOT NULL CHECK (state IN ('draft', 'open', 'merged', 'closed')),
  read_at INTEGER NOT NULL,
  title   TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (owner, repo, number)
);
CREATE TABLE github_merge_queue_subscriptions (
  subscriber        TEXT NOT NULL,
  subscriber_life   INTEGER NOT NULL,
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
  subscriber      TEXT NOT NULL,
  subscriber_life INTEGER NOT NULL,
  merge_queue     TEXT NOT NULL,
  turn_id         TEXT NOT NULL,
  sentences       TEXT NOT NULL,
  pending         TEXT NOT NULL DEFAULT '[]',
  status          TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (subscriber, merge_queue)
);
CREATE TABLE github_workflow_run_subscriptions (
  subscriber        TEXT NOT NULL,
  subscriber_life   INTEGER NOT NULL,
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
  subscriber      TEXT NOT NULL,
  subscriber_life INTEGER NOT NULL,
  workflow_run    TEXT NOT NULL,
  turn_id         TEXT NOT NULL,
  sentences       TEXT NOT NULL,
  pending         TEXT NOT NULL DEFAULT '[]',
  status          TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (subscriber, workflow_run)
);
CREATE TABLE slack_thread_subscriptions (
  subscriber      TEXT NOT NULL,
  subscriber_life INTEGER NOT NULL,
  channel         TEXT NOT NULL,
  thread_ts       TEXT NOT NULL,
  thread_url      TEXT NOT NULL,
  mode            TEXT NOT NULL,
  origin          TEXT NOT NULL,
  subscribed_at   INTEGER NOT NULL,
  source          TEXT NOT NULL,
  cursor_seq      INTEGER NOT NULL,
  cursor_ts       TEXT NOT NULL DEFAULT '',
  posts_made      INTEGER NOT NULL DEFAULT 0,
  failing_since   INTEGER,
  failure_detail  TEXT,
  untold_turn     TEXT NOT NULL DEFAULT '',
  untold_messages TEXT NOT NULL DEFAULT '[]',
  PRIMARY KEY (subscriber, channel, thread_ts)
);
CREATE TABLE slack_thread_pending (
  subscriber  TEXT NOT NULL,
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
  subscriber  TEXT NOT NULL,
  channel     TEXT NOT NULL,
  thread_ts   TEXT NOT NULL,
  nonce       TEXT NOT NULL,
  reserved_at INTEGER NOT NULL,
  posted_ts   TEXT,
  PRIMARY KEY (subscriber, channel, thread_ts, nonce)
);
CREATE TABLE slack_reaction_settings (
  id               INTEGER PRIMARY KEY CHECK (id = 1),
  watch_user       TEXT,
  repo_id          TEXT,
  baselined_at     INTEGER,
  searched_through INTEGER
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

// liveOf is the condition a row of a subscriber's, aliased T, meets while its
// subscriber is open at the row's life.
func liveOf(t string) string {
	return `EXISTS (SELECT 1 FROM daemon.workspaces AS w WHERE w.id = ` + t + `.subscriber AND w.closed = 0 AND w.life = ` + t + `.subscriber_life)`
}

// liveViews are the tables every read goes through, each keeping only its
// live rows. A pending message or a post nonce has no life of its own: it is
// live while its subscription is.
var liveViews = []struct{ view, table string }{
	{"live_pull_request_subscriptions", "pull_request_subscriptions"},
	{"live_pull_request_untold_notices", "pull_request_untold_notices"},
	{"live_github_merge_queue_subscriptions", "github_merge_queue_subscriptions"},
	{"live_github_merge_queue_untold_notices", "github_merge_queue_untold_notices"},
	{"live_github_workflow_run_subscriptions", "github_workflow_run_subscriptions"},
	{"live_github_workflow_run_untold_notices", "github_workflow_run_untold_notices"},
	{"live_slack_thread_subscriptions", "slack_thread_subscriptions"},
	{"live_followed_pull_request_takes", "followed_pull_request_takes"},
}

// liveViewsDDL declares every live view on the connection, as temporary views:
// they read the attached daemon file, which a view of the main file may not.
var liveViewsDDL = func() string {
	out := ""
	for _, v := range liveViews {
		out += `CREATE TEMP VIEW ` + v.view + ` AS SELECT * FROM main.` + v.table + ` AS t WHERE ` + liveOf("t") + `;` + "\n"
	}
	return out
}()

// layoutSteps carries a file from layout N to layout N+1: steps[N-1] is the
// DDL of that step. Every step is add-only, so the previous build reading the
// file after a rollback still finds every column it names.
var layoutSteps = []string{
	// 1 to 2: the title of each linked pull request, which the topbar's link
	// menu draws as the row's text. Empty until the next read of the pull
	// request records it.
	`ALTER TABLE main.pull_request_states ADD COLUMN title TEXT NOT NULL DEFAULT ''`,
}

// checkLayout carries a file of an older layout to this build's, one step at a
// time, and refuses a file of a later one.
func (s *Store) checkLayout(ctx context.Context) error {
	var version int
	if err := s.db.QueryRowContext(ctx, `SELECT version FROM main.layout`).Scan(&version); err != nil {
		return fmt.Errorf("watcherstore: read the layout of %s: %w", s.path, err)
	}
	if version > LayoutVersion || version < 1 {
		return fmt.Errorf("watcherstore: %s is layout %d, and this build reads layout %d", s.path, version, LayoutVersion)
	}
	for ; version < LayoutVersion; version++ {
		tx, err := s.db.BeginTx(ctx, nil)
		if err != nil {
			return fmt.Errorf("watcherstore: begin the step of %s from layout %d: %w", s.path, version, err)
		}
		if _, err := tx.ExecContext(ctx, layoutSteps[version-1]); err != nil {
			tx.Rollback()
			return fmt.Errorf("watcherstore: carry %s from layout %d to %d: %w", s.path, version, version+1, err)
		}
		if _, err := tx.ExecContext(ctx, `UPDATE main.layout SET version = ?`, version+1); err != nil {
			tx.Rollback()
			return fmt.Errorf("watcherstore: stamp %s with layout %d: %w", s.path, version+1, err)
		}
		if err := tx.Commit(); err != nil {
			return fmt.Errorf("watcherstore: commit the step of %s to layout %d: %w", s.path, version+1, err)
		}
		s.log.Info("watcher.store.migrate", "carried the Watcher's state file one layout forward", dlog.Context{"path": s.path, "from": version, "to": version + 1})
	}
	return nil
}
