package watcherstore

import (
	"context"
	"database/sql"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// THE FIRST BUILD IMPORTS THE DAEMON'S FORMER WATCHER ROWS. Before the
// Watcher was a service of its own, its tables lived in the daemon's state
// file under the same names; the daemon's layout keeps them, add-only, and
// writes them no more. A fresh Watcher file copies every row of them in its
// build's transaction (create.go), so no follow, owed notice, cursor or fired
// trigger is lost across the move.
//
// A SUBSCRIBER'S ROW IS STAMPED WITH ITS CURRENT LIFE. The daemon deleted a
// closed workspace's rows in the transaction that closed it, so every row it
// holds belongs to an open subscriber's current life; a row whose subscriber
// is closed or gone is not imported.

// imported is one table's import: the columns copied, and whether the table's
// rows belong to a subscriber, whose life they are stamped with.
type imported struct {
	table   string
	columns string
	// lifed is true for a table that carries subscriber_life.
	lifed bool
	// subscriberRows is true for a table whose rows name a subscriber, so a
	// row of a closed or unknown one is left behind.
	subscriberRows bool
}

// imports is every table the daemon's file held for the watchers.
var imports = []imported{
	{table: "pull_request_subscriptions", lifed: true, subscriberRows: true, columns: `subscriber, owner, repo, number, events, origin, subscribed_at, told, ended, ended_merge_sha,
	  last_read, failing_since, failure_kind, failure_detail, failure_resets_at`},
	{table: "pull_request_untold_notices", lifed: true, subscriberRows: true, columns: `subscriber, pull_request, turn_id, sentences, pending, status`},
	{table: "pull_request_states", columns: `owner, repo, number, state, read_at`},
	{table: "github_merge_queue_subscriptions", lifed: true, subscriberRows: true, columns: `subscriber, owner, repo, branch, subscribed_at, told,
	  last_read, failing_since, failure_kind, failure_detail, failure_resets_at`},
	{table: "github_merge_queue_untold_notices", lifed: true, subscriberRows: true, columns: `subscriber, merge_queue, turn_id, sentences, pending, status`},
	{table: "github_workflow_run_subscriptions", lifed: true, subscriberRows: true, columns: `subscriber, owner, repo, run_id, subscribed_at,
	  last_read, failing_since, failure_kind, failure_detail, failure_resets_at`},
	{table: "github_workflow_run_untold_notices", lifed: true, subscriberRows: true, columns: `subscriber, workflow_run, turn_id, sentences, pending, status`},
	{table: "slack_thread_subscriptions", lifed: true, subscriberRows: true, columns: `subscriber, channel, thread_ts, thread_url, mode, origin, subscribed_at, source, cursor_seq,
	  cursor_ts, posts_made, failing_since, failure_detail, untold_turn, untold_messages`},
	{table: "slack_thread_pending", subscriberRows: true, columns: `subscriber, channel, thread_ts, ts, author, text, urgent, received_at`},
	{table: "slack_thread_posts", subscriberRows: true, columns: `subscriber, channel, thread_ts, nonce, reserved_at, posted_ts`},
	{table: "slack_reaction_settings", columns: `id, watch_user, repo_id, baselined_at, searched_through`},
	{table: "slack_reaction_bindings", columns: `emoji, thread, mode, one_shot, priority`},
	{table: "slack_reaction_fired", columns: `dispatch_id, channel, ts, emoji, fired_at, baseline`},
}

// importDaemonRows copies every row of the daemon's former watcher tables
// into the fresh file, inside the build's transaction, and answers each
// table's count. A table the daemon's file does not hold (a file built by a
// layout that never had it) imports nothing.
func importDaemonRows(ctx context.Context, tx *sql.Tx) (dlog.Context, error) {
	counts := dlog.Context{}
	for _, im := range imports {
		var present int
		if err := tx.QueryRowContext(ctx, `SELECT count(*) FROM daemon.sqlite_master WHERE type = 'table' AND name = ?`, im.table).Scan(&present); err != nil {
			return nil, fmt.Errorf("watcherstore: probe the daemon's %s: %w", im.table, err)
		}
		if present == 0 {
			counts[im.table] = 0
			continue
		}
		into, from, where := im.columns, im.columns, ""
		if im.lifed {
			into += `, subscriber_life`
			from += `, (SELECT w.life FROM daemon.workspaces AS w WHERE w.id = d.subscriber)`
		}
		if im.subscriberRows {
			where = ` WHERE EXISTS (SELECT 1 FROM daemon.workspaces AS w WHERE w.id = d.subscriber AND w.closed = 0)`
		}
		res, err := tx.ExecContext(ctx, `INSERT INTO main.`+im.table+` (`+into+`) SELECT `+from+` FROM daemon.`+im.table+` AS d`+where)
		if err != nil {
			return nil, fmt.Errorf("watcherstore: import the daemon's %s: %w", im.table, err)
		}
		n, err := res.RowsAffected()
		if err != nil {
			return nil, err
		}
		counts[im.table] = n
	}
	taken, err := seedFollowedTakesInTx(ctx, tx)
	if err != nil {
		return nil, err
	}
	counts["followed_pull_request_takes"] = taken
	return counts, nil
}

// seedFollowedTakesInTx records as taken every followed-workspace follow the
// daemon already took: the daemon took each one in the transaction that
// followed the workspace or stored the owned link, so every pair standing now
// was taken, including those a follower has since unsubscribed from, which
// must not be subscribed again (follows.go).
func seedFollowedTakesInTx(ctx context.Context, tx *sql.Tx) (int64, error) {
	var present int
	if err := tx.QueryRowContext(ctx, `SELECT count(*) FROM daemon.sqlite_master WHERE type = 'table' AND name = 'workspace_subscriptions'`).Scan(&present); err != nil {
		return 0, fmt.Errorf("watcherstore: probe the daemon's workspace_subscriptions: %w", err)
	}
	if present == 0 {
		return 0, nil
	}
	res, err := tx.ExecContext(ctx, `INSERT OR IGNORE INTO main.followed_pull_request_takes (subscriber, subscriber_life, owner, repo, number, taken_at)
		SELECT f.subscriber, w.life, l.pr_owner, l.pr_repo, l.pr_number, f.subscribed_at FROM daemon.workspace_subscriptions AS f
		JOIN daemon.workspaces AS w ON w.id = f.subscriber AND w.closed = 0
		JOIN daemon.workspace_links AS l ON l.workspace_id = f.followed AND l.owned = 1 AND l.pr_number IS NOT NULL`)
	if err != nil {
		return 0, fmt.Errorf("watcherstore: seed the followed-workspace takes: %w", err)
	}
	return res.RowsAffected()
}
