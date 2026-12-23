package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"net/url"
	"os"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// THE WATCHER'S TABLES ARE ITS OWN (services/AGENTS.md, "An auxiliary service
// is isolated from the daemon"). Every subscription, owed notice, cursor and
// pull-request state lives in the Watcher service's own file (`watcher.db`,
// internal/watcherstore), which this store never writes. The tables of the
// same names this layout still holds (watchertables.go) are add-only history
// the Watcher imported once and no build writes any more.
//
// WHAT THE DAEMON STILL OWNS of the watchers' world is what is about its own
// workspaces and links, written in their own transactions:
//
//   - A WORKSPACE'S LIFE (`workspaces.life`), raised in the transaction that
//     reopens it. Every Watcher row records the life it was taken in and is
//     live only while its subscriber is open at that life, so a close ends
//     every subscription the instant its transaction commits, and a reopened
//     workspace holds none.
//   - A PULL REQUEST'S OWNER (`pull_request_owners`), one per pull request by
//     its key, written in the link's transaction and deleted in the close's.
//     The Watcher derives the owner's follow from it.
//   - THE WATCHER'S CREATES (`service_requests`), each request id stored in
//     the transaction that inserts its workspace, so a repeated request
//     answers the workspace the first one made.
//
// THE DAEMON READS THE WATCHER'S FILE through a read-only attach of each
// connection (watcherViews), for what its own views draw: a linked pull
// request's state, a link's follow standing, a Slack link's subscription.

// watcherServiceDDL is the layout-230 addition. IT IS ADDITIVE: a defaulted
// column and two tables the previous build never names. Its rewrite
// (backfillPullRequestOwners) records the owner of every pull request an
// owned-link subscription names.
const watcherServiceDDL = `
ALTER TABLE workspaces ADD COLUMN life INTEGER NOT NULL DEFAULT 0;
CREATE TABLE pull_request_owners (
  owner        TEXT NOT NULL,
  repo         TEXT NOT NULL,
  number       INTEGER NOT NULL,
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  PRIMARY KEY (owner, repo, number)
);
CREATE INDEX pull_request_owners_by_workspace ON pull_request_owners(workspace_id);
CREATE TABLE service_requests (
  service      TEXT NOT NULL,
  request_id   TEXT NOT NULL,
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  made_at      INTEGER NOT NULL,
  PRIMARY KEY (service, request_id)
);
`

// backfillPullRequestOwners is the layout-230 rewrite: every pull request an
// owned-link subscription names is owned by its subscriber. The index of
// layout 111 admitted one such subscription per pull request, so no two rows
// contend for a key.
func backfillPullRequestOwners(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	res, err := tx.ExecContext(ctx, `INSERT INTO pull_request_owners (owner, repo, number, workspace_id)
		SELECT owner, repo, number, subscriber FROM pull_request_subscriptions WHERE origin = 'owned_link'`)
	if err != nil {
		return err
	}
	n, err := res.RowsAffected()
	if err != nil {
		return err
	}
	log.Info("daemon.wsm.migrate", "recorded the owner of every pull request an owned link follows", dlog.Context{"owners": n})
	return nil
}

// ServiceWatcher names the Watcher's requests in service_requests.
const ServiceWatcher = "watcher"

// WithWatcherFile names the Watcher service's state file, which every
// connection attaches read-only as `watcher` once it exists (watcherViews).
// Unset, the views the daemon draws from read no Watcher rows.
func WithWatcherFile(path string) Option {
	return func(s *store) { s.watcherPath = path }
}

// The views of the Watcher's rows the daemon draws from. Each is a temporary
// view of the connection: over the attached file once it exists, and empty
// before (a fresh machine whose Watcher has not built its file yet).
var watcherViews = []struct {
	name, over, empty string
}{
	{
		name:  "watcher_pull_request_states",
		over:  `SELECT owner, repo, number, state, title FROM watcher.pull_request_states`,
		empty: `SELECT '' AS owner, '' AS repo, 0 AS number, '' AS state, '' AS title WHERE 0`,
	},
	{
		// A link's follow standing: the subscription its workspace holds to
		// the pull request, live at the workspace's current life.
		name: "watcher_pull_request_follows",
		over: `SELECT s.subscriber, s.owner, s.repo, s.number, s.ended, s.ended_merge_sha FROM watcher.pull_request_subscriptions AS s
			WHERE EXISTS (SELECT 1 FROM main.workspaces AS w WHERE w.id = s.subscriber AND w.closed = 0 AND w.life = s.subscriber_life)`,
		empty: `SELECT '' AS subscriber, '' AS owner, '' AS repo, 0 AS number, NULL AS ended, NULL AS ended_merge_sha WHERE 0`,
	},
	{
		name: "watcher_slack_thread_subscriptions",
		over: `SELECT s.subscriber, s.channel, s.thread_ts, s.thread_url FROM watcher.slack_thread_subscriptions AS s
			WHERE EXISTS (SELECT 1 FROM main.workspaces AS w WHERE w.id = s.subscriber AND w.closed = 0 AND w.life = s.subscriber_life)`,
		empty: `SELECT '' AS subscriber, '' AS channel, '' AS thread_ts, '' AS thread_url WHERE 0`,
	},
}

// ensureWatcherViews gives CONN the Watcher's views, attaching the Watcher's
// file first when it exists and is not attached yet. It runs on every
// connection an operation takes, before any transaction (an attach is
// refused inside one); a connection already attached answers at once.
func (s *store) ensureWatcherViews(ctx context.Context, conn *sql.Conn) error {
	var attached, viewed int
	if err := conn.QueryRowContext(ctx, `SELECT
		(SELECT count(*) FROM pragma_database_list WHERE name = 'watcher'),
		(SELECT count(*) FROM temp.sqlite_master WHERE type = 'view' AND name = 'watcher_pull_request_states')`).Scan(&attached, &viewed); err != nil {
		return fmt.Errorf("wsm: read whether the Watcher's state is attached: %w", err)
	}
	if attached == 1 {
		if viewed == 0 {
			return s.createWatcherViews(ctx, conn, true)
		}
		return nil
	}
	present := false
	if s.watcherPath != "" {
		switch _, err := os.Stat(s.watcherPath); {
		case err == nil:
			present = true
		case !errors.Is(err, os.ErrNotExist):
			return fmt.Errorf("wsm: stat the Watcher's state %s: %w", s.watcherPath, err)
		}
	}
	if !present {
		if viewed == 0 {
			if s.watcherPath != "" {
				s.log.Info("daemon.wsm.watcher", "the Watcher's state file is absent; links draw no pull-request state or follow until the Watcher builds it",
					dlog.Context{"path": s.watcherPath})
			}
			return s.createWatcherViews(ctx, conn, false)
		}
		return nil
	}
	uri := (&url.URL{Scheme: "file", Path: s.watcherPath}).String() + "?mode=ro"
	if _, err := conn.ExecContext(ctx, `ATTACH DATABASE ? AS watcher`, uri); err != nil {
		return fmt.Errorf("wsm: attach the Watcher's state %s read-only: %w", s.watcherPath, err)
	}
	return s.createWatcherViews(ctx, conn, true)
}

// createWatcherViews (re)declares every Watcher view on CONN, over the
// attached file when OVER, empty otherwise.
//
// A READ-ONLY HANDLE'S CONNECTION (OpenReadOnly) refuses every write at the
// engine, a TEMP view's declaration with it, so its query_only is lifted for
// the declarations alone and set again before the connection is used: the
// connection is this call's alone until then, and mode=ro still refuses any
// write to the daemon's file or the Watcher's.
func (s *store) createWatcherViews(ctx context.Context, conn *sql.Conn, over bool) (err error) {
	var queryOnly int
	if err := conn.QueryRowContext(ctx, `PRAGMA query_only`).Scan(&queryOnly); err != nil {
		return fmt.Errorf("wsm: read whether the connection is query-only: %w", err)
	}
	if queryOnly == 1 {
		if _, err := conn.ExecContext(ctx, `PRAGMA query_only = 0`); err != nil {
			return fmt.Errorf("wsm: lift query_only to declare the Watcher's views: %w", err)
		}
		defer func() {
			if _, rerr := conn.ExecContext(ctx, `PRAGMA query_only = 1`); rerr != nil {
				err = errors.Join(err, fmt.Errorf("wsm: set query_only again after declaring the Watcher's views: %w", rerr))
			}
		}()
	}
	for _, v := range watcherViews {
		body := v.empty
		if over {
			body = v.over
		}
		if _, err := conn.ExecContext(ctx, `DROP VIEW IF EXISTS temp.`+v.name); err != nil {
			return fmt.Errorf("wsm: drop the view %s: %w", v.name, err)
		}
		if _, err := conn.ExecContext(ctx, `CREATE TEMP VIEW `+v.name+` AS `+body); err != nil {
			return fmt.Errorf("wsm: declare the view %s: %w", v.name, err)
		}
	}
	return nil
}

// LinkFollow is a link's follow standing: the subscription its workspace
// holds to the link's pull request in the Watcher, read through the attach.
type LinkFollow struct {
	// Ended is set once the pull request merged or closed.
	Ended *PullRequestEnd
}

// followsOf reads ID's follow of each pull request through the attached
// Watcher views, keyed by pull request.
func followsOf(ctx context.Context, q sqlrows.Querier, id WorkspaceID) (map[PullRequestKey]LinkFollow, error) {
	type row struct {
		pr     PullRequestKey
		follow LinkFollow
	}
	rows, err := sqlrows.ListRows(ctx, q, `SELECT owner, repo, number, ended, ended_merge_sha FROM watcher_pull_request_follows WHERE subscriber = ?`,
		func(r interface{ Scan(...any) error }) (row, error) {
			var (
				out             row
				ended, mergeSHA sql.NullString
			)
			if err := r.Scan(&out.pr.Owner, &out.pr.Repo, &out.pr.Number, &ended, &mergeSHA); err != nil {
				return out, err
			}
			switch {
			case !ended.Valid:
			case ended.String == "merged":
				out.follow.Ended = &PullRequestEnd{Merged: true, MergeSHA: mergeSHA.String}
			case ended.String == "closed":
				out.follow.Ended = &PullRequestEnd{}
			default:
				return out, fmt.Errorf("wsm: the Watcher's follow of %s by %s holds undeclared end %q", out.pr, id, ended.String)
			}
			return out, nil
		}, id)
	if err != nil {
		return nil, err
	}
	out := make(map[PullRequestKey]LinkFollow, len(rows))
	for _, r := range rows {
		out[r.pr] = r.follow
	}
	return out, nil
}

// slackThreadLinksOf reads the Slack threads ID follows through the attached
// Watcher views.
func slackThreadLinksOf(ctx context.Context, q sqlrows.Querier, id WorkspaceID) ([]SlackThreadSubscription, error) {
	return sqlrows.ListRows(ctx, q, `SELECT channel, thread_ts, thread_url FROM watcher_slack_thread_subscriptions WHERE subscriber = ?`,
		func(r interface{ Scan(...any) error }) (SlackThreadSubscription, error) {
			sub := SlackThreadSubscription{Subscriber: id}
			err := r.Scan(&sub.Thread.Channel, &sub.Thread.ThreadTS, &sub.URL)
			return sub, err
		}, id)
}

// refusePullRequestOwnedElsewhereInTx answers a *PullRequestOwnedElsewhereError
// when an open workspace other than ID owns PR, in the write that would make
// ID its owner. The owners table's key is the backstop: one owner per pull
// request is unrepresentable otherwise.
func refusePullRequestOwnedElsewhereInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, pr PullRequestKey) error {
	var owner WorkspaceID
	err := tx.QueryRowContext(ctx, `SELECT o.workspace_id FROM pull_request_owners AS o JOIN workspaces AS w ON w.id = o.workspace_id
		WHERE o.owner = ? AND o.repo = ? AND o.number = ? AND o.workspace_id != ? AND w.closed = 0`, pr.Owner, pr.Repo, pr.Number, id).Scan(&owner)
	switch {
	case errors.Is(err, sql.ErrNoRows):
		return nil
	case err != nil:
		return err
	}
	var name string
	if err := scanWorkspaceRow(ctx, tx, owner, "name", &name); err != nil {
		return err
	}
	return &PullRequestOwnedElsewhereError{PullRequest: pr, Owner: owner, OwnerName: name}
}

// ownPullRequestInTx records ID as PR's owner, taking it from a closed former
// owner, in the link's transaction.
func ownPullRequestInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, pr PullRequestKey) error {
	if err := refusePullRequestOwnedElsewhereInTx(ctx, tx, id, pr); err != nil {
		return err
	}
	_, err := tx.ExecContext(ctx, `INSERT INTO pull_request_owners (owner, repo, number, workspace_id) VALUES (?, ?, ?, ?)
		ON CONFLICT(owner, repo, number) DO UPDATE SET workspace_id = excluded.workspace_id`, pr.Owner, pr.Repo, pr.Number, id)
	return err
}

// disownPullRequestInTx ends ID's ownership of PR, when it holds it.
func disownPullRequestInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, pr PullRequestKey) error {
	_, err := tx.ExecContext(ctx, `DELETE FROM pull_request_owners WHERE owner = ? AND repo = ? AND number = ? AND workspace_id = ?`,
		pr.Owner, pr.Repo, pr.Number, id)
	return err
}

// disownAllInTx ends every ownership WS holds, in the close's transaction:
// a closed workspace owns no pull request, so another may own it.
func disownAllInTx(ctx context.Context, tx *sql.Tx, ws WorkspaceID) error {
	_, err := tx.ExecContext(ctx, `DELETE FROM pull_request_owners WHERE workspace_id = ?`, ws)
	return err
}

// ServiceRequestWorkspace answers the workspace SERVICE's request REQUEST
// made, false when it made none.
func (s *store) ServiceRequestWorkspace(ctx context.Context, service, request string) (WorkspaceID, bool, error) {
	var (
		ws    WorkspaceID
		found bool
	)
	err := s.read(ctx, "daemon.wsm.service_request_workspace", dlog.Context{"service": service, "request": request}, func(ctx context.Context) error {
		err := s.q(ctx).QueryRowContext(ctx, `SELECT workspace_id FROM service_requests WHERE service = ? AND request_id = ?`, service, request).Scan(&ws)
		switch {
		case errors.Is(err, sql.ErrNoRows):
			return nil
		case err != nil:
			return err
		}
		found = true
		return nil
	})
	return ws, found, err
}

// recordServiceRequestInTx stores REQ as the request that made WS, in the
// transaction that inserts WS; a request already stored fails the insert, so
// two copies of one request never both create.
func recordServiceRequestInTx(ctx context.Context, tx *sql.Tx, req ServiceRequest, ws WorkspaceID) error {
	_, err := tx.ExecContext(ctx, `INSERT INTO service_requests (service, request_id, workspace_id, made_at) VALUES (?, ?, ?, ?)`,
		req.Service, req.ID, ws, sqlrows.Nanos(nowUTC()))
	return err
}

// ServiceRequest is a service's request a create is made for.
type ServiceRequest struct {
	Service string
	ID      string
}

// ClaimServiceRequest records SERVICE's request REQUEST as acted on for WS,
// answering true when this is its first claim and false when an earlier
// copy of the request already claimed it, so the caller acts once.
func (s *store) ClaimServiceRequest(ctx context.Context, service, request string, ws WorkspaceID) (bool, error) {
	var fresh bool
	err := s.write(ctx, "daemon.wsm.claim_service_request", dlog.Context{"service": service, "request": request, "workspace": string(ws)}, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireWorkspaceRow(ctx, tx, ws); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `INSERT INTO service_requests (service, request_id, workspace_id, made_at) VALUES (?, ?, ?, ?)
			ON CONFLICT(service, request_id) DO NOTHING`, service, request, ws, sqlrows.Nanos(nowUTC()))
		if err != nil {
			return err
		}
		fresh, err = sqlrows.TouchedRow(res)
		return err
	})
	return fresh, err
}
