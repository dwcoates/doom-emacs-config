package watcherstore

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
	"zettel/daemon/internal/watchkeys"
)

// This file is the durable STATE OF EVERY LINKED PULL REQUEST: whether each
// GitHub pull request a workspace's link names is a draft, open, merged or
// closed, as the pull-request watcher's latest successful read of it found
// (prwatch). It is one row per pull request, whoever links it, so two
// workspaces linking one pull request draw one state.
//
// The daemon reads it through its read-only attach, for each link's badge.
//
// IT IS APART FROM THE SUBSCRIPTIONS (pullrequests.go). A subscription is a
// workspace told about a pull request's activity; a reference link is told
// nothing, yet its menu row still says how its pull request stands, and an
// owned link's row still does once its subscription ended or was ended.

// PullRequestState is how a pull request stands on GitHub (watchkeys).
type PullRequestState = watchkeys.PullRequestState

// The states. The zero value is a state never read.
const (
	PullRequestStateDraft  = watchkeys.PullRequestStateDraft
	PullRequestStateOpen   = watchkeys.PullRequestStateOpen
	PullRequestStateMerged = watchkeys.PullRequestStateMerged
	PullRequestStateClosed = watchkeys.PullRequestStateClosed
)

// LinkedPullRequests answers every pull request a link of an open workspace
// names whose state can still change: never read, a draft, open, or closed
// (a closed pull request may be reopened). A MERGED PULL REQUEST IS NEVER
// READ AGAIN, since nothing unmerges it. Ordered by key, so each tick reads
// them in one order.
func (s *Store) LinkedPullRequests(ctx context.Context) ([]PullRequestKey, error) {
	var out []PullRequestKey
	err := s.read(ctx, "watcher.store.linked_pull_requests", nil, func(ctx context.Context) error {
		var err error
		out, err = sqlrows.ListRows(ctx, s.q(ctx), `SELECT DISTINCT l.pr_owner, l.pr_repo, l.pr_number FROM daemon.workspace_links AS l
			JOIN daemon.workspaces AS w ON w.id = l.workspace_id
			LEFT JOIN pull_request_states AS p ON p.owner = l.pr_owner AND p.repo = l.pr_repo AND p.number = l.pr_number
			WHERE l.pr_number IS NOT NULL AND w.closed = 0 AND (p.state IS NULL OR p.state <> 'merged')
			ORDER BY l.pr_owner, l.pr_repo, l.pr_number`,
			func(row interface{ Scan(...any) error }) (PullRequestKey, error) {
				var k PullRequestKey
				err := row.Scan(&k.Owner, &k.Repo, &k.Number)
				return k, err
			})
		return err
	})
	return out, err
}

// RecordPullRequestState records that a read of PR made AT found it STATE
// and titled TITLE, and answers every open workspace with a link naming PR
// when the state or the title is new or changed, so each one's menu is drawn
// again; none when both stand as they were. An invalid key or state is a caller's defect.
func (s *Store) RecordPullRequestState(ctx context.Context, pr PullRequestKey, state PullRequestState, title string, at time.Time) ([]WorkspaceID, error) {
	const op = "watcher.store.record_pull_request_state"
	fields := dlog.Context{"pull_request": pr.String(), "state": string(state), "title": title}
	if !pr.Valid() || !state.Valid() {
		err := fmt.Errorf("watcherstore: record the state %q of pull request %s", state, pr)
		s.log.Error(op, "refused a pull request state its caller should never have recorded", dlog.WithCause(fields, err))
		return nil, err
	}
	var changed []WorkspaceID
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var was, wasTitle string
		err := tx.QueryRowContext(ctx, `SELECT state, title FROM pull_request_states WHERE owner = ? AND repo = ? AND number = ?`,
			pr.Owner, pr.Repo, pr.Number).Scan(&was, &wasTitle)
		if err != nil && !errors.Is(err, sql.ErrNoRows) {
			return err
		}
		if _, err := tx.ExecContext(ctx,
			`INSERT INTO pull_request_states (owner, repo, number, state, read_at, title) VALUES (?, ?, ?, ?, ?, ?)
			 ON CONFLICT(owner, repo, number) DO UPDATE SET state = excluded.state, read_at = excluded.read_at, title = excluded.title`,
			pr.Owner, pr.Repo, pr.Number, string(state), sqlrows.Nanos(at), title); err != nil {
			return err
		}
		if was == string(state) && wasTitle == title {
			return nil
		}
		changed, err = sqlrows.ListRows(ctx, tx, `SELECT DISTINCT l.workspace_id FROM daemon.workspace_links AS l
			JOIN daemon.workspaces AS w ON w.id = l.workspace_id
			WHERE l.pr_owner = ? AND l.pr_repo = ? AND l.pr_number = ? AND w.closed = 0 ORDER BY l.workspace_id`,
			func(row interface{ Scan(...any) error }) (WorkspaceID, error) {
				var id WorkspaceID
				err := row.Scan(&id)
				return id, err
			}, pr.Owner, pr.Repo, pr.Number)
		return err
	})
	if err != nil {
		return nil, err
	}
	return changed, nil
}
