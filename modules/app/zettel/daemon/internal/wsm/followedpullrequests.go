package wsm

import (
	"context"
	"database/sql"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// This file is how a FOLLOWER LEARNS ITS FOLLOWED WORKSPACE'S PULL REQUESTS:
// a workspace that subscribes to another (SubscribeWorkspace) holds a
// reference link to each pull request the followed workspace owns, and the
// Watcher follows each one's merge for it (watcherstore/follows.go, the
// followed-workspace follow derived from `workspace_subscriptions` and
// `pull_request_owners`). It is told the merge, and the end every
// subscription is told, never the queue, the checks or the comments on the
// way there (owner request, 2026-11-24).
//
// THE LINK IS TAKEN IN THE WRITE THAT MAKES IT DUE, from either side: the
// subscription to the workspace taken while the workspace owns the pull
// request (SubscribeWorkspace), or the pull request stored as an owned link
// while the workspace is followed (SetWorkspaceLink). Both writes are one
// transaction each, so no ordering of the two can leave a follower without
// its link, and the Watcher's next reconcile follows the merge.
//
// A follower's own hold on the pull request is never changed: a link it
// already holds to the url keeps its label and ownership. A pull request the
// followed workspace's own follow already saw end is not linked, since its
// merge was already told or never comes.

// FollowedPullRequest is one pull request a follower was given a link to.
type FollowedPullRequest struct {
	Subscriber  WorkspaceID
	PullRequest PullRequestKey
}

// followOwnedPullRequestsInTx gives SUBSCRIBER a reference link to each pull
// request FOLLOWED owns (only ONLY's, when set) whose follow has not ended,
// answering each one it newly linked.
func followOwnedPullRequestsInTx(ctx context.Context, tx *sql.Tx, subscriber, followed WorkspaceID, only *PullRequestKey) ([]FollowedPullRequest, error) {
	query := `SELECT l.url, l.label, l.pr_owner, l.pr_repo, l.pr_number
		FROM workspace_links AS l
		LEFT JOIN watcher_pull_request_follows AS p ON p.subscriber = l.workspace_id AND p.owner = l.pr_owner AND p.repo = l.pr_repo AND p.number = l.pr_number
		WHERE l.workspace_id = ? AND l.owned = 1 AND l.pr_number IS NOT NULL AND p.ended IS NULL`
	args := []any{followed}
	if only != nil {
		query += ` AND l.pr_owner = ? AND l.pr_repo = ? AND l.pr_number = ?`
		args = append(args, only.Owner, only.Repo, only.Number)
	}
	type owned struct {
		url, label string
		pr         PullRequestKey
	}
	links, err := sqlrows.ListRows(ctx, tx, query+` ORDER BY l.set_seq`, func(row interface{ Scan(...any) error }) (owned, error) {
		var o owned
		err := row.Scan(&o.url, &o.label, &o.pr.Owner, &o.pr.Repo, &o.pr.Number)
		return o, err
	}, args...)
	if err != nil {
		return nil, err
	}
	var out []FollowedPullRequest
	for _, link := range links {
		added, err := addReferenceLinkIfAbsentInTx(ctx, tx, subscriber, link.url, link.label, &link.pr)
		if err != nil {
			return nil, err
		}
		if added {
			out = append(out, FollowedPullRequest{Subscriber: subscriber, PullRequest: link.pr})
		}
	}
	return out, nil
}

// followOwnedPullRequestByFollowersInTx gives every workspace following
// OWNER a reference link to PR, which OWNER now owns.
func followOwnedPullRequestByFollowersInTx(ctx context.Context, tx *sql.Tx, owner WorkspaceID, pr PullRequestKey) ([]FollowedPullRequest, error) {
	followers, err := sqlrows.ListRows(ctx, tx, `SELECT subscriber FROM workspace_subscriptions WHERE followed = ? ORDER BY subscriber`,
		func(row interface{ Scan(...any) error }) (WorkspaceID, error) {
			var id WorkspaceID
			err := row.Scan(&id)
			return id, err
		}, owner)
	if err != nil {
		return nil, err
	}
	var out []FollowedPullRequest
	for _, follower := range followers {
		taken, err := followOwnedPullRequestsInTx(ctx, tx, follower, owner, &pr)
		if err != nil {
			return nil, err
		}
		out = append(out, taken...)
	}
	return out, nil
}

// logFollowedPullRequests records each link a follower was given.
func (s *store) logFollowedPullRequests(op string, taken []FollowedPullRequest) {
	for _, f := range taken {
		s.log.Info(op, "gave a follower a link to a pull request its followed workspace owns; the Watcher follows its merge",
			dlog.Context{"subscriber": string(f.Subscriber), "pull_request": f.PullRequest.String()})
	}
}
