package watcherstore

import (
	"context"
	"database/sql"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// THE DERIVED FOLLOWS (watcher.v1.ReconcileFollows). Two kinds of
// pull-request subscription are no caller's request but a consequence of the
// daemon's own records, which the Watcher reads through its attach:
//
//   - THE OWNED FOLLOW. A pull request a workspace owns (the daemon's
//     `pull_request_owners`, one owner per pull request) is followed by its
//     owner for every event (PullRequestOriginOwnedLink): taken anchored at
//     the next read, or made of the requested follow the owner already held.
//     It ends when the ownership does.
//   - THE FOLLOWED-WORKSPACE FOLLOW. A workspace that follows another
//     (`workspace_subscriptions`) follows the merge of every pull request the
//     followed one owns and still follows open
//     (PullRequestOriginFollowedWorkspace), ONCE: the take is recorded
//     (`followed_pull_request_takes`), so a follower that unsubscribes is not
//     subscribed again.
//
// THE RECONCILE READS THE TABLES, NEVER A WAKE: the daemon's write commits
// the ownership, and the next reconcile (every owned tick, and at once on the
// daemon's ReconcileFollows) derives the follows from it, each in one
// transaction of this file. A lost wake delays a follow; it never loses one.

// FollowsReconciled is what one reconcile changed.
type FollowsReconciled struct {
	// Owned are the owned follows taken or promoted, each (subscriber, pull
	// request).
	Owned []FollowChange
	// Ended are the owned follows ended because their ownership ended.
	Ended []FollowChange
	// Followed are the followed-workspace follows taken.
	Followed []FollowChange
}

// FollowChange is one subscriber's follow of one pull request.
type FollowChange struct {
	Subscriber  WorkspaceID
	PullRequest PullRequestKey
}

// ReconcileFollows derives the owned and followed-workspace follows from the
// daemon's tables at NOW, in one transaction, after deleting the dead rows
// whose keys a derived follow may need. An owned follow it takes starts from
// OWNEDTOLD, the poller's snapshot that its first read anchors on
// (prwatch.AnchorOnReadTold), so nothing already on the pull request is told
// and taking it never waits on GitHub.
func (s *Store) ReconcileFollows(ctx context.Context, now time.Time, ownedTold string) (FollowsReconciled, error) {
	const op = "watcher.store.reconcile_follows"
	var out FollowsReconciled
	err := s.write(ctx, op, nil, func(ctx context.Context, tx *sql.Tx) error {
		out = FollowsReconciled{}
		if _, err := sweepDeadInTx(ctx, tx); err != nil {
			return err
		}
		var err error
		if out.Ended, err = endUnownedInTx(ctx, tx); err != nil {
			return err
		}
		if out.Owned, err = takeOwnedInTx(ctx, tx, now, ownedTold); err != nil {
			return err
		}
		out.Followed, err = takeFollowedInTx(ctx, tx, now)
		return err
	})
	if err != nil {
		return FollowsReconciled{}, err
	}
	for _, c := range out.Owned {
		s.log.Info(op, "the owner of a pull request follows it for every event", dlog.Context{"subscriber": string(c.Subscriber), "pull_request": c.PullRequest.String()})
	}
	for _, c := range out.Ended {
		s.log.Info(op, "a workspace no longer owns a pull request, so its owned follow ended", dlog.Context{"subscriber": string(c.Subscriber), "pull_request": c.PullRequest.String()})
	}
	for _, c := range out.Followed {
		s.log.Info(op, "subscribed a follower to the merge of a pull request its followed workspace owns",
			dlog.Context{"subscriber": string(c.Subscriber), "pull_request": c.PullRequest.String(), "events": followedPullRequestEvents().String()})
	}
	return out, nil
}

// followedPullRequestEvents is what a followed-workspace follow asks for: the
// merge alone.
func followedPullRequestEvents() PullRequestEvents {
	return NewPullRequestEvents(PullRequestEventMerged)
}

func scanFollowChange(row interface{ Scan(...any) error }) (FollowChange, error) {
	var c FollowChange
	err := row.Scan(&c.Subscriber, &c.PullRequest.Owner, &c.PullRequest.Repo, &c.PullRequest.Number)
	return c, err
}

// endUnownedInTx deletes every live owned follow whose subscriber no longer
// owns its pull request.
func endUnownedInTx(ctx context.Context, tx *sql.Tx) ([]FollowChange, error) {
	const unowned = `origin = 'owned_link' AND NOT EXISTS (SELECT 1 FROM daemon.pull_request_owners AS o
		WHERE o.workspace_id = s.subscriber AND o.owner = s.owner AND o.repo = s.repo AND o.number = s.number)`
	ended, err := sqlrows.ListRows(ctx, tx, `SELECT subscriber, owner, repo, number FROM live_pull_request_subscriptions AS s WHERE `+unowned+`
		ORDER BY subscriber, owner, repo, number`, scanFollowChange)
	if err != nil {
		return nil, err
	}
	for _, c := range ended {
		if _, err := deletePullRequestSubscription(ctx, tx, c.Subscriber, c.PullRequest, PullRequestOriginOwnedLink); err != nil {
			return nil, err
		}
	}
	return ended, nil
}

// takeOwnedInTx gives every open owner its owned follow: the requested or
// followed-workspace follow it holds becomes the owned one, asking for every
// event, and an owner holding none takes one, anchored at its next read.
func takeOwnedInTx(ctx context.Context, tx *sql.Tx, now time.Time, told string) ([]FollowChange, error) {
	owed, err := sqlrows.ListRows(ctx, tx, `SELECT o.workspace_id, o.owner, o.repo, o.number FROM daemon.pull_request_owners AS o
		JOIN daemon.workspaces AS w ON w.id = o.workspace_id AND w.closed = 0
		WHERE NOT EXISTS (SELECT 1 FROM live_pull_request_subscriptions AS s
			WHERE s.subscriber = o.workspace_id AND s.owner = o.owner AND s.repo = o.repo AND s.number = o.number AND s.origin = 'owned_link')
		ORDER BY o.workspace_id, o.owner, o.repo, o.number`, scanFollowChange)
	if err != nil {
		return nil, err
	}
	all := int64(AllPullRequestEvents())
	for _, c := range owed {
		life, err := currentLifeInTx(ctx, tx, c.Subscriber)
		if err != nil {
			return nil, err
		}
		res, err := tx.ExecContext(ctx, `UPDATE main.pull_request_subscriptions SET origin = 'owned_link', events = events | ?
			WHERE subscriber = ? AND subscriber_life = ? AND owner = ? AND repo = ? AND number = ?`,
			all, c.Subscriber, life, c.PullRequest.Owner, c.PullRequest.Repo, c.PullRequest.Number)
		if err != nil {
			return nil, err
		}
		if promoted, err := sqlrows.TouchedRow(res); err != nil || promoted {
			if err != nil {
				return nil, err
			}
			continue
		}
		if _, err := insertPullRequestSubscriptionIfAbsentInTx(ctx, tx, PullRequestSubscription{Subscriber: c.Subscriber, Life: life, PullRequest: c.PullRequest,
			Events: AllPullRequestEvents(), Origin: PullRequestOriginOwnedLink, SubscribedAt: now, Told: told}); err != nil {
			return nil, fmt.Errorf("take %s's owned follow of %s: %w", c.Subscriber, c.PullRequest, err)
		}
	}
	return owed, nil
}

// takeFollowedInTx subscribes every open follower, once, to the merge of each
// pull request its followed workspace owns and still follows open.
func takeFollowedInTx(ctx context.Context, tx *sql.Tx, now time.Time) ([]FollowChange, error) {
	owed, err := sqlrows.ListRows(ctx, tx, `SELECT f.subscriber, o.owner, o.repo, o.number FROM daemon.workspace_subscriptions AS f
		JOIN daemon.workspaces AS w ON w.id = f.subscriber AND w.closed = 0
		JOIN daemon.pull_request_owners AS o ON o.workspace_id = f.followed
		JOIN live_pull_request_subscriptions AS p ON p.subscriber = o.workspace_id AND p.owner = o.owner AND p.repo = o.repo AND p.number = o.number
			AND p.origin = 'owned_link' AND p.ended IS NULL
		WHERE NOT EXISTS (SELECT 1 FROM live_followed_pull_request_takes AS t
			WHERE t.subscriber = f.subscriber AND t.owner = o.owner AND t.repo = o.repo AND t.number = o.number)
		ORDER BY f.subscriber, o.owner, o.repo, o.number`, scanFollowChange)
	if err != nil {
		return nil, err
	}
	var taken []FollowChange
	for _, c := range owed {
		life, err := currentLifeInTx(ctx, tx, c.Subscriber)
		if err != nil {
			return nil, err
		}
		if err := dropDeadInTx(ctx, tx, "followed_pull_request_takes", c.Subscriber, life, `owner = ? AND repo = ? AND number = ?`,
			c.PullRequest.Owner, c.PullRequest.Repo, c.PullRequest.Number); err != nil {
			return nil, err
		}
		if _, err := tx.ExecContext(ctx, `INSERT INTO main.followed_pull_request_takes (subscriber, subscriber_life, owner, repo, number, taken_at) VALUES (?, ?, ?, ?, ?, ?)`,
			c.Subscriber, life, c.PullRequest.Owner, c.PullRequest.Repo, c.PullRequest.Number, sqlrows.Nanos(now)); err != nil {
			return nil, err
		}
		inserted, err := insertPullRequestSubscriptionIfAbsentInTx(ctx, tx, PullRequestSubscription{Subscriber: c.Subscriber, Life: life, PullRequest: c.PullRequest,
			Events: followedPullRequestEvents(), Origin: PullRequestOriginFollowedWorkspace, SubscribedAt: now})
		if err != nil {
			return nil, err
		}
		if inserted {
			taken = append(taken, c)
		}
	}
	return taken, nil
}
