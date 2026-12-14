package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"strings"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// This file is the durable half of WORKSPACE SUBSCRIPTIONS
// (agentrepl.v1.SubscribeWorkspace): which workspace's agent is told which of
// another workspace's lifecycle edges. DURABLE for the reason a merge queue
// subscription is: a landing in the daemon's own checkout restarts the
// daemon, and a subscription a restart dropped would end at the very change
// it exists to report.
//
// A SUBSCRIPTION ENDS STRUCTURALLY: SetClosed deletes the closing
// subscriber's subscriptions in the transaction that marks it closed, and
// forgetting either workspace's row cascades to them, so no close or forget
// path can leave one standing. A closed workspace cannot take one either
// (ErrSubscriberClosed).

// workspaceSubscriptionsDDL is the layout-62 addition: one row per
// subscription, keyed by its subscriber and the workspace it follows, with
// the followed workspace indexed for the edge's lookup. The fresh-file schema
// appends this same text (schema.go), so a migrated file and a created one
// cannot differ.
const workspaceSubscriptionsDDL = `
CREATE TABLE workspace_subscriptions (
  subscriber    TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  followed      TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  events        INTEGER NOT NULL,
  subscribed_at INTEGER NOT NULL,
  PRIMARY KEY (subscriber, followed)
);
CREATE INDEX workspace_subscriptions_followed ON workspace_subscriptions(followed);
`

// WorkspaceEvent is one lifecycle edge a workspace subscription may ask for
// (agentrepl.v1.WorkspaceNoticeEvent). ITS VALUES ARE DURABLE bit positions
// and must not be renumbered.
type WorkspaceEvent int

// The events. The zero value is no event.
const (
	WorkspaceEventTurnStarted WorkspaceEvent = iota + 1
	WorkspaceEventTurnEnded
	WorkspaceEventNeedsInput
	// workspaceEventRetiredLanded keeps the retired landed event's bit
	// position: no notice says a branch landed, only that its change deployed
	// (WorkspaceEventDeployed). Layout 235 rewrites a stored subscription that
	// held the bit to hold WorkspaceEventDeployed's (retiredlandedevent.go).
	workspaceEventRetiredLanded
	WorkspaceEventFinished
	WorkspaceEventPullRequest
	// WorkspaceEventDeployed is the workspace's change deployed: its merge left
	// the deploy queue with nothing more owed. Where the merge queue lead
	// checks the repository's deploys that is its approval, after any
	// remediations (or the check released as escalated, which says the deploy
	// failed); elsewhere, and for a merge into a parent workspace's branch, it
	// is the landing.
	WorkspaceEventDeployed
	// WorkspaceEventEvicted is the workspace's merge leaving its queue
	// without landing.
	WorkspaceEventEvicted
	// WorkspaceEventColdGated is the workspace's session parking at its cold
	// gate.
	WorkspaceEventColdGated
)

// workspaceEvents is every declared event, in order.
var workspaceEvents = []WorkspaceEvent{
	WorkspaceEventTurnStarted, WorkspaceEventTurnEnded, WorkspaceEventNeedsInput, WorkspaceEventFinished,
	WorkspaceEventPullRequest, WorkspaceEventDeployed, WorkspaceEventEvicted, WorkspaceEventColdGated,
}

// String names the event in log records and in a notice.
func (e WorkspaceEvent) String() string {
	switch e {
	case WorkspaceEventTurnStarted:
		return "turn_started"
	case WorkspaceEventTurnEnded:
		return "turn_ended"
	case WorkspaceEventNeedsInput:
		return "needs_input"
	case workspaceEventRetiredLanded:
		return "retired_landed"
	case WorkspaceEventFinished:
		return "finished"
	case WorkspaceEventPullRequest:
		return "pull_request"
	case WorkspaceEventDeployed:
		return "deployed"
	case WorkspaceEventEvicted:
		return "evicted"
	case WorkspaceEventColdGated:
		return "cold_gated"
	}
	return fmt.Sprintf("WorkspaceEvent(%d)", int(e))
}

// WorkspaceEvents is a set of events, stored as its bits.
type WorkspaceEvents uint32

// NewWorkspaceEvents is the set of EVENTS; a repeat is one member.
func NewWorkspaceEvents(events ...WorkspaceEvent) WorkspaceEvents {
	var set WorkspaceEvents
	for _, e := range events {
		set |= 1 << uint(e)
	}
	return set
}

// AllWorkspaceEvents is every declared event.
func AllWorkspaceEvents() WorkspaceEvents { return NewWorkspaceEvents(workspaceEvents...) }

// LifecycleWorkspaceEvents is the bundle a subscription names `lifecycle` (and
// the one it holds when it names nothing): the outcomes of a workspace's work.
// Turn events and needs_input are NOT in it, because each notice wakes the
// subscriber at the cost of a full read of its context, so a follower that
// wants them asks for them by name. A pull request taken as the workspace's
// own is not an outcome either; it is how a follower finds a pull request to
// follow.
func LifecycleWorkspaceEvents() WorkspaceEvents {
	return NewWorkspaceEvents(WorkspaceEventFinished, WorkspaceEventDeployed, WorkspaceEventEvicted, WorkspaceEventColdGated)
}

// Members are the set's events, in declared order.
func (s WorkspaceEvents) Members() []WorkspaceEvent {
	var out []WorkspaceEvent
	for _, e := range workspaceEvents {
		if s.Has(e) {
			out = append(out, e)
		}
	}
	return out
}

// Has reports whether E is a member.
func (s WorkspaceEvents) Has(e WorkspaceEvent) bool { return s&(1<<uint(e)) != 0 }

// Valid reports whether the set is non-empty and holds only declared events.
func (s WorkspaceEvents) Valid() bool {
	return s != 0 && s&^AllWorkspaceEvents() == 0
}

// String names the members in order, comma-separated.
func (s WorkspaceEvents) String() string {
	var names []string
	for _, e := range s.Members() {
		names = append(names, e.String())
	}
	return strings.Join(names, ",")
}

// WorkspaceSubscription is one workspace's subscription to another's edges.
type WorkspaceSubscription struct {
	// Subscriber is the workspace whose agent is told.
	Subscriber WorkspaceID
	// Followed is the workspace whose edges are told.
	Followed WorkspaceID
	// Events are the edges told.
	Events WorkspaceEvents
	// SubscribedAt is when the subscription took its current events, zero
	// for a parent's implicit following that no explicit subscription widens.
	SubscribedAt time.Time
	// ParentFollows marks the subscription as the followed workspace's open
	// parent's implicit following: its one update (ParentFollowedEvents).
	ParentFollows bool
	// QueueLeadFollows marks the subscription as the merge queue lead's
	// implicit following of a member of its space (QueueLeadFollowedEvents).
	QueueLeadFollows bool
}

// parentUpdateDDL is the layout-118 addition: when a child's open parent was
// given the child's one update (ParentFollowedEvents), after which the parent
// follows nothing of it.
const parentUpdateDDL = `
ALTER TABLE workspaces ADD COLUMN parent_updated_at INTEGER;
`

// ParentFollowedEvents are the edges a child's open parent that follows it
// (Workspace.ParentFollows) is told without subscribing
// (agentrepl.v1.WorkspaceRelationship.child): ONE UPDATE, the
// child's conclusion, and nothing after it (owner request, 2026-11-10:
// constant traffic between workspaces is rarely wanted).
//
//   - A one-shot child's conclusion is its DEPLOYED change.
//   - Any other child's is its first TURN END, which carries what the turn
//     concluded. An ask opened mid-turn keeps the turn open, so a child's
//     opening question never spends the update.
//   - Once the update is told (MarkParentUpdated), the parent follows nothing.
//
// A parent that drives the child's work turn by turn subscribes to it
// explicitly, and that subscription replaces this following whole.
func ParentFollowedEvents(oneShot, updated bool) WorkspaceEvents {
	switch {
	case updated:
		return 0
	case oneShot:
		return NewWorkspaceEvents(WorkspaceEventDeployed)
	default:
		return NewWorkspaceEvents(WorkspaceEventTurnEnded)
	}
}

// QueueLeadFollowedEvents are the edges the merge queue's lead is told of a
// member of its space without subscribing (owner rulings B30 and B32): its
// merge's EVICTION alone, every time it is evicted, and nothing else of it.
// The lead created none of its members, so it is told nothing of their turns
// or their landings; an eviction is the queue's own business, since the
// merge waits on it, or on its owner, to be put back in line or discarded.
func QueueLeadFollowedEvents() WorkspaceEvents {
	return NewWorkspaceEvents(WorkspaceEventEvicted)
}

// MarkParentUpdated records that workspace CHILD's open parent was given the
// child's one update at AT (ParentFollowedEvents).
func (s *store) MarkParentUpdated(ctx context.Context, child WorkspaceID, at time.Time) error {
	return s.setWorkspaceColumns(ctx, "daemon.wsm.mark_parent_updated", child, dlog.Context{"at": at},
		workspaceColumn{name: "parent_updated_at", value: sqlrows.Nanos(at)})
}

// ErrUnknownFollowed is a subscription refused because the workspace it
// follows is not registered.
var ErrUnknownFollowed = errors.New("wsm: the followed workspace is not registered")

// SubscribeWorkspace records SUB, replacing the events of the subscription
// its subscriber already holds to the same workspace, and answers whether it
// replaced one. Both workspaces' rows are checked in the same transaction, so
// a close or a forget cannot slip between the check and the write: an
// unregistered subscriber is ErrNotFound, a closed one ErrSubscriberClosed,
// and an unregistered followed workspace ErrUnknownFollowed. In the same
// transaction the subscriber is subscribed to the merge of every pull request
// the followed workspace owns (followedpullrequests.go).
func (s *store) SubscribeWorkspace(ctx context.Context, sub WorkspaceSubscription) (bool, error) {
	const op = "daemon.wsm.subscribe_workspace"
	fields := dlog.Context{"subscriber": string(sub.Subscriber), "followed": string(sub.Followed), "events": sub.Events.String()}
	if !sub.Events.Valid() || sub.Subscriber == sub.Followed {
		err := fmt.Errorf("wsm: workspace subscription of %s to %s: events %b, or a workspace following itself", sub.Subscriber, sub.Followed, uint32(sub.Events))
		s.log.Error(op, "refused a workspace subscription its caller should never have made", withError(fields, err))
		return false, err
	}
	var (
		replaced    bool
		followedPRs []FollowedPullRequest
	)
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var closed bool
		err := tx.QueryRowContext(ctx, `SELECT closed FROM workspaces WHERE id = ?`, sub.Subscriber).Scan(&closed)
		switch {
		case errors.Is(err, sql.ErrNoRows):
			return fmt.Errorf("wsm: workspace subscription of %s: %w", sub.Subscriber, ErrNotFound)
		case err != nil:
			return err
		case closed:
			return ErrSubscriberClosed
		}
		var followed int
		if err := tx.QueryRowContext(ctx, `SELECT COUNT(*) FROM workspaces WHERE id = ?`, sub.Followed).Scan(&followed); err != nil {
			return err
		}
		if followed == 0 {
			return ErrUnknownFollowed
		}
		var held int
		if err := tx.QueryRowContext(ctx, `SELECT COUNT(*) FROM workspace_subscriptions WHERE subscriber = ? AND followed = ?`,
			sub.Subscriber, sub.Followed).Scan(&held); err != nil {
			return err
		}
		replaced = held > 0
		_, err = tx.ExecContext(ctx,
			`INSERT INTO workspace_subscriptions (subscriber, followed, events, subscribed_at) VALUES (?, ?, ?, ?)
			 ON CONFLICT(subscriber, followed) DO UPDATE SET events = excluded.events, subscribed_at = excluded.subscribed_at`,
			sub.Subscriber, sub.Followed, int64(sub.Events), sqlrows.Nanos(sub.SubscribedAt))
		if err != nil {
			return err
		}
		followedPRs, err = followOwnedPullRequestsInTx(ctx, tx, sub.Subscriber, sub.Followed, nil)
		return err
	})
	if err == nil {
		s.logFollowedPullRequests(op, followedPRs)
	}
	return replaced, err
}

// UnsubscribeWorkspace ends SUBSCRIBER's subscription to FOLLOWED, and
// answers whether one stood.
func (s *store) UnsubscribeWorkspace(ctx context.Context, subscriber, followed WorkspaceID) (bool, error) {
	const op = "daemon.wsm.unsubscribe_workspace"
	fields := dlog.Context{"subscriber": string(subscriber), "followed": string(followed)}
	var ended bool
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `DELETE FROM workspace_subscriptions WHERE subscriber = ? AND followed = ?`, subscriber, followed)
		if err != nil {
			return err
		}
		ended, err = sqlrows.TouchedRow(res)
		return err
	})
	return ended, err
}

// WorkspaceSubscriptions loads every stored subscription, all-or-nothing,
// ordered by subscriber and followed. A child's implicit parent following is
// never stored, so it is not among them. A row whose events are undeclared
// refuses the whole read.
func (s *store) WorkspaceSubscriptions(ctx context.Context) ([]WorkspaceSubscription, error) {
	var out []WorkspaceSubscription
	err := s.read(ctx, "daemon.wsm.workspace_subscriptions", dlog.Context{}, func(ctx context.Context) error {
		rows, err := s.q(ctx).QueryContext(ctx,
			`SELECT subscriber, followed, events, subscribed_at FROM workspace_subscriptions ORDER BY subscriber, followed`)
		if err != nil {
			return err
		}
		defer rows.Close()
		var loaded []WorkspaceSubscription
		for rows.Next() {
			var (
				sub    WorkspaceSubscription
				events int64
				at     int64
			)
			if err := rows.Scan(&sub.Subscriber, &sub.Followed, &events, &at); err != nil {
				return err
			}
			sub.Events = WorkspaceEvents(events)
			if !sub.Events.Valid() {
				return fmt.Errorf("wsm: workspace subscription of %s to %s holds undeclared events %b", sub.Subscriber, sub.Followed, events)
			}
			sub.SubscribedAt = sqlrows.FromNanos(at)
			loaded = append(loaded, sub)
		}
		if err := rows.Err(); err != nil {
			return err
		}
		out = loaded
		return nil
	})
	return out, err
}

// WorkspaceSubscribers loads every subscription that follows FOLLOWED, by
// subscriber, all-or-nothing. A row whose events are undeclared refuses the
// whole read: it would otherwise be told events nobody asked for.
//
// A CHILD'S OPEN PARENT IS GIVEN ONE UPDATE WITHOUT A ROW (ParentFollowedEvents). The
// following is read off the child's recorded parent in the same read, never
// stored, so a reparent or a close can never leave a stale follow behind. Only
// a parent that follows the child is given it (Workspace.ParentFollows,
// parentfollows.go): any other child is quiet to its parent unless the parent
// subscribed by hand.
func (s *store) WorkspaceSubscribers(ctx context.Context, followed WorkspaceID) ([]WorkspaceSubscription, error) {
	var out []WorkspaceSubscription
	err := s.read(ctx, "daemon.wsm.workspace_subscribers", dlog.Context{"followed": string(followed)}, func(ctx context.Context) error {
		rows, err := s.q(ctx).QueryContext(ctx,
			`SELECT subscriber, events, subscribed_at FROM workspace_subscriptions WHERE followed = ? ORDER BY subscriber`, followed)
		if err != nil {
			return err
		}
		defer rows.Close()
		var loaded []WorkspaceSubscription
		for rows.Next() {
			var (
				sub    = WorkspaceSubscription{Followed: followed}
				events int64
				at     int64
			)
			if err := rows.Scan(&sub.Subscriber, &events, &at); err != nil {
				return err
			}
			sub.Events = WorkspaceEvents(events)
			if !sub.Events.Valid() {
				return fmt.Errorf("wsm: workspace subscription of %s to %s holds undeclared events %b", sub.Subscriber, followed, events)
			}
			sub.SubscribedAt = sqlrows.FromNanos(at)
			loaded = append(loaded, sub)
		}
		if err := rows.Err(); err != nil {
			return err
		}
		var (
			parent  sql.NullString
			updated sql.NullInt64
			oneShot bool
		)
		// THE PARENT IS THE FAMILY'S (familyParentW): a workspace in its merge
		// queue's space is still followed by the parent it had before it
		// joined.
		err = s.q(ctx).QueryRowContext(ctx, `SELECT parent.id, w.parent_updated_at,
			EXISTS (SELECT 1 FROM creation_jobs WHERE creation_jobs.workspace_id = w.id AND creation_jobs.one_shot = 1)
			FROM workspaces w JOIN workspaces parent ON parent.id = `+familyParentW+`
			WHERE w.id = ? AND `+familyFollowsW+` = 1 AND parent.closed = 0 AND parent.id != w.id`, followed).Scan(&parent, &updated, &oneShot)
		switch {
		case errors.Is(err, sql.ErrNoRows):
		case err != nil:
			return err
		default:
			loaded = withImplicitFollowing(loaded, WorkspaceSubscription{Subscriber: WorkspaceID(parent.String), Followed: followed,
				Events: ParentFollowedEvents(oneShot, updated.Valid), ParentFollows: true})
		}
		// A MEMBER OF A MERGE QUEUE'S SPACE IS FOLLOWED BY THE QUEUE'S OPEN
		// LEAD for its eviction (QueueLeadFollowedEvents).
		var lead sql.NullString
		err = s.q(ctx).QueryRowContext(ctx, `SELECT lead.id FROM workspaces w JOIN workspaces lead ON lead.id = w.parent_id
			WHERE w.id = ? AND w.queue_joined AND lead.leads = 'merge_queue' AND lead.closed = 0`, followed).Scan(&lead)
		switch {
		case errors.Is(err, sql.ErrNoRows):
		case err != nil:
			return err
		default:
			loaded = withImplicitFollowing(loaded, WorkspaceSubscription{Subscriber: WorkspaceID(lead.String), Followed: followed,
				Events: QueueLeadFollowedEvents(), QueueLeadFollows: true})
		}
		out = loaded
		return nil
	})
	return out, err
}

// withImplicitFollowing adds IMPLICIT, a following its subscriber holds
// without a row (a parent's, a merge queue lead's), to SUBS, kept in
// subscriber order. A subscriber that subscribed explicitly follows by its
// subscription alone, continually, and an implicit following of no events (a
// parent whose update is spent) follows nothing.
func withImplicitFollowing(subs []WorkspaceSubscription, implicit WorkspaceSubscription) []WorkspaceSubscription {
	if implicit.Events == 0 {
		return subs
	}
	for i := range subs {
		if subs[i].Subscriber == implicit.Subscriber {
			return subs
		}
	}
	at := 0
	for at < len(subs) && subs[at].Subscriber < implicit.Subscriber {
		at++
	}
	return append(subs[:at], append([]WorkspaceSubscription{implicit}, subs[at:]...)...)
}

// endWorkspaceSubscriptionsInTx deletes every workspace subscription WS holds
// as a subscriber, inside the caller's transaction, answering how many it
// ended. SetClosed calls it in the transaction that marks WS closed.
func endWorkspaceSubscriptionsInTx(ctx context.Context, tx *sql.Tx, ws WorkspaceID) (int64, error) {
	res, err := tx.ExecContext(ctx, `DELETE FROM workspace_subscriptions WHERE subscriber = ?`, ws)
	if err != nil {
		return 0, err
	}
	// A CLOSED WORKSPACE IS TOLD NOTHING MORE, so its untold notices go with
	// its subscriptions (workspacenotices.go).
	if _, err := tx.ExecContext(ctx, `DELETE FROM workspace_untold_notices WHERE subscriber = ?`, ws); err != nil {
		return 0, err
	}
	// Its follows in the Watcher end with its life (watcherservice.go): the
	// closed flag this transaction writes ends every one of them at once. The
	// pull requests it owns are free for another to own.
	if err := disownAllInTx(ctx, tx, ws); err != nil {
		return 0, err
	}
	return res.RowsAffected()
}
