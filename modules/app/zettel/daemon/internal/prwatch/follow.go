package prwatch

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"strconv"
	"time"

	"google.golang.org/protobuf/types/known/timestamppb"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghclient"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/watcherstore"
)

// Anchor reads PR as it stands now and answers the subscription a workspace
// takes to it: told everything already there, or ended when the pull request
// already merged or closed. A read that fails answers an UNANCHORED
// subscription (Told empty), whose first successful read tells everything on
// the pull request once, and the failure's error, for the caller to report.
func (w *Watcher) Anchor(ctx context.Context, subscriber ids.WorkspaceID, pr watcherstore.PullRequestKey, events watcherstore.PullRequestEvents, origin watcherstore.PullRequestOrigin) (watcherstore.PullRequestSubscription, *watcherv1.PullRequestStatus, error) {
	sub := watcherstore.PullRequestSubscription{Subscriber: subscriber, PullRequest: pr, Events: events, Origin: origin, SubscribedAt: w.deps.Clock.Now()}
	var queue *queueAsk
	if events.Has(watcherstore.PullRequestEventMergeQueue) {
		queue = w.readQueueFacts(ctx, []watcherstore.PullRequestKey{pr}).ask(pr)
	}
	snap, err := w.readSnapshot(ctx, pr, events.Has(watcherstore.PullRequestEventChecks), queue, newQueueReads(w.gh))
	if err != nil {
		return sub, nil, err
	}
	sub.Told = encodeTold(anchor(snap))
	sub.Ended = endOf(snap.PR)
	return sub, statusProto(snap), nil
}

// AnchorOnReadTold is the told snapshot of a follow the watcher's first
// successful read anchors (told.AnchorOnRead): nothing already on the pull
// request is told, and taking the follow never waits on GitHub (2026-11-10:
// storing an owned link held its caller over 60s while GitHub was
// unreachable). Every owned follow starts from it (watcherstore.ReconcileFollows).
func AnchorOnReadTold() string {
	t, _, _ := decodeTold("")
	t.AnchorOnRead = true
	return encodeTold(t)
}

// FailureProto is a call's error as the contract's GitHub failure.
func FailureProto(err error) *watcherv1.PullRequestGitHubFailure {
	return failureProtoOf(failureOf(err, time.Time{}), err)
}

func failureProtoOf(f watcherstore.PullRequestFailure, err error) *watcherv1.PullRequestGitHubFailure {
	out := &watcherv1.PullRequestGitHubFailure{}
	var gh *ghclient.Failure
	if err != nil && errors.As(err, &gh) && gh.Kind == ghclient.KindRefused {
		out.Cause = &watcherv1.PullRequestGitHubFailure_Refused{Refused: &watcherv1.PullRequestGitHubFailureRefused{HttpStatus: uint32(gh.Status), Message: gh.Message}}
		return out
	}
	switch f.Kind {
	case watcherstore.PullRequestFailureUnauthorized:
		out.Cause = &watcherv1.PullRequestGitHubFailure_Unauthorized{Unauthorized: &watcherv1.PullRequestGitHubFailureUnauthorized{}}
	case watcherstore.PullRequestFailureNotFound:
		out.Cause = &watcherv1.PullRequestGitHubFailure_NotFound{NotFound: &watcherv1.PullRequestGitHubFailureNotFound{}}
	case watcherstore.PullRequestFailureRateLimited:
		out.Cause = &watcherv1.PullRequestGitHubFailure_RateLimited{RateLimited: &watcherv1.PullRequestGitHubFailureRateLimited{ResetsAt: timestamppb.New(f.ResetsAt)}}
	default:
		out.Cause = &watcherv1.PullRequestGitHubFailure_Unreachable{Unreachable: &watcherv1.PullRequestGitHubFailureUnreachable{Detail: f.Detail}}
	}
	return out
}

// SubscriptionProto renders a stored subscription as the contract spells it.
// Its subscriber names the workspace by id; the caller that holds the
// registry fills the directory.
func SubscriptionProto(sub watcherstore.PullRequestSubscription) *watcherv1.PullRequestSubscription {
	out := &watcherv1.PullRequestSubscription{
		Subscriber:  &watcherv1.Workspace{Id: string(sub.Subscriber)},
		PullRequest: RefProto(sub.PullRequest),
		Origin:      &watcherv1.PullRequestSubscriptionOrigin{},
	}
	for _, e := range sub.Events.Members() {
		out.Events = append(out.Events, EventProto(e))
	}
	switch sub.Origin {
	case watcherstore.PullRequestOriginOwnedLink:
		out.Origin.Origin = &watcherv1.PullRequestSubscriptionOrigin_OwnedLink{OwnedLink: &watcherv1.PullRequestSubscriptionOriginOwnedLink{}}
	case watcherstore.PullRequestOriginRequested:
		out.Origin.Origin = &watcherv1.PullRequestSubscriptionOrigin_Requested{Requested: &watcherv1.PullRequestSubscriptionOriginRequested{}}
	case watcherstore.PullRequestOriginFollowedWorkspace:
		out.Origin.Origin = &watcherv1.PullRequestSubscriptionOrigin_FollowedWorkspace{FollowedWorkspace: &watcherv1.PullRequestSubscriptionOriginFollowedWorkspace{}}
	default:
		panic(fmt.Sprintf("prwatch: subscription origin %q has no contract spelling", sub.Origin))
	}
	out.Health = healthProto(sub.LastRead, sub.Failing)
	return out
}

// healthProto is a GitHub subscription's read health as the contract spells
// it: failing while FAILING is set, healthy since LASTREAD otherwise.
func healthProto(lastRead time.Time, failing *watcherstore.PullRequestFailure) *watcherv1.PullRequestSubscriptionHealth {
	if failing != nil {
		return &watcherv1.PullRequestSubscriptionHealth{Health: &watcherv1.PullRequestSubscriptionHealth_Failing{Failing: &watcherv1.PullRequestSubscriptionFailing{
			Since: timestamppb.New(failing.Since), Cause: failureProtoOf(*failing, nil)}}}
	}
	healthy := &watcherv1.PullRequestSubscriptionHealthy{}
	if !lastRead.IsZero() {
		healthy.LastRead = timestamppb.New(lastRead)
	}
	return &watcherv1.PullRequestSubscriptionHealth{Health: &watcherv1.PullRequestSubscriptionHealth_Healthy{Healthy: healthy}}
}

// RefProto is a key as the contract spells it.
func RefProto(pr watcherstore.PullRequestKey) *watcherv1.PullRequestRef {
	return &watcherv1.PullRequestRef{Owner: pr.Owner, Repo: pr.Repo, Number: pr.Number}
}

// KeyOf is a contract ref as the store keys it.
func KeyOf(ref *watcherv1.PullRequestRef) watcherstore.PullRequestKey {
	return watcherstore.PullRequestKey{Owner: ref.GetOwner(), Repo: ref.GetRepo(), Number: ref.GetNumber()}
}

// EventProto is a stored event as the contract spells it.
func EventProto(e watcherstore.PullRequestEvent) watcherv1.PullRequestNoticeEvent {
	switch e {
	case watcherstore.PullRequestEventComment:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_COMMENT
	case watcherstore.PullRequestEventReview:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_REVIEW
	case watcherstore.PullRequestEventReviewComment:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_REVIEW_COMMENT
	case watcherstore.PullRequestEventState:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_STATE
	case watcherstore.PullRequestEventChecks:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_CHECKS
	case watcherstore.PullRequestEventMergeQueue:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_MERGE_QUEUE
	case watcherstore.PullRequestEventMerged:
		return watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_MERGED
	}
	panic(fmt.Sprintf("prwatch: event %d has no contract spelling", int(e)))
}

// EventsOf reads a request's events. The request's validation refused an
// unspecified one, so an event this switch does not know is a contract arm
// added without its mapping, and fails hard.
func EventsOf(events []watcherv1.PullRequestNoticeEvent) watcherstore.PullRequestEvents {
	var out []watcherstore.PullRequestEvent
	for _, e := range events {
		switch e {
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_COMMENT:
			out = append(out, watcherstore.PullRequestEventComment)
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_REVIEW:
			out = append(out, watcherstore.PullRequestEventReview)
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_REVIEW_COMMENT:
			out = append(out, watcherstore.PullRequestEventReviewComment)
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_STATE:
			out = append(out, watcherstore.PullRequestEventState)
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_CHECKS:
			out = append(out, watcherstore.PullRequestEventChecks)
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_MERGE_QUEUE:
			out = append(out, watcherstore.PullRequestEventMergeQueue)
		case watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_MERGED:
			out = append(out, watcherstore.PullRequestEventMerged)
		default:
			panic(fmt.Sprintf("prwatch: notice event %s has no store event", e))
		}
	}
	return watcherstore.NewPullRequestEvents(out...)
}

// ErrUnknownThread is a reply naming no line comment of the pull request.
var ErrUnknownThread = errors.New("prwatch: the reply names no line comment of the pull request")

// Posted is a comment the daemon posted for a workspace.
type Posted struct {
	ID  uint64
	URL string
}

// Comment posts MARKDOWN on PR for WS, as a conversation comment, or as a
// reply in the thread of line comment IN_REPLY_TO when it is set, and
// records the created comment as told in every subscription WS holds to PR,
// so the comment is never told back to it. A reply naming no line comment is
// ErrUnknownThread; any other failure is the leaf's *ghclient.Failure.
func (w *Watcher) Comment(ctx context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey, inReplyTo *uint64, markdown string) (Posted, error) {
	fields := dlog.Context{"workspace": string(ws), "pull_request": pr.String(), "reply": inReplyTo != nil}
	path := fmt.Sprintf("repos/%s/%s/issues/%d/comments", pr.Owner, pr.Repo, pr.Number)
	line := false
	if inReplyTo != nil {
		path = fmt.Sprintf("repos/%s/%s/pulls/%d/comments/%d/replies", pr.Owner, pr.Repo, pr.Number, *inReplyTo)
		line = true
	}
	resp, err := w.gh.Post(ctx, path, map[string]string{"body": markdown})
	var gh *ghclient.Failure
	if inReplyTo != nil && errors.As(err, &gh) && gh.Kind == ghclient.KindNotFound {
		w.deps.Log.Info(opComment, "the reply names no line comment of the pull request; nothing was posted", fields)
		return Posted{}, ErrUnknownThread
	}
	if err != nil {
		return Posted{}, err
	}
	var created struct {
		ID        uint64    `json:"id"`
		HTMLURL   string    `json:"html_url"`
		UpdatedAt time.Time `json:"updated_at"`
	}
	if err := json.Unmarshal(resp.Body, &created); err != nil || created.ID == 0 {
		err = errors.Join(err, fmt.Errorf("prwatch: GitHub's answer to the post names no comment: %s", resp.Body))
		w.deps.Log.Error(opComment, "posted a comment whose answer cannot be read; it may be told back to the workspace", dlog.WithCause(fields, err))
		return Posted{}, err
	}
	fields["comment_id"] = created.ID
	posted := Posted{ID: created.ID, URL: created.HTMLURL}
	if err := w.recordOwn(ctx, ws, pr, created.ID, created.UpdatedAt, line); err != nil {
		w.deps.Log.Error(opComment, "posted the comment but could not record it as the workspace's own; it will be told back to it", dlog.WithCause(fields, err))
		return posted, nil
	}
	w.deps.Log.Info(opComment, "posted a comment for the workspace and recorded it as its own", fields)
	return posted, nil
}

// recordOwn adds comment ID, last updated at UPDATED, to the told snapshot
// of every live subscription WS holds to PR, comparing and setting until the
// write lands on the snapshot it read.
func (w *Watcher) recordOwn(ctx context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey, id uint64, updated time.Time, line bool) error {
	for {
		subs, err := w.deps.Store.WorkspacePullRequestSubscriptions(ctx, ws)
		if err != nil {
			return err
		}
		var sub *watcherstore.PullRequestSubscription
		for i := range subs {
			if subs[i].PullRequest == pr && subs[i].Ended == nil {
				sub = &subs[i]
			}
		}
		// A subscription never anchored is told everything on the pull
		// request at its first read, this comment with it: recording one
		// item here would make every other item read as already told.
		if sub == nil || sub.Told == "" {
			return nil
		}
		t, _, err := decodeTold(sub.Told)
		if err != nil {
			return err
		}
		// A subscription its first read anchors counts this comment as told
		// with everything else on the pull request.
		if t.AnchorOnRead {
			return nil
		}
		key, stamp := strconv.FormatUint(id, 10), updated.Format(time.RFC3339Nano)
		if line {
			t.ReviewComments[key] = stamp
		} else {
			t.Comments[key] = stamp
		}
		applied, err := w.deps.Store.AdvancePullRequestTold(ctx, watcherstore.PullRequestAdvance{Subscriber: ws, PullRequest: pr, From: sub.Told, To: encodeTold(t)})
		if err != nil || applied {
			return err
		}
	}
}
