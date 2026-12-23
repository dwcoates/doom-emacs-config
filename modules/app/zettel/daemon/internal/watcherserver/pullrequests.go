package watcherserver

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/watcherstore"
)

// SubscribePullRequest follows one pull request's activity for a workspace,
// answering the pull request as the subscription is anchored on it.
func (s *Server) SubscribePullRequest(ctx context.Context, req *connect.Request[watcherv1.SubscribePullRequestRequest]) (*connect.Response[watcherv1.SubscribePullRequestResponse], error) {
	const rpc = "SubscribePullRequest"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	life, err := lifeOf("subscriber_life", req.Msg.GetSubscriberLife())
	if err != nil {
		return nil, err
	}
	pr := prwatch.KeyOf(req.Msg.GetPullRequest())
	if !pr.Valid() {
		return nil, invalid("pull_request", "a pull request names its owner, repository and number")
	}
	events := prwatch.EventsOf(req.Msg.GetEvents())
	if !events.Valid() {
		return nil, invalid("events", "a subscription names at least one declared event")
	}
	fields := dlog.Context{"subscriber": string(subscriber), "pull_request": pr.String(), "events": events.String()}
	resp := &watcherv1.SubscribePullRequestResponse{}
	refuse := func(cause *watcherv1.SubscribePullRequestError, reason string) (*connect.Response[watcherv1.SubscribePullRequestResponse], error) {
		s.refused(opPullRequests, rpc, reason, fields)
		resp.Result = &watcherv1.SubscribePullRequestResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	gone := func(closed bool, reason string) (*connect.Response[watcherv1.SubscribePullRequestResponse], error) {
		if closed {
			return refuse(&watcherv1.SubscribePullRequestError{Cause: &watcherv1.SubscribePullRequestError_SubscriberFinished{SubscriberFinished: &watcherv1.SubscribePullRequestSubscriberFinished{}}}, reason)
		}
		return refuse(&watcherv1.SubscribePullRequestError{Cause: &watcherv1.SubscribePullRequestError_UnknownSubscriber{UnknownSubscriber: &watcherv1.SubscribePullRequestUnknownSubscriber{}}}, reason)
	}
	sub, status, err := s.deps.PullRequests.Anchor(ctx, subscriber, pr, events, watcherstore.PullRequestOriginRequested)
	if err != nil {
		return refuse(&watcherv1.SubscribePullRequestError{Cause: &watcherv1.SubscribePullRequestError_Unreadable{Unreadable: &watcherv1.SubscribePullRequestUnreadable{
			Cause: prwatch.FailureProto(err)}}}, err.Error())
	}
	sub.Life = life
	success := &watcherv1.SubscribePullRequestSuccess{PullRequest: prwatch.RefProto(pr), Status: status}
	alreadyEnded := func() (*connect.Response[watcherv1.SubscribePullRequestResponse], error) {
		success.Taken = &watcherv1.SubscribePullRequestSuccess_AlreadyEnded{AlreadyEnded: &watcherv1.SubscribePullRequestSuccessAlreadyEnded{}}
		resp.Result = &watcherv1.SubscribePullRequestResponse_Success{Success: success}
		return connect.NewResponse(resp), nil
	}
	if sub.Ended != nil {
		s.deps.Log.Info(opPullRequests, "the pull request already ended; nothing was subscribed", fields)
		return alreadyEnded()
	}
	replaced, err := s.deps.Store.SubscribePullRequest(ctx, sub)
	if closed, isGone := subscriberGone(err); isGone {
		return gone(closed, "the workspace closed or was forgotten while the subscription was taken")
	}
	switch {
	case errors.Is(err, watcherstore.ErrSubscriptionEnded):
		return alreadyEnded()
	case err != nil:
		return nil, s.fail(opPullRequests, rpc, fmt.Errorf("record the subscription of %s to %s: %w", subscriber, pr, err))
	}
	stored, err := s.pullRequestSubscriptionOf(ctx, subscriber, pr)
	if err != nil {
		return nil, s.fail(opPullRequests, rpc, err)
	}
	if replaced {
		success.Taken = &watcherv1.SubscribePullRequestSuccess_Resubscribed{Resubscribed: &watcherv1.SubscribePullRequestSuccessResubscribed{Subscription: stored}}
	} else {
		success.Taken = &watcherv1.SubscribePullRequestSuccess_Subscribed{Subscribed: &watcherv1.SubscribePullRequestSuccessSubscribed{Subscription: stored}}
	}
	fields["replaced"] = replaced
	s.deps.Log.Info(opPullRequests, "subscribed the workspace's agent to a pull request", fields)
	resp.Result = &watcherv1.SubscribePullRequestResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// pullRequestSubscriptionOf reads back the subscription WS holds to PR.
func (s *Server) pullRequestSubscriptionOf(ctx context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey) (*watcherv1.PullRequestSubscription, error) {
	subs, err := s.deps.Store.WorkspacePullRequestSubscriptions(ctx, ws)
	if err != nil {
		return nil, err
	}
	for _, sub := range subs {
		if sub.PullRequest == pr {
			return prwatch.SubscriptionProto(sub), nil
		}
	}
	return nil, fmt.Errorf("the subscription of %s to %s was recorded and is not there to read back", ws, pr)
}

// UnsubscribePullRequest ends one workspace's follow of a pull request.
// Holding none is an answer, not a refusal.
func (s *Server) UnsubscribePullRequest(ctx context.Context, req *connect.Request[watcherv1.UnsubscribePullRequestRequest]) (*connect.Response[watcherv1.UnsubscribePullRequestResponse], error) {
	const rpc = "UnsubscribePullRequest"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	pr := prwatch.KeyOf(req.Msg.GetPullRequest())
	ended, err := s.deps.Store.UnsubscribePullRequest(ctx, subscriber, pr)
	if err != nil {
		return nil, s.fail(opPullRequests, rpc, fmt.Errorf("end the subscription of %s to %s: %w", subscriber, pr, err))
	}
	success := &watcherv1.UnsubscribePullRequestSuccess{Ended: &watcherv1.UnsubscribePullRequestSuccess_Unsubscribed{Unsubscribed: &watcherv1.UnsubscribePullRequestSuccessUnsubscribed{}}}
	if !ended {
		success.Ended = &watcherv1.UnsubscribePullRequestSuccess_NotSubscribed{NotSubscribed: &watcherv1.UnsubscribePullRequestSuccessNotSubscribed{}}
	}
	s.deps.Log.Info(opPullRequests, "ended a pull-request subscription", dlog.Context{"subscriber": string(subscriber), "pull_request": pr.String(), "ended": ended})
	return connect.NewResponse(&watcherv1.UnsubscribePullRequestResponse{Result: &watcherv1.UnsubscribePullRequestResponse_Success{Success: success}}), nil
}

// ListPullRequestSubscriptions answers the pull requests one workspace
// follows, ended ones left out.
func (s *Server) ListPullRequestSubscriptions(ctx context.Context, req *connect.Request[watcherv1.ListPullRequestSubscriptionsRequest]) (*connect.Response[watcherv1.ListPullRequestSubscriptionsResponse], error) {
	const rpc = "ListPullRequestSubscriptions"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	subs, err := s.deps.Store.WorkspacePullRequestSubscriptions(ctx, subscriber)
	if err != nil {
		return nil, s.fail(opPullRequests, rpc, err)
	}
	success := &watcherv1.ListPullRequestSubscriptionsSuccess{}
	for _, sub := range subs {
		if sub.Ended != nil {
			continue
		}
		success.Subscriptions = append(success.Subscriptions, &watcherv1.ListPullRequestSubscriptionsEntry{Subscription: prwatch.SubscriptionProto(sub)})
	}
	return connect.NewResponse(&watcherv1.ListPullRequestSubscriptionsResponse{Result: &watcherv1.ListPullRequestSubscriptionsResponse_Success{Success: success}}), nil
}

// CommentOnPullRequest posts a comment on a pull request for a workspace,
// recorded as its own so it is never told back to it.
func (s *Server) CommentOnPullRequest(ctx context.Context, req *connect.Request[watcherv1.CommentOnPullRequestRequest]) (*connect.Response[watcherv1.CommentOnPullRequestResponse], error) {
	const rpc = "CommentOnPullRequest"
	ws, err := workspaceOf("workspace", req.Msg.GetWorkspace())
	if err != nil {
		return nil, err
	}
	pr := prwatch.KeyOf(req.Msg.GetPullRequest())
	var inReplyTo *uint64
	markdown := req.Msg.GetConversation().GetMarkdown()
	if reply := req.Msg.GetReply(); reply != nil {
		id := reply.GetInReplyToCommentId()
		inReplyTo, markdown = &id, reply.GetMarkdown()
	}
	fields := dlog.Context{"workspace": string(ws), "pull_request": pr.String()}
	resp := &watcherv1.CommentOnPullRequestResponse{}
	posted, err := s.deps.PullRequests.Comment(ctx, ws, pr, inReplyTo, markdown)
	switch {
	case errors.Is(err, prwatch.ErrUnknownThread):
		s.refused(opPullRequests, rpc, err.Error(), fields)
		resp.Result = &watcherv1.CommentOnPullRequestResponse_Error{Error: &watcherv1.CommentOnPullRequestError{Cause: &watcherv1.CommentOnPullRequestError_UnknownThread{UnknownThread: &watcherv1.CommentOnPullRequestUnknownThread{}}}}
	case err != nil:
		s.refused(opPullRequests, rpc, "the comment was not posted: "+err.Error(), fields)
		resp.Result = &watcherv1.CommentOnPullRequestResponse_Error{Error: &watcherv1.CommentOnPullRequestError{Cause: &watcherv1.CommentOnPullRequestError_NotPosted{NotPosted: &watcherv1.CommentOnPullRequestNotPosted{Cause: prwatch.FailureProto(err)}}}}
	default:
		resp.Result = &watcherv1.CommentOnPullRequestResponse_Success{Success: &watcherv1.CommentOnPullRequestSuccess{CommentId: posted.ID, Url: posted.URL}}
	}
	return connect.NewResponse(resp), nil
}

// ReconcileFollows derives the owned and followed-workspace follows now.
func (s *Server) ReconcileFollows(ctx context.Context, _ *connect.Request[watcherv1.ReconcileFollowsRequest]) (*connect.Response[watcherv1.ReconcileFollowsResponse], error) {
	changed, err := s.deps.PullRequests.Reconcile(ctx)
	if err != nil {
		// The reconcile recorded its own failure.
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	s.deps.Log.Debug(opFollows, "reconciled the derived follows at the daemon's wake", dlog.Context{"taken": len(changed.Owned) + len(changed.Followed), "ended": len(changed.Ended)})
	return connect.NewResponse(&watcherv1.ReconcileFollowsResponse{Result: &watcherv1.ReconcileFollowsResponse_Success{Success: &watcherv1.ReconcileFollowsSuccess{
		Taken: uint32(len(changed.Owned) + len(changed.Followed)), Ended: uint32(len(changed.Ended))}}}), nil
}
