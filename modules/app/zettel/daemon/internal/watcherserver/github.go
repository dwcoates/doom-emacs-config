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

// SubscribeGithubMergeQueue follows one repository branch's GitHub merge
// queue for a workspace, answering the queue as the subscription is anchored
// on it.
func (s *Server) SubscribeGithubMergeQueue(ctx context.Context, req *connect.Request[watcherv1.SubscribeGithubMergeQueueRequest]) (*connect.Response[watcherv1.SubscribeGithubMergeQueueResponse], error) {
	const rpc = "SubscribeGithubMergeQueue"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	life, err := lifeOf("subscriber_life", req.Msg.GetSubscriberLife())
	if err != nil {
		return nil, err
	}
	owner, repo := req.Msg.GetRepository().GetOwner(), req.Msg.GetRepository().GetRepo()
	if owner == "" || repo == "" {
		return nil, invalid("repository", "a repository names its owner and name")
	}
	fields := dlog.Context{"subscriber": string(subscriber), "repository": owner + "/" + repo}
	resp := &watcherv1.SubscribeGithubMergeQueueResponse{}
	refuse := func(cause *watcherv1.SubscribeGithubMergeQueueError, reason string) (*connect.Response[watcherv1.SubscribeGithubMergeQueueResponse], error) {
		s.refused(opMergeQueues, rpc, reason, fields)
		resp.Result = &watcherv1.SubscribeGithubMergeQueueResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	sub, status, key, err := s.deps.PullRequests.AnchorQueue(ctx, subscriber, owner, repo, req.Msg.GetBranch())
	switch {
	case errors.Is(err, prwatch.ErrNoMergeQueue):
		return refuse(&watcherv1.SubscribeGithubMergeQueueError{Cause: &watcherv1.SubscribeGithubMergeQueueError_NoMergeQueue{NoMergeQueue: &watcherv1.SubscribeGithubMergeQueueNoMergeQueue{
			MergeQueue: prwatch.QueueRefProto(key)}}}, "GitHub runs no merge queue for "+key.String())
	case err != nil:
		return refuse(&watcherv1.SubscribeGithubMergeQueueError{Cause: &watcherv1.SubscribeGithubMergeQueueError_Unreadable{Unreadable: &watcherv1.SubscribeGithubMergeQueueUnreadable{
			Cause: prwatch.FailureProto(err)}}}, err.Error())
	}
	sub.Life = life
	held, err := s.deps.Store.SubscribeGithubMergeQueue(ctx, sub)
	if closed, gone := subscriberGone(err); gone {
		if closed {
			return refuse(&watcherv1.SubscribeGithubMergeQueueError{Cause: &watcherv1.SubscribeGithubMergeQueueError_SubscriberFinished{SubscriberFinished: &watcherv1.SubscribeGithubMergeQueueSubscriberFinished{}}},
				"the workspace closed while the subscription was taken")
		}
		return refuse(&watcherv1.SubscribeGithubMergeQueueError{Cause: &watcherv1.SubscribeGithubMergeQueueError_UnknownSubscriber{UnknownSubscriber: &watcherv1.SubscribeGithubMergeQueueUnknownSubscriber{}}},
			"the workspace was forgotten while the subscription was taken")
	}
	if err != nil {
		return nil, s.fail(opMergeQueues, rpc, fmt.Errorf("record the subscription of %s to %s: %w", subscriber, key, err))
	}
	stored, err := s.queueSubscriptionOf(ctx, subscriber, key)
	if err != nil {
		return nil, s.fail(opMergeQueues, rpc, err)
	}
	success := &watcherv1.SubscribeGithubMergeQueueSuccess{MergeQueue: prwatch.QueueRefProto(key), Status: status}
	if held {
		success.Taken = &watcherv1.SubscribeGithubMergeQueueSuccess_AlreadySubscribed{AlreadySubscribed: &watcherv1.SubscribeGithubMergeQueueSuccessAlreadySubscribed{Subscription: stored}}
	} else {
		success.Taken = &watcherv1.SubscribeGithubMergeQueueSuccess_Subscribed{Subscribed: &watcherv1.SubscribeGithubMergeQueueSuccessSubscribed{Subscription: stored}}
	}
	s.deps.Log.Info(opMergeQueues, "subscribed the workspace's agent to a GitHub merge queue", dlog.Merge(fields, dlog.Context{"merge_queue": key.String(), "already": held}))
	resp.Result = &watcherv1.SubscribeGithubMergeQueueResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// queueSubscriptionOf reads back the subscription WS holds to KEY.
func (s *Server) queueSubscriptionOf(ctx context.Context, ws ids.WorkspaceID, key watcherstore.GithubMergeQueueKey) (*watcherv1.GithubMergeQueueSubscription, error) {
	subs, err := s.deps.Store.WorkspaceGithubMergeQueueSubscriptions(ctx, ws)
	if err != nil {
		return nil, err
	}
	for _, sub := range subs {
		if sub.Queue == key {
			return prwatch.QueueSubscriptionProto(sub), nil
		}
	}
	return nil, fmt.Errorf("the subscription of %s to %s was recorded and is not there to read back", ws, key)
}

// UnsubscribeGithubMergeQueue ends one workspace's follow of a merge queue.
// Holding none is an answer, not a refusal.
func (s *Server) UnsubscribeGithubMergeQueue(ctx context.Context, req *connect.Request[watcherv1.UnsubscribeGithubMergeQueueRequest]) (*connect.Response[watcherv1.UnsubscribeGithubMergeQueueResponse], error) {
	const rpc = "UnsubscribeGithubMergeQueue"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	key := prwatch.QueueKeyOf(req.Msg.GetMergeQueue())
	ended, err := s.deps.Store.UnsubscribeGithubMergeQueue(ctx, subscriber, key)
	if err != nil {
		return nil, s.fail(opMergeQueues, rpc, fmt.Errorf("end the subscription of %s to %s: %w", subscriber, key, err))
	}
	success := &watcherv1.UnsubscribeGithubMergeQueueSuccess{Ended: &watcherv1.UnsubscribeGithubMergeQueueSuccess_Unsubscribed{Unsubscribed: &watcherv1.UnsubscribeGithubMergeQueueSuccessUnsubscribed{}}}
	if !ended {
		success.Ended = &watcherv1.UnsubscribeGithubMergeQueueSuccess_NotSubscribed{NotSubscribed: &watcherv1.UnsubscribeGithubMergeQueueSuccessNotSubscribed{}}
	}
	s.deps.Log.Info(opMergeQueues, "ended a GitHub merge-queue subscription", dlog.Context{"subscriber": string(subscriber), "merge_queue": key.String(), "ended": ended})
	return connect.NewResponse(&watcherv1.UnsubscribeGithubMergeQueueResponse{Result: &watcherv1.UnsubscribeGithubMergeQueueResponse_Success{Success: success}}), nil
}

// ListGithubMergeQueueSubscriptions answers the merge queues one workspace
// follows.
func (s *Server) ListGithubMergeQueueSubscriptions(ctx context.Context, req *connect.Request[watcherv1.ListGithubMergeQueueSubscriptionsRequest]) (*connect.Response[watcherv1.ListGithubMergeQueueSubscriptionsResponse], error) {
	const rpc = "ListGithubMergeQueueSubscriptions"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	subs, err := s.deps.Store.WorkspaceGithubMergeQueueSubscriptions(ctx, subscriber)
	if err != nil {
		return nil, s.fail(opMergeQueues, rpc, err)
	}
	success := &watcherv1.ListGithubMergeQueueSubscriptionsSuccess{}
	for _, sub := range subs {
		success.Subscriptions = append(success.Subscriptions, prwatch.QueueSubscriptionProto(sub))
	}
	return connect.NewResponse(&watcherv1.ListGithubMergeQueueSubscriptionsResponse{Result: &watcherv1.ListGithubMergeQueueSubscriptionsResponse_Success{Success: success}}), nil
}

// SubscribeGithubWorkflowRun waits on one workflow run's completion for a
// workspace, answering the run as it was read. A run already finished owes
// its notice at once and holds nothing.
func (s *Server) SubscribeGithubWorkflowRun(ctx context.Context, req *connect.Request[watcherv1.SubscribeGithubWorkflowRunRequest]) (*connect.Response[watcherv1.SubscribeGithubWorkflowRunResponse], error) {
	const rpc = "SubscribeGithubWorkflowRun"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	life, err := lifeOf("subscriber_life", req.Msg.GetSubscriberLife())
	if err != nil {
		return nil, err
	}
	key := prwatch.RunKeyOf(req.Msg.GetRun())
	if !key.Valid() {
		return nil, invalid("run", "a run names its owner, repository and id")
	}
	fields := dlog.Context{"subscriber": string(subscriber), "workflow_run": key.String()}
	resp := &watcherv1.SubscribeGithubWorkflowRunResponse{}
	refuse := func(cause *watcherv1.SubscribeGithubWorkflowRunError, reason string) (*connect.Response[watcherv1.SubscribeGithubWorkflowRunResponse], error) {
		s.refused(opWorkflowRuns, rpc, reason, fields)
		resp.Result = &watcherv1.SubscribeGithubWorkflowRunResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	gone := func(closed bool) (*connect.Response[watcherv1.SubscribeGithubWorkflowRunResponse], error) {
		if closed {
			return refuse(&watcherv1.SubscribeGithubWorkflowRunError{Cause: &watcherv1.SubscribeGithubWorkflowRunError_SubscriberFinished{SubscriberFinished: &watcherv1.SubscribeGithubWorkflowRunSubscriberFinished{}}},
				"the workspace closed while the subscription was taken")
		}
		return refuse(&watcherv1.SubscribeGithubWorkflowRunError{Cause: &watcherv1.SubscribeGithubWorkflowRunError_UnknownSubscriber{UnknownSubscriber: &watcherv1.SubscribeGithubWorkflowRunUnknownSubscriber{}}},
			"the workspace was forgotten while the subscription was taken")
	}
	read, err := s.deps.PullRequests.ReadRun(ctx, key)
	if err != nil {
		return refuse(&watcherv1.SubscribeGithubWorkflowRunError{Cause: &watcherv1.SubscribeGithubWorkflowRunError_Unreadable{Unreadable: &watcherv1.SubscribeGithubWorkflowRunUnreadable{
			Cause: prwatch.FailureProto(err)}}}, err.Error())
	}
	success := &watcherv1.SubscribeGithubWorkflowRunSuccess{Run: prwatch.RunRefProto(key), Status: read.Proto()}
	fields = dlog.Merge(fields, dlog.Context{"status": read.Status, "conclusion": read.Conclusion})
	if read.Completed() {
		// A RUN ALREADY FINISHED IS TOLD AT ONCE: its notice is owed (ending
		// any subscription that stands) and the watcher's own loop is woken to
		// deliver it.
		completion := prwatch.RunCompletionOf(subscriber, key, read, false)
		completion.Life = life
		_, err := s.deps.Store.OweGithubWorkflowRunCompletion(ctx, completion)
		if closed, isGone := subscriberGone(err); isGone {
			return gone(closed)
		}
		if err != nil {
			return nil, s.fail(opWorkflowRuns, rpc, fmt.Errorf("owe %s the completion of %s: %w", subscriber, key, err))
		}
		s.deps.PullRequests.Wake()
		s.deps.Log.Info(opWorkflowRuns, "the run had already finished; its notice is owed at once and nothing was subscribed", fields)
		success.Taken = &watcherv1.SubscribeGithubWorkflowRunSuccess_AlreadyCompleted{AlreadyCompleted: &watcherv1.SubscribeGithubWorkflowRunSuccessAlreadyCompleted{}}
		resp.Result = &watcherv1.SubscribeGithubWorkflowRunResponse_Success{Success: success}
		return connect.NewResponse(resp), nil
	}
	held, err := s.deps.Store.SubscribeGithubWorkflowRun(ctx, watcherstore.GithubWorkflowRunSubscription{Subscriber: subscriber, Life: life, Run: key, SubscribedAt: read.ReadAt, LastRead: read.ReadAt})
	if closed, isGone := subscriberGone(err); isGone {
		return gone(closed)
	}
	if err != nil {
		return nil, s.fail(opWorkflowRuns, rpc, fmt.Errorf("record the subscription of %s to %s: %w", subscriber, key, err))
	}
	stored, err := s.runSubscriptionOf(ctx, subscriber, key)
	if err != nil {
		return nil, s.fail(opWorkflowRuns, rpc, err)
	}
	if held {
		success.Taken = &watcherv1.SubscribeGithubWorkflowRunSuccess_AlreadySubscribed{AlreadySubscribed: &watcherv1.SubscribeGithubWorkflowRunSuccessAlreadySubscribed{Subscription: stored}}
	} else {
		success.Taken = &watcherv1.SubscribeGithubWorkflowRunSuccess_Subscribed{Subscribed: &watcherv1.SubscribeGithubWorkflowRunSuccessSubscribed{Subscription: stored}}
	}
	fields["already"] = held
	s.deps.Log.Info(opWorkflowRuns, "subscribed the workspace's agent to a GitHub workflow run's completion", fields)
	resp.Result = &watcherv1.SubscribeGithubWorkflowRunResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// runSubscriptionOf reads back the subscription WS holds to KEY.
func (s *Server) runSubscriptionOf(ctx context.Context, ws ids.WorkspaceID, key watcherstore.GithubWorkflowRunKey) (*watcherv1.GithubWorkflowRunSubscription, error) {
	subs, err := s.deps.Store.WorkspaceGithubWorkflowRunSubscriptions(ctx, ws)
	if err != nil {
		return nil, err
	}
	for _, sub := range subs {
		if sub.Run == key {
			return prwatch.RunSubscriptionProto(sub), nil
		}
	}
	return nil, fmt.Errorf("the subscription of %s to %s was recorded and is not there to read back", ws, key)
}

// UnsubscribeGithubWorkflowRun ends one workspace's wait on a workflow run.
// Holding none is an answer, not a refusal.
func (s *Server) UnsubscribeGithubWorkflowRun(ctx context.Context, req *connect.Request[watcherv1.UnsubscribeGithubWorkflowRunRequest]) (*connect.Response[watcherv1.UnsubscribeGithubWorkflowRunResponse], error) {
	const rpc = "UnsubscribeGithubWorkflowRun"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	key := prwatch.RunKeyOf(req.Msg.GetRun())
	ended, err := s.deps.Store.UnsubscribeGithubWorkflowRun(ctx, subscriber, key)
	if err != nil {
		return nil, s.fail(opWorkflowRuns, rpc, fmt.Errorf("end the subscription of %s to %s: %w", subscriber, key, err))
	}
	success := &watcherv1.UnsubscribeGithubWorkflowRunSuccess{Ended: &watcherv1.UnsubscribeGithubWorkflowRunSuccess_Unsubscribed{Unsubscribed: &watcherv1.UnsubscribeGithubWorkflowRunSuccessUnsubscribed{}}}
	if !ended {
		success.Ended = &watcherv1.UnsubscribeGithubWorkflowRunSuccess_NotSubscribed{NotSubscribed: &watcherv1.UnsubscribeGithubWorkflowRunSuccessNotSubscribed{}}
	}
	s.deps.Log.Info(opWorkflowRuns, "ended a GitHub workflow-run subscription", dlog.Context{"subscriber": string(subscriber), "workflow_run": key.String(), "ended": ended})
	return connect.NewResponse(&watcherv1.UnsubscribeGithubWorkflowRunResponse{Result: &watcherv1.UnsubscribeGithubWorkflowRunResponse_Success{Success: success}}), nil
}

// ListGithubWorkflowRunSubscriptions answers the workflow runs one workspace
// waits on.
func (s *Server) ListGithubWorkflowRunSubscriptions(ctx context.Context, req *connect.Request[watcherv1.ListGithubWorkflowRunSubscriptionsRequest]) (*connect.Response[watcherv1.ListGithubWorkflowRunSubscriptionsResponse], error) {
	const rpc = "ListGithubWorkflowRunSubscriptions"
	subscriber, err := workspaceOf("subscriber", req.Msg.GetSubscriber())
	if err != nil {
		return nil, err
	}
	subs, err := s.deps.Store.WorkspaceGithubWorkflowRunSubscriptions(ctx, subscriber)
	if err != nil {
		return nil, s.fail(opWorkflowRuns, rpc, err)
	}
	success := &watcherv1.ListGithubWorkflowRunSubscriptionsSuccess{}
	for _, sub := range subs {
		success.Subscriptions = append(success.Subscriptions, prwatch.RunSubscriptionProto(sub))
	}
	return connect.NewResponse(&watcherv1.ListGithubWorkflowRunSubscriptionsResponse{Result: &watcherv1.ListGithubWorkflowRunSubscriptionsResponse_Success{Success: success}}), nil
}
