package server

import (
	"context"
	"fmt"
	"strings"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ghrefs"
	"agent-repld/internal/watcherpass"
)

// The agent API's GitHub merge-queue follows: a workspace's subscription to
// a repository branch's GITHUB merge queue, and the list of them. Agent-repl's
// own landing queue is SubscribeMergeQueue's (mergesubscriptions.go).

// opGithubMergeQueues is the operation every record of these rpcs carries.
const opGithubMergeQueues = "daemon.server.github_merge_queues"

// SubscribeGithubMergeQueue subscribes one workspace's agent to a
// repository branch's GitHub merge queue, answering the queue as the
// subscription is anchored on it.
func (s *server) SubscribeGithubMergeQueue(
	ctx context.Context,
	req *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest],
) (*connect.Response[agentreplv1.SubscribeGithubMergeQueueResponse], error) {
	const rpc = "SubscribeGithubMergeQueue"
	if err := validateSubscribeGithubMergeQueueRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SubscribeGithubMergeQueueResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	log := subscriber.Log
	refuse := func(cause *agentreplv1.SubscribeGithubMergeQueueError, reason string) (*connect.Response[agentreplv1.SubscribeGithubMergeQueueResponse], error) {
		log.Info(opGithubMergeQueues, "refused a GitHub merge-queue subscription", dlog.Context{"rpc": rpc, "reason": reason})
		resp.Result = &agentreplv1.SubscribeGithubMergeQueueResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	if subscriber.Record.Closed {
		return refuse(&agentreplv1.SubscribeGithubMergeQueueError{Cause: &agentreplv1.SubscribeGithubMergeQueueError_SubscriberFinished{SubscriberFinished: &agentreplv1.SubscribeGithubMergeQueueSubscriberFinished{}}},
			"a closed workspace runs no agent to tell")
	}
	owner, repo := req.Msg.GetNamed().GetOwner(), req.Msg.GetNamed().GetRepo()
	if req.Msg.GetSubscribers() != nil {
		var remote string
		var ok bool
		var err error
		if owner, repo, remote, ok, err = ghrefs.OriginRepository(ctx, s.deps.Remotes, subscriber.Record.Dir); err != nil {
			return nil, fail(log, rpc, err)
		}
		if !ok {
			return refuse(&agentreplv1.SubscribeGithubMergeQueueError{Cause: &agentreplv1.SubscribeGithubMergeQueueError_NotOnGithub{NotOnGithub: &agentreplv1.SubscribeGithubMergeQueueNotOnGithub{Origin: remote}}},
				fmt.Sprintf("the repository's origin %q is not on github.com", remote))
		}
	}
	out, err := s.deps.Watcher.SubscribeGithubMergeQueue(ctx, &watcherv1.SubscribeGithubMergeQueueRequest{Subscriber: watcherWorkspace(subscriber.Record),
		SubscriberLife: watcherLife(subscriber.Record), Repository: &watcherv1.GithubRepositoryRef{Owner: owner, Repo: repo}, Branch: req.Msg.Branch})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// UnsubscribeGithubMergeQueue ends one workspace's subscription to a GitHub
// merge queue. Holding none is an answer, not a refusal.
func (s *server) UnsubscribeGithubMergeQueue(
	ctx context.Context,
	req *connect.Request[agentreplv1.UnsubscribeGithubMergeQueueRequest],
) (*connect.Response[agentreplv1.UnsubscribeGithubMergeQueueResponse], error) {
	const rpc = "UnsubscribeGithubMergeQueue"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	if err := validateGithubMergeQueueRef("merge_queue", req.Msg.GetMergeQueue()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UnsubscribeGithubMergeQueueResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.UnsubscribeGithubMergeQueue(ctx, &watcherv1.UnsubscribeGithubMergeQueueRequest{Subscriber: watcherWorkspace(subscriber.Record),
		MergeQueue: watcherpass.Translate(req.Msg.GetMergeQueue(), &watcherv1.GithubMergeQueueRef{})})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// ListGithubMergeQueueSubscriptions answers the GitHub merge queues one
// workspace follows.
func (s *server) ListGithubMergeQueueSubscriptions(
	ctx context.Context,
	req *connect.Request[agentreplv1.ListGithubMergeQueueSubscriptionsRequest],
) (*connect.Response[agentreplv1.ListGithubMergeQueueSubscriptionsResponse], error) {
	const rpc = "ListGithubMergeQueueSubscriptions"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ListGithubMergeQueueSubscriptionsResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.ListGithubMergeQueueSubscriptions(ctx, &watcherv1.ListGithubMergeQueueSubscriptionsRequest{Subscriber: watcherWorkspace(subscriber.Record)})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// validateSubscribeGithubMergeQueueRequest is
// SubscribeGithubMergeQueueRequest's base function.
func validateSubscribeGithubMergeQueueRequest(req *agentreplv1.SubscribeGithubMergeQueueRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	switch repo := req.GetRepository().(type) {
	case *agentreplv1.SubscribeGithubMergeQueueRequest_Named:
		if repo.Named.GetOwner() == "" || repo.Named.GetRepo() == "" {
			return invalid("named", "a repository names its owner and name")
		}
	case *agentreplv1.SubscribeGithubMergeQueueRequest_Subscribers:
	default:
		return invalid("repository", "a subscription names its repository")
	}
	if req.Branch != nil && strings.TrimSpace(req.GetBranch()) == "" {
		return invalid("branch", "a named branch is not empty; leave it unset for the default branch")
	}
	return nil
}

// validateGithubMergeQueueRef refuses a ref missing any part.
func validateGithubMergeQueueRef(field string, ref *agentreplv1.GithubMergeQueueRef) *connect.Error {
	if ref.GetRepository().GetOwner() == "" || ref.GetRepository().GetRepo() == "" || ref.GetBranch() == "" {
		return invalid(field, "a merge queue names its owner, repository and branch")
	}
	return nil
}
