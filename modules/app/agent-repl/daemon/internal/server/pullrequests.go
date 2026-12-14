package server

import (
	"context"
	"errors"
	"fmt"
	"strings"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ghrefs"
	"agent-repld/internal/watcherpass"
	"agent-repld/internal/wsm"
)

// The agent API's pull-request follows: a workspace's subscription to a
// GitHub pull request, the list of them, and a comment it posts there. Each is
// the Watcher's (watcherpass.Client): the daemon resolves the caller's
// references and refuses what only it can, and answers the Watcher's answer.

// Watcher is the Watcher passthrough the server calls (watcherpass.Client).
type Watcher interface {
	SubscribePullRequest(ctx context.Context, req *watcherv1.SubscribePullRequestRequest) (*agentreplv1.SubscribePullRequestResponse, error)
	UnsubscribePullRequest(ctx context.Context, req *watcherv1.UnsubscribePullRequestRequest) (*agentreplv1.UnsubscribePullRequestResponse, error)
	ListPullRequestSubscriptions(ctx context.Context, req *watcherv1.ListPullRequestSubscriptionsRequest) (*agentreplv1.ListPullRequestSubscriptionsResponse, error)
	CommentOnPullRequest(ctx context.Context, req *watcherv1.CommentOnPullRequestRequest) (*agentreplv1.CommentOnPullRequestResponse, error)
	SubscribeGithubMergeQueue(ctx context.Context, req *watcherv1.SubscribeGithubMergeQueueRequest) (*agentreplv1.SubscribeGithubMergeQueueResponse, error)
	UnsubscribeGithubMergeQueue(ctx context.Context, req *watcherv1.UnsubscribeGithubMergeQueueRequest) (*agentreplv1.UnsubscribeGithubMergeQueueResponse, error)
	ListGithubMergeQueueSubscriptions(ctx context.Context, req *watcherv1.ListGithubMergeQueueSubscriptionsRequest) (*agentreplv1.ListGithubMergeQueueSubscriptionsResponse, error)
	SubscribeGithubWorkflowRun(ctx context.Context, req *watcherv1.SubscribeGithubWorkflowRunRequest) (*agentreplv1.SubscribeGithubWorkflowRunResponse, error)
	UnsubscribeGithubWorkflowRun(ctx context.Context, req *watcherv1.UnsubscribeGithubWorkflowRunRequest) (*agentreplv1.UnsubscribeGithubWorkflowRunResponse, error)
	ListGithubWorkflowRunSubscriptions(ctx context.Context, req *watcherv1.ListGithubWorkflowRunSubscriptionsRequest) (*agentreplv1.ListGithubWorkflowRunSubscriptionsResponse, error)
	SubscribeSlackThread(ctx context.Context, req *watcherv1.SubscribeSlackThreadRequest) (*agentreplv1.SubscribeSlackThreadResponse, error)
	UnsubscribeSlackThread(ctx context.Context, req *watcherv1.UnsubscribeSlackThreadRequest) (*agentreplv1.UnsubscribeSlackThreadResponse, error)
	SetSlackThreadMode(ctx context.Context, req *watcherv1.SetSlackThreadModeRequest) (*agentreplv1.SetSlackThreadModeResponse, error)
	ListSlackThreadSubscriptions(ctx context.Context, req *watcherv1.ListSlackThreadSubscriptionsRequest) (*agentreplv1.ListSlackThreadSubscriptionsResponse, error)
	ReadSlackThread(ctx context.Context, req *watcherv1.ReadSlackThreadRequest) (*agentreplv1.ReadSlackThreadResponse, error)
	PostToSlackThread(ctx context.Context, req *watcherv1.PostToSlackThreadRequest) (*agentreplv1.PostToSlackThreadResponse, error)
	GetSlackStatus(ctx context.Context, req *watcherv1.GetSlackStatusRequest) (*agentreplv1.GetSlackStatusResponse, error)
	UpdateSlackReactionSettings(ctx context.Context, req *watcherv1.UpdateSlackReactionSettingsRequest) (*agentreplv1.UpdateSlackReactionSettingsResponse, error)
}

// opPullRequests is the operation every record of these rpcs carries.
const opPullRequests = "daemon.server.pull_requests"

// watcherWorkspace is a resolved workspace as the Watcher names it.
func watcherWorkspace(record wsm.WorkspaceHead) *watcherv1.Workspace {
	return &watcherv1.Workspace{Id: string(record.ID)}
}

// watcherLife is the life a resolved workspace's subscribe is taken in.
func watcherLife(record wsm.WorkspaceHead) *watcherv1.WorkspaceLife {
	return &watcherv1.WorkspaceLife{Number: record.Life}
}

// SubscribePullRequest subscribes one workspace's agent to a pull request's
// activity, answering the pull request as the subscription is anchored on it.
func (s *server) SubscribePullRequest(
	ctx context.Context,
	req *connect.Request[agentreplv1.SubscribePullRequestRequest],
) (*connect.Response[agentreplv1.SubscribePullRequestResponse], error) {
	const rpc = "SubscribePullRequest"
	if err := validateSubscribePullRequestRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SubscribePullRequestResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	log := subscriber.Log
	refuse := func(cause *agentreplv1.SubscribePullRequestError, reason string) (*connect.Response[agentreplv1.SubscribePullRequestResponse], error) {
		log.Info(opPullRequests, "refused a pull-request subscription", dlog.Context{"rpc": rpc, "reason": reason})
		resp.Result = &agentreplv1.SubscribePullRequestResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	if subscriber.Record.Closed {
		return refuse(&agentreplv1.SubscribePullRequestError{Cause: &agentreplv1.SubscribePullRequestError_SubscriberFinished{SubscriberFinished: &agentreplv1.SubscribePullRequestSubscriberFinished{}}},
			"a closed workspace runs no agent to tell")
	}
	pr, unparsable, err := s.pullRequestOf(ctx, subscriber.Record.Dir, req.Msg)
	switch {
	case unparsable != nil:
		return refuse(&agentreplv1.SubscribePullRequestError{Cause: &agentreplv1.SubscribePullRequestError_Unparsable{Unparsable: &agentreplv1.SubscribePullRequestUnparsable{
			Text: unparsable.Text, Reason: unparsable.Reason}}}, unparsable.Error())
	case err != nil:
		return nil, fail(log, rpc, err)
	}
	events := make([]watcherv1.PullRequestNoticeEvent, len(req.Msg.GetEvents()))
	for i, e := range req.Msg.GetEvents() {
		// THE EVENT NUMBERS ARE THE MIRROR'S (watcherpass's parity test).
		events[i] = watcherv1.PullRequestNoticeEvent(e)
	}
	out, err := s.deps.Watcher.SubscribePullRequest(ctx, &watcherv1.SubscribePullRequestRequest{Subscriber: watcherWorkspace(subscriber.Record),
		SubscriberLife: watcherLife(subscriber.Record), PullRequest: watcherPullRequestRef(pr), Events: events})
	if err != nil {
		return nil, err
	}
	// A FOLLOW CHANGES WHAT THE ROW DRAWS: following an owned pull request
	// again tells the sidebar it is open.
	if out.GetSuccess().GetSubscribed() != nil || out.GetSuccess().GetResubscribed() != nil {
		if err := s.deps.Verbs.RepublishLinks(ctx, subscriber.Record.ID); err != nil {
			return nil, fail(log, rpc, err)
		}
	}
	return connect.NewResponse(out), nil
}

// UnsubscribePullRequest ends one workspace's subscription to a pull request.
// Holding none is an answer, not a refusal.
func (s *server) UnsubscribePullRequest(
	ctx context.Context,
	req *connect.Request[agentreplv1.UnsubscribePullRequestRequest],
) (*connect.Response[agentreplv1.UnsubscribePullRequestResponse], error) {
	const rpc = "UnsubscribePullRequest"
	if err := validateUnsubscribePullRequestRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UnsubscribePullRequestResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.UnsubscribePullRequest(ctx, &watcherv1.UnsubscribePullRequestRequest{Subscriber: watcherWorkspace(subscriber.Record),
		PullRequest: watcherpass.Translate(req.Msg.GetPullRequest(), &watcherv1.PullRequestRef{})})
	if err != nil {
		return nil, err
	}
	// AN UNFOLLOW CHANGES WHAT THE ROW DRAWS: an owned pull request no longer
	// followed cannot be known open.
	if out.GetSuccess().GetUnsubscribed() != nil {
		if err := s.deps.Verbs.RepublishLinks(ctx, subscriber.Record.ID); err != nil {
			return nil, fail(subscriber.Log, rpc, err)
		}
	}
	return connect.NewResponse(out), nil
}

// ListPullRequestSubscriptions answers the pull requests one workspace
// follows, ended ones left out.
func (s *server) ListPullRequestSubscriptions(
	ctx context.Context,
	req *connect.Request[agentreplv1.ListPullRequestSubscriptionsRequest],
) (*connect.Response[agentreplv1.ListPullRequestSubscriptionsResponse], error) {
	const rpc = "ListPullRequestSubscriptions"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ListPullRequestSubscriptionsResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.ListPullRequestSubscriptions(ctx, &watcherv1.ListPullRequestSubscriptionsRequest{Subscriber: watcherWorkspace(subscriber.Record)})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// CommentOnPullRequest posts a comment on a pull request for a workspace,
// recorded as its own so it is never told back to it.
func (s *server) CommentOnPullRequest(
	ctx context.Context,
	req *connect.Request[agentreplv1.CommentOnPullRequestRequest],
) (*connect.Response[agentreplv1.CommentOnPullRequestResponse], error) {
	const rpc = "CommentOnPullRequest"
	if err := validateCommentOnPullRequestRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.CommentOnPullRequestResponse{}
	subject, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetWorkspace(), nil)
	if done {
		return answer(resp, refused)
	}
	pass := &watcherv1.CommentOnPullRequestRequest{Workspace: watcherWorkspace(subject.Record), PullRequest: watcherpass.Translate(req.Msg.GetPullRequest(), &watcherv1.PullRequestRef{})}
	switch placement := req.Msg.GetPlacement().(type) {
	case *agentreplv1.CommentOnPullRequestRequest_Conversation:
		pass.Placement = &watcherv1.CommentOnPullRequestRequest_Conversation{Conversation: watcherpass.Translate(placement.Conversation, &watcherv1.CommentOnPullRequestConversation{})}
	case *agentreplv1.CommentOnPullRequestRequest_Reply:
		pass.Placement = &watcherv1.CommentOnPullRequestRequest_Reply{Reply: watcherpass.Translate(placement.Reply, &watcherv1.CommentOnPullRequestReply{})}
	}
	out, err := s.deps.Watcher.CommentOnPullRequest(ctx, pass)
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// watcherPullRequestRef is PR as the Watcher names it.
func watcherPullRequestRef(pr wsm.PullRequestKey) *watcherv1.PullRequestRef {
	return &watcherv1.PullRequestRef{Owner: pr.Owner, Repo: pr.Repo, Number: pr.Number}
}

// pullRequestOf resolves the pull request a subscribe names, against the
// subscriber's worktree DIR for `#<number>`.
func (s *server) pullRequestOf(ctx context.Context, dir string, req *agentreplv1.SubscribePullRequestRequest) (wsm.PullRequestKey, *ghrefs.UnparsableError, error) {
	if ref := req.GetRef(); ref != nil {
		return wsm.PullRequestKey{Owner: ref.GetOwner(), Repo: ref.GetRepo(), Number: ref.GetNumber()}, nil, nil
	}
	pr, err := ghrefs.Resolve(ctx, s.deps.Remotes, dir, req.GetText())
	var unparsable *ghrefs.UnparsableError
	if errors.As(err, &unparsable) {
		return pr, unparsable, nil
	}
	return pr, nil, err
}

// validateSubscribePullRequestRequest is SubscribePullRequestRequest's base
// function.
func validateSubscribePullRequestRequest(req *agentreplv1.SubscribePullRequestRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	switch pr := req.GetPullRequest().(type) {
	case *agentreplv1.SubscribePullRequestRequest_Ref:
		if err := validatePullRequestRef("ref", pr.Ref); err != nil {
			return err
		}
	case *agentreplv1.SubscribePullRequestRequest_Text:
		if strings.TrimSpace(pr.Text) == "" {
			return invalid("text", "a subscription names its pull request")
		}
	default:
		return invalid("pull_request", "a subscription names its pull request")
	}
	if len(req.GetEvents()) == 0 {
		return invalid("events", "a subscription names at least one event")
	}
	for _, e := range req.GetEvents() {
		if e == agentreplv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_UNSPECIFIED {
			return invalid("events", "an unspecified event is no event")
		}
		if _, declared := agentreplv1.PullRequestNoticeEvent_name[int32(e)]; !declared {
			return invalid("events", fmt.Sprintf("event %d is not declared", e))
		}
	}
	return nil
}

// validateUnsubscribePullRequestRequest is UnsubscribePullRequestRequest's
// base function.
func validateUnsubscribePullRequestRequest(req *agentreplv1.UnsubscribePullRequestRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	return validatePullRequestRef("pull_request", req.GetPullRequest())
}

// validateCommentOnPullRequestRequest is CommentOnPullRequestRequest's base
// function.
func validateCommentOnPullRequestRequest(req *agentreplv1.CommentOnPullRequestRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validatePullRequestRef("pull_request", req.GetPullRequest()); err != nil {
		return err
	}
	switch placement := req.GetPlacement().(type) {
	case *agentreplv1.CommentOnPullRequestRequest_Conversation:
		if strings.TrimSpace(placement.Conversation.GetMarkdown()) == "" {
			return invalid("conversation.markdown", "a comment says something")
		}
	case *agentreplv1.CommentOnPullRequestRequest_Reply:
		if placement.Reply.GetInReplyToCommentId() == 0 {
			return invalid("reply.in_reply_to_comment_id", "a reply names the comment it answers")
		}
		if strings.TrimSpace(placement.Reply.GetMarkdown()) == "" {
			return invalid("reply.markdown", "a reply says something")
		}
	default:
		return invalid("placement", "a comment names where it goes")
	}
	return nil
}

// validatePullRequestRef refuses a ref missing any part.
func validatePullRequestRef(field string, ref *agentreplv1.PullRequestRef) *connect.Error {
	if ref.GetOwner() == "" || ref.GetRepo() == "" || ref.GetNumber() == 0 {
		return invalid(field, "a pull request names its owner, repository and number")
	}
	return nil
}
