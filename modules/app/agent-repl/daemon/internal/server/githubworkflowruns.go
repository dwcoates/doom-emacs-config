package server

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ghrefs"
	"agent-repld/internal/watcherpass"
	"agent-repld/internal/wsm"
)

// The agent API's GitHub workflow-run follows: a workspace's subscription to
// one GitHub Actions run, told once when it finishes, and the list of them.

// opGithubWorkflowRuns is the operation every record of these rpcs carries.
const opGithubWorkflowRuns = "daemon.server.github_workflow_runs"

// SubscribeGithubWorkflowRun subscribes one workspace's agent to a workflow
// run's completion, answering the run as it was read. A run already finished
// owes its notice at once and holds nothing.
func (s *server) SubscribeGithubWorkflowRun(
	ctx context.Context,
	req *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest],
) (*connect.Response[agentreplv1.SubscribeGithubWorkflowRunResponse], error) {
	const rpc = "SubscribeGithubWorkflowRun"
	if err := validateSubscribeGithubWorkflowRunRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SubscribeGithubWorkflowRunResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	log := subscriber.Log
	refuse := func(cause *agentreplv1.SubscribeGithubWorkflowRunError, reason string) (*connect.Response[agentreplv1.SubscribeGithubWorkflowRunResponse], error) {
		log.Info(opGithubWorkflowRuns, "refused a GitHub workflow-run subscription", dlog.Context{"rpc": rpc, "reason": reason})
		resp.Result = &agentreplv1.SubscribeGithubWorkflowRunResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	if subscriber.Record.Closed {
		return refuse(&agentreplv1.SubscribeGithubWorkflowRunError{Cause: &agentreplv1.SubscribeGithubWorkflowRunError_SubscriberFinished{SubscriberFinished: &agentreplv1.SubscribeGithubWorkflowRunSubscriberFinished{}}},
			"a closed workspace runs no agent to tell")
	}
	var key wsm.GithubWorkflowRunKey
	switch run := req.Msg.GetRun().(type) {
	case *agentreplv1.SubscribeGithubWorkflowRunRequest_Url:
		parsed, err := ghrefs.ParseRunURL(run.Url)
		var unparsable *ghrefs.UnparsableError
		if errors.As(err, &unparsable) {
			return refuse(&agentreplv1.SubscribeGithubWorkflowRunError{Cause: &agentreplv1.SubscribeGithubWorkflowRunError_Unparsable{Unparsable: &agentreplv1.SubscribeGithubWorkflowRunUnparsable{
				Text: unparsable.Text, Reason: unparsable.Reason}}}, unparsable.Error())
		}
		key = parsed
	case *agentreplv1.SubscribeGithubWorkflowRunRequest_Named:
		key = wsm.GithubWorkflowRunKey{Owner: run.Named.GetRepository().GetOwner(), Repo: run.Named.GetRepository().GetRepo(), RunID: run.Named.GetRunId()}
	case *agentreplv1.SubscribeGithubWorkflowRunRequest_InSubscribersRepository:
		owner, repo, remote, ok, err := ghrefs.OriginRepository(ctx, s.deps.Remotes, subscriber.Record.Dir)
		if err != nil {
			return nil, fail(log, rpc, err)
		}
		if !ok {
			return refuse(&agentreplv1.SubscribeGithubWorkflowRunError{Cause: &agentreplv1.SubscribeGithubWorkflowRunError_NotOnGithub{NotOnGithub: &agentreplv1.SubscribeGithubWorkflowRunNotOnGithub{Origin: remote}}},
				fmt.Sprintf("the repository's origin %q is not on github.com", remote))
		}
		key = wsm.GithubWorkflowRunKey{Owner: owner, Repo: repo, RunID: run.InSubscribersRepository.GetRunId()}
	}
	out, err := s.deps.Watcher.SubscribeGithubWorkflowRun(ctx, &watcherv1.SubscribeGithubWorkflowRunRequest{Subscriber: watcherWorkspace(subscriber.Record),
		SubscriberLife: watcherLife(subscriber.Record),
		Run:            &watcherv1.GithubWorkflowRunRef{Repository: &watcherv1.GithubRepositoryRef{Owner: key.Owner, Repo: key.Repo}, RunId: key.RunID}})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// UnsubscribeGithubWorkflowRun ends one workspace's subscription to a
// workflow run. Holding none is an answer, not a refusal.
func (s *server) UnsubscribeGithubWorkflowRun(
	ctx context.Context,
	req *connect.Request[agentreplv1.UnsubscribeGithubWorkflowRunRequest],
) (*connect.Response[agentreplv1.UnsubscribeGithubWorkflowRunResponse], error) {
	const rpc = "UnsubscribeGithubWorkflowRun"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	if err := validateGithubWorkflowRunRef("run", req.Msg.GetRun()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UnsubscribeGithubWorkflowRunResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.UnsubscribeGithubWorkflowRun(ctx, &watcherv1.UnsubscribeGithubWorkflowRunRequest{Subscriber: watcherWorkspace(subscriber.Record),
		Run: watcherpass.Translate(req.Msg.GetRun(), &watcherv1.GithubWorkflowRunRef{})})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// ListGithubWorkflowRunSubscriptions answers the workflow runs one workspace
// waits on.
func (s *server) ListGithubWorkflowRunSubscriptions(
	ctx context.Context,
	req *connect.Request[agentreplv1.ListGithubWorkflowRunSubscriptionsRequest],
) (*connect.Response[agentreplv1.ListGithubWorkflowRunSubscriptionsResponse], error) {
	const rpc = "ListGithubWorkflowRunSubscriptions"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ListGithubWorkflowRunSubscriptionsResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.ListGithubWorkflowRunSubscriptions(ctx, &watcherv1.ListGithubWorkflowRunSubscriptionsRequest{Subscriber: watcherWorkspace(subscriber.Record)})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// validateSubscribeGithubWorkflowRunRequest is
// SubscribeGithubWorkflowRunRequest's base function.
func validateSubscribeGithubWorkflowRunRequest(req *agentreplv1.SubscribeGithubWorkflowRunRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	switch run := req.GetRun().(type) {
	case *agentreplv1.SubscribeGithubWorkflowRunRequest_Url:
		if run.Url == "" {
			return invalid("url", "a run's address is not empty")
		}
	case *agentreplv1.SubscribeGithubWorkflowRunRequest_Named:
		return validateGithubWorkflowRunRef("named", run.Named)
	case *agentreplv1.SubscribeGithubWorkflowRunRequest_InSubscribersRepository:
		if run.InSubscribersRepository.GetRunId() == 0 {
			return invalid("in_subscribers_repository", "a run names its id")
		}
	default:
		return invalid("run", "a subscription names its run")
	}
	return nil
}

// validateGithubWorkflowRunRef refuses a ref missing any part.
func validateGithubWorkflowRunRef(field string, ref *agentreplv1.GithubWorkflowRunRef) *connect.Error {
	if ref.GetRepository().GetOwner() == "" || ref.GetRepository().GetRepo() == "" || ref.GetRunId() == 0 {
		return invalid(field, "a workflow run names its owner, repository and run id")
	}
	return nil
}
