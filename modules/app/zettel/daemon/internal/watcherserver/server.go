// Package watcherserver is the Watcher service's own API
// (watcher.v1.Watcher), which the daemon calls to pass each agent API verb
// of the Watcher's features through.
//
// THE REQUEST IS RESOLVED, THE ANSWER IS THE WATCHER'S. The daemon resolves
// every reference its caller made (a workspace's id and life, a `#<number>`,
// a repository) and refuses what only it can before it calls; this package
// answers everything else, in watcher.v1's mirror of the public response.
//
// LOGGING OWNERSHIP. Every refusal is recorded here at INFO with its reason,
// every store failure by the store, and a failure this layer answers as a
// Connect error once here at ERROR.
package watcherserver

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	watcherv1 "zettel/proto/watcher/v1"
	"zettel/proto/watcher/v1/watcherv1connect"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/slackwatch"
	"zettel/daemon/internal/watcherstore"
)

// The operations this package records under.
const (
	opPullRequests = "watcher.server.pull_requests"
	opMergeQueues  = "watcher.server.github_merge_queues"
	opWorkflowRuns = "watcher.server.github_workflow_runs"
	opSlack        = "watcher.server.slack"
	opFollows      = "watcher.server.follows"
)

// PullRequests is the part of the pull-request watcher the server uses
// (prwatch.Watcher).
type PullRequests interface {
	Anchor(ctx context.Context, subscriber ids.WorkspaceID, pr watcherstore.PullRequestKey, events watcherstore.PullRequestEvents, origin watcherstore.PullRequestOrigin) (watcherstore.PullRequestSubscription, *watcherv1.PullRequestStatus, error)
	Comment(ctx context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey, inReplyTo *uint64, markdown string) (prwatch.Posted, error)
	AnchorQueue(ctx context.Context, subscriber ids.WorkspaceID, owner, repo, branch string) (watcherstore.GithubMergeQueueSubscription, *watcherv1.GithubMergeQueueStatus, watcherstore.GithubMergeQueueKey, error)
	ReadRun(ctx context.Context, run watcherstore.GithubWorkflowRunKey) (prwatch.Run, error)
	Reconcile(ctx context.Context) (watcherstore.FollowsReconciled, error)
	// Wake delivers every owed notice now, on the watcher's own loop.
	Wake()
}

// SlackThreads is the part of the Slack watcher the server uses
// (slackwatch.Watcher).
type SlackThreads interface {
	Subscribe(ctx context.Context, ws slackwatch.Workspace, url string, mode watcherstore.SlackThreadMode, origin watcherstore.SlackThreadOrigin) (watcherstore.SlackThreadSubscription, bool, error)
	Unsubscribe(ctx context.Context, ws slackwatch.Workspace, url string) (bool, bool, error)
	SetMode(ctx context.Context, ws slackwatch.Workspace, url string, mode watcherstore.SlackThreadMode) (watcherstore.SlackThreadSubscription, error)
	Post(ctx context.Context, ws slackwatch.Workspace, url, text string, force bool) (string, slackwatch.Posts, error)
	Read(ctx context.Context, ws ids.WorkspaceID, url string, limit int) (watcherstore.SlackThreadKey, []slackwatch.Message, error)
	Status(ctx context.Context) (slackwatch.Login, []watcherstore.SlackThreadSubscription, watcherstore.SlackReactionSettings, slackwatch.PollState, error)
}

// Store is the part of the Watcher's state the server reads and writes
// directly (watcherstore.Store).
type Store interface {
	Workspace(ctx context.Context, id ids.WorkspaceID) (watcherstore.WorkspaceRecord, error)
	SubscribePullRequest(ctx context.Context, sub watcherstore.PullRequestSubscription) (bool, error)
	UnsubscribePullRequest(ctx context.Context, subscriber ids.WorkspaceID, pr watcherstore.PullRequestKey) (bool, error)
	WorkspacePullRequestSubscriptions(ctx context.Context, subscriber ids.WorkspaceID) ([]watcherstore.PullRequestSubscription, error)
	SubscribeGithubMergeQueue(ctx context.Context, sub watcherstore.GithubMergeQueueSubscription) (bool, error)
	UnsubscribeGithubMergeQueue(ctx context.Context, subscriber ids.WorkspaceID, queue watcherstore.GithubMergeQueueKey) (bool, error)
	WorkspaceGithubMergeQueueSubscriptions(ctx context.Context, subscriber ids.WorkspaceID) ([]watcherstore.GithubMergeQueueSubscription, error)
	SubscribeGithubWorkflowRun(ctx context.Context, sub watcherstore.GithubWorkflowRunSubscription) (bool, error)
	UnsubscribeGithubWorkflowRun(ctx context.Context, subscriber ids.WorkspaceID, run watcherstore.GithubWorkflowRunKey) (bool, error)
	WorkspaceGithubWorkflowRunSubscriptions(ctx context.Context, subscriber ids.WorkspaceID) ([]watcherstore.GithubWorkflowRunSubscription, error)
	OweGithubWorkflowRunCompletion(ctx context.Context, c watcherstore.GithubWorkflowRunCompletion) (bool, error)
	WorkspaceSlackThreadSubscriptions(ctx context.Context, subscriber ids.WorkspaceID) ([]watcherstore.SlackThreadSubscription, error)
	SlackThreadSubscriptions(ctx context.Context) ([]watcherstore.SlackThreadSubscription, error)
	SetSlackReactionWatchUser(ctx context.Context, user string) (watcherstore.SlackReactionSettings, error)
	SetSlackReactionRepository(ctx context.Context, repo string) (watcherstore.SlackReactionSettings, error)
	BindSlackReaction(ctx context.Context, b watcherstore.SlackReactionBinding) (watcherstore.SlackReactionSettings, error)
	UnbindSlackReaction(ctx context.Context, emoji string) (watcherstore.SlackReactionSettings, error)
}

// Deps are the server's collaborators, all required.
type Deps struct {
	PullRequests PullRequests
	Slack        SlackThreads
	Store        Store
	Log          dlog.Logger
}

// Server serves watcher.v1.Watcher.
type Server struct{ deps Deps }

var _ watcherv1connect.WatcherHandler = (*Server)(nil)

// New builds the server, refusing a missing collaborator.
func New(deps Deps) (*Server, error) {
	if deps.PullRequests == nil || deps.Slack == nil || deps.Store == nil || deps.Log == nil {
		return nil, errors.New("watcherserver: every collaborator is required")
	}
	return &Server{deps: deps}, nil
}

// fail answers ERR as an internal Connect error, recorded once at ERROR.
func (s *Server) fail(op, rpc string, err error) error {
	s.deps.Log.Error(op, "the rpc failed", dlog.Context{"rpc": rpc, "cause": err.Error()})
	return connect.NewError(connect.CodeInternal, err)
}

// refused records a refusal at INFO under OP with its REASON.
func (s *Server) refused(op, rpc, reason string, fields dlog.Context) {
	s.deps.Log.Info(op, "refused the request", dlog.Merge(fields, dlog.Context{"rpc": rpc, "reason": reason}))
}

// invalid is a request a caller should never have made: the daemon resolves
// and validates every request before it calls.
func invalid(field, reason string) error {
	return connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: %s", field, reason))
}

// workspaceOf reads REF's id, refusing an unset one.
func workspaceOf(field string, ref *watcherv1.Workspace) (ids.WorkspaceID, error) {
	if ref.GetId() == "" {
		return "", invalid(field, "a request names its workspace's id")
	}
	return ids.WorkspaceID(ref.GetId()), nil
}

// lifeOf reads a request's resolved life, refusing an unset one.
func lifeOf(field string, life *watcherv1.WorkspaceLife) (watcherstore.Life, error) {
	if life == nil {
		return 0, invalid(field, "a subscribe names the life its subscriber was resolved in")
	}
	return watcherstore.Life(life.GetNumber()), nil
}

// subscriberGone answers which refusal a store's ERR is: closed (true) or
// unknown (false), and whether it is either.
func subscriberGone(err error) (closed, gone bool) {
	switch {
	case errors.Is(err, watcherstore.ErrSubscriberClosed):
		return true, true
	case errors.Is(err, watcherstore.ErrNotFound):
		return false, true
	}
	return false, false
}
