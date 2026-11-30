package watcherpass

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"
	"agentrepl/proto/watcher/v1/watcherv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/watchkeys"
	"agent-repld/internal/wsm"
)

// opClient is the operation every failed call to the Watcher records under.
const opClient = "daemon.watcherpass.client"

// ErrUnavailable is a call the Watcher service did not answer.
var ErrUnavailable = errors.New("watcherpass: the Watcher service is unavailable")

// Registry is the part of the state client the passthrough reads: the
// directories the Watcher's answers name by id alone.
type Registry interface {
	ListWorkspaces(ctx context.Context) ([]wsm.Workspace, error)
	ListRepositories(ctx context.Context) ([]wsm.Repository, error)
}

// Client passes each agent API verb the Watcher owns through to it, and
// answers its answer as the agent API spells it, every workspace and
// repository ref given its directory.
//
// LOGGING OWNERSHIP. A call the Watcher does not answer is recorded here,
// once, at ERROR, and answered as a Connect Unavailable error naming
// ErrUnavailable: a Watcher that is down is published as such, never covered.
type Client struct {
	rpc      watcherv1connect.WatcherClient
	registry Registry
	log      dlog.Logger
}

// NewClient builds the passthrough over RPC (watcherrpc.Dial's).
func NewClient(rpc watcherv1connect.WatcherClient, registry Registry, log dlog.Logger) (*Client, error) {
	if rpc == nil || registry == nil || log == nil {
		return nil, errors.New("watcherpass: a Watcher client, a registry and a logger are required")
	}
	return &Client{rpc: rpc, registry: registry, log: log}, nil
}

// unavailable records a call the Watcher did not answer, and answers it as
// the caller's Connect error.
func (c *Client) unavailable(rpc string, err error) error {
	c.log.Error(opClient, "the Watcher service did not answer a passed-through call", dlog.Context{"rpc": rpc, "code": connect.CodeOf(err).String(), "cause": err.Error()})
	return connect.NewError(connect.CodeUnavailable, fmt.Errorf("%w: %s: %v", ErrUnavailable, rpc, err))
}

// dirs reads the registry's directories by id, for FillDirs.
func (c *Client) dirs(ctx context.Context) (Dirs, error) {
	workspaces, err := c.registry.ListWorkspaces(ctx)
	if err != nil {
		return Dirs{}, err
	}
	repositories, err := c.registry.ListRepositories(ctx)
	if err != nil {
		return Dirs{}, err
	}
	ws := make(map[string]string, len(workspaces))
	for _, w := range workspaces {
		ws[string(w.ID)] = w.Dir
	}
	repos := make(map[string]string, len(repositories))
	for _, r := range repositories {
		repos[string(r.ID)] = r.Dir
	}
	return Dirs{Workspace: func(id string) string { return ws[id] }, Repository: func(id string) string { return repos[id] }}, nil
}

// pass is every passthrough's one shape: REQ passed to the Watcher by CALL
// (the rpc named RPC), and its answer as its core mirror OUT, every ref given
// its directory. A call the Watcher does not answer is unavailable; a
// registry that cannot be read is recorded here and fails the call.
func pass[Req, WResp any, Resp protoMessage](ctx context.Context, c *Client, rpc string,
	call func(context.Context, *connect.Request[Req]) (*connect.Response[WResp], error), req *Req, out Resp) (Resp, error) {
	var none Resp
	resp, err := call(ctx, connect.NewRequest(req))
	if err != nil {
		return none, c.unavailable(rpc, err)
	}
	Translate(any(resp.Msg).(protoMessage), out)
	dirs, err := c.dirs(ctx)
	if err != nil {
		c.log.Error(opClient, "could not read the registry's directories for the Watcher's answer", dlog.Context{"rpc": rpc, "cause": err.Error()})
		return none, fmt.Errorf("watcherpass: read the registry's directories: %w", err)
	}
	FillDirs(out, dirs)
	return out, nil
}

// SubscribePullRequest passes SubscribePullRequest through.
func (c *Client) SubscribePullRequest(ctx context.Context, req *watcherv1.SubscribePullRequestRequest) (*agentreplv1.SubscribePullRequestResponse, error) {
	return pass(ctx, c, "SubscribePullRequest", c.rpc.SubscribePullRequest, req, &agentreplv1.SubscribePullRequestResponse{})
}

// UnsubscribePullRequest passes UnsubscribePullRequest through.
func (c *Client) UnsubscribePullRequest(ctx context.Context, req *watcherv1.UnsubscribePullRequestRequest) (*agentreplv1.UnsubscribePullRequestResponse, error) {
	return pass(ctx, c, "UnsubscribePullRequest", c.rpc.UnsubscribePullRequest, req, &agentreplv1.UnsubscribePullRequestResponse{})
}

// ListPullRequestSubscriptions passes ListPullRequestSubscriptions through.
func (c *Client) ListPullRequestSubscriptions(ctx context.Context, req *watcherv1.ListPullRequestSubscriptionsRequest) (*agentreplv1.ListPullRequestSubscriptionsResponse, error) {
	return pass(ctx, c, "ListPullRequestSubscriptions", c.rpc.ListPullRequestSubscriptions, req, &agentreplv1.ListPullRequestSubscriptionsResponse{})
}

// CommentOnPullRequest passes CommentOnPullRequest through.
func (c *Client) CommentOnPullRequest(ctx context.Context, req *watcherv1.CommentOnPullRequestRequest) (*agentreplv1.CommentOnPullRequestResponse, error) {
	return pass(ctx, c, "CommentOnPullRequest", c.rpc.CommentOnPullRequest, req, &agentreplv1.CommentOnPullRequestResponse{})
}

// SubscribeGithubMergeQueue passes SubscribeGithubMergeQueue through.
func (c *Client) SubscribeGithubMergeQueue(ctx context.Context, req *watcherv1.SubscribeGithubMergeQueueRequest) (*agentreplv1.SubscribeGithubMergeQueueResponse, error) {
	return pass(ctx, c, "SubscribeGithubMergeQueue", c.rpc.SubscribeGithubMergeQueue, req, &agentreplv1.SubscribeGithubMergeQueueResponse{})
}

// UnsubscribeGithubMergeQueue passes UnsubscribeGithubMergeQueue through.
func (c *Client) UnsubscribeGithubMergeQueue(ctx context.Context, req *watcherv1.UnsubscribeGithubMergeQueueRequest) (*agentreplv1.UnsubscribeGithubMergeQueueResponse, error) {
	return pass(ctx, c, "UnsubscribeGithubMergeQueue", c.rpc.UnsubscribeGithubMergeQueue, req, &agentreplv1.UnsubscribeGithubMergeQueueResponse{})
}

// ListGithubMergeQueueSubscriptions passes ListGithubMergeQueueSubscriptions through.
func (c *Client) ListGithubMergeQueueSubscriptions(ctx context.Context, req *watcherv1.ListGithubMergeQueueSubscriptionsRequest) (*agentreplv1.ListGithubMergeQueueSubscriptionsResponse, error) {
	return pass(ctx, c, "ListGithubMergeQueueSubscriptions", c.rpc.ListGithubMergeQueueSubscriptions, req, &agentreplv1.ListGithubMergeQueueSubscriptionsResponse{})
}

// SubscribeGithubWorkflowRun passes SubscribeGithubWorkflowRun through.
func (c *Client) SubscribeGithubWorkflowRun(ctx context.Context, req *watcherv1.SubscribeGithubWorkflowRunRequest) (*agentreplv1.SubscribeGithubWorkflowRunResponse, error) {
	return pass(ctx, c, "SubscribeGithubWorkflowRun", c.rpc.SubscribeGithubWorkflowRun, req, &agentreplv1.SubscribeGithubWorkflowRunResponse{})
}

// UnsubscribeGithubWorkflowRun passes UnsubscribeGithubWorkflowRun through.
func (c *Client) UnsubscribeGithubWorkflowRun(ctx context.Context, req *watcherv1.UnsubscribeGithubWorkflowRunRequest) (*agentreplv1.UnsubscribeGithubWorkflowRunResponse, error) {
	return pass(ctx, c, "UnsubscribeGithubWorkflowRun", c.rpc.UnsubscribeGithubWorkflowRun, req, &agentreplv1.UnsubscribeGithubWorkflowRunResponse{})
}

// ListGithubWorkflowRunSubscriptions passes ListGithubWorkflowRunSubscriptions through.
func (c *Client) ListGithubWorkflowRunSubscriptions(ctx context.Context, req *watcherv1.ListGithubWorkflowRunSubscriptionsRequest) (*agentreplv1.ListGithubWorkflowRunSubscriptionsResponse, error) {
	return pass(ctx, c, "ListGithubWorkflowRunSubscriptions", c.rpc.ListGithubWorkflowRunSubscriptions, req, &agentreplv1.ListGithubWorkflowRunSubscriptionsResponse{})
}

// SubscribeSlackThread passes SubscribeSlackThread through.
func (c *Client) SubscribeSlackThread(ctx context.Context, req *watcherv1.SubscribeSlackThreadRequest) (*agentreplv1.SubscribeSlackThreadResponse, error) {
	return pass(ctx, c, "SubscribeSlackThread", c.rpc.SubscribeSlackThread, req, &agentreplv1.SubscribeSlackThreadResponse{})
}

// UnsubscribeSlackThread passes UnsubscribeSlackThread through.
func (c *Client) UnsubscribeSlackThread(ctx context.Context, req *watcherv1.UnsubscribeSlackThreadRequest) (*agentreplv1.UnsubscribeSlackThreadResponse, error) {
	return pass(ctx, c, "UnsubscribeSlackThread", c.rpc.UnsubscribeSlackThread, req, &agentreplv1.UnsubscribeSlackThreadResponse{})
}

// SetSlackThreadMode passes SetSlackThreadMode through.
func (c *Client) SetSlackThreadMode(ctx context.Context, req *watcherv1.SetSlackThreadModeRequest) (*agentreplv1.SetSlackThreadModeResponse, error) {
	return pass(ctx, c, "SetSlackThreadMode", c.rpc.SetSlackThreadMode, req, &agentreplv1.SetSlackThreadModeResponse{})
}

// ListSlackThreadSubscriptions passes ListSlackThreadSubscriptions through.
func (c *Client) ListSlackThreadSubscriptions(ctx context.Context, req *watcherv1.ListSlackThreadSubscriptionsRequest) (*agentreplv1.ListSlackThreadSubscriptionsResponse, error) {
	return pass(ctx, c, "ListSlackThreadSubscriptions", c.rpc.ListSlackThreadSubscriptions, req, &agentreplv1.ListSlackThreadSubscriptionsResponse{})
}

// ReadSlackThread passes ReadSlackThread through.
func (c *Client) ReadSlackThread(ctx context.Context, req *watcherv1.ReadSlackThreadRequest) (*agentreplv1.ReadSlackThreadResponse, error) {
	return pass(ctx, c, "ReadSlackThread", c.rpc.ReadSlackThread, req, &agentreplv1.ReadSlackThreadResponse{})
}

// PostToSlackThread passes PostToSlackThread through.
func (c *Client) PostToSlackThread(ctx context.Context, req *watcherv1.PostToSlackThreadRequest) (*agentreplv1.PostToSlackThreadResponse, error) {
	return pass(ctx, c, "PostToSlackThread", c.rpc.PostToSlackThread, req, &agentreplv1.PostToSlackThreadResponse{})
}

// GetSlackStatus passes GetSlackStatus through.
func (c *Client) GetSlackStatus(ctx context.Context, req *watcherv1.GetSlackStatusRequest) (*agentreplv1.GetSlackStatusResponse, error) {
	return pass(ctx, c, "GetSlackStatus", c.rpc.GetSlackStatus, req, &agentreplv1.GetSlackStatusResponse{})
}

// UpdateSlackReactionSettings passes UpdateSlackReactionSettings through.
func (c *Client) UpdateSlackReactionSettings(ctx context.Context, req *watcherv1.UpdateSlackReactionSettingsRequest) (*agentreplv1.UpdateSlackReactionSettingsResponse, error) {
	return pass(ctx, c, "UpdateSlackReactionSettings", c.rpc.UpdateSlackReactionSettings, req, &agentreplv1.UpdateSlackReactionSettingsResponse{})
}

// ReconcileFollows wakes the Watcher to derive the follows from the daemon's
// tables now (workspace.WatcherFollows).
func (c *Client) ReconcileFollows(ctx context.Context) error {
	if _, err := c.rpc.ReconcileFollows(ctx, connect.NewRequest(&watcherv1.ReconcileFollowsRequest{})); err != nil {
		return c.unavailable("ReconcileFollows", err)
	}
	return nil
}

// SubscribeSlackThreadAtCreation subscribes WS, which a create is making for
// the thread URL, to it in MODE (workspace.WatcherFollows). A refusal is the
// create's failure: a workspace created to converse in a thread that never
// hears it is the failure, hidden.
func (c *Client) SubscribeSlackThreadAtCreation(ctx context.Context, ws wsm.Workspace, url string, mode wsm.SlackThreadMode) error {
	resp, err := c.SubscribeSlackThread(ctx, &watcherv1.SubscribeSlackThreadRequest{
		Subscriber: &watcherv1.Workspace{Id: string(ws.ID)}, SubscriberLife: &watcherv1.WorkspaceLife{Number: ws.Life},
		ThreadUrl: url, Mode: SlackModeWatcher(mode),
		Origin: &watcherv1.SlackThreadSubscriptionOrigin{Origin: &watcherv1.SlackThreadSubscriptionOrigin_Creation{Creation: &watcherv1.SlackThreadSubscriptionOriginCreation{}}},
	})
	if err != nil {
		return err
	}
	if refused := resp.GetError(); refused != nil {
		return fmt.Errorf("the Watcher refused the subscription: %v", refused)
	}
	return nil
}

// PullRequestSubscriptions answers every pull request WS follows, ended ones
// included, as the agent API spells each (workspace.WatcherFollows).
func (c *Client) PullRequestSubscriptions(ctx context.Context, ws ids.WorkspaceID) (map[wsm.PullRequestKey]*agentreplv1.PullRequestSubscription, error) {
	resp, err := c.ListPullRequestSubscriptions(ctx, &watcherv1.ListPullRequestSubscriptionsRequest{Subscriber: &watcherv1.Workspace{Id: string(ws)}})
	if err != nil {
		return nil, err
	}
	if refused := resp.GetError(); refused != nil {
		return nil, fmt.Errorf("the Watcher refused the list: %v", refused)
	}
	out := map[wsm.PullRequestKey]*agentreplv1.PullRequestSubscription{}
	for _, e := range resp.GetSuccess().GetSubscriptions() {
		ref := e.GetSubscription().GetPullRequest()
		out[wsm.PullRequestKey{Owner: ref.GetOwner(), Repo: ref.GetRepo(), Number: ref.GetNumber()}] = e.GetSubscription()
	}
	return out, nil
}

// SlackModeWatcher spells MODE as watcher.v1 does.
func SlackModeWatcher(mode wsm.SlackThreadMode) *watcherv1.SlackThreadMode {
	switch mode {
	case watchkeys.SlackThreadModeListen:
		return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Listen{Listen: &watcherv1.SlackThreadModeListen{}}}
	case watchkeys.SlackThreadModeRespond:
		return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Respond{Respond: &watcherv1.SlackThreadModeRespond{}}}
	case watchkeys.SlackThreadModeInteract:
		return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Interact{Interact: &watcherv1.SlackThreadModeInteract{}}}
	}
	panic(fmt.Sprintf("watcherpass: no Slack mode %q", mode))
}
