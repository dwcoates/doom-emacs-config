package main

import (
	"bytes"
	"context"
	"errors"
	"io"
	"slices"
	"strings"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/encoding/protojson"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	"agentrepl/proto/agentrepl/v1/agentreplv1connect"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/agentverbs"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/workspace"
	"agent-repld/internal/workspacefind"
	"agent-repld/internal/workspacesubs"
	"agent-repld/internal/wsm"
)

// cliClient is a daemon client that records every request and answers the
// scripted responses.
type cliClient struct {
	agentreplv1connect.AgentReplClient
	requests []proto.Message
	err      error
	status   *agentreplv1.GetWorkspaceStatusResponse
	// gathered and gatherStatus answer GatherWorkspaces and GetGatherStatus,
	// an empty answer when nil.
	gathered     *agentreplv1.GatherWorkspacesResponse
	gatherStatus *agentreplv1.GetGatherStatusResponse
	create       *agentreplv1.CreateWorkspaceResponse
	// creates, when set, answers each CreateWorkspace in turn, before create.
	creates []*agentreplv1.CreateWorkspaceResponse
	// createErr, when set, fails CreateWorkspace alone, so the reads a
	// create makes first still answer.
	createErr error
	finish    *agentreplv1.FinishWorkspaceResponse
	// retargeted and oneShot script SetWorkspaceParent's and
	// SetWorkspaceOneShot's answers; nil answers an empty success.
	retargeted *agentreplv1.SetWorkspaceParentResponse
	oneShot    *agentreplv1.SetWorkspaceOneShotResponse
	queues     *agentreplv1.GetMergeQueueStatusResponse
	// summary answers GetMergeQueueSummary, a one-line success when nil.
	summary *agentreplv1.GetMergeQueueSummaryResponse
	// interrupted answers Interrupt, an empty answer when nil.
	interrupted *agentreplv1.InterruptResponse
	// found answers FindWorkspaces, an empty complete find when nil.
	found *agentreplv1.FindWorkspacesResponse
	// logSites answers ListLogSites, an empty whole success when nil.
	logSites *agentreplv1.ListLogSitesResponse
	// located answers LocateWorkspace.
	located *agentreplv1.LocateWorkspaceResponse
	// arrangement answers GetSidebarArrangement; arrange answers
	// ArrangeSidebar, a success when nil.
	arrangement *agentreplv1.GetSidebarArrangementResponse
	arrange     *agentreplv1.ArrangeSidebarResponse
	// registered answers RegisterRepository, a new repository's success when nil.
	registered *agentreplv1.RegisterRepositoryResponse
	// forgotten answers ForgetRepository, an empty success when nil.
	forgotten *agentreplv1.ForgetRepositoryResponse
	// remote answers UpdateRemoteControlMode, a success when nil.
	remote *agentreplv1.UpdateRemoteControlModeResponse
	// topbar answers the topbar setters (topbarsettings_test.go), a success when a field is nil.
	topbar topbarAnswers
	// treeWrap answers UpdateTreeWrapColumns, a success when nil.
	treeWrap *agentreplv1.UpdateTreeWrapColumnsResponse
	// prompted answers SubmitPrompt, an empty answer when nil.
	prompted *agentreplv1.SubmitPromptResponse
	// withdrawn answers WithdrawWorkspaceFinish, an empty answer when nil.
	withdrawn *agentreplv1.WithdrawWorkspaceFinishResponse
}

func (c *cliClient) RegisterRepository(_ context.Context, req *connect.Request[agentreplv1.RegisterRepositoryRequest]) (*connect.Response[agentreplv1.RegisterRepositoryResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.registered != nil {
		return connect.NewResponse(c.registered), nil
	}
	return connect.NewResponse(registerSuccess(false)), nil
}

func (c *cliClient) ForgetRepository(_ context.Context, req *connect.Request[agentreplv1.ForgetRepositoryRequest]) (*connect.Response[agentreplv1.ForgetRepositoryResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.forgotten != nil {
		return connect.NewResponse(c.forgotten), nil
	}
	return connect.NewResponse(&agentreplv1.ForgetRepositoryResponse{Result: &agentreplv1.ForgetRepositoryResponse_Success{Success: &agentreplv1.ForgetRepositorySuccess{}}}), nil
}

func registerSuccess(alreadyKnown bool) *agentreplv1.RegisterRepositoryResponse {
	return &agentreplv1.RegisterRepositoryResponse{Result: &agentreplv1.RegisterRepositoryResponse_Success{Success: &agentreplv1.RegisterRepositorySuccess{
		Repository: &workspacev1.RepositoryRef{Id: "repo-9", Dir: "/repos/new"}, AlreadyKnown: alreadyKnown}}}
}

func (c *cliClient) GetSidebarArrangement(_ context.Context, req *connect.Request[agentreplv1.GetSidebarArrangementRequest]) (*connect.Response[agentreplv1.GetSidebarArrangementResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(c.arrangement), nil
}

func (c *cliClient) ArrangeSidebar(_ context.Context, req *connect.Request[agentreplv1.ArrangeSidebarRequest]) (*connect.Response[agentreplv1.ArrangeSidebarResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.arrange != nil {
		return connect.NewResponse(c.arrange), nil
	}
	return connect.NewResponse(&agentreplv1.ArrangeSidebarResponse{Result: &agentreplv1.ArrangeSidebarResponse_Success{Success: &agentreplv1.ArrangeSidebarSuccess{}}}), nil
}

func (c *cliClient) record(req proto.Message) error {
	c.requests = append(c.requests, req)
	return c.err
}

func (c *cliClient) CreateWorkspace(_ context.Context, req *connect.Request[agentreplv1.CreateWorkspaceRequest]) (*connect.Response[agentreplv1.CreateWorkspaceResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.createErr != nil {
		return nil, c.createErr
	}
	if len(c.creates) > 0 {
		next := c.creates[0]
		c.creates = c.creates[1:]
		return connect.NewResponse(next), nil
	}
	if c.create != nil {
		return connect.NewResponse(c.create), nil
	}
	return connect.NewResponse(&agentreplv1.CreateWorkspaceResponse{Result: &agentreplv1.CreateWorkspaceResponse_Success{Success: &agentreplv1.CreateWorkspaceSuccess{}}}), nil
}

func (c *cliClient) FinishWorkspace(_ context.Context, req *connect.Request[agentreplv1.FinishWorkspaceRequest]) (*connect.Response[agentreplv1.FinishWorkspaceResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.finish != nil {
		return connect.NewResponse(c.finish), nil
	}
	return connect.NewResponse(&agentreplv1.FinishWorkspaceResponse{Result: &agentreplv1.FinishWorkspaceResponse_Success{Success: &agentreplv1.FinishWorkspaceSuccess{Outcome: &agentreplv1.FinishWorkspaceSuccess_Queued{Queued: &agentreplv1.FinishWorkspaceSuccessQueued{}}}}}), nil
}

func (c *cliClient) GetWorkspaceStatus(_ context.Context, req *connect.Request[agentreplv1.GetWorkspaceStatusRequest]) (*connect.Response[agentreplv1.GetWorkspaceStatusResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.status != nil {
		return connect.NewResponse(c.status), nil
	}
	return connect.NewResponse(&agentreplv1.GetWorkspaceStatusResponse{Result: &agentreplv1.GetWorkspaceStatusResponse_Success{Success: &agentreplv1.GetWorkspaceStatusSuccess{
		Status: &agentreplv1.WorkspaceStatus{Repository: &workspacev1.RepositoryRef{Id: "repo-1"}}}}}), nil
}

func (c *cliClient) SetWorkspaceBacklogged(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceBackloggedRequest]) (*connect.Response[agentreplv1.SetWorkspaceBackloggedResponse], error) {
	return connect.NewResponse(&agentreplv1.SetWorkspaceBackloggedResponse{}), c.record(req.Msg)
}

func (c *cliClient) SetWorkspaceParent(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceParentRequest]) (*connect.Response[agentreplv1.SetWorkspaceParentResponse], error) {
	if c.retargeted != nil {
		return connect.NewResponse(c.retargeted), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.SetWorkspaceParentResponse{}), c.record(req.Msg)
}

func (c *cliClient) SetWorkspaceOneShot(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceOneShotRequest]) (*connect.Response[agentreplv1.SetWorkspaceOneShotResponse], error) {
	if c.oneShot != nil {
		return connect.NewResponse(c.oneShot), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.SetWorkspaceOneShotResponse{}), c.record(req.Msg)
}

func (c *cliClient) SetWorkspaceCorrespondence(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceCorrespondenceRequest]) (*connect.Response[agentreplv1.SetWorkspaceCorrespondenceResponse], error) {
	return connect.NewResponse(&agentreplv1.SetWorkspaceCorrespondenceResponse{}), c.record(req.Msg)
}

func (c *cliClient) ChangeWorkspaceLinks(_ context.Context, req *connect.Request[agentreplv1.ChangeWorkspaceLinksRequest]) (*connect.Response[agentreplv1.ChangeWorkspaceLinksResponse], error) {
	return connect.NewResponse(&agentreplv1.ChangeWorkspaceLinksResponse{}), c.record(req.Msg)
}

func (c *cliClient) SubmitPrompt(_ context.Context, req *connect.Request[agentreplv1.SubmitPromptRequest]) (*connect.Response[agentreplv1.SubmitPromptResponse], error) {
	if c.prompted != nil {
		return connect.NewResponse(c.prompted), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.SubmitPromptResponse{}), c.record(req.Msg)
}

func (c *cliClient) GatherWorkspaces(_ context.Context, req *connect.Request[agentreplv1.GatherWorkspacesRequest]) (*connect.Response[agentreplv1.GatherWorkspacesResponse], error) {
	if c.gathered != nil {
		return connect.NewResponse(c.gathered), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.GatherWorkspacesResponse{}), c.record(req.Msg)
}

func (c *cliClient) GetGatherStatus(_ context.Context, req *connect.Request[agentreplv1.GetGatherStatusRequest]) (*connect.Response[agentreplv1.GetGatherStatusResponse], error) {
	if c.gatherStatus != nil {
		return connect.NewResponse(c.gatherStatus), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.GetGatherStatusResponse{}), c.record(req.Msg)
}

func (c *cliClient) WithdrawWorkspaceFinish(_ context.Context, req *connect.Request[agentreplv1.WithdrawWorkspaceFinishRequest]) (*connect.Response[agentreplv1.WithdrawWorkspaceFinishResponse], error) {
	if c.withdrawn != nil {
		return connect.NewResponse(c.withdrawn), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.WithdrawWorkspaceFinishResponse{}), c.record(req.Msg)
}

func (c *cliClient) KillWorkspace(_ context.Context, req *connect.Request[agentreplv1.KillWorkspaceRequest]) (*connect.Response[agentreplv1.KillWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.KillWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) SelectWorkspace(_ context.Context, req *connect.Request[agentreplv1.SelectWorkspaceRequest]) (*connect.Response[agentreplv1.SelectWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.SelectWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) RestartWorkspace(_ context.Context, req *connect.Request[agentreplv1.RestartWorkspaceRequest]) (*connect.Response[agentreplv1.RestartWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.RestartWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) ParkWorkspace(_ context.Context, req *connect.Request[agentreplv1.ParkWorkspaceRequest]) (*connect.Response[agentreplv1.ParkWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.ParkWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) Interrupt(_ context.Context, req *connect.Request[agentreplv1.InterruptRequest]) (*connect.Response[agentreplv1.InterruptResponse], error) {
	if c.interrupted != nil {
		return connect.NewResponse(c.interrupted), c.record(req.Msg)
	}
	return connect.NewResponse(&agentreplv1.InterruptResponse{}), c.record(req.Msg)
}

func (c *cliClient) SubscribeWorkspace(_ context.Context, req *connect.Request[agentreplv1.SubscribeWorkspaceRequest]) (*connect.Response[agentreplv1.SubscribeWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.SubscribeWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) SubscribePullRequest(_ context.Context, req *connect.Request[agentreplv1.SubscribePullRequestRequest]) (*connect.Response[agentreplv1.SubscribePullRequestResponse], error) {
	return connect.NewResponse(&agentreplv1.SubscribePullRequestResponse{}), c.record(req.Msg)
}

func (c *cliClient) UnsubscribePullRequest(_ context.Context, req *connect.Request[agentreplv1.UnsubscribePullRequestRequest]) (*connect.Response[agentreplv1.UnsubscribePullRequestResponse], error) {
	return connect.NewResponse(&agentreplv1.UnsubscribePullRequestResponse{}), c.record(req.Msg)
}

func (c *cliClient) SubscribeGithubMergeQueue(_ context.Context, req *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest]) (*connect.Response[agentreplv1.SubscribeGithubMergeQueueResponse], error) {
	return connect.NewResponse(&agentreplv1.SubscribeGithubMergeQueueResponse{}), c.record(req.Msg)
}

func (c *cliClient) UnsubscribeGithubMergeQueue(_ context.Context, req *connect.Request[agentreplv1.UnsubscribeGithubMergeQueueRequest]) (*connect.Response[agentreplv1.UnsubscribeGithubMergeQueueResponse], error) {
	return connect.NewResponse(&agentreplv1.UnsubscribeGithubMergeQueueResponse{}), c.record(req.Msg)
}

func (c *cliClient) SubscribeGithubWorkflowRun(_ context.Context, req *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest]) (*connect.Response[agentreplv1.SubscribeGithubWorkflowRunResponse], error) {
	return connect.NewResponse(&agentreplv1.SubscribeGithubWorkflowRunResponse{}), c.record(req.Msg)
}

func (c *cliClient) UnsubscribeGithubWorkflowRun(_ context.Context, req *connect.Request[agentreplv1.UnsubscribeGithubWorkflowRunRequest]) (*connect.Response[agentreplv1.UnsubscribeGithubWorkflowRunResponse], error) {
	return connect.NewResponse(&agentreplv1.UnsubscribeGithubWorkflowRunResponse{}), c.record(req.Msg)
}

func (c *cliClient) ListGithubWorkflowRunSubscriptions(_ context.Context, req *connect.Request[agentreplv1.ListGithubWorkflowRunSubscriptionsRequest]) (*connect.Response[agentreplv1.ListGithubWorkflowRunSubscriptionsResponse], error) {
	return connect.NewResponse(&agentreplv1.ListGithubWorkflowRunSubscriptionsResponse{}), c.record(req.Msg)
}

func (c *cliClient) ListGithubMergeQueueSubscriptions(_ context.Context, req *connect.Request[agentreplv1.ListGithubMergeQueueSubscriptionsRequest]) (*connect.Response[agentreplv1.ListGithubMergeQueueSubscriptionsResponse], error) {
	return connect.NewResponse(&agentreplv1.ListGithubMergeQueueSubscriptionsResponse{}), c.record(req.Msg)
}

func (c *cliClient) ListPullRequestSubscriptions(_ context.Context, req *connect.Request[agentreplv1.ListPullRequestSubscriptionsRequest]) (*connect.Response[agentreplv1.ListPullRequestSubscriptionsResponse], error) {
	return connect.NewResponse(&agentreplv1.ListPullRequestSubscriptionsResponse{}), c.record(req.Msg)
}

func (c *cliClient) CommentOnPullRequest(_ context.Context, req *connect.Request[agentreplv1.CommentOnPullRequestRequest]) (*connect.Response[agentreplv1.CommentOnPullRequestResponse], error) {
	return connect.NewResponse(&agentreplv1.CommentOnPullRequestResponse{}), c.record(req.Msg)
}

func (c *cliClient) OpenExternal(_ context.Context, req *connect.Request[agentreplv1.OpenExternalRequest]) (*connect.Response[agentreplv1.OpenExternalResponse], error) {
	return connect.NewResponse(&agentreplv1.OpenExternalResponse{}), c.record(req.Msg)
}

func (c *cliClient) NotifyWorkspace(_ context.Context, req *connect.Request[agentreplv1.NotifyWorkspaceRequest]) (*connect.Response[agentreplv1.NotifyWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.NotifyWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) KeepLiveWorkspace(_ context.Context, req *connect.Request[agentreplv1.KeepLiveWorkspaceRequest]) (*connect.Response[agentreplv1.KeepLiveWorkspaceResponse], error) {
	return connect.NewResponse(&agentreplv1.KeepLiveWorkspaceResponse{}), c.record(req.Msg)
}

func (c *cliClient) SetWorkspaceModel(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceModelRequest]) (*connect.Response[agentreplv1.SetWorkspaceModelResponse], error) {
	return connect.NewResponse(&agentreplv1.SetWorkspaceModelResponse{}), c.record(req.Msg)
}

func (c *cliClient) PassColdGate(_ context.Context, req *connect.Request[agentreplv1.PassColdGateRequest]) (*connect.Response[agentreplv1.PassColdGateResponse], error) {
	return connect.NewResponse(&agentreplv1.PassColdGateResponse{}), c.record(req.Msg)
}

func (c *cliClient) EvaluateInEditor(_ context.Context, req *connect.Request[agentreplv1.EvaluateInEditorRequest]) (*connect.Response[agentreplv1.EvaluateInEditorResponse], error) {
	return connect.NewResponse(&agentreplv1.EvaluateInEditorResponse{}), c.record(req.Msg)
}

func (c *cliClient) UpdateDeployHold(_ context.Context, req *connect.Request[agentreplv1.UpdateDeployHoldRequest]) (*connect.Response[agentreplv1.UpdateDeployHoldResponse], error) {
	return connect.NewResponse(&agentreplv1.UpdateDeployHoldResponse{}), c.record(req.Msg)
}

func (c *cliClient) UpdateProductionPause(_ context.Context, req *connect.Request[agentreplv1.UpdateProductionPauseRequest]) (*connect.Response[agentreplv1.UpdateProductionPauseResponse], error) {
	return connect.NewResponse(&agentreplv1.UpdateProductionPauseResponse{}), c.record(req.Msg)
}

func (c *cliClient) PruneStorage(_ context.Context, req *connect.Request[agentreplv1.PruneStorageRequest]) (*connect.Response[agentreplv1.PruneStorageResponse], error) {
	return connect.NewResponse(&agentreplv1.PruneStorageResponse{}), c.record(req.Msg)
}

func (c *cliClient) ReapWorktrees(_ context.Context, req *connect.Request[agentreplv1.ReapWorktreesRequest]) (*connect.Response[agentreplv1.ReapWorktreesResponse], error) {
	return connect.NewResponse(&agentreplv1.ReapWorktreesResponse{}), c.record(req.Msg)
}

func (c *cliClient) RollOutLanding(_ context.Context, req *connect.Request[agentreplv1.RollOutLandingRequest]) (*connect.Response[agentreplv1.RollOutLandingResponse], error) {
	return connect.NewResponse(&agentreplv1.RollOutLandingResponse{}), c.record(req.Msg)
}

func (c *cliClient) FindWorkspaces(_ context.Context, req *connect.Request[agentreplv1.FindWorkspacesRequest]) (*connect.Response[agentreplv1.FindWorkspacesResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.found != nil {
		return connect.NewResponse(c.found), nil
	}
	return connect.NewResponse(&agentreplv1.FindWorkspacesResponse{Result: &agentreplv1.FindWorkspacesResponse_Success{Success: &agentreplv1.FindWorkspacesSuccess{
		Extent: &agentreplv1.FindWorkspacesSuccess_Complete{Complete: &agentreplv1.FindWorkspacesSuccessComplete{}}}}}), nil
}

func (c *cliClient) LocateWorkspace(_ context.Context, req *connect.Request[agentreplv1.LocateWorkspaceRequest]) (*connect.Response[agentreplv1.LocateWorkspaceResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(c.located), nil
}

func (c *cliClient) ListMergeLandings(_ context.Context, req *connect.Request[agentreplv1.ListMergeLandingsRequest]) (*connect.Response[agentreplv1.ListMergeLandingsResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(&agentreplv1.ListMergeLandingsResponse{Result: &agentreplv1.ListMergeLandingsResponse_Success{Success: &agentreplv1.ListMergeLandingsSuccess{}}}), nil
}

func (c *cliClient) GetMergeQueueSummary(_ context.Context, req *connect.Request[agentreplv1.GetMergeQueueSummaryRequest]) (*connect.Response[agentreplv1.GetMergeQueueSummaryResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.summary != nil {
		return connect.NewResponse(c.summary), nil
	}
	return connect.NewResponse(&agentreplv1.GetMergeQueueSummaryResponse{Result: &agentreplv1.GetMergeQueueSummaryResponse_Success{
		Success: &agentreplv1.GetMergeQueueSummarySuccess{Text: "Queue: running\n\nMerge queue lead: idle\n"}}}), nil
}

func (c *cliClient) RecordDirectLanding(_ context.Context, req *connect.Request[agentreplv1.RecordDirectLandingRequest]) (*connect.Response[agentreplv1.RecordDirectLandingResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(&agentreplv1.RecordDirectLandingResponse{Result: &agentreplv1.RecordDirectLandingResponse_Success{Success: &agentreplv1.RecordDirectLandingSuccess{}}}), nil
}

func (c *cliClient) GetMergeQueueStatus(_ context.Context, req *connect.Request[agentreplv1.GetMergeQueueStatusRequest]) (*connect.Response[agentreplv1.GetMergeQueueStatusResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.queues != nil {
		return connect.NewResponse(c.queues), nil
	}
	return connect.NewResponse(&agentreplv1.GetMergeQueueStatusResponse{Result: &agentreplv1.GetMergeQueueStatusResponse_Success{Success: &agentreplv1.GetMergeQueueStatusSuccess{}}}), nil
}

func (c *cliClient) UpdateMergeQueue(_ context.Context, req *connect.Request[agentreplv1.UpdateMergeQueueRequest]) (*connect.Response[agentreplv1.UpdateMergeQueueResponse], error) {
	return connect.NewResponse(&agentreplv1.UpdateMergeQueueResponse{}), c.record(req.Msg)
}

func (c *cliClient) RequeueMerge(_ context.Context, req *connect.Request[agentreplv1.RequeueMergeRequest]) (*connect.Response[agentreplv1.RequeueMergeResponse], error) {
	return connect.NewResponse(&agentreplv1.RequeueMergeResponse{}), c.record(req.Msg)
}

func (c *cliClient) DiscardMerge(_ context.Context, req *connect.Request[agentreplv1.DiscardMergeRequest]) (*connect.Response[agentreplv1.DiscardMergeResponse], error) {
	return connect.NewResponse(&agentreplv1.DiscardMergeResponse{}), c.record(req.Msg)
}

// cliFixture is a daemon serving a roster of the calling workspace "caller"
// at /wt/caller, its peer "peer" at /wt/peer, and two workspaces named "twin".
type cliFixture struct {
	client *cliClient
	cwd    string
	out    bytes.Buffer
	errOut bytes.Buffer
	// dialOptions counts the client options the command dialed with.
	dialOptions int
	// dialed is every address the command dialed, in order.
	dialed []string
	// unrostered are workspaces the registry holds and the roster leaves
	// out, such as a backlogged workspace.
	unrostered []*frontendv1.RosterRow
	// locateErr fails every locate.
	locateErr error
	// located records every locate asked, in order.
	located []*agentreplv1.LocateWorkspaceRequest
	// stdin is what the command reads from standard input.
	stdin string
	// sessionDir is the session's AGENT_REPL_WORKSPACE_DIR, empty for none.
	sessionDir string
	// worktrees are the git worktrees' roots beyond the workspaces' own
	// directories, every one of which is a root.
	worktrees []string
	// home answers the user's home directory; nil answers /home/u.
	home func() (string, error)
}

// cliNow is the instant the fixture's commands read as now.
var cliNow = time.Date(2026, 10, 26, 12, 0, 0, 0, time.UTC)

// homeDir is the fixture's cliDeps.home: home when set, else /home/u.
func (f *cliFixture) homeDir() (string, error) {
	if f.home != nil {
		return f.home()
	}
	return "/home/u", nil
}

func newCLIFixture() *cliFixture {
	return &cliFixture{client: &cliClient{}, cwd: "/wt/caller/src"}
}

func cliRow(id, dir, name string) *frontendv1.RosterRow {
	return &frontendv1.RosterRow{Workspace: &frontendv1.RosterRowWorkspace{Workspace: &workspacev1.WorkspaceRef{Id: id, Dir: dir}},
		Name: &frontendv1.RosterRowName{Text: name}}
}

// locateOver is a cliDeps.locate answering as a registry holding ROWS, every
// one open, would: through the daemon's own matching (workspacefind.Locate).
func locateOver(rows ...*frontendv1.RosterRow) func(context.Context, agentreplv1connect.AgentReplClient, *agentreplv1.LocateWorkspaceRequest) ([]*workspacev1.WorkspaceRef, error) {
	return func(_ context.Context, _ agentreplv1connect.AgentReplClient, req *agentreplv1.LocateWorkspaceRequest) ([]*workspacev1.WorkspaceRef, error) {
		var records []wsm.WorkspaceHead
		for _, row := range rows {
			ref := row.GetWorkspace().GetWorkspace()
			records = append(records, wsm.Workspace{ID: wsm.WorkspaceID(ref.GetId()), Dir: ref.GetDir(), Name: row.GetName().GetText()}.Head())
		}
		by := workspacefind.LocateBy{Name: req.GetNamed().GetName(), At: req.GetAt().GetDir(), Containing: req.GetContaining().GetDir()}
		var refs []*workspacev1.WorkspaceRef
		for _, ws := range workspacefind.Locate(workspacefind.Candidates{Workspaces: records}, &frontendv1.RosterPush{}, by) {
			refs = append(refs, ws.Ref())
		}
		return refs, nil
	}
}

// rowDirs are ROWS' workspace directories.
func rowDirs(rows []*frontendv1.RosterRow) []string {
	var dirs []string
	for _, row := range rows {
		dirs = append(dirs, row.GetWorkspace().GetWorkspace().GetDir())
	}
	return dirs
}

// cliRows are the fixture's rostered workspaces: the caller, its peer and two
// twins.
func cliRows() []*frontendv1.RosterRow {
	return []*frontendv1.RosterRow{cliRow("ws-caller", "/wt/caller", "caller"), cliRow("ws-peer", "/wt/peer", "peer"),
		cliRow("ws-twin-1", "/wt/twin-1", "twin"), cliRow("ws-twin-2", "/wt/twin-2", "twin")}
}

func (f *cliFixture) run(noun string, args ...string) int {
	deps := cliDeps{
		address: func(string) (string, error) { return "127.0.0.1:1", nil },
		client: func(address string, options ...connect.ClientOption) agentreplv1connect.AgentReplClient {
			f.dialed = append(f.dialed, address)
			f.dialOptions = len(options)
			return f.client
		},
		roster: func(context.Context, agentreplv1connect.AgentReplClient) (*frontendv1.WorkspaceRoster, error) {
			return roster(cliRows()...), nil
		},
		locate: func(ctx context.Context, client agentreplv1connect.AgentReplClient, req *agentreplv1.LocateWorkspaceRequest) ([]*workspacev1.WorkspaceRef, error) {
			f.located = append(f.located, req)
			if f.locateErr != nil {
				return nil, f.locateErr
			}
			return locateOver(append(cliRows(), f.unrostered...)...)(ctx, client, req)
		},
		getwd: func() (string, error) { return f.cwd, nil },
		getenv: func(name string) string {
			if name == shimclient.EnvWorkspaceDir {
				return f.sessionDir
			}
			return ""
		},
		isWorktreeRoot: worktreeRoots(append(rowDirs(append(cliRows(), f.unrostered...)), f.worktrees...)...),
		mintKey:        func(prefix string) (string, error) { return prefix + "-1", nil },
		now:            func() time.Time { return cliNow },
		home:           f.homeDir,
		stdin:          strings.NewReader(f.stdin),
	}
	return runNoun(context.Background(), noun, args, deps, &f.out, &f.errOut)
}

// only answers the one request the client was sent, of type T.
// requestsOf answers every request of type T the fixture's client received,
// in order.
func requestsOf[T proto.Message](f *cliFixture) []T {
	var found []T
	for _, req := range f.client.requests {
		if typed, ok := req.(T); ok {
			found = append(found, typed)
		}
	}
	return found
}

func only[T proto.Message](t *testing.T, f *cliFixture) T {
	t.Helper()
	var found []T
	for _, req := range f.client.requests {
		if typed, ok := req.(T); ok {
			found = append(found, typed)
		}
	}
	if len(found) != 1 {
		t.Fatalf("requests = %v, want exactly one %T", f.client.requests, *new(T))
	}
	return found[0]
}

func TestANounWithNoCommandPrintsItsCommands(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "teleport")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "agent-repld workspace create") {
		t.Fatalf("exit %d, stderr %q; want the usage of every command", code, f.errOut.String())
	}
}

func TestCreateSendsEveryChoiceItNames(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "child", "-parent", "peer",
		"-context", "fork", "-fork", "here", "-prompt", "fix the parser")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	req := only[*agentreplv1.CreateWorkspaceRequest](t, f)
	if req.GetRepository().GetId() != "repo-1" || req.GetRequester().GetWorkspace().GetWorkspace().GetId() != "ws-caller" {
		t.Errorf("repository %v requester %v, want the caller's", req.GetRepository(), req.GetRequester())
	}
	child := req.GetStandard().GetRelationship().GetChild()
	if child.GetParent().GetId() != "ws-peer" || req.GetContextOrigin().GetFork().GetWorkspace().GetId() != "ws-caller" {
		t.Errorf("create = %v, want a child of peer forking the caller", req)
	}
	if req.GetStandard().LandingTarget != nil {
		t.Errorf("landing target = %v, want unset for the relationship's default", req.GetStandard().GetLandingTarget())
	}
}

func TestCreateSendsTheTranscriptItForks(t *testing.T) {
	tests := []struct {
		name     string
		args     []string
		wantPath string
		wantErr  string
	}{
		{name: "an absolute path", args: []string{"-transcript", "/accounts/personal/projects/-w/s.jsonl"}, wantPath: "/accounts/personal/projects/-w/s.jsonl"},
		{name: "a path relative to the working directory", args: []string{"-transcript", "../s.jsonl"}, wantPath: "/wt/caller/s.jsonl"},
		{name: "no path", wantErr: "names the transcript it forks with -transcript"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			args := append([]string{"create", "-repository", "here", "-relationship", "peer", "-context", "transcript", "-name", "restored"}, tt.args...)

			// Act
			code := f.run(workspaceNoun, args...)

			// Assert
			if tt.wantErr != "" {
				for _, req := range f.client.requests {
					if _, created := req.(*agentreplv1.CreateWorkspaceRequest); created {
						t.Fatalf("sent %v, want no create for a usage failure", req)
					}
				}
				if code == exitSuccess || !strings.Contains(f.errOut.String(), tt.wantErr) {
					t.Fatalf("exit %d, stderr %q; want the usage failure %q", code, f.errOut.String(), tt.wantErr)
				}
				return
			}
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := only[*agentreplv1.CreateWorkspaceRequest](t, f).GetContextOrigin().GetTranscript().GetPath(); got != tt.wantPath {
				t.Fatalf("transcript = %q, want %q", got, tt.wantPath)
			}
		})
	}
}

func TestCreateSendsTheNameItNamesInEitherForm(t *testing.T) {
	tests := []struct {
		name    string
		args    []string
		formGot func(*agentreplv1.CreateWorkspaceRequest) *string
	}{
		{name: "a standard create",
			args:    []string{"-prompt", "fix the parser"},
			formGot: func(r *agentreplv1.CreateWorkspaceRequest) *string { return r.GetStandard().Name }},
		{name: "a one-shot",
			args:    []string{"-one-shot", "-prompt", "fix the parser"},
			formGot: func(r *agentreplv1.CreateWorkspaceRequest) *string { return r.GetOneShot().Name }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			args := append([]string{"create", "-repository", "here", "-relationship", "peer", "-context", "fresh", "-name", "parser-fix"}, tt.args...)

			// Act
			code := f.run(workspaceNoun, args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := tt.formGot(only[*agentreplv1.CreateWorkspaceRequest](t, f)); got == nil || *got != "parser-fix" {
				t.Fatalf("name = %v, want parser-fix carried by the form", got)
			}
		})
	}
}

func TestCreateSendsNoNameItWasNotGiven(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh", "-one-shot", "-prompt", "fix the parser")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if req := only[*agentreplv1.CreateWorkspaceRequest](t, f); req.GetOneShot().Name != nil {
		t.Fatalf("name = %q, want unset so the daemon mints one", req.GetOneShot().GetName())
	}
}

func TestCreateSendsAPriorityItNames(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh", "-priority", "p1")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if req := only[*agentreplv1.CreateWorkspaceRequest](t, f); req.GetPriority().GetP1() == nil {
		t.Fatalf("priority = %v, want p1", req.GetPriority())
	}
}

func TestCreateSendsNoPriorityItWasNotGiven(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if req := only[*agentreplv1.CreateWorkspaceRequest](t, f); req.Priority != nil {
		t.Fatalf("priority = %v, want unset", req.GetPriority())
	}
}

func TestCreateSendsTheSlackOriginItNames(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want *agentreplv1.CreateWorkspaceSlackOrigin
	}{
		{name: "a slack thread is the origin", args: []string{"-slack-thread", "https://w.slack.com/archives/C1/p1730000000123456"},
			want: &agentreplv1.CreateWorkspaceSlackOrigin{ThreadUrl: "https://w.slack.com/archives/C1/p1730000000123456"}},
		{name: "no slack thread names no origin", args: nil, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create", "-repository", "here", "-relationship", "peer", "-context", "fresh"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if req := only[*agentreplv1.CreateWorkspaceRequest](t, f); !proto.Equal(req.GetSlackOrigin(), tt.want) {
				t.Fatalf("slack origin = %v, want %v", req.GetSlackOrigin(), tt.want)
			}
		})
	}
}

func TestCreateStatesItsOriginator(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want *agentreplv1.WorkspaceOriginator
	}{
		{name: "the emoji-ack system says so", args: []string{"-originator", "emoji-ack", "-slack-thread", "https://w.slack.com/archives/C1/p1730000000123456"},
			want: &agentreplv1.WorkspaceOriginator{Originator: &agentreplv1.WorkspaceOriginator_EmojiAck{EmojiAck: &agentreplv1.WorkspaceOriginatorEmojiAck{}}}},
		{name: "unnamed is the user or a workspace", args: nil,
			want: &agentreplv1.WorkspaceOriginator{Originator: &agentreplv1.WorkspaceOriginator_UserOrWorkspace{UserOrWorkspace: &agentreplv1.WorkspaceOriginatorUserOrWorkspace{}}}},
		{name: "a slack thread alone is still the user or a workspace", args: []string{"-slack-thread", "https://w.slack.com/archives/C1/p1730000000123456"},
			want: &agentreplv1.WorkspaceOriginator{Originator: &agentreplv1.WorkspaceOriginator_UserOrWorkspace{UserOrWorkspace: &agentreplv1.WorkspaceOriginatorUserOrWorkspace{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create", "-repository", "here", "-relationship", "peer", "-context", "fresh"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if req := only[*agentreplv1.CreateWorkspaceRequest](t, f); !proto.Equal(req.GetOriginator(), tt.want) {
				t.Fatalf("originator = %v, want %v", req.GetOriginator(), tt.want)
			}
		})
	}
}

func TestCreateRefusesAnUnknownOriginator(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh", "-originator", "emoji")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), "-originator is emoji-ack or user-or-workspace") {
		t.Fatalf("exit %d, requests %v, stderr %q; want a usage failure naming the spellings", code, f.client.requests, f.errOut.String())
	}
}

func TestCreateSendsBornBackloggedOnlyWhenAsked(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want *bool
	}{
		{name: "-backlogged is born backlogged", args: []string{"-backlogged"}, want: boolPtr(true)},
		{name: "unnamed is unset", args: nil, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create", "-repository", "here", "-relationship", "peer", "-context", "fresh"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := only[*agentreplv1.CreateWorkspaceRequest](t, f).Backlogged; (got == nil) != (tt.want == nil) || (got != nil && *got != *tt.want) {
				t.Fatalf("backlogged = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestCreateSendsThePlacementItNames(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want *agentreplv1.CreateWorkspacePlacement
		// wantPeer is whether the create is a member of its repository's
		// space, filed by the placement.
		wantPeer bool
	}{
		{name: "a new subsection, made with the workspace in it", args: []string{"-relationship", "child", "-parent", "auth", "-new-subsection"},
			want:     &agentreplv1.CreateWorkspacePlacement{Target: &agentreplv1.CreateWorkspacePlacement_NewSubsection{NewSubsection: &agentreplv1.CreateWorkspaceNewSubsection{Name: "auth"}}},
			wantPeer: true},
		{name: "a peer, placed nowhere", args: []string{"-relationship", "peer"}, wantPeer: true},
		{name: "a child of a space or a workspace, placed nowhere", args: []string{"-relationship", "child", "-parent", "peer"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create", "-repository", "here", "-context", "fresh"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.CreateWorkspaceRequest](t, f)
			if got := req.GetPlacement(); !proto.Equal(got, tt.want) {
				t.Fatalf("placement = %v, want %v", got, tt.want)
			}
			if peer := req.GetStandard().GetRelationship().GetPeer() != nil; peer != tt.wantPeer {
				t.Fatalf("relationship = %v, want peer %v", req.GetStandard().GetRelationship(), tt.wantPeer)
			}
		})
	}
}

func TestCreateRefusesAPlacementFlagMisuse(t *testing.T) {
	tests := []struct {
		name    string
		args    []string
		wantErr string
	}{
		{name: "a new subsection for a peer", args: []string{"-relationship", "peer", "-new-subsection"}, wantErr: "a peer has no -parent"},
		{name: "a new subsection with no name", args: []string{"-relationship", "child", "-new-subsection"}, wantErr: "a child names its -parent"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create", "-repository", "here", "-context", "fresh"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(requestsOf[*agentreplv1.CreateWorkspaceRequest](f)) != 0 || !strings.Contains(f.errOut.String(), tt.wantErr) {
				t.Fatalf("exit %d, stderr %q; want a usage failure saying %q and no create", code, f.errOut.String(), tt.wantErr)
			}
		})
	}
}

func TestCreateRefusesAnUnnamedChoice(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no relationship", args: []string{"-repository", "here", "-context", "fresh"}},
		{name: "an unknown relationship", args: []string{"-repository", "here", "-relationship", "sibling", "-context", "fresh"}},
		{name: "a peer with a parent", args: []string{"-repository", "here", "-relationship", "peer", "-parent", "peer", "-context", "fresh"}},
		{name: "the retired owner notice", args: []string{"-repository", "here", "-relationship", "child", "-parent", "peer", "-context", "fresh", "-owner-notice", "the fix"}},
		{name: "no context", args: []string{"-repository", "here", "-relationship", "peer"}},
		{name: "a child with no parent", args: []string{"-repository", "here", "-relationship", "child", "-context", "fresh"}},
		{name: "a one-shot with no prompt", args: []string{"-repository", "here", "-relationship", "peer", "-context", "fresh", "-one-shot"}},
		{name: "an unknown priority", args: []string{"-repository", "here", "-relationship", "peer", "-context", "fresh", "-priority", "urgent"}},
		{name: "a cleared priority, which a create has none to clear", args: []string{"-repository", "here", "-relationship", "peer", "-context", "fresh", "-priority", "none"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) > 1 {
				t.Fatalf("exit %d, requests %v; want a usage failure sending no create", code, f.client.requests)
			}
		})
	}
}

func TestACommandOutsideAnyWorkspaceIsRefusedUnlessTheUserAsks(t *testing.T) {
	tests := []struct {
		name   string
		asUser bool
		want   int
	}{
		{name: "an agent outside any workspace", want: exitFailure},
		{name: "the user", asUser: true, want: exitSuccess},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.cwd = "/elsewhere"
			args := []string{"finished", "peer", "-placement", "back"}
			if tt.asUser {
				args = append(args, "-as-user")
			}

			// Act
			code := f.run(workspaceNoun, args...)

			// Assert
			if code != tt.want {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.want)
			}
			if tt.asUser && only[*agentreplv1.FinishWorkspaceRequest](t, f).GetRequester().GetUser() == nil {
				t.Error("the deploy was not asked as the user")
			}
		})
	}
}

func TestAWorkspaceIsNamedByNameDirectoryOrHere(t *testing.T) {
	tests := []struct {
		name string
		arg  string
		cwd  string
		want string
		code int
	}{
		{name: "by name", arg: "peer", want: "ws-peer", code: exitSuccess},
		{name: "by directory", arg: "/wt/peer", want: "ws-peer", code: exitSuccess},
		{name: "here", arg: here, want: "ws-caller", code: exitSuccess},
		{name: "a name two workspaces share", arg: "twin", code: exitFailure},
		{name: "a name nobody has", arg: "ghost", code: exitFailure},
		{name: "an unrostered workspace by name", arg: "merge", want: "ws-merge", code: exitSuccess},
		{name: "an unrostered workspace by directory", arg: "/wt/merge", want: "ws-merge", code: exitSuccess},
		{name: "here in an unrostered workspace's worktree", arg: here, cwd: "/wt/merge/daemon", want: "ws-merge", code: exitSuccess},
		{name: "here outside every worktree", arg: here, cwd: "/elsewhere", code: exitFailure},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.unrostered = []*frontendv1.RosterRow{cliRow("ws-merge", "/wt/merge", "merge")}
			if tt.cwd != "" {
				f.cwd = tt.cwd
			}

			// Act
			code := f.run(workspaceNoun, "status", tt.arg)

			// Assert
			if code != tt.code {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.code)
			}
			if tt.want != "" && only[*agentreplv1.GetWorkspaceStatusRequest](t, f).GetWorkspace().GetId() != tt.want {
				t.Errorf("status of %v, want %s", f.client.requests, tt.want)
			}
		})
	}
}

func TestAWorkspaceTheDaemonCannotLocateFailsTheCommand(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.locateErr = errors.New("daemon gone")

	// Act
	code := f.run(workspaceNoun, "status", "peer")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "locate the workspace: daemon gone") {
		t.Fatalf("exit %d, stderr %q; want the locate's failure", code, f.errOut.String())
	}
	if len(f.client.requests) != 0 {
		t.Fatalf("requests = %v, want none sent for a workspace never located", f.client.requests)
	}
}

func TestLocateWorkspacesAnswersTheDaemonsWorkspaces(t *testing.T) {
	tests := []struct {
		name    string
		resp    *agentreplv1.LocateWorkspaceResponse
		err     error
		want    []string
		wantErr string
	}{
		{name: "a success", resp: &agentreplv1.LocateWorkspaceResponse{Result: &agentreplv1.LocateWorkspaceResponse_Success{Success: &agentreplv1.LocateWorkspaceSuccess{
			Workspaces: []*workspacev1.WorkspaceRef{{Id: "ws-merge", Dir: "/wt/merge"}}}}}, want: []string{"ws-merge"}},
		{name: "an answer with no outcome", resp: &agentreplv1.LocateWorkspaceResponse{}, wantErr: "carried no outcome"},
		{name: "a failed call", err: errors.New("daemon gone"), wantErr: "daemon gone"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			client := &cliClient{located: tt.resp, err: tt.err}

			// Act
			refs, err := locateWorkspaces(context.Background(), client, &agentreplv1.LocateWorkspaceRequest{})

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("locateWorkspaces = %v, %v; want %q", refs, err, tt.wantErr)
				}
				return
			}
			if err != nil || len(refs) != 1 || refs[0].GetId() != tt.want[0] {
				t.Fatalf("locateWorkspaces = %v, %v; want %v", refs, err, tt.want)
			}
		})
	}
}

func TestFinishedNamesItsPlacement(t *testing.T) {
	tests := []struct {
		name   string
		args   []string
		code   int
		front  bool
		behind string
		none   bool
	}{
		{name: "at the front", args: []string{"here", "-placement", "front"}, code: exitSuccess, front: true},
		{name: "behind a named merge", args: []string{"here", "-placement", "behind=two"}, code: exitSuccess, behind: "two"},
		{name: "behind no merge", args: []string{"here", "-placement", "behind="}, code: exitFailure},
		{name: "with an unknown placement", args: []string{"here", "-placement", "middle"}, code: exitFailure},
		{name: "with no placement, which a direct landing names and the daemon judges", args: []string{"here"}, code: exitSuccess, none: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"finished"}, tt.args...)...)

			// Assert
			if code != tt.code {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.code)
			}
			if tt.front && only[*agentreplv1.FinishWorkspaceRequest](t, f).GetLand().GetPlacement().GetFront() == nil {
				t.Error("the deploy was not placed at the front")
			}
			if tt.behind != "" && only[*agentreplv1.FinishWorkspaceRequest](t, f).GetLand().GetPlacement().GetBehind().GetMerge() != tt.behind {
				t.Errorf("the deploy was not placed behind %s", tt.behind)
			}
			if tt.none && only[*agentreplv1.FinishWorkspaceRequest](t, f).GetLand().GetPlacement() != nil {
				t.Error("a finish naming no placement sent one")
			}
		})
	}
}

func TestARefusedAnswerExitsRefusedAndAFailedCallFails(t *testing.T) {
	tests := []struct {
		name string
		edit func(c *cliClient)
		want int
	}{
		{name: "a refusal", edit: func(c *cliClient) {
			c.finish = &agentreplv1.FinishWorkspaceResponse{Result: &agentreplv1.FinishWorkspaceResponse_Error{Error: &agentreplv1.FinishWorkspaceError{}}}
		}, want: exitRefused},
		{name: "a failed call", edit: func(c *cliClient) { c.err = errors.New("unavailable") }, want: exitFailure},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			tt.edit(f.client)

			// Act
			code := f.run(workspaceNoun, "finished", "here", "-placement", "back")

			// Assert
			if code != tt.want {
				t.Fatalf("exit %d, want %d", code, tt.want)
			}
		})
	}
}

func TestSetSendsOneCallPerSettingInOrder(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "set", "here", "-backlogged", "-one-shot", "-await", "peer")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	var kinds []string
	for _, req := range f.client.requests {
		kinds = append(kinds, string(req.ProtoReflect().Descriptor().Name()))
	}
	want := "SetWorkspaceBackloggedRequest SetWorkspaceOneShotRequest SetWorkspaceCorrespondenceRequest"
	if got := strings.Join(kinds, " "); !strings.HasSuffix(got, want) {
		t.Fatalf("requests = %s, want ...%s", got, want)
	}
	if only[*agentreplv1.SetWorkspaceCorrespondenceRequest](t, f).GetAwaiting().GetAwaited().GetId() != "ws-peer" {
		t.Error("the workspace does not await peer")
	}
}

func TestSetRefusesASettingSetBothWays(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "set", "here", "-one-shot", "-not-one-shot")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 {
		t.Fatalf("exit %d, requests %v; want a usage failure and nothing sent", code, f.client.requests)
	}
}

func (c *cliClient) SetWorkspaceName(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceNameRequest]) (*connect.Response[agentreplv1.SetWorkspaceNameResponse], error) {
	return connect.NewResponse(&agentreplv1.SetWorkspaceNameResponse{}), c.record(req.Msg)
}

func (c *cliClient) SetWorkspaceSummary(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceSummaryRequest]) (*connect.Response[agentreplv1.SetWorkspaceSummaryResponse], error) {
	return connect.NewResponse(&agentreplv1.SetWorkspaceSummaryResponse{}), c.record(req.Msg)
}

func (c *cliClient) SetWorkspaceActivity(_ context.Context, req *connect.Request[agentreplv1.SetWorkspaceActivityRequest]) (*connect.Response[agentreplv1.SetWorkspaceActivityResponse], error) {
	return connect.NewResponse(&agentreplv1.SetWorkspaceActivityResponse{}), c.record(req.Msg)
}

func TestActivitySendsTheActivityForTheNamedWorkspace(t *testing.T) {
	tests := []struct {
		name   string
		ws     string
		wantID string
	}{
		{name: "the calling workspace, as here", ws: "here", wantID: "ws-caller"},
		{name: "a workspace named by its roster name", ws: "peer", wantID: "ws-peer"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "activity", tt.ws, "-text", "Fixed the footer.")

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.SetWorkspaceActivityRequest](t, f)
			if req.GetWorkspace().GetId() != tt.wantID || req.GetActivity() != "Fixed the footer." {
				t.Errorf("request = %v, want %s with its activity", req, tt.wantID)
			}
		})
	}
}

func TestActivityRefusesAMisspelledCall(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no text", args: []string{"activity", "here"}},
		{name: "a positional word", args: []string{"activity", "here", "-text", "Fixed the footer.", "extra"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, requests %v; want a usage failure and nothing sent", code, f.client.requests)
			}
		})
	}
}

func TestSummarySendsTheSummaryForTheNamedWorkspace(t *testing.T) {
	tests := []struct {
		name   string
		ws     string
		wantID string
	}{
		{name: "the calling workspace, as here", ws: "here", wantID: "ws-caller"},
		{name: "a workspace named by its roster name", ws: "peer", wantID: "ws-peer"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "summary", tt.ws, "-long", "The footer stalls. Fix it.", "-short", "Fix the footer")

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.SetWorkspaceSummaryRequest](t, f)
			if req.GetWorkspace().GetId() != tt.wantID || req.GetLongSummary() != "The footer stalls. Fix it." || req.GetShortSummary() != "Fix the footer" {
				t.Errorf("request = %v, want %s summarized with both parts", req, tt.wantID)
			}
		})
	}
}

func TestSummaryRefusesAMisspelledCall(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no parts", args: []string{"summary", "here"}},
		{name: "no long summary", args: []string{"summary", "here", "-short", "Fix the footer"}},
		{name: "no short summary", args: []string{"summary", "here", "-long", "The footer stalls. Fix it."}},
		{name: "the retired -text flag", args: []string{"summary", "here", "-text", "Fix the footer"}},
		{name: "a positional word", args: []string{"summary", "here", "-long", "The footer stalls. Fix it.", "-short", "Fix the footer", "extra"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, requests %v; want a usage failure and nothing sent", code, f.client.requests)
			}
		})
	}
}

func TestSetNameSendsTheRename(t *testing.T) {
	tests := []struct {
		name   string
		ws     string
		wantID string
	}{
		{name: "the calling workspace, as here", ws: "here", wantID: "ws-caller"},
		{name: "a workspace named by its roster name", ws: "peer", wantID: "ws-peer"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "set", tt.ws, "-name", "better-name")

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.SetWorkspaceNameRequest](t, f)
			if req.GetWorkspace().GetId() != tt.wantID || req.GetName() != "better-name" {
				t.Errorf("request = %v, want %s renamed better-name", req, tt.wantID)
			}
		})
	}
}

func (c *cliClient) UpdateRemoteControlMode(_ context.Context, req *connect.Request[agentreplv1.UpdateRemoteControlModeRequest]) (*connect.Response[agentreplv1.UpdateRemoteControlModeResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.remote != nil {
		return connect.NewResponse(c.remote), nil
	}
	return connect.NewResponse(&agentreplv1.UpdateRemoteControlModeResponse{Result: &agentreplv1.UpdateRemoteControlModeResponse_Success{
		Success: &agentreplv1.UpdateRemoteControlModeSuccess{On: req.Msg.GetOn() != nil}}}), nil
}

func (c *cliClient) UpdateTreeWrapColumns(_ context.Context, req *connect.Request[agentreplv1.UpdateTreeWrapColumnsRequest]) (*connect.Response[agentreplv1.UpdateTreeWrapColumnsResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	if c.treeWrap != nil {
		return connect.NewResponse(c.treeWrap), nil
	}
	return connect.NewResponse(&agentreplv1.UpdateTreeWrapColumnsResponse{Result: &agentreplv1.UpdateTreeWrapColumnsResponse_Success{
		Success: &agentreplv1.UpdateTreeWrapColumnsSuccess{Standing: &agentreplv1.UpdateTreeWrapColumnsSuccess_Auto{Auto: &agentreplv1.UpdateTreeWrapColumnsStandingAuto{}}}}}), nil
}

func (c *cliClient) UpdateQueueBypassMode(_ context.Context, req *connect.Request[agentreplv1.UpdateQueueBypassModeRequest]) (*connect.Response[agentreplv1.UpdateQueueBypassModeResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(&agentreplv1.UpdateQueueBypassModeResponse{Result: &agentreplv1.UpdateQueueBypassModeResponse_Success{
		Success: &agentreplv1.UpdateQueueBypassModeSuccess{On: req.Msg.GetOn() != nil}}}), nil
}

func TestSetQueueBypassSendsTheModeAndTheNamedContext(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want *agentreplv1.UpdateQueueBypassModeRequest
	}{
		{name: "on naming no context", args: []string{"-queue-bypass", "on"},
			want: &agentreplv1.UpdateQueueBypassModeRequest{Action: &agentreplv1.UpdateQueueBypassModeRequest_On{On: &agentreplv1.UpdateQueueBypassModeOn{}}}},
		{name: "off", args: []string{"-queue-bypass", "off"},
			want: &agentreplv1.UpdateQueueBypassModeRequest{Action: &agentreplv1.UpdateQueueBypassModeRequest_Off{Off: &agentreplv1.UpdateQueueBypassModeOff{}}}},
		{name: "on with full main context", args: []string{"-queue-bypass", "on", "-context", "full"},
			want: bypassOnWith(&frontendv1.TopbarQueueBypassContext{Context: &frontendv1.TopbarQueueBypassContext_FullMain{FullMain: &frontendv1.TopbarQueueBypassContextFullMain{}}})},
		{name: "on with compacted main context", args: []string{"-queue-bypass", "on", "-context", "compacted"},
			want: bypassOnWith(&frontendv1.TopbarQueueBypassContext{Context: &frontendv1.TopbarQueueBypassContext_CompactedMain{CompactedMain: &frontendv1.TopbarQueueBypassContextCompactedMain{}}})},
		{name: "on with existing bypass context", args: []string{"-queue-bypass", "on", "-context", "existing"},
			want: bypassOnWith(&frontendv1.TopbarQueueBypassContext{Context: &frontendv1.TopbarQueueBypassContext_Existing{Existing: &frontendv1.TopbarQueueBypassContextExisting{}}})},
		{name: "on with existing plus compacted main context", args: []string{"-queue-bypass", "on", "-context", "existing-plus-compacted"},
			want: bypassOnWith(&frontendv1.TopbarQueueBypassContext{Context: &frontendv1.TopbarQueueBypassContext_ExistingPlusCompactedMain{ExistingPlusCompactedMain: &frontendv1.TopbarQueueBypassContextExistingPlusCompactedMain{}}})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"set", "peer"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.UpdateQueueBypassModeRequest](t, f)
			tt.want.Workspace = req.GetWorkspace()
			if req.GetWorkspace().GetId() != "ws-peer" || !proto.Equal(req, tt.want) {
				t.Errorf("request = %v, want %v for ws-peer", req, tt.want)
			}
		})
	}
}

// bypassOnWith is an on request naming CONTEXT.
func bypassOnWith(named *frontendv1.TopbarQueueBypassContext) *agentreplv1.UpdateQueueBypassModeRequest {
	return &agentreplv1.UpdateQueueBypassModeRequest{Action: &agentreplv1.UpdateQueueBypassModeRequest_On{On: &agentreplv1.UpdateQueueBypassModeOn{Context: named}}}
}

func TestSetQueueBypassRefusesAMisusedFlag(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "a toggle, which is the editor's", args: []string{"-queue-bypass", "toggle"}, want: "-queue-bypass is on or off"},
		{name: "an unknown context", args: []string{"-queue-bypass", "on", "-context", "half"}, want: "-context is full, compacted, existing or existing-plus-compacted"},
		{name: "a context with off", args: []string{"-queue-bypass", "off", "-context", "full"}, want: "-context is named only with -queue-bypass on"},
		{name: "a context with no mode", args: []string{"-context", "full"}, want: "-context is named only with -queue-bypass on"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"set", "peer"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), tt.want) {
				t.Fatalf("exit %d, requests %v, stderr %q; want a usage failure naming %q and nothing sent", code, f.client.requests, f.errOut.String(), tt.want)
			}
		})
	}
}

func TestSetRemoteControlSendsTheModeForTheNamedWorkspace(t *testing.T) {
	tests := []struct {
		name   string
		ws     string
		mode   string
		wantID string
		wantOn bool
	}{
		{name: "another workspace by its name, on", ws: "peer", mode: "on", wantID: "ws-peer", wantOn: true},
		{name: "another workspace by its directory, off", ws: "/wt/peer", mode: "off", wantID: "ws-peer"},
		{name: "the calling workspace, as here", ws: "here", mode: "on", wantID: "ws-caller", wantOn: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "set", tt.ws, "-remote-control", tt.mode)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.UpdateRemoteControlModeRequest](t, f)
			if req.GetWorkspace().GetId() != tt.wantID || (req.GetOn() != nil) != tt.wantOn || (req.GetOff() != nil) == tt.wantOn {
				t.Errorf("request = %v, want %s turned %s", req, tt.wantID, tt.mode)
			}
			if !strings.Contains(f.out.String(), `"success"`) {
				t.Errorf("printed %q, want the daemon's success", f.out.String())
			}
		})
	}
}

func TestSetRemoteControlRefusesAModeItDoesNotKnow(t *testing.T) {
	tests := []struct {
		name string
		mode string
	}{
		{name: "a toggle, which is the editor's", mode: "toggle"},
		{name: "a misspelling", mode: "yes"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "set", "peer", "-remote-control", tt.mode)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), "-remote-control is on or off") {
				t.Fatalf("exit %d, requests %v, stderr %q; want a usage failure and nothing sent", code, f.client.requests, f.errOut.String())
			}
		})
	}
}

func TestSetRemoteControlFailsOnAWorkspaceTheRosterLacks(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "set", "nobody", "-remote-control", "on")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), `no workspace or space named "nobody"`) {
		t.Fatalf("exit %d, requests %v, stderr %q; want the unknown name and nothing sent", code, f.client.requests, f.errOut.String())
	}
}

func TestSetRemoteControlPrintsTheDaemonsTypedRefusal(t *testing.T) {
	tests := []struct {
		name  string
		cause *agentreplv1.UpdateRemoteControlModeError
		want  string
	}{
		{name: "a workspace the daemon does not know", cause: &agentreplv1.UpdateRemoteControlModeError{
			Cause: &agentreplv1.UpdateRemoteControlModeError_UnknownWorkspace{UnknownWorkspace: &agentreplv1.UpdateRemoteControlModeUnknownWorkspace{}}}, want: `"unknownWorkspace"`},
		{name: "the vendor's refusal with its detail", cause: &agentreplv1.UpdateRemoteControlModeError{
			Cause: &agentreplv1.UpdateRemoteControlModeError_VendorRefused{VendorRefused: &agentreplv1.UpdateRemoteControlModeVendorRefused{Detail: "disabled by policy"}}}, want: "disabled by policy"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.remote = &agentreplv1.UpdateRemoteControlModeResponse{Result: &agentreplv1.UpdateRemoteControlModeResponse_Error{Error: tt.cause}}

			// Act
			code := f.run(workspaceNoun, "set", "peer", "-remote-control", "on")

			// Assert
			if code != exitRefused || !strings.Contains(f.out.String(), tt.want) {
				t.Fatalf("exit %d, printed %q; want exit %d and %s printed", code, f.out.String(), exitRefused, tt.want)
			}
		})
	}
}

func TestSetRemoteControlDryRunSendsNothing(t *testing.T) {
	// Arrange: the dry run's interceptor stops the change as errDryRun.
	f := newCLIFixture()
	f.client.err = errDryRun

	// Act
	code := f.run(workspaceNoun, "set", "peer", "-remote-control", "on", "-dry-run")

	// Assert
	if code != exitSuccess || f.dialOptions != 1 {
		t.Fatalf("exit %d, dial options %d; want success with the dry run's interceptor installed", code, f.dialOptions)
	}
	if f.out.Len() != 0 {
		t.Errorf("printed %q, want no answer from a request that was never sent", f.out.String())
	}
}

func TestSetTreeWrapSendsTheWidthForTheNamedWorkspace(t *testing.T) {
	tests := []struct {
		name        string
		ws          string
		value       string
		wantID      string
		wantColumns uint32
		wantClear   bool
	}{
		{name: "another workspace by its name, a phone width", ws: "peer", value: "40", wantID: "ws-peer", wantColumns: 40},
		{name: "the calling workspace, as here", ws: "here", value: "60", wantID: "ws-caller", wantColumns: 60},
		{name: "auto clears the width", ws: "peer", value: "auto", wantID: "ws-peer", wantClear: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "set", tt.ws, "-tree-wrap", tt.value)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.UpdateTreeWrapColumnsRequest](t, f)
			if req.GetWorkspace().GetId() != tt.wantID || (req.GetClear() != nil) != tt.wantClear || req.GetSet().GetColumns() != tt.wantColumns {
				t.Errorf("request = %v, want %s set to %s", req, tt.wantID, tt.value)
			}
		})
	}
}

func TestSetTreeWrapRefusesAValueItDoesNotKnow(t *testing.T) {
	tests := []struct {
		name  string
		value string
	}{
		{name: "words", value: "narrow"},
		{name: "a negative count", value: "-40"},
		{name: "a fraction", value: "40.5"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "set", "peer", "-tree-wrap="+tt.value)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), "-tree-wrap is auto or a whole number of columns") {
				t.Fatalf("exit %d, requests %v, stderr %q; want a usage failure and nothing sent", code, f.client.requests, f.errOut.String())
			}
		})
	}
}

func TestSetTreeWrapPrintsTheDaemonsRangeRefusal(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.treeWrap = &agentreplv1.UpdateTreeWrapColumnsResponse{Result: &agentreplv1.UpdateTreeWrapColumnsResponse_Error{
		Error: &agentreplv1.UpdateTreeWrapColumnsError{Cause: &agentreplv1.UpdateTreeWrapColumnsError_InvalidColumns{
			InvalidColumns: &agentreplv1.UpdateTreeWrapColumnsInvalidColumns{Requested: 5, Minimum: 20, Maximum: 200}}}}}

	// Act
	code := f.run(workspaceNoun, "set", "peer", "-tree-wrap", "5")

	// Assert
	if code != exitRefused || !strings.Contains(f.out.String(), "invalidColumns") {
		t.Fatalf("exit %d, printed %q; want exit %d and the range refusal printed", code, f.out.String(), exitRefused)
	}
}

func TestLinkSendsTheChange(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want *agentreplv1.ChangeWorkspaceLinksRequest
	}{
		{name: "-url with -label and -owned sets an owned link", args: []string{"-url", "https://example.com/pr/3", "-label", "The pull request", "-owned"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Set{
				Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: "https://example.com/pr/3", Label: "The pull request", Ownership: workspace.LinkOwnershipView(true)}}}},
		{name: "-url with -label and -reference sets a reference", args: []string{"-url", "https://example.com/t/3", "-label", "The tracking ticket", "-reference"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Set{
				Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: "https://example.com/t/3", Label: "The tracking ticket", Ownership: workspace.LinkOwnershipView(false)}}}},
		{name: "-announces with -owned names the link it announces", args: []string{"-url", "https://w.slack.com/archives/C1/p1", "-label", "The pull request's announcement", "-owned", "-announces", "https://example.com/pr/3"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Set{
				Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: "https://w.slack.com/archives/C1/p1", Label: "The pull request's announcement", Ownership: &agentreplv1.WorkspaceLinkOwnership{
					Ownership: &agentreplv1.WorkspaceLinkOwnership_Owned{Owned: &agentreplv1.WorkspaceLinkOwned{Announces: &agentreplv1.WorkspaceLinkAnnouncement{Url: "https://example.com/pr/3"}}}}}}}},
		{name: "-remove removes one", args: []string{"-remove", "https://example.com/pr/3"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Remove{
				Remove: &agentreplv1.ChangeWorkspaceLinksRemove{Url: "https://example.com/pr/3"}}}},
		{name: "-show repeated names each shown link in order", args: []string{"-show", "https://a", "-show", "https://b"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Show{
				Show: &agentreplv1.ChangeWorkspaceLinksShow{Urls: []string{"https://a", "https://b"}}}}},
		{name: "-clear clears them", args: []string{"-clear"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Clear{
				Clear: &agentreplv1.ChangeWorkspaceLinksClear{}}}},
		{name: "-relabel pairs each url with the -to after it, in order",
			args: []string{"-relabel", "https://a", "-to", "Game Review with Marcos", "-relabel", "https://b", "-to", "Game Review with Dmitry"},
			want: &agentreplv1.ChangeWorkspaceLinksRequest{Change: &agentreplv1.ChangeWorkspaceLinksRequest_Relabel{
				Relabel: &agentreplv1.ChangeWorkspaceLinksRelabel{Labels: []*agentreplv1.ChangeWorkspaceLinksRelabeling{
					{Url: "https://a", Label: "Game Review with Marcos"}, {Url: "https://b", Label: "Game Review with Dmitry"}}}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"link", "here"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.ChangeWorkspaceLinksRequest](t, f)
			if req.GetWorkspace() == nil {
				t.Error("the request names no workspace")
			}
			req.Workspace = nil
			if !proto.Equal(req, tt.want) {
				t.Errorf("request = %v, want %v", req, tt.want)
			}
		})
	}
}

func TestLinkRefusesAMalformedChange(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no change", args: nil},
		{name: "a url with no label", args: []string{"-url", "https://example.com", "-owned"}},
		{name: "a set naming no ownership", args: []string{"-url", "https://example.com", "-label", "The design doc"}},
		{name: "a set naming both ownerships", args: []string{"-url", "https://example.com", "-label", "The design doc", "-owned", "-reference"}},
		{name: "an ownership beside a removal", args: []string{"-remove", "https://a", "-owned"}},
		{name: "a label with no url", args: []string{"-label", "The design doc"}},
		{name: "two changes at once", args: []string{"-remove", "https://a", "-clear"}},
		{name: "a reference that announces", args: []string{"-url", "https://w.slack.com/archives/C1/p1", "-label", "The announcement", "-reference", "-announces", "https://example.com/pr/3"}},
		{name: "an announcement beside a removal", args: []string{"-remove", "https://a", "-announces", "https://b"}},
		{name: "a positional argument", args: []string{"-clear", "extra"}},
		{name: "a -relabel with no -to", args: []string{"-relabel", "https://a"}},
		{name: "a -to with no -relabel before it", args: []string{"-to", "The design doc", "-relabel", "https://a"}},
		{name: "two -relabels before their -tos", args: []string{"-relabel", "https://a", "-relabel", "https://b", "-to", "The a doc", "-to", "The b doc"}},
		{name: "a relabel beside a removal", args: []string{"-relabel", "https://a", "-to", "The a doc", "-remove", "https://b"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"link", "here"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, requests %v; want a usage failure and nothing sent", code, f.client.requests)
			}
			if f.errOut.Len() == 0 {
				t.Error("stderr is empty, want the usage problem named")
			}
		})
	}
}

func TestStatusPrintsTheLinks(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	link := "https://example.com/pr/4"
	f.client.status = &agentreplv1.GetWorkspaceStatusResponse{Result: &agentreplv1.GetWorkspaceStatusResponse_Success{Success: &agentreplv1.GetWorkspaceStatusSuccess{
		Status: &agentreplv1.WorkspaceStatus{Repository: &workspacev1.RepositoryRef{Id: "repo-1"},
			Links: &agentreplv1.WorkspaceLinks{Links: []*agentreplv1.WorkspaceLink{{Url: link, Label: "The pull request"}}}}}}}

	// Act
	code := f.run(workspaceNoun, "status", "here")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if !strings.Contains(f.out.String(), link) || !strings.Contains(f.out.String(), "The pull request") {
		t.Fatalf("stdout = %q, want it to carry the link and its label", f.out.String())
	}
}

func TestPromptIsSentAsTheAgents(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "prompt", "peer", "please rebase")

	// Assert
	req := only[*agentreplv1.SubmitPromptRequest](t, f)
	if code != exitSuccess || req.GetWorkspace().GetId() != "ws-peer" || req.GetOrigin().String() != "PROMPT_ORIGIN_AGENT_SENT" || req.GetIdempotencyKey() == "" {
		t.Fatalf("exit %d, prompt %v; want peer prompted as the agent", code, req)
	}
}

func TestPromptAsUserSaysTheUserAsked(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "prompt", "-as-user", "peer", "please rebase")

	// Assert
	req := only[*agentreplv1.SubmitPromptRequest](t, f)
	if code != exitSuccess || !req.GetAsUser() {
		t.Fatalf("exit %d, prompt %v; want the send marked as the user's", code, req)
	}
}

func TestPromptNamesTheCallingWorkspaceAsItsSender(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "prompt", "peer", "please rebase")

	// Assert
	req := only[*agentreplv1.SubmitPromptRequest](t, f)
	if code != exitSuccess || req.GetSentBy().GetId() != "ws-caller" {
		t.Fatalf("exit %d, sent_by %v; want the calling workspace", code, req.GetSentBy())
	}
}

func TestPromptFromNoWorkspaceSendsNothing(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.cwd = "/elsewhere"

	// Act
	code := f.run(workspaceNoun, "prompt", "peer", "please rebase")

	// Assert
	for _, req := range f.client.requests {
		if _, sent := req.(*agentreplv1.SubmitPromptRequest); sent {
			t.Fatalf("a prompt was sent from no workspace: %v", req)
		}
	}
	if code != exitFailure || !strings.Contains(f.errOut.String(), "inside no workspace") {
		t.Fatalf("exit %d, stderr %q; want the calling directory refused", code, f.errOut.String())
	}
}

func TestSubscribeReadsItsEvents(t *testing.T) {
	tests := []struct {
		name       string
		events     []string
		code       int
		wantEvents int
	}{
		{name: "known events", events: []string{"-events", "deployed, finished"}, code: exitSuccess, wantEvents: 2},
		{name: "the pull request event", events: []string{"-events", "pull_request,deployed"}, code: exitSuccess, wantEvents: 2},
		{name: "the new outcome events", events: []string{"-events", "deployed,evicted,cold_gated"}, code: exitSuccess, wantEvents: 3},
		{name: "the lifecycle bundle", events: []string{"-events", "lifecycle"}, code: exitSuccess, wantEvents: 1},
		{name: "the bundle beside a turn event", events: []string{"-events", "lifecycle,turn_ended"}, code: exitSuccess, wantEvents: 2},
		{name: "no events names none, which the daemon reads as the lifecycle bundle", code: exitSuccess, wantEvents: 0},
		{name: "an unknown event", events: []string{"-events", "deployed,exploded"}, code: exitFailure},
		{name: "the retired landed event", events: []string{"-events", "landed"}, code: exitFailure},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"subscribe", "peer"}, tt.events...)...)

			// Assert
			if code != tt.code {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.code)
			}
			if tt.code == exitSuccess {
				req := only[*agentreplv1.SubscribeWorkspaceRequest](t, f)
				if len(req.GetEvents()) != tt.wantEvents || req.GetSubscriber().GetId() != "ws-caller" || req.GetFollowed().GetId() != "ws-peer" {
					t.Errorf("subscription = %v, want the caller following peer with %d events", req, tt.wantEvents)
				}
			} else if !strings.Contains(f.errOut.String(), "lifecycle") {
				t.Errorf("stderr %q, want the refusal to list the events, the lifecycle bundle among them", f.errOut.String())
			}
		})
	}
}

func TestSubscribeSpellsTheLifecycleBundleAsItsContractArm(t *testing.T) {
	// Act
	got, ok := noticeEvents["lifecycle"]

	// Assert
	if !ok || got != agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LIFECYCLE {
		t.Errorf("-events lifecycle = %v (%v), want the contract's lifecycle bundle", got, ok)
	}
}

func TestSubscribeSpellsEveryStoreEventByItsStoreName(t *testing.T) {
	for _, e := range wsm.AllWorkspaceEvents().Members() {
		t.Run(e.String(), func(t *testing.T) {
			// Act
			got, ok := noticeEvents[e.String()]

			// Assert
			if !ok || got != workspacesubs.EventProto(e) {
				t.Errorf("-events %q = %v (%v), want %v", e, got, ok, workspacesubs.EventProto(e))
			}
		})
	}
	if want := len(wsm.AllWorkspaceEvents().Members()) + 1; len(noticeEvents) != want {
		t.Errorf("noticeEvents spells %d names, want the store's events and the lifecycle bundle, %d", len(noticeEvents), want)
	}
}

func TestPassGatePassesTheGateAsTheCallingWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "pass-gate", "peer")

	// Assert
	req := only[*agentreplv1.PassColdGateRequest](t, f)
	if code != exitSuccess || req.GetWorkspace().GetId() != "ws-peer" || req.GetRequester().GetWorkspace().GetId() != "ws-caller" {
		t.Fatalf("exit %d, pass %v; want ws-peer's gate passed by ws-caller", code, req)
	}
}

func TestKeepLiveSendsTheNamedWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "keep-live", "peer")

	// Assert
	req := only[*agentreplv1.KeepLiveWorkspaceRequest](t, f)
	if code != exitSuccess || req.GetWorkspace().GetId() != "ws-peer" {
		t.Fatalf("exit %d, keep-live %v; want ws-peer kept live", code, req)
	}
}

func TestKeepLiveRefusesAnExtraArgument(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "keep-live", "peer", "now")

	// Assert
	for _, req := range f.client.requests {
		if _, sent := req.(*agentreplv1.KeepLiveWorkspaceRequest); sent {
			t.Fatalf("requests %v; want no keep-live sent", f.client.requests)
		}
	}
	if code != exitFailure {
		t.Fatalf("exit %d; want the usage refused", code)
	}
}

func TestWorkspaceModelSendsTheModelAndTheRequester(t *testing.T) {
	tests := []struct {
		name          string
		args          []string
		wantRequester bool
	}{
		{name: "from the calling workspace", args: []string{"peer", "-model", "sonnet"}, wantRequester: true},
		{name: "as the user", args: []string{"peer", "-model", "sonnet", "-as-user"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"model"}, tt.args...)...)

			// Assert
			req := only[*agentreplv1.SetWorkspaceModelRequest](t, f)
			if code != exitSuccess || req.GetModel().GetName() != "sonnet" || req.GetWorkspace().GetId() != "ws-peer" {
				t.Fatalf("exit %d, request %v; want sonnet for the peer", code, req)
			}
			if (req.GetRequester().GetWorkspace() != nil) != tt.wantRequester {
				t.Fatalf("requester %v; want a workspace requester %v", req.GetRequester(), tt.wantRequester)
			}
		})
	}
}

func TestWorkspaceModelUsageIsRefusedBeforeAnythingIsSent(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no model", args: []string{"peer"}},
		{name: "a blank model", args: []string{"peer", "-model", " "}},
		{name: "no workspace", args: []string{"-model", "sonnet"}},
		{name: "a stray argument", args: []string{"peer", "-model", "sonnet", "extra"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"model"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), agentverbs.ModelUsage) {
				t.Fatalf("exit %d, requests %v, stderr %q; want the usage refused and nothing sent", code, f.client.requests, f.errOut.String())
			}
		})
	}
}

func TestTheVerbsThatReplaceSlashCommandsShareTheirUsageWithTheRefusal(t *testing.T) {
	tests := []struct {
		name  string
		verb  string
		usage string
	}{
		{name: "compact", verb: "compact", usage: agentverbs.CompactUsage},
		{name: "model", verb: "model", usage: agentverbs.ModelUsage},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := cliNouns[workspaceNoun][tt.verb].usage

			// Assert
			if got != tt.usage {
				t.Fatalf("workspace %s usage = %q; want the shared %q", tt.verb, got, tt.usage)
			}
		})
	}
}

func TestPassGateTakesNoAnswer(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "pay", args: []string{"peer", "pay"}},
		{name: "clear", args: []string{"peer", "clear"}},
		{name: "compact", args: []string{"peer", "compact"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"pass-gate"}, tt.args...)...)

			// Assert
			for _, req := range f.client.requests {
				if _, passed := req.(*agentreplv1.PassColdGateRequest); passed {
					t.Fatalf("requests %v; want no pass sent", f.client.requests)
				}
			}
			if code != exitFailure {
				t.Fatalf("exit %d; want the usage refused", code)
			}
		})
	}
}

func TestTheAgentAPIOffersNoGateAnswerButThePass(t *testing.T) {
	// Act
	_, gate := cliNouns[workspaceNoun]["gate"]
	_, pass := cliNouns[workspaceNoun]["pass-gate"]

	// Assert
	if gate || !pass {
		t.Fatalf("workspace gate present %v, pass-gate present %v; want only pass-gate", gate, pass)
	}
}

func TestEvalDefaultsToTheCallingWorkspacesBuffer(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(editorNoun, "eval", "(buffer-name)")

	// Assert
	req := only[*agentreplv1.EvaluateInEditorRequest](t, f)
	if code != exitSuccess || req.GetWorkspace().GetId() != "ws-caller" || req.GetText() != "(buffer-name)" {
		t.Fatalf("exit %d, eval %v; want the caller's buffer", code, req)
	}
}

func TestDeployHoldHoldsOrReleasesTheNamedRepository(t *testing.T) {
	tests := []struct {
		name    string
		args    []string
		code    int
		release bool
	}{
		{name: "hold", args: []string{"hold", "-repository", "here"}, code: exitSuccess},
		{name: "release", args: []string{"release", "-repository", "here"}, code: exitSuccess, release: true},
		{name: "an unknown action", args: []string{"pause", "-repository", "here"}, code: exitFailure},
		{name: "no repository", args: []string{"hold"}, code: exitFailure},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(runtimeNoun, append([]string{"deploy-hold"}, tt.args...)...)

			// Assert
			if code != tt.code {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.code)
			}
			if tt.code != exitSuccess {
				return
			}
			req := only[*agentreplv1.UpdateDeployHoldRequest](t, f)
			if req.GetRepository().GetId() != "repo-1" || (req.GetRelease() != nil) != tt.release {
				t.Fatalf("request = %v, want the caller's repository, release %v", req, tt.release)
			}
		})
	}
}

func TestPruneStorageAsksForASweepOrAPreview(t *testing.T) {
	tests := []struct {
		name    string
		args    []string
		code    int
		preview bool
	}{
		{name: "a sweep", args: nil, code: exitSuccess},
		{name: "a preview", args: []string{"-preview"}, code: exitSuccess, preview: true},
		{name: "a positional", args: []string{"now"}, code: exitFailure},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(runtimeNoun, append([]string{"prune-storage"}, tt.args...)...)

			// Assert
			if code != tt.code {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.code)
			}
			if tt.code != exitSuccess {
				return
			}
			if req := only[*agentreplv1.PruneStorageRequest](t, f); req.GetDryRun() != tt.preview {
				t.Fatalf("request = %v, want dry run %v", req, tt.preview)
			}
		})
	}
}

func TestReapWorktreesAsksForASweepAPreviewOrAForce(t *testing.T) {
	tests := []struct {
		name    string
		args    []string
		code    int
		preview bool
		force   bool
	}{
		{name: "a sweep", args: nil, code: exitSuccess},
		{name: "a preview", args: []string{"-preview"}, code: exitSuccess, preview: true},
		{name: "a forced sweep", args: []string{"-force"}, code: exitSuccess, force: true},
		{name: "a forced preview", args: []string{"-preview", "-force"}, code: exitSuccess, preview: true, force: true},
		{name: "a positional", args: []string{"now"}, code: exitFailure},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(runtimeNoun, append([]string{"reap-worktrees"}, tt.args...)...)

			// Assert
			if code != tt.code {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.code)
			}
			if tt.code != exitSuccess {
				return
			}
			if req := only[*agentreplv1.ReapWorktreesRequest](t, f); req.GetDryRun() != tt.preview || req.GetForce() != tt.force {
				t.Fatalf("request = %v, want dry run %v and force %v", req, tt.preview, tt.force)
			}
		})
	}
}

func TestRollOutLandingDialsTheDaemonItIsNamed(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "the deploy's daemon", args: []string{"-deploy", "0011aabb", "-daemon", "127.0.0.1:4242"}, want: "127.0.0.1:4242"},
		{name: "the serving daemon when none is named", args: []string{"-deploy", "0011aabb"}, want: "127.0.0.1:1"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(runtimeNoun, append([]string{"roll-out-landing"}, tt.args...)...)

			// Assert
			if code != exitSuccess || !slices.Equal(f.dialed, []string{tt.want}) {
				t.Fatalf("exit %d dialed %v, want %s", code, f.dialed, tt.want)
			}
		})
	}
}

func TestRollOutLandingNamesItsDeployWhenGivenOne(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "a deploy's ledger", args: []string{"-deploy", "0011aabb"}, want: "0011aabb"},
		{name: "no deploy", args: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(runtimeNoun, append([]string{"roll-out-landing"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.RollOutLandingRequest](t, f)
			if (req.GetDeploy() != nil) != (tt.want != "") || req.GetDeploy().GetLedger() != tt.want {
				t.Fatalf("request = %v, want deploy %q", req, tt.want)
			}
		})
	}
}

func TestRollOutLandingRefusesAPositional(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(runtimeNoun, "roll-out-landing", "extra")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 {
		t.Fatalf("exit %d with %d request(s), want a usage failure and none", code, len(f.client.requests))
	}
}

func TestCreateSendsItsDeployHooksInOrder(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh",
		"-pre-deploy-prompt", "lint it", "-pre-deploy-script", "bin/check.sh:30", "-post-deploy-prompt", "announce it")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	hooks := only[*agentreplv1.CreateWorkspaceRequest](t, f).GetStandard().GetDeployHooks()
	pre, post := hooks.GetPreDeploy(), hooks.GetPostDeploy()
	if len(pre) != 2 || pre[0].GetPrompt().GetText() != "lint it" || pre[1].GetScript().GetPath() != "bin/check.sh" || pre[1].GetScript().GetTimeoutSeconds() != 30 {
		t.Fatalf("pre-deploy hooks = %v, want the prompt then the script", pre)
	}
	if len(post) != 1 || post[0].GetPrompt().GetText() != "announce it" {
		t.Fatalf("post-deploy hooks = %v, want the prompt", post)
	}
}

func TestAMalformedHookFlagIsAUsageFailure(t *testing.T) {
	tests := []struct {
		name string
		flag []string
	}{
		{name: "a script with no timeout", flag: []string{"-pre-deploy-script", "bin/check.sh"}},
		{name: "a script with a zero timeout", flag: []string{"-post-deploy-script", "bin/check.sh:0"}},
		{name: "a script with no path", flag: []string{"-pre-deploy-script", ":30"}},
		{name: "a blank prompt", flag: []string{"-post-deploy-prompt", "  "}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			args := append([]string{"create", "-repository", "here", "-relationship", "peer", "-context", "fresh"}, tt.flag...)

			// Act
			code := f.run(workspaceNoun, args...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d with %d request(s), want a usage failure and none", code, len(f.client.requests))
			}
		})
	}
}

func TestAFinishAsksForItsGateProfiledOnlyWithTheFlag(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want bool
		got  func(*testing.T, *cliFixture) bool
	}{
		{name: "a finish asking", args: []string{"finished", "here", "-placement", "back", "-profile-gate"}, want: true,
			got: func(t *testing.T, f *cliFixture) bool {
				return only[*agentreplv1.FinishWorkspaceRequest](t, f).GetLand().GetProfileGate()
			}},
		{name: "a finish not asking", args: []string{"finished", "here", "-placement", "back"}, want: false,
			got: func(t *testing.T, f *cliFixture) bool {
				return only[*agentreplv1.FinishWorkspaceRequest](t, f).GetLand().GetProfileGate()
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := tt.got(t, f); got != tt.want {
				t.Fatalf("profile_gate = %v, want %v", got, tt.want)
			}
		})
	}
}

// listedRecords is a complete find answering two records: the caller's own,
// drawn thinking in the open section with its summary, and a peer's drawn
// done in the backlog.
func listedRecords() *agentreplv1.FindWorkspacesResponse {
	summary := "Fix the footer"
	return &agentreplv1.FindWorkspacesResponse{Result: &agentreplv1.FindWorkspacesResponse_Success{Success: &agentreplv1.FindWorkspacesSuccess{
		Extent: &agentreplv1.FindWorkspacesSuccess_Complete{Complete: &agentreplv1.FindWorkspacesSuccessComplete{Workspaces: []*agentreplv1.FoundWorkspace{
			{Workspace: &workspacev1.WorkspaceRef{Id: "ws-caller", Dir: "/wt/caller"}, Name: "caller", ShortSummary: &summary, Calling: true,
				Roster: &agentreplv1.FoundWorkspaceRoster{
					Section: &agentreplv1.FoundWorkspaceRosterSection{Section: &agentreplv1.FoundWorkspaceRosterSection_Open{Open: &agentreplv1.FoundWorkspaceRosterSectionOpen{}}},
					Status:  &agentreplv1.FoundWorkspaceRosterStatus{Arm: "thinking"}}},
			{Workspace: &workspacev1.WorkspaceRef{Id: "ws-peer", Dir: "/wt/peer"}, Name: "peer",
				Roster: &agentreplv1.FoundWorkspaceRoster{
					Section: &agentreplv1.FoundWorkspaceRosterSection{Section: &agentreplv1.FoundWorkspaceRosterSection_Backlog{Backlog: &agentreplv1.FoundWorkspaceRosterSectionBacklog{}}},
					Status:  &agentreplv1.FoundWorkspaceRosterStatus{Arm: "done"}}},
		}}}}}}
}

// printedRecords decodes OUT as one agentrepl.v1.FoundWorkspace a line.
func printedRecords(t *testing.T, out string) []*agentreplv1.FoundWorkspace {
	t.Helper()
	var records []*agentreplv1.FoundWorkspace
	for _, line := range strings.Split(strings.TrimSpace(out), "\n") {
		record := &agentreplv1.FoundWorkspace{}
		if err := protojson.Unmarshal([]byte(line), record); err != nil {
			t.Fatalf("line %q is no FoundWorkspace: %v", line, err)
		}
		records = append(records, record)
	}
	return records
}

func TestListAsksForTheRosterAsTheCaller(t *testing.T) {
	tests := []struct {
		name       string
		cwd        string
		wantCaller string
	}{
		{name: "inside a workspace names it the caller", cwd: "/wt/caller/src", wantCaller: "ws-caller"},
		{name: "outside every workspace names no caller", cwd: "/elsewhere", wantCaller: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.cwd = tt.cwd

			// Act
			code := f.run(workspaceNoun, "list")

			// Assert
			req := only[*agentreplv1.FindWorkspacesRequest](t, f)
			if code != exitSuccess || req.OnRoster == nil || req.GetCaller().GetId() != tt.wantCaller ||
				req.Limit != nil || req.Repository != nil || req.Standing != nil {
				t.Fatalf("exit %d, sent %v; want on_roster, caller %q and nothing else", code, req, tt.wantCaller)
			}
		})
	}
}

func TestListPrintsEveryRecordOneALine(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.found = listedRecords()

	// Act
	code := f.run(workspaceNoun, "list")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	got := printedRecords(t, f.out.String())
	want := f.client.found.GetSuccess().GetComplete().GetWorkspaces()
	if len(got) != len(want) {
		t.Fatalf("printed %d records, want %d", len(got), len(want))
	}
	for i := range want {
		if !proto.Equal(got[i], want[i]) {
			t.Fatalf("line %d = %v, want %v", i, got[i], want[i])
		}
	}
}

// EVERY FACT A LIST LINE CARRIED BEFORE IT ANSWERED THE FIND RECORD is still
// on the line, under the record's JSON names: name, id, dir, live status,
// section and calling, and the summary it gained.
func TestListLinesCarryEveryLegacyFactAndTheSummary(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.found = listedRecords()

	// Act
	f.run(workspaceNoun, "list")

	// Assert
	lines := strings.Split(strings.TrimSpace(f.out.String()), "\n")
	for i, want := range [][]string{
		{`"name":"caller"`, `"id":"ws-caller"`, `"dir":"/wt/caller"`, `"arm":"thinking"`, `"section":{"open":{}}`, `"calling":true`, `"shortSummary":"Fix the footer"`},
		{`"name":"peer"`, `"id":"ws-peer"`, `"dir":"/wt/peer"`, `"arm":"done"`, `"section":{"backlog":{}}`},
	} {
		for _, fact := range want {
			if !strings.Contains(lines[i], fact) {
				t.Fatalf("line %d %q lacks %s", i, lines[i], fact)
			}
		}
	}
	if strings.Contains(lines[1], `"calling"`) {
		t.Fatalf("line 1 %q marks a workspace that is not the caller", lines[1])
	}
}

// LIST AND FIND ANSWER ONE RECORD SHAPE: over the same daemon answer, every
// line `list` prints is exactly a record `find -all` prints.
func TestListAndFindPrintTheSameRecords(t *testing.T) {
	// Arrange
	listed, found := newCLIFixture(), newCLIFixture()
	listed.client.found, found.client.found = listedRecords(), listedRecords()

	// Act
	listCode := listed.run(workspaceNoun, "list")
	findCode := found.run(workspaceNoun, "find", "-all")

	// Assert
	if listCode != exitSuccess || findCode != exitSuccess {
		t.Fatalf("list exit %d, find exit %d", listCode, findCode)
	}
	var printed agentreplv1.FindWorkspacesResponse
	if err := protojson.Unmarshal(found.out.Bytes(), &printed); err != nil {
		t.Fatalf("find printed no FindWorkspacesResponse: %v", err)
	}
	fromFind := printed.GetSuccess().GetComplete().GetWorkspaces()
	fromList := printedRecords(t, listed.out.String())
	if len(fromList) != len(fromFind) {
		t.Fatalf("list printed %d records, find %d", len(fromList), len(fromFind))
	}
	for i := range fromFind {
		if !proto.Equal(fromList[i], fromFind[i]) {
			t.Fatalf("record %d: list %v, find %v", i, fromList[i], fromFind[i])
		}
	}
}

func TestListExitsRefusedOnARefusedFind(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.found = &agentreplv1.FindWorkspacesResponse{Result: &agentreplv1.FindWorkspacesResponse_Error{Error: &agentreplv1.FindWorkspacesError{
		Cause: &agentreplv1.FindWorkspacesError_UnknownCaller{UnknownCaller: &agentreplv1.FindWorkspacesUnknownCaller{}}}}}

	// Act
	code := f.run(workspaceNoun, "list")

	// Assert
	if code != exitRefused || !strings.Contains(f.errOut.String(), "the daemon has no workspace for the calling directory") {
		t.Fatalf("exit %d, stderr %q; want the refusal", code, f.errOut.String())
	}
}

func TestListFailsOnAPartialAnswer(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.found = &agentreplv1.FindWorkspacesResponse{Result: &agentreplv1.FindWorkspacesResponse_Success{Success: &agentreplv1.FindWorkspacesSuccess{
		Extent: &agentreplv1.FindWorkspacesSuccess_Partial{Partial: &agentreplv1.FindWorkspacesSuccessPartial{Omitted: 1}}}}}

	// Act
	code := f.run(workspaceNoun, "list")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "not a complete extent") || f.out.Len() != 0 {
		t.Fatalf("exit %d, stdout %q, stderr %q; want a failure printing nothing", code, f.out.String(), f.errOut.String())
	}
}

func TestOnWorkspaceSendsTheNamedWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "kill", "peer")

	// Assert
	req := only[*agentreplv1.KillWorkspaceRequest](t, f)
	if code != exitSuccess || req.GetWorkspace().GetId() != "ws-peer" {
		t.Fatalf("exit %d, request %v; want peer named", code, req)
	}
}

func TestOnWorkspaceRefusesAnythingAfterTheWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "kill", "peer", "extra")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 {
		t.Fatalf("exit %d, requests %v; want a failure and nothing sent", code, f.client.requests)
	}
}

func TestRestartAsksForItsMode(t *testing.T) {
	tests := []struct {
		name     string
		flags    []string
		whenIdle bool
	}{
		{name: "at once by default"},
		{name: "once idle with -when-idle", flags: []string{"-when-idle"}, whenIdle: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"restart"}, append(tt.flags, "peer")...)...)

			// Assert
			req := only[*agentreplv1.RestartWorkspaceRequest](t, f)
			if code != exitSuccess || req.GetWhenIdle() != tt.whenIdle || req.GetWorkspace().GetId() != "ws-peer" {
				t.Fatalf("exit %d, request %v; want ws-peer with when_idle %v", code, req, tt.whenIdle)
			}
		})
	}
}

func TestSelectAndRestartNameTheirWorkspace(t *testing.T) {
	tests := []struct {
		verb string
		got  func(*testing.T, *cliFixture) string
	}{
		{verb: "select", got: func(t *testing.T, f *cliFixture) string {
			return only[*agentreplv1.SelectWorkspaceRequest](t, f).GetWorkspace().GetId()
		}},
		{verb: "restart", got: func(t *testing.T, f *cliFixture) string {
			return only[*agentreplv1.RestartWorkspaceRequest](t, f).GetWorkspace().GetId()
		}},
	}
	for _, tt := range tests {
		t.Run(tt.verb, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.verb, "peer")

			// Assert
			if got := tt.got(t, f); code != exitSuccess || got != "ws-peer" {
				t.Fatalf("exit %d, workspace %q; want ws-peer", code, got)
			}
		})
	}
}

func TestParkNamesItsWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "park", "peer")

	// Assert
	if got := only[*agentreplv1.ParkWorkspaceRequest](t, f).GetWorkspace().GetId(); code != exitSuccess || got != "ws-peer" {
		t.Fatalf("exit %d, workspace %q; want ws-peer", code, got)
	}
}

func TestParkAllAsksEveryOpenWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	var open []string
	for _, row := range rosterwalk.OpenRows(roster(cliRow("ws-caller", "/wt/caller", "caller"), cliRow("ws-peer", "/wt/peer", "peer"),
		cliRow("ws-twin-1", "/wt/twin-1", "twin"), cliRow("ws-twin-2", "/wt/twin-2", "twin"))) {
		open = append(open, row.GetRow().GetWorkspace().GetWorkspace().GetId())
	}

	// Act
	code := f.run(workspaceNoun, "park", "-all")

	// Assert
	var asked []string
	for _, req := range f.client.requests {
		asked = append(asked, req.(*agentreplv1.ParkWorkspaceRequest).GetWorkspace().GetId())
	}
	if code != exitSuccess || len(open) == 0 || !slices.Equal(asked, open) {
		t.Fatalf("exit %d, asked %v; want every open workspace %v", code, asked, open)
	}
}

func TestParkAllNamesNoWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "park", "-all", "peer")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 {
		t.Fatalf("exit %d, requests %v; want a failure and nothing sent", code, f.client.requests)
	}
}

func TestOnWorkspaceSaysWhyItRefusesAnythingAfterTheWorkspace(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	f.run(workspaceNoun, "restart", "peer", "extra")

	// Assert
	if !strings.Contains(f.errOut.String(), "nothing after it") {
		t.Fatalf("stderr %q, want the refusal explained", f.errOut.String())
	}
}

func TestInterruptChoosesItsTarget(t *testing.T) {
	tests := []struct {
		name      string
		flags     []string
		allAgents bool
		confirm   bool
	}{
		{name: "the running turn"},
		{name: "the running turn and its live agents", flags: []string{"-confirm-agents"}, confirm: true},
		{name: "every live agent", flags: []string{"-all-agents"}, allAgents: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"interrupt", "peer"}, tt.flags...)...)

			// Assert
			req := only[*agentreplv1.InterruptRequest](t, f)
			if code != exitSuccess || (req.GetAllAgents() != nil) != tt.allAgents || (req.GetTurn() != nil) == tt.allAgents || req.GetConfirmAgents() != tt.confirm {
				t.Fatalf("exit %d, request %v; want all-agents %v, confirm %v", code, req, tt.allAgents, tt.confirm)
			}
		})
	}
}

func TestInterruptAllAgentsPrintsTheTurnStillRunning(t *testing.T) {
	// Arrange: no detached work was live, but the turn runs.
	f := newCLIFixture()
	f.client.interrupted = &agentreplv1.InterruptResponse{Result: &agentreplv1.InterruptResponse_Success{
		Success: &agentreplv1.InterruptSuccess{Outcome: &agentreplv1.InterruptSuccess_TurnStillRunning{
			TurnStillRunning: &agentreplv1.InterruptTurnStillRunning{Turn: &conversationv1.TurnId{Value: "t-busy"}},
		}},
	}}

	// Act
	code := f.run(workspaceNoun, "interrupt", "peer", "-all-agents")

	// Assert
	var printed agentreplv1.InterruptResponse
	if err := protojson.Unmarshal(f.out.Bytes(), &printed); err != nil {
		t.Fatalf("stdout %q is no protojson answer: %v", f.out.String(), err)
	}
	if code != exitSuccess || printed.GetSuccess().GetTurnStillRunning().GetTurn().GetValue() != "t-busy" {
		t.Fatalf("exit %d, printed %v; want success naming the running turn t-busy", code, &printed)
	}
}

func TestInterruptRefusesBothFlags(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "interrupt", "peer", "-all-agents", "-confirm-agents")

	// Assert
	if code != exitFailure || len(f.client.requests) != 0 {
		t.Fatalf("exit %d, requests %v; want a usage failure and nothing sent", code, f.client.requests)
	}
}

func TestCreateOriginMasterCutsFromOrigin(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "/repo", "-relationship", "peer", "-lands-into", "main", "-origin-master", "-context", "fresh", "-prompt", "fix it")

	// Assert
	req := only[*agentreplv1.CreateWorkspaceRequest](t, f)
	if code != exitSuccess || req.GetStandard().GetLandingTarget().GetPrimary().GetFromOrigin() == nil {
		t.Fatalf("exit %d, request %v; want a landing on main cut from origin", code, req)
	}
}

func TestCreateOriginMasterRefusesALandingNotOnMain(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "the relationship's default landing", args: []string{"-relationship", "child", "-parent", "peer"}},
		{name: "a landing into a workspace", args: []string{"-relationship", "peer", "-lands-into", "peer"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			args := append([]string{"create", "-repository", "/repo", "-origin-master", "-context", "fresh"}, tt.args...)
			code := f.run(workspaceNoun, args...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 || !strings.Contains(f.errOut.String(), "-origin-master") {
				t.Fatalf("exit %d, requests %v, stderr %q; want the flag refused", code, f.client.requests, f.errOut.String())
			}
		})
	}
}

func TestCreateSendsTheLandingTargetItNames(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want func(*agentreplv1.WorkspaceLandingTarget) bool
	}{
		{name: "a child landing on main", args: []string{"-relationship", "child", "-parent", "peer", "-lands-into", "main"},
			want: func(l *agentreplv1.WorkspaceLandingTarget) bool {
				return l.GetPrimary() != nil && l.GetPrimary().GetFromOrigin() == nil
			}},
		{name: "a peer landing into a workspace", args: []string{"-relationship", "peer", "-lands-into", "peer"},
			want: func(l *agentreplv1.WorkspaceLandingTarget) bool {
				return l.GetWorkspace().GetWorkspace().GetId() == "ws-peer"
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"create", "-repository", "here", "-context", "fresh"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if req := only[*agentreplv1.CreateWorkspaceRequest](t, f); !tt.want(req.GetStandard().GetLandingTarget()) {
				t.Fatalf("landing target = %v, want %s", req.GetStandard().GetLandingTarget(), tt.name)
			}
		})
	}
}

func TestSetSendsTheRetargetItNames(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want func(*agentreplv1.SetWorkspaceParentRequest) bool
	}{
		{name: "a new parent with the default landing", args: []string{"-parent", "peer"},
			want: func(r *agentreplv1.SetWorkspaceParentRequest) bool {
				return r.GetChildOf().GetParent().GetId() == "ws-peer" && r.LandingTarget == nil
			}},
		{name: "the calling workspace as the requester", args: []string{"-parent", "peer"},
			want: func(r *agentreplv1.SetWorkspaceParentRequest) bool {
				return r.GetRequester().GetWorkspace().GetWorkspace().GetId() != ""
			}},
		{name: "the user as the requester", args: []string{"-parent", "peer", "-as-user"},
			want: func(r *agentreplv1.SetWorkspaceParentRequest) bool {
				return r.GetRequester().GetUser() != nil
			}},
		{name: "a new subsection named by -parent", args: []string{"-parent", "auth work", "-new-subsection"},
			want: func(r *agentreplv1.SetWorkspaceParentRequest) bool {
				return r.GetIntoNewSubsection().GetName() == "auth work" && r.GetChildOf() == nil
			}},
		{name: "the landing alone moved onto main", args: []string{"-lands-into", "main"},
			want: func(r *agentreplv1.SetWorkspaceParentRequest) bool {
				return r.GetUnchanged() != nil && r.GetLandingTarget().GetPrimary() != nil
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"set", "here"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if req := only[*agentreplv1.SetWorkspaceParentRequest](t, f); !tt.want(req) {
				t.Fatalf("retarget = %v, want %s", req, tt.name)
			}
		})
	}
}

// queuesListing answers the merge queues listing ENTRIES, each a merge's name
// and its workspace, spread across two repositories' queues.
func queuesListing(entries ...[2]string) *agentreplv1.GetMergeQueueStatusResponse {
	queues := []*agentreplv1.MergeQueueStatus{{}, {}}
	for i, e := range entries {
		queues[i%2].Entries = append(queues[i%2].Entries, &agentreplv1.MergeQueueStatusEntry{Name: e[0], Workspace: &workspacev1.WorkspaceRef{Id: e[1]}})
	}
	return &agentreplv1.GetMergeQueueStatusResponse{Result: &agentreplv1.GetMergeQueueStatusResponse_Success{Success: &agentreplv1.GetMergeQueueStatusSuccess{Queues: queues}}}
}

// evicted answers the workspace one queue update names, whichever verb it was.
func evicted(req *agentreplv1.UpdateMergeQueueRequest) string {
	switch action := req.GetAction().(type) {
	case *agentreplv1.UpdateMergeQueueRequest_Evict:
		return "dequeue " + action.Evict.GetWorkspace().GetId()
	case *agentreplv1.UpdateMergeQueueRequest_MoveUp:
		return "move-up " + action.MoveUp.GetWorkspace().GetId()
	case *agentreplv1.UpdateMergeQueueRequest_MoveDown:
		return "move-down " + action.MoveDown.GetWorkspace().GetId()
	}
	return ""
}

func TestAQueueVerbAddressesAMergeByTheNameTheQueueListsItUnder(t *testing.T) {
	for _, verb := range []string{"dequeue", "move-up", "move-down"} {
		t.Run(verb, func(t *testing.T) {
			// Arrange: the merge is listed by its queue name, which no roster row carries.
			f := newCLIFixture()
			f.client.queues = queuesListing([2]string{"other", "ws-other"}, [2]string{"pt3-sentences", "ws-evicted"})

			// Act
			code := f.run(mergeQueueNoun, verb, "pt3-sentences")

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := evicted(only[*agentreplv1.UpdateMergeQueueRequest](t, f)); got != verb+" ws-evicted" {
				t.Fatalf("update = %q, want %s of the listed merge's workspace", got, verb)
			}
		})
	}
}

func TestAQueueVerbAddressesHereAsTheCallingWorkspacesOwnMerge(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "dequeue", "here")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if got := evicted(only[*agentreplv1.UpdateMergeQueueRequest](t, f)); got != "dequeue ws-caller" {
		t.Fatalf("update = %q, want the caller's own merge", got)
	}
}

func TestAQueueVerbRefusesANameTheQueuesDoNotListOnce(t *testing.T) {
	tests := []struct {
		name   string
		queues *agentreplv1.GetMergeQueueStatusResponse
		stderr string
	}{
		{name: "no merge has the name, though a workspace does", queues: queuesListing([2]string{"other", "ws-other"}), stderr: `no merge in any queue is named "peer"`},
		{name: "two merges share the name", queues: queuesListing([2]string{"peer", "ws-a"}, [2]string{"peer", "ws-b"}), stderr: `2 merges in the queues are named "peer"`},
		{
			name:   "the daemon refuses the read",
			queues: &agentreplv1.GetMergeQueueStatusResponse{Result: &agentreplv1.GetMergeQueueStatusResponse_Error{Error: &agentreplv1.GetMergeQueueStatusError{}}},
			stderr: "the daemon refused to read the merge queues",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.queues = tt.queues

			// Act
			code := f.run(mergeQueueNoun, "dequeue", "peer")

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.stderr) {
				t.Fatalf("exit %d, stderr %q, want a failure saying %q", code, f.errOut.String(), tt.stderr)
			}
			for _, req := range f.client.requests {
				if _, updated := req.(*agentreplv1.UpdateMergeQueueRequest); updated {
					t.Fatalf("requests = %v, want no queue update", f.client.requests)
				}
			}
		})
	}
}

func TestAQueueVerbRefusesAnUnreadableQueue(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.err = errors.New("connection refused")

	// Act
	code := f.run(mergeQueueNoun, "move-up", "pt3-sentences")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "read the merge queues: connection refused") {
		t.Fatalf("exit %d, stderr %q, want the unread queues named", code, f.errOut.String())
	}
}

func TestEveryTargetedVerbRefusesAMissingTargetAndDialsNothing(t *testing.T) {
	tests := []struct {
		noun, verb, want string
	}{
		{noun: workspaceNoun, verb: "status", want: "the command names its workspace"},
		{noun: mergeQueueNoun, verb: "dequeue", want: "the command names its merge"},
		{noun: mergeQueueNoun, verb: "move-up", want: "the command names its merge"},
	}
	for _, tt := range tests {
		t.Run(tt.noun+" "+tt.verb, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(tt.noun, tt.verb)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.want) || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, stderr %q, requests %v; want %q and nothing asked", code, f.errOut.String(), f.client.requests, tt.want)
			}
		})
	}
}

// TestCreateWhoseCallFailsAnswersTheErrorWithNoAnswerRead pins the create's
// error path: a call that failed carries no answer, so the handover check
// must not read one (a nil response panicked here on 2026-10-30).
func TestCreateWhoseCallFailsAnswersTheErrorWithNoAnswerRead(t *testing.T) {
	tests := []struct {
		name       string
		err        error
		wantCode   int
		wantStderr string
	}{
		{name: "a failed call is surfaced", err: errors.New("connection refused"), wantCode: exitFailure, wantStderr: "the daemon failed the call: connection refused"},
		{name: "a dry run is answered as success", err: errDryRun, wantCode: exitSuccess},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.createErr = tt.err

			// Act
			code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh", "-name", "named")

			// Assert: the error answered, never resent to a successor.
			if code != tt.wantCode {
				t.Fatalf("exit %d, stderr %q, want %d", code, f.errOut.String(), tt.wantCode)
			}
			if !strings.Contains(f.errOut.String(), tt.wantStderr) {
				t.Fatalf("stderr %q, want %q", f.errOut.String(), tt.wantStderr)
			}
			if len(f.dialed) != 1 {
				t.Fatalf("dialed %v, want only the daemon", f.dialed)
			}
		})
	}
}

func TestCreateRefusedStandingDownIsNotResent(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.create = &agentreplv1.CreateWorkspaceResponse{Result: &agentreplv1.CreateWorkspaceResponse_Error{Error: &agentreplv1.CreateWorkspaceError{
		Cause: &agentreplv1.CreateWorkspaceError_StandingDown{StandingDown: &agentreplv1.CreateWorkspaceStandingDown{}},
	}}}

	// Act
	code := f.run(workspaceNoun, "create", "-repository", "here", "-relationship", "peer", "-context", "fresh")

	// Assert
	if code != exitRefused || len(f.dialed) != 1 {
		t.Fatalf("exit %d after dialing %v, want refused with no resend", code, f.dialed)
	}
}

// TestEveryQueueVerbNamesTheCallingWorkspaceAsWhoAsked pins the one sender
// (cliCall.updateMergeQueue): every queue action the command line sends names
// the calling workspace, so the daemon records who acted on the queue.
func TestEveryQueueVerbNamesTheCallingWorkspaceAsWhoAsked(t *testing.T) {
	tests := []struct {
		verb string
		args []string
	}{
		{verb: "dequeue", args: []string{"here"}},
		{verb: "move-up", args: []string{"here"}},
		{verb: "move-down", args: []string{"here"}},
		{verb: "pause", args: []string{"-repository", "here"}},
		{verb: "resume", args: []string{"-repository", "here"}},
	}
	for _, tt := range tests {
		t.Run(tt.verb, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{tt.verb}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.UpdateMergeQueueRequest](t, f)
			if got := req.GetRequester().GetWorkspace().GetWorkspace().GetId(); got != "ws-caller" {
				t.Fatalf("requester = %v, want the calling workspace", req.GetRequester())
			}
		})
	}
}

func TestReleaseEscalationNamesItsRepository(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "release-escalation", "-repository", "here")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if got := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetReleaseEscalation().GetRepository(); got == nil {
		t.Fatal("the release named no repository")
	}
}

func TestReleaseEscalationRefusesNoOneRepository(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no repository", args: []string{"release-escalation"}},
		{name: "every repository", args: []string{"release-escalation", "-repository", "all"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code == exitSuccess || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, sent %d; want a usage failure and nothing sent", code, len(f.client.requests))
			}
		})
	}
}

// TestHereNamesOnlyTheCallersOwnWorktree pins the 2026-11-13
// misattribution: a subagent in an Agent-tool worktree nested under the main
// checkout paused the queue, and the pause was recorded as the main
// checkout's workspace's.
func TestHereNamesOnlyTheCallersOwnWorktree(t *testing.T) {
	const nested = "/wt/caller/.claude/worktrees/agent-1"
	tests := []struct {
		name           string
		cwd            string
		sessionDir     string
		wantCode       int
		wantRequesters []string
		wantStderr     []string
	}{
		{name: "the exact workspace dir names it", cwd: "/wt/caller", wantCode: exitSuccess, wantRequesters: []string{"ws-caller"}},
		{name: "a subdirectory of the workspace's own worktree names it", cwd: "/wt/caller/src/deep", wantCode: exitSuccess, wantRequesters: []string{"ws-caller"}},
		{name: "the workspace's own worktree wins over the session's", cwd: "/wt/caller/src", sessionDir: "/wt/peer", wantCode: exitSuccess, wantRequesters: []string{"ws-caller"}},
		{name: "a nested worktree names the session's workspace", cwd: nested + "/src", sessionDir: "/wt/peer", wantCode: exitSuccess, wantRequesters: []string{"ws-peer"},
			wantStderr: []string{"no workspace's own worktree", "/wt/peer", shimclient.EnvWorkspaceDir}},
		{name: "a nested worktree with no session is refused naming it", cwd: nested + "/src", wantCode: exitFailure,
			wantStderr: []string{nested, "separate git worktree", "/wt/caller", shimclient.EnvWorkspaceDir}},
		{name: "a session naming no served workspace is refused", cwd: nested, sessionDir: "/wt/closed", wantCode: exitFailure,
			wantStderr: []string{"/wt/closed", "no workspace the daemon serves"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.cwd = tt.cwd
			f.sessionDir = tt.sessionDir
			f.worktrees = []string{nested}

			// Act
			code := f.run(mergeQueueNoun, "pause", "-repository", "here")

			// Assert
			if code != tt.wantCode {
				t.Fatalf("exit %d, stderr %q; want %d", code, f.errOut.String(), tt.wantCode)
			}
			for _, want := range tt.wantStderr {
				if !strings.Contains(f.errOut.String(), want) {
					t.Fatalf("stderr %q, want it to name %q", f.errOut.String(), want)
				}
			}
			var requesters []string
			for _, req := range f.client.requests {
				if update, ok := req.(*agentreplv1.UpdateMergeQueueRequest); ok {
					requesters = append(requesters, update.GetRequester().GetWorkspace().GetWorkspace().GetId())
				}
			}
			if !slices.Equal(requesters, tt.wantRequesters) {
				t.Fatalf("queue actions sent by %v, want %v", requesters, tt.wantRequesters)
			}
		})
	}
}

// TestListFromANestedWorktreeNamesNoCaller asserts a read that marks its
// caller answers a nested worktree's caller with no session as no
// workspace's, never the outer one's.
func TestListFromANestedWorktreeNamesNoCaller(t *testing.T) {
	// Arrange
	const nested = "/wt/caller/.claude/worktrees/agent-1"
	f := newCLIFixture()
	f.cwd = nested
	f.worktrees = []string{nested}

	// Act
	code := f.run(workspaceNoun, "list")

	// Assert
	req := only[*agentreplv1.FindWorkspacesRequest](t, f)
	if code != exitSuccess || req.GetCaller() != nil {
		t.Fatalf("exit %d, caller %v; want no caller named", code, req.GetCaller())
	}
}

func TestPauseSendsHardOnlyWhenAsked(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want bool
	}{
		{name: "a hard stop", args: []string{"pause", "-repository", "here", "-hard"}, want: true},
		{name: "an ordinary pause", args: []string{"pause", "-repository", "here"}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetPause().GetHard(); got != tt.want {
				t.Fatalf("hard = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestPauseSendsToLandOnlyWhenAsked(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want bool
	}{
		{name: "a pause to land a change", args: []string{"pause", "-repository", "here", "-to-land"}, want: true},
		{name: "a pause the owner asked for", args: []string{"pause", "-repository", "here"}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetPause().GetToLand(); got != tt.want {
				t.Fatalf("to_land = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestPauseAndResumeRefuseAnUnsetRepository(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "a hard stop", args: []string{"pause", "-hard"}},
		{name: "an ordinary pause", args: []string{"pause"}},
		{name: "a resume", args: []string{"resume"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d with %d requests, want a refusal that sends nothing", code, len(f.client.requests))
			}
			if !strings.Contains(f.errOut.String(), "-repository is required") {
				t.Fatalf("stderr = %q, want the required flag named", f.errOut.String())
			}
		})
	}
}

func TestPauseAndResumeScopeAllToEveryRepository(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		scope func(*agentreplv1.UpdateMergeQueueRequest) *workspacev1.RepositoryRef
	}{
		{name: "a pause", args: []string{"pause", "-repository", "all"}, scope: func(r *agentreplv1.UpdateMergeQueueRequest) *workspacev1.RepositoryRef {
			return r.GetPause().GetRepository()
		}},
		{name: "a resume", args: []string{"resume", "-repository", "all"}, scope: func(r *agentreplv1.UpdateMergeQueueRequest) *workspacev1.RepositoryRef {
			return r.GetResume().GetRepository()
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.UpdateMergeQueueRequest](t, f)
			if req.GetPause() == nil && req.GetResume() == nil {
				t.Fatalf("request = %v, want a pause or a resume", req)
			}
			if got := tt.scope(req); got != nil {
				t.Fatalf("repository = %v, want unset (every repository)", got)
			}
		})
	}
}

func TestResumeTakesNoHardFlag(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "resume", "-repository", "here", "-hard")

	// Assert
	if code == exitSuccess {
		t.Fatal("resume accepted -hard")
	}
}

func (c *cliClient) SubscribeMergeQueue(_ context.Context, req *connect.Request[agentreplv1.SubscribeMergeQueueRequest]) (*connect.Response[agentreplv1.SubscribeMergeQueueResponse], error) {
	if err := c.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(&agentreplv1.SubscribeMergeQueueResponse{Result: &agentreplv1.SubscribeMergeQueueResponse_Success{Success: &agentreplv1.SubscribeMergeQueueSuccess{
		Taken: &agentreplv1.SubscribeMergeQueueSuccessTaken{Taken: &agentreplv1.SubscribeMergeQueueSuccessTaken_Subscribed{Subscribed: &agentreplv1.SubscribeMergeQueueSuccessTakenSubscribed{}}}}}}), nil
}

func TestSubscribeSubscribesTheCallerToEveryQueue(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "subscribe")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
	}
	req := only[*agentreplv1.SubscribeMergeQueueRequest](t, f)
	if req.GetSubscriber().GetId() != "ws-caller" || req.Repository != nil {
		t.Fatalf("request = %v, want the caller subscribed to every repository's queue", req)
	}
}

// A RETIRED -detail IS REFUSED, NOT IGNORED: an agent following an older
// skill learns at once that every subscription is now told the same changes.
func TestSubscribeRefusesTheRetiredDetailFlag(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "subscribe", "-detail", "advances")

	// Assert
	if code == exitSuccess || len(f.client.requests) != 0 {
		t.Fatalf("exit %d, requests %v; want a usage failure sending nothing", code, f.client.requests)
	}
}

// arrangedSubsection is an arrangement entry: subsection ID named NAME.
func arrangedSubsection(id, name string) *agentreplv1.ArrangedEntry {
	return &agentreplv1.ArrangedEntry{Entry: &agentreplv1.ArrangedEntry_Subsection{Subsection: &agentreplv1.ArrangedSubsection{
		Subsection: &agentreplv1.SubsectionRef{Id: id}, Name: name}}}
}

// subsectionsArrangement is the caller's repository "repo-1" with subsections
// "later" and "twin" twice, after another repository with its own "later".
func subsectionsArrangement() *agentreplv1.GetSidebarArrangementResponse {
	return &agentreplv1.GetSidebarArrangementResponse{Repositories: []*agentreplv1.ArrangedRepository{
		{Repository: &workspacev1.RepositoryRef{Id: "repo-other"}, Name: "other",
			Entries: []*agentreplv1.ArrangedEntry{arrangedSubsection("sub-elsewhere", "later")}},
		{Repository: &workspacev1.RepositoryRef{Id: "repo-1"}, Name: "doom", Entries: []*agentreplv1.ArrangedEntry{
			{Entry: &agentreplv1.ArrangedEntry_Workspace{Workspace: &agentreplv1.ArrangedWorkspace{
				Workspace: &workspacev1.WorkspaceRef{Id: "ws-caller"}, Name: "caller"}}},
			arrangedSubsection("sub-later", "later"),
			arrangedSubsection("sub-twin-1", "twin"),
			arrangedSubsection("sub-twin-2", "twin"),
		}},
	}}
}

func TestSpacesPrintsTheArrangementOfTheWorkspacesRepository(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.arrangement = subsectionsArrangement()

	// Act
	code := f.run(workspaceNoun, "spaces", "here")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
	}
	var printed agentreplv1.ArrangedRepository
	if err := protojson.Unmarshal(f.out.Bytes(), &printed); err != nil {
		t.Fatalf("the output is no ArrangedRepository: %v\n%s", err, f.out.String())
	}
	if !proto.Equal(&printed, f.client.arrangement.GetRepositories()[1]) {
		t.Fatalf("printed %v, want the caller's repository", &printed)
	}
	if status := only[*agentreplv1.GetWorkspaceStatusRequest](t, f); status.GetWorkspace().GetId() != "ws-caller" {
		t.Fatalf("status read of %v, want the caller's", status.GetWorkspace())
	}
}

func TestSpacesFailsARepositoryTheArrangementDoesNotHold(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.arrangement = &agentreplv1.GetSidebarArrangementResponse{}

	// Act
	code := f.run(workspaceNoun, "spaces", "here")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "holds no repository repo-1") {
		t.Fatalf("exit %d, stderr %q; want the missing repository named", code, f.errOut.String())
	}
}

func TestSpacesReadsANamedWorkspacesRepository(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.arrangement = subsectionsArrangement()

	// Act
	code := f.run(workspaceNoun, "spaces", "peer")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
	}
	if status := only[*agentreplv1.GetWorkspaceStatusRequest](t, f); status.GetWorkspace().GetId() != "ws-peer" {
		t.Fatalf("status read of %v, want the peer's", status.GetWorkspace())
	}
}

// ---- workspace find --------------------------------------------------------

func TestFindSendsEveryNarrowingItNames(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		check func(*agentreplv1.FindWorkspacesRequest) bool
	}{
		{name: "nothing named sends the default limit and nothing else", args: nil, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetLimit() == defaultFindLimit && r.Repository == nil && r.Window == nil && r.Standing == nil && r.Text == nil && r.CreatedBy == nil &&
				r.Login == nil && r.Turned == nil
		}},
		{name: "-all sends no limit", args: []string{"-all"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool { return r.Limit == nil }},
		{name: "-limit", args: []string{"-limit", "3"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool { return r.GetLimit() == 3 }},
		{name: "-repository here is the caller's repository", args: []string{"-repository", "here"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetRepository().GetId() == "repo-1"
		}},
		{name: "-repository DIR", args: []string{"-repository", "/src/doom"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetRepository().GetDir() == "/src/doom"
		}},
		{name: "-since an age in days", args: []string{"-since", "7d"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetWindow().GetSinceMs() == cliNow.AddDate(0, 0, -7).UnixMilli() && r.GetWindow().UntilMs == nil
		}},
		{name: "-until an RFC 3339 instant", args: []string{"-until", "2026-10-20T08:00:00Z"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetWindow().GetUntilMs() == time.Date(2026, 10, 20, 8, 0, 0, 0, time.UTC).UnixMilli() && r.GetWindow().SinceMs == nil
		}},
		{name: "-standing open", args: []string{"-standing", "open"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool { return r.GetStanding().GetOpen() != nil }},
		{name: "-standing finished", args: []string{"-standing", "finished"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool { return r.GetStanding().GetFinished() != nil }},
		{name: "-standing landed", args: []string{"-standing", "landed"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool { return r.GetStanding().GetLanded() != nil }},
		{name: "-text", args: []string{"-text", "footer"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool { return r.GetText() == "footer" }},
		{name: "-created-by here is the caller", args: []string{"-created-by", "here"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetCreatedBy().GetId() == "ws-caller"
		}},
		{name: "-parent here is the caller", args: []string{"-parent", "here"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetParent().GetId() == "ws-caller"
		}},
		{name: "-ended-since an age", args: []string{"-ended-since", "2h"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetEndedSinceMs() == cliNow.Add(-2*time.Hour).UnixMilli() && r.Window == nil
		}},
		{name: "the calling workspace is named the caller", args: nil, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetCaller().GetId() == "ws-caller" && r.OnRoster == nil
		}},
		{name: "-turned-since alone", args: []string{"-turned-since", "36h"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetTurned().GetSinceMs() == cliNow.Add(-36*time.Hour).UnixMilli() && r.GetTurned().UntilMs == nil && r.Window == nil
		}},
		{name: "-turned-until alone", args: []string{"-turned-until", "2026-10-20"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetTurned().GetUntilMs() == time.Date(2026, 10, 20, 0, 0, 0, 0, time.Local).UnixMilli() && r.GetTurned().SinceMs == nil
		}},
		{name: "-turned-since and -turned-until together", args: []string{"-turned-since", "2026-10-20T08:00:00Z", "-turned-until", "2026-10-21T08:00:00Z"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetTurned().GetSinceMs() == time.Date(2026, 10, 20, 8, 0, 0, 0, time.UTC).UnixMilli() && r.GetTurned().GetUntilMs() == time.Date(2026, 10, 21, 8, 0, 0, 0, time.UTC).UnixMilli()
		}},
		{name: "-login here names the caller's login", args: []string{"-login", "here"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetLogin().GetOfWorkspace().GetId() == "ws-caller"
		}},
		{name: "-login-root expands a leading ~/", args: []string{"-login-root", "~/.claude-chesscom"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetLogin().GetAccountRoot() == "/home/u/.claude-chesscom"
		}},
		{name: "-login-root ~ alone is the home directory", args: []string{"-login-root", "~"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetLogin().GetAccountRoot() == "/home/u"
		}},
		{name: "-login-root sends an absolute root verbatim", args: []string{"-login-root", "/roots/.claude"}, check: func(r *agentreplv1.FindWorkspacesRequest) bool {
			return r.GetLogin().GetAccountRoot() == "/roots/.claude"
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"find"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
			}
			if req := only[*agentreplv1.FindWorkspacesRequest](t, f); !tt.check(req) {
				t.Fatalf("sent %v", req)
			}
		})
	}
}

func TestFindPrintsTheDaemonsAnswer(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	summary := "Fix the footer"
	f.client.found = &agentreplv1.FindWorkspacesResponse{Result: &agentreplv1.FindWorkspacesResponse_Success{Success: &agentreplv1.FindWorkspacesSuccess{
		Extent: &agentreplv1.FindWorkspacesSuccess_Partial{Partial: &agentreplv1.FindWorkspacesSuccessPartial{
			Workspaces: []*agentreplv1.FoundWorkspace{{Name: "footer-fix", ShortSummary: &summary}}, Omitted: 4}}}}}

	// Act
	code := f.run(workspaceNoun, "find")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
	}
	var printed agentreplv1.FindWorkspacesResponse
	if err := protojson.Unmarshal(f.out.Bytes(), &printed); err != nil {
		t.Fatalf("the output is no FindWorkspacesResponse: %v\n%s", err, f.out.String())
	}
	if !proto.Equal(&printed, f.client.found) {
		t.Fatalf("printed %v, want the daemon's answer", &printed)
	}
}

func TestFindExitsRefusedOnAnUnknownRepository(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.found = &agentreplv1.FindWorkspacesResponse{Result: &agentreplv1.FindWorkspacesResponse_Error{Error: &agentreplv1.FindWorkspacesError{
		Cause: &agentreplv1.FindWorkspacesError_UnknownRepository{UnknownRepository: &agentreplv1.FindWorkspacesUnknownRepository{}}}}}

	// Act
	code := f.run(workspaceNoun, "find", "-repository", "/src/nowhere")

	// Assert
	if code != exitRefused || !strings.Contains(f.errOut.String(), "the daemon has no repository by the one -repository named") {
		t.Fatalf("exit %d, stderr %q; want the refusal", code, f.errOut.String())
	}
}

func TestFindRefusesAMalformedCommandBeforeCallingTheDaemon(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "a positional", args: []string{"footer"}, want: "nothing is positional"},
		{name: "-limit with -all", args: []string{"-limit", "3", "-all"}, want: "-limit and -all are exclusive"},
		{name: "a zero limit", args: []string{"-limit", "0"}, want: "-limit is at least 1"},
		{name: "an unknown standing", args: []string{"-standing", "merged"}, want: `-standing is open, finished or landed, not "merged"`},
		{name: "an unreadable since", args: []string{"-since", "last week"}, want: `-since: "last week" is no age`},
		{name: "an unreadable turned-since", args: []string{"-turned-since", "yesterday"}, want: `-turned-since: "yesterday" is no age`},
		{name: "an unreadable ended-since", args: []string{"-ended-since", "yesterday"}, want: `-ended-since: "yesterday" is no age`},
		{name: "an unreadable turned-until", args: []string{"-turned-until", "soon"}, want: `-turned-until: "soon" is no age`},
		{name: "a relative login root", args: []string{"-login-root", ".claude"}, want: `-login-root: dirpath: ".claude" is not an absolute path`},
		{name: "another user's login root", args: []string{"-login-root", "~other/.claude"}, want: `-login-root: dirpath: "~other/.claude" names another user's home directory`},
		{name: "-login with -login-root", args: []string{"-login", "here", "-login-root", "/roots/.claude"}, want: "-login and -login-root are exclusive"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"find"}, tt.args...)...)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.want) {
				t.Fatalf("exit %d, stderr %q; want %q", code, f.errOut.String(), tt.want)
			}
			if len(f.client.requests) != 0 {
				t.Fatalf("requests = %v, want none sent", f.client.requests)
			}
		})
	}
}

func TestParseWhen(t *testing.T) {
	tests := []struct {
		name  string
		value string
		want  time.Time
	}{
		{name: "days", value: "7d", want: cliNow.AddDate(0, 0, -7)},
		{name: "zero days", value: "0d", want: cliNow},
		{name: "a duration", value: "36h", want: cliNow.Add(-36 * time.Hour)},
		{name: "a date at local midnight", value: "2026-10-20", want: time.Date(2026, 10, 20, 0, 0, 0, 0, time.Local)},
		{name: "an RFC 3339 instant", value: "2026-10-20T08:30:00Z", want: time.Date(2026, 10, 20, 8, 30, 0, 0, time.UTC)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := parseWhen(tt.value, cliNow)

			// Assert
			if err != nil || !got.Equal(tt.want) {
				t.Fatalf("parseWhen(%q) = %v, %v; want %v", tt.value, got, err, tt.want)
			}
		})
	}
}

func TestParseWhenRefusesWhatItCannotRead(t *testing.T) {
	for _, value := range []string{"", "yesterday", "-3d", "-2h", "2026-13-01"} {
		t.Run(value, func(t *testing.T) {
			// Act
			_, err := parseWhen(value, cliNow)

			// Assert
			if err == nil || !strings.Contains(err.Error(), "is no age") {
				t.Fatalf("parseWhen(%q) = %v, want a refusal", value, err)
			}
		})
	}
}

func TestRepositoryRegisterSendsTheResolvedPathAndPrintsTheAnswer(t *testing.T) {
	tests := []struct {
		name        string
		args        []string
		wantPath    string
		registered  *agentreplv1.RegisterRepositoryResponse
		wantAlready bool
	}{
		{name: "a new repository by an absolute path", args: []string{"/repos/new/src"}, wantPath: "/repos/new/src"},
		{name: "here is the working directory", args: []string{"here"}, wantPath: "/wt/caller/src"},
		{name: "a relative path counts from the working directory", args: []string{"../lib"}, wantPath: "/wt/caller/lib"},
		{name: "an already known repository", args: []string{"/repos/new"}, wantPath: "/repos/new", registered: registerSuccess(true), wantAlready: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.registered = tt.registered

			// Act
			code := f.run(repositoryNoun, append([]string{"register"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
			}
			if req := only[*agentreplv1.RegisterRepositoryRequest](t, f); req.GetPath() != tt.wantPath {
				t.Fatalf("path %q, want %q", req.GetPath(), tt.wantPath)
			}
			var printed agentreplv1.RegisterRepositoryResponse
			if err := protojson.Unmarshal(f.out.Bytes(), &printed); err != nil {
				t.Fatalf("stdout %q is no protojson answer: %v", f.out.String(), err)
			}
			if printed.GetSuccess().GetRepository().GetId() != "repo-9" || printed.GetSuccess().GetAlreadyKnown() != tt.wantAlready {
				t.Fatalf("printed %v, want repo-9 with already_known %v", &printed, tt.wantAlready)
			}
		})
	}
}

func TestRepositoryRegisterSurfacesTheDaemonsErrorArms(t *testing.T) {
	tests := []struct {
		name  string
		cause *agentreplv1.RegisterRepositoryError
		want  string
		said  string
	}{
		{name: "not in a repository", cause: &agentreplv1.RegisterRepositoryError{Cause: &agentreplv1.RegisterRepositoryError_NotInARepository{NotInARepository: &agentreplv1.RegisterRepositoryNotInARepository{}}}, want: "notInARepository",
			said: "/nowhere lies inside no git work tree, or inside a bare repository, which has no main worktree"},
		{name: "an unreadable path", cause: &agentreplv1.RegisterRepositoryError{Cause: &agentreplv1.RegisterRepositoryError_UnreadablePath{UnreadablePath: &agentreplv1.RegisterRepositoryUnreadablePath{}}}, want: "unreadablePath",
			said: "/nowhere cannot be read: it is not there, or its directory cannot be stat'ed"},
		{name: "inside a temporary directory", cause: &agentreplv1.RegisterRepositoryError{Cause: &agentreplv1.RegisterRepositoryError_InsideTemporaryDirectory{InsideTemporaryDirectory: &agentreplv1.RegisterRepositoryInsideTemporaryDirectory{Dir: "/tmp/x", TemporaryRoot: "/tmp"}}}, want: "insideTemporaryDirectory",
			said: "the repository's main worktree /tmp/x lies inside the temporary directory /tmp"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.registered = &agentreplv1.RegisterRepositoryResponse{Result: &agentreplv1.RegisterRepositoryResponse_Error{Error: tt.cause}}

			// Act
			code := f.run(repositoryNoun, "register", "/nowhere")

			// Assert
			if code != exitRefused || !strings.Contains(f.out.String(), tt.want) || !strings.Contains(f.errOut.String(), tt.said) {
				t.Fatalf("exit %d, stdout %q, stderr %q; want refused naming %s, saying %q", code, f.out.String(), f.errOut.String(), tt.want, tt.said)
			}
		})
	}
}

func TestRepositoryRegisterNeedsExactlyOnePath(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no path", args: nil},
		{name: "two paths", args: []string{"/a", "/b"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(repositoryNoun, append([]string{"register"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d with %d request(s), want a usage failure and none", code, len(f.client.requests))
			}
		})
	}
}

func TestRepositoryForgetSendsItsTarget(t *testing.T) {
	tests := []struct {
		name      string
		args      []string
		wantPath  string
		wantUnder string
	}{
		{name: "a repository by an absolute path", args: []string{"/work/one/src"}, wantPath: "/work/one/src"},
		{name: "here is the working directory", args: []string{"here"}, wantPath: "/wt/caller/src"},
		{name: "a relative path counts from the working directory", args: []string{"../lib"}, wantPath: "/wt/caller/lib"},
		{name: "every repository under a directory", args: []string{"-under", "/work"}, wantUnder: "/work"},
		{name: "a relative directory counts from the working directory", args: []string{"-under", ".."}, wantUnder: "/wt/caller"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(repositoryNoun, append([]string{"forget"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q; want success", code, f.errOut.String())
			}
			req := only[*agentreplv1.ForgetRepositoryRequest](t, f)
			if req.GetContaining().GetPath() != tt.wantPath || req.GetUnder().GetDir() != tt.wantUnder {
				t.Fatalf("request %v, want path %q under %q", req, tt.wantPath, tt.wantUnder)
			}
		})
	}
}

func TestRepositoryForgetPrintsTheForgottenRepositories(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.forgotten = &agentreplv1.ForgetRepositoryResponse{Result: &agentreplv1.ForgetRepositoryResponse_Success{Success: &agentreplv1.ForgetRepositorySuccess{
		Forgotten: []*agentreplv1.ForgottenRepository{{Repository: &workspacev1.RepositoryRef{Id: "repo-9", Dir: "/work/one"}}}}}}

	// Act
	code := f.run(repositoryNoun, "forget", "-under", "/work")

	// Assert
	var printed agentreplv1.ForgetRepositoryResponse
	if err := protojson.Unmarshal(f.out.Bytes(), &printed); err != nil || code != exitSuccess {
		t.Fatalf("exit %d, stdout %q (%v); want a protojson success", code, f.out.String(), err)
	}
	if got := printed.GetSuccess().GetForgotten(); len(got) != 1 || got[0].GetRepository().GetId() != "repo-9" {
		t.Fatalf("printed %v, want repo-9 forgotten", &printed)
	}
}

func TestRepositoryForgetSurfacesTheDaemonsErrorArm(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.forgotten = &agentreplv1.ForgetRepositoryResponse{Result: &agentreplv1.ForgetRepositoryResponse_Error{Error: &agentreplv1.ForgetRepositoryError{
		Cause: &agentreplv1.ForgetRepositoryError_UnknownRepository{UnknownRepository: &agentreplv1.ForgetRepositoryUnknownRepository{Dir: "/work/one"}}}}}

	// Act
	code := f.run(repositoryNoun, "forget", "/work/one")

	// Assert
	if code != exitRefused || !strings.Contains(f.out.String(), "unknownRepository") || !strings.Contains(f.errOut.String(), "does not know the repository at /work/one") {
		t.Fatalf("exit %d, stdout %q, stderr %q; want refused naming unknownRepository", code, f.out.String(), f.errOut.String())
	}
}

func TestRepositoryForgetNeedsExactlyOneTarget(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "nothing", args: nil},
		{name: "two paths", args: []string{"/a", "/b"}},
		{name: "a path and a directory", args: []string{"-under", "/work", "/a"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(repositoryNoun, append([]string{"forget"}, tt.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d with %d request(s), want a usage failure and none", code, len(f.client.requests))
			}
		})
	}
}

func TestPathFromHere(t *testing.T) {
	tests := []struct {
		arg, want string
	}{
		{arg: "here", want: "/wt/caller/src"},
		{arg: "/abs/./dir/", want: "/abs/dir"},
		{arg: "../lib", want: "/wt/caller/lib"},
	}
	for _, tt := range tests {
		t.Run(tt.arg, func(t *testing.T) {
			// Arrange
			c := &cliCall{deps: cliDeps{getwd: func() (string, error) { return "/wt/caller/src", nil }}, errOut: io.Discard}

			// Act
			got, ok := c.pathFromHere(tt.arg)

			// Assert
			if !ok || got != tt.want {
				t.Fatalf("pathFromHere(%q) = (%q, %v), want %q", tt.arg, got, ok, tt.want)
			}
		})
	}
}

func TestPathFromHereReportsAnUnreadableWorkingDirectory(t *testing.T) {
	// Arrange
	var errOut bytes.Buffer
	c := &cliCall{deps: cliDeps{getwd: func() (string, error) { return "", errors.New("gone") }}, errOut: &errOut}

	// Act
	_, ok := c.pathFromHere("here")

	// Assert
	if ok || !strings.Contains(errOut.String(), "read the working directory: gone") {
		t.Fatalf("pathFromHere = %v, stderr %q; want the failure reported", ok, errOut.String())
	}
}

func TestTheRepositoryNounListsRegisterInItsUsage(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(repositoryNoun, "teleport")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "agent-repld repository register here|PATH") {
		t.Fatalf("exit %d, stderr %q; want the usage listing register", code, f.errOut.String())
	}
}

func TestPullRequestVerbsSendTheirRequests(t *testing.T) {
	ref := &agentreplv1.PullRequestRef{Owner: "o", Repo: "r", Number: 7}
	tests := []struct {
		name  string
		args  []string
		check func(t *testing.T, f *cliFixture)
	}{
		{name: "pr-subscribe sends #N for the daemon to resolve, asking every event by default", args: []string{"pr-subscribe", "here", "-pr", "#7"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribePullRequestRequest](t, f)
				if req.GetText() != "#7" || len(req.GetEvents()) != len(pullRequestEventOrder) {
					t.Errorf("request = %v, want #7 with every event", req)
				}
			}},
		{name: "pr-subscribe sends OWNER/REPO#N as a ref", args: []string{"pr-subscribe", "here", "-pr", "o/r#7", "-events", "checks"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribePullRequestRequest](t, f)
				if !proto.Equal(req.GetRef(), ref) || len(req.GetEvents()) != 1 {
					t.Errorf("request = %v, want the ref and checks", req)
				}
			}},
		{name: "pr-unsubscribe sends a url as a ref", args: []string{"pr-unsubscribe", "here", "-pr", "https://github.com/o/r/pull/7"},
			check: func(t *testing.T, f *cliFixture) {
				if req := only[*agentreplv1.UnsubscribePullRequestRequest](t, f); !proto.Equal(req.GetPullRequest(), ref) {
					t.Errorf("request = %v, want the ref", req)
				}
			}},
		{name: "pr-subscriptions lists", args: []string{"pr-subscriptions", "here"},
			check: func(t *testing.T, f *cliFixture) {
				if req := only[*agentreplv1.ListPullRequestSubscriptionsRequest](t, f); req.GetSubscriber() == nil {
					t.Errorf("request = %v, want the subscriber", req)
				}
			}},
		{name: "pr-subscribe asks for the merge queue", args: []string{"pr-subscribe", "here", "-pr", "o/r#7", "-events", "merge_queue,state"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribePullRequestRequest](t, f)
				want := []agentreplv1.PullRequestNoticeEvent{agentreplv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_MERGE_QUEUE, agentreplv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_STATE}
				if !slices.Equal(req.GetEvents(), want) {
					t.Errorf("events = %v, want %v", req.GetEvents(), want)
				}
			}},
		{name: "pr-subscribe asks for the merge alone", args: []string{"pr-subscribe", "here", "-pr", "o/r#7", "-events", "merged"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribePullRequestRequest](t, f)
				want := []agentreplv1.PullRequestNoticeEvent{agentreplv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_MERGED}
				if !slices.Equal(req.GetEvents(), want) {
					t.Errorf("events = %v, want %v", req.GetEvents(), want)
				}
			}},
		{name: "gh-queue-subscribe follows the workspace's own repository's default branch", args: []string{"gh-queue-subscribe", "here"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribeGithubMergeQueueRequest](t, f)
				if req.GetSubscribers() == nil || req.Branch != nil {
					t.Errorf("request = %v, want the subscriber's repository and no branch", req)
				}
			}},
		{name: "gh-queue-subscribe follows a named repository's branch", args: []string{"gh-queue-subscribe", "here", "-repository", "o/r", "-branch", "release"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribeGithubMergeQueueRequest](t, f)
				if req.GetNamed().GetOwner() != "o" || req.GetNamed().GetRepo() != "r" || req.GetBranch() != "release" {
					t.Errorf("request = %v, want o/r on release", req)
				}
			}},
		{name: "gh-queue-unsubscribe sends the queue", args: []string{"gh-queue-unsubscribe", "here", "-queue", "o/r@main"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.UnsubscribeGithubMergeQueueRequest](t, f)
				if req.GetMergeQueue().GetRepository().GetOwner() != "o" || req.GetMergeQueue().GetRepository().GetRepo() != "r" || req.GetMergeQueue().GetBranch() != "main" {
					t.Errorf("request = %v, want o/r@main", req)
				}
			}},
		{name: "gh-queue-subscriptions lists", args: []string{"gh-queue-subscriptions", "here"},
			check: func(t *testing.T, f *cliFixture) {
				if req := only[*agentreplv1.ListGithubMergeQueueSubscriptionsRequest](t, f); req.GetSubscriber() == nil {
					t.Errorf("request = %v, want the subscriber", req)
				}
			}},
		{name: "run-subscribe sends a run's address for the daemon to read", args: []string{"run-subscribe", "here", "-run", "https://github.com/ChessCom/explanation-engine/actions/runs/43771255095"},
			check: func(t *testing.T, f *cliFixture) {
				if req := only[*agentreplv1.SubscribeGithubWorkflowRunRequest](t, f); req.GetUrl() != "https://github.com/ChessCom/explanation-engine/actions/runs/43771255095" {
					t.Errorf("request = %v, want the address", req)
				}
			}},
		{name: "run-subscribe names a bare id in the workspace's own repository", args: []string{"run-subscribe", "here", "-run", "43771255095"},
			check: func(t *testing.T, f *cliFixture) {
				if req := only[*agentreplv1.SubscribeGithubWorkflowRunRequest](t, f); req.GetInSubscribersRepository().GetRunId() != 43771255095 {
					t.Errorf("request = %v, want the id in the subscriber's repository", req)
				}
			}},
		{name: "run-subscribe names an id in a named repository", args: []string{"run-subscribe", "here", "-run", "43771255095", "-repository", "o/r"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.SubscribeGithubWorkflowRunRequest](t, f)
				if !proto.Equal(req.GetNamed(), workflowRunRef(wsm.GithubWorkflowRunKey{Owner: "o", Repo: "r", RunID: 43771255095})) {
					t.Errorf("request = %v, want o/r's run", req)
				}
			}},
		{name: "run-unsubscribe reads the run's address", args: []string{"run-unsubscribe", "here", "-run", "https://github.com/o/r/actions/runs/9/job/2"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.UnsubscribeGithubWorkflowRunRequest](t, f)
				if !proto.Equal(req.GetRun(), workflowRunRef(wsm.GithubWorkflowRunKey{Owner: "o", Repo: "r", RunID: 9})) {
					t.Errorf("request = %v, want o/r's run 9", req)
				}
			}},
		{name: "run-unsubscribe names an id in a named repository", args: []string{"run-unsubscribe", "here", "-run", "9", "-repository", "o/r"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.UnsubscribeGithubWorkflowRunRequest](t, f)
				if !proto.Equal(req.GetRun(), workflowRunRef(wsm.GithubWorkflowRunKey{Owner: "o", Repo: "r", RunID: 9})) {
					t.Errorf("request = %v, want o/r's run 9", req)
				}
			}},
		{name: "run-subscriptions lists", args: []string{"run-subscriptions", "here"},
			check: func(t *testing.T, f *cliFixture) {
				if req := only[*agentreplv1.ListGithubWorkflowRunSubscriptionsRequest](t, f); req.GetSubscriber() == nil {
					t.Errorf("request = %v, want the subscriber", req)
				}
			}},
		{name: "pr-comment replies in a thread", args: []string{"pr-comment", "here", "-pr", "o/r#7", "-body", "done", "-in-reply-to", "5"},
			check: func(t *testing.T, f *cliFixture) {
				req := only[*agentreplv1.CommentOnPullRequestRequest](t, f)
				if req.GetReply().GetInReplyToCommentId() != 5 || req.GetReply().GetMarkdown() != "done" || !proto.Equal(req.GetPullRequest(), ref) {
					t.Errorf("request = %v, want a reply to 5", req)
				}
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			tt.check(t, f)
		})
	}
}

func TestRepositoryFlag(t *testing.T) {
	tests := []struct {
		text        string
		owner, repo string
		ok          bool
	}{
		{text: "o/r", owner: "o", repo: "r", ok: true},
		{text: "o", ok: false},
		{text: "/r", ok: false},
		{text: "o/", ok: false},
		{text: "o/r/x", ok: false},
	}
	for _, tt := range tests {
		t.Run(tt.text, func(t *testing.T) {
			// Act
			owner, repo, ok := repositoryFlag(tt.text)

			// Assert
			if owner != tt.owner || repo != tt.repo || ok != tt.ok {
				t.Fatalf("repositoryFlag(%q) = %q, %q, %v; want %q, %q, %v", tt.text, owner, repo, ok, tt.owner, tt.repo, tt.ok)
			}
		})
	}
}

func TestPullRequestEventSpellingsAreTheContractsEvents(t *testing.T) {
	// Assert: one spelling per declared event, in number order, each naming
	// its own event, and the default asking every one.
	if want := len(agentreplv1.PullRequestNoticeEvent_name) - 1; len(pullRequestEventOrder) != want || len(pullRequestEvents) != want {
		t.Fatalf("spellings %v, want one per declared event (%d)", pullRequestEventOrder, want)
	}
	for i, name := range pullRequestEventOrder {
		e := pullRequestEvents[name]
		if int32(e) != int32(i+1) || pullRequestEventPrefix+strings.ToUpper(name) != e.String() {
			t.Fatalf("%q spells %v, want event %d", name, e, i+1)
		}
	}
	if allPullRequestEvents != strings.Join(pullRequestEventOrder, ",") {
		t.Fatalf("default = %q, want every event", allPullRequestEvents)
	}
}

func TestPullRequestVerbsRefuseAMalformedCall(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "pr-subscribe naming no pull request", args: []string{"pr-subscribe", "here"}},
		{name: "pr-subscribe naming an unknown event", args: []string{"pr-subscribe", "here", "-pr", "#7", "-events", "pushes"}},
		{name: "gh-queue-subscribe naming a malformed repository", args: []string{"gh-queue-subscribe", "here", "-repository", "o"}},
		{name: "gh-queue-unsubscribe naming no branch", args: []string{"gh-queue-unsubscribe", "here", "-queue", "o/r"}},
		{name: "pr-unsubscribe naming #N", args: []string{"pr-unsubscribe", "here", "-pr", "#7"}},
		{name: "run-subscribe naming no run", args: []string{"run-subscribe", "here"}},
		{name: "run-subscribe naming a zero id", args: []string{"run-subscribe", "here", "-run", "0"}},
		{name: "run-subscribe naming a repository beside an address", args: []string{"run-subscribe", "here", "-run", "https://github.com/o/r/actions/runs/9", "-repository", "o/r"}},
		{name: "run-subscribe naming a malformed repository", args: []string{"run-subscribe", "here", "-run", "9", "-repository", "o"}},
		{name: "run-unsubscribe naming a bare id with no repository", args: []string{"run-unsubscribe", "here", "-run", "9"}},
		{name: "run-unsubscribe naming no run's address", args: []string{"run-unsubscribe", "here", "-run", "https://github.com/o/r/pull/9"}},
		{name: "pr-comment with no body", args: []string{"pr-comment", "here", "-pr", "o/r#7"}},
		{name: "pr-comment with both bodies", args: []string{"pr-comment", "here", "-pr", "o/r#7", "-body", "x", "-body-file", "/f"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code == exitSuccess {
				t.Fatalf("exit %d, want a usage failure", code)
			}
		})
	}
}

func TestNotifyPostsTheBannerForTheNamedWorkspace(t *testing.T) {
	tests := []struct {
		name   string
		target string
		wantID string
	}{
		{name: "another workspace, by name", target: "peer", wantID: "ws-peer"},
		{name: "the calling workspace", target: "here", wantID: "ws-caller"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "notify", tt.target, "The build is green")

			// Assert
			req := only[*agentreplv1.NotifyWorkspaceRequest](t, f)
			if code != exitSuccess || req.GetWorkspace().GetId() != tt.wantID || req.GetMessage() != "The build is green" {
				t.Fatalf("exit %d, request %v; want %s notified with the text", code, req, tt.wantID)
			}
		})
	}
}

func TestNotifyRefusesAMalformedCall(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no text", args: []string{"notify", "peer"}},
		{name: "blank text", args: []string{"notify", "peer", "  "}},
		{name: "two texts", args: []string{"notify", "peer", "one", "two"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code == exitSuccess || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, sent %v; want a usage failure and nothing sent", code, f.client.requests)
			}
		})
	}
}

func TestOpenLinkOpensTheLinkForTheNamedWorkspace(t *testing.T) {
	tests := []struct {
		name   string
		target string
		wantID string
	}{
		{name: "another workspace, by name", target: "peer", wantID: "ws-peer"},
		{name: "the calling workspace", target: "here", wantID: "ws-caller"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "open-link", tt.target, "https://x.com/device?code=AB")

			// Assert
			req := only[*agentreplv1.OpenExternalRequest](t, f)
			if code != exitSuccess || req.GetWorkspace().GetId() != tt.wantID || req.GetUrl() != "https://x.com/device?code=AB" {
				t.Fatalf("exit %d, request %v; want the link opened for %s", code, req, tt.wantID)
			}
		})
	}
}

func TestOpenLinkRefusesAMalformedCall(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no link", args: []string{"open-link", "peer"}},
		{name: "blank link", args: []string{"open-link", "peer", "  "}},
		{name: "two links", args: []string{"open-link", "peer", "https://a.com", "https://b.com"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code == exitSuccess || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, sent %v; want a usage failure and nothing sent", code, f.client.requests)
			}
		})
	}
}

func TestWorkspaceVerbsSayTheMissingGeometrysRefusalInPlainEnglish(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(c *cliClient)
		args    []string
		want    string
	}{
		{name: "finished", arrange: func(c *cliClient) {
			c.finish = &agentreplv1.FinishWorkspaceResponse{Result: &agentreplv1.FinishWorkspaceResponse_Error{Error: &agentreplv1.FinishWorkspaceError{
				Cause: &agentreplv1.FinishWorkspaceError_NoLayoutFacts{NoLayoutFacts: &agentreplv1.FinishWorkspaceNoLayoutFacts{}}}}}
		}, args: []string{"finished", "peer", "-placement", "back"},
			want: "peer records no merge geometry, so nothing says where it lands; record it by restating where the workspace lands: `agent-repld workspace set peer -lands-into main`"},
		{name: "set -one-shot", arrange: func(c *cliClient) {
			c.oneShot = &agentreplv1.SetWorkspaceOneShotResponse{Result: &agentreplv1.SetWorkspaceOneShotResponse_Error{Error: &agentreplv1.SetWorkspaceOneShotError{
				Cause: &agentreplv1.SetWorkspaceOneShotError_NoCreationJob{NoCreationJob: &agentreplv1.SetWorkspaceOneShotNoCreationJob{}}}}}
		}, args: []string{"set", "peer", "-one-shot"},
			want: "peer records no creation job to mark; record it by restating where the workspace lands"},
		{name: "set -parent", arrange: func(c *cliClient) {
			c.retargeted = &agentreplv1.SetWorkspaceParentResponse{Result: &agentreplv1.SetWorkspaceParentResponse_Error{Error: &agentreplv1.SetWorkspaceParentError{
				Cause: &agentreplv1.SetWorkspaceParentError_NoMergeLayout{NoMergeLayout: &agentreplv1.SetWorkspaceParentNoMergeLayout{}}}}}
		}, args: []string{"set", "peer", "-parent", "caller"},
			want: "peer records no merge geometry to keep; restate where it lands with -lands-into main"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			tt.arrange(f.client)

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code != exitRefused || !strings.Contains(f.errOut.String(), tt.want) {
				t.Fatalf("exit %d, stderr %q; want refused saying %q", code, f.errOut.String(), tt.want)
			}
		})
	}
}

func boolPtr(b bool) *bool { return &b }

// offQueueListing is queues listing each (name, workspace) pair off a queue.
func offQueueListing(entries ...[2]string) *agentreplv1.GetMergeQueueStatusResponse {
	queue := &agentreplv1.MergeQueueStatus{}
	for _, e := range entries {
		queue.OffQueue = append(queue.OffQueue, &agentreplv1.MergeQueueStatusOffQueue{Name: e[0], Workspace: &workspacev1.WorkspaceRef{Id: e[1]}})
	}
	return &agentreplv1.GetMergeQueueStatusResponse{Result: &agentreplv1.GetMergeQueueStatusResponse_Success{Success: &agentreplv1.GetMergeQueueStatusSuccess{Queues: []*agentreplv1.MergeQueueStatus{queue}}}}
}

func TestRequeueAsksForTheMergeOffItsQueueByItsName(t *testing.T) {
	tests := []struct {
		name      string
		args      []string
		wantFront bool
		wantModel string
	}{
		{name: "at the back by default", args: []string{"pt3-sentences"}},
		{name: "at the front", args: []string{"-placement", "front", "pt3-sentences"}, wantFront: true},
		{name: "on a model", args: []string{"-model", "claude-opus-5-5", "pt3-sentences"}, wantModel: "claude-opus-5-5"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the name is listed off a queue, and in no line.
			f := newCLIFixture()
			f.client.queues = offQueueListing([2]string{"pt3-sentences", "ws-evicted"})

			// Act
			code := f.run(mergeQueueNoun, append([]string{"requeue"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.RequeueMergeRequest](t, f)
			if req.GetWorkspace().GetId() != "ws-evicted" || (req.GetPlacement().GetFront() != nil) != tt.wantFront ||
				req.GetModel().GetName() != tt.wantModel || req.GetRequester() == nil {
				t.Fatalf("request = %v, want ws-evicted front %v model %q from the caller", req, tt.wantFront, tt.wantModel)
			}
		})
	}
}

func TestDiscardAsksForTheMergeOffItsQueueByItsName(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.queues = offQueueListing([2]string{"pt3-sentences", "ws-evicted"})

	// Act
	code := f.run(mergeQueueNoun, "discard", "pt3-sentences")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	if req := only[*agentreplv1.DiscardMergeRequest](t, f); req.GetWorkspace().GetId() != "ws-evicted" || req.GetRequester() == nil {
		t.Fatalf("request = %v, want ws-evicted discarded by the caller", req)
	}
}

// TestTheOffQueueVerbsReadOnlyTheMergesOffTheQueues pins the shared mergeArg:
// a requeue or discard addresses a name listed off a queue, never one in line,
// and a dequeue the reverse.
func TestTheOffQueueVerbsReadOnlyTheMergesOffTheQueues(t *testing.T) {
	tests := []struct {
		verb   string
		queues *agentreplv1.GetMergeQueueStatusResponse
		stderr string
	}{
		{verb: "requeue", queues: queuesListing([2]string{"peer", "ws-a"}), stderr: `no merge off any queue is named "peer"`},
		{verb: "discard", queues: queuesListing([2]string{"peer", "ws-a"}), stderr: `no merge off any queue is named "peer"`},
		{verb: "requeue", queues: offQueueListing([2]string{"peer", "ws-a"}, [2]string{"peer", "ws-b"}), stderr: `2 merges off the queues are named "peer"`},
		{verb: "dequeue", queues: offQueueListing([2]string{"peer", "ws-a"}), stderr: `no merge in any queue is named "peer"`},
	}
	for _, tt := range tests {
		t.Run(tt.verb+" "+tt.stderr, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.queues = tt.queues

			// Act
			code := f.run(mergeQueueNoun, tt.verb, "peer")

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.stderr) {
				t.Fatalf("exit %d, stderr %q, want a failure saying %q", code, f.errOut.String(), tt.stderr)
			}
		})
	}
}

func TestDeployCheckSendsTheDecisionAndItsSummary(t *testing.T) {
	tests := []struct {
		name     string
		args     []string
		escalate bool
	}{
		{name: "an approval", args: []string{"check", "approve", "-summary", "clean"}},
		{name: "an escalation", args: []string{"check", "escalate", "-summary", "page boots regressed"}, escalate: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			m := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetDeployCheck()
			if (m.GetEscalate() != nil) != tt.escalate || m.GetSummary() != tt.args[3] {
				t.Fatalf("deploy check = %v, want escalate %v with %q", m, tt.escalate, tt.args[3])
			}
		})
	}
}

// aProblemJSON is a dispatch's one problem, as an intake writes it.
const aProblemJSON = `[{"statement": "the reaper errors on every pass", "evidence": ["{\"level\":\"error\"}"]}]`

func TestDeployCheckDispatchesTheProblemsReadFromStandardInput(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.stdin = aProblemJSON

	// Act
	code := f.run(mergeQueueNoun, "check", "dispatch", "-summary", "the reaper broke")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	m := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetDeployCheck()
	d := m.GetDispatch()
	if d == nil || m.GetSummary() != "the reaper broke" {
		t.Fatalf("deploy check = %v, want a dispatch", m)
	}
	if len(d.GetProblems()) != 1 || d.GetProblems()[0].GetStatement() != "the reaper errors on every pass" || d.GetProblems()[0].GetEvidence()[0] != `{"level":"error"}` {
		t.Fatalf("problems = %v, want the one read, its evidence verbatim", d.GetProblems())
	}
}

func TestDeployCheckDispatchCarriesEachProblemsRaceFindings(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.stdin = `[{"statement": "the reaper races its sweep", "evidence": [], "race_findings": [{"suite": "daemon", "test": "TestA"}, {"suite": "webapp", "test": "b"}]}]`

	// Act
	code := f.run(mergeQueueNoun, "check", "dispatch", "-summary", "a race")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	problems := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetDeployCheck().GetDispatch().GetProblems()
	if len(problems) != 1 {
		t.Fatalf("problems = %v, want the one read", problems)
	}
	var got []string
	for _, r := range problems[0].GetRaceFindings() {
		got = append(got, r.GetSuite()+"/"+r.GetTest())
	}
	if !slices.Equal(got, []string{"daemon/TestA", "webapp/b"}) {
		t.Fatalf("race findings = %v, want both, in order", got)
	}
}

func TestDeployCheckEscalatesWithItsFindingsWhenAsked(t *testing.T) {
	tests := []struct {
		name         string
		args         []string
		stdin        string
		wantProblems int
	}{
		{name: "an escalation on its summary alone", args: []string{"check", "escalate", "-summary", "over to you"}},
		{name: "an escalation with its findings", args: []string{"check", "escalate", "-problems", "-summary", "over to you"}, stdin: aProblemJSON, wantProblems: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.stdin = tt.stdin

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			e := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetDeployCheck().GetEscalate()
			if e == nil || len(e.GetProblems()) != tt.wantProblems {
				t.Fatalf("escalate = %v, want %d problems", e, tt.wantProblems)
			}
		})
	}
}

func TestDeployCheckApprovesPastTheGroupsItIgnoresWhenAsked(t *testing.T) {
	tests := []struct {
		name        string
		args        []string
		stdin       string
		wantIgnored int
	}{
		{name: "an approval on its summary alone", args: []string{"check", "approve", "-summary", "clean"}},
		{name: "an approval naming its ignored groups", args: []string{"check", "approve", "-problems", "-summary", "clean"}, stdin: aProblemJSON, wantIgnored: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.stdin = tt.stdin

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			a := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetDeployCheck().GetApprove()
			if a == nil || len(a.GetIgnored()) != tt.wantIgnored {
				t.Fatalf("approve = %v, want %d ignored groups", a, tt.wantIgnored)
			}
		})
	}
}

func TestDeployCheckIgnoreAndUnignoreChangeTheRecordsTheChecksLeaveOut(t *testing.T) {
	tests := []struct {
		name     string
		args     []string
		wantAdd  bool
		wantText string
		wantSet  bool
	}{
		{name: "ignore records a kind of one operation's records holding a text",
			args:    []string{"check", "ignore", "-operation", "daemon.ghclient.post", "-message", "Parent comment not found", "-why", "GitHub's own"},
			wantAdd: true, wantText: "Parent comment not found", wantSet: true},
		{name: "ignore with no text names every record of the operation",
			args:    []string{"check", "ignore", "-operation", "elisp.spell", "-why", "user-driven"},
			wantAdd: true},
		{name: "unignore withdraws a kind",
			args:     []string{"check", "unignore", "-operation", "daemon.ghclient.post", "-message", "Parent comment not found"},
			wantText: "Parent comment not found", wantSet: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			change := only[*agentreplv1.UpdateMergeQueueRequest](t, f).GetIgnoredRecords()
			kind := change.GetAdd().GetKind()
			if !tt.wantAdd {
				kind = change.GetRemove().GetKind()
			}
			if (change.GetAdd() != nil) != tt.wantAdd || kind.GetOperation() != tt.args[3] || kind.GetMessageContains() != tt.wantText || (kind.MessageContains != nil) != tt.wantSet {
				t.Fatalf("the change = %v, want add %v of %s holding %q", change, tt.wantAdd, tt.args[3], tt.wantText)
			}
		})
	}
}

func TestDeployCheckRefusesAMalformedCall(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		stdin string
		want  string
	}{
		{name: "no decision", args: []string{"check", "-summary", "x"}, want: "approve, escalate or dispatch"},
		{name: "an unknown decision", args: []string{"check", "reject", "-summary", "x"}, want: "not \"reject\""},
		{name: "an ignore naming no operation", args: []string{"check", "ignore", "-why", "w"}, want: "-operation is required"},
		{name: "an ignore giving no reason", args: []string{"check", "ignore", "-operation", "op"}, want: "-why is required"},
		{name: "an unignore naming no operation", args: []string{"check", "unignore"}, want: "-operation is required"},
		{name: "no summary", args: []string{"check", "approve"}, want: "-summary is required"},
		{name: "the retired remediation choice", args: []string{"check", "dispatch", "-fresh", "-summary", "x"}, stdin: aProblemJSON, want: "-fresh"},
		{name: "a dispatch whose problems are not JSON", args: []string{"check", "dispatch", "-summary", "x"}, stdin: "the reaper", want: "as a JSON list"},
		{name: "a dispatch with an unknown field", args: []string{"check", "dispatch", "-summary", "x"}, stdin: `[{"statement":"s","evidence":["e"],"cause":"c"}]`, want: "as a JSON list"},
		{name: "a dispatch of no problem", args: []string{"check", "dispatch", "-summary", "x"}, stdin: "[]", want: "at least one problem"},
		{name: "a dispatch reading -problems", args: []string{"check", "dispatch", "-problems", "-summary", "x"}, stdin: aProblemJSON, want: "a dispatch always reads its problems"},
		{name: "an approval whose ignored groups are not JSON", args: []string{"check", "approve", "-problems", "-summary", "x"}, stdin: "the reaper", want: "as a JSON list"},
		{name: "an escalation whose problems are not JSON", args: []string{"check", "escalate", "-problems", "-summary", "x"}, stdin: "the reaper", want: "as a JSON list"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.stdin = tt.stdin

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.want) {
				t.Fatalf("exit %d, stderr %q, want a refusal naming %q", code, f.errOut.String(), tt.want)
			}
		})
	}
}

func TestGiveUpNamesTheCallersOwnMergeAndItsReason(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "give-up", "-reason", "the conflict needs a redesign")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	req := only[*agentreplv1.UpdateMergeQueueRequest](t, f)
	give := req.GetGiveUp()
	if give.GetWorkspace().GetId() != "ws-caller" || give.GetReason() != "the conflict needs a redesign" || req.GetRequester().GetWorkspace().GetWorkspace().GetId() != "ws-caller" {
		t.Fatalf("request = %v, want the caller's own merge given up by the caller, with its reason", req)
	}
}

func TestGiveUpRefusesWhatItCannotSend(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no reason", args: []string{"give-up"}},
		{name: "a blank reason", args: []string{"give-up", "-reason", "  "}},
		{name: "another merge", args: []string{"give-up", "-reason", "why", "ws-other"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code == exitSuccess || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, sent %d; want a usage failure and nothing sent", code, len(f.client.requests))
			}
		})
	}
}

// TestEveryOwnRepairVerbIsQueueOwnRepairs pins that every verb a merge's own
// agent sends from its repair turn shares queueOwnRepair's shape: each refuses
// a named merge in queueOwnRepair's own words.
func TestEveryOwnRepairVerbIsQueueOwnRepairs(t *testing.T) {
	for _, verb := range []string{"give-up", "already-landed"} {
		t.Run(verb, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, verb, "-reason", "why", "ws-other")

			// Assert
			if code == exitSuccess || !strings.Contains(f.errOut.String(), verb+" takes no merge: an agent acts only on its own workspace's merge") {
				t.Fatalf("exit %d, stderr %q; want queueOwnRepair's refusal", code, f.errOut.String())
			}
		})
	}
}

func TestAlreadyLandedNamesTheCallersOwnMergeAndItsReason(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "already-landed", "-reason", "master carries it as 774e33bd4b")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	req := only[*agentreplv1.UpdateMergeQueueRequest](t, f)
	landed := req.GetAlreadyLanded()
	if landed.GetWorkspace().GetId() != "ws-caller" || landed.GetReason() != "master carries it as 774e33bd4b" || req.GetRequester().GetWorkspace().GetWorkspace().GetId() != "ws-caller" {
		t.Fatalf("request = %v, want the caller's own merge declared by the caller, with its reason", req)
	}
}

func TestAlreadyLandedRefusesWhatItCannotSend(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{name: "no reason", args: []string{"already-landed"}},
		{name: "a blank reason", args: []string{"already-landed", "-reason", "  "}},
		{name: "another merge", args: []string{"already-landed", "-reason", "why", "ws-other"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, tt.args...)

			// Assert
			if code == exitSuccess || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, sent %d; want a usage failure and nothing sent", code, len(f.client.requests))
			}
		})
	}
}

func TestLocateOne(t *testing.T) {
	tests := []struct {
		name       string
		rows       []*frontendv1.RosterRow
		wantID     string
		wantOK     bool
		wantStderr string
	}{
		{name: "none located answers nil", wantOK: true},
		{name: "one located answers it", rows: []*frontendv1.RosterRow{cliRow("ws-a", "/w/a", "a")}, wantID: "ws-a", wantOK: true},
		{name: "more than one is refused saying how many matched", rows: []*frontendv1.RosterRow{cliRow("ws-a", "/w/a", "twin"), cliRow("ws-b", "/w/b", "twin")},
			wantStderr: `2 workspaces are named "twin"`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var errOut bytes.Buffer
			c := &cliCall{ctx: context.Background(), deps: cliDeps{locate: locateOver(tt.rows...)}, errOut: &errOut, name: "workspace test"}
			req := &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Named{Named: &agentreplv1.LocateWorkspaceNamed{Name: "twin"}}}
			if tt.wantID != "" {
				req = &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: "/w/a"}}}
			}

			// Act
			ref, ok := c.locateOne(req, `are named "twin"`)

			// Assert
			if ref.GetId() != tt.wantID || ok != tt.wantOK || !strings.Contains(errOut.String(), tt.wantStderr) || (tt.wantStderr == "") != (errOut.Len() == 0) {
				t.Fatalf("locateOne = %v, %v, stderr %q; want %q, %v, %q", ref, ok, errOut.String(), tt.wantID, tt.wantOK, tt.wantStderr)
			}
		})
	}
}

func TestPromptSlackForwardHandsTheThreadOn(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	thread := "https://acme.slack.com/archives/C0123/p1763300000000100"

	// Act
	code := f.run(workspaceNoun, "prompt", "-slack-forward", thread, "peer", "another reaction came in")

	// Assert
	req := only[*agentreplv1.SubmitPromptRequest](t, f)
	if code != exitSuccess || req.GetSlackForward().GetThreadUrl() != thread {
		t.Fatalf("exit %d, slack_forward %v; want the thread handed on", code, req.GetSlackForward())
	}
}

func TestPromptWithoutSlackForwardForwardsNoThread(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "prompt", "peer", "please rebase")

	// Assert
	req := only[*agentreplv1.SubmitPromptRequest](t, f)
	if code != exitSuccess || req.SlackForward != nil {
		t.Fatalf("exit %d, slack_forward %v; want none", code, req.SlackForward)
	}
}

func TestListLoginNamesTheWorkspaceWhoseLoginItNarrowsTo(t *testing.T) {
	tests := []struct {
		name string
		arg  string
		want string
	}{
		{name: "here is the calling workspace", arg: "here", want: "ws-caller"},
		{name: "a name is the workspace it names", arg: "peer", want: "ws-peer"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, "list", "-login", tt.arg)

			// Assert
			req := only[*agentreplv1.FindWorkspacesRequest](t, f)
			if code != exitSuccess || req.OnRoster == nil || req.GetLogin().GetOfWorkspace().GetId() != tt.want {
				t.Fatalf("exit %d, sent %v; want the roster narrowed to the login of %s", code, req, tt.want)
			}
		})
	}
}

func TestListLoginRootNamesTheLoginByItsRoot(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "list", "-login-root", "~/.claude-chesscom")

	// Assert
	req := only[*agentreplv1.FindWorkspacesRequest](t, f)
	if code != exitSuccess || req.OnRoster == nil || req.GetLogin().GetAccountRoot() != "/home/u/.claude-chesscom" {
		t.Fatalf("exit %d, sent %v; want the roster narrowed to the login of the expanded root", code, req)
	}
}

func TestFindReportsAnUnresolvableLoginRootBeforeCallingTheDaemon(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.home = func() (string, error) { return "", errors.New("$HOME is not defined") }

	// Act
	code := f.run(workspaceNoun, "find", "-login-root", "~/.claude")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "-login-root: resolve the home directory: $HOME is not defined") || len(f.client.requests) != 0 {
		t.Fatalf("exit %d, stderr %q, %d request(s); want the -login-root failure and no call", code, f.errOut.String(), len(f.client.requests))
	}
}

func TestListWithoutLoginNarrowsToNoLogin(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "list")

	// Assert
	req := only[*agentreplv1.FindWorkspacesRequest](t, f)
	if code != exitSuccess || req.Login != nil {
		t.Fatalf("exit %d, login %v; want none", code, req.Login)
	}
}

func TestMergeQueueLandingsSendsItsWindow(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		check func(*agentreplv1.ListMergeLandingsRequest) bool
	}{
		{name: "an age and no end", args: []string{"-repository", "here", "-since", "36h"}, check: func(r *agentreplv1.ListMergeLandingsRequest) bool {
			return r.GetSinceMs() == cliNow.Add(-36*time.Hour).UnixMilli() && r.UntilMs == nil && r.GetRepository() != nil
		}},
		{name: "a date and an end", args: []string{"-repository", "here", "-since", "2026-11-20T00:00:00Z", "-until", "1h"}, check: func(r *agentreplv1.ListMergeLandingsRequest) bool {
			return r.GetSinceMs() == time.Date(2026, 11, 20, 0, 0, 0, 0, time.UTC).UnixMilli() && r.UntilMs != nil && r.GetUntilMs() == cliNow.Add(-time.Hour).UnixMilli()
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{"landings"}, tt.args...)...)

			// Assert
			req := only[*agentreplv1.ListMergeLandingsRequest](t, f)
			if code != exitSuccess || !tt.check(req) {
				t.Fatalf("exit %d (stderr %q), request %v", code, f.errOut.String(), req)
			}
		})
	}
}

func TestMergeQueueLandingsRefusesAnIncompleteAsk(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "no repository", args: []string{"-since", "1d"}, want: "-repository is required"},
		{name: "no start", args: []string{"-repository", "here"}, want: "-since is required"},
		{name: "an unreadable start", args: []string{"-repository", "here", "-since", "yesterday"}, want: `-since: "yesterday" is no age`},
		{name: "an unreadable end", args: []string{"-repository", "here", "-since", "1d", "-until", "soon"}, want: `-until: "soon" is no age`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{"landings"}, tt.args...)...)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.want) || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, stderr %q, requests %v; want a usage failure naming %q", code, f.errOut.String(), f.client.requests, tt.want)
			}
		})
	}
}

func TestMergeQueueRecordLandingNamesItsCaller(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "record-landing", "-repository", "here", "-branch", "feature", "-head", "abc123")

	// Assert
	req := only[*agentreplv1.RecordDirectLandingRequest](t, f)
	if code != exitSuccess || req.GetBranch() != "feature" || req.GetLandedHead() != "abc123" || req.GetCaller().GetId() != "ws-caller" || req.GetRepository() == nil {
		t.Fatalf("exit %d (stderr %q), request %v; want ws-caller's landing of feature at abc123", code, f.errOut.String(), req)
	}
}

func TestMergeQueueRecordLandingRefusesAMissingFlag(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "no repository", args: []string{"-branch", "feature", "-head", "abc"}, want: "-repository is required"},
		{name: "no branch", args: []string{"-repository", "here", "-head", "abc"}, want: "-branch is required"},
		{name: "no head", args: []string{"-repository", "here", "-branch", "feature"}, want: "-head is required"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{"record-landing"}, tt.args...)...)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.want) || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, stderr %q, requests %v; want a usage failure naming %q", code, f.errOut.String(), f.client.requests, tt.want)
			}
		})
	}
}

func TestWhenFlagReadsATimeFlagAsEpochMilliseconds(t *testing.T) {
	tests := []struct {
		name   string
		value  string
		wantMs int64
		wantOK bool
		stderr string
	}{
		{name: "an age", value: "90m", wantMs: cliNow.Add(-90 * time.Minute).UnixMilli(), wantOK: true},
		{name: "an RFC 3339 instant", value: "2026-11-20T08:00:00Z", wantMs: time.Date(2026, 11, 20, 8, 0, 0, 0, time.UTC).UnixMilli(), wantOK: true},
		{name: "an unreadable value fails naming its flag", value: "soon", stderr: `-until: "soon" is no age`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var errOut strings.Builder
			c := &cliCall{ctx: context.Background(), deps: cliDeps{now: func() time.Time { return cliNow }}, errOut: &errOut, name: "merge-queue landings"}

			// Act
			ms, ok := c.whenFlag("until", tt.value)

			// Assert
			if ok != tt.wantOK || (ok && ms != tt.wantMs) || !strings.Contains(errOut.String(), tt.stderr) {
				t.Fatalf("whenFlag = %d, %v (stderr %q); want %d, %v naming %q", ms, ok, errOut.String(), tt.wantMs, tt.wantOK, tt.stderr)
			}
		})
	}
}

func TestReadPlacementReadsEachWord(t *testing.T) {
	three := uint32(3)
	tests := []struct {
		name      string
		text      string
		withIndex bool
		want      placementWord
		wantErr   string
	}{
		{name: "front", text: "front", want: placementWord{front: true}},
		{name: "back", text: "back", want: placementWord{back: true}},
		{name: "behind a merge", text: "behind=two", want: placementWord{behind: "two"}},
		{name: "behind no merge", text: "behind= ", wantErr: "-placement behind= names no merge"},
		{name: "an index where indexed", text: "index=3", withIndex: true, want: placementWord{index: &three}},
		{name: "an index that is no number", text: "index=x", withIndex: true, wantErr: `-placement index= takes a waiting place counted from 0, not "x"`},
		{name: "a negative index", text: "index=-1", withIndex: true, wantErr: `-placement index= takes a waiting place counted from 0, not "-1"`},
		{name: "an index where not indexed", text: "index=3", wantErr: `-placement is back, front or behind=MERGE, not "index=3"`},
		{name: "an unknown word where indexed", text: "middle", withIndex: true, wantErr: `-placement is front, back, behind=MERGE or index=N, not "middle"`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := readPlacement(tt.text, tt.withIndex)

			// Assert
			if tt.wantErr != "" {
				if err == nil || err.Error() != tt.wantErr {
					t.Fatalf("readPlacement(%q) = %v, want %q", tt.text, err, tt.wantErr)
				}
				return
			}
			sameIndex := (got.index == nil) == (tt.want.index == nil) && (got.index == nil || *got.index == *tt.want.index)
			if err != nil || got.front != tt.want.front || got.back != tt.want.back || got.behind != tt.want.behind || !sameIndex {
				t.Fatalf("readPlacement(%q) = %+v, %v; want %+v", tt.text, got, err, tt.want)
			}
		})
	}
}

func TestPlacementSpellsEachWordAsItsArm(t *testing.T) {
	tests := []struct {
		text string
		want *agentreplv1.MergeQueuePlacement
	}{
		{text: "front", want: &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Front{Front: &agentreplv1.MergeQueuePlacementFront{}}}},
		{text: "back", want: &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Back{Back: &agentreplv1.MergeQueuePlacementBack{}}}},
		{text: "behind=two", want: &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Behind{Behind: &agentreplv1.MergeQueuePlacementBehind{Merge: "two"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.text, func(t *testing.T) {
			// Act
			got, err := placement(tt.text)

			// Assert
			if err != nil || !proto.Equal(got, tt.want) {
				t.Fatalf("placement(%q) = %v, %v; want %v", tt.text, got, err, tt.want)
			}
		})
	}
}

func TestQueueMoveSendsTheMergeAndItsPlaceInOneUpdate(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		ws    string
		place *agentreplv1.UpdateMergeQueueMove
	}{
		{name: "front", args: []string{"pt3-sentences", "-placement", "front"}, ws: "ws-evicted",
			place: &agentreplv1.UpdateMergeQueueMove{Place: &agentreplv1.UpdateMergeQueueMove_Front{Front: &agentreplv1.UpdateMergeQueueMoveFront{}}}},
		{name: "back", args: []string{"pt3-sentences", "-placement", "back"}, ws: "ws-evicted",
			place: &agentreplv1.UpdateMergeQueueMove{Place: &agentreplv1.UpdateMergeQueueMove_Back{Back: &agentreplv1.UpdateMergeQueueMoveBack{}}}},
		{name: "behind a merge", args: []string{"pt3-sentences", "-placement", "behind=other"}, ws: "ws-evicted",
			place: &agentreplv1.UpdateMergeQueueMove{Place: &agentreplv1.UpdateMergeQueueMove_Behind{Behind: &agentreplv1.UpdateMergeQueueMoveBehind{Merge: "other"}}}},
		{name: "a waiting index", args: []string{"pt3-sentences", "-placement", "index=2"}, ws: "ws-evicted",
			place: &agentreplv1.UpdateMergeQueueMove{Place: &agentreplv1.UpdateMergeQueueMove_Index{Index: &agentreplv1.UpdateMergeQueueMoveIndex{Index: 2}}}},
		{name: "the calling workspace's own merge", args: []string{"here", "-placement", "front"}, ws: "ws-caller",
			place: &agentreplv1.UpdateMergeQueueMove{Place: &agentreplv1.UpdateMergeQueueMove_Front{Front: &agentreplv1.UpdateMergeQueueMoveFront{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.queues = queuesListing([2]string{"other", "ws-other"}, [2]string{"pt3-sentences", "ws-evicted"})

			// Act
			code := f.run(mergeQueueNoun, append([]string{"move"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.UpdateMergeQueueRequest](t, f)
			if got := req.GetMove(); got.GetWorkspace().GetId() != tt.ws || !proto.Equal(withoutWorkspace(got), tt.place) {
				t.Fatalf("move = %v, want %v of %s", got, tt.place, tt.ws)
			}
			if req.GetRequester() == nil {
				t.Fatalf("update %v names no requester", req)
			}
		})
	}
}

// withoutWorkspace is MOVE with its workspace cleared, so two moves compare
// on their place alone.
func withoutWorkspace(move *agentreplv1.UpdateMergeQueueMove) *agentreplv1.UpdateMergeQueueMove {
	out := proto.Clone(move).(*agentreplv1.UpdateMergeQueueMove)
	out.Workspace = nil
	return out
}

func TestQueueMoveRefusesAPlacementItCannotReadAndSendsNothing(t *testing.T) {
	tests := []struct {
		name   string
		args   []string
		stderr string
	}{
		{name: "no placement", args: []string{"pt3-sentences"}, stderr: `-placement is front, back, behind=MERGE or index=N, not ""`},
		{name: "an unknown word", args: []string{"pt3-sentences", "-placement", "middle"}, stderr: `-placement is front, back, behind=MERGE or index=N, not "middle"`},
		{name: "an index that is no number", args: []string{"pt3-sentences", "-placement", "index=first"}, stderr: `-placement index= takes a waiting place counted from 0, not "first"`},
		{name: "a second positional", args: []string{"pt3-sentences", "extra", "-placement", "front"}, stderr: "nothing but the merge is positional"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.queues = queuesListing([2]string{"pt3-sentences", "ws-evicted"})

			// Act
			code := f.run(mergeQueueNoun, append([]string{"move"}, tt.args...)...)

			// Assert
			if code == exitSuccess || !strings.Contains(f.errOut.String(), tt.stderr) {
				t.Fatalf("exit %d, stderr %q, want a failure saying %q", code, f.errOut.String(), tt.stderr)
			}
			for _, req := range f.client.requests {
				if _, updated := req.(*agentreplv1.UpdateMergeQueueRequest); updated {
					t.Fatalf("requests = %v, want no queue update", f.client.requests)
				}
			}
		})
	}
}

func TestWorkspaceFinishedSendsItsOutcome(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		check func(*agentreplv1.FinishWorkspaceRequest) bool
	}{
		{name: "no -outcome is a landing", args: []string{"peer", "-placement", "back"}, check: func(r *agentreplv1.FinishWorkspaceRequest) bool {
			return r.GetLand().GetPlacement().GetBack() != nil
		}},
		{name: "-outcome landed is a landing", args: []string{"peer", "-outcome", "landed", "-placement", "front"}, check: func(r *agentreplv1.FinishWorkspaceRequest) bool {
			return r.GetLand().GetPlacement().GetFront() != nil
		}},
		{name: "-outcome delivered asks to stand", args: []string{"peer", "-outcome", "delivered"}, check: func(r *agentreplv1.FinishWorkspaceRequest) bool {
			return r.GetDelivered().GetStand()
		}},
		{name: "-outcome abandoned asks to stand", args: []string{"peer", "-outcome", "abandoned"}, check: func(r *agentreplv1.FinishWorkspaceRequest) bool {
			return r.GetAbandoned().GetStand() && !r.GetAbandoned().GetDeparentChildren()
		}},
		{name: "-deparent-children with delivered de-parents", args: []string{"peer", "-outcome", "delivered", "-deparent-children"}, check: func(r *agentreplv1.FinishWorkspaceRequest) bool {
			return r.GetDelivered().GetStand() && r.GetDelivered().GetDeparentChildren()
		}},
		{name: "-deparent-children with abandoned de-parents", args: []string{"peer", "-outcome", "abandoned", "-deparent-children"}, check: func(r *agentreplv1.FinishWorkspaceRequest) bool {
			return r.GetAbandoned().GetStand() && r.GetAbandoned().GetDeparentChildren()
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"finished"}, tt.args...)...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			req := only[*agentreplv1.FinishWorkspaceRequest](t, f)
			if req.GetWorkspace().GetId() != "ws-peer" || req.GetRequester() == nil || !tt.check(req) {
				t.Fatalf("request = %v, want peer's finish with its outcome", req)
			}
		})
	}
}

func TestWorkspaceFinishedRefusesAMisusedFlag(t *testing.T) {
	tests := []struct {
		name   string
		args   []string
		stderr string
	}{
		{name: "an unknown -outcome", args: []string{"peer", "-outcome", "closed"}, stderr: `-outcome is landed, delivered or abandoned, not "closed"`},
		{name: "-placement with delivered", args: []string{"peer", "-outcome", "delivered", "-placement", "back"}, stderr: "a delivered finish takes none"},
		{name: "-version-part with delivered", args: []string{"peer", "-outcome", "delivered", "-version-part", "minor"}, stderr: "a delivered finish takes none"},
		{name: "-changelog-line with abandoned", args: []string{"peer", "-outcome", "abandoned", "-changelog-line", "x"}, stderr: "an abandoned finish takes none"},
		{name: "-profile-gate with abandoned", args: []string{"peer", "-outcome", "abandoned", "-profile-gate"}, stderr: "an abandoned finish takes none"},
		{name: "-cancel with -outcome", args: []string{"peer", "-cancel", "-outcome", "delivered"}, stderr: "-cancel withdraws a standing finish"},
		{name: "-cancel with -outcome landed, its default spelled out", args: []string{"peer", "-cancel", "-outcome", "landed"}, stderr: "-cancel withdraws a standing finish"},
		{name: "-cancel with -placement", args: []string{"peer", "-cancel", "-placement", "back"}, stderr: "-cancel withdraws a standing finish"},
		{name: "-cancel with -deparent-children", args: []string{"peer", "-cancel", "-deparent-children"}, stderr: "-cancel withdraws a standing finish"},
		{name: "-deparent-children with a landing", args: []string{"peer", "-placement", "back", "-deparent-children"}, stderr: "a landing takes none"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"finished"}, tt.args...)...)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.stderr) {
				t.Fatalf("exit %d, stderr %q; want a usage failure saying %q", code, f.errOut.String(), tt.stderr)
			}
			for _, req := range f.client.requests {
				switch req.(type) {
				case *agentreplv1.FinishWorkspaceRequest, *agentreplv1.WithdrawWorkspaceFinishRequest:
					t.Fatalf("requests = %v, want no finish and no withdrawal", f.client.requests)
				}
			}
		})
	}
}

func TestWorkspaceFinishedSaysWhenTheFinishWaits(t *testing.T) {
	success := func(s *agentreplv1.FinishWorkspaceSuccess) *agentreplv1.FinishWorkspaceResponse {
		return &agentreplv1.FinishWorkspaceResponse{Result: &agentreplv1.FinishWorkspaceResponse_Success{Success: s}}
	}
	tests := []struct {
		name     string
		answer   *agentreplv1.FinishWorkspaceResponse
		wantNote string
	}{
		{name: "a finish that finished says nothing more", answer: success(&agentreplv1.FinishWorkspaceSuccess{
			Outcome: &agentreplv1.FinishWorkspaceSuccess_Finished{Finished: &agentreplv1.FinishWorkspaceSuccessFinished{}}})},
		{name: "a finish at the turn's end says so", answer: success(&agentreplv1.FinishWorkspaceSuccess{
			Outcome: &agentreplv1.FinishWorkspaceSuccess_FinishesWhenTurnEnds{FinishesWhenTurnEnds: &agentreplv1.FinishWorkspaceSuccessFinishesWhenTurnEnds{}}}),
			wantNote: "peer finishes when this turn ends"},
		{name: "a finish that stands says what it waits on and how to withdraw it", answer: success(&agentreplv1.FinishWorkspaceSuccess{
			Outcome: &agentreplv1.FinishWorkspaceSuccess_Stands{Stands: &agentreplv1.FinishWorkspaceSuccessStands{Waits: &agentreplv1.WorkspaceFinishWaits{
				OpenChildren: &agentreplv1.WorkspaceHasOpenChildren{Children: []*workspacev1.WorkspaceRef{{Id: "ws-child"}}}}}}}),
			wantNote: "peer's finish now stands, waiting on 1 open children and 0 open workspaces landing into it; agent-repl finishes peer once nothing blocks it, unless it is withdrawn first with `agent-repld workspace finished peer -cancel`"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.finish = tt.answer

			// Act
			code := f.run(workspaceNoun, "finished", "peer", "-outcome", "delivered")

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			if got := f.errOut.String(); (tt.wantNote == "") != (got == "") || !strings.Contains(got, tt.wantNote) {
				t.Fatalf("stderr %q, want the note %q", got, tt.wantNote)
			}
		})
	}
}

func TestWorkspaceFinishedCancelWithdrawsTheStandingFinish(t *testing.T) {
	tests := []struct {
		name     string
		success  *agentreplv1.WithdrawWorkspaceFinishSuccess
		wantNote string
	}{
		{name: "a finish stood", success: &agentreplv1.WithdrawWorkspaceFinishSuccess{Outcome: &agentreplv1.WithdrawWorkspaceFinishSuccess_Withdrawn{Withdrawn: &agentreplv1.WithdrawWorkspaceFinishSuccessWithdrawn{}}},
			wantNote: "withdrew peer's standing finish; it stays open"},
		{name: "none stood", success: &agentreplv1.WithdrawWorkspaceFinishSuccess{Outcome: &agentreplv1.WithdrawWorkspaceFinishSuccess_NoneStood{NoneStood: &agentreplv1.WithdrawWorkspaceFinishSuccessNoneStood{}}},
			wantNote: "no finish of peer stood, so nothing changed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()
			f.client.withdrawn = &agentreplv1.WithdrawWorkspaceFinishResponse{Result: &agentreplv1.WithdrawWorkspaceFinishResponse_Success{Success: tt.success}}

			// Act
			code := f.run(workspaceNoun, "finished", "peer", "-cancel")

			// Assert
			req := only[*agentreplv1.WithdrawWorkspaceFinishRequest](t, f)
			if code != exitSuccess || req.GetWorkspace().GetId() != "ws-peer" || req.GetRequester() == nil {
				t.Fatalf("exit %d, request %v; want peer's finish withdrawn", code, req)
			}
			if !strings.Contains(f.errOut.String(), tt.wantNote) {
				t.Fatalf("stderr %q, want %q", f.errOut.String(), tt.wantNote)
			}
		})
	}
}

func TestWorkspaceFinishedCancelSaysARefusal(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.withdrawn = &agentreplv1.WithdrawWorkspaceFinishResponse{Result: &agentreplv1.WithdrawWorkspaceFinishResponse_Error{Error: &agentreplv1.WithdrawWorkspaceFinishError{
		Cause: &agentreplv1.WithdrawWorkspaceFinishError_UnknownWorkspace{UnknownWorkspace: &agentreplv1.WithdrawWorkspaceFinishUnknownWorkspace{}}}}}

	// Act
	code := f.run(workspaceNoun, "finished", "peer", "-cancel")

	// Assert
	if code != exitRefused || !strings.Contains(f.errOut.String(), sayNoWorkspace("peer")) || strings.Contains(f.errOut.String(), "withdrew") {
		t.Fatalf("exit %d, stderr %q; want the refusal said and no withdrawal claimed", code, f.errOut.String())
	}
}

func TestMergeQueueSummaryCoversTheCallersRepositoryByDefault(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(mergeQueueNoun, "summary")

	// Assert
	req := only[*agentreplv1.GetMergeQueueSummaryRequest](t, f)
	if code != exitSuccess || req.GetRepository().GetId() == "" || req.GetAll() != nil {
		t.Fatalf("exit %d (stderr %q), request %v; want the calling workspace's repository alone", code, f.errOut.String(), req)
	}
}

func TestMergeQueueSummaryScopes(t *testing.T) {
	tests := []struct {
		name  string
		args  []string
		check func(*agentreplv1.GetMergeQueueSummaryRequest) bool
	}{
		{name: "here is the calling workspace's repository", args: []string{"-repository", "here"}, check: func(r *agentreplv1.GetMergeQueueSummaryRequest) bool {
			return r.GetRepository().GetId() != ""
		}},
		{name: "a main checkout", args: []string{"-repository", "/repos/other"}, check: func(r *agentreplv1.GetMergeQueueSummaryRequest) bool {
			return r.GetRepository().GetDir() != "" && r.GetRepository().GetId() == ""
		}},
		{name: "all repositories", args: []string{"-all"}, check: func(r *agentreplv1.GetMergeQueueSummaryRequest) bool {
			return r.GetAll() != nil && r.GetRepository() == nil
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{"summary"}, tt.args...)...)

			// Assert
			req := only[*agentreplv1.GetMergeQueueSummaryRequest](t, f)
			if code != exitSuccess || !tt.check(req) {
				t.Fatalf("exit %d (stderr %q), request %v", code, f.errOut.String(), req)
			}
		})
	}
}

func TestMergeQueueSummarySendsItsWindow(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want time.Duration
	}{
		{name: "a day by default", want: 24 * time.Hour},
		{name: "hours", args: []string{"-window", "6h"}, want: 6 * time.Hour},
		{name: "days", args: []string{"-window", "7d"}, want: 7 * 24 * time.Hour},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{"summary"}, tt.args...)...)

			// Assert
			req := only[*agentreplv1.GetMergeQueueSummaryRequest](t, f)
			if code != exitSuccess || req.GetWindowMs() != tt.want.Milliseconds() {
				t.Fatalf("exit %d (stderr %q), window %d ms; want %d", code, f.errOut.String(), req.GetWindowMs(), tt.want.Milliseconds())
			}
		})
	}
}

func TestMergeQueueSummaryPrintsTheTextAsItIs(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.summary = &agentreplv1.GetMergeQueueSummaryResponse{Result: &agentreplv1.GetMergeQueueSummaryResponse_Success{
		Success: &agentreplv1.GetMergeQueueSummarySuccess{Text: "Queue: paused by the user\n\nMerge queue lead: idle\n"}}}

	// Act
	code := f.run(mergeQueueNoun, "summary")

	// Assert
	if code != exitSuccess || f.out.String() != "Queue: paused by the user\n\nMerge queue lead: idle\n" {
		t.Fatalf("exit %d, stdout %q; want the daemon's text, no JSON around it", code, f.out.String())
	}
}

func TestMergeQueueSummaryRefusesABadAsk(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "a repository and all", args: []string{"-repository", "here", "-all"}, want: "-all and -repository name the scope twice"},
		{name: "a positional", args: []string{"extra"}, want: "nothing is positional"},
		{name: "an unreadable window", args: []string{"-window", "lately"}, want: `-window: "lately" is no age`},
		{name: "a window that is no age back", args: []string{"-window", "2999-01-01"}, want: "-window must name an age"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(mergeQueueNoun, append([]string{"summary"}, tt.args...)...)

			// Assert
			if code != exitFailure || !strings.Contains(f.errOut.String(), tt.want) || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, stderr %q, requests %v; want a usage failure naming %q", code, f.errOut.String(), f.client.requests, tt.want)
			}
		})
	}
}

func TestMergeQueueSummaryExitsRefusedOnAnUnknownRepository(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.summary = &agentreplv1.GetMergeQueueSummaryResponse{Result: &agentreplv1.GetMergeQueueSummaryResponse_Error{
		Error: &agentreplv1.GetMergeQueueSummaryError{Cause: &agentreplv1.GetMergeQueueSummaryError_UnknownRepository{
			UnknownRepository: &agentreplv1.GetMergeQueueSummaryUnknownRepository{}}}}}

	// Act
	code := f.run(mergeQueueNoun, "summary", "-repository", "/repos/gone")

	// Assert
	if code != exitRefused || !strings.Contains(f.errOut.String(), noRepositoryFlag) {
		t.Fatalf("exit %d, stderr %q; want the refusal and its sentence", code, f.errOut.String())
	}
}

func TestMergeQueueSummaryFailsWhenTheDaemonFailsTheCall(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.err = errors.New("connection reset")

	// Act
	code := f.run(mergeQueueNoun, "summary", "-all")

	// Assert
	if code != exitFailure || !strings.Contains(f.errOut.String(), "the daemon failed the call") {
		t.Fatalf("exit %d, stderr %q; want the daemon's failure said", code, f.errOut.String())
	}
}

func TestANameIsLocatedWithinTheRepositoryItsSpacesAreOf(t *testing.T) {
	tests := []struct {
		name string
		args []string
		// wantWithin is the repository the name's locate is within, empty for
		// none.
		wantWithin string
	}{
		{name: "a name a verb takes is within the calling workspace's repository", args: []string{"prompt", "peer", "hello"}, wantWithin: "ws-caller"},
		{name: "set -parent is within the filed workspace's repository", args: []string{"set", "peer", "-parent", "caller"}, wantWithin: "ws-peer"},
		{name: "create -parent is within the create's repository", args: []string{"create", "-repository", "here", "-relationship", "child", "-parent", "peer", "-context", "fresh"}, wantWithin: "repo-1"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, tt.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
			}
			var within []string
			for _, req := range f.located {
				if named := req.GetNamed(); named != nil {
					within = append(within, named.GetRepositoryOf().GetId()+named.GetRepository().GetId())
				}
			}
			if len(within) == 0 || within[len(within)-1] != tt.wantWithin {
				t.Fatalf("named locates within %q, want the last within %q", within, tt.wantWithin)
			}
		})
	}
}

func TestANameFromOutsideEveryWorkspaceIsWithinNoRepository(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.cwd = "/elsewhere"

	// Act
	code := f.run(workspaceNoun, "status", "peer")

	// Assert
	if code != exitSuccess {
		t.Fatalf("exit %d, stderr %q", code, f.errOut.String())
	}
	for _, req := range f.located {
		if named := req.GetNamed(); named != nil && named.Within != nil {
			t.Fatalf("named locate within %v, want none", named.GetWithin())
		}
	}
}
