package main

// Code in this file mirrors agentreplv1connect.AgentReplHandler one method
// per rpc.  Unary methods all delegate to handleUnary (record, then answer
// from the scripted table or the default synthesis).  The three streams
// Emacs holds are implemented against the subscriber registry; every other
// stream belongs to the webapp or to the agent CLI (RunTests, RunRedundancy), which this fake
// deliberately does not mock, and answers CodeUnimplemented so a wrong caller
// fails loudly.

import (
	"context"
	"fmt"

	v1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"
)

func (s *fakeServer) SubmitPrompt(ctx context.Context, req *connect.Request[v1.SubmitPromptRequest]) (*connect.Response[v1.SubmitPromptResponse], error) {
	return handleUnary[v1.SubmitPromptRequest, v1.SubmitPromptResponse](ctx, s, "SubmitPrompt", req.Msg)
}

func (s *fakeServer) SelectFeedRow(ctx context.Context, req *connect.Request[v1.SelectFeedRowRequest]) (*connect.Response[v1.SelectFeedRowResponse], error) {
	return handleUnary[v1.SelectFeedRowRequest, v1.SelectFeedRowResponse](ctx, s, "SelectFeedRow", req.Msg)
}

func (s *fakeServer) ReportComposerEntries(ctx context.Context, req *connect.Request[v1.ReportComposerEntriesRequest]) (*connect.Response[v1.ReportComposerEntriesResponse], error) {
	return handleUnary[v1.ReportComposerEntriesRequest, v1.ReportComposerEntriesResponse](ctx, s, "ReportComposerEntries", req.Msg)
}

func (s *fakeServer) FindEntryNeighbor(ctx context.Context, req *connect.Request[v1.FindEntryNeighborRequest]) (*connect.Response[v1.FindEntryNeighborResponse], error) {
	return handleUnary[v1.FindEntryNeighborRequest, v1.FindEntryNeighborResponse](ctx, s, "FindEntryNeighbor", req.Msg)
}

func (s *fakeServer) OpenFeedImage(ctx context.Context, req *connect.Request[v1.OpenFeedImageRequest]) (*connect.Response[v1.OpenFeedImageResponse], error) {
	return handleUnary[v1.OpenFeedImageRequest, v1.OpenFeedImageResponse](ctx, s, "OpenFeedImage", req.Msg)
}

func (s *fakeServer) CloseFeedImage(ctx context.Context, req *connect.Request[v1.CloseFeedImageRequest]) (*connect.Response[v1.CloseFeedImageResponse], error) {
	return handleUnary[v1.CloseFeedImageRequest, v1.CloseFeedImageResponse](ctx, s, "CloseFeedImage", req.Msg)
}

func (s *fakeServer) PlanRollback(ctx context.Context, req *connect.Request[v1.PlanRollbackRequest]) (*connect.Response[v1.PlanRollbackResponse], error) {
	return handleUnary[v1.PlanRollbackRequest, v1.PlanRollbackResponse](ctx, s, "PlanRollback", req.Msg)
}

func (s *fakeServer) ListRollbackPrompts(ctx context.Context, req *connect.Request[v1.ListRollbackPromptsRequest]) (*connect.Response[v1.ListRollbackPromptsResponse], error) {
	return handleUnary[v1.ListRollbackPromptsRequest, v1.ListRollbackPromptsResponse](ctx, s, "ListRollbackPrompts", req.Msg)
}

func (s *fakeServer) RollBack(ctx context.Context, req *connect.Request[v1.RollBackRequest]) (*connect.Response[v1.RollBackResponse], error) {
	return handleUnary[v1.RollBackRequest, v1.RollBackResponse](ctx, s, "RollBack", req.Msg)
}

func (s *fakeServer) AdjustFeedTextScale(ctx context.Context, req *connect.Request[v1.AdjustFeedTextScaleRequest]) (*connect.Response[v1.AdjustFeedTextScaleResponse], error) {
	return handleUnary[v1.AdjustFeedTextScaleRequest, v1.AdjustFeedTextScaleResponse](ctx, s, "AdjustFeedTextScale", req.Msg)
}

func (s *fakeServer) SetFeedTextScale(ctx context.Context, req *connect.Request[v1.SetFeedTextScaleRequest]) (*connect.Response[v1.SetFeedTextScaleResponse], error) {
	return handleUnary[v1.SetFeedTextScaleRequest, v1.SetFeedTextScaleResponse](ctx, s, "SetFeedTextScale", req.Msg)
}

func (s *fakeServer) SetSidebarTextScale(ctx context.Context, req *connect.Request[v1.SetSidebarTextScaleRequest]) (*connect.Response[v1.SetSidebarTextScaleResponse], error) {
	return handleUnary[v1.SetSidebarTextScaleRequest, v1.SetSidebarTextScaleResponse](ctx, s, "SetSidebarTextScale", req.Msg)
}

func (s *fakeServer) RequestCommandSupport(ctx context.Context, req *connect.Request[v1.RequestCommandSupportRequest]) (*connect.Response[v1.RequestCommandSupportResponse], error) {
	return handleUnary[v1.RequestCommandSupportRequest, v1.RequestCommandSupportResponse](ctx, s, "RequestCommandSupport", req.Msg)
}

func (s *fakeServer) OpenFeed(ctx context.Context, req *connect.Request[v1.OpenFeedRequest]) (*connect.Response[v1.OpenFeedResponse], error) {
	return handleUnary[v1.OpenFeedRequest, v1.OpenFeedResponse](ctx, s, "OpenFeed", req.Msg)
}

func (s *fakeServer) WatchFeed(ctx context.Context, req *connect.Request[v1.WatchFeedRequest], stream *connect.ServerStream[v1.WatchFeedResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchFeed", req.Msg)
}

func (s *fakeServer) LoadFeedThrough(ctx context.Context, req *connect.Request[v1.LoadFeedThroughRequest], stream *connect.ServerStream[v1.LoadFeedThroughResponse]) error {
	return s.webappStreamNotMocked(ctx, "LoadFeedThrough", req.Msg)
}

func (s *fakeServer) GetFeedPage(ctx context.Context, req *connect.Request[v1.GetFeedPageRequest]) (*connect.Response[v1.GetFeedPageResponse], error) {
	return handleUnary[v1.GetFeedPageRequest, v1.GetFeedPageResponse](ctx, s, "GetFeedPage", req.Msg)
}

func (s *fakeServer) InspectChessBoardSquare(ctx context.Context, req *connect.Request[v1.InspectChessBoardSquareRequest]) (*connect.Response[v1.InspectChessBoardSquareResponse], error) {
	return handleUnary[v1.InspectChessBoardSquareRequest, v1.InspectChessBoardSquareResponse](ctx, s, "InspectChessBoardSquare", req.Msg)
}

func (s *fakeServer) Interrupt(ctx context.Context, req *connect.Request[v1.InterruptRequest]) (*connect.Response[v1.InterruptResponse], error) {
	return handleUnary[v1.InterruptRequest, v1.InterruptResponse](ctx, s, "Interrupt", req.Msg)
}

func (s *fakeServer) AnswerPermission(ctx context.Context, req *connect.Request[v1.AnswerPermissionRequest]) (*connect.Response[v1.AnswerPermissionResponse], error) {
	return handleUnary[v1.AnswerPermissionRequest, v1.AnswerPermissionResponse](ctx, s, "AnswerPermission", req.Msg)
}

func (s *fakeServer) AnswerQuestion(ctx context.Context, req *connect.Request[v1.AnswerQuestionRequest]) (*connect.Response[v1.AnswerQuestionResponse], error) {
	return handleUnary[v1.AnswerQuestionRequest, v1.AnswerQuestionResponse](ctx, s, "AnswerQuestion", req.Msg)
}

func (s *fakeServer) UpdateQuestionDraft(ctx context.Context, req *connect.Request[v1.UpdateQuestionDraftRequest]) (*connect.Response[v1.UpdateQuestionDraftResponse], error) {
	return handleUnary[v1.UpdateQuestionDraftRequest, v1.UpdateQuestionDraftResponse](ctx, s, "UpdateQuestionDraft", req.Msg)
}

func (s *fakeServer) PassColdGate(ctx context.Context, req *connect.Request[v1.PassColdGateRequest]) (*connect.Response[v1.PassColdGateResponse], error) {
	return handleUnary[v1.PassColdGateRequest, v1.PassColdGateResponse](ctx, s, "PassColdGate", req.Msg)
}

func (s *fakeServer) KeepLiveWorkspace(ctx context.Context, req *connect.Request[v1.KeepLiveWorkspaceRequest]) (*connect.Response[v1.KeepLiveWorkspaceResponse], error) {
	return handleUnary[v1.KeepLiveWorkspaceRequest, v1.KeepLiveWorkspaceResponse](ctx, s, "KeepLiveWorkspace", req.Msg)
}

func (s *fakeServer) AnswerColdGate(ctx context.Context, req *connect.Request[v1.AnswerColdGateRequest]) (*connect.Response[v1.AnswerColdGateResponse], error) {
	return handleUnary[v1.AnswerColdGateRequest, v1.AnswerColdGateResponse](ctx, s, "AnswerColdGate", req.Msg)
}

func (s *fakeServer) WatchWorkspaceRoster(ctx context.Context, req *connect.Request[v1.WatchWorkspaceRosterRequest], stream *connect.ServerStream[v1.WatchWorkspaceRosterResponse]) error {
	s.record(ctx, "WatchWorkspaceRoster", req.Msg)
	if err := awaitAcceptanceGate(ctx, s, "WatchWorkspaceRoster"); err != nil {
		return err
	}
	return serveStream[v1.WatchWorkspaceRosterResponse](ctx, s, streamRoster, "", stream)
}

func (s *fakeServer) CreateWorkspace(ctx context.Context, req *connect.Request[v1.CreateWorkspaceRequest]) (*connect.Response[v1.CreateWorkspaceResponse], error) {
	return handleUnary[v1.CreateWorkspaceRequest, v1.CreateWorkspaceResponse](ctx, s, "CreateWorkspace", req.Msg)
}

func (s *fakeServer) OpenWorkspace(ctx context.Context, req *connect.Request[v1.OpenWorkspaceRequest]) (*connect.Response[v1.OpenWorkspaceResponse], error) {
	return handleUnary[v1.OpenWorkspaceRequest, v1.OpenWorkspaceResponse](ctx, s, "OpenWorkspace", req.Msg)
}

func (s *fakeServer) WithdrawWorkspaceFinish(ctx context.Context, req *connect.Request[v1.WithdrawWorkspaceFinishRequest]) (*connect.Response[v1.WithdrawWorkspaceFinishResponse], error) {
	return handleUnary[v1.WithdrawWorkspaceFinishRequest, v1.WithdrawWorkspaceFinishResponse](ctx, s, "WithdrawWorkspaceFinish", req.Msg)
}

func (s *fakeServer) KillWorkspace(ctx context.Context, req *connect.Request[v1.KillWorkspaceRequest]) (*connect.Response[v1.KillWorkspaceResponse], error) {
	return handleUnary[v1.KillWorkspaceRequest, v1.KillWorkspaceResponse](ctx, s, "KillWorkspace", req.Msg)
}

func (s *fakeServer) FinishWorkspace(ctx context.Context, req *connect.Request[v1.FinishWorkspaceRequest]) (*connect.Response[v1.FinishWorkspaceResponse], error) {
	return handleUnary[v1.FinishWorkspaceRequest, v1.FinishWorkspaceResponse](ctx, s, "FinishWorkspace", req.Msg)
}

func (s *fakeServer) RestartWorkspace(ctx context.Context, req *connect.Request[v1.RestartWorkspaceRequest]) (*connect.Response[v1.RestartWorkspaceResponse], error) {
	return handleUnary[v1.RestartWorkspaceRequest, v1.RestartWorkspaceResponse](ctx, s, "RestartWorkspace", req.Msg)
}

func (s *fakeServer) SetWorkspacePriority(ctx context.Context, req *connect.Request[v1.SetWorkspacePriorityRequest]) (*connect.Response[v1.SetWorkspacePriorityResponse], error) {
	return handleUnary[v1.SetWorkspacePriorityRequest, v1.SetWorkspacePriorityResponse](ctx, s, "SetWorkspacePriority", req.Msg)
}

func (s *fakeServer) SetWorkspaceBacklogged(ctx context.Context, req *connect.Request[v1.SetWorkspaceBackloggedRequest]) (*connect.Response[v1.SetWorkspaceBackloggedResponse], error) {
	return handleUnary[v1.SetWorkspaceBackloggedRequest, v1.SetWorkspaceBackloggedResponse](ctx, s, "SetWorkspaceBacklogged", req.Msg)
}

func (s *fakeServer) SetWorkspaceParent(ctx context.Context, req *connect.Request[v1.SetWorkspaceParentRequest]) (*connect.Response[v1.SetWorkspaceParentResponse], error) {
	return handleUnary[v1.SetWorkspaceParentRequest, v1.SetWorkspaceParentResponse](ctx, s, "SetWorkspaceParent", req.Msg)
}

func (s *fakeServer) SwapWorkspaces(ctx context.Context, req *connect.Request[v1.SwapWorkspacesRequest]) (*connect.Response[v1.SwapWorkspacesResponse], error) {
	return handleUnary[v1.SwapWorkspacesRequest, v1.SwapWorkspacesResponse](ctx, s, "SwapWorkspaces", req.Msg)
}

func (s *fakeServer) MoveWorkspace(ctx context.Context, req *connect.Request[v1.MoveWorkspaceRequest]) (*connect.Response[v1.MoveWorkspaceResponse], error) {
	return handleUnary[v1.MoveWorkspaceRequest, v1.MoveWorkspaceResponse](ctx, s, "MoveWorkspace", req.Msg)
}

func (s *fakeServer) UpdateSidebarView(ctx context.Context, req *connect.Request[v1.UpdateSidebarViewRequest]) (*connect.Response[v1.UpdateSidebarViewResponse], error) {
	return handleUnary[v1.UpdateSidebarViewRequest, v1.UpdateSidebarViewResponse](ctx, s, "UpdateSidebarView", req.Msg)
}

func (s *fakeServer) ArrangeSidebar(ctx context.Context, req *connect.Request[v1.ArrangeSidebarRequest]) (*connect.Response[v1.ArrangeSidebarResponse], error) {
	return handleUnary[v1.ArrangeSidebarRequest, v1.ArrangeSidebarResponse](ctx, s, "ArrangeSidebar", req.Msg)
}

func (s *fakeServer) GetSidebarArrangement(ctx context.Context, req *connect.Request[v1.GetSidebarArrangementRequest]) (*connect.Response[v1.GetSidebarArrangementResponse], error) {
	return handleUnary[v1.GetSidebarArrangementRequest, v1.GetSidebarArrangementResponse](ctx, s, "GetSidebarArrangement", req.Msg)
}

func (s *fakeServer) CreateTask(ctx context.Context, req *connect.Request[v1.CreateTaskRequest]) (*connect.Response[v1.CreateTaskResponse], error) {
	return handleUnary[v1.CreateTaskRequest, v1.CreateTaskResponse](ctx, s, "CreateTask", req.Msg)
}

func (s *fakeServer) UpdateTask(ctx context.Context, req *connect.Request[v1.UpdateTaskRequest]) (*connect.Response[v1.UpdateTaskResponse], error) {
	return handleUnary[v1.UpdateTaskRequest, v1.UpdateTaskResponse](ctx, s, "UpdateTask", req.Msg)
}

func (s *fakeServer) AssignWorkspaceTask(ctx context.Context, req *connect.Request[v1.AssignWorkspaceTaskRequest]) (*connect.Response[v1.AssignWorkspaceTaskResponse], error) {
	return handleUnary[v1.AssignWorkspaceTaskRequest, v1.AssignWorkspaceTaskResponse](ctx, s, "AssignWorkspaceTask", req.Msg)
}

func (s *fakeServer) WatchTopbar(ctx context.Context, req *connect.Request[v1.WatchTopbarRequest], stream *connect.ServerStream[v1.WatchTopbarResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchTopbar", req.Msg)
}

func (s *fakeServer) WatchWorkspaceMentions(ctx context.Context, req *connect.Request[v1.WatchWorkspaceMentionsRequest], stream *connect.ServerStream[v1.WatchWorkspaceMentionsResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchWorkspaceMentions", req.Msg)
}

func (s *fakeServer) SetModel(ctx context.Context, req *connect.Request[v1.SetModelRequest]) (*connect.Response[v1.SetModelResponse], error) {
	return handleUnary[v1.SetModelRequest, v1.SetModelResponse](ctx, s, "SetModel", req.Msg)
}

func (s *fakeServer) SetDefaultModel(ctx context.Context, req *connect.Request[v1.SetDefaultModelRequest]) (*connect.Response[v1.SetDefaultModelResponse], error) {
	return handleUnary[v1.SetDefaultModelRequest, v1.SetDefaultModelResponse](ctx, s, "SetDefaultModel", req.Msg)
}

func (s *fakeServer) SetEffort(ctx context.Context, req *connect.Request[v1.SetEffortRequest]) (*connect.Response[v1.SetEffortResponse], error) {
	return handleUnary[v1.SetEffortRequest, v1.SetEffortResponse](ctx, s, "SetEffort", req.Msg)
}

func (s *fakeServer) SetPermissionMode(ctx context.Context, req *connect.Request[v1.SetPermissionModeRequest]) (*connect.Response[v1.SetPermissionModeResponse], error) {
	return handleUnary[v1.SetPermissionModeRequest, v1.SetPermissionModeResponse](ctx, s, "SetPermissionMode", req.Msg)
}

func (s *fakeServer) SelectAccount(ctx context.Context, req *connect.Request[v1.SelectAccountRequest]) (*connect.Response[v1.SelectAccountResponse], error) {
	return handleUnary[v1.SelectAccountRequest, v1.SelectAccountResponse](ctx, s, "SelectAccount", req.Msg)
}

func (s *fakeServer) WatchFooter(ctx context.Context, req *connect.Request[v1.WatchFooterRequest], stream *connect.ServerStream[v1.WatchFooterResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchFooter", req.Msg)
}

func (s *fakeServer) UpdateHeldPrompt(ctx context.Context, req *connect.Request[v1.UpdateHeldPromptRequest]) (*connect.Response[v1.UpdateHeldPromptResponse], error) {
	return handleUnary[v1.UpdateHeldPromptRequest, v1.UpdateHeldPromptResponse](ctx, s, "UpdateHeldPrompt", req.Msg)
}

func (s *fakeServer) EditHeldPrompt(ctx context.Context, req *connect.Request[v1.EditHeldPromptRequest]) (*connect.Response[v1.EditHeldPromptResponse], error) {
	return handleUnary[v1.EditHeldPromptRequest, v1.EditHeldPromptResponse](ctx, s, "EditHeldPrompt", req.Msg)
}

func (s *fakeServer) FoldHeldPrompt(ctx context.Context, req *connect.Request[v1.FoldHeldPromptRequest]) (*connect.Response[v1.FoldHeldPromptResponse], error) {
	return handleUnary[v1.FoldHeldPromptRequest, v1.FoldHeldPromptResponse](ctx, s, "FoldHeldPrompt", req.Msg)
}

func (s *fakeServer) FoldMergeBubble(ctx context.Context, req *connect.Request[v1.FoldMergeBubbleRequest]) (*connect.Response[v1.FoldMergeBubbleResponse], error) {
	return handleUnary[v1.FoldMergeBubbleRequest, v1.FoldMergeBubbleResponse](ctx, s, "FoldMergeBubble", req.Msg)
}

func (s *fakeServer) UpdateClassifierPrompt(ctx context.Context, req *connect.Request[v1.UpdateClassifierPromptRequest]) (*connect.Response[v1.UpdateClassifierPromptResponse], error) {
	return handleUnary[v1.UpdateClassifierPromptRequest, v1.UpdateClassifierPromptResponse](ctx, s, "UpdateClassifierPrompt", req.Msg)
}

func (s *fakeServer) AnswerMergeQueueOffer(ctx context.Context, req *connect.Request[v1.AnswerMergeQueueOfferRequest]) (*connect.Response[v1.AnswerMergeQueueOfferResponse], error) {
	return handleUnary[v1.AnswerMergeQueueOfferRequest, v1.AnswerMergeQueueOfferResponse](ctx, s, "AnswerMergeQueueOffer", req.Msg)
}

func (s *fakeServer) UpdateShutdownSchedule(ctx context.Context, req *connect.Request[v1.UpdateShutdownScheduleRequest]) (*connect.Response[v1.UpdateShutdownScheduleResponse], error) {
	return handleUnary[v1.UpdateShutdownScheduleRequest, v1.UpdateShutdownScheduleResponse](ctx, s, "UpdateShutdownSchedule", req.Msg)
}

func (s *fakeServer) UpdateMergeQueue(ctx context.Context, req *connect.Request[v1.UpdateMergeQueueRequest]) (*connect.Response[v1.UpdateMergeQueueResponse], error) {
	return handleUnary[v1.UpdateMergeQueueRequest, v1.UpdateMergeQueueResponse](ctx, s, "UpdateMergeQueue", req.Msg)
}

func (s *fakeServer) RequeueMerge(ctx context.Context, req *connect.Request[v1.RequeueMergeRequest]) (*connect.Response[v1.RequeueMergeResponse], error) {
	return handleUnary[v1.RequeueMergeRequest, v1.RequeueMergeResponse](ctx, s, "RequeueMerge", req.Msg)
}

func (s *fakeServer) DiscardMerge(ctx context.Context, req *connect.Request[v1.DiscardMergeRequest]) (*connect.Response[v1.DiscardMergeResponse], error) {
	return handleUnary[v1.DiscardMergeRequest, v1.DiscardMergeResponse](ctx, s, "DiscardMerge", req.Msg)
}

func (s *fakeServer) DaemonHealth(ctx context.Context, req *connect.Request[v1.DaemonHealthRequest]) (*connect.Response[v1.DaemonHealthResponse], error) {
	return handleUnary[v1.DaemonHealthRequest, v1.DaemonHealthResponse](ctx, s, "DaemonHealth", req.Msg)
}

func (s *fakeServer) AwaitIdle(ctx context.Context, req *connect.Request[v1.AwaitIdleRequest]) (*connect.Response[v1.AwaitIdleResponse], error) {
	return handleUnary[v1.AwaitIdleRequest, v1.AwaitIdleResponse](ctx, s, "AwaitIdle", req.Msg)
}

func (s *fakeServer) ListSlashCommands(ctx context.Context, req *connect.Request[v1.ListSlashCommandsRequest]) (*connect.Response[v1.ListSlashCommandsResponse], error) {
	return handleUnary[v1.ListSlashCommandsRequest, v1.ListSlashCommandsResponse](ctx, s, "ListSlashCommands", req.Msg)
}

func (s *fakeServer) ListSlackChannels(ctx context.Context, req *connect.Request[v1.ListSlackChannelsRequest]) (*connect.Response[v1.ListSlackChannelsResponse], error) {
	return handleUnary[v1.ListSlackChannelsRequest, v1.ListSlackChannelsResponse](ctx, s, "ListSlackChannels", req.Msg)
}

func (s *fakeServer) ReportComposerSelection(ctx context.Context, req *connect.Request[v1.ReportComposerSelectionRequest]) (*connect.Response[v1.ReportComposerSelectionResponse], error) {
	return handleUnary[v1.ReportComposerSelectionRequest, v1.ReportComposerSelectionResponse](ctx, s, "ReportComposerSelection", req.Msg)
}

func (s *fakeServer) SessionHealth(ctx context.Context, req *connect.Request[v1.SessionHealthRequest]) (*connect.Response[v1.SessionHealthResponse], error) {
	return handleUnary[v1.SessionHealthRequest, v1.SessionHealthResponse](ctx, s, "SessionHealth", req.Msg)
}

func (s *fakeServer) ClientLog(ctx context.Context, req *connect.Request[v1.ClientLogRequest]) (*connect.Response[v1.ClientLogResponse], error) {
	return handleUnary[v1.ClientLogRequest, v1.ClientLogResponse](ctx, s, "ClientLog", req.Msg)
}

func (s *fakeServer) ReportLatencies(ctx context.Context, req *connect.Request[v1.ReportLatenciesRequest]) (*connect.Response[v1.ReportLatenciesResponse], error) {
	return handleUnary[v1.ReportLatenciesRequest, v1.ReportLatenciesResponse](ctx, s, "ReportLatencies", req.Msg)
}

func (s *fakeServer) ReportVendorSpend(ctx context.Context, req *connect.Request[v1.ReportVendorSpendRequest]) (*connect.Response[v1.ReportVendorSpendResponse], error) {
	return handleUnary[v1.ReportVendorSpendRequest, v1.ReportVendorSpendResponse](ctx, s, "ReportVendorSpend", req.Msg)
}

func (s *fakeServer) UpdatePersistentWifiMode(ctx context.Context, req *connect.Request[v1.UpdatePersistentWifiModeRequest]) (*connect.Response[v1.UpdatePersistentWifiModeResponse], error) {
	return handleUnary[v1.UpdatePersistentWifiModeRequest, v1.UpdatePersistentWifiModeResponse](ctx, s, "UpdatePersistentWifiMode", req.Msg)
}

func (s *fakeServer) UpdateRemoteControlMode(ctx context.Context, req *connect.Request[v1.UpdateRemoteControlModeRequest]) (*connect.Response[v1.UpdateRemoteControlModeResponse], error) {
	return handleUnary[v1.UpdateRemoteControlModeRequest, v1.UpdateRemoteControlModeResponse](ctx, s, "UpdateRemoteControlMode", req.Msg)
}

func (s *fakeServer) UpdateTreeWrapColumns(ctx context.Context, req *connect.Request[v1.UpdateTreeWrapColumnsRequest]) (*connect.Response[v1.UpdateTreeWrapColumnsResponse], error) {
	return handleUnary[v1.UpdateTreeWrapColumnsRequest, v1.UpdateTreeWrapColumnsResponse](ctx, s, "UpdateTreeWrapColumns", req.Msg)
}

func (s *fakeServer) UpdateQueueBypassMode(ctx context.Context, req *connect.Request[v1.UpdateQueueBypassModeRequest]) (*connect.Response[v1.UpdateQueueBypassModeResponse], error) {
	return handleUnary[v1.UpdateQueueBypassModeRequest, v1.UpdateQueueBypassModeResponse](ctx, s, "UpdateQueueBypassMode", req.Msg)
}

func (s *fakeServer) RetryVendorError(ctx context.Context, req *connect.Request[v1.RetryVendorErrorRequest]) (*connect.Response[v1.RetryVendorErrorResponse], error) {
	return handleUnary[v1.RetryVendorErrorRequest, v1.RetryVendorErrorResponse](ctx, s, "RetryVendorError", req.Msg)
}

func (s *fakeServer) SendBackloggedKeepalives(ctx context.Context, req *connect.Request[v1.SendBackloggedKeepalivesRequest]) (*connect.Response[v1.SendBackloggedKeepalivesResponse], error) {
	return handleUnary[v1.SendBackloggedKeepalivesRequest, v1.SendBackloggedKeepalivesResponse](ctx, s, "SendBackloggedKeepalives", req.Msg)
}

func (s *fakeServer) RegisterWorkspace(ctx context.Context, req *connect.Request[v1.RegisterWorkspaceRequest]) (*connect.Response[v1.RegisterWorkspaceResponse], error) {
	return handleUnary[v1.RegisterWorkspaceRequest, v1.RegisterWorkspaceResponse](ctx, s, "RegisterWorkspace", req.Msg)
}

func (s *fakeServer) RegisterWorkspaces(ctx context.Context, req *connect.Request[v1.RegisterWorkspacesRequest]) (*connect.Response[v1.RegisterWorkspacesResponse], error) {
	return handleUnary[v1.RegisterWorkspacesRequest, v1.RegisterWorkspacesResponse](ctx, s, "RegisterWorkspaces", req.Msg)
}

func (s *fakeServer) CreateProject(ctx context.Context, req *connect.Request[v1.CreateProjectRequest]) (*connect.Response[v1.CreateProjectResponse], error) {
	return handleUnary[v1.CreateProjectRequest, v1.CreateProjectResponse](ctx, s, "CreateProject", req.Msg)
}

func (s *fakeServer) RegisterRepository(ctx context.Context, req *connect.Request[v1.RegisterRepositoryRequest]) (*connect.Response[v1.RegisterRepositoryResponse], error) {
	return handleUnary[v1.RegisterRepositoryRequest, v1.RegisterRepositoryResponse](ctx, s, "RegisterRepository", req.Msg)
}

func (s *fakeServer) ForgetRepository(ctx context.Context, req *connect.Request[v1.ForgetRepositoryRequest]) (*connect.Response[v1.ForgetRepositoryResponse], error) {
	return handleUnary[v1.ForgetRepositoryRequest, v1.ForgetRepositoryResponse](ctx, s, "ForgetRepository", req.Msg)
}

func (s *fakeServer) SelectWorkspace(ctx context.Context, req *connect.Request[v1.SelectWorkspaceRequest]) (*connect.Response[v1.SelectWorkspaceResponse], error) {
	resp, err := handleUnary[v1.SelectWorkspaceRequest, v1.SelectWorkspaceResponse](ctx, s, "SelectWorkspace", req.Msg)
	if err == nil {
		s.answerSelection(req.Msg.GetWorkspace().GetId())
	}
	return resp, err
}

func (s *fakeServer) ReportPageUnloading(ctx context.Context, req *connect.Request[v1.ReportPageUnloadingRequest]) (*connect.Response[v1.ReportPageUnloadingResponse], error) {
	return handleUnary[v1.ReportPageUnloadingRequest, v1.ReportPageUnloadingResponse](ctx, s, "ReportPageUnloading", req.Msg)
}

func (s *fakeServer) ReportPageState(ctx context.Context, req *connect.Request[v1.ReportPageStateRequest]) (*connect.Response[v1.ReportPageStateResponse], error) {
	return handleUnary[v1.ReportPageStateRequest, v1.ReportPageStateResponse](ctx, s, "ReportPageState", req.Msg)
}

func (s *fakeServer) GetMemoryOverview(ctx context.Context, req *connect.Request[v1.GetMemoryOverviewRequest]) (*connect.Response[v1.GetMemoryOverviewResponse], error) {
	return handleUnary[v1.GetMemoryOverviewRequest, v1.GetMemoryOverviewResponse](ctx, s, "GetMemoryOverview", req.Msg)
}

func (s *fakeServer) GetWorkspaceMemory(ctx context.Context, req *connect.Request[v1.GetWorkspaceMemoryRequest]) (*connect.Response[v1.GetWorkspaceMemoryResponse], error) {
	return handleUnary[v1.GetWorkspaceMemoryRequest, v1.GetWorkspaceMemoryResponse](ctx, s, "GetWorkspaceMemory", req.Msg)
}

func (s *fakeServer) ReportUserInteraction(ctx context.Context, req *connect.Request[v1.ReportUserInteractionRequest]) (*connect.Response[v1.ReportUserInteractionResponse], error) {
	return handleUnary[v1.ReportUserInteractionRequest, v1.ReportUserInteractionResponse](ctx, s, "ReportUserInteraction", req.Msg)
}

func (s *fakeServer) ReportEditorFocus(ctx context.Context, req *connect.Request[v1.ReportEditorFocusRequest]) (*connect.Response[v1.ReportEditorFocusResponse], error) {
	return handleUnary[v1.ReportEditorFocusRequest, v1.ReportEditorFocusResponse](ctx, s, "ReportEditorFocus", req.Msg)
}

func (s *fakeServer) ReportRecencyReach(ctx context.Context, req *connect.Request[v1.ReportRecencyReachRequest]) (*connect.Response[v1.ReportRecencyReachResponse], error) {
	return handleUnary[v1.ReportRecencyReachRequest, v1.ReportRecencyReachResponse](ctx, s, "ReportRecencyReach", req.Msg)
}

func (s *fakeServer) WatchHostWorkspace(ctx context.Context, req *connect.Request[v1.WatchHostWorkspaceRequest], stream *connect.ServerStream[v1.WatchHostWorkspaceResponse]) error {
	s.record(ctx, "WatchHostWorkspace", req.Msg)
	if err := validateRequest(req.Msg); err != nil {
		// An unset non-optional field is illegal, immediately — the stream is
		// refused rather than standing on a request nobody filled in.
		logError("fakedaemon.stream.invalid-request", "refused a stream request that breaches the validation invariant",
			map[string]any{"method": "WatchHostWorkspace", "error": err.Error()})
		return connect.NewError(connect.CodeInvalidArgument, err)
	}
	if err := awaitAcceptanceGate(ctx, s, "WatchHostWorkspace"); err != nil {
		return err
	}
	ws := req.Msg.GetWorkspace()
	return serveStream[v1.WatchHostWorkspaceResponse](ctx, s, streamHost, ws.GetId(), stream)
}

func (s *fakeServer) WatchDaemon(ctx context.Context, req *connect.Request[v1.WatchDaemonRequest], stream *connect.ServerStream[v1.WatchDaemonResponse]) error {
	s.record(ctx, "WatchDaemon", req.Msg)
	if err := validateWatchDaemonRequest(req.Msg); err != nil {
		// The real daemon refuses a watch that names no client, and an Emacs
		// watch that does not state the elisp it has loaded: a deploy could
		// not tell whether that Emacs runs the checkout's elisp.
		logError("fakedaemon.stream.invalid-request", "refused a stream request that breaches the validation invariant",
			map[string]any{"method": "WatchDaemon", "error": err.Error()})
		return connect.NewError(connect.CodeInvalidArgument, err)
	}
	if err := awaitAcceptanceGate(ctx, s, "WatchDaemon"); err != nil {
		return err
	}
	// AN EMACS STREAM'S FIRST FRAME IS ITS ELISP VERDICT, as the real
	// daemon's is, and Emacs accepts the link on it alone. The fake has no
	// checkout to compare with, so every Emacs is told its elisp is current.
	var verdict *v1.WatchDaemonResponse
	if emacs := req.Msg.GetEmacs(); emacs != nil {
		verdict = &v1.WatchDaemonResponse{Push: &v1.WatchDaemonResponse_ElispCurrent{
			ElispCurrent: &v1.DaemonElispCurrent{Build: emacs.GetElispBuild()},
		}}
	}
	return serveStreamFrom[v1.WatchDaemonResponse](ctx, s, streamDaemon, "", verdict, stream)
}

func (s *fakeServer) AdoptHostWorkspace(ctx context.Context, req *connect.Request[v1.AdoptHostWorkspaceRequest]) (*connect.Response[v1.AdoptHostWorkspaceResponse], error) {
	return handleUnary[v1.AdoptHostWorkspaceRequest, v1.AdoptHostWorkspaceResponse](ctx, s, "AdoptHostWorkspace", req.Msg)
}

func (s *fakeServer) WatchWebWorkspace(ctx context.Context, req *connect.Request[v1.WatchWebWorkspaceRequest], stream *connect.ServerStream[v1.WatchWebWorkspaceResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchWebWorkspace", req.Msg)
}

func (s *fakeServer) OpenLogin(ctx context.Context, req *connect.Request[v1.OpenLoginRequest]) (*connect.Response[v1.OpenLoginResponse], error) {
	return handleUnary[v1.OpenLoginRequest, v1.OpenLoginResponse](ctx, s, "OpenLogin", req.Msg)
}

func (s *fakeServer) WatchLoginTerminal(ctx context.Context, req *connect.Request[v1.WatchLoginTerminalRequest], stream *connect.ServerStream[v1.LoginTerminalOutput]) error {
	return s.webappStreamNotMocked(ctx, "WatchLoginTerminal", req.Msg)
}

func (s *fakeServer) SendLoginInput(ctx context.Context, req *connect.Request[v1.SendLoginInputRequest]) (*connect.Response[v1.SendLoginInputResponse], error) {
	return handleUnary[v1.SendLoginInputRequest, v1.SendLoginInputResponse](ctx, s, "SendLoginInput", req.Msg)
}

func (s *fakeServer) CloseLogin(ctx context.Context, req *connect.Request[v1.CloseLoginRequest]) (*connect.Response[v1.CloseLoginResponse], error) {
	return handleUnary[v1.CloseLoginRequest, v1.CloseLoginResponse](ctx, s, "CloseLogin", req.Msg)
}

func (s *fakeServer) OpenExternal(ctx context.Context, req *connect.Request[v1.OpenExternalRequest]) (*connect.Response[v1.OpenExternalResponse], error) {
	return handleUnary[v1.OpenExternalRequest, v1.OpenExternalResponse](ctx, s, "OpenExternal", req.Msg)
}

func (s *fakeServer) OpenInEditor(ctx context.Context, req *connect.Request[v1.OpenInEditorRequest]) (*connect.Response[v1.OpenInEditorResponse], error) {
	return handleUnary[v1.OpenInEditorRequest, v1.OpenInEditorResponse](ctx, s, "OpenInEditor", req.Msg)
}

func (s *fakeServer) FindPullRequestOwner(ctx context.Context, req *connect.Request[v1.FindPullRequestOwnerRequest]) (*connect.Response[v1.FindPullRequestOwnerResponse], error) {
	return handleUnary[v1.FindPullRequestOwnerRequest, v1.FindPullRequestOwnerResponse](ctx, s, "FindPullRequestOwner", req.Msg)
}

func (s *fakeServer) SelectInEditor(ctx context.Context, req *connect.Request[v1.SelectInEditorRequest]) (*connect.Response[v1.SelectInEditorResponse], error) {
	return handleUnary[v1.SelectInEditorRequest, v1.SelectInEditorResponse](ctx, s, "SelectInEditor", req.Msg)
}

func (s *fakeServer) LoadPageInEditor(ctx context.Context, req *connect.Request[v1.LoadPageInEditorRequest]) (*connect.Response[v1.LoadPageInEditorResponse], error) {
	return handleUnary[v1.LoadPageInEditorRequest, v1.LoadPageInEditorResponse](ctx, s, "LoadPageInEditor", req.Msg)
}

func (s *fakeServer) AdoptWebWorkspace(ctx context.Context, req *connect.Request[v1.AdoptWebWorkspaceRequest]) (*connect.Response[v1.AdoptWebWorkspaceResponse], error) {
	return handleUnary[v1.AdoptWebWorkspaceRequest, v1.AdoptWebWorkspaceResponse](ctx, s, "AdoptWebWorkspace", req.Msg)
}

// The page mux. `WatchPage`, `SubscribePage` and `UnsubscribePage` are how a
// BROWSER holds its standing subscriptions on one connection
// (endpoint_watch_page.proto); Emacs holds its three streams directly and never
// attaches a page, so this fake refuses all three loudly rather than mocking a
// surface no Emacs scenario can reach.

func (s *fakeServer) WatchPage(ctx context.Context, req *connect.Request[v1.WatchPageRequest], stream *connect.ServerStream[v1.WatchPageResponse]) error {
	s.record(ctx, "WatchPage", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a stream this fake does not mock was called",
		map[string]any{"method": "WatchPage"})
	return connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; WatchPage is the webapp's page mux"))
}

func (s *fakeServer) RelaySidebarPopup(ctx context.Context, req *connect.Request[v1.RelaySidebarPopupRequest]) (*connect.Response[v1.RelaySidebarPopupResponse], error) {
	s.record(ctx, "RelaySidebarPopup", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a sidebar popup verb this fake does not mock was called",
		map[string]any{"method": "RelaySidebarPopup"})
	return nil, connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; RelaySidebarPopup is the webapp's"))
}

func (s *fakeServer) ReplyToSidebarPopup(ctx context.Context, req *connect.Request[v1.ReplyToSidebarPopupRequest]) (*connect.Response[v1.ReplyToSidebarPopupResponse], error) {
	s.record(ctx, "ReplyToSidebarPopup", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a sidebar popup verb this fake does not mock was called",
		map[string]any{"method": "ReplyToSidebarPopup"})
	return nil, connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; ReplyToSidebarPopup is the webapp's"))
}

func (s *fakeServer) WatchSidebarPopups(ctx context.Context, req *connect.Request[v1.WatchSidebarPopupsRequest], stream *connect.ServerStream[v1.WatchSidebarPopupsResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchSidebarPopups", req.Msg)
}

func (s *fakeServer) WatchSidebarTextScale(ctx context.Context, req *connect.Request[v1.WatchSidebarTextScaleRequest], stream *connect.ServerStream[v1.WatchSidebarTextScaleResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchSidebarTextScale", req.Msg)
}

func (s *fakeServer) WatchSidebarPopupReplies(ctx context.Context, req *connect.Request[v1.WatchSidebarPopupRepliesRequest], stream *connect.ServerStream[v1.WatchSidebarPopupRepliesResponse]) error {
	return s.webappStreamNotMocked(ctx, "WatchSidebarPopupReplies", req.Msg)
}

func (s *fakeServer) SubscribePage(ctx context.Context, req *connect.Request[v1.SubscribePageRequest]) (*connect.Response[v1.SubscribePageResponse], error) {
	s.record(ctx, "SubscribePage", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a page-mux verb this fake does not mock was called",
		map[string]any{"method": "SubscribePage"})
	return nil, connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; SubscribePage is the webapp's page mux"))
}

func (s *fakeServer) UnsubscribePage(ctx context.Context, req *connect.Request[v1.UnsubscribePageRequest]) (*connect.Response[v1.UnsubscribePageResponse], error) {
	s.record(ctx, "UnsubscribePage", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a page-mux verb this fake does not mock was called",
		map[string]any{"method": "UnsubscribePage"})
	return nil, connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; UnsubscribePage is the webapp's page mux"))
}

func (s *fakeServer) BindWorkspaceSession(ctx context.Context, req *connect.Request[v1.BindWorkspaceSessionRequest]) (*connect.Response[v1.BindWorkspaceSessionResponse], error) {
	return handleUnary[v1.BindWorkspaceSessionRequest, v1.BindWorkspaceSessionResponse](ctx, s, "BindWorkspaceSession", req.Msg)
}

func (s *fakeServer) ListWorkspaceTranscripts(ctx context.Context, req *connect.Request[v1.ListWorkspaceTranscriptsRequest]) (*connect.Response[v1.ListWorkspaceTranscriptsResponse], error) {
	return handleUnary[v1.ListWorkspaceTranscriptsRequest, v1.ListWorkspaceTranscriptsResponse](ctx, s, "ListWorkspaceTranscripts", req.Msg)
}

func (s *fakeServer) Deploy(ctx context.Context, req *connect.Request[v1.DeployRequest]) (*connect.Response[v1.DeployResponse], error) {
	return handleUnary[v1.DeployRequest, v1.DeployResponse](ctx, s, "Deploy", req.Msg)
}

func (s *fakeServer) DismissNewsDigest(ctx context.Context, req *connect.Request[v1.DismissNewsDigestRequest]) (*connect.Response[v1.DismissNewsDigestResponse], error) {
	return handleUnary[v1.DismissNewsDigestRequest, v1.DismissNewsDigestResponse](ctx, s, "DismissNewsDigest", req.Msg)
}

func (s *fakeServer) RefreshNewsDigest(ctx context.Context, req *connect.Request[v1.RefreshNewsDigestRequest]) (*connect.Response[v1.RefreshNewsDigestResponse], error) {
	return handleUnary[v1.RefreshNewsDigestRequest, v1.RefreshNewsDigestResponse](ctx, s, "RefreshNewsDigest", req.Msg)
}

// OpenTabs is Emacs's ask to open its workspaces (endpoint_open_tabs.proto).
// It is the one Emacs stream that ENDS by itself: the fake answers every
// workspace of the request `opened` with its `ready` arm, in the request's
// order, then sends `finished`, as a daemon whose every workspace is served at
// once and whose pages have drawn would. A request breaching the validation
// invariant (no workspaces, an unset page arm) is refused before anything is
// sent.
func (s *fakeServer) OpenTabs(ctx context.Context, req *connect.Request[v1.OpenTabsRequest], stream *connect.ServerStream[v1.OpenTabsResponse]) error {
	s.record(ctx, "OpenTabs", req.Msg)
	err := validateRequest(req.Msg)
	if err == nil && len(req.Msg.GetWorkspaces()) == 0 {
		err = fmt.Errorf("workspaces: an OpenTabs request names at least one workspace")
	}
	// The generic invariant does not descend into repeated fields, so each
	// workspace (its ref, its REQUIRED page arm) is held to it here.
	for i, w := range req.Msg.GetWorkspaces() {
		if err != nil {
			break
		}
		err = validateMessage(w.ProtoReflect(), fmt.Sprintf("OpenTabsRequest.workspaces[%d]", i), 1)
	}
	if err != nil {
		logError("fakedaemon.stream.invalid-request", "refused a stream request that breaches the validation invariant",
			map[string]any{"method": "OpenTabs", "error": err.Error()})
		return connect.NewError(connect.CodeInvalidArgument, err)
	}
	for _, w := range req.Msg.GetWorkspaces() {
		// The ready answer carries the workspace's roster row; the fake's is
		// the legal default row naming the workspace.
		row := &frontendv1.RosterRow{}
		fillRequired(row.ProtoReflect(), 0)
		row.Workspace = &frontendv1.RosterRowWorkspace{Workspace: w.GetWorkspace()}
		opened := &v1.OpenTabsResponse{Frame: &v1.OpenTabsResponse_Opened{Opened: &v1.OpenTabsOpened{
			Workspace: w.GetWorkspace(),
			Outcome:   &v1.OpenTabsOpened_Ready{Ready: &v1.OpenTabsOpenedReady{Listing: &v1.OpenTabsOpenedReady_Row{Row: row}}},
		}}}
		if err := stream.Send(opened); err != nil {
			return err
		}
	}
	total := uint32(len(req.Msg.GetWorkspaces()))
	return stream.Send(&v1.OpenTabsResponse{Frame: &v1.OpenTabsResponse_Finished{
		Finished: &v1.OpenTabsFinished{Ready: total, Total: total},
	}})
}

// ReportPageDrawn is a web page's report (endpoint_report_page_drawn.proto);
// Emacs never sends it, so the fake refuses it loudly like the page mux.
func (s *fakeServer) ReportPageDrawn(ctx context.Context, req *connect.Request[v1.ReportPageDrawnRequest]) (*connect.Response[v1.ReportPageDrawnResponse], error) {
	s.record(ctx, "ReportPageDrawn", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a page verb this fake does not mock was called",
		map[string]any{"method": "ReportPageDrawn"})
	return nil, connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's calls; ReportPageDrawn is a web page's"))
}

func (s *fakeServer) AnswerEditorEvaluation(ctx context.Context, req *connect.Request[v1.AnswerEditorEvaluationRequest]) (*connect.Response[v1.AnswerEditorEvaluationResponse], error) {
	return handleUnary[v1.AnswerEditorEvaluationRequest, v1.AnswerEditorEvaluationResponse](ctx, s, "AnswerEditorEvaluation", req.Msg)
}

func (s *fakeServer) CompactWorkspace(ctx context.Context, req *connect.Request[v1.CompactWorkspaceRequest]) (*connect.Response[v1.CompactWorkspaceResponse], error) {
	return handleUnary[v1.CompactWorkspaceRequest, v1.CompactWorkspaceResponse](ctx, s, "CompactWorkspace", req.Msg)
}

func (s *fakeServer) SetWorkspaceModel(ctx context.Context, req *connect.Request[v1.SetWorkspaceModelRequest]) (*connect.Response[v1.SetWorkspaceModelResponse], error) {
	return handleUnary[v1.SetWorkspaceModelRequest, v1.SetWorkspaceModelResponse](ctx, s, "SetWorkspaceModel", req.Msg)
}

func (s *fakeServer) EvaluateInEditor(ctx context.Context, req *connect.Request[v1.EvaluateInEditorRequest]) (*connect.Response[v1.EvaluateInEditorResponse], error) {
	return handleUnary[v1.EvaluateInEditorRequest, v1.EvaluateInEditorResponse](ctx, s, "EvaluateInEditor", req.Msg)
}

func (s *fakeServer) GatherWorkspaces(ctx context.Context, req *connect.Request[v1.GatherWorkspacesRequest]) (*connect.Response[v1.GatherWorkspacesResponse], error) {
	return handleUnary[v1.GatherWorkspacesRequest, v1.GatherWorkspacesResponse](ctx, s, "GatherWorkspaces", req.Msg)
}

func (s *fakeServer) GetGatherStatus(ctx context.Context, req *connect.Request[v1.GetGatherStatusRequest]) (*connect.Response[v1.GetGatherStatusResponse], error) {
	return handleUnary[v1.GetGatherStatusRequest, v1.GetGatherStatusResponse](ctx, s, "GetGatherStatus", req.Msg)
}

func (s *fakeServer) FindWorkspaces(ctx context.Context, req *connect.Request[v1.FindWorkspacesRequest]) (*connect.Response[v1.FindWorkspacesResponse], error) {
	return handleUnary[v1.FindWorkspacesRequest, v1.FindWorkspacesResponse](ctx, s, "FindWorkspaces", req.Msg)
}

func (s *fakeServer) LocateWorkspace(ctx context.Context, req *connect.Request[v1.LocateWorkspaceRequest]) (*connect.Response[v1.LocateWorkspaceResponse], error) {
	return handleUnary[v1.LocateWorkspaceRequest, v1.LocateWorkspaceResponse](ctx, s, "LocateWorkspace", req.Msg)
}

func (s *fakeServer) ParkWorkspace(ctx context.Context, req *connect.Request[v1.ParkWorkspaceRequest]) (*connect.Response[v1.ParkWorkspaceResponse], error) {
	return handleUnary[v1.ParkWorkspaceRequest, v1.ParkWorkspaceResponse](ctx, s, "ParkWorkspace", req.Msg)
}

func (s *fakeServer) ListMergeLandings(ctx context.Context, req *connect.Request[v1.ListMergeLandingsRequest]) (*connect.Response[v1.ListMergeLandingsResponse], error) {
	return handleUnary[v1.ListMergeLandingsRequest, v1.ListMergeLandingsResponse](ctx, s, "ListMergeLandings", req.Msg)
}

func (s *fakeServer) RecordDirectLanding(ctx context.Context, req *connect.Request[v1.RecordDirectLandingRequest]) (*connect.Response[v1.RecordDirectLandingResponse], error) {
	return handleUnary[v1.RecordDirectLandingRequest, v1.RecordDirectLandingResponse](ctx, s, "RecordDirectLanding", req.Msg)
}

func (s *fakeServer) GetMergeQueueSummary(ctx context.Context, req *connect.Request[v1.GetMergeQueueSummaryRequest]) (*connect.Response[v1.GetMergeQueueSummaryResponse], error) {
	return handleUnary[v1.GetMergeQueueSummaryRequest, v1.GetMergeQueueSummaryResponse](ctx, s, "GetMergeQueueSummary", req.Msg)
}

func (s *fakeServer) GetMergeQueueStatus(ctx context.Context, req *connect.Request[v1.GetMergeQueueStatusRequest]) (*connect.Response[v1.GetMergeQueueStatusResponse], error) {
	return handleUnary[v1.GetMergeQueueStatusRequest, v1.GetMergeQueueStatusResponse](ctx, s, "GetMergeQueueStatus", req.Msg)
}

func (s *fakeServer) GetWorkspaceStatus(ctx context.Context, req *connect.Request[v1.GetWorkspaceStatusRequest]) (*connect.Response[v1.GetWorkspaceStatusResponse], error) {
	return handleUnary[v1.GetWorkspaceStatusRequest, v1.GetWorkspaceStatusResponse](ctx, s, "GetWorkspaceStatus", req.Msg)
}

func (s *fakeServer) SetWorkspaceCorrespondence(ctx context.Context, req *connect.Request[v1.SetWorkspaceCorrespondenceRequest]) (*connect.Response[v1.SetWorkspaceCorrespondenceResponse], error) {
	return handleUnary[v1.SetWorkspaceCorrespondenceRequest, v1.SetWorkspaceCorrespondenceResponse](ctx, s, "SetWorkspaceCorrespondence", req.Msg)
}

func (s *fakeServer) ChangeWorkspaceLinks(ctx context.Context, req *connect.Request[v1.ChangeWorkspaceLinksRequest]) (*connect.Response[v1.ChangeWorkspaceLinksResponse], error) {
	return handleUnary[v1.ChangeWorkspaceLinksRequest, v1.ChangeWorkspaceLinksResponse](ctx, s, "ChangeWorkspaceLinks", req.Msg)
}

func (s *fakeServer) ListCreationModels(ctx context.Context, req *connect.Request[v1.ListCreationModelsRequest]) (*connect.Response[v1.ListCreationModelsResponse], error) {
	return handleUnary[v1.ListCreationModelsRequest, v1.ListCreationModelsResponse](ctx, s, "ListCreationModels", req.Msg)
}

func (s *fakeServer) ListMergedWorkspaces(ctx context.Context, req *connect.Request[v1.ListMergedWorkspacesRequest]) (*connect.Response[v1.ListMergedWorkspacesResponse], error) {
	return handleUnary[v1.ListMergedWorkspacesRequest, v1.ListMergedWorkspacesResponse](ctx, s, "ListMergedWorkspaces", req.Msg)
}

func (s *fakeServer) ValidateWorkspaceName(ctx context.Context, req *connect.Request[v1.ValidateWorkspaceNameRequest]) (*connect.Response[v1.ValidateWorkspaceNameResponse], error) {
	return handleUnary[v1.ValidateWorkspaceNameRequest, v1.ValidateWorkspaceNameResponse](ctx, s, "ValidateWorkspaceName", req.Msg)
}

func (s *fakeServer) SetWorkspaceName(ctx context.Context, req *connect.Request[v1.SetWorkspaceNameRequest]) (*connect.Response[v1.SetWorkspaceNameResponse], error) {
	return handleUnary[v1.SetWorkspaceNameRequest, v1.SetWorkspaceNameResponse](ctx, s, "SetWorkspaceName", req.Msg)
}

func (s *fakeServer) SetWorkspaceSummary(ctx context.Context, req *connect.Request[v1.SetWorkspaceSummaryRequest]) (*connect.Response[v1.SetWorkspaceSummaryResponse], error) {
	return handleUnary[v1.SetWorkspaceSummaryRequest, v1.SetWorkspaceSummaryResponse](ctx, s, "SetWorkspaceSummary", req.Msg)
}

func (s *fakeServer) ReportUnconfiguredFeature(ctx context.Context, req *connect.Request[v1.ReportUnconfiguredFeatureRequest]) (*connect.Response[v1.ReportUnconfiguredFeatureResponse], error) {
	return handleUnary[v1.ReportUnconfiguredFeatureRequest, v1.ReportUnconfiguredFeatureResponse](ctx, s, "ReportUnconfiguredFeature", req.Msg)
}

func (s *fakeServer) SetWorkspaceActivity(ctx context.Context, req *connect.Request[v1.SetWorkspaceActivityRequest]) (*connect.Response[v1.SetWorkspaceActivityResponse], error) {
	return handleUnary[v1.SetWorkspaceActivityRequest, v1.SetWorkspaceActivityResponse](ctx, s, "SetWorkspaceActivity", req.Msg)
}

func (s *fakeServer) SetWorkspaceOneShot(ctx context.Context, req *connect.Request[v1.SetWorkspaceOneShotRequest]) (*connect.Response[v1.SetWorkspaceOneShotResponse], error) {
	return handleUnary[v1.SetWorkspaceOneShotRequest, v1.SetWorkspaceOneShotResponse](ctx, s, "SetWorkspaceOneShot", req.Msg)
}

func (s *fakeServer) SubscribeMergeQueue(ctx context.Context, req *connect.Request[v1.SubscribeMergeQueueRequest]) (*connect.Response[v1.SubscribeMergeQueueResponse], error) {
	return handleUnary[v1.SubscribeMergeQueueRequest, v1.SubscribeMergeQueueResponse](ctx, s, "SubscribeMergeQueue", req.Msg)
}

func (s *fakeServer) SubscribeWorkspace(ctx context.Context, req *connect.Request[v1.SubscribeWorkspaceRequest]) (*connect.Response[v1.SubscribeWorkspaceResponse], error) {
	return handleUnary[v1.SubscribeWorkspaceRequest, v1.SubscribeWorkspaceResponse](ctx, s, "SubscribeWorkspace", req.Msg)
}

func (s *fakeServer) UnsubscribeMergeQueue(ctx context.Context, req *connect.Request[v1.UnsubscribeMergeQueueRequest]) (*connect.Response[v1.UnsubscribeMergeQueueResponse], error) {
	return handleUnary[v1.UnsubscribeMergeQueueRequest, v1.UnsubscribeMergeQueueResponse](ctx, s, "UnsubscribeMergeQueue", req.Msg)
}

func (s *fakeServer) UnsubscribeWorkspace(ctx context.Context, req *connect.Request[v1.UnsubscribeWorkspaceRequest]) (*connect.Response[v1.UnsubscribeWorkspaceResponse], error) {
	return handleUnary[v1.UnsubscribeWorkspaceRequest, v1.UnsubscribeWorkspaceResponse](ctx, s, "UnsubscribeWorkspace", req.Msg)
}

func (s *fakeServer) RunProductionCheck(ctx context.Context, req *connect.Request[v1.RunProductionCheckRequest]) (*connect.Response[v1.RunProductionCheckResponse], error) {
	return handleUnary[v1.RunProductionCheckRequest, v1.RunProductionCheckResponse](ctx, s, "RunProductionCheck", req.Msg)
}

func (s *fakeServer) UpdateProductionPause(ctx context.Context, req *connect.Request[v1.UpdateProductionPauseRequest]) (*connect.Response[v1.UpdateProductionPauseResponse], error) {
	return handleUnary[v1.UpdateProductionPauseRequest, v1.UpdateProductionPauseResponse](ctx, s, "UpdateProductionPause", req.Msg)
}

func (s *fakeServer) UpdateDeployHold(ctx context.Context, req *connect.Request[v1.UpdateDeployHoldRequest]) (*connect.Response[v1.UpdateDeployHoldResponse], error) {
	return handleUnary[v1.UpdateDeployHoldRequest, v1.UpdateDeployHoldResponse](ctx, s, "UpdateDeployHold", req.Msg)
}

func (s *fakeServer) ReapWorktrees(ctx context.Context, req *connect.Request[v1.ReapWorktreesRequest]) (*connect.Response[v1.ReapWorktreesResponse], error) {
	return handleUnary[v1.ReapWorktreesRequest, v1.ReapWorktreesResponse](ctx, s, "ReapWorktrees", req.Msg)
}

func (s *fakeServer) PruneStorage(ctx context.Context, req *connect.Request[v1.PruneStorageRequest]) (*connect.Response[v1.PruneStorageResponse], error) {
	return handleUnary[v1.PruneStorageRequest, v1.PruneStorageResponse](ctx, s, "PruneStorage", req.Msg)
}

func (s *fakeServer) RollOutLanding(ctx context.Context, req *connect.Request[v1.RollOutLandingRequest]) (*connect.Response[v1.RollOutLandingResponse], error) {
	return handleUnary[v1.RollOutLandingRequest, v1.RollOutLandingResponse](ctx, s, "RollOutLanding", req.Msg)
}

func (s *fakeServer) RunRedundancy(ctx context.Context, req *connect.Request[v1.RunRedundancyRequest], stream *connect.ServerStream[v1.RunRedundancyResponse]) error {
	s.record(ctx, "RunRedundancy", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a stream this fake does not mock was called",
		map[string]any{"method": "RunRedundancy"})
	return connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; RunRedundancy is the agent CLI's stream"))
}

func (s *fakeServer) RunTests(ctx context.Context, req *connect.Request[v1.RunTestsRequest], stream *connect.ServerStream[v1.RunTestsResponse]) error {
	s.record(ctx, "RunTests", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a stream this fake does not mock was called",
		map[string]any{"method": "RunTests"})
	return connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's streams; RunTests is the agent CLI's stream"))
}

// ---- The chat verbs: scripted like every unary; WatchChat is not mocked ----

func (s *fakeServer) CreateThread(ctx context.Context, req *connect.Request[v1.CreateThreadRequest]) (*connect.Response[v1.CreateThreadResponse], error) {
	return handleUnary[v1.CreateThreadRequest, v1.CreateThreadResponse](ctx, s, "CreateThread", req.Msg)
}

func (s *fakeServer) RequestAddRepository(ctx context.Context, req *connect.Request[v1.RequestAddRepositoryRequest]) (*connect.Response[v1.RequestAddRepositoryResponse], error) {
	return handleUnary[v1.RequestAddRepositoryRequest, v1.RequestAddRepositoryResponse](ctx, s, "RequestAddRepository", req.Msg)
}

func (s *fakeServer) RequestNewThread(ctx context.Context, req *connect.Request[v1.RequestNewThreadRequest]) (*connect.Response[v1.RequestNewThreadResponse], error) {
	return handleUnary[v1.RequestNewThreadRequest, v1.RequestNewThreadResponse](ctx, s, "RequestNewThread", req.Msg)
}

func (s *fakeServer) SwitchChatSibling(ctx context.Context, req *connect.Request[v1.SwitchChatSiblingRequest]) (*connect.Response[v1.SwitchChatSiblingResponse], error) {
	return handleUnary[v1.SwitchChatSiblingRequest, v1.SwitchChatSiblingResponse](ctx, s, "SwitchChatSibling", req.Msg)
}

func (s *fakeServer) ShowChatNode(ctx context.Context, req *connect.Request[v1.ShowChatNodeRequest]) (*connect.Response[v1.ShowChatNodeResponse], error) {
	return handleUnary[v1.ShowChatNodeRequest, v1.ShowChatNodeResponse](ctx, s, "ShowChatNode", req.Msg)
}

func (s *fakeServer) ReportChatSightings(ctx context.Context, req *connect.Request[v1.ReportChatSightingsRequest]) (*connect.Response[v1.ReportChatSightingsResponse], error) {
	return handleUnary[v1.ReportChatSightingsRequest, v1.ReportChatSightingsResponse](ctx, s, "ReportChatSightings", req.Msg)
}

func (s *fakeServer) SearchChats(ctx context.Context, req *connect.Request[v1.SearchChatsRequest]) (*connect.Response[v1.SearchChatsResponse], error) {
	return handleUnary[v1.SearchChatsRequest, v1.SearchChatsResponse](ctx, s, "SearchChats", req.Msg)
}

func (s *fakeServer) SelectChatText(ctx context.Context, req *connect.Request[v1.SelectChatTextRequest]) (*connect.Response[v1.SelectChatTextResponse], error) {
	return handleUnary[v1.SelectChatTextRequest, v1.SelectChatTextResponse](ctx, s, "SelectChatText", req.Msg)
}

func (s *fakeServer) AskAboutResponse(ctx context.Context, req *connect.Request[v1.AskAboutResponseRequest]) (*connect.Response[v1.AskAboutResponseResponse], error) {
	return handleUnary[v1.AskAboutResponseRequest, v1.AskAboutResponseResponse](ctx, s, "AskAboutResponse", req.Msg)
}

func (s *fakeServer) SelectResponseText(ctx context.Context, req *connect.Request[v1.SelectResponseTextRequest]) (*connect.Response[v1.SelectResponseTextResponse], error) {
	return handleUnary[v1.SelectResponseTextRequest, v1.SelectResponseTextResponse](ctx, s, "SelectResponseText", req.Msg)
}

func (s *fakeServer) ShowSidebarApp(ctx context.Context, req *connect.Request[v1.ShowSidebarAppRequest]) (*connect.Response[v1.ShowSidebarAppResponse], error) {
	return handleUnary[v1.ShowSidebarAppRequest, v1.ShowSidebarAppResponse](ctx, s, "ShowSidebarApp", req.Msg)
}

func (s *fakeServer) WatchChat(ctx context.Context, req *connect.Request[v1.WatchChatRequest], stream *connect.ServerStream[v1.WatchChatResponse]) error {
	s.record(ctx, "WatchChat", req.Msg)
	logWarn("fakedaemon.stream.not-mocked", "a stream this fake does not mock was called",
		map[string]any{"method": "WatchChat"})
	return connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon: WatchChat is not mocked"))
}

func (s *fakeServer) SubscribePullRequest(ctx context.Context, req *connect.Request[v1.SubscribePullRequestRequest]) (*connect.Response[v1.SubscribePullRequestResponse], error) {
	return handleUnary[v1.SubscribePullRequestRequest, v1.SubscribePullRequestResponse](ctx, s, "SubscribePullRequest", req.Msg)
}

func (s *fakeServer) UnsubscribePullRequest(ctx context.Context, req *connect.Request[v1.UnsubscribePullRequestRequest]) (*connect.Response[v1.UnsubscribePullRequestResponse], error) {
	return handleUnary[v1.UnsubscribePullRequestRequest, v1.UnsubscribePullRequestResponse](ctx, s, "UnsubscribePullRequest", req.Msg)
}

func (s *fakeServer) ListPullRequestSubscriptions(ctx context.Context, req *connect.Request[v1.ListPullRequestSubscriptionsRequest]) (*connect.Response[v1.ListPullRequestSubscriptionsResponse], error) {
	return handleUnary[v1.ListPullRequestSubscriptionsRequest, v1.ListPullRequestSubscriptionsResponse](ctx, s, "ListPullRequestSubscriptions", req.Msg)
}

func (s *fakeServer) SubscribeGithubMergeQueue(ctx context.Context, req *connect.Request[v1.SubscribeGithubMergeQueueRequest]) (*connect.Response[v1.SubscribeGithubMergeQueueResponse], error) {
	return handleUnary[v1.SubscribeGithubMergeQueueRequest, v1.SubscribeGithubMergeQueueResponse](ctx, s, "SubscribeGithubMergeQueue", req.Msg)
}

func (s *fakeServer) UnsubscribeGithubMergeQueue(ctx context.Context, req *connect.Request[v1.UnsubscribeGithubMergeQueueRequest]) (*connect.Response[v1.UnsubscribeGithubMergeQueueResponse], error) {
	return handleUnary[v1.UnsubscribeGithubMergeQueueRequest, v1.UnsubscribeGithubMergeQueueResponse](ctx, s, "UnsubscribeGithubMergeQueue", req.Msg)
}

func (s *fakeServer) ListGithubMergeQueueSubscriptions(ctx context.Context, req *connect.Request[v1.ListGithubMergeQueueSubscriptionsRequest]) (*connect.Response[v1.ListGithubMergeQueueSubscriptionsResponse], error) {
	return handleUnary[v1.ListGithubMergeQueueSubscriptionsRequest, v1.ListGithubMergeQueueSubscriptionsResponse](ctx, s, "ListGithubMergeQueueSubscriptions", req.Msg)
}

func (s *fakeServer) SubscribeGithubWorkflowRun(ctx context.Context, req *connect.Request[v1.SubscribeGithubWorkflowRunRequest]) (*connect.Response[v1.SubscribeGithubWorkflowRunResponse], error) {
	return handleUnary[v1.SubscribeGithubWorkflowRunRequest, v1.SubscribeGithubWorkflowRunResponse](ctx, s, "SubscribeGithubWorkflowRun", req.Msg)
}

func (s *fakeServer) UnsubscribeGithubWorkflowRun(ctx context.Context, req *connect.Request[v1.UnsubscribeGithubWorkflowRunRequest]) (*connect.Response[v1.UnsubscribeGithubWorkflowRunResponse], error) {
	return handleUnary[v1.UnsubscribeGithubWorkflowRunRequest, v1.UnsubscribeGithubWorkflowRunResponse](ctx, s, "UnsubscribeGithubWorkflowRun", req.Msg)
}

func (s *fakeServer) ListGithubWorkflowRunSubscriptions(ctx context.Context, req *connect.Request[v1.ListGithubWorkflowRunSubscriptionsRequest]) (*connect.Response[v1.ListGithubWorkflowRunSubscriptionsResponse], error) {
	return handleUnary[v1.ListGithubWorkflowRunSubscriptionsRequest, v1.ListGithubWorkflowRunSubscriptionsResponse](ctx, s, "ListGithubWorkflowRunSubscriptions", req.Msg)
}

func (s *fakeServer) SubscribeSlackThread(ctx context.Context, req *connect.Request[v1.SubscribeSlackThreadRequest]) (*connect.Response[v1.SubscribeSlackThreadResponse], error) {
	return handleUnary[v1.SubscribeSlackThreadRequest, v1.SubscribeSlackThreadResponse](ctx, s, "SubscribeSlackThread", req.Msg)
}

func (s *fakeServer) UnsubscribeSlackThread(ctx context.Context, req *connect.Request[v1.UnsubscribeSlackThreadRequest]) (*connect.Response[v1.UnsubscribeSlackThreadResponse], error) {
	return handleUnary[v1.UnsubscribeSlackThreadRequest, v1.UnsubscribeSlackThreadResponse](ctx, s, "UnsubscribeSlackThread", req.Msg)
}

func (s *fakeServer) SetSlackThreadMode(ctx context.Context, req *connect.Request[v1.SetSlackThreadModeRequest]) (*connect.Response[v1.SetSlackThreadModeResponse], error) {
	return handleUnary[v1.SetSlackThreadModeRequest, v1.SetSlackThreadModeResponse](ctx, s, "SetSlackThreadMode", req.Msg)
}

func (s *fakeServer) ListSlackThreadSubscriptions(ctx context.Context, req *connect.Request[v1.ListSlackThreadSubscriptionsRequest]) (*connect.Response[v1.ListSlackThreadSubscriptionsResponse], error) {
	return handleUnary[v1.ListSlackThreadSubscriptionsRequest, v1.ListSlackThreadSubscriptionsResponse](ctx, s, "ListSlackThreadSubscriptions", req.Msg)
}

func (s *fakeServer) ReadSlackThread(ctx context.Context, req *connect.Request[v1.ReadSlackThreadRequest]) (*connect.Response[v1.ReadSlackThreadResponse], error) {
	return handleUnary[v1.ReadSlackThreadRequest, v1.ReadSlackThreadResponse](ctx, s, "ReadSlackThread", req.Msg)
}

func (s *fakeServer) PostToSlackThread(ctx context.Context, req *connect.Request[v1.PostToSlackThreadRequest]) (*connect.Response[v1.PostToSlackThreadResponse], error) {
	return handleUnary[v1.PostToSlackThreadRequest, v1.PostToSlackThreadResponse](ctx, s, "PostToSlackThread", req.Msg)
}

func (s *fakeServer) GetSlackStatus(ctx context.Context, req *connect.Request[v1.GetSlackStatusRequest]) (*connect.Response[v1.GetSlackStatusResponse], error) {
	return handleUnary[v1.GetSlackStatusRequest, v1.GetSlackStatusResponse](ctx, s, "GetSlackStatus", req.Msg)
}

func (s *fakeServer) UpdateSlackReactionSettings(ctx context.Context, req *connect.Request[v1.UpdateSlackReactionSettingsRequest]) (*connect.Response[v1.UpdateSlackReactionSettingsResponse], error) {
	return handleUnary[v1.UpdateSlackReactionSettingsRequest, v1.UpdateSlackReactionSettingsResponse](ctx, s, "UpdateSlackReactionSettings", req.Msg)
}

func (s *fakeServer) CommentOnPullRequest(ctx context.Context, req *connect.Request[v1.CommentOnPullRequestRequest]) (*connect.Response[v1.CommentOnPullRequestResponse], error) {
	return handleUnary[v1.CommentOnPullRequestRequest, v1.CommentOnPullRequestResponse](ctx, s, "CommentOnPullRequest", req.Msg)
}

func (s *fakeServer) NotifyWorkspace(ctx context.Context, req *connect.Request[v1.NotifyWorkspaceRequest]) (*connect.Response[v1.NotifyWorkspaceResponse], error) {
	return handleUnary[v1.NotifyWorkspaceRequest, v1.NotifyWorkspaceResponse](ctx, s, "NotifyWorkspace", req.Msg)
}

func (s *fakeServer) AcceptHandedWorkspace(ctx context.Context, req *connect.Request[v1.AcceptHandedWorkspaceRequest]) (*connect.Response[v1.AcceptHandedWorkspaceResponse], error) {
	return handleUnary[v1.AcceptHandedWorkspaceRequest, v1.AcceptHandedWorkspaceResponse](ctx, s, "AcceptHandedWorkspace", req.Msg)
}

// The launcher's surface. `ReportDesktopBannerClicked` is the launcher's
// (Zettel.app, endpoint_report_desktop_banner_clicked.proto), never Emacs's,
// so this fake refuses it loudly rather than mocking a surface no Emacs
// scenario can reach.

func (s *fakeServer) ReportDesktopBannerClicked(ctx context.Context, req *connect.Request[v1.ReportDesktopBannerClickedRequest]) (*connect.Response[v1.ReportDesktopBannerClickedResponse], error) {
	return nil, s.launcherOnly(ctx, "ReportDesktopBannerClicked", req.Msg)
}

// launcherOnly records and refuses one of the launcher's rpcs.
func (s *fakeServer) launcherOnly(ctx context.Context, method string, msg proto.Message) error {
	s.record(ctx, method, msg)
	logWarn("fakedaemon.stream.not-mocked", "an rpc of the launcher's, which this fake does not mock, was called",
		map[string]any{"method": method})
	return connect.NewError(connect.CodeUnimplemented,
		fmt.Errorf("fakedaemon mocks only Emacs's surface; %s is the launcher's", method))
}

func (s *fakeServer) ListLogSites(ctx context.Context, req *connect.Request[v1.ListLogSitesRequest]) (*connect.Response[v1.ListLogSitesResponse], error) {
	return handleUnary[v1.ListLogSitesRequest, v1.ListLogSitesResponse](ctx, s, "ListLogSites", req.Msg)
}

func (s *fakeServer) UpdateProductionCheck(ctx context.Context, req *connect.Request[v1.UpdateProductionCheckRequest]) (*connect.Response[v1.UpdateProductionCheckResponse], error) {
	return handleUnary[v1.UpdateProductionCheckRequest, v1.UpdateProductionCheckResponse](ctx, s, "UpdateProductionCheck", req.Msg)
}
