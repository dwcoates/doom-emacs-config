package server

import (
	"context"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/merge"
)

const (
	opUpdateDeployHold = "daemon.server.update_deploy_hold"
	opRollOutLanding   = "daemon.server.roll_out_landing"
)

// UpdateDeployHold holds or releases one repository's deploy stage. A release
// runs a skipped script deploy hook once; the hold ends first, and stands
// whatever the hook then does.
func (s *server) UpdateDeployHold(
	ctx context.Context,
	req *connect.Request[zettelv1.UpdateDeployHoldRequest],
) (*connect.Response[zettelv1.UpdateDeployHoldResponse], error) {
	const rpc = "UpdateDeployHold"
	if err := validateUpdateDeployHoldRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.UpdateDeployHoldResponse{}
	scope := *scopeOf(req.Msg.GetRepository())
	if req.Msg.GetHold() != nil {
		if err := s.deps.Merge.HoldDeploys(ctx, scope); err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		resp.Result = &zettelv1.UpdateDeployHoldResponse_Success{Success: &zettelv1.UpdateDeployHoldSuccess{
			Applied: &zettelv1.UpdateDeployHoldSuccess_Held{Held: &zettelv1.UpdateDeployHoldSuccessHeld{}}}}
		return connect.NewResponse(resp), nil
	}
	release, err := s.deps.Merge.ReleaseDeploys(ctx, scope)
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	s.log.Info(opUpdateDeployHold, "released a repository's deploy stage", dlog.Context{
		"repository": scope.Dir, "skipped": release.Skipped, "kind": int(release.Kind)})
	resp.Result = &zettelv1.UpdateDeployHoldResponse_Success{Success: &zettelv1.UpdateDeployHoldSuccess{
		Applied: &zettelv1.UpdateDeployHoldSuccess_Released{Released: releasedOf(release)}}}
	return connect.NewResponse(resp), nil
}

// releasedOf renders what a release ran for the deploys its hold skipped.
func releasedOf(r merge.DeployRelease) *zettelv1.UpdateDeployHoldSuccessReleased {
	out := &zettelv1.UpdateDeployHoldSuccessReleased{SkippedDeploys: uint32(r.Skipped)}
	switch r.Kind {
	case merge.ReleaseNothingSkipped:
		out.Skipped = &zettelv1.UpdateDeployHoldSuccessReleased_NothingSkipped{NothingSkipped: &zettelv1.UpdateDeployHoldSuccessReleasedNothingSkipped{}}
	case merge.ReleaseScriptRan:
		out.Skipped = &zettelv1.UpdateDeployHoldSuccessReleased_ScriptRan{ScriptRan: &zettelv1.UpdateDeployHoldSuccessReleasedScriptRan{Path: r.Path, LogPath: r.LogPath}}
	case merge.ReleaseScriptFailed:
		out.Skipped = &zettelv1.UpdateDeployHoldSuccessReleased_ScriptFailed{ScriptFailed: &zettelv1.UpdateDeployHoldSuccessReleasedScriptFailed{Path: r.Path, LogPath: r.LogPath, Detail: r.Detail}}
	case merge.ReleasePromptNotRun:
		out.Skipped = &zettelv1.UpdateDeployHoldSuccessReleased_PromptNotRun{PromptNotRun: &zettelv1.UpdateDeployHoldSuccessReleasedPromptNotRun{}}
	case merge.ReleaseNoDeployHook:
		out.Skipped = &zettelv1.UpdateDeployHoldSuccessReleased_NoDeployHook{NoDeployHook: &zettelv1.UpdateDeployHoldSuccessReleasedNoDeployHook{Detail: r.Detail}}
	default:
		panic("server: a deploy release names no kind the contract draws")
	}
	return out
}

// RollOutLanding registers the rollout of a running deploy's landing, or
// starts one at once when no deploy is named.
func (s *server) RollOutLanding(
	ctx context.Context,
	req *connect.Request[zettelv1.RollOutLandingRequest],
) (*connect.Response[zettelv1.RollOutLandingResponse], error) {
	const rpc = "RollOutLanding"
	if err := validateRollOutLandingRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.RollOutLandingResponse{}
	registered, err := s.deps.Merge.RollOutLanding(ctx, ids.LeaseID(req.Msg.GetDeploy().GetLedger()))
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	success := &zettelv1.RollOutLandingSuccess{When: &zettelv1.RollOutLandingSuccess_Started{Started: &zettelv1.RollOutLandingSuccessStarted{}}}
	if registered {
		success.When = &zettelv1.RollOutLandingSuccess_Registered{Registered: &zettelv1.RollOutLandingSuccessRegistered{}}
	}
	s.log.Debug(opRollOutLanding, "answered a deploy hook's rollout ask", dlog.Context{"registered": registered})
	resp.Result = &zettelv1.RollOutLandingResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}
