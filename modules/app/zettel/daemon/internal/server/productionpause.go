package server

import (
	"context"

	"connectrpc.com/connect"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/merge"
)

// UpdateProductionPause pauses or resumes one repository's production checks,
// then restates the repository's production-checks chip on each of its open
// workspaces. The chip is restated after any change that was not refused, so
// a pause that stood despite a failed interrupt is still drawn paused.
func (s *server) UpdateProductionPause(
	ctx context.Context,
	req *connect.Request[zettelv1.UpdateProductionPauseRequest],
) (*connect.Response[zettelv1.UpdateProductionPauseResponse], error) {
	const rpc = "UpdateProductionPause"
	if err := validateUpdateProductionPauseRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.UpdateProductionPauseResponse{}
	scope := *scopeOf(req.Msg.GetRepository())
	var (
		success *zettelv1.UpdateProductionPauseSuccess
		err     error
	)
	if req.Msg.GetPause() != nil {
		var paused merge.ProductionPaused
		paused, err = s.deps.Merge.PauseProduction(ctx, scope)
		success = &zettelv1.UpdateProductionPauseSuccess{Applied: &zettelv1.UpdateProductionPauseSuccess_Paused{Paused: pausedOf(paused)}}
	} else {
		err = s.deps.Merge.ResumeProduction(ctx, scope)
		success = &zettelv1.UpdateProductionPauseSuccess{Applied: &zettelv1.UpdateProductionPauseSuccess_Resumed{Resumed: &zettelv1.UpdateProductionPauseSuccessResumed{}}}
	}
	if _, refused := merge.Refused(err); !refused {
		// The verbs record a restate that fails; the change itself stands.
		_ = s.deps.Verbs.RestateProductionChecks(ctx, scope)
	}
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	resp.Result = &zettelv1.UpdateProductionPauseResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// pausedOf renders what a pause stopped.
func pausedOf(p merge.ProductionPaused) *zettelv1.UpdateProductionPauseSuccessPaused {
	out := &zettelv1.UpdateProductionPauseSuccessPaused{DroppedSpans: uint32(p.Dropped)}
	if p.Interrupted != "" {
		out.Interrupted = &workspacev1.WorkspaceRef{Id: string(p.Interrupted)}
	}
	return out
}
