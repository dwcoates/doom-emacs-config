package server

import (
	"context"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

// RunProductionCheck tells one repository's lead to run an
// on-demand check now (endpoint_run_production_check.proto,
// merge.RunProduction). It changes no standing, so no chip is restated.
func (s *server) RunProductionCheck(
	ctx context.Context,
	req *connect.Request[agentreplv1.RunProductionCheckRequest],
) (*connect.Response[agentreplv1.RunProductionCheckResponse], error) {
	const rpc = "RunProductionCheck"
	if err := validateRunProductionCheckRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.RunProductionCheckResponse{}
	lead, err := s.deps.Merge.RunProduction(ctx, *scopeOf(req.Msg.GetRepository()))
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.RunProductionCheckResponse_Success{Success: &agentreplv1.RunProductionCheckSuccess{Lead: s.workspaceRef(string(lead))}}
	return connect.NewResponse(resp), nil
}
