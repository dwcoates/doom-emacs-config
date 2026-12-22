package server

import (
	"context"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"
)

// RunProductionCheck tells one repository's lead to run an
// on-demand check now (endpoint_run_production_check.proto,
// merge.RunProduction). It changes no standing, so no chip is restated.
func (s *server) RunProductionCheck(
	ctx context.Context,
	req *connect.Request[zettelv1.RunProductionCheckRequest],
) (*connect.Response[zettelv1.RunProductionCheckResponse], error) {
	const rpc = "RunProductionCheck"
	if err := validateRunProductionCheckRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.RunProductionCheckResponse{}
	lead, err := s.deps.Merge.RunProduction(ctx, *scopeOf(req.Msg.GetRepository()))
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	resp.Result = &zettelv1.RunProductionCheckResponse_Success{Success: &zettelv1.RunProductionCheckSuccess{Lead: s.workspaceRef(string(lead))}}
	return connect.NewResponse(resp), nil
}
