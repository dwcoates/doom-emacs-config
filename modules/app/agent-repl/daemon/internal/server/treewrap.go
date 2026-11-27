package server

import (
	"context"
	"errors"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/wsm"
)

// UpdateTreeWrapColumns sets or clears the column width a workspace's response
// trees wrap to. The verb records and publishes; this validates, resolves the
// workspace, and answers the standing width left or the refusal by its arm. A
// width outside the accepted range answers invalid_columns with the range.
func (s *server) UpdateTreeWrapColumns(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateTreeWrapColumnsRequest],
) (*connect.Response[agentreplv1.UpdateTreeWrapColumnsResponse], error) {
	const rpc = "UpdateTreeWrapColumns"
	if err := validateUpdateTreeWrapColumnsRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UpdateTreeWrapColumnsResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	columns := treeWrapColumnsOf(req.Msg)
	if err := s.deps.Verbs.UpdateTreeWrapColumns(ctx, subject.Record.ID, columns); err != nil {
		var outside *wsm.TreeWrapRangeError
		if errors.As(err, &outside) {
			resp.Result = &agentreplv1.UpdateTreeWrapColumnsResponse_Error{Error: &agentreplv1.UpdateTreeWrapColumnsError{
				Cause: &agentreplv1.UpdateTreeWrapColumnsError_InvalidColumns{InvalidColumns: &agentreplv1.UpdateTreeWrapColumnsInvalidColumns{
					Requested: outside.Requested, Minimum: wsm.MinTreeWrapColumns, Maximum: wsm.MaxTreeWrapColumns,
				}},
			}}
			return connect.NewResponse(resp), nil
		}
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	standing := &agentreplv1.UpdateTreeWrapColumnsSuccess{
		Standing: &agentreplv1.UpdateTreeWrapColumnsSuccess_Auto{Auto: &agentreplv1.UpdateTreeWrapColumnsStandingAuto{}},
	}
	if columns != nil {
		standing.Standing = &agentreplv1.UpdateTreeWrapColumnsSuccess_Columns{
			Columns: &agentreplv1.UpdateTreeWrapColumnsStandingColumns{Columns: *columns},
		}
	}
	resp.Result = &agentreplv1.UpdateTreeWrapColumnsResponse_Success{Success: standing}
	return connect.NewResponse(resp), nil
}

// treeWrapColumnsOf is the width a validated request asks: nil for clear.
func treeWrapColumnsOf(req *agentreplv1.UpdateTreeWrapColumnsRequest) *uint32 {
	if set := req.GetSet(); set != nil {
		columns := set.GetColumns()
		return &columns
	}
	return nil
}
