package server

import (
	"context"
	"errors"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/wsm"
)

// UpdateTreeWrapColumns sets or clears the column width a workspace's response
// trees wrap to. The verb records and publishes; this validates, resolves the
// workspace, and answers the standing width left or the refusal by its arm. A
// width outside the accepted range answers invalid_columns with the range.
func (s *server) UpdateTreeWrapColumns(
	ctx context.Context,
	req *connect.Request[zettelv1.UpdateTreeWrapColumnsRequest],
) (*connect.Response[zettelv1.UpdateTreeWrapColumnsResponse], error) {
	const rpc = "UpdateTreeWrapColumns"
	if err := validateUpdateTreeWrapColumnsRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.UpdateTreeWrapColumnsResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	columns := treeWrapColumnsOf(req.Msg)
	if err := s.deps.Verbs.UpdateTreeWrapColumns(ctx, subject.Record.ID, columns); err != nil {
		var outside *wsm.TreeWrapRangeError
		if errors.As(err, &outside) {
			resp.Result = &zettelv1.UpdateTreeWrapColumnsResponse_Error{Error: &zettelv1.UpdateTreeWrapColumnsError{
				Cause: &zettelv1.UpdateTreeWrapColumnsError_InvalidColumns{InvalidColumns: &zettelv1.UpdateTreeWrapColumnsInvalidColumns{
					Requested: outside.Requested, Minimum: wsm.MinTreeWrapColumns, Maximum: wsm.MaxTreeWrapColumns,
				}},
			}}
			return connect.NewResponse(resp), nil
		}
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	standing := &zettelv1.UpdateTreeWrapColumnsSuccess{
		Standing: &zettelv1.UpdateTreeWrapColumnsSuccess_Auto{Auto: &zettelv1.UpdateTreeWrapColumnsStandingAuto{}},
	}
	if columns != nil {
		standing.Standing = &zettelv1.UpdateTreeWrapColumnsSuccess_Columns{
			Columns: &zettelv1.UpdateTreeWrapColumnsStandingColumns{Columns: *columns},
		}
	}
	resp.Result = &zettelv1.UpdateTreeWrapColumnsResponse_Success{Success: standing}
	return connect.NewResponse(resp), nil
}

// treeWrapColumnsOf is the width a validated request asks: nil for clear.
func treeWrapColumnsOf(req *zettelv1.UpdateTreeWrapColumnsRequest) *uint32 {
	if set := req.GetSet(); set != nil {
		columns := set.GetColumns()
		return &columns
	}
	return nil
}
