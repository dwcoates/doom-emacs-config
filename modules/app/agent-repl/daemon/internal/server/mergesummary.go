package server

import (
	"context"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/merge"
	"agent-repld/internal/queuesummary"
)

// GetMergeQueueSummary answers the merge queue's state as plain text
// (queuesummary composes it): the queue facts of the scoped repositories, each
// repository's landings in the window, and the metrics store's timings.
//
// THE METRICS STORE IS READ ONCE FOR THE WHOLE SUMMARY and a failed read is
// told in the text itself, at ERROR in the log: the store's figures are not
// labeled by repository, and an owner reading a phone is better served by the
// queue's own facts and a line that says the figures are missing than by a
// refusal that hides the queue.
func (s *server) GetMergeQueueSummary(
	ctx context.Context,
	req *connect.Request[agentreplv1.GetMergeQueueSummaryRequest],
) (*connect.Response[agentreplv1.GetMergeQueueSummaryResponse], error) {
	const rpc = "GetMergeQueueSummary"
	const op = "daemon.server.merge_queue_summary"
	if err := validateGetMergeQueueSummaryRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.GetMergeQueueSummaryResponse{}
	window := time.Duration(req.Msg.GetWindowMs()) * time.Millisecond
	until := s.now()
	since := until.Add(-window)
	scope := scopeOf(req.Msg.GetRepository())
	facts, err := s.deps.Merge.Summary(ctx, scope)
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	in := queuesummary.Input{Now: until, Window: window, Scoped: scope != nil}
	for _, f := range facts {
		landings, err := s.deps.Merge.Landings(ctx, merge.RepositoryScope{ID: f.Status.Repository.ID}, since, until)
		if err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		in.Queues = append(in.Queues, queuesummary.Queue{Facts: f, Landings: landings})
	}
	in.Timings, in.TimingsErr = queuesummary.ReadTimings(ctx, s.deps.Metrics, window)
	if in.TimingsErr != nil {
		s.log.Error(op, "could not read the metrics store's figures for the merge queue summary; the text says so", dlog.WithCause(dlog.Context{
			"window": window.String(), "scoped": scope != nil, "queues": len(in.Queues)}, in.TimingsErr))
	}
	text := queuesummary.Render(in)
	s.log.Debug(op, "answered the merge queue summary", dlog.Context{"queues": len(in.Queues), "window": window.String(), "bytes": len(text)})
	resp.Result = &agentreplv1.GetMergeQueueSummaryResponse_Success{Success: &agentreplv1.GetMergeQueueSummarySuccess{Text: text}}
	return connect.NewResponse(resp), nil
}

// validateGetMergeQueueSummaryRequest is GetMergeQueueSummaryRequest's base
// function.
func validateGetMergeQueueSummaryRequest(req *agentreplv1.GetMergeQueueSummaryRequest) *connect.Error {
	switch scope := req.GetScope().(type) {
	case *agentreplv1.GetMergeQueueSummaryRequest_Repository:
		if err := validateRepositoryRef("repository", scope.Repository); err != nil {
			return err
		}
	case *agentreplv1.GetMergeQueueSummaryRequest_All:
	default:
		return invalid("scope", "name one repository or all of them")
	}
	if req.GetWindowMs() <= 0 {
		return invalid("window_ms", "name a positive history window")
	}
	return nil
}
