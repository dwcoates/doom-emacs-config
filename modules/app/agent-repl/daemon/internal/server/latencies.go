package server

import (
	"context"
	"errors"
	"fmt"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/restarttiming"
	"agent-repld/internal/runtimemetrics"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

// LatencyRecorder is where ReportLatencies records what it accepts: the
// daemon's metrics surface (runtimemetrics.Surface), whose off value records
// nothing and says so.
type LatencyRecorder interface {
	// Enabled reports whether anything is recorded.
	Enabled() bool
	// ObserveLatency records one validated latency for ws.
	ObserveLatency(ws ids.WorkspaceID, kind runtimemetrics.LatencyKind, seconds float64)
	// ObserveEditorLatency records one validated editor-wide latency.
	ObserveEditorLatency(kind runtimemetrics.LatencyKind, seconds float64)
	// ObserveEditorStall records one validated editor stall by its culprit.
	ObserveEditorStall(kind runtimemetrics.LatencyKind, culprit runtimemetrics.StallCulprit, seconds float64)
	// ObserveEditorMemory records one validated window of the editor's
	// collections and allocation.
	ObserveEditorMemory(m runtimemetrics.EditorMemory)
	// The editor's startup milestones are recorded as restarts.
	restarttiming.Recorder
}

// ReportLatencies records a client's finished interaction latencies, and the
// editor's startup milestones, editor-wide latencies, attributed stalls and memory windows, in the always-on metrics
// (endpoint_report_latencies.proto).
//
// THE BATCH IS ALL OR NOTHING ON A DEFECT, PER WORKSPACE ON A SCHEDULE. A
// malformed latency is InvalidArgument and a ref whose dir disagrees with the
// registry refuses the whole batch, because either is a client defect and a
// half-recorded batch would hide it. A workspace the registry no longer holds
// is an ordinary schedule (it closed while the report was in flight): its
// latencies are dropped and counted, the rest recorded.
func (s *server) ReportLatencies(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReportLatenciesRequest],
) (*connect.Response[agentreplv1.ReportLatenciesResponse], error) {
	const rpc = "ReportLatencies"
	kinds := make([]runtimemetrics.LatencyKind, len(req.Msg.GetLatencies()))
	for i, l := range req.Msg.GetLatencies() {
		field := fmt.Sprintf("latencies[%d]", i)
		if err := validateWorkspaceRef(field+".workspace", l.GetWorkspace()); err != nil {
			return nil, err
		}
		kind, err := runtimemetrics.ValidateReportedLatency(l)
		if err != nil {
			return nil, invalid(field, err.Error())
		}
		kinds[i] = kind
	}
	startups := make([]restarttiming.Observation, len(req.Msg.GetEditorStartup()))
	for i, m := range req.Msg.GetEditorStartup() {
		o, err := runtimemetrics.ValidateEditorStartup(m)
		if err != nil {
			return nil, invalid(fmt.Sprintf("editor_startup[%d]", i), err.Error())
		}
		startups[i] = o
	}
	editorKinds := make([]runtimemetrics.LatencyKind, len(req.Msg.GetEditorLatencies()))
	for i, l := range req.Msg.GetEditorLatencies() {
		kind, err := runtimemetrics.ValidateEditorLatency(l)
		if err != nil {
			return nil, invalid(fmt.Sprintf("editor_latencies[%d]", i), err.Error())
		}
		editorKinds[i] = kind
	}
	stallKinds := make([]runtimemetrics.LatencyKind, len(req.Msg.GetEditorStalls()))
	stallCulprits := make([]runtimemetrics.StallCulprit, len(req.Msg.GetEditorStalls()))
	for i, st := range req.Msg.GetEditorStalls() {
		kind, culprit, err := runtimemetrics.ValidateEditorStall(st)
		if err != nil {
			return nil, invalid(fmt.Sprintf("editor_stalls[%d]", i), err.Error())
		}
		stallKinds[i], stallCulprits[i] = kind, culprit
	}
	memory := make([]runtimemetrics.EditorMemory, len(req.Msg.GetEditorMemory()))
	for i, m := range req.Msg.GetEditorMemory() {
		window, err := runtimemetrics.ValidateEditorMemory(m)
		if err != nil {
			return nil, invalid(fmt.Sprintf("editor_memory[%d]", i), err.Error())
		}
		memory[i] = window
	}
	resp := &agentreplv1.ReportLatenciesResponse{}
	if !s.deps.Latencies.Enabled() {
		resp.Result = &agentreplv1.ReportLatenciesResponse_Success{Success: &agentreplv1.ReportLatenciesSuccess{
			Outcome: &agentreplv1.ReportLatenciesSuccess_MetricsOff{MetricsOff: &agentreplv1.ReportLatenciesMetricsOff{}},
		}}
		return connect.NewResponse(resp), nil
	}

	known := map[ids.WorkspaceID]bool{}
	for _, l := range req.Msg.GetLatencies() {
		id := ids.WorkspaceID(l.GetWorkspace().GetId())
		if _, decided := known[id]; decided {
			continue
		}
		record, ended, err := s.registryHead(ctx, id)
		switch {
		case ended:
			s.log.Info(rpc, "refused a request that arrived while the daemon was shutting down", dlog.Context{"workspace": string(id)})
			return nil, connect.NewError(connect.CodeUnavailable, fmt.Errorf("%s: workspace %q: %w", rpc, id, errServingEnded))
		case errors.Is(err, wsm.ErrNotFound):
			known[id] = false
			continue
		case err != nil:
			return nil, fail(s.log, rpc, fmt.Errorf("read workspace %q: %w", id, err))
		}
		if dir := l.GetWorkspace().GetDir(); dir != "" && dir != record.Dir {
			if cerr := s.refuse(s.log, rpc, resp, s.fill(refusal{
				Arm:    workspace.ArmWorkspaceRefMismatch,
				Reason: fmt.Sprintf("the ref for workspace %q names dir %q; the registry holds %q", id, dir, record.Dir),
				Fields: map[string]any{"workspace_id": string(id), "reported_dir": dir, "registry_dir": record.Dir},
			})); cerr != nil {
				return nil, cerr
			}
			return connect.NewResponse(resp), nil
		}
		known[id] = true
	}

	var recorded, dropped uint32
	for i, l := range req.Msg.GetLatencies() {
		id := ids.WorkspaceID(l.GetWorkspace().GetId())
		if !known[id] {
			dropped++
			continue
		}
		s.deps.Latencies.ObserveLatency(id, kinds[i], l.GetSeconds())
		recorded++
	}
	// A MILESTONE NAMES NO WORKSPACE, so none is ever dropped.
	for _, o := range startups {
		s.deps.Latencies.ObserveRestart(o)
	}
	if len(startups) > 0 {
		s.log.Info(rpc, "recorded the editor's startup milestones", dlog.Context{"milestones": len(startups)})
	}
	// AN EDITOR LATENCY NAMES NO WORKSPACE either, so none is ever dropped.
	for i, l := range req.Msg.GetEditorLatencies() {
		s.deps.Latencies.ObserveEditorLatency(editorKinds[i], l.GetSeconds())
	}
	for i, st := range req.Msg.GetEditorStalls() {
		s.deps.Latencies.ObserveEditorStall(stallKinds[i], stallCulprits[i], st.GetSeconds())
	}
	for _, window := range memory {
		s.deps.Latencies.ObserveEditorMemory(window)
	}
	success := &agentreplv1.ReportLatenciesSuccess{}
	if dropped == 0 {
		success.Outcome = &agentreplv1.ReportLatenciesSuccess_Recorded{Recorded: &agentreplv1.ReportLatenciesRecorded{Recorded: recorded}}
	} else {
		s.log.Debug(rpc, "dropped latencies of workspaces the registry no longer holds", dlog.Context{"recorded": recorded, "dropped": dropped})
		success.Outcome = &agentreplv1.ReportLatenciesSuccess_PartlyRecorded{PartlyRecorded: &agentreplv1.ReportLatenciesPartlyRecorded{
			Recorded: recorded, DroppedUnknownWorkspace: dropped,
		}}
	}
	resp.Result = &agentreplv1.ReportLatenciesResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}
