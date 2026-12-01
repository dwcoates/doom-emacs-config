package server

import (
	"context"
	"fmt"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	rmv1 "agentrepl/proto/resourcemanager/v1"

	"agent-repld/internal/dlog"
)

// Resources is the Resource Manager service the storage prune and the
// worktree reap pass through (internal/resourcesclient.Client). THE DAEMON
// HOLDS NO SWEEP LOGIC: each request and answer is translated one to one
// between agentrepl.v1 and the service's own resourcemanager.v1. An error is a
// service the call could not reach, already recorded by the client.
type Resources interface {
	PruneStorage(ctx context.Context, req *rmv1.PruneStorageRequest) (*rmv1.PruneStorageResponse, error)
	ReapWorktrees(ctx context.Context, req *rmv1.ReapWorktreesRequest) (*rmv1.ReapWorktreesResponse, error)
}

// opResources is the operation of a passthrough's own records.
const opResources = "daemon.server.resources"

// PruneStorage passes the storage prune through to the Resource Manager.
func (s *server) PruneStorage(
	ctx context.Context,
	req *connect.Request[agentreplv1.PruneStorageRequest],
) (*connect.Response[agentreplv1.PruneStorageResponse], error) {
	resp, err := s.deps.Resources.PruneStorage(ctx, pruneStorageToService(req.Msg))
	if err != nil {
		return nil, connect.NewError(connect.CodeUnavailable, err)
	}
	out, err := pruneStorageFromService(resp)
	if err != nil {
		s.log.Error(opResources, "the Resource Manager answered a storage prune the contract does not draw", dlog.Context{"verb": "PruneStorage", "cause": err.Error()})
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	return connect.NewResponse(out), nil
}

// pruneStorageToService translates the request one to one.
func pruneStorageToService(req *agentreplv1.PruneStorageRequest) *rmv1.PruneStorageRequest {
	return &rmv1.PruneStorageRequest{DryRun: req.GetDryRun()}
}

// pruneStorageFromService translates the service's answer one to one. An
// answer carrying no arm is the service and the daemon out of step, refused.
func pruneStorageFromService(resp *rmv1.PruneStorageResponse) (*agentreplv1.PruneStorageResponse, error) {
	switch r := resp.GetResult().(type) {
	case *rmv1.PruneStorageResponse_Success:
		in := r.Success
		out := &agentreplv1.PruneStorageSuccess{DryRun: in.GetDryRun(), Bytes: in.GetBytes(), Failures: in.GetFailures()}
		for _, rm := range in.GetRemoved() {
			out.Removed = append(out.Removed, &agentreplv1.PruneStorageRemoval{Path: rm.GetPath(), Reason: agentreplv1.PruneStorageReason(rm.GetReason()), Bytes: rm.GetBytes(), Entries: rm.GetEntries()})
		}
		for _, k := range in.GetKept() {
			out.Kept = append(out.Kept, &agentreplv1.PruneStorageKept{Reason: agentreplv1.PruneStorageKeepReason(k.GetReason()), Count: k.GetCount()})
		}
		for _, m := range in.GetMeasured() {
			out.Measured = append(out.Measured, &agentreplv1.PruneStorageMeasured{Name: m.GetName(), Dir: m.GetDir(), Bytes: m.GetBytes(), Bound: m.GetBound()})
		}
		return &agentreplv1.PruneStorageResponse{Result: &agentreplv1.PruneStorageResponse_Success{Success: out}}, nil
	case *rmv1.PruneStorageResponse_Error:
		e := &agentreplv1.PruneStorageError{}
		switch c := r.Error.GetCause().(type) {
		case *rmv1.PruneStorageError_AlreadyRunning:
			e.Cause = &agentreplv1.PruneStorageError_AlreadyRunning{AlreadyRunning: &agentreplv1.PruneStorageAlreadyRunning{}}
		case *rmv1.PruneStorageError_HeldElsewhere:
			e.Cause = &agentreplv1.PruneStorageError_HeldElsewhere{HeldElsewhere: &agentreplv1.PruneStorageHeldElsewhere{}}
		case *rmv1.PruneStorageError_Failed:
			e.Cause = &agentreplv1.PruneStorageError_Failed{Failed: &agentreplv1.PruneStorageFailed{Detail: c.Failed.GetDetail()}}
		default:
			return nil, fmt.Errorf("a storage prune error with no cause: %v", r.Error)
		}
		return &agentreplv1.PruneStorageResponse{Result: &agentreplv1.PruneStorageResponse_Error{Error: e}}, nil
	}
	return nil, fmt.Errorf("a storage prune answer with no result: %v", resp)
}
