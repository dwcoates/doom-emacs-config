package server

import (
	"context"
	"fmt"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	rmv1 "agentrepl/proto/resourcemanager/v1"

	"agent-repld/internal/dlog"
)

// ReapWorktrees passes the worktree reap through to the Resource Manager.
func (s *server) ReapWorktrees(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReapWorktreesRequest],
) (*connect.Response[agentreplv1.ReapWorktreesResponse], error) {
	resp, err := s.deps.Resources.ReapWorktrees(ctx, reapWorktreesToService(req.Msg))
	if err != nil {
		return nil, connect.NewError(connect.CodeUnavailable, err)
	}
	out, err := reapWorktreesFromService(resp)
	if err != nil {
		s.log.Error(opResources, "the Resource Manager answered a worktree reap the contract does not draw", dlog.Context{"verb": "ReapWorktrees", "cause": err.Error()})
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	return connect.NewResponse(out), nil
}

// reapWorktreesToService translates the request one to one.
func reapWorktreesToService(req *agentreplv1.ReapWorktreesRequest) *rmv1.ReapWorktreesRequest {
	return &rmv1.ReapWorktreesRequest{DryRun: req.GetDryRun(), Force: req.GetForce()}
}

// reapWorktreesFromService translates the service's answer one to one. An
// answer carrying no arm is the service and the daemon out of step, refused.
func reapWorktreesFromService(resp *rmv1.ReapWorktreesResponse) (*agentreplv1.ReapWorktreesResponse, error) {
	switch r := resp.GetResult().(type) {
	case *rmv1.ReapWorktreesResponse_Success:
		in := r.Success
		out := &agentreplv1.ReapWorktreesSuccess{
			DryRun: in.GetDryRun(), Repositories: in.GetRepositories(), Worktrees: in.GetWorktrees(),
			BranchesDeleted: in.GetBranchesDeleted(), Pruned: in.GetPruned(), Failures: in.GetFailures(),
		}
		for _, rm := range in.GetRemoved() {
			out.Removed = append(out.Removed, &agentreplv1.ReapWorktreesRemoval{Path: rm.GetPath(), Reason: agentreplv1.ReapWorktreesReason(rm.GetReason())})
		}
		for _, k := range in.GetKept() {
			out.Kept = append(out.Kept, &agentreplv1.ReapWorktreesKept{Reason: agentreplv1.ReapWorktreesKeepReason(k.GetReason()), Count: k.GetCount()})
		}
		return &agentreplv1.ReapWorktreesResponse{Result: &agentreplv1.ReapWorktreesResponse_Success{Success: out}}, nil
	case *rmv1.ReapWorktreesResponse_Error:
		e := &agentreplv1.ReapWorktreesError{}
		switch c := r.Error.GetCause().(type) {
		case *rmv1.ReapWorktreesError_AlreadyRunning:
			e.Cause = &agentreplv1.ReapWorktreesError_AlreadyRunning{AlreadyRunning: &agentreplv1.ReapWorktreesAlreadyRunning{}}
		case *rmv1.ReapWorktreesError_HeldElsewhere:
			e.Cause = &agentreplv1.ReapWorktreesError_HeldElsewhere{HeldElsewhere: &agentreplv1.ReapWorktreesHeldElsewhere{}}
		case *rmv1.ReapWorktreesError_Failed:
			e.Cause = &agentreplv1.ReapWorktreesError_Failed{Failed: &agentreplv1.ReapWorktreesFailed{Detail: c.Failed.GetDetail()}}
		default:
			return nil, fmt.Errorf("a worktree reap error with no cause: %v", r.Error)
		}
		return &agentreplv1.ReapWorktreesResponse{Result: &agentreplv1.ReapWorktreesResponse_Error{Error: e}}, nil
	}
	return nil, fmt.Errorf("a worktree reap answer with no result: %v", resp)
}
