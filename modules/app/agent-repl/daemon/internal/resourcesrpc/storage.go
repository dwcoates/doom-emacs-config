package resourcesrpc

import (
	"cmp"
	"context"
	"errors"
	"slices"

	"connectrpc.com/connect"

	rmv1 "agentrepl/proto/resourcemanager/v1"

	"agent-repld/internal/storagesweep"
)

// StorageSweep is the storage sweep PruneStorage runs (internal/storagesweep).
type StorageSweep interface {
	// Sweep runs one sweep, or with dryRun judges one; it refuses with
	// storagesweep.ErrSweepRunning or storagesweep.ErrHeldElsewhere, and any
	// other error ended the sweep early, already recorded at ERROR.
	Sweep(ctx context.Context, dryRun bool) (storagesweep.Report, error)
}

// PruneStorage runs the storage sweep now, or judges one without deleting.
func (s *Server) PruneStorage(
	ctx context.Context,
	req *connect.Request[rmv1.PruneStorageRequest],
) (*connect.Response[rmv1.PruneStorageResponse], error) {
	report, err := s.deps.Storage.Sweep(ctx, req.Msg.GetDryRun())
	resp := &rmv1.PruneStorageResponse{}
	switch {
	case errors.Is(err, storagesweep.ErrSweepRunning):
		resp.Result = pruneStorageError(&rmv1.PruneStorageError{Cause: &rmv1.PruneStorageError_AlreadyRunning{AlreadyRunning: &rmv1.PruneStorageAlreadyRunning{}}})
	case errors.Is(err, storagesweep.ErrHeldElsewhere):
		resp.Result = pruneStorageError(&rmv1.PruneStorageError{Cause: &rmv1.PruneStorageError_HeldElsewhere{HeldElsewhere: &rmv1.PruneStorageHeldElsewhere{}}})
	case err != nil:
		resp.Result = pruneStorageError(&rmv1.PruneStorageError{Cause: &rmv1.PruneStorageError_Failed{Failed: &rmv1.PruneStorageFailed{Detail: err.Error()}}})
	default:
		resp.Result = &rmv1.PruneStorageResponse_Success{Success: pruneStorageSuccess(report)}
	}
	return connect.NewResponse(resp), nil
}

// pruneStorageError is an error arm.
func pruneStorageError(e *rmv1.PruneStorageError) *rmv1.PruneStorageResponse_Error {
	return &rmv1.PruneStorageResponse_Error{Error: e}
}

// pruneStorageSuccess renders a sweep's report. The kept counts are ordered
// by the contract's reason order, so the answer reads the same however the
// map iterates.
func pruneStorageSuccess(r storagesweep.Report) *rmv1.PruneStorageSuccess {
	out := &rmv1.PruneStorageSuccess{DryRun: r.DryRun, Bytes: uint64(r.Bytes()), Failures: uint32(r.Failures)}
	for _, rm := range r.Removed {
		out.Removed = append(out.Removed, &rmv1.PruneStorageRemoval{Path: rm.Path, Reason: pruneStorageReason(rm.Reason), Bytes: uint64(rm.Bytes), Entries: uint32(rm.Entries)})
	}
	for reason, n := range r.Kept {
		out.Kept = append(out.Kept, &rmv1.PruneStorageKept{Reason: pruneStorageKeepReason(reason), Count: uint32(n)})
	}
	slices.SortFunc(out.Kept, func(a, b *rmv1.PruneStorageKept) int { return cmp.Compare(a.Reason, b.Reason) })
	for _, m := range r.Measured {
		out.Measured = append(out.Measured, &rmv1.PruneStorageMeasured{Name: m.Name, Dir: m.Dir, Bytes: uint64(m.Bytes), Bound: uint64(m.Bound)})
	}
	return out
}

// pruneStorageReason is a deletion reason's wire value.
func pruneStorageReason(r storagesweep.Reason) rmv1.PruneStorageReason {
	switch r {
	case storagesweep.ReasonNoWorkspace:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_NO_WORKSPACE
	case storagesweep.ReasonLanded:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_LANDED
	case storagesweep.ReasonClosedBackups:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_CLOSED_BACKUPS
	case storagesweep.ReasonAged:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_AGED
	case storagesweep.ReasonOverBound:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_OVER_BOUND
	case storagesweep.ReasonUntouchedLogs:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_UNTOUCHED_LOGS
	case storagesweep.ReasonUnusedBuildCache:
		return rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_UNUSED_BUILD_CACHE
	}
	panic("resourcesrpc: a storage sweep deleted for a reason the contract does not draw: " + string(r))
}

// pruneStorageKeepReason is a keep reason's wire value.
func pruneStorageKeepReason(r storagesweep.KeepReason) rmv1.PruneStorageKeepReason {
	switch r {
	case storagesweep.KeepOpenWorkspace:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_OPEN_WORKSPACE
	case storagesweep.KeepRecentlyClosed:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_RECENTLY_CLOSED
	case storagesweep.KeepNotADirectory:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_NOT_A_DIRECTORY
	case storagesweep.KeepNoBackups:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_NO_BACKUPS
	case storagesweep.KeepYoung:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_YOUNG
	case storagesweep.KeepKeptByDirectory:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_KEPT_BY_DIRECTORY
	case storagesweep.KeepRecentlyTouched:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_RECENTLY_TOUCHED
	case storagesweep.KeepHeldLogs:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_HELD_LOGS
	case storagesweep.KeepRecentlyUsedBuildCache:
		return rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_RECENTLY_USED_BUILD_CACHE
	}
	panic("resourcesrpc: a storage sweep kept an entry for a reason the contract does not draw: " + string(r))
}
