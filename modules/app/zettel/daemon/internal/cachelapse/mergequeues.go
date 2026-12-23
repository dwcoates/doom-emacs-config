package cachelapse

import (
	"context"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// MergeQueueSink is told of every entry entering or leaving a merge queue
// once it is recorded. The Keeper is the production one.
type MergeQueueSink interface {
	MergeEnteredQueue(ws ids.WorkspaceID)
	MergeLeftQueue(ws ids.WorkspaceID)
}

// ObserveMergeQueues wraps a state client so every entry into a merge queue
// (QueueMerge) and every removal from one (RemoveMergeQueueEntry,
// LeaveQueueDeploying, DropAdmittedMerge) it records is told to SINK, after the write.
// Nothing else about the client changes.
//
// EVERY END OF A MERGE REACHES THE KEEPER. A merge leaves its queue when it
// lands, fails, is taken off, or a restart or a fork failure ends it, and each
// of those writes the removal through this one client; told after the write,
// the keeper reads the queues without the entry. A write that failed recorded
// nothing, so the sink is not told.
func ObserveMergeQueues(db wsm.DB, sink MergeQueueSink) wsm.DB {
	return &mergeQueueObservedDB{DB: db, sink: sink}
}

type mergeQueueObservedDB struct {
	wsm.DB
	sink MergeQueueSink
}

// QueueMerge records the entry, then tells the sink.
func (o *mergeQueueObservedDB) QueueMerge(ctx context.Context, repo wsm.RepoKey, id wsm.WorkspaceID, ledger wsm.LeaseID) (int, error) {
	place, err := o.DB.QueueMerge(ctx, repo, id, ledger)
	if err != nil {
		return place, err
	}
	o.sink.MergeEnteredQueue(id)
	return place, nil
}

// RemoveMergeQueueEntry records the removal, then tells the sink.
func (o *mergeQueueObservedDB) RemoveMergeQueueEntry(ctx context.Context, repo wsm.RepoKey, id wsm.WorkspaceID, cause string) error {
	if err := o.DB.RemoveMergeQueueEntry(ctx, repo, id, cause); err != nil {
		return err
	}
	o.sink.MergeLeftQueue(id)
	return nil
}

// LeaveQueueDeploying records a landing's removal as it records it
// deploying, then tells the sink.
func (o *mergeQueueObservedDB) LeaveQueueDeploying(ctx context.Context, m wsm.DeployingMerge, cause string) (*wsm.DeployingMerge, error) {
	replaced, err := o.DB.LeaveQueueDeploying(ctx, m, cause)
	if err != nil {
		return nil, err
	}
	o.sink.MergeLeftQueue(m.Workspace)
	return replaced, nil
}

// DropAdmittedMerge records the drop, then tells the sink.
func (o *mergeQueueObservedDB) DropAdmittedMerge(ctx context.Context, repo wsm.RepoKey, id wsm.WorkspaceID, lease wsm.LeaseID, cause string) error {
	if err := o.DB.DropAdmittedMerge(ctx, repo, id, lease, cause); err != nil {
		return err
	}
	o.sink.MergeLeftQueue(id)
	return nil
}
