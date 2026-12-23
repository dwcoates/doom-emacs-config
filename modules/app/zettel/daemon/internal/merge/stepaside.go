package merge

import (
	"context"
	"errors"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// This file is A WAITING MERGE STEPPING ASIDE FOR AN IMPERATIVE PROMPT (owner
// request, 2026-11-30). A prompt that asks a workspace for work while the
// workspace's own-branch merge waits in line would otherwise race the queue:
// the merge reaches the head, displaces the turn doing the work, and lands a
// branch the work has not reached. So the prompt takes the merge off its
// queue (CausePromptStepAside, kept off the queue as a request, never
// ended), the workspace does the work itself, and the workspace's turn end
// puts the same request back in line (StepAsideTurnEnded).
//
// THE RECORD IS THE MARK. The merge is owed back in line exactly while its
// request stands off its queue for CausePromptStepAside, a durable fact in
// off_queue_merges, so no in-memory owing can be lost by a restart or
// disagree with the store.

// StandsWaiting implements Orchestrator.
func (o *orchestrator) StandsWaiting(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	const op = "daemon.merge.stands_waiting"
	repo, err := o.queueOf(ctx, ws)
	if err != nil {
		// A REFUSAL IS THE ORDINARY ANSWER: the workspace has no merge in line.
		if _, refused := Refused(err); refused {
			return false, nil
		}
		o.log(ctx, ws).Error(op, "could not tell whether the workspace's merge waits in line", dlog.Context{"workspace": string(ws), "error": err.Error()})
		return false, err
	}
	entry, err := o.entryOf(ctx, repo, ws)
	if errors.Is(err, errNoQueueEntry) {
		return false, nil
	}
	if err != nil {
		o.log(ctx, ws).Error(op, "could not read the queue entry of the workspace's merge", dlog.Context{"workspace": string(ws), "repo": string(repo), "error": err.Error()})
		return false, err
	}
	return entry.State == wsm.MergeQueued && entry.Source.ParksWhileQueued(), nil
}

// StepAsideForPrompt implements Orchestrator. The merge leaves through the
// queue's one drop (dropQueued), which refuses a merge admitted in the
// instant between the read and the drop, so a step aside can never abandon a
// merge that runs.
func (o *orchestrator) StepAsideForPrompt(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	const op = "daemon.merge.step_aside"
	waiting, err := o.StandsWaiting(ctx, ws)
	if err != nil || !waiting {
		return false, err
	}
	if err := o.dropQueued(ctx, ws, CausePromptStepAside); err != nil {
		// takeOffQueue and dropQueued record their own failures.
		return false, err
	}
	o.log(ctx, ws).Info(op, "the waiting merge stepped off its queue for an imperative prompt; its workspace's turn end puts it back in line", dlog.Context{"workspace": string(ws)})
	return true, nil
}

// RequeueSteppedAside implements Orchestrator.
func (o *orchestrator) RequeueSteppedAside(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	const op = "daemon.merge.requeue_stepped_aside"
	rec, found, err := o.deps.DB.OffQueueMergeOf(ctx, ws)
	if err != nil {
		o.log(ctx, ws).Error(op, "could not read the workspace's request off its queue", dlog.Context{"workspace": string(ws), "error": err.Error()})
		return false, err
	}
	if !found || rec.Cause != string(CausePromptStepAside) {
		return false, nil
	}
	// Requeue records its own refusals and failures.
	if _, err := o.Requeue(ctx, Requeue{Workspace: ws}); err != nil {
		return false, err
	}
	o.log(ctx, ws).Info(op, "the merge that stepped aside for a prompt is back in line", dlog.Context{"workspace": string(ws)})
	return true, nil
}

// StepAsideTurnEnded implements Orchestrator. A workspace still holding a
// prompt to deliver is not done: the turn that prompt becomes ends the wait.
func (o *orchestrator) StepAsideTurnEnded(ctx context.Context, ws ids.WorkspaceID) {
	const op = "daemon.merge.step_aside_turn_ended"
	rec, found, err := o.deps.DB.OffQueueMergeOf(ctx, ws)
	if err != nil {
		o.log(ctx, ws).Error(op, "could not read the workspace's request off its queue after its turn ended", dlog.Context{"workspace": string(ws), "error": err.Error()})
		return
	}
	if !found || rec.Cause != string(CausePromptStepAside) {
		return
	}
	held, err := o.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		o.log(ctx, ws).Error(op, "could not read the prompts the workspace still holds; the merge stays off its queue", dlog.Context{"workspace": string(ws), "error": err.Error()})
		return
	}
	if len(held) > 0 {
		o.log(ctx, ws).Debug(op, "the workspace still holds prompts; the merge stays off its queue", dlog.Context{"workspace": string(ws), "held": len(held)})
		return
	}
	// A failure is recorded by RequeueSteppedAside, and the request stands
	// off its queue for the user to requeue.
	_, _ = o.RequeueSteppedAside(ctx, ws)
}
