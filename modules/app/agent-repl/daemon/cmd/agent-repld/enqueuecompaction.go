package main

import (
	"context"
	"fmt"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/ids"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/wsm"
)

// enqueuePrompts carries the merge orchestrator's enqueue compaction to the
// prompt handler, which is built after the orchestrator.
type enqueuePrompts struct {
	lateBound[prompthandler.Submitter]
	// awaitTurnEnd waits for the compaction's turn (workspace.Fleet.AwaitTurnEnd).
	awaitTurnEnd func(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (wsm.TurnClose, error)
}

// compactForQueue submits the `/compact` a workspace's merge enters the queue
// behind and answers how its turn closed once it has ended
// (merge.Deps.CompactForQueue). An error is a compaction that could not be
// submitted or waited for; one asked for before the handler is bound is a
// wiring defect, answered as an error.
func (p *enqueuePrompts) compactForQueue(ctx context.Context, ws ids.WorkspaceID, instructions string) (wsm.TurnClose, error) {
	prompts, ok := p.load()
	if !ok {
		return 0, fmt.Errorf("agent-repld: a merge's enqueue compaction was asked for before the prompt handler existed")
	}
	outcome, err := prompthandler.SubmitCompaction(ctx, prompts, ws, instructions,
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_ENQUEUE_COMPACTION, prompthandler.MintKey, "merge-enqueue-compaction")
	if err != nil {
		return 0, err
	}
	if outcome.Turn == "" {
		return 0, fmt.Errorf("agent-repld: the enqueue compaction of %s answered no turn", ws)
	}
	closed, err := p.awaitTurnEnd(ctx, ws, outcome.Turn)
	if err != nil {
		return 0, fmt.Errorf("agent-repld: wait for the enqueue compaction %s of %s: %w", outcome.Turn, ws, err)
	}
	return closed, nil
}

// restoreModel is the workspace verbs' queued switch back to a recorded model,
// for the merge orchestrator, which is built before the verbs.
func (f *verbsForwarder) restoreModel(ctx context.Context, ws ids.WorkspaceID, model string) error {
	verbs, err := f.bound("a merge restored a workspace's model")
	if err != nil {
		return err
	}
	return verbs.RestoreModel(ctx, ws, model)
}

// applyModel is the workspace verbs' model switch answered once applied, for
// the merge orchestrator, which is built before the verbs.
func (f *verbsForwarder) applyModel(ctx context.Context, ws ids.WorkspaceID, model string) error {
	verbs, err := f.bound("a merge applied a workspace's model")
	if err != nil {
		return err
	}
	return verbs.ApplyModel(ctx, ws, model)
}
