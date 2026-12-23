package merge

import (
	"context"
	"errors"
	"fmt"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// A WORKSPACE ENTERS THE MERGE QUEUE COMPACTED, ON SONNET (owner ruling,
// 2026-11-26). Once a finish's finish stage has run, and before its merge
// takes its place in line, the daemon compacts the workspace's conversation
// for remediation (conversation.v1.PromptOrigin.
// PROMPT_ORIGIN_MERGE_ENQUEUE_COMPACTION) and switches its session to the
// latest Sonnet. Every keep-alive while the merge waits, and every turn the
// queue hands the workspace (a failing test gate, a conflict), then reads a
// small Sonnet context. A merge that ends without landing hands the
// workspace back on the model it ran before, with no second compaction.
//
// THE ORDER IS STRUCTURAL: the compaction ends, then the session switches to
// Sonnet, then the merge is put in line. The compaction has ended before the
// switch is asked for (Deps.CompactForQueue answers only then), so nothing
// the queue sends can reach the uncompacted conversation. The switch is
// applied before the merge is put in line (Deps.ApplyModel answers only once
// the session runs on Sonnet, waiting out any work held ahead of it), so no
// keep-alive while the merge waits, and no turn the queue hands the
// workspace, runs on the model it is leaving. It used to be answered once
// merely queued: a switch held behind work ahead of it let the merge go in
// line first, and the merge's hold then kept the switch from the session
// until the merge was evicted or began rebasing (2026-11-30). The restore is
// a set-model act on the workspace's prompt queue too, delivered ahead of
// every prompt queued after it (workspace.verbs.RestoreModel), so the handback
// runs on the model restored.
//
// A TEST REPAIR RUNS ON OPUS (owner ruling, 2026-12-19): the turn that repairs
// failing tests is handed over only after the session switched to Opus and
// was compacted there (intoRemediationModel), and the session returns to
// Sonnet once the repair ended (backToEnqueueModel). A conflict repair stays
// on Sonnet.
//
// A merge that lands directly (a deploy remediation's, FinishRemediation)
// never passes through here: the merge queue lead keeps its own model.

// BriefEnqueueCompaction is the instructions of the compaction a workspace's
// merge enters the queue behind: what the summary must keep for the
// remediation turns the queue may hand the workspace.
const BriefEnqueueCompaction = "merge-enqueue-compaction"

// EnqueueModel is the model a workspace's session runs on while its merge is
// in the queue. `sonnet` is the family alias the served catalog carries, so
// it names the latest Sonnet without pinning a version.
const EnqueueModel = "sonnet"

// RemediationModel is the model a workspace's session runs on while it
// repairs its merge's failing tests (owner ruling, 2026-12-19). `opus` is the
// family alias the served catalog carries, so it names the latest Opus. A
// conflict repair stays on EnqueueModel.
const RemediationModel = "opus"

const opEnqueueCompaction = "daemon.merge.enqueue_compaction"

// compactForQueue compacts WS's conversation for remediation and switches its
// session to EnqueueModel, answering once the session runs on it, recording the model it ran on first so a merge that
// ends without landing restores it (restoreModel). The request is not put in
// line unless both succeed: a merge never enters the queue on the context it
// was meant to leave behind.
//
// A COMPACTION THAT ENDED WITHOUT COMPLETING IS AN OUTCOME, NOT AN ERROR: the
// user stopped it, or the vendor failed it. It is answered as the deploy's
// one-line FAILURE, which withdraws the request and hands the workspace back
// (withdrawFinished), as a finish prompt hook that did not complete does. It
// used to be answered as an error, which left the request recorded with no
// wait standing, so the merge waited for the next daemon boot (2026-12-15: a
// user's stop of the compaction).
//
// An error is a step that could not be run at all, and the caller withdraws
// the request off its queue (withdrawEnqueueFailed), where requeue and discard
// reach it. It is recorded here at ERROR while the request stands; a withdrawn request's error (its context ended, as a deploy
// handover's transfer of the workspace ends it) is recorded by the caller as
// a withdrawal, not here as an error, and one the workspace's move to the
// successor daemon answered (bounce.ErrMovedAway) is recorded here and by the
// caller at INFO, the successor carrying the request on (enqueueFailed).
func (o *orchestrator) compactForQueue(ctx context.Context, ws ids.WorkspaceID) (failure string, err error) {
	log := o.log(ctx, ws)
	fields := dlog.Context{"workspace": string(ws)}
	session, found, err := o.deps.DB.Session(ctx, ws)
	if err != nil {
		return "", o.enqueueFailed(ctx, log, logsite.Msg("could not read the session whose merge enters the queue; it is not compacted"), fields, err)
	}
	// THE FINISH WAS ASKED FROM A TURN, so a session stands; one missing is
	// a defect in what recorded the request.
	if !found {
		err := fmt.Errorf("merge: %s finished with no session recorded", ws)
		return "", o.enqueueFailed(ctx, log, logsite.Msg("the workspace whose merge enters the queue has no session; it is not compacted"), fields, err)
	}
	fields["model"] = session.Model
	if err := o.deps.DB.HoldMergeRestoreModel(ctx, ws, session.Model); err != nil {
		return "", o.enqueueFailed(ctx, log, logsite.Msg("could not record the model the workspace returns to; it is not compacted"), fields, err)
	}
	instructions, err := o.deps.Briefs(BriefEnqueueCompaction, nil)
	if err != nil {
		return "", o.enqueueFailed(ctx, log, logsite.Msg("could not compose the compaction's instructions; it is not compacted"), fields, err)
	}
	closed, err := o.deps.CompactForQueue(ctx, ws, instructions)
	if err != nil {
		return "", o.enqueueFailed(ctx, log, logsite.Msg("the compaction of the workspace whose merge enters the queue could not be run; the merge is not put in line"), fields, err)
	}
	if closed != wsm.CloseCompleted {
		log.Info(opEnqueueCompaction, "the compaction of the workspace whose merge enters the queue did not complete; the deploy is withdrawn", withField(fields, "close", closed.String()))
		return fmt.Sprintf("its enqueue compaction ended %s, not completed", closed), nil
	}
	fields["switched_to"] = EnqueueModel
	if err := o.deps.ApplyModel(ctx, ws, EnqueueModel); err != nil {
		return "", o.enqueueFailed(ctx, log, logsite.Msg("could not switch the compacted workspace's model; the merge is not put in line"), fields, err)
	}
	log.Info(opEnqueueCompaction, "compacted the workspace and switched its model; its merge goes in line", fields)
	return "", nil
}

// enqueueFailed records ERR, a failure of a compactForQueue step, at ERROR
// under opEnqueueCompaction with MESSAGE (the caller's own logsite.Msg, so
// each record keeps the caller's site), FIELDS and the error, and answers
// it. When CTX has ended the request was withdrawn mid-compaction: nothing is
// recorded here, since the caller's withdrawal record is the one record of
// that designed outcome, and the error is still answered.
//
// AN ERR OF bounce.ErrMovedAway IS A HANDOVER, NOT A FAILURE: the workspace
// moved to the successor daemon while its enqueue compaction was asked of
// this one, and the successor, which re-runs the request on adoption, carries
// it on. It is recorded at INFO and still answered, so the caller puts
// nothing in line here.
func (o *orchestrator) enqueueFailed(ctx context.Context, log dlog.Logger, message logsite.Message, fields dlog.Context, err error) error {
	switch {
	case ctx.Err() != nil:
	case errors.Is(err, bounce.ErrMovedAway):
		log.Info(opEnqueueCompaction, "the workspace moved to the successor daemon during its enqueue compaction; the successor carries the request on", withField(fields, "cause", err.Error()))
	default:
		log.Log(dlog.LevelError, opEnqueueCompaction, message, withField(fields, "error", err.Error()))
	}
	return err
}

// restoreModel switches WS's session back to the model it ran on before its
// merge entered the queue, when one is recorded: the merge ended without
// landing and the workspace is handed back. Nothing is compacted. A failure
// is recorded here; the handback goes on, since the workspace's own
// conversation is where the user sees it.
func (o *orchestrator) restoreModel(ctx context.Context, ws ids.WorkspaceID) {
	log := o.log(ctx, ws)
	fields := dlog.Context{"workspace": string(ws)}
	model, held, err := o.deps.DB.TakeMergeRestoreModel(ctx, ws)
	if err != nil {
		log.Error(opEnqueueCompaction, "could not read the model the handed-back workspace returns to; its model is not restored", withField(fields, "error", err.Error()))
		return
	}
	if !held {
		return
	}
	fields["model"] = model
	if err := o.deps.RestoreModel(ctx, ws, model); err != nil {
		log.Error(opEnqueueCompaction, "could not switch the handed-back workspace back to its model", withField(fields, "error", err.Error()))
		return
	}
	log.Info(opEnqueueCompaction, "switched the handed-back workspace back to the model it ran before its merge", fields)
}

// intoRemediationModel readies WS's session for a test-repair turn: it
// switches to RemediationModel, answering once the session runs on it, then
// compacts the conversation there, so the repair reads a context that Opus
// itself summarized. The turn is never handed to the session unless both
// succeed. A compaction that ended without completing is an error here: the
// repair turn is the merge's own and has no outcome of its own to answer it
// with. A repair delivered again after a restart switches and compacts again.
// A failure is recorded here at ERROR, once, and answered.
func (o *orchestrator) intoRemediationModel(ctx context.Context, ws ids.WorkspaceID) error {
	log := o.log(ctx, ws)
	fields := dlog.Context{"workspace": string(ws), "switched_to": RemediationModel}
	if err := o.deps.ApplyModel(ctx, ws, RemediationModel); err != nil {
		return o.remediationModelFailed(ctx, log, logsite.Msg("could not switch the workspace to the model that repairs its tests; the repair is not handed to it"), fields, err)
	}
	instructions, err := o.deps.Briefs(BriefEnqueueCompaction, nil)
	if err != nil {
		return o.remediationModelFailed(ctx, log, logsite.Msg("could not compose the compaction's instructions before the test repair; the repair is not handed to the workspace"), fields, err)
	}
	closed, err := o.deps.CompactForQueue(ctx, ws, instructions)
	if err != nil {
		return o.remediationModelFailed(ctx, log, logsite.Msg("the compaction before the test repair could not be run; the repair is not handed to the workspace"), fields, err)
	}
	if closed != wsm.CloseCompleted {
		err := fmt.Errorf("merge: the compaction before the test repair of %s ended %s, not completed", ws, closed)
		return o.remediationModelFailed(ctx, log, logsite.Msg("the compaction before the test repair did not complete; the repair is not handed to the workspace"), withField(fields, "close", closed.String()), err)
	}
	log.Info(opEnqueueCompaction, "switched the workspace to the model that repairs its tests and compacted it; its repair turn is handed over", fields)
	return nil
}

// remediationModelFailed records ERR at ERROR under opEnqueueCompaction with
// MESSAGE and FIELDS, unless CTX has ended (the request was withdrawn, whose
// own record stands) or the workspace moved to the successor daemon, which
// carries the repair on (bounce.ErrMovedAway, INFO), and answers it.
func (o *orchestrator) remediationModelFailed(ctx context.Context, log dlog.Logger, message logsite.Message, fields dlog.Context, err error) error {
	switch {
	case ctx.Err() != nil:
	case errors.Is(err, bounce.ErrMovedAway):
		log.Info(opEnqueueCompaction, "the workspace moved to the successor daemon before its test repair; the successor carries the merge on", withField(fields, "cause", err.Error()))
	default:
		log.Log(dlog.LevelError, opEnqueueCompaction, message, withField(fields, "error", err.Error()))
	}
	return err
}

// backToEnqueueModel switches WS's session from RemediationModel back to
// EnqueueModel once its test repair ended, so every keep-alive while its merge
// waits again, and every turn the queue hands it, reads Sonnet. A failure is
// recorded here at ERROR and the merge goes on: the repair is done, and a
// merge that ends without landing restores the model it ran before anyway.
func (o *orchestrator) backToEnqueueModel(ctx context.Context, ws ids.WorkspaceID) {
	fields := dlog.Context{"workspace": string(ws), "switched_to": EnqueueModel}
	// THE SWITCH BACK IS MADE ONCE PER REPAIR. A merge that stepped aside is
	// switched back when its repair's turn ends, and its run, resuming the
	// fixing step from the record once it heads the queue again, reaches this
	// point a second time: the session already runs the queue's model, and a
	// second switch would wake a session that has none standing.
	session, found, err := o.deps.DB.Session(ctx, ws)
	if err != nil {
		o.log(ctx, ws).Error(opEnqueueCompaction, "could not read the session to switch back to the queue's model after its test repair", withField(fields, "error", err.Error()))
		return
	}
	if found && session.Model == EnqueueModel {
		o.log(ctx, ws).Debug(opEnqueueCompaction, "the workspace already runs the queue's model after its test repair; it is not switched again", fields)
		return
	}
	if err := o.deps.ApplyModel(ctx, ws, EnqueueModel); err != nil {
		o.log(ctx, ws).Error(opEnqueueCompaction, "could not switch the workspace back to the queue's model after its test repair", withField(fields, "error", err.Error()))
		return
	}
	o.log(ctx, ws).Info(opEnqueueCompaction, "switched the workspace back to the queue's model after its test repair", fields)
}
