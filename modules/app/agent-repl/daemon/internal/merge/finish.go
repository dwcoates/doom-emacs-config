package merge

import (
	"context"
	"errors"
	"fmt"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/wsm"
	"agentrepl/logging/logsite"
)

// This file is a deploy's FINISH STAGE (repoconfig.v1.LifecycleConfig
// .finish): the hooks a finishing workspace runs once the turn that asked for
// its deploy has ended, and BEFORE the deploy is put in line. Nothing about the
// deploy is drawn while they run but the footer's `finishing` step and the
// running hook's line (drawFinishing), since it has no ledger yet
// (request.go), and they never wait on another deploy: an explanation-engine workspace opens its
// pull request here, while every deploy ahead of it in the queue is still
// waiting on its own.
//
// ONE WORKSPACE, ITS OWN KIND. The stage runs in the workspace whose deploy it
// is, with its kind's hooks (lifecycleconfig.Builtins.Hooks). An async merge
// has none: its merge workspace is created by the queue, never finished.
//
// DURABLE. The stage records the hook it stands at, and a prompt hook's turn,
// before running it (wsm.FinishProgress), so a restart resumes at that hook
// and reattaches to its turn rather than sending the prompt again. A script
// cut short runs again, as every script hook must bear.
//
// A FAILED HOOK WITHDRAWS THE DEPLOY: the request leaves the queue before it
// was ever in line, and the failure is handed back to the workspace's
// conversation as a failed deploy's is.

// opFinishStage is the operation every finish-stage record is made under.
const opFinishStage = "daemon.merge.finish_stage"

// finishTarget is what a finish stage runs against: the workspace's dir, its
// repository's config and its own kind, and the hooks they choose.
type finishTarget struct {
	dir    string
	target deployTarget
	hooks  []*repoconfigv1.Hook
	// repo and queuedAt are the queue the deploy will stand in and when it
	// was asked for, which the finishing step is drawn with.
	repo     wsm.RepoKey
	queuedAt time.Time
}

// finishTargetOf reads the finish stage WS's deploy runs.
func (o *orchestrator) finishTargetOf(ctx context.Context, ws ids.WorkspaceID, source wsm.MergeSource) (finishTarget, error) {
	record, err := o.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return finishTarget{}, fmt.Errorf("merge: reading the finishing workspace %s: %w", ws, err)
	}
	dir, err := o.targetDirOf(ctx, ws, source)
	if err != nil {
		return finishTarget{}, fmt.Errorf("merge: resolving where %s's deploy lands: %w", ws, err)
	}
	target, err := o.deployTargetFor(ctx, ws, dir)
	if err != nil {
		return finishTarget{}, err
	}
	hooks := o.deps.Builtins.Hooks(target.cfg, lifecycleconfig.StageFinish, target.owner.kind, target.toMain)
	return finishTarget{dir: record.Dir, target: target, hooks: hooks}, nil
}

// hasFinishStage reports whether a deploy of RECORD into DEPLOY's target runs
// any finish-stage hook: whenever its kind's finish hooks are not empty.
func (o *orchestrator) hasFinishStage(deploy deployTarget, record wsm.Workspace) bool {
	return len(o.deps.Builtins.Hooks(deploy.cfg, lifecycleconfig.StageFinish, deploy.owner.kind, deploy.toMain)) > 0
}

// runFinishStage runs WS's finish-stage hooks from where its recorded progress
// stands, and answers the failure's one-line account, empty when every hook
// succeeded (or there were none). An error is a stage that could not be run
// at all; the caller then withdraws the request off its queue
// (withdrawEnqueueFailed), where requeue and discard reach it.
func (o *orchestrator) runFinishStage(ctx context.Context, ws ids.WorkspaceID, repo wsm.RepoKey) (failure string, err error) {
	log := o.log(ctx, ws)
	fields := dlog.Context{"workspace": string(ws), "repo": string(repo)}
	entry, found, err := o.requestOf(ctx, repo, ws)
	if err != nil {
		log.Error(opFinishStage, "could not read the finishing workspace's request", withField(fields, "error", err.Error()))
		return "", err
	}
	if !found {
		err := fmt.Errorf("merge: %s has no recorded request to run the finish stage of", ws)
		log.Error(opFinishStage, "a finish stage has no recorded request", withField(fields, "error", err.Error()))
		return "", err
	}
	ft, err := o.finishTargetOf(ctx, ws, entry.Source)
	if err != nil {
		if refusal, refused := Refused(err); refused {
			// THE CONFIG WENT AWAY OR BROKE between the request and its turn's
			// end: the deploy cannot run, so it is withdrawn like a failed hook.
			log.Info(opFinishStage, "the repository's lifecycle config cannot be read for the finish stage; the deploy is withdrawn", withField(fields, "cause", refusal.Error()))
			return refusal.Error(), nil
		}
		log.Error(opFinishStage, "could not read what the finish stage runs", withField(fields, "error", err.Error()))
		return "", err
	}
	if len(ft.hooks) == 0 {
		log.Debug(opFinishStage, "the workspace's kind runs no finish-stage hook", fields)
		return "", o.clearFinish(ctx, log, fields, ws)
	}
	ft.repo, ft.queuedAt = repo, entry.EnqueuedAt
	fields["originator"], fields["hooks"] = ft.target.owner.kind.String(), len(ft.hooks)
	progress, resuming, err := o.deps.DB.WorkspaceFinishProgress(ctx, ws)
	if err != nil {
		log.Error(opFinishStage, "could not read where the finish stage stands", withField(fields, "error", err.Error()))
		return "", err
	}
	// THE STAGE IS DRAWN WHILE IT RUNS (finishing, with the running hook's
	// line: drawFinishing), and a stage that does not end in line takes its
	// drawing back, so a withdrawn deploy, or a stage that could not run,
	// leaves no step standing.
	defer func() {
		if err != nil || failure != "" {
			o.forget(ws)
		}
	}()
	start := 0
	if resuming {
		start = progress.HookIndex
		log.Info(opFinishStage, "resumes the finish stage where a restart left it", withField(fields, "hook", start))
	} else {
		log.Info(opFinishStage, "the finish stage starts; the deploy is put in line once it succeeds", fields)
	}
	for i := start; i < len(ft.hooks); i++ {
		var resumed *wsm.FinishProgress
		if resuming && i == start {
			resumed = &progress
		}
		if failure, err = o.runFinishHook(ctx, log, withField(fields, "hook", i), ws, ft, i, resumed); err != nil || failure != "" {
			return failure, err
		}
	}
	log.Info(opFinishStage, "every finish-stage hook succeeded", fields)
	return "", o.clearFinish(ctx, log, fields, ws)
}

// runFinishHook runs finish hook I, recording its progress first; RESUMED is
// the progress a restart left at this hook, nil for a fresh run.
func (o *orchestrator) runFinishHook(ctx context.Context, log dlog.Logger, fields dlog.Context, ws ids.WorkspaceID, ft finishTarget, i int, resumed *wsm.FinishProgress) (string, error) {
	switch h := ft.hooks[i].GetHook().(type) {
	case *repoconfigv1.Hook_Prompt:
		text, err := lifecycleconfig.ExpandPrompt(h.Prompt.GetText(), ft.target.owner.slackThread)
		if err != nil {
			log.Error(opFinishStage, "a finish prompt hook names the originating Slack thread of a workspace created for none; the deploy is withdrawn", withField(fields, "cause", err.Error()))
			return fmt.Sprintf("its finish prompt hook %v", err), nil
		}
		o.drawFinishing(ws, ft, &frontendv1.FooterMergeStepHook{Hook: &frontendv1.FooterMergeStepHook_Prompt{Prompt: &frontendv1.FooterMergeStepPrompt{Text: text}}})
		origin := conversationv1.PromptOrigin_PROMPT_ORIGIN_FINISH_HOOK
		var close wsm.TurnClose
		if resumed != nil && resumed.Turn != "" {
			close, err = o.reattachTurn(ctx, ws, fields, resumed.Turn, text, origin)
		} else {
			turn := wsm.NewTurnID()
			if err := o.deps.DB.PutFinishProgress(ctx, ws, wsm.FinishProgress{HookIndex: i, Turn: turn}); err != nil {
				log.Error(opFinishStage, "could not record the finish stage's progress; its prompt is not sent", withField(fields, "error", err.Error()))
				return "", err
			}
			if err := o.ensureSession(ctx, ws); err != nil {
				log.Error(opFinishStage, "could not bring up the session a finish prompt runs in", withField(fields, "error", err.Error()))
				return "", err
			}
			close, err = o.submit(ctx, ws, turn, text, origin)
		}
		if err != nil {
			if ctx.Err() == nil {
				log.Error(opFinishStage, "a finish prompt hook could not be run", withField(fields, "error", err.Error()))
			}
			return "", err
		}
		if close.Failed() {
			log.Info(opFinishStage, "a finish prompt hook did not complete; the deploy is withdrawn", withField(fields, "close", close.String()))
			return "its finish prompt hook did not complete", nil
		}
		log.Info(opFinishStage, "a finish prompt hook succeeded", withField(fields, "close", close.String()))
		return "", nil
	case *repoconfigv1.Hook_Script:
		if err := o.deps.DB.PutFinishProgress(ctx, ws, wsm.FinishProgress{HookIndex: i}); err != nil {
			log.Error(opFinishStage, "could not record the finish stage's progress; its script is not run", withField(fields, "error", err.Error()))
			return "", err
		}
		o.drawFinishing(ws, ft, &frontendv1.FooterMergeStepHook{Hook: &frontendv1.FooterMergeStepHook_Script{Script: &frontendv1.FooterMergeStepScript{Path: h.Script.GetPath()}}})
		logPath := LifecycleLogPath(o.deps.StateDir, lifecycleconfig.StageFinish, o.deps.Now(), i)
		fields = withField(withField(withField(fields, "script", h.Script.GetPath()), "log", logPath), "repo_root", ft.target.repoRoot)
		ran := RunKeptScript(ctx, o.deps.HookRunner, ft.target.repoRoot, h.Script, ft.target.owner.env(ft.dir, lifecycleconfig.StageFinish), logPath)
		failure := ran.Failure(h.Script)
		if failure == "" && ran.LogErr != nil {
			failure = fmt.Sprintf("it could not keep its log: %v", ran.LogErr)
		}
		if failure != "" {
			if ran.Err != nil && errors.Is(ctx.Err(), context.Canceled) {
				return "", ran.Err
			}
			log.Info(opFinishStage, "a finish script hook failed; the deploy is withdrawn", withField(fields, "failure", failure))
			return fmt.Sprintf("its finish script %s failed: %s (its output is in %s)", h.Script.GetPath(), failure, logPath), nil
		}
		log.Info(opFinishStage, "a finish script hook succeeded", withField(fields, "wall_ms", ran.Run.Wall.Milliseconds()))
		return "", nil
	}
	panic("merge: a finish hook the config resolved is neither a script nor a prompt")
}

// drawFinishing draws WS's deploy finishing, on the line of the HOOK it
// runs: the footer's `finishing` step, before the deploy has a ledger or a
// place in line (2026-11-03: a slow finish script read as the workspace
// idling).
func (o *orchestrator) drawFinishing(ws ids.WorkspaceID, ft finishTarget, hook *frontendv1.FooterMergeStepHook) {
	o.publish(ft.repo, ws, MergeFacts{
		State: StateMerging, Step: footer.StepFinishing, QueuedAt: ft.queuedAt, LineAt: o.deps.Now(),
		Line: &frontendv1.FooterStatusActivityMergeStep{Step: &frontendv1.FooterStatusActivityMergeStep_Finishing{Finishing: hook}},
	})
}

// clearFinish forgets WS's finish progress once its stage has nothing left to
// run.
func (o *orchestrator) clearFinish(ctx context.Context, log dlog.Logger, fields dlog.Context, ws ids.WorkspaceID) error {
	if err := o.deps.DB.ClearFinishProgress(ctx, ws); err != nil {
		log.Error(opFinishStage, "could not clear the finish stage's progress", withField(fields, "error", err.Error()))
		return err
	}
	return nil
}

// withdrawFinished takes WS's request out of REPO's queue after its finish
// stage, or its enqueue compaction (enqueuecompaction.go), failed with
// FAILURE, before it was ever in line, and hands the failure back to its
// conversation. Nothing of the deploy was drawn, so there is no
// bubble to settle.
func (o *orchestrator) withdrawFinished(ctx context.Context, ws ids.WorkspaceID, repo wsm.RepoKey, failure string) {
	log := o.log(ctx, ws)
	fields := dlog.Context{"workspace": string(ws), "repo": string(repo), "failure": failure}
	if err := o.clearFinish(ctx, log, fields, ws); err != nil {
		return
	}
	o.withdrawUnqueued(ctx, ws, repo, unqueuedWithdrawal{
		op: opFinishStage, cause: causeFinishFailed, fields: fields, summary: failure,
		failedMessage: logsite.Msg("could not withdraw the deploy that failed before it was put in line; it stays recorded"),
		doneMessage:   logsite.Msg("withdrew the deploy that failed before it was put in line; the workspace is told"),
	})
}

// unqueuedWithdrawal describes one withdrawal of a request that failed before
// it was ever in line (withdrawUnqueued).
type unqueuedWithdrawal struct {
	// op is the operation both records are made under.
	op string
	// cause is the cause the request stands off its queue for.
	cause string
	// fields is the context both records carry.
	fields dlog.Context
	// summary is why it was withdrawn, handed back to the workspace.
	summary string
	// failedMessage and doneMessage are the records of the withdrawal's own
	// failure (ERROR) and its success (INFO).
	failedMessage, doneMessage logsite.Message
}

// withdrawUnqueued is THE ONE EXIT of a request that failed before it was put
// in line: its entry leaves REPO's queue for W.cause, so the request stands
// off the queue (requeue and discard reach it, status and summary list it),
// and the workspace is told why. A request recorded and then failed is never
// left standing in the requested state with nothing waiting on it, where no
// verb reaches it until a boot recovers it.
func (o *orchestrator) withdrawUnqueued(ctx context.Context, ws ids.WorkspaceID, repo wsm.RepoKey, w unqueuedWithdrawal) {
	log := o.log(ctx, ws)
	// THE WITHDRAWAL OUTLIVES THE CONTEXT IT RUNS UNDER: a wait ended by its
	// own withdrawal never reaches here, so a context that ended now is the
	// daemon's or a verb's, and the request still has to leave the requested
	// state.
	ctx = context.WithoutCancel(ctx)
	if err := o.deps.DB.RemoveMergeQueueEntry(ctx, repo, ws, w.cause); err != nil {
		log.Log(dlog.LevelError, w.op, w.failedMessage, withField(w.fields, "error", err.Error()))
		return
	}
	o.mu.Lock()
	delete(o.repoOf, ws)
	delete(o.displaces, ws)
	o.mu.Unlock()
	log.Log(dlog.LevelInfo, w.op, w.doneMessage, withField(w.fields, "cause", w.cause))
	o.handBackInPlace(ctx, ws, Ending{Kind: EndingFailed, Summary: "it was withdrawn before it was put in the queue: " + w.summary})
}
