package workspace

import (
	conversationv1 "zettel/proto/conversation/v1"

	"context"
	"errors"
	"fmt"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptqueue"
)

// The session-act kinds, as the queue's one delivery path names them. They
// ALIAS the queue's own constants rather than respelling them: two literals for
// one act kind is exactly how a verb starts sending something the queue does
// not carry.
const (
	actSetModel          = promptqueue.ActSetModel
	actSetPermissionMode = promptqueue.ActSetPermissionMode
)

// SetModel switches the session's model THROUGH THE QUEUE, so the switch cannot
// overtake a prompt the user already queued: a model change that jumped the
// queue would run the queued prompt on a model the user did not choose for it.
func (v *verbs) SetModel(ctx context.Context, ws ids.WorkspaceID, model string) error {
	return v.switchModel(ctx, "SetModel", ws, model, modelSwitch{servedOnly: true})
}

// ApplyModel switches the session's model through the queue as SetModel does,
// and answers only once the session runs on it: a switch held behind work
// ahead of it is waited out (promptqueue.Act.AwaitApplied).
func (v *verbs) ApplyModel(ctx context.Context, ws ids.WorkspaceID, model string) error {
	return v.switchModel(ctx, "ApplyModel", ws, model, modelSwitch{servedOnly: true, await: true, origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_MODEL_SWITCH})
}

// RestoreModel switches the session back, through the queue as SetModel does,
// to MODEL: the model the session's own record named before something else
// switched it (a merge's handback restores the model the workspace ran on
// before its merge entered the queue).
//
// THE SELECTOR'S CATALOG DOES NOT GATE IT. The catalog is the contract of a
// model somebody picks from the selector; a restored model was picked by
// nobody now, it is the one the session already ran on, and every start
// names the recorded model the same way unchecked (StartSessionResume.model).
// A recorded model is often the transcript's resolved id (a fork records the
// model its start read back, recordedModel), such as `claude-opus-5-5`, which
// the served catalog's aliases never list, so a catalog check refused every
// such restore (2026-12-05).
func (v *verbs) RestoreModel(ctx context.Context, ws ids.WorkspaceID, model string) error {
	return v.switchModel(ctx, "RestoreModel", ws, model, modelSwitch{origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_MODEL_SWITCH})
}

// modelSwitch is how a switchModel call is checked and answered.
type modelSwitch struct {
	// servedOnly refuses a model the workspace's selector did not serve.
	servedOnly bool
	// await answers once the switch is applied rather than once it is queued.
	await bool
	// origin is the act's origin. The merge's switches carry
	// PROMPT_ORIGIN_MERGE_MODEL_SWITCH so its holding lease exempts them
	// (promptqueue.mergeOrigin); the picker's leave it unspecified.
	origin conversationv1.PromptOrigin
}

// switchModel is SetModel, ApplyModel and RestoreModel's one body, VERB naming
// the caller in its refusals.
func (v *verbs) switchModel(ctx context.Context, verb string, ws ids.WorkspaceID, model string, how modelSwitch) error {
	_, log, err := v.owned(ctx, verb, ws)
	if err != nil {
		return err
	}
	if model == "" {
		return refuse(log, verb, ArmUnservedAnswer, "no model was named", false)
	}
	// THE CATALOG IS THE CONTRACT: the selector served a fixed set and the
	// daemon accepts only what it offered, exactly as SetPermissionMode does
	// with the picker. Forwarding an unoffered token would hand the vendor a
	// model nobody chose.
	if how.servedOnly {
		if err := v.requireServedModel(log, verb, ws, model, ArmNotInCatalog); err != nil {
			return err
		}
	}
	act := promptqueue.Act{Kind: actSetModel, Value: model, AwaitApplied: how.await, Origin: how.origin}
	if err := v.deps.Queue.SubmitSessionAct(ctx, ws, act); err != nil {
		fields := dlog.Context{"model": model, "awaited": how.await, "cause": err.Error()}
		if ctx.Err() != nil {
			// A WITHDRAWN CALLER is its own record's to say (merge.enqueueFailed).
			log.Info(opSetModel, "the model change was withdrawn before it was applied", fields)
		} else if errors.Is(err, bounce.ErrMovedAway) {
			// A WORKSPACE MOVED OFF THIS DAEMON (a deploy's handover) takes
			// its model change from the daemon it moved to; the refusal is
			// the caller's to carry there.
			log.Info(opSetModel, "the workspace was moved off this daemon; the model change is refused so it is asked of the daemon it moved to", fields)
		} else {
			log.Error(opSetModel, "the model change was not accepted", fields)
		}
		return fmt.Errorf("set model on %q: %w", ws, err)
	}
	if how.await {
		log.Info(opSetModel, "the model change was applied", dlog.Context{"model": model})
		return nil
	}
	log.Info(opSetModel, "queued the model change", dlog.Context{"model": model})
	return nil
}

// SetPermissionMode switches the permission mode down the same path, validating
// the mode against EXACTLY what the topbar's picker served — the daemon accepts
// only what it offered.
//
// A mode that DISABLES the consent gate additionally needs the consent recorded
// at creation: consenting once, at creation, is what buys an ungated session,
// and the gate is never dropped by a later switch nobody consented to.
func (v *verbs) SetPermissionMode(ctx context.Context, ws ids.WorkspaceID, mode string) error {
	_, log, err := v.owned(ctx, "SetPermissionMode", ws)
	if err != nil {
		return err
	}
	if mode == "" {
		return refuse(log, "SetPermissionMode", ArmModeNotServed, "no permission mode was named", false)
	}

	served, ok := v.deps.Cards.PermissionModes(ws)
	if !ok {
		return refuse(log, "SetPermissionMode", ArmModeNotServed,
			fmt.Sprintf("workspace %q has served no permission-mode picker", ws), false)
	}
	if !contains(served, mode) {
		return refuse(log, "SetPermissionMode", ArmModeNotServed,
			fmt.Sprintf("the picker served %v and never offered %q", served, mode), false)
	}

	if UngatedPermissionModes[mode] {
		job, ok, err := v.deps.DB.CreationJob(ctx, ws)
		if err != nil {
			log.Error(opSetMode, "could not read the recorded consent", dlog.Context{"cause": err.Error()})
			return fmt.Errorf("set permission mode on %q: read the creation job: %w", ws, err)
		}
		if !ok || job.ConsentedUngatedMode != mode {
			return refuse(log, "SetPermissionMode", ArmUngatedWithoutConsent,
				fmt.Sprintf("permission mode %q disables the consent gate and no consent was recorded at creation", mode), false)
		}
	}

	if err := v.deps.Queue.SubmitSessionAct(ctx, ws, promptqueue.Act{Kind: actSetPermissionMode, Value: mode}); err != nil {
		log.Error(opSetMode, "the permission-mode change was not accepted", dlog.Context{
			"mode": mode, "cause": err.Error(),
		})
		return fmt.Errorf("set permission mode on %q: %w", ws, err)
	}
	log.Info(opSetMode, "queued the permission-mode change", dlog.Context{"mode": mode})
	return nil
}

// contains reports membership in a served set.
// requireServedModel refuses MODEL unless WS's selector served it: a workspace
// that served no catalog under NO_CATALOG, a model outside the catalog under
// ArmNotInCatalog. It is the ONE catalog check of every verb that takes a
// model the selector offered (SetModel, SetDefaultModel).
func (v *verbs) requireServedModel(log dlog.Logger, verb string, ws ids.WorkspaceID, model, noCatalog string) error {
	served, ok := v.deps.Cards.Models(ws)
	if !ok {
		return refuse(log, verb, noCatalog,
			fmt.Sprintf("workspace %q has served no model catalog", ws), false)
	}
	if !contains(served, model) {
		return refuse(log, verb, ArmNotInCatalog,
			fmt.Sprintf("the model %q is not in the served catalog %v", model, served), false)
	}
	return nil
}

// RequireCatalogModel implements Verbs: MODEL must be one the catalog the
// session's login last served (wsm.AccountModelCatalog) offers. A login that
// has served none offers nothing, and is refused the same way.
func (v *verbs) RequireCatalogModel(ctx context.Context, ws ids.WorkspaceID, model string) error {
	const verb = "RequireCatalogModel"
	record, log, err := v.owned(ctx, verb, ws)
	if err != nil {
		return err
	}
	configDir, err := v.accountRoot(ctx, record)
	if err != nil {
		log.Error(opSetModel, "the workspace's login could not be resolved to read its model catalog", dlog.Context{"model": model, "cause": err.Error()})
		return fmt.Errorf("check the model of %q: %w", ws, err)
	}
	catalog, found, err := v.deps.DB.AccountModelCatalog(ctx, configDir)
	if err != nil {
		log.Error(opSetModel, "the login's model catalog could not be read", dlog.Context{"config_dir": configDir, "model": model, "cause": err.Error()})
		return fmt.Errorf("read the model catalog of login %q: %w", configDir, err)
	}
	var offered []string
	if found {
		for _, option := range catalog.GetOptions() {
			offered = append(offered, option.GetModel().GetName())
		}
	}
	if !contains(offered, model) {
		return refuse(log, verb, ArmNotInCatalog,
			fmt.Sprintf("the model %q is not in the catalog login %q last served %v", model, configDir, offered), false)
	}
	return nil
}

func contains(set []string, want string) bool {
	for _, s := range set {
		if s == want {
			return true
		}
	}
	return false
}
