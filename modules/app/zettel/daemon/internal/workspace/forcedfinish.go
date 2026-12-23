package workspace

import (
	"context"
	"errors"
	"fmt"

	"zettel/logging/logsite"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// clearForForcedFinish takes out of a forced finish's way every merge that
// would refuse it: RECORD's own, and under wsm.ChildrenDeparent the queued and
// off-queue merges of the workspaces landing into it, which would deploy into
// a removed worktree.
//
// THE FAMILY RULE IS READ FIRST under wsm.ChildrenHold, so a finish the user
// has yet to answer the children question for changes nothing. Under
// wsm.ChildrenDeparent it is read again afterwards, and what still stands (a
// merge already deploying) refuses the finish before its session is ended.
func (v *verbs) clearForForcedFinish(ctx context.Context, log dlog.Logger, record wsm.Workspace, children wsm.ChildrenPolicy) error {
	err := v.deps.DB.RefuseFamilyFinish(ctx, record.ID, children)
	var family *wsm.HasOpenChildrenError
	switch {
	case err == nil:
	case children == wsm.ChildrenDeparent && errors.As(err, &family):
		for _, lander := range family.LandingInto {
			if err := v.discardLandersMerge(ctx, log, lander.ID); err != nil {
				return err
			}
		}
		if err := v.deps.DB.RefuseFamilyFinish(ctx, record.ID, children); err != nil {
			return v.familyRefusal(log, record.ID, children, err)
		}
	default:
		return v.familyRefusal(log, record.ID, children, err)
	}

	_, merging, err := v.pendingMergeOf(ctx, record.ID)
	if err != nil {
		log.Error(opFinish, "could not tell whether a merge is pending; nothing was changed", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("finish %q: %w", record.ID, err)
	}
	if !merging {
		return nil
	}
	if err := v.deps.Merge.DropForForcedFinish(ctx, record.ID); err != nil {
		log.Error(opFinish, "could not take the workspace's merge off its queue; it stays open", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("finish %q: take its merge off the queue: %w", record.ID, err)
	}
	log.Info(opFinish, "took the workspace's merge off its queue for a forced finish", nil)
	return nil
}

// familyRefusal answers ERR, a forced finish's family read: the refusal
// itself, recorded as every finish records it, or the read's failure.
func (v *verbs) familyRefusal(log dlog.Logger, ws ids.WorkspaceID, children wsm.ChildrenPolicy, err error) error {
	if refusedByFamily(log, opFinish, err) {
		return err
	}
	log.Error(opFinish, "could not read whether the workspace has open children", dlog.Context{"children": children.String(), "cause": err.Error()})
	return fmt.Errorf("finish %q: read its open children: %w", ws, err)
}

// discardLandersMerge ends the merge of LANDER, a workspace landing into one
// being force-finished: it is taken off its queue when it stands on one, and
// its request standing off the queue is discarded.
func (v *verbs) discardLandersMerge(ctx context.Context, log dlog.Logger, lander ids.WorkspaceID) error {
	fail := func(what logsite.Message, err error) error {
		log.Log(dlog.LevelError, opFinish, what, dlog.Context{"lander": string(lander), "cause": err.Error()})
		return fmt.Errorf("discard the merge of %q: %w", lander, err)
	}
	_, merging, err := v.pendingMergeOf(ctx, lander)
	if err != nil {
		return fail(logsite.Msg("could not tell whether a landing workspace's merge is pending"), err)
	}
	if merging {
		if err := v.deps.Merge.Evict(ctx, lander); err != nil {
			return fail(logsite.Msg("could not take a landing workspace's merge off its queue"), err)
		}
	}
	_, off, err := v.deps.DB.OffQueueMergeOf(ctx, lander)
	if err != nil {
		return fail(logsite.Msg("could not read a landing workspace's off-queue merge"), err)
	}
	if off {
		if err := v.deps.Merge.Discard(ctx, lander); err != nil {
			return fail(logsite.Msg("could not discard a landing workspace's merge"), err)
		}
	}
	log.Info(opFinish, "discarded the merge of a workspace landing into the force-finished one", dlog.Context{"lander": string(lander), "queued": merging, "off_queue": off})
	return nil
}
