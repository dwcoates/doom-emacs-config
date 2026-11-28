package wssummary

import (
	"context"
	"fmt"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/textline"
)

// THE ACTIVITY IS THE SUMMARY AT TURN RESOLUTION. The summary states the
// workspace's whole task; the activity states what its last turn did, in one
// short sentence its agent sets just before ending a turn whose response is a
// full tree. The keeper stores it, hands it to the children tracker so the
// workspace's parent's footer draws it on the workspace's child row, draws it
// again at registration, and drops it at a /clear. Nothing is ever owed: a
// workspace with no activity simply draws none.

// The bounds of an activity, in words: the short summary's, since both are
// one short sentence.
const (
	ActivityMinWords = MinWords
	ActivityMaxWords = MaxWords
)

// Activities draws each workspace's activity: the children tracker, which
// puts it on the workspace's row in its parent's footer.
type Activities interface {
	// SetActivity installs WS's activity; the empty activity retracts it.
	SetActivity(ws ids.WorkspaceID, activity string)
}

// ValidateActivity answers why ACTIVITY is not one the footer's child row
// draws: not one line holding one sentence of ActivityMinWords to
// ActivityMaxWords words (textline.OneSentence). Nil for one the row draws.
func ValidateActivity(activity string) error {
	return textline.OneSentence("activity", activity, ActivityMinWords, ActivityMaxWords)
}

// SetActivity records ACTIVITY as the workspace's and draws it. The
// activity's format is the caller's to have validated (ValidateActivity); a
// write that fails is recorded and returned, with the drawn activity left as
// it was.
func (k *Keeper) SetActivity(ctx context.Context, ws ids.WorkspaceID, activity string) error {
	fields := dlog.Context{"workspace": string(ws), "activity": activity}
	if err := k.deps.Store.PutWorkspaceActivity(ctx, ws, activity); err != nil {
		k.deps.Log.Error(opActivity, "the workspace activity could not be recorded", dlog.WithCause(fields, err))
		return fmt.Errorf("record the activity of %q: %w", ws, err)
	}
	k.deps.Activities.SetActivity(ws, activity)
	k.deps.Log.Info(opActivity, "the workspace set its activity", fields)
	return nil
}

// restoreActivity draws the workspace's stored activity, Restore's activity
// branch. A failed read is recorded and returned.
func (k *Keeper) restoreActivity(ctx context.Context, ws ids.WorkspaceID) error {
	fields := dlog.Context{"workspace": string(ws)}
	activity, found, err := k.deps.Store.WorkspaceActivityOf(ctx, ws)
	if err != nil {
		k.deps.Log.Error(opRestoreActivity, "the stored workspace activity could not be read", dlog.WithCause(fields, err))
		return fmt.Errorf("read the activity of %q: %w", ws, err)
	}
	if !found {
		k.deps.Log.Debug(opRestoreActivity, "the workspace has no activity to restore", fields)
		return nil
	}
	k.deps.Activities.SetActivity(ws, activity)
	fields["activity"] = activity
	k.deps.Log.Debug(opRestoreActivity, "restored the workspace activity", fields)
	return nil
}

// resetActivity drops the workspace's activity at a /clear, which ends the
// conversation whose turn it described, and retracts it, OnContextReset's
// activity branch. A drop that fails is recorded and leaves the activity
// standing.
func (k *Keeper) resetActivity(ws ids.WorkspaceID) {
	fields := dlog.Context{"workspace": string(ws)}
	dropped, err := k.deps.Store.DropWorkspaceActivity(context.Background(), ws)
	if err != nil {
		k.deps.Log.Error(opResetActivity, "the activity a /clear ended could not be dropped; it stands until the workspace sets another", dlog.WithCause(fields, err))
		return
	}
	k.deps.Activities.SetActivity(ws, "")
	fields["dropped"] = dropped
	k.deps.Log.Info(opResetActivity, "a /clear ended the conversation the activity described; it is dropped", fields)
}
