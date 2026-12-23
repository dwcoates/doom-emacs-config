package wssummary

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/textline"
)

// THE ACTIVITY IS THE SUMMARY AT TURN RESOLUTION. The summary states the
// workspace's whole task; the activity states what its last turn did, in one
// short sentence its agent sets just before ending a turn whose response is a
// full tree. The keeper stores it, draws it on the footer while nothing is in
// flight (owner ruling, 2026-12-22; frontend.v1.FooterActivitySettled), and
// drops it at a /clear; the workspace's status reads answer it too
// (zettel.v1.WorkspaceStatus.turn_activity). Nothing is ever owed: a
// workspace with no activity simply has none.

// The bounds of an activity, in words: the short summary's, since both are
// one short sentence.
const (
	ActivityMinWords = MinWords
	ActivityMaxWords = MaxWords
)

// ValidateActivity answers why ACTIVITY is not an activity: not one line
// holding one sentence of ActivityMinWords to ActivityMaxWords words
// (textline.OneSentence). Nil for one that is.
func ValidateActivity(activity string) error {
	return textline.OneSentence("activity", activity, ActivityMinWords, ActivityMaxWords)
}

// SetActivity records ACTIVITY as the workspace's. The activity's format is
// the caller's to have validated (ValidateActivity); a write that fails is
// recorded and returned, with the stored and the drawn activity left as they
// were.
func (k *Keeper) SetActivity(ctx context.Context, ws ids.WorkspaceID, activity string) error {
	fields := dlog.Context{"workspace": string(ws), "activity": activity}
	if err := k.deps.Store.PutWorkspaceActivity(ctx, ws, activity); err != nil {
		k.deps.Log.Error(opActivity, "the workspace activity could not be recorded", dlog.WithCause(fields, err))
		return fmt.Errorf("record the activity of %q: %w", ws, err)
	}
	k.deps.Footer.SetWorkspaceActivity(ws, activity)
	k.deps.Log.Info(opActivity, "the workspace set its activity", fields)
	return nil
}

// restoreActivity installs the workspace's stored activity into the footer,
// Restore's activity branch. A failed read is recorded and returned.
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
	k.deps.Footer.SetWorkspaceActivity(ws, activity)
	k.deps.Log.Debug(opRestoreActivity, "restored the workspace activity", fields)
	return nil
}

// resetActivity drops the workspace's activity at a /clear, which ends the
// conversation whose turn it described, OnContextReset's activity branch. A drop that fails is
// recorded and leaves the activity standing.
func (k *Keeper) resetActivity(ws ids.WorkspaceID) {
	fields := dlog.Context{"workspace": string(ws)}
	dropped, err := k.deps.Store.DropWorkspaceActivity(context.Background(), ws)
	if err != nil {
		k.deps.Log.Error(opResetActivity, "the activity a /clear ended could not be dropped; it stands until the workspace sets another", dlog.WithCause(fields, err))
		return
	}
	k.deps.Footer.SetWorkspaceActivity(ws, "")
	fields["dropped"] = dropped
	k.deps.Log.Info(opResetActivity, "a /clear ended the conversation the activity described; it is dropped", fields)
}
