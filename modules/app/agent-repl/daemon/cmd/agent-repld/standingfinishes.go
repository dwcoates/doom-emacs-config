package main

import (
	"agent-repld/internal/ids"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/holds"
	"agent-repld/internal/wsm"
)

// holdsTellingStandingFinishes is the feed's held section as the prompt queue
// states its holds to it, telling the standing closes each workspace whose
// held prompts were stated anew: a prompt sent or dropped may clear the last
// thing a standing close request waits on. The queue states every change of a
// workspace's holds through these two calls, so no change is missed.
type holdsTellingStandingFinishes struct {
	holds.Sink
	changed func(ws ids.WorkspaceID)
}

// SetHeldPrompts implements holds.Sink.
func (h holdsTellingStandingFinishes) SetHeldPrompts(ws ids.WorkspaceID, held []wsm.HeldPrompt) {
	h.Sink.SetHeldPrompts(ws, held)
	h.changed(ws)
}

// FoldHeldPrompts implements holds.Sink.
func (h holdsTellingStandingFinishes) FoldHeldPrompts(ws ids.WorkspaceID, held []wsm.HeldPrompt, fold holds.Fold) {
	h.Sink.FoldHeldPrompts(ws, held, fold)
	h.changed(ws)
}

// leasesTellingStandingFinishes is the prompt queue's lease sink
// (promptqueue.LeaseWatcher) as the merge orchestrator hears it, telling the
// standing finishes each workspace whose occupancy lease changed: a shim
// relaunch, a stand-down or a merge letting go of the workspace may clear
// the last thing a standing finish request waits on (a finish never acts
// beside an occupant's lease). The queue states every lease change through
// this one call, so no release is missed.
type leasesTellingStandingFinishes struct {
	promptqueue.LeaseWatcher
	changed func(ws ids.WorkspaceID)
}

// LeaseChanged implements promptqueue.LeaseWatcher.
func (l leasesTellingStandingFinishes) LeaseChanged(ws ids.WorkspaceID) {
	l.LeaseWatcher.LeaseChanged(ws)
	l.changed(ws)
}
