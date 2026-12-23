package main

import (
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptqueue"
)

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
