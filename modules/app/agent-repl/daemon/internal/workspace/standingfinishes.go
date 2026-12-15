package workspace

import (
	"context"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/noticeloop"
	"agent-repld/internal/wsm"
)

// StandingFinishes judges standing finish requests again
// (agentrepl.v1.FinishWorkspaceDelivered.stand) on every edge that can clear
// what blocks one, and finishes the workspace once nothing does. NOTHING POLLS: each
// edge reports a workspace, or every request, and one loop judges them in
// order, so no two judgments of one workspace ever race.
//
// The edges, and what each judges:
//   - a turn of the workspace ending, observed or unobserved (wsedges);
//   - the workspace falling free, its last turn or detached item ended
//     (FellFree, from the session watcher's freeness edge);
//   - its held prompts changing, one sent or dropped (HoldsChanged, from the
//     prompt queue's holds sink);
//   - its occupancy lease changing (LeaseChanged, from the prompt queue's
//     lease sink): a shim relaunch, a stand-down or a merge that held the
//     workspace let go, and a finish never acts beside one;
//   - its merge landing or leaving the queue unlanded (wsedges);
//   - a request just registered (Reconsider, from the verbs), so a blocker
//     that cleared between its judgment and its write is not missed;
//   - EVERY request on any workspace finishing or retargeted (wsedges): open
//     descendants and workspaces landing into a workspace block its finish,
//     and judging the few standing requests is safer than walking whose
//     family the edge changed.
//
// It implements wsedges.Observer; every method only appends.
type StandingFinishes struct {
	loop *noticeloop.Loop[finishTarget]
	one  func(ctx context.Context, ws ids.WorkspaceID) error
	all  func(ctx context.Context) error
	log  dlog.Logger
}

// finishTarget is one judgment owed: one workspace's request, or every
// request when ws is empty.
type finishTarget struct{ ws ids.WorkspaceID }

// NewStandingFinishes builds the loop over ONE, the verbs'
// ReconsiderFinishRequest, and ALL, their ReconsiderFinishRequests.
func NewStandingFinishes(one func(ctx context.Context, ws ids.WorkspaceID) error, all func(ctx context.Context) error, log dlog.Logger) *StandingFinishes {
	s := &StandingFinishes{one: one, all: all, log: log}
	s.loop = noticeloop.New(func(target finishTarget) {
		log.Info(opStandingFinish, "an edge arrived after the standing finishes stopped, as the daemon stood down; the next daemon judges the request", dlog.Context{"workspace": string(target.ws)})
	})
	return s
}

// Reconsider owes WS's request a judgment. It implements FinishRequestReporter.
func (s *StandingFinishes) Reconsider(ws ids.WorkspaceID) { s.loop.Report(finishTarget{ws: ws}) }

// ReconsiderAll owes every standing request a judgment.
func (s *StandingFinishes) ReconsiderAll() { s.loop.Report(finishTarget{}) }

// FellFree is the session watcher's freeness edge: WS's last turn or detached
// item ended.
func (s *StandingFinishes) FellFree(ws ids.WorkspaceID) { s.Reconsider(ws) }

// HoldsChanged is the prompt queue stating WS's held prompts anew: one may
// have been sent or dropped.
func (s *StandingFinishes) HoldsChanged(ws ids.WorkspaceID) { s.Reconsider(ws) }

// LeaseChanged is the prompt queue's lease edge (promptqueue.LeaseWatcher):
// WS's occupancy lease was taken or released. A release clears the finish's
// lease blocker (blockedClose).
func (s *StandingFinishes) LeaseChanged(ws ids.WorkspaceID) { s.Reconsider(ws) }

// TurnStarted implements wsedges.Observer: a turn starting clears nothing.
func (s *StandingFinishes) TurnStarted(ids.WorkspaceID) {}

// TurnEnded implements wsedges.Observer.
func (s *StandingFinishes) TurnEnded(ws ids.WorkspaceID) { s.Reconsider(ws) }

// TurnEndedUnobserved implements wsedges.Observer: turns that ended while no
// daemon watched clear their blocker as one that ended watched does.
func (s *StandingFinishes) TurnEndedUnobserved(ws ids.WorkspaceID) { s.Reconsider(ws) }

// NeedsInput implements wsedges.Observer: an ask clears nothing.
func (s *StandingFinishes) NeedsInput(ids.WorkspaceID) {}

// Landed implements wsedges.Observer: the merge left the queue.
func (s *StandingFinishes) Landed(ws ids.WorkspaceID) { s.Reconsider(ws) }

// Finished implements wsedges.Observer: a finished workspace
// leaves its ancestors' and its landing target's families.
func (s *StandingFinishes) Finished(wsm.Workspace, wsm.FinishOutcome) { s.ReconsiderAll() }

// Retargeted implements wsedges.Observer: a retarget may leave a family.
func (s *StandingFinishes) Retargeted(wsm.ParentChange) { s.ReconsiderAll() }

// PullRequestOwned implements wsedges.Observer: a pull request clears nothing.
func (s *StandingFinishes) PullRequestOwned(ids.WorkspaceID, wsm.PullRequestKey) {}

// Evicted implements wsedges.Observer: the merge left the queue unlanded.
func (s *StandingFinishes) Evicted(ws ids.WorkspaceID, _ string) { s.Reconsider(ws) }

// ColdGated implements wsedges.Observer: a cold gate never blocks a finish.
func (s *StandingFinishes) ColdGated(ids.WorkspaceID) {}

// Run judges every owed request, in order, until ctx ends, then judges every
// one still pending before it returns. A judgment that failed is recorded at
// ERROR; the request keeps standing for the next edge.
func (s *StandingFinishes) Run(ctx context.Context) {
	s.loop.Run(ctx, func(ctx context.Context, target finishTarget) {
		var err error
		if target.ws == "" {
			err = s.all(ctx)
		} else {
			err = s.one(ctx, target.ws)
		}
		if err != nil {
			s.log.Error(opStandingFinish, "could not judge a standing finish request; it keeps standing for the next edge", dlog.WithCause(dlog.Context{"workspace": string(target.ws)}, err))
		}
	})
}
