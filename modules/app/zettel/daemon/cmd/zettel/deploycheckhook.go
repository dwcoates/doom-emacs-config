package main

import (
	"context"
	"fmt"
	"sync"
	"time"

	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// opDeployCheckHook is the operation the deploy edges' hand-off to the merge
// queue's deploy check is filed under.
const opDeployCheckHook = "daemon.cmd.deploy_check_hook"

// deployCheckHook carries a deploy's two edges (deployprogress.Edges) to the
// merge queue's deploy check: a deploy that began owes its deploy checks,
// and one that ended (or a fresh boot) runs their rounds. The merge
// orchestrator is built after the deploy's progress sink, so it is bound
// later; an edge before the binding is a defect, recorded at ERROR.
type deployCheckHook struct {
	ctx context.Context
	now func() time.Time
	log dlog.Logger

	mu sync.RWMutex
	o  merge.Orchestrator
	// owed is the start of the deploy that began here and has not ended,
	// zero when none has: the check an unchanged deploy releases.
	owed time.Time
	// serving is set once this daemon's serving settled (servingSettled):
	// its state handle writes from then on, so a death it reaps is owed at
	// once. crashOwed is a death reaped before then, owed at the settle.
	serving   bool
	crashOwed bool
}

func (h *deployCheckHook) bind(o merge.Orchestrator) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.o = o
}

func (h *deployCheckHook) bound(edge string) merge.Orchestrator {
	o := h.orchestrator()
	if o == nil {
		h.log.Error(opDeployCheckHook, "a deploy edge came before the merge queue was built; no deploy check follows it", dlog.Context{"edge": edge})
	}
	return o
}

// orchestrator is the merge orchestrator bound, nil before the binding. It
// is the one read of the binding.
func (h *deployCheckHook) orchestrator() merge.Orchestrator {
	h.mu.RLock()
	defer h.mu.RUnlock()
	return h.o
}

// began owes the deploy checks of the deploy that began AT: the instant the
// log site tally recorded it at (logsites.Tallier.DeployBegan), so a span
// that ends at the deploy's start is read from the tally exactly.
func (h *deployCheckHook) began(at time.Time) {
	h.mu.Lock()
	h.owed = at
	h.mu.Unlock()
	if o := h.bound("began"); o != nil {
		// A deploy check that cannot be owed is recorded by the orchestrator.
		_ = o.OweDeployChecks(h.ctx, at)
	}
}

// deployStartedAt is the instant a deploy's deploy checks are owed at: AT, its
// tally start, when the tally RECORDED it; NOW otherwise, which the tally
// failure already recorded at ERROR, so a span ending there is read widened
// and says so.
func deployStartedAt(at time.Time, recorded bool, now func() time.Time) time.Time {
	if recorded {
		return at
	}
	return now()
}

// crashed owes the check of the predecessor's disorderly death, as a deploy
// that began now and ended crashed: the merge queue lead is prompted with the
// window that holds the death (readPredecessorDeath recorded it at ERROR),
// and the queue lands nothing past it until the lead decides (2026-11-21:
// the daemon crash-looped for twenty minutes and nothing told the lead).
// A check that cannot be owed, or whose ending cannot be recorded, is
// recorded by the orchestrator.
func (h *deployCheckHook) crashed() {
	o := h.bound("crashed")
	if o == nil {
		return
	}
	at := h.now()
	if err := o.OweDeployChecks(h.ctx, at); err != nil {
		return
	}
	_ = o.NoteDeployEnding(h.ctx, at, wsm.DaemonCrashed)
}

// deathReaped owes the check of a daemon's disorderly death this daemon
// reaped (readPredecessorDeath recorded it): at once, with its rounds, once
// this daemon's serving settled; otherwise at the settle (servingSettled),
// since before it a joining successor's state handle is read-only and the
// check could not be written. A boot and every reap after it go through here.
func (h *deployCheckHook) deathReaped() {
	h.mu.Lock()
	if !h.serving {
		h.crashOwed = true
		h.mu.Unlock()
		return
	}
	h.mu.Unlock()
	h.crashed()
	h.rounds()
}

// servingSettled is told once this daemon owns everything it serves, at a
// fresh boot's settle or a successor's takeover, and owes the check of every
// death reaped before it (deathReaped), answering whether it owed one. Then
// it deploys again every landing whose deploy never owed its check
// (merge.Orchestrator.DeployUncheckedLandings): the deploy a predecessor was
// asked for died with it. Its rounds are the caller's.
func (h *deployCheckHook) servingSettled() bool {
	h.mu.Lock()
	h.serving = true
	owed := h.crashOwed
	h.crashOwed = false
	h.mu.Unlock()
	if owed {
		h.crashed()
	}
	if o := h.bound("serving_settled"); o != nil {
		// A read that fails is recorded by the orchestrator.
		_ = o.DeployUncheckedLandings(h.ctx)
	}
	return owed
}

// rounds runs the rounds of every deploy check owed, off the caller's
// goroutine: a fresh boot takes up a round a crash cut short.
func (h *deployCheckHook) rounds() {
	if o := h.bound("rounds"); o != nil {
		inflight.Go(func() { o.Check(h.ctx) })
	}
}

// turnEnded settles, off the caller's goroutine, the check a fixer is
// dispatched for when WS, whose turn just ended, is that fixer
// (merge.Orchestrator.FixerTurnEnded), and puts back in line the merge WS
// stepped aside for an imperative prompt (merge.Orchestrator.StepAsideTurnEnded). A turn that ends before the merge
// queue is built is no loss and no error: the queue's first pass reads every
// turn's recorded close.
func (h *deployCheckHook) turnEnded(ws ids.WorkspaceID) {
	o := h.orchestrator()
	if o == nil {
		return
	}
	inflight.Go(func() {
		o.FixerTurnEnded(h.ctx, ws)
		// THE REQUEUE OUTLIVES A SHUTDOWN: the turn already ended, and a
		// cancelled context would leave the merge off its queue with nothing
		// left to put it back. The tracker's drain waits for this goroutine.
		o.StepAsideTurnEnded(context.WithoutCancel(h.ctx), ws)
	})
}

// turnSpent meters, off the caller's goroutine, what WS's turn that just
// ended spent when WS is a merge queue lead
// (merge.Orchestrator.LeadTurnSpent). A turn that ends before the merge
// queue is built goes unmetered, which is recorded.
func (h *deployCheckHook) turnSpent(ws ids.WorkspaceID, spent footer.TurnSpent) {
	o := h.orchestrator()
	if o == nil {
		h.log.Info(opDeployCheckHook, "a turn ended before the merge queue was built; its spend is not metered", dlog.Context{"workspace": string(ws), "turn": string(spent.Turn)})
		return
	}
	inflight.Go(func() { o.LeadTurnSpent(h.ctx, ws, spent) })
}

// ended runs the rounds of every deploy check owed, off the caller's goroutine.
// A deploy that began here and changed nothing (UNCHANGED) first releases
// the checks it owed (merge.Orchestrator.ReleaseUnchangedDeploy): there is
// nothing new for an intake to read. A deploy that ended here without
// beginning here is one this daemon took over from its predecessor: it
// never changed nothing, since it moved the daemon, and this successor is
// the one that sees it end, so it records that ending, its start read from
// the check owed (merge.Orchestrator.NoteTakenOverDeployEnding).
func (h *deployCheckHook) ended(ending deployprogress.Ending) {
	unchanged := ending == deployprogress.EndedUnchanged
	h.mu.Lock()
	owed := h.owed
	h.owed = time.Time{}
	h.mu.Unlock()
	o := h.bound("ended")
	if o == nil {
		return
	}
	takenOver := owed.IsZero() && !unchanged
	if unchanged && owed.IsZero() {
		h.log.Error(opDeployCheckHook, "a deploy that changed nothing ended without having begun here; its check, if any, is left owed", nil)
		unchanged = false
	}
	inflight.Go(func() {
		// THE ENDING IS RECORDED BEFORE THE ROUND, so the intake is told
		// whether the deploy finished or stopped short (owner ruling,
		// 2026-11-17). A deploy this daemon took over began in its
		// predecessor; its ending is recorded here, by the check it owes.
		// An ending that cannot be recorded is recorded by the orchestrator.
		switch {
		case !owed.IsZero():
			_ = o.NoteDeployEnding(h.ctx, owed, wsmEnding(ending))
		case takenOver:
			_ = o.NoteTakenOverDeployEnding(h.ctx, wsmEnding(ending))
		}
		if unchanged {
			// A check that cannot be released is recorded by the orchestrator.
			_ = o.ReleaseUnchangedDeploy(h.ctx, owed)
		}
		o.Check(h.ctx)
	})
}

// wsmEnding is ENDING as a deploy's check records it.
func wsmEnding(ending deployprogress.Ending) wsm.DeployEnding {
	switch ending {
	case deployprogress.EndedFinished:
		return wsm.DeployFinished
	case deployprogress.EndedUnchanged:
		return wsm.DeployUnchanged
	case deployprogress.EndedStoppedShort:
		return wsm.DeployStoppedShort
	}
	panic(fmt.Sprintf("zettel: a deploy ending the edges never tell: %d", ending))
}
