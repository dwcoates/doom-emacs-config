package sessionwatcher

import (
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/shimclient"
)

// A RUNNING SESSION MOVES BETWEEN SHIMS UNDER ONE WATCHER. A stale shim is
// replaced by detach and attach (rollout), and the session never stops: its
// turn, its asks and its detached work belong to the vendor process, which
// neither shim owns. So the watcher that holds them is kept, and only the shim
// it watches changes. A new watcher would have to be told every one of them
// again, and every standing wait on a turn's end would have been failed.

// shim is the shim this fleet watches now.
func (w *watcher) shim() shimclient.Client { return *w.client.Load() }

// LetGo implements Watcher.
func (w *watcher) LetGo() {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.closed || w.letGo {
		return
	}
	w.letGo = true
	w.nextFleetLocked()
	w.log.Info("daemon.sessionwatcher.let_go", "the shim handed its running session on; its watches closed and the next shim's open once it takes the session up", w.heldFieldsLocked())
}

// TakeUp implements Watcher.
func (w *watcher) TakeUp(client shimclient.Client) error {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.closed {
		return ErrWatcherClosed
	}
	before := w.shim().PID()
	w.client.Store(&client)
	w.letGo = false
	w.nextFleetLocked()
	fields := w.heldFieldsLocked()
	fields["shim_pid_before"], fields["shim_pid"] = before, client.PID()
	w.log.Info("daemon.sessionwatcher.take_up", "the next shim took the running session up; its watches open where the last shim's ended", fields)
	w.setLinkLocked(shimclient.LinkConnected)
	w.openFleetLocked()
	inflight.Standing(func() { w.runLink(client) })
	return nil
}

// Lost implements Watcher.
func (w *watcher) Lost(reason string) {
	w.mu.Lock()
	if w.closed || !w.letGo {
		w.mu.Unlock()
		return
	}
	w.letGo = false
	fields := w.heldFieldsLocked()
	fields["reason"] = reason
	w.log.Info("daemon.sessionwatcher.lost", "no shim took the let-go session up; its work ended", fields)
	w.setLinkLocked(shimclient.LinkDead)
	// UNORDERED, though this daemon asked the shim to let go: what the daemon
	// ordered was a move, and the work's end is a loss to be recovered from.
	departed := w.departLocked(DepartureNotTakenUp, false)
	if departed != nil {
		w.endCutTurnLocked()
	}
	w.mu.Unlock()
	// The cut turn's end reaches the queue before the departure, as a death's
	// does (runLink).
	w.flushTurnEnds()
	w.tellDeparted(departed)
}

// heldFieldsLocked names what a moving session has in flight.
func (w *watcher) heldFieldsLocked() dlog.Context {
	fields := dlog.Context{"agents": len(w.agents), "shells": len(w.shells), "live_work": len(w.live)}
	if w.turn != nil {
		fields["turn_in_flight"] = string(*w.turn)
	}
	return fields
}
