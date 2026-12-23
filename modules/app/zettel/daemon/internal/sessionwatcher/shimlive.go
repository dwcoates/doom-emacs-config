package sessionwatcher

import (
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
)

// THE SHIM'S STATEMENT THAT WORK IS LIVE IN IT HOLDS THE WORKSPACE BUSY.
//
// The shim is the sole authority on its own liveness: its refusal of an
// unforced stand-down (shim.v1.KillSessionFailure.live) is atomic. This
// watcher's own reading is advice for when to ask, and once the shim has
// contradicted it, the reading is not asked again until the shim itself states
// a change: the named turn's end, a re-announcement or a session update that
// leaves the refusal's facts behind, or the watcher's close or departure.
// NEVER A TIMER: a statement that expired on its own would re-take the bounce
// over the very work the shim named.
//
// Regression, 2026-12-01 (cee-triage-skill): the shim refused a stand-down
// naming a turn this watcher had closed the day before. The watcher still read
// the workspace free, so every later edge (the cold park's lease change, the
// killed replacement's departure) took the bounce again at once: about 900
// shims were spawned and killed in ten minutes and the host's load reached 8.

// ShimLive is the shim's own statement of work live in it, as this watcher
// holds it.
type ShimLive struct {
	// Turn is the turn in flight the shim named; nil when it named none.
	Turn *ids.TurnID
	// LiveWork is how many detached items the shim named live.
	LiveWork int
	// VendorBusy is whether the shim stated its vendor busy. A statement from
	// a shim whose contract predates SESSION_CONTRACT_VENDOR_ACTIVITY_LEVEL
	// names no activity, and its vendor is read as idle.
	VendorBusy bool
	// At is when this watcher took the statement.
	At time.Time
	// Source names the statement: a stand-down refusal, or a re-announcement.
	Source string
}

// The sources a ShimLive is taken from.
const (
	shimLiveRefusal     = "stand_down_refused"
	shimLiveReannounced = "reannounced"
)

// shimLiveOf reads one SessionLive as the statement the watcher holds.
func shimLiveOf(turn *conversationv1.TurnId, liveWork int, activity *conversationv1.SessionVendorActivity, at time.Time, source string) ShimLive {
	stated := ShimLive{LiveWork: liveWork, At: at, Source: source}
	if value := turn.GetValue(); value != "" {
		named := ids.TurnID(value)
		stated.Turn = &named
	}
	stated.VendorBusy = activity != nil && vendorBusyOf(activity)
	return stated
}

// context is the statement's record fields.
func (s ShimLive) context() dlog.Context {
	return dlog.Context{
		"shim_turn_in_flight": ids.Optional(s.Turn), "shim_live_work": s.LiveWork,
		"shim_vendor_busy": s.VendorBusy, "shim_source": s.Source,
	}
}

// ShimLive implements Watcher.
func (w *watcher) ShimLive() (ShimLive, bool) {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.shimLive == nil {
		return ShimLive{}, false
	}
	stated := *w.shimLive
	if stated.Turn != nil {
		turn := *stated.Turn
		stated.Turn = &turn
	}
	return stated, true
}

// OnStandDownRefusedLive implements Watcher.
func (w *watcher) OnStandDownRefusedLive(live *conversationv1.SessionLive) {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.closed || w.departure != nil {
		w.log.Debug("daemon.sessionwatcher.shim_live", "a stand-down refusal reached a watcher that no longer watches its shim; it holds nothing", dlog.Context{
			"closed": w.closed, "departed": w.departure != nil,
		})
		return
	}
	w.takeShimLiveLocked(shimLiveOf(live.GetTurnInFlight(), len(live.GetLiveWork()), live.GetVendorActivity(), w.clock.Now(), shimLiveRefusal))
}

// takeShimLiveLocked holds the watcher to one statement of the shim's
// liveness: freeness reads it until the shim states a change. The freeness
// judgement runs at once, so the statement's clearing is the busy-to-free
// edge that re-takes what waited on it.
func (w *watcher) takeShimLiveLocked(stated ShimLive) {
	w.shimLive = &stated
	fields := dlog.Merge(stated.context(), dlog.Context{
		"turn_in_flight": ids.Optional(w.turn), "live_work": len(w.liveWorkLocked().Names()), "vendor_busy": w.vendorBusy,
	})
	if stated.Source == shimLiveReannounced {
		w.log.Info("daemon.sessionwatcher.shim_live", "the shim's re-announcement names a turn in flight this daemon does not hold; its statement holds the workspace busy until the shim itself states otherwise", fields)
	} else {
		w.log.Info("daemon.sessionwatcher.shim_live", "the shim refused a stand-down as live; its statement holds the workspace busy until the shim itself states otherwise", fields)
	}
	w.disagreementLocked(stated)
	w.signalFreenessLocked()
}

// disagreementLocked records, at ERROR and ONCE PER TURN, a statement whose
// turn in flight is not the one this watcher holds: the shim names a turn the
// watcher does not hold, or none while the watcher holds one. The shim's
// statement holds either way; the record is where the two ledgers' split
// shows.
func (w *watcher) disagreementLocked(stated ShimLive) {
	shim, own := ids.Optional(stated.Turn), ids.Optional(w.turn)
	if shim == own {
		return
	}
	named := shim
	if named == "" {
		named = own
	}
	if _, recorded := w.disagreedTurns[ids.TurnID(named)]; recorded {
		return
	}
	w.disagreedTurns[ids.TurnID(named)] = struct{}{}
	w.log.Error("daemon.sessionwatcher.shim_live_disagreement", "the shim and this daemon disagree about the turn in flight; the shim's statement holds", dlog.Merge(stated.context(), dlog.Context{
		"invariant_violation": "shim_and_daemon_disagree_on_turn_in_flight",
		"shim_turn_in_flight": shim, "turn_in_flight": own,
	}))
}

// clearShimLiveLocked drops the shim's statement because the shim stated a
// change, and re-judges freeness. WHY names the change. It reports whether a
// statement stood.
func (w *watcher) clearShimLiveLocked(why string) bool {
	if w.shimLive == nil {
		return false
	}
	cleared := *w.shimLive
	w.shimLive = nil
	w.log.Info("daemon.sessionwatcher.shim_live_cleared", "the shim stated a change to the work it refused a stand-down over; its statement no longer holds the workspace busy", dlog.Merge(cleared.context(), dlog.Context{
		"why": why,
	}))
	w.signalFreenessLocked()
	return true
}

// shimTurnEndedLocked clears a statement naming TURN, which just ended.
func (w *watcher) shimTurnEndedLocked(turn ids.TurnID) {
	if w.shimLive == nil || w.shimLive.Turn == nil || *w.shimLive.Turn != turn {
		return
	}
	w.clearShimLiveLocked("named_turn_ended")
}

// shimStatedIdleLocked clears a statement that named no turn once the shim's
// own session updates state what its refusal counted all gone: no live-work
// level and an idle vendor (the shim's stand-down blockers less the turn).
// SOURCE names the update.
func (w *watcher) shimStatedIdleLocked(source string) {
	if w.shimLive == nil || w.shimLive.Turn != nil {
		return
	}
	if len(w.level) != 0 || w.vendorBusy {
		return
	}
	w.clearShimLiveLocked(source)
}

// reannouncedShimLiveLocked holds the shim's statement to its re-announced
// facts, the shim's newest whole statement of what runs in it:
//
//   - a turn in flight the watcher does not hold is the same disagreement as
//     a refusal naming it, taken the same way;
//   - the turn the statement already names keeps it;
//   - facts that leave the session free (no turn, no live work, an idle
//     vendor) clear it;
//   - any other facts replace it.
//
// A statement standing after it keeps the caller's freeness judgement from
// raising an edge on the watcher's own reading.
func (w *watcher) reannouncedShimLiveLocked(started *conversationv1.SessionStarted) {
	stated := shimLiveOf(started.GetTurnInFlight(), len(started.GetLiveWork()), started.GetVendorActivity(), w.clock.Now(), shimLiveReannounced)
	held := stated.Turn != nil && w.turn != nil && *w.turn == *stated.Turn
	switch {
	case stated.Turn != nil && !held:
		if w.shimLive != nil && w.shimLive.Turn != nil && *w.shimLive.Turn == *stated.Turn {
			return
		}
		w.takeShimLiveLocked(stated)
	case w.shimLive == nil:
	case stated.Turn != nil && w.shimLive.Turn != nil && *w.shimLive.Turn == *stated.Turn:
	case stated.Turn == nil && stated.LiveWork == 0 && !stated.VendorBusy:
		w.clearShimLiveLocked("reannounced_free")
	default:
		w.shimLive = &stated
		w.log.Info("daemon.sessionwatcher.shim_live_restated", "the shim's re-announcement restates the work live in it; its statement replaces the one held", stated.context())
	}
}
