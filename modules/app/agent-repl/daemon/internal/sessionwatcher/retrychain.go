package sessionwatcher

import (
	"context"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// retryLink is where one promised failure's retry chain went: the turn that
// ended next on the session, which continues its work, or the chain's
// abandonment (conversation.v1.SessionVendorErrorRetryAbandoned), which left
// its failure standing. MOVED closes once either is set, and neither is set
// twice.
type retryLink struct {
	next      *ids.TurnID
	abandoned bool
	moved     chan struct{}
}

// moveRetryChainLocked moves the session's retry chain at TURN's end, inside
// turnEndedLocked's one door, so a waiter answered TURN's close reads its
// link already in place. The turn ending next after a promised failure
// continues that failure's work, whichever prompt opened it: the shim's
// retry, or a prompt submitted meanwhile, which takes the session and is
// what the retry would have continued. A turn that failed with a retry
// promised opens a link of its own. A folded or withdrawn prompt never ran a
// turn of its own, so it moves nothing.
func (w *watcher) moveRetryChainLocked(turn ids.TurnID, how TurnClose, retryPromised bool) {
	if how == wsm.CloseFolded || how == wsm.CloseWithdrawn {
		return
	}
	if w.retryAwaited != nil && *w.retryAwaited != turn {
		failed := *w.retryAwaited
		w.retryAwaited = nil
		if link, ok := w.retryChains[failed]; ok {
			next := turn
			link.next = &next
			close(link.moved)
			w.log.Info("daemon.sessionwatcher.retry_chain_moved", "the turn that ended after a failure agent-repl retries continues its work", dlog.Context{
				"failed_turn": string(failed), "turn_id": string(turn), "close": how.String(), "retry_promised": retryPromised,
			})
		}
	}
	if !retryPromised {
		return
	}
	link := &retryLink{moved: make(chan struct{})}
	w.retryChains[turn] = link
	// THE ABANDONMENT MAY HAVE COME FIRST: it rides the session stream and
	// the terminal the main watch, with no order between the two.
	if cause, early := w.takeEarlyAbandonLocked(turn); early {
		link.abandoned = true
		close(link.moved)
		w.log.Info("daemon.sessionwatcher.retry_chain_abandoned", "the retry agent-repl promised a failed turn was never made; the failure ends its work", dlog.Context{
			"failed_turn": string(turn), "cause": cause, "before_terminal": true,
		})
		return
	}
	awaited := turn
	w.retryAwaited = &awaited
	w.log.Info("daemon.sessionwatcher.retry_chain_opened", "the turn failed with a retry agent-repl promised; its work ends with the retry's", dlog.Context{
		"turn_id": string(turn),
	})
}

// earlyAbandon is an abandonment that named a turn whose terminal had not
// been routed yet.
type earlyAbandon struct {
	turn  ids.TurnID
	cause string
}

// takeEarlyAbandonLocked takes the abandonment of TURN that arrived before
// its terminal, if one did.
func (w *watcher) takeEarlyAbandonLocked(turn ids.TurnID) (string, bool) {
	for i, early := range w.earlyAbandons {
		if early.turn == turn {
			w.earlyAbandons = append(w.earlyAbandons[:i], w.earlyAbandons[i+1:]...)
			return early.cause, true
		}
	}
	return "", false
}

// abandonRetryLocked ends FAILED's chain without its retry, as the shim's
// abandonment states: the failure stands as the chain's end. An abandonment
// naming a turn whose terminal is still to come is kept for that terminal;
// one naming a turn whose chain already moved, or that ended without a
// promise, changes nothing.
func (w *watcher) abandonRetryLocked(failed ids.TurnID, cause string) {
	link, ok := w.retryChains[failed]
	if _, ended := w.closedTurns[failed]; !ended {
		// Kept for the terminal still to come (moveRetryChainLocked), as
		// many as the closed turns remembered.
		w.earlyAbandons = append(w.earlyAbandons, earlyAbandon{turn: failed, cause: cause})
		if len(w.earlyAbandons) > closedTurnMemory {
			w.earlyAbandons = w.earlyAbandons[1:]
		}
		w.log.Debug("daemon.sessionwatcher.retry_chain_abandon_early", "an abandoned retry named a turn whose terminal is still to come; it is kept for that terminal", dlog.Context{
			"failed_turn": string(failed),
		})
		return
	}
	if !ok || link.next != nil || link.abandoned {
		w.log.Debug("daemon.sessionwatcher.retry_chain_abandon_ignored", "an abandoned retry named no chain still awaiting its retry", dlog.Context{
			"failed_turn": string(failed), "known": ok,
		})
		return
	}
	link.abandoned = true
	close(link.moved)
	if w.retryAwaited != nil && *w.retryAwaited == failed {
		w.retryAwaited = nil
	}
	w.log.Info("daemon.sessionwatcher.retry_chain_abandoned", "the retry agent-repl promised a failed turn was never made; the failure ends its work", dlog.Context{
		"failed_turn": string(failed), "cause": cause,
	})
}

// AwaitTurnSettled blocks until the work TURN was opened for ends, and
// reports how its last turn closed. A turn that ended any way but a failure
// agent-repl retries is its own end. One that failed with a retry promised
// ends with the turn that continues it, followed link by link, or with its
// failure once the chain is abandoned. Waits answer as AwaitTurnEnd's do; the
// watcher closing under a chain still awaiting its next turn answers
// ErrWatcherClosed.
func (w *watcher) AwaitTurnSettled(ctx context.Context, turn ids.TurnID) (TurnClose, error) {
	for {
		how, err := w.AwaitTurnEnd(ctx, turn)
		if err != nil {
			return how, err
		}
		w.mu.Lock()
		link := w.retryChains[turn]
		w.mu.Unlock()
		if link == nil {
			return how, nil
		}
		select {
		case <-link.moved:
		case <-ctx.Done():
			return 0, ctx.Err()
		case <-w.ctx.Done():
			select {
			case <-link.moved:
			default:
				return 0, ErrWatcherClosed
			}
		}
		w.mu.Lock()
		next, abandoned := link.next, link.abandoned
		w.mu.Unlock()
		if abandoned {
			return how, nil
		}
		turn = *next
	}
}
