package promptqueue

import (
	"context"
	"fmt"
	"sync"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// AN ACT ITS CALLER AWAITS ANSWERS ONCE THE SESSION HAS APPLIED IT
// (Act.AwaitApplied). An act submitted while work stands ahead of it is held,
// in order with the prompts around it, and SubmitSessionAct used to answer
// the moment it was held: a caller that went on as though the act had been
// made acted ahead of it. A merge's enqueue switch to Sonnet was the case
// (2026-11-30): a switch held behind work ahead of it answered at once, the
// merge went in line, and the merge's hold then kept the switch from the
// session until the merge was evicted or began rebasing, so every keep-alive
// meanwhile ran on the model the workspace was leaving.
//
// The awaited act's held entry is its turn, and the wait ends on that turn's
// one terminal edge: the act applied (deliver), or the entry retired without
// being applied (retireHold, retireHolds), which every retirement of a held
// entry goes through.

// actWaits are the callers waiting on their held acts, by the act's turn.
// Its own lock is a leaf: nothing is called while it is held.
type actWaits struct {
	mu      sync.Mutex
	waiting map[ids.TurnID]chan error
}

// await registers a wait on TURN's act, answered by settle.
func (w *actWaits) await(turn ids.TurnID) <-chan error {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.waiting == nil {
		w.waiting = map[ids.TurnID]chan error{}
	}
	answer := make(chan error, 1)
	w.waiting[turn] = answer
	return answer
}

// forget drops TURN's wait, answered by nothing.
func (w *actWaits) forget(turn ids.TurnID) {
	w.mu.Lock()
	defer w.mu.Unlock()
	delete(w.waiting, turn)
}

// settle answers TURN's wait with ERR, nil when the act was applied. A turn
// nobody waits on is a no-op: most held entries are awaited by no one.
func (w *actWaits) settle(turn ids.TurnID, err error) {
	w.mu.Lock()
	defer w.mu.Unlock()
	answer, ok := w.waiting[turn]
	if !ok {
		return
	}
	delete(w.waiting, turn)
	answer <- err
}

// errRetiredUnapplied is the answer of an awaited act whose held entry was
// retired WHY (a drop, a rollback, a clear at the cold gate) before the
// session applied it.
func errRetiredUnapplied(turn ids.TurnID, why string) error {
	return fmt.Errorf("the held act %s was retired %s without being applied", turn, why)
}

// settleRetired answers the waits on TURNS, whose held entries were retired
// WHY: applied when WHY is a delivery, which deliver already answered, and
// otherwise not applied.
func (q *queue) settleRetired(turns []ids.TurnID, why string) {
	for _, turn := range turns {
		if why == tombstoneDelivered {
			q.actWaits.settle(turn, nil)
			continue
		}
		q.actWaits.settle(turn, errRetiredUnapplied(turn, why))
	}
}

// retireHold tombstones one held entry WHY and answers a wait on its act. It
// is the one path a single held entry is retired by.
func (q *queue) retireHold(ctx context.Context, turn ids.TurnID, why wsm.Tombstone) error {
	if err := q.deps.DB.TombstoneHeldPrompt(ctx, turn, why); err != nil {
		return err
	}
	q.settleRetired([]ids.TurnID{turn}, why.Kind)
	return nil
}

// retireHolds tombstones TURNS WHY in one write, all or nothing, and answers
// the waits on their acts. It is the one path several held entries are
// retired by.
func (q *queue) retireHolds(ctx context.Context, turns []ids.TurnID, why wsm.Tombstone) error {
	if err := q.deps.DB.TombstoneHeldPrompts(ctx, turns, why); err != nil {
		return err
	}
	q.settleRetired(turns, why.Kind)
	return nil
}

// awaitApplied waits on ANSWER, the wait registered for the held act TURN,
// until the session applies it or its entry is retired, or until CTX ends,
// which forgets the wait.
func (q *queue) awaitApplied(ctx context.Context, turn ids.TurnID, answer <-chan error, log dlog.Logger) error {
	log.Info(opAct, "the act is held; its caller waits for the session to apply it", dlog.Context{"held_turn": string(turn)})
	if q.onActAwait != nil {
		q.onActAwait()
	}
	select {
	case err := <-answer:
		return err
	case <-ctx.Done():
		q.actWaits.forget(turn)
		return fmt.Errorf("waiting for the held act %s to be applied: %w", turn, context.Cause(ctx))
	}
}
