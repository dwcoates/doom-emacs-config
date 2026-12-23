package promptqueue

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptorigin"
	"zettel/daemon/internal/resolve/feed"
)

// A JOIN A PREDECESSOR DAEMON SENT IS RESTORED FROM THE SESSION'S FACTS
// (2026-12-14, page-unload-retention: a daemon attached at 20:42, the session
// watcher restored a joining turn from the shim's facts, the queue restored
// nothing, and the fold eight minutes later was recorded at ERROR as a folded
// close for a turn the queue never sent to join, folded into nothing).
//
// The queue's joins live only in memory (addJoin), so they are rebuilt from
// the same facts the watcher restores its own from (restoreJoiningLocked):
// the watcher tells the queue of each restored join, in order, before it
// hands over any turn end, so the fold or end of a restored join always finds
// it here. RestoreHolds restores no join: it reads the durable holds, and a
// joining prompt's hold is already retired as delivered.
//
// A RESTORED JOIN IS REBUILT FROM THE DURABLE ROW IT WAS SENT FROM: its held
// prompt (a judged, flushed or released join), or, for a prompt delivered on
// arrival, which is never held, its turn record. One whose row cannot be read
// is recorded at ERROR and still restored, UNREAD: it is known to have been a
// join, so its fold or end is taken as any join's, with no invariant record;
// only a resubmission after the turn it folded into fails is impossible
// without its words, and that is recorded at ERROR where it is skipped
// (resubmitFolded).

// OnJoiningRestored implements sessionwatcher.LifecycleSink: TURN was sent to
// join INTO, the turn in flight, by a daemon before this one, and the
// session's facts name it still joining.
func (q *queue) OnJoiningRestored(ws ids.WorkspaceID, turn, into ids.TurnID) {
	ctx := context.Background()
	fields := dlog.Context{"turn": string(turn), "joined_turn": string(into)}
	log, err := q.logger(ctx, ws)
	if err != nil {
		// q.logger recorded the workspace it could not resolve; the join is
		// still restored, so its fold is met as the join it is.
		log = q.deps.Log.Global().With(dlog.Context{"workspace": string(ws)})
	}
	if q.holdsJoin(ws, turn) {
		log.Debug(opJoin, "the session's facts name a join this queue already holds; nothing is restored", fields)
		return
	}
	joined, err := q.restoredJoin(ctx, ws, turn, into)
	if err != nil {
		log.Error(opJoin, "could not read back the prompt a previous daemon sent to join the running turn; it is restored as a join it cannot resubmit", dlog.WithCause(fields, err))
		joined = joiningPrompt{turn: turn, into: into, unread: true}
	} else {
		log.Info(opJoin, "restored the prompt a previous daemon sent to join the running turn", dlog.Merge(fields, dlog.Context{"origin": joined.origin.String()}))
	}
	q.addJoin(ws, joined)
}

// holdsJoin reports whether TURN already waits as a join of WS.
func (q *queue) holdsJoin(ws ids.WorkspaceID, turn ids.TurnID) bool {
	q.mu.Lock()
	defer q.mu.Unlock()
	state, ok := q.states[ws]
	if !ok {
		return false
	}
	for _, joined := range state.joins {
		if joined.turn == turn {
			return true
		}
	}
	return false
}

// restoredJoin rebuilds the join of TURN into INTO from the durable row it was
// sent from: its held prompt, or the turn record of a prompt delivered on
// arrival.
func (q *queue) restoredJoin(ctx context.Context, ws ids.WorkspaceID, turn, into ids.TurnID) (joiningPrompt, error) {
	held, found, err := q.deps.DB.HeldPromptByTurn(ctx, turn)
	switch {
	case err != nil:
		return joiningPrompt{}, fmt.Errorf("read the held prompt of %q: %w", turn, err)
	case found && held.Workspace != ws:
		return joiningPrompt{}, fmt.Errorf("the held prompt of %q is %q's, not %q's", turn, held.Workspace, ws)
	case found:
		return joiningPrompt{turn: turn, into: into, said: held.Said, origin: promptorigin.Named(held.Origin), sentBy: held.SentBy}, nil
	}
	record, err := q.deps.DB.Turn(ctx, ws, turn)
	if err != nil {
		return joiningPrompt{}, fmt.Errorf("no held prompt names %q, and its turn record could not be read: %w", turn, err)
	}
	origin := promptorigin.Named(record.Origin)
	if !promptorigin.DeliveredOnArrival(origin) {
		return joiningPrompt{}, fmt.Errorf("no held prompt names %q, and its turn's origin %q is not one delivered on arrival", turn, record.Origin)
	}
	return joiningPrompt{turn: turn, into: into, said: feed.SaidText(record.Text), origin: origin, sentBy: record.SentBy}, nil
}
