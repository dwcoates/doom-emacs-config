package promptqueue

import (
	"context"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// THE ONE DOOR A TURN CLOSES THROUGH. The queue owns the turn rows, and every
// close of one — a vendor terminal, a shim that died on its own, an adoption
// or a boot finding a turn nobody saw end, a teardown, a displaced turn put
// back — comes through the three functions in this file, which close the
// durable row AND tell the feed (feed.Resolver.OnTurnClosed) in one step.
// Neither happens without the other, so every turn that ends has an ending
// row: the feed draws one from the close unless the turn's own terminal
// already did.
//
// THE FEED IS TOLD EVEN WHEN THE DURABLE WRITE FAILS. The turn has ended
// either way, and a feed left showing it running is the defect this door
// exists to make impossible; the failed write is recorded at ERROR and handed
// back. doorguard_test.go fails any other production site that closes a turn.
//
// EVERY CLOSE ALSO OWES THE BRANCH A RECOUNT: the turn may have committed, and
// the roster's detail panel states the count as of the last turn. EVERY CLOSE
// ALSO MOVES THE ROSTER'S WHEN-COLUMN, which counts from the last turn end,
// AND THE KEEP-ALIVE KEEPER'S CACHE CLOCK, read off the same closed rows.
// turnClosed is the one place all three paths say so, beside the feed's ending,
// and every path reaches it only after its durable write.

// closeTurn closes one turn's row with HOW and draws its ending.
func (q *queue) closeTurn(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID, how wsm.TurnClose, log dlog.Logger) error {
	at := q.deps.Now()
	err := q.deps.DB.CloseTurn(ctx, turn, at, how)
	if err != nil {
		log.Error(opTurnEnded, "could not stamp the turn's close; its ending is drawn regardless", dlog.Context{
			"turn": string(turn), "close": how.String(), "cause": err.Error(),
		})
		err = fmt.Errorf("close turn %q on %q: %w", turn, ws, err)
	} else {
		// THE DURABLE CLOSE IS ON THE RECORD. The session watcher's
		// `turn_ended` is written when the terminal is routed, before this
		// write, so it cannot say the row is closed; this one can.
		log.Debug(opTurnEnded, "stamped the turn's close", dlog.Context{
			"turn": string(turn), "close": how.String(),
		})
	}
	q.turnClosed(ws, turn, wsm.RecordedClose{How: how, At: at}, func() (dlog.Logger, bool) { return log, true })
	return err
}

// turnClosed is what every close of a turn's row is followed by: the feed
// draws its ending, a context cut riding the turn retires, a stopping mark
// naming it clears (stopping.go), the branch is
// owed a recount, and the keep-alive keeper re-times the next beat from the
// cache clock the close moved.
func (q *queue) turnClosed(ws ids.WorkspaceID, turn ids.TurnID, close wsm.RecordedClose, log func() (dlog.Logger, bool)) {
	q.deps.Feed.OnTurnClosed(ws, turn, close)
	q.retireCutIf(ws, turn, log)
	q.retireStoppingIf(ws, turn, log)
	q.deps.Commits.TurnClosed(ws)
	q.deps.CacheClocks.TurnClosed(ws)
}

// CloseOrphans closes, in one transaction, every turn of a workspace that has
// no terminal -- a turn cut under its session closes as killed and draws
// "interrupted", one whose submission was never accepted stays orphaned (wsm
// store.CloseOrphans) -- and draws each one's ending. See the Queue interface.
func (q *queue) CloseOrphans(ctx context.Context, ws ids.WorkspaceID, at time.Time, cut wsm.OrphanCut) (wsm.OrphanReport, error) {
	report, err := q.deps.DB.CloseOrphans(ctx, ws, at, cut)
	if err != nil {
		// NOTHING WAS CLOSED: the transaction is whole or nothing, so no
		// ending is owed and none is drawn. The caller records the failure.
		return wsm.OrphanReport{}, fmt.Errorf("close the orphaned turns of %q: %w", ws, err)
	}
	for _, turn := range report.Turns {
		how, ok := report.How[turn]
		if !ok {
			how = wsm.CloseOrphaned
			if log, err := q.logger(ctx, ws); err == nil {
				log.Error(opTurnEnded, "the store closed a turn without saying how; its ending is drawn as orphaned",
					dlog.Context{"turn": string(turn)})
			}
		}
		q.turnClosed(ws, turn, wsm.RecordedClose{How: how, At: report.At}, q.workspaceLog(ctx, ws))
	}
	return report, nil
}

// ClaimDisplacedTurn takes a displaced turn's mark exclusively and, when the
// turn was still open, closes it as orphaned and draws that ending. See the
// Queue interface.
func (q *queue) ClaimDisplacedTurn(ctx context.Context, ws ids.WorkspaceID, turn, resubmittedAs ids.TurnID) (bool, error) {
	at := q.deps.Now()
	claim, err := q.deps.DB.ClaimDisplacedTurn(ctx, turn, resubmittedAs, at)
	if err != nil {
		return false, fmt.Errorf("claim the displaced turn %q on %q: %w", turn, ws, err)
	}
	if claim.Closed {
		q.turnClosed(ws, turn, wsm.RecordedClose{How: wsm.CloseOrphaned, At: at}, q.workspaceLog(ctx, ws))
	}
	return claim.Claimed, nil
}
