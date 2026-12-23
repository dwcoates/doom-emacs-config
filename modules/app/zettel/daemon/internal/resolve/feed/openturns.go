package feed

import (
	"zettel/daemon/internal/dlog"
)

// A TURN AN EARLIER DAEMON OPENED IS DRAWN FROM ITS RECORD. The prompt queue
// hands the feed a turn's address and sender as it records the turn
// (AddressTurn, SenderTurn), and a replay reads them back for the turns its
// page names (Deps.TurnAddresses, Deps.TurnSenders). A turn still open across
// a restart is neither: the daemon that recorded it is gone, and its rows can
// first arrive live after every replay -- a prompt the vendor folds into the
// running turn writes its row only at the fold. So prime reads the
// workspace's open turns (Deps.OpenTurns) and the state takes each one's
// address and sender from them, into the very tables the live draw consults.
// A turn's address and sender never change, so a turn this process recorded
// too is taken twice from one fact.

// restoreOpenTurns installs the address and sender of every turn prime found
// open. A FAILED READ IS RECORDED at ERROR, NEVER SWALLOWED, and installs
// nothing: such a turn draws on the root feed, and an agent-sent prompt of it
// is headed by a workspace the daemon cannot name (promptHeader).
func (r *resolver) restoreOpenTurns(s *wsState, primed *primedWorkspace) {
	if primed.openTurnsErr != nil {
		r.logger(s.id).Error("daemon.feed.open_turns_unreadable",
			"the workspace's open turns could not be read; a turn an earlier daemon opened draws on the root feed, and its agent-sent prompt is headed by a workspace the daemon cannot name",
			dlog.Context{"cause": primed.openTurnsErr.Error()})
		return
	}
	for _, t := range primed.openTurns {
		s.addressTurn(t.ID, t.Address)
		s.senderTurn(t.ID, t.SentBy)
	}
	if len(primed.openTurns) > 0 {
		r.logger(s.id).Info("daemon.feed.open_turns_restored",
			"the address and sender of each turn open at this process's start were taken from their records",
			dlog.Context{"turns": len(primed.openTurns)})
	}
}
