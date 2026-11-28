// Package chessboard is the chess board service's core: it resolves each
// board of a CEE CLI session's game, as the CEE CLI webapp's own widget
// (@chesscom/cee-web-widget) draws it.
//
// agent-repl ONLY RENDERS THE WIDGET. This package reads no chess data. It
// owns the widget's backend end to end — finding the explanation-engine
// checkout, building the widget and cee-webapp from it, starting cee-webapp
// through `gns cee debug webapp`, and asking cee-webapp for the widget's data
// and for a clicked square's answer — and keeps each board's state as
// chessboard.v1.BoardState. The daemon (internal/chessboardrpc) draws that
// state into the feed; this package knows nothing of the feed.
//
// It is the service's closure: it imports no core proto package
// (services/AGENTS.md, "An auxiliary service is isolated from the daemon").
//
// Design record: docs/protobuf-design/chessboard.md.
package chessboard

import (
	"errors"

	chessboardv1 "agentrepl/proto/chessboard/v1"
)

// Session is a CEE CLI session and the game loaded in it, the pair every
// board names. Comparable, so it keys a board's state.
type Session struct {
	// ID is the CEE CLI daemon's session id.
	ID string
	// GameID is the liveness token of the game the board was asked for.
	GameID string
}

// ErrNoSession is a board named with no session id or no game id.
var ErrNoSession = errors.New("chessboard: the board names no session or no game")

// SessionOf reads the session a call named. It answers ErrNoSession when
// either id is empty: such a call names no board.
func SessionOf(named *chessboardv1.BoardSession) (Session, error) {
	s := Session{ID: named.GetCeeSessionId(), GameID: named.GetCeeGameId()}
	if s.ID == "" || s.GameID == "" {
		return Session{}, ErrNoSession
	}
	return s, nil
}

// Named is the proto form of a session.
func (s Session) Named() *chessboardv1.BoardSession {
	return &chessboardv1.BoardSession{CeeSessionId: s.ID, CeeGameId: s.GameID}
}
