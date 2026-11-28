// Package chessboardrpc is the daemon's side of the chess board service
// (cmd/agent-repl-chessboard, chessboard.v1.ChessBoard): the feed's chess
// boards and the square clicks pass through it to the service.
//
// THE DAEMON HOLDS NO CHESS LOGIC. The service builds and runs cee-webapp and
// owns each board's state. This package translates that state one to one into
// the feed's frontend.v1.FeedChessBoard, mints and reads the square token a
// frontend echoes back, composes the board's heading, and serves the widget
// bundle the service reads for it on the daemon's own origin. It is the
// passthrough services/AGENTS.md describes: its messages mirror the
// service's on purpose and are not a consolidation candidate.
//
// Design record: docs/protobuf-design/chessboard.md.
package chessboardrpc

import (
	chessboardv1 "agentrepl/proto/chessboard/v1"
	"encoding/base64"
	"errors"
	"fmt"
	"strings"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
)

// Session is a CEE CLI session and the game loaded in it, the pair every
// board names. Comparable, so it keys a board's state.
type Session struct {
	// ID is the CEE CLI daemon's session id.
	ID string
	// GameID is the liveness token of the game the board was asked for.
	GameID string
}

// SessionOf reads the session a board call named. ok is false when either
// value is empty: such a call names no session.
func SessionOf(named *conversationv1.AgentChessBoardSession) (Session, bool) {
	s := Session{ID: named.GetSessionId(), GameID: named.GetGameId()}
	return s, s.ID != "" && s.GameID != ""
}

// tokenVersion leads every square token, so a token this daemon cannot read
// is refused rather than misread.
const tokenVersion = "v1"

// ErrMalformedToken is a square token this daemon did not mint.
var ErrMalformedToken = errors.New("chessboardrpc: the square token is malformed")

// Token mints the board's square token: what a square click hands back.
func (s Session) Token() *frontendv1.FeedChessBoardSquareToken {
	enc := base64.RawURLEncoding
	return &frontendv1.FeedChessBoardSquareToken{
		Value: tokenVersion + "." + enc.EncodeToString([]byte(s.ID)) + "." + enc.EncodeToString([]byte(s.GameID)),
	}
}

// SessionFromToken decodes a square token back into its session.
func SessionFromToken(token *frontendv1.FeedChessBoardSquareToken) (Session, error) {
	parts := strings.Split(token.GetValue(), ".")
	if len(parts) != 3 || parts[0] != tokenVersion {
		return Session{}, fmt.Errorf("%w: %q", ErrMalformedToken, token.GetValue())
	}
	enc := base64.RawURLEncoding
	id, err := enc.DecodeString(parts[1])
	if err != nil {
		return Session{}, fmt.Errorf("%w: session id: %v", ErrMalformedToken, err)
	}
	game, err := enc.DecodeString(parts[2])
	if err != nil {
		return Session{}, fmt.Errorf("%w: game id: %v", ErrMalformedToken, err)
	}
	s := Session{ID: string(id), GameID: string(game)}
	if s.ID == "" || s.GameID == "" {
		return Session{}, fmt.Errorf("%w: it names no session", ErrMalformedToken)
	}
	return s, nil
}

// named is the service's proto form of a session.
func (s Session) named() *chessboardv1.BoardSession {
	return &chessboardv1.BoardSession{CeeSessionId: s.ID, CeeGameId: s.GameID}
}

// sessionOfBoard reads the session the service named.
func sessionOfBoard(named *chessboardv1.BoardSession) Session {
	return Session{ID: named.GetCeeSessionId(), GameID: named.GetCeeGameId()}
}
