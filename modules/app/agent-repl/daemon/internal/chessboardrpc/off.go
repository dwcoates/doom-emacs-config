package chessboardrpc

import (
	"context"
	"fmt"
	"net/http"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/features"
	"agent-repld/internal/unconfigured"
)

// OffReason is the line an off daemon's board draws in place of the widget.
var OffReason = "Chess boards are off: " + features.EnvChesscom + " is not on."

// Off is the chess boards of a daemon whose Chess.com features are off
// (features.Set.Chesscom): no chess board service is dialled, and every board
// a feed holds (one drawn before the features were turned off) is drawn
// unavailable, naming the variable. Meeting one tells its workspace through
// the Configuration Monitor.
type Off struct{}

// Board answers s's bubble, unavailable, and reports the off features to
// GAPS, the Gaps of the workspace whose feed holds the board.
func (Off) Board(s Session, gaps unconfigured.Gaps) *frontendv1.FeedChessBoard {
	gaps.Unconfigured(&agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_ChesscomFeatures{
		ChesscomFeatures: &agentreplv1.UnconfiguredChesscomFeatures{Refused: "drawing the chess board of the CEE session " + s.ID},
	}})
	return offBubble(s)
}

// View answers s's bubble, unavailable: an off board never changes.
func (Off) View(s Session) *frontendv1.FeedChessBoard {
	return offBubble(s)
}

// Run waits out CTX: an off board never changes, so nothing is re-published.
func (Off) Run(ctx context.Context, _ func([]Session)) error {
	<-ctx.Done()
	return nil
}

// InspectSquare refuses every click: no off board ever mounts its widget, so
// a click reaches here only from a page drawn before the features were
// turned off, which is answered as an unreachable backend.
func (Off) InspectSquare(context.Context, Session, int64, uint32) ([]byte, error) {
	return nil, fmt.Errorf("%w: %s", ErrBackend, OffReason)
}

// ServeHTTP answers every widget bundle file 404: an off board mounts no
// widget, so no page asks for one.
func (Off) ServeHTTP(w http.ResponseWriter, _ *http.Request) {
	http.Error(w, OffReason, http.StatusNotFound)
}

func offBubble(s Session) *frontendv1.FeedChessBoard {
	return &frontendv1.FeedChessBoard{Heading: headingFor(s), State: unavailableArm(OffReason)}
}
