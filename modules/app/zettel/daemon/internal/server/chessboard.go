package server

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/chessboardrpc"
	"zettel/daemon/internal/dlog"
)

// ChessSquares answers a feed chess board's square clicks
// (chessboardrpc.Boards.InspectSquare).
type ChessSquares interface {
	// InspectSquare answers cee-webapp's GetSquareEventsResponse for one square
	// of a board's game, whole. A failure wraps chessboardrpc.ErrSessionGone or
	// chessboardrpc.ErrBackend.
	InspectSquare(ctx context.Context, s chessboardrpc.Session, gamePoint int64, square uint32) ([]byte, error)
}

// InspectChessBoardSquare relays a square click on a feed chess board to the
// board's CEE backend, and hands its answer back whole for the widget.
func (s *server) InspectChessBoardSquare(
	ctx context.Context,
	req *connect.Request[zettelv1.InspectChessBoardSquareRequest],
) (*connect.Response[zettelv1.InspectChessBoardSquareResponse], error) {
	session, err := chessboardrpc.SessionFromToken(req.Msg.GetBoard())
	if err != nil {
		s.log.Info("daemon.server.inspect_chess_board_square", "refused a square click whose board token this daemon did not mint", dlog.Context{
			"cause": err.Error(),
		})
		return nil, connect.NewError(connect.CodeInvalidArgument, err)
	}
	answer, err := s.deps.ChessBoards.InspectSquare(ctx, session, req.Msg.GetGamePoint(), req.Msg.GetSquare())
	resp := &zettelv1.InspectChessBoardSquareResponse{}
	switch {
	case errors.Is(err, chessboardrpc.ErrSessionGone):
		resp.Result = &zettelv1.InspectChessBoardSquareResponse_Error{Error: &zettelv1.InspectChessBoardSquareError{
			Cause: &zettelv1.InspectChessBoardSquareError_SessionGone{SessionGone: &zettelv1.InspectChessBoardSquareSessionGone{
				Detail: err.Error(),
			}},
		}}
	case errors.Is(err, chessboardrpc.ErrBackend):
		resp.Result = &zettelv1.InspectChessBoardSquareResponse_Error{Error: &zettelv1.InspectChessBoardSquareError{
			Cause: &zettelv1.InspectChessBoardSquareError_BackendUnreachable{BackendUnreachable: &zettelv1.InspectChessBoardSquareBackendUnreachable{
				Detail: err.Error(),
			}},
		}}
	case err != nil:
		// InspectSquare's contract wraps every failure in one of the two above.
		panic(fmt.Sprintf("server: InspectSquare answered an error outside its contract: %v", err))
	default:
		resp.Result = &zettelv1.InspectChessBoardSquareResponse_Success{Success: &zettelv1.InspectChessBoardSquareSuccess{
			GetSquareEventsResponse: answer,
		}}
	}
	return connect.NewResponse(resp), nil
}
