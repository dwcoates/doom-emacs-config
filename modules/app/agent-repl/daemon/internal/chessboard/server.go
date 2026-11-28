package chessboard

import (
	"context"
	"errors"
	"net"
	"net/http"
	"time"

	"connectrpc.com/connect"

	chessboardv1 "agentrepl/proto/chessboard/v1"
	"agentrepl/proto/chessboard/v1/chessboardv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cserver"
	"agent-repld/internal/inflight"
)

// Operations the server's records carry.
const (
	opRPCServe = "daemon.chessboard.rpc"
	opRPCWatch = "daemon.chessboard.rpc.watch"
)

// ReadHeaderTimeout bounds a client's request headers on the unix socket. The
// only caller is the local daemon, so this bound only ever ends a connection
// that is stuck. It is the bound persistent-wifi's server holds on the same
// transport (internal/wifirpc.readHeaderTimeout): connect-to-first-response
// took at worst 1.31ms over 300 fresh connections on 2026-11-26, and 100ms is
// five times a 20ms stall a gate's host load makes plausible.
const ReadHeaderTimeout = 100 * time.Millisecond

// errDraining refuses a watch asked of a server that is shutting down.
var errDraining = errors.New("chessboard: the chess board service is shutting down")

// Server serves chessboard.v1.ChessBoard over Connect.
//
// LOGGING OWNERSHIP. Boards records every resolution, click and bundle read
// where it happens. This layer records only a request it refuses (at ERROR)
// and a watch's end (at DEBUG), and never re-records what Boards did.
type Server struct {
	boards *Boards
	log    dlog.Logger
	h2c    *h2cserver.Server
}

var _ chessboardv1connect.ChessBoardHandler = (*Server)(nil)

// NewServer builds a Server over boards. Both are required.
func NewServer(boards *Boards, log dlog.Logger) *Server {
	if boards == nil || log == nil {
		panic("chessboard: a boards and a logger are required")
	}
	s := &Server{boards: boards, log: log}
	mux := http.NewServeMux()
	path, handler := chessboardv1connect.NewChessBoardHandler(s)
	mux.Handle(path, handler)
	s.h2c = h2cserver.New(mux, ReadHeaderTimeout, nil)
	return s
}

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error { return s.h2c.Serve(ln) }

// Shutdown ends every change watch in flight, whose caller watches again, and
// drains the remaining requests within ctx.
func (s *Server) Shutdown(ctx context.Context) error { return s.h2c.Shutdown(ctx) }

// GetBoard answers a board's state and starts its resolution. A request that
// names no session or no game is refused as an answer and recorded.
func (s *Server) GetBoard(
	_ context.Context,
	req *connect.Request[chessboardv1.GetBoardRequest],
) (*connect.Response[chessboardv1.GetBoardResponse], error) {
	session, err := SessionOf(req.Msg.GetBoardSession())
	if err != nil {
		s.log.Error(opRPCServe, "refused a board request that names no session or no game", dlog.Context{"cause": err.Error()})
		return connect.NewResponse(&chessboardv1.GetBoardResponse{Result: &chessboardv1.GetBoardResponse_Error{
			Error: &chessboardv1.GetBoardError{Cause: &chessboardv1.GetBoardError_InvalidSession{
				InvalidSession: &chessboardv1.GetBoardErrorInvalidSession{DetailText: err.Error()},
			}},
		}}), nil
	}
	return connect.NewResponse(&chessboardv1.GetBoardResponse{Result: &chessboardv1.GetBoardResponse_Success{
		Success: &chessboardv1.GetBoardSuccess{BoardState: s.boards.Board(session)},
	}}), nil
}

// WatchChanges sends the opened message, then every board whose state
// changes, until the caller goes away or the server drains.
func (s *Server) WatchChanges(
	ctx context.Context,
	_ *connect.Request[chessboardv1.WatchChangesRequest],
	stream *connect.ServerStream[chessboardv1.WatchChangesResponse],
) error {
	// A watch asked of a draining server is refused with Unavailable, so its
	// caller reopens on the service that replaces this one.
	select {
	case <-s.h2c.Draining():
		return connect.NewError(connect.CodeUnavailable, errDraining)
	default:
	}
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	watcher := s.boards.Watch()
	defer watcher.Close()
	inflight.Standing(func() {
		select {
		case <-s.h2c.Draining():
			cancel()
		case <-ctx.Done():
		}
	})
	// THE OPENED MESSAGE IS SENT AFTER THE WATCH IS REGISTERED: a caller that
	// asks for the boards it holds after receiving it loses no change.
	if err := stream.Send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Opened{Opened: &chessboardv1.WatchChangesOpened{}}}); err != nil {
		s.log.Debug(opRPCWatch, "a change watch ended before it opened: its caller is gone", dlog.Context{"cause": err.Error()})
		return err
	}
	for {
		changes, err := watcher.Changed(ctx)
		if err != nil {
			s.log.Debug(opRPCWatch, "a change watch ended", dlog.Context{"cause": err.Error()})
			return nil
		}
		for _, change := range changes {
			changed := &chessboardv1.WatchChangesChanged{BoardSession: change.Session.Named(), BoardState: change.State}
			if err := stream.Send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Changed{Changed: changed}}); err != nil {
				s.log.Debug(opRPCWatch, "a change watch ended: its caller is gone", dlog.Context{"cause": err.Error()})
				return err
			}
		}
	}
}

// InspectSquare relays a square click to cee-webapp and answers what it said.
func (s *Server) InspectSquare(
	ctx context.Context,
	req *connect.Request[chessboardv1.InspectSquareRequest],
) (*connect.Response[chessboardv1.InspectSquareResponse], error) {
	session, err := SessionOf(req.Msg.GetBoardSession())
	if err != nil {
		s.log.Error(opRPCServe, "refused a square click that names no session or no game", dlog.Context{"cause": err.Error()})
		return nil, connect.NewError(connect.CodeInvalidArgument, err)
	}
	answer, err := s.boards.InspectSquare(ctx, session, req.Msg.GetGamePoint(), req.Msg.GetSquare())
	resp := &chessboardv1.InspectSquareResponse{}
	switch {
	case errors.Is(err, ErrSessionGone):
		resp.Result = &chessboardv1.InspectSquareResponse_Error{Error: &chessboardv1.InspectSquareError{
			Cause: &chessboardv1.InspectSquareError_SessionGone{SessionGone: &chessboardv1.InspectSquareErrorSessionGone{DetailText: err.Error()}},
		}}
	case errors.Is(err, ErrBackend):
		resp.Result = &chessboardv1.InspectSquareResponse_Error{Error: &chessboardv1.InspectSquareError{
			Cause: &chessboardv1.InspectSquareError_BackendUnreachable{BackendUnreachable: &chessboardv1.InspectSquareErrorBackendUnreachable{DetailText: err.Error()}},
		}}
	case err != nil:
		// InspectSquare's contract wraps every failure in one of the two above.
		panic("chessboard: InspectSquare answered an error outside its contract: " + err.Error())
	default:
		resp.Result = &chessboardv1.InspectSquareResponse_Success{Success: &chessboardv1.InspectSquareSuccess{CeeSquareEventsResponse: answer}}
	}
	return connect.NewResponse(resp), nil
}

// ReadBundleFile answers one file of the current widget build.
func (s *Server) ReadBundleFile(
	_ context.Context,
	req *connect.Request[chessboardv1.ReadBundleFileRequest],
) (*connect.Response[chessboardv1.ReadBundleFileResponse], error) {
	content, err := s.boards.ReadBundleFile(req.Msg.GetWidgetStamp(), req.Msg.GetFileName())
	resp := &chessboardv1.ReadBundleFileResponse{}
	switch {
	case errors.Is(err, ErrBundleNotServed):
		built, _ := s.boards.backend.builtWidget()
		resp.Result = &chessboardv1.ReadBundleFileResponse_Error{Error: &chessboardv1.ReadBundleFileError{
			Cause: &chessboardv1.ReadBundleFileError_NotServed{NotServed: &chessboardv1.ReadBundleFileErrorNotServed{CurrentWidgetStamp: built.widgetStamp}},
		}}
	case errors.Is(err, ErrBundleMissing):
		resp.Result = &chessboardv1.ReadBundleFileResponse_Error{Error: &chessboardv1.ReadBundleFileError{
			Cause: &chessboardv1.ReadBundleFileError_Missing{Missing: &chessboardv1.ReadBundleFileErrorMissing{DetailText: err.Error()}},
		}}
	case err != nil:
		panic("chessboard: ReadBundleFile answered an error outside its contract: " + err.Error())
	default:
		resp.Result = &chessboardv1.ReadBundleFileResponse_Success{Success: &chessboardv1.ReadBundleFileSuccess{Content: content}}
	}
	return connect.NewResponse(resp), nil
}
