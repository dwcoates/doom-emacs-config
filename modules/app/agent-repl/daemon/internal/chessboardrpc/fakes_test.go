package chessboardrpc

import (
	"context"
	"net"
	"net/http"
	"path/filepath"
	"sync"
	"testing"
	"time"

	"connectrpc.com/connect"

	chessboardv1 "agentrepl/proto/chessboard/v1"
	"agentrepl/proto/chessboard/v1/chessboardv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cserver"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// testWait bounds a test's wait on a local unix socket exchange: each takes
// well under a millisecond.
const testWait = 5 * time.Second

// fakeService is a chessboard.v1.ChessBoard whose answers a test scripts.
type fakeService struct {
	chessboardv1connect.UnimplementedChessBoardHandler

	mu sync.Mutex
	// asked is every board asked for, in order.
	asked []Session
	// askSignal receives one value per GetBoard answered, so a test waits for
	// an ask instead of guessing when it lands.
	askSignal chan struct{}
	// answer is the state a GetBoard announces on the open watch, by session;
	// a missing session announces nothing, as a real service announces a
	// board's state as it stands.
	answer map[Session]*chessboardv1.BoardState
	// send is the open watch's sender, nil while no watch is open; sendMu
	// serializes sends on it, since an ask's announcement and the watch's own
	// script may send at once.
	send   func(*chessboardv1.WatchChangesResponse) error
	sendMu sync.Mutex
	// getBoard, when set, answers GetBoard instead.
	getBoard func(*chessboardv1.GetBoardRequest) (*chessboardv1.GetBoardResponse, error)
	// watch is each watch the service is asked for: it is handed the stream
	// and ends the watch by returning.
	watch func(ctx context.Context, send func(*chessboardv1.WatchChangesResponse) error) error
	// watches counts the watches opened.
	watches int
	inspect func(*chessboardv1.InspectSquareRequest) (*chessboardv1.InspectSquareResponse, error)
	bundle  func(*chessboardv1.ReadBundleFileRequest) (*chessboardv1.ReadBundleFileResponse, error)
}

func (f *fakeService) GetBoard(_ context.Context, req *connect.Request[chessboardv1.GetBoardRequest]) (*connect.Response[chessboardv1.GetBoardResponse], error) {
	s := Session{ID: req.Msg.GetBoardSession().GetCeeSessionId(), GameID: req.Msg.GetBoardSession().GetCeeGameId()}
	f.mu.Lock()
	f.asked = append(f.asked, s)
	custom, state := f.getBoard, f.answer[s]
	f.mu.Unlock()
	defer func() { f.askSignal <- struct{}{} }()
	if custom != nil {
		resp, err := custom(req.Msg)
		if err != nil {
			return nil, err
		}
		return connect.NewResponse(resp), nil
	}
	if state != nil {
		f.announce(s, state)
	}
	return connect.NewResponse(&chessboardv1.GetBoardResponse{Result: &chessboardv1.GetBoardResponse_Success{Success: &chessboardv1.GetBoardSuccess{}}}), nil
}

// announce sends a board's state on the open watch, as the service does for
// every ask; with no watch open it is lost, as the service's is.
func (f *fakeService) announce(s Session, state *chessboardv1.BoardState) {
	f.sendMu.Lock()
	defer f.sendMu.Unlock()
	if f.send == nil {
		return
	}
	_ = f.send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Changed{Changed: &chessboardv1.WatchChangesChanged{
		BoardSession: s.named(), BoardState: state,
	}}})
}

func (f *fakeService) WatchChanges(ctx context.Context, _ *connect.Request[chessboardv1.WatchChangesRequest], stream *connect.ServerStream[chessboardv1.WatchChangesResponse]) error {
	f.mu.Lock()
	f.watches++
	watch := f.watch
	f.mu.Unlock()
	if watch == nil {
		return connect.NewError(connect.CodeUnavailable, errString2("no watch scripted"))
	}
	send := func(msg *chessboardv1.WatchChangesResponse) error {
		f.sendMu.Lock()
		defer f.sendMu.Unlock()
		return stream.Send(msg)
	}
	f.sendMu.Lock()
	f.send = stream.Send
	f.sendMu.Unlock()
	defer func() {
		f.sendMu.Lock()
		f.send = nil
		f.sendMu.Unlock()
	}()
	return watch(ctx, send)
}

func (f *fakeService) InspectSquare(_ context.Context, req *connect.Request[chessboardv1.InspectSquareRequest]) (*connect.Response[chessboardv1.InspectSquareResponse], error) {
	resp, err := f.inspect(req.Msg)
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(resp), nil
}

func (f *fakeService) ReadBundleFile(_ context.Context, req *connect.Request[chessboardv1.ReadBundleFileRequest]) (*connect.Response[chessboardv1.ReadBundleFileResponse], error) {
	resp, err := f.bundle(req.Msg)
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(resp), nil
}

func (f *fakeService) askedSessions() []Session {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]Session(nil), f.asked...)
}

// boardsFixture is a Boards over a fakeService served on a unix socket.
type boardsFixture struct {
	boards *Boards
	svc    *fakeService
	log    *dlog.TestLogger
	// closeIdles counts how often the client closed its idle connections.
	closeIdles chan struct{}
}

func newBoardsFixture(t *testing.T) *boardsFixture {
	t.Helper()
	svc := &fakeService{answer: map[Session]*chessboardv1.BoardState{}, askSignal: make(chan struct{}, 64)}
	mux := http.NewServeMux()
	path, handler := chessboardv1connect.NewChessBoardHandler(svc)
	mux.Handle(path, handler)
	srv := h2cserver.New(mux, testWait, nil)
	socket := filepath.Join(tempdirstest.ShortDir(t, "cbrpc"), "cb.sock")
	ln, err := net.Listen("unix", socket)
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	go func() { _ = srv.Serve(ln) }()
	life, cancel := context.WithCancel(context.Background())
	rpc, closeIdle := Dial(socket)
	closeIdles := make(chan struct{}, 64)
	log := dlog.NewTestLogger()
	b, err := New(Deps{RPC: rpc, CloseIdle: func() { closeIdle(); closeIdles <- struct{}{} }, Log: log, Life: life, AskBound: testWait})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	t.Cleanup(func() {
		cancel()
		b.Wait()
		ctx, stop := context.WithTimeout(context.Background(), testWait)
		defer stop()
		_ = srv.Shutdown(ctx)
	})
	return &boardsFixture{boards: b, svc: svc, log: log, closeIdles: closeIdles}
}

// errString is a one-line error for a refused fake call.
type errString2 string

func (e errString2) Error() string { return string(e) }

// awaitAsks waits until the service has answered n asks in all.
func (f *fakeService) awaitAsks(t *testing.T, n int) {
	t.Helper()
	timeout := time.After(testWait)
	for len(f.askedSessions()) < n {
		select {
		case <-f.askSignal:
		case <-timeout:
			t.Fatalf("the service was asked %d times, want %d", len(f.askedSessions()), n)
		}
	}
}
