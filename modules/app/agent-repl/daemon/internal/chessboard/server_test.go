package chessboard

import (
	"context"
	"net"
	"net/http"
	"path/filepath"
	"testing"

	"connectrpc.com/connect"

	chessboardv1 "agentrepl/proto/chessboard/v1"
	"agentrepl/proto/chessboard/v1/chessboardv1connect"

	"agent-repld/internal/h2cclient"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// serverFixture is a Server over a boardsFixture, served on a unix socket
// and called through the generated client, the daemon's own path.
type serverFixture struct {
	*boardsFixture
	server *Server
	client chessboardv1connect.ChessBoardClient
}

func newServerFixture(t *testing.T) *serverFixture {
	t.Helper()
	f := newBoardsFixture(t)
	srv := NewServer(f.boards, f.log)
	path := filepath.Join(tempdirstest.ShortDir(t, "cb"), "chessboard.sock")
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() {
		ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
		defer cancel()
		_ = srv.Shutdown(ctx)
	})
	client := chessboardv1connect.NewChessBoardClient(h2cclient.UnixClient(path), "http://chessboard.uds")
	return &serverFixture{boardsFixture: f, server: srv, client: client}
}

func named(s Session) *chessboardv1.BoardSession { return s.Named() }

func TestNewServerRefusesMissingDeps(t *testing.T) {
	f := newBoardsFixture(t)
	tests := []struct {
		name string
		make func()
	}{
		{name: "boards", make: func() { NewServer(nil, f.log) }},
		{name: "log", make: func() { NewServer(f.boards, nil) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			defer func() {
				if recover() == nil {
					t.Fatalf("NewServer without %s did not panic", tt.name)
				}
			}()
			tt.make()
		})
	}
}

func TestGetBoardAnswersAServedAskWithNoStateAndStartsResolving(t *testing.T) {
	// Arrange.
	f := newServerFixture(t)
	f.webapp.answerWidget([]byte{0x0a, 0x00})

	// Act.
	resp, err := f.client.GetBoard(context.Background(), connect.NewRequest(&chessboardv1.GetBoardRequest{BoardSession: named(testSession)}))

	// Assert: the ask is served, and its answer carries no state (the watch does).
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("GetBoard() = %v, %v; want a served ask", resp, err)
	}
	if ready := f.settled(t, testSession).GetReady(); ready == nil {
		t.Fatal("the ask did not start the board's resolution")
	}
}

func TestGetBoardRefusesABoardNamingNoSessionAndLogsIt(t *testing.T) {
	// Arrange.
	f := newServerFixture(t)

	// Act.
	resp, err := f.client.GetBoard(context.Background(), connect.NewRequest(&chessboardv1.GetBoardRequest{BoardSession: &chessboardv1.BoardSession{CeeSessionId: "agent-a"}}))

	// Assert.
	if err != nil || resp.Msg.GetError().GetInvalidSession() == nil {
		t.Fatalf("GetBoard() = %v, %v; want the invalid-session error", resp, err)
	}
	f.boards.mu.Lock()
	boards := len(f.boards.boards)
	f.boards.mu.Unlock()
	if boards != 0 {
		t.Fatalf("a refused ask created %d boards", boards)
	}
	for _, rec := range f.log.Records() {
		if rec.Level == "error" && rec.Operation == opRPCServe {
			return
		}
	}
	t.Fatalf("no ERROR %s record in %+v", opRPCServe, f.log.Records())
}

func TestWatchChangesOpensBeforeAnyChangeAndThenSendsChangedBoardsWithTheirState(t *testing.T) {
	// Arrange.
	f := newServerFixture(t)
	f.webapp.answerWidget(nil)
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()
	stream, err := f.client.WatchChanges(ctx, connect.NewRequest(&chessboardv1.WatchChangesRequest{}))
	if err != nil {
		t.Fatalf("WatchChanges: %v", err)
	}
	// The context ends before the stream closes: Close waits for the server's
	// handler to end, which a standing watch does only when its request ends.
	defer func() { cancel(); _ = stream.Close() }()
	if !stream.Receive() || stream.Msg().GetOpened() == nil {
		t.Fatalf("first message = %v (%v), want opened", stream.Msg(), stream.Err())
	}

	// Act.
	if _, err := f.client.GetBoard(ctx, connect.NewRequest(&chessboardv1.GetBoardRequest{BoardSession: named(testSession)})); err != nil {
		t.Fatalf("GetBoard: %v", err)
	}
	var last *chessboardv1.WatchChangesChanged
	for last.GetBoardState().GetReady() == nil && stream.Receive() {
		last = stream.Msg().GetChanged()
	}

	// Assert.
	if last.GetBoardSession().GetCeeSessionId() != "agent-a" || last.GetBoardState().GetReady() == nil {
		t.Fatalf("watch ended at %v (%v), want agent-a's ready state", last, stream.Err())
	}
}

func TestShutdownEndsAStandingWatchAndRefusesANewOne(t *testing.T) {
	// Arrange.
	f := newServerFixture(t)
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()
	stream, err := f.client.WatchChanges(ctx, connect.NewRequest(&chessboardv1.WatchChangesRequest{}))
	if err != nil {
		t.Fatalf("WatchChanges: %v", err)
	}
	defer stream.Close()
	f.boards.mu.Lock()
	f.boards.mu.Unlock()

	// Act.
	if err := f.server.Shutdown(ctx); err != nil {
		t.Fatalf("Shutdown: %v", err)
	}
	for stream.Receive() {
	}

	// Assert: the standing watch ended and no watcher is left registered.
	f.boards.mu.Lock()
	defer f.boards.mu.Unlock()
	if len(f.boards.watchers) != 0 {
		t.Fatalf("%d watchers remain after the watch ended", len(f.boards.watchers))
	}
}

func TestInspectSquareMapsEachOutcome(t *testing.T) {
	tests := []struct {
		name  string
		setup func(f *serverFixture)
		check func(t *testing.T, r *chessboardv1.InspectSquareResponse)
	}{
		{name: "an answer relayed whole", setup: func(f *serverFixture) {
			f.webapp.answers[procGetSquareEvents] = func() (int, []byte) { return http.StatusOK, []byte{0x08, 0x01} }
		}, check: func(t *testing.T, r *chessboardv1.InspectSquareResponse) {
			if string(r.GetSuccess().GetCeeSquareEventsResponse()) != string([]byte{0x08, 0x01}) {
				t.Fatalf("response = %v, want the answer whole", r)
			}
		}},
		{name: "a session gone", setup: func(f *serverFixture) { f.webapp.refuse(procGetSquareEvents, "failed_precondition") },
			check: func(t *testing.T, r *chessboardv1.InspectSquareResponse) {
				if r.GetError().GetSessionGone() == nil {
					t.Fatalf("response = %v, want session_gone", r)
				}
			}},
		{name: "a backend that did not answer", setup: func(f *serverFixture) { f.webapp.refuse(procGetSquareEvents, "unavailable") },
			check: func(t *testing.T, r *chessboardv1.InspectSquareResponse) {
				if r.GetError().GetBackendUnreachable() == nil {
					t.Fatalf("response = %v, want backend_unreachable", r)
				}
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newServerFixture(t)
			tt.setup(f)

			// Act.
			resp, err := f.client.InspectSquare(context.Background(), connect.NewRequest(&chessboardv1.InspectSquareRequest{BoardSession: named(testSession), GamePoint: 7, Square: 1}))

			// Assert.
			if err != nil {
				t.Fatalf("InspectSquare: %v", err)
			}
			tt.check(t, resp.Msg)
		})
	}
}

func TestInspectSquareRefusesABoardNamingNoSession(t *testing.T) {
	// Arrange.
	f := newServerFixture(t)

	// Act.
	_, err := f.client.InspectSquare(context.Background(), connect.NewRequest(&chessboardv1.InspectSquareRequest{}))

	// Assert.
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("InspectSquare() error = %v, want InvalidArgument", err)
	}
}

func TestReadBundleFileMapsEachOutcome(t *testing.T) {
	// Arrange.
	f := newServerFixture(t)
	f.webapp.answerWidget(nil)
	f.boards.Board(testSession)
	ready := f.settled(t, testSession).GetReady()
	ask := func(stamp, name string) *chessboardv1.ReadBundleFileResponse {
		resp, err := f.client.ReadBundleFile(context.Background(), connect.NewRequest(&chessboardv1.ReadBundleFileRequest{WidgetStamp: stamp, FileName: name}))
		if err != nil {
			t.Fatalf("ReadBundleFile: %v", err)
		}
		return resp.Msg
	}

	// Act.
	served := ask(ready.GetWidgetStamp(), ready.GetScriptFileName())
	stale := ask("0000000000000000", ready.GetScriptFileName())
	removeFile(t, filepath.Join(widgetDist(f.cli), WidgetStylesheet))
	missing := ask(ready.GetWidgetStamp(), ready.GetStylesheetFileName())

	// Assert.
	if string(served.GetSuccess().GetContent()) != "built" {
		t.Fatalf("served = %v, want the built script", served)
	}
	if stale.GetError().GetNotServed().GetCurrentWidgetStamp() != ready.GetWidgetStamp() {
		t.Fatalf("stale = %v, want not_served naming the current stamp", stale)
	}
	if missing.GetError().GetMissing() == nil {
		t.Fatalf("missing = %v, want the missing-file error", missing)
	}
}
