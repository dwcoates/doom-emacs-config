package watcherrpc

import (
	"context"
	"errors"
	"net"
	"net/http"
	"os"
	"path/filepath"
	"testing"
	"time"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"

	watcherv1 "agentrepl/proto/watcher/v1"
	"agentrepl/proto/watcher/v1/watcherv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// statusHandler answers GetSlackStatus with as many subscriptions as it
// names, which tells one server from another; every other rpc is
// unimplemented.
type statusHandler struct {
	watcherv1connect.UnimplementedWatcherHandler
	subscriptions int
}

func (h statusHandler) GetSlackStatus(context.Context, *connect.Request[watcherv1.GetSlackStatusRequest]) (*connect.Response[watcherv1.GetSlackStatusResponse], error) {
	return connect.NewResponse(&watcherv1.GetSlackStatusResponse{Result: &watcherv1.GetSlackStatusResponse_Success{Success: &watcherv1.GetSlackStatusSuccess{
		Subscriptions: make([]*watcherv1.SlackThreadSubscription, h.subscriptions)}}}), nil
}

// heldListener is a unix listener a server's Shutdown stops accepting on
// without closing it, as the socket holder keeps the socket open across the
// service's restart.
type heldListener struct{ *net.UnixListener }

func (h heldListener) Close() error  { return h.SetDeadline(time.Now()) }
func (h heldListener) Reopen() error { return h.SetDeadline(time.Time{}) }

// served starts a Server over HANDLER on a held unix socket. The channel it
// answers closes once the server's Serve has returned, and net/http closes the
// listener a second time as Serve returns, so a test that Reopens the held
// socket waits on it first; otherwise that late close can stop the reopened
// socket from accepting.
func served(t *testing.T, handler watcherv1connect.WatcherHandler) (string, heldListener, *Server, <-chan struct{}) {
	t.Helper()
	ln, err := net.Listen("unix", filepath.Join(tempdirstest.ShortDir(t, "wt"), "w.sock"))
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	held := heldListener{ln.(*net.UnixListener)}
	t.Cleanup(func() { _ = ln.Close() })
	srv := NewServer(handler, dlog.NewTestLogger())
	returned := make(chan struct{})
	go func() {
		defer close(returned)
		_ = srv.Serve(held)
	}()
	t.Cleanup(func() { _ = srv.Shutdown(context.Background()) })
	return ln.Addr().String(), held, srv, returned
}

func TestTheDaemonsClientReachesTheServiceOnItsSocket(t *testing.T) {
	// Arrange
	socket, _, _, _ := served(t, statusHandler{subscriptions: 1})
	rpc, closeIdle := Dial(socket)
	defer closeIdle()

	// Act
	resp, err := rpc.GetSlackStatus(context.Background(), connect.NewRequest(&watcherv1.GetSlackStatusRequest{}))

	// Assert
	if err != nil || len(resp.Msg.GetSuccess().GetSubscriptions()) != 1 {
		t.Fatalf("GetSlackStatus = %v, %v; want the service's answer", resp, err)
	}
}

func TestACallMadeWhileTheServiceRestartsIsServedByTheNextServer(t *testing.T) {
	// Arrange: the first server stops, and the held socket keeps the call.
	socket, held, first, firstReturned := served(t, statusHandler{subscriptions: 1})
	if err := first.Shutdown(context.Background()); err != nil {
		t.Fatal(err)
	}
	<-firstReturned
	rpc, closeIdle := Dial(socket)
	defer closeIdle()
	answered := make(chan int, 1)
	go func() {
		resp, err := rpc.GetSlackStatus(context.Background(), connect.NewRequest(&watcherv1.GetSlackStatusRequest{}))
		if err != nil {
			answered <- -1
			return
		}
		answered <- len(resp.Msg.GetSuccess().GetSubscriptions())
	}()

	// Act
	if err := held.Reopen(); err != nil {
		t.Fatal(err)
	}
	next := NewServer(statusHandler{subscriptions: 2}, dlog.NewTestLogger())
	go func() { _ = next.Serve(held) }()
	t.Cleanup(func() { _ = next.Shutdown(context.Background()) })

	// Assert
	if got := <-answered; got != 2 {
		t.Fatalf("the queued call answered %d subscriptions, want the next server's 2", got)
	}
}

func TestShutdownClosesEveryConnectionStillOpen(t *testing.T) {
	// Arrange
	socket, _, srv, _ := served(t, statusHandler{subscriptions: 1})
	rpc, closeIdle := Dial(socket)
	defer closeIdle()
	if _, err := rpc.GetSlackStatus(context.Background(), connect.NewRequest(&watcherv1.GetSlackStatusRequest{})); err != nil {
		t.Fatal(err)
	}

	// Act
	err := srv.Shutdown(context.Background())

	// Assert
	srv.connsMu.Lock()
	open := len(srv.conns)
	srv.connsMu.Unlock()
	if err != nil || open != 0 {
		t.Fatalf("Shutdown = %v with %d connections open, want none", err, open)
	}
}

// hostHandler answers SubmitNotice with turn.
type hostHandler struct {
	watcherv1connect.UnimplementedWatcherHostHandler
	turn string
}

func (h hostHandler) SubmitNotice(context.Context, *connect.Request[watcherv1.SubmitNoticeRequest]) (*connect.Response[watcherv1.SubmitNoticeResponse], error) {
	return connect.NewResponse(&watcherv1.SubmitNoticeResponse{Result: &watcherv1.SubmitNoticeResponse_Success{Success: &watcherv1.SubmitNoticeSuccess{Turn: h.turn}}}), nil
}

// daemonAt serves the host service on loopback and writes its address as
// daemon.addr, answering the file's path.
func daemonAt(t *testing.T, turn string) string {
	t.Helper()
	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	mux := http.NewServeMux()
	path, h := watcherv1connect.NewWatcherHostHandler(hostHandler{turn: turn})
	mux.Handle(path, h)
	srv := &http.Server{Handler: h2c.NewHandler(mux, &http2.Server{}), ReadHeaderTimeout: readHeaderTimeout}
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() { _ = srv.Close() })
	addrPath := filepath.Join(t.TempDir(), "daemon.addr")
	if err := os.WriteFile(addrPath, []byte(ln.Addr().String()+"\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	return addrPath
}

func TestTheHostClientReachesTheDaemonDaemonAddrNames(t *testing.T) {
	// Arrange
	host, closeIdle := DialHost(daemonAt(t, "turn-9"))
	defer closeIdle()

	// Act
	resp, err := host.SubmitNotice(context.Background(), &watcherv1.SubmitNoticeRequest{})

	// Assert
	if err != nil || resp.GetSuccess().GetTurn() != "turn-9" {
		t.Fatalf("SubmitNotice = %v, %v; want the daemon's answer", resp, err)
	}
}

func TestAHostCallWhileNoDaemonIsAdvertisedFails(t *testing.T) {
	// Arrange
	addrPath := filepath.Join(t.TempDir(), "daemon.addr")
	if err := os.WriteFile(addrPath, []byte("\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	host, closeIdle := DialHost(addrPath)
	defer closeIdle()

	// Act
	_, err := host.SubmitNotice(context.Background(), &watcherv1.SubmitNoticeRequest{})

	// Assert
	if !errors.Is(err, ErrNoDaemon) {
		t.Fatalf("SubmitNotice = %v, want ErrNoDaemon", err)
	}
}

func TestAHostCallTheDaemonRefusesAnswersItsError(t *testing.T) {
	// Arrange: the host serves no SupersedeNotice.
	host, closeIdle := DialHost(daemonAt(t, "turn-9"))
	defer closeIdle()

	// Act
	resp, err := host.SupersedeNotice(context.Background(), &watcherv1.SupersedeNoticeRequest{})

	// Assert
	if resp != nil || connect.CodeOf(err) != connect.CodeUnimplemented {
		t.Fatalf("SupersedeNotice = %v, %v; want the daemon's error alone", resp, err)
	}
}
