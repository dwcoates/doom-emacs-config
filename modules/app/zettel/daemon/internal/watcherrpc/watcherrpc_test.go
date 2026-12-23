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

	watcherv1 "zettel/proto/watcher/v1"
	"zettel/proto/watcher/v1/watcherv1connect"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/h2cserver"
	"zettel/daemon/internal/heldlistenertest"
	"zettel/daemon/internal/servicemain"
	"zettel/daemon/internal/tempdirs/tempdirstest"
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

// queuedCallBound bounds the call queued across the restart, from its send
// to its answer: measured worst 1.3ms over 7 runs (2026-11-30, idle host),
// plus a gate's 20ms goroutine stall (the persistent-wifi service's
// measurement, 2026-11-26), and the bound is two and a half times that.
const queuedCallBound = 55 * time.Millisecond

// served starts a Server over HANDLER on a held unix socket.
func served(t *testing.T, handler watcherv1connect.WatcherHandler) (string, *heldlistenertest.Listener, *Server) {
	t.Helper()
	held := heldlistenertest.Listen(t, filepath.Join(tempdirstest.ShortDir(t, "wt"), "w.sock"))
	srv := NewServer(handler, dlog.NewTestLogger())
	held.Serve(srv.Serve)
	t.Cleanup(func() { _ = srv.Shutdown(context.Background()) })
	return held.Addr().String(), held, srv
}

func TestTheDaemonsClientReachesTheServiceOnItsSocket(t *testing.T) {
	// Arrange
	socket, _, _ := served(t, statusHandler{subscriptions: 1})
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
	socket, held, first := served(t, statusHandler{subscriptions: 1})
	if err := first.Shutdown(context.Background()); err != nil {
		t.Fatal(err)
	}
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
	next := NewServer(statusHandler{subscriptions: 2}, dlog.NewTestLogger())
	held.Serve(next.Serve)
	t.Cleanup(func() { _ = next.Shutdown(context.Background()) })

	// Assert
	select {
	case got := <-answered:
		if got != 2 {
			t.Fatalf("the queued call answered %d subscriptions, want the next server's 2", got)
		}
	case <-time.After(queuedCallBound):
		t.Fatalf("the queued call was not answered within %v", queuedCallBound)
	}
}

func TestShutdownClosesEveryConnectionStillOpen(t *testing.T) {
	// Arrange
	socket, _, srv := served(t, statusHandler{subscriptions: 1})
	rpc, closeIdle := Dial(socket)
	defer closeIdle()
	if _, err := rpc.GetSlackStatus(context.Background(), connect.NewRequest(&watcherv1.GetSlackStatusRequest{})); err != nil {
		t.Fatal(err)
	}

	// Act
	err := srv.Shutdown(context.Background())

	// Assert
	open := srv.h2c.OpenConns()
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
	return daemonServing(t, hostHandler{turn: turn})
}

// daemonServing is daemonAt for any host handler.
func daemonServing(t *testing.T, handler watcherv1connect.WatcherHostHandler) string {
	t.Helper()
	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	mux := http.NewServeMux()
	path, h := watcherv1connect.NewWatcherHostHandler(handler)
	mux.Handle(path, h)
	srv := h2cserver.New(mux, servicemain.ReadHeaderTimeout, nil)
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() { _ = srv.Shutdown(context.Background()) })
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

// hotspotHandler serves WatchHotspot as the readings it names, then ends the
// stream cleanly.
type hotspotHandler struct {
	watcherv1connect.UnimplementedWatcherHostHandler
	readings []bool
}

func (h hotspotHandler) WatchHotspot(_ context.Context, _ *connect.Request[watcherv1.WatchHotspotRequest], stream *connect.ServerStream[watcherv1.WatchHotspotResponse]) error {
	for _, on := range h.readings {
		resp := &watcherv1.WatchHotspotResponse{Reading: &watcherv1.WatchHotspotResponse_Off{Off: &watcherv1.WatchHotspotOff{}}}
		if on {
			resp = &watcherv1.WatchHotspotResponse{Reading: &watcherv1.WatchHotspotResponse_On{On: &watcherv1.WatchHotspotOn{}}}
		}
		if err := stream.Send(resp); err != nil {
			return err
		}
	}
	return nil
}

func TestWatchHotspotHandsEveryReadingThenReportsTheCleanEnd(t *testing.T) {
	// Arrange
	host, closeIdle := DialHost(daemonServing(t, hotspotHandler{readings: []bool{false, true, false}}))
	defer closeIdle()
	var got []bool

	// Act
	err := host.WatchHotspot(context.Background(), func(on bool) { got = append(got, on) })

	// Assert
	if !errors.Is(err, ErrHotspotWatchEnded) {
		t.Fatalf("WatchHotspot = %v, want ErrHotspotWatchEnded", err)
	}
	if len(got) != 3 || got[0] || !got[1] || got[2] {
		t.Fatalf("readings = %v, want [false true false]", got)
	}
}

func TestWatchHotspotAnswersTheDaemonsRefusal(t *testing.T) {
	// Arrange: the host serves no WatchHotspot.
	host, closeIdle := DialHost(daemonAt(t, "turn-9"))
	defer closeIdle()
	called := false

	// Act
	err := host.WatchHotspot(context.Background(), func(bool) { called = true })

	// Assert
	if connect.CodeOf(err) != connect.CodeUnimplemented || called {
		t.Fatalf("WatchHotspot = %v (readings handed: %v), want the daemon's Unimplemented and no reading", err, called)
	}
}

func TestWatchHotspotWhileNoDaemonIsAdvertisedFails(t *testing.T) {
	// Arrange
	addrPath := filepath.Join(t.TempDir(), "daemon.addr")
	if err := os.WriteFile(addrPath, []byte("\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	host, closeIdle := DialHost(addrPath)
	defer closeIdle()

	// Act
	err := host.WatchHotspot(context.Background(), func(bool) {})

	// Assert
	if !errors.Is(err, ErrNoDaemon) {
		t.Fatalf("WatchHotspot = %v, want ErrNoDaemon", err)
	}
}
