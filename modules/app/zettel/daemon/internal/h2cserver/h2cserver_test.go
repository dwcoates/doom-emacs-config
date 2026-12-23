package h2cserver

import (
	"context"
	"errors"
	"net"
	"net/http"
	"path/filepath"
	"testing"
	"time"

	"zettel/daemon/internal/h2cclient"
	"zettel/daemon/internal/tempdirs/tempdirstest"
)

// testWait bounds a test's wait on a local unix socket exchange: each takes
// well under a millisecond.
const testWait = 5 * time.Second

func listen(t *testing.T) (net.Listener, string) {
	t.Helper()
	path := filepath.Join(tempdirstest.ShortDir(t, "h2c"), "s.sock")
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	return ln, path
}

func TestServesAnH2CRequestAndShutsDown(t *testing.T) {
	// Arrange.
	ln, path := listen(t)
	srv := New(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) { _, _ = w.Write([]byte("hi")) }), testWait, nil)
	served := make(chan error, 1)
	go func() { served <- srv.Serve(ln) }()
	client := h2cclient.UnixClient(path)

	// Act.
	resp, err := client.Get("http://s.uds/")
	if err != nil {
		t.Fatalf("get: %v", err)
	}
	_ = resp.Body.Close()
	ctx, cancel := context.WithTimeout(context.Background(), testWait)
	defer cancel()
	shutdownErr := srv.Shutdown(ctx)

	// Assert.
	if resp.StatusCode != http.StatusOK || resp.ProtoMajor != 2 {
		t.Fatalf("response = %d over HTTP/%d, want 200 over HTTP/2", resp.StatusCode, resp.ProtoMajor)
	}
	if shutdownErr != nil {
		t.Fatalf("Shutdown() = %v", shutdownErr)
	}
	if err := <-served; !errors.Is(err, http.ErrServerClosed) {
		t.Fatalf("Serve() = %v, want http.ErrServerClosed", err)
	}
}

func TestShutdownClosesDrainingBeforeItEndsAStandingStream(t *testing.T) {
	// Arrange: a handler that holds its request open until the drain begins.
	ln, path := listen(t)
	var srv *Server
	entered := make(chan struct{})
	srv = New(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		w.WriteHeader(http.StatusOK)
		w.(http.Flusher).Flush()
		close(entered)
		<-srv.Draining()
	}), testWait, nil)
	go func() { _ = srv.Serve(ln) }()
	resp, err := h2cclient.UnixClient(path).Get("http://s.uds/")
	if err != nil {
		t.Fatalf("get: %v", err)
	}
	defer resp.Body.Close()
	<-entered

	// Act.
	ctx, cancel := context.WithTimeout(context.Background(), testWait)
	defer cancel()
	err = srv.Shutdown(ctx)

	// Assert.
	if err != nil {
		t.Fatalf("Shutdown() with a standing stream = %v, want the stream drained", err)
	}
}

func TestAdmitRefusalClosesTheConnectionAndReleaseRunsOnClose(t *testing.T) {
	tests := []struct {
		name        string
		admitOK     bool
		wantRelease bool
	}{
		{name: "admitted connection is released when it closes", admitOK: true, wantRelease: true},
		{name: "refused connection is never served", admitOK: false, wantRelease: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			ln, path := listen(t)
			released := make(chan struct{}, 4)
			admit := func(conn net.Conn) (net.Conn, func(), bool) {
				if !tt.admitOK {
					_ = conn.Close()
					return nil, nil, false
				}
				return conn, func() { released <- struct{}{} }, true
			}
			srv := New(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {}), testWait, admit)
			go func() { _ = srv.Serve(ln) }()
			client := h2cclient.UnixClient(path)

			// Act.
			resp, err := client.Get("http://s.uds/")
			if err == nil {
				_ = resp.Body.Close()
			}
			ctx, cancel := context.WithTimeout(context.Background(), testWait)
			defer cancel()
			_ = srv.Shutdown(ctx)

			// Assert.
			if (err == nil) != tt.admitOK {
				t.Fatalf("request error = %v, want success %t", err, tt.admitOK)
			}
			if !tt.wantRelease {
				if len(released) != 0 {
					t.Fatal("a refused connection was released")
				}
				return
			}
			select {
			case <-released:
			case <-time.After(testWait):
				t.Fatal("an admitted connection was not released when closed")
			}
		})
	}
}

func TestBeginDrainClosesDrainingOnceAndLeavesTheServerServing(t *testing.T) {
	// Arrange.
	ln, path := listen(t)
	srv := New(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) { _, _ = w.Write([]byte("hi")) }), testWait, nil)
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() {
		ctx, cancel := context.WithTimeout(context.Background(), testWait)
		defer cancel()
		_ = srv.Shutdown(ctx)
	})

	// Act.
	srv.BeginDrain()
	srv.BeginDrain()
	resp, err := h2cclient.UnixClient(path).Get("http://s.uds/")

	// Assert.
	select {
	case <-srv.Draining():
	default:
		t.Fatal("Draining is not closed after BeginDrain")
	}
	if err != nil || resp.StatusCode != http.StatusOK {
		t.Fatalf("a draining server's request = %v, %v; want it still served", resp, err)
	}
	_ = resp.Body.Close()
}

func TestNewBoundsItsHeadersByTheBoundItIsGiven(t *testing.T) {
	// Act
	srv := New(http.NewServeMux(), testWait, nil)

	// Assert
	if srv.http.ReadHeaderTimeout != testWait || srv.http.Handler == nil {
		t.Fatalf("New = %+v, want an h2c handler bounded by the given header bound", srv.http)
	}
}

func TestShutdownClosesEveryConnectionStillOpen(t *testing.T) {
	// Arrange
	ln, path := listen(t)
	srv := New(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {}), testWait, nil)
	go func() { _ = srv.Serve(ln) }()
	client := h2cclient.UnixClient(path)
	resp, err := client.Get("http://s.uds/")
	if err != nil {
		t.Fatalf("get: %v", err)
	}
	_ = resp.Body.Close()
	before := srv.OpenConns()
	ctx, cancel := context.WithTimeout(context.Background(), testWait)
	defer cancel()

	// Act
	err = srv.Shutdown(ctx)

	// Assert
	if err != nil || before != 1 || srv.OpenConns() != 0 {
		t.Fatalf("Shutdown = %v, open %d before and %d after; want one closed", err, before, srv.OpenConns())
	}
}
