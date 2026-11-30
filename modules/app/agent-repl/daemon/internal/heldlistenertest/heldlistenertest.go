// Package heldlistenertest is a unix listener a test serves the way a socket
// holder holds a service's socket across the service's restart: a server's
// Shutdown stops it accepting without closing it, a connect made while no
// server accepts queues in its backlog, and the next server serves the same
// socket again.
//
// A SERVER SERVES ONLY AFTER THE ONE BEFORE IT RETURNED. net/http's
// Server.Serve closes its listener on every return, even the one it takes
// when Shutdown ran before it began accepting, and Close here sets the
// socket's deadline. Were the next server let in before the last Serve
// returned, that late Close would set the deadline again under it, and its
// Accept would time out and retry forever. Serve waits out the last server
// before it lifts the deadline, so no Close can come after the lift.
package heldlistenertest

import (
	"errors"
	"net"
	"net/http"
	"testing"
	"time"
)

// ServeReturnBound bounds the wait for a stopped server's Serve to return. It
// returns as soon as its goroutine runs after Shutdown: measured worst 1µs
// over 36 waits in 10 runs of the watcherrpc, wifirpc and loginrpc restart
// tests (2026-11-30, idle host). A gate's load stalls a goroutine up to 20ms
// (the persistent-wifi service's measurement, 2026-11-26), so the healthy
// worst is that stall, and the bound is two and a half times it.
const ServeReturnBound = 50 * time.Millisecond

// Listener is a held unix listener. Its Close ends the Accept in flight and
// leaves the socket open.
type Listener struct {
	*net.UnixListener
	t testing.TB
	// returned closes when the last Serve's serve returned, and err is what it
	// returned; returned is nil before the first Serve.
	returned chan struct{}
	err      error
}

// Listen listens on the unix socket at path, closing it when the test ends,
// after the last server's Serve returned.
func Listen(t testing.TB, path string) *Listener {
	t.Helper()
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatalf("heldlistenertest: listen on %s: %v", path, err)
	}
	l := &Listener{UnixListener: ln.(*net.UnixListener), t: t}
	t.Cleanup(func() {
		defer func() { _ = l.UnixListener.Close() }()
		l.awaitReturn()
	})
	return l
}

// Close sets the deadline, which ends the Accept in flight and leaves the
// socket open.
func (l *Listener) Close() error { return l.SetDeadline(time.Now()) }

// Serve serves the socket with serve (a server's Serve) on its own goroutine.
// A later Serve first waits for the one before it to return, then lifts the
// deadline its server's Shutdown set.
func (l *Listener) Serve(serve func(net.Listener) error) {
	l.t.Helper()
	if l.returned != nil {
		l.awaitReturn()
		if err := l.SetDeadline(time.Time{}); err != nil {
			l.t.Fatalf("heldlistenertest: lift the deadline: %v", err)
		}
	}
	returned := make(chan struct{})
	l.returned = returned
	// inflight: joined: the next Serve, or the test's cleanup, waits for it.
	go func() {
		l.err = serve(l)
		close(returned)
	}()
}

// awaitReturn waits for the last Serve's serve to return, failing the test
// when it outlasts ServeReturnBound or returned anything but
// http.ErrServerClosed (a Shutdown's).
func (l *Listener) awaitReturn() {
	l.t.Helper()
	if l.returned == nil {
		return
	}
	select {
	case <-l.returned:
	case <-time.After(ServeReturnBound):
		l.t.Fatalf("heldlistenertest: the last server's Serve has not returned within %v (expected well under 20ms); was its Shutdown called?", ServeReturnBound)
	}
	if !errors.Is(l.err, http.ErrServerClosed) {
		l.t.Fatalf("heldlistenertest: the last server's Serve returned %v, want http.ErrServerClosed", l.err)
	}
}
