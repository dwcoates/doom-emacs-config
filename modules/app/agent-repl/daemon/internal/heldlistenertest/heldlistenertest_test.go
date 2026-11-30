package heldlistenertest

import (
	"context"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"net"
	"net/http"
	"os"
	"path/filepath"
	"regexp"
	"runtime"
	"strings"
	"sync/atomic"
	"testing"
	"time"

	"agent-repld/internal/tempdirs/tempdirstest"
)

// recorder is a testing.TB that records what the Listener reports and keeps
// its cleanups for the test to run. Its Fatalf ends the goroutine it runs on,
// as the real one does.
type recorder struct {
	testing.TB
	fatals   []string
	cleanups []func()
}

func (r *recorder) Helper()          {}
func (r *recorder) Cleanup(f func()) { r.cleanups = append(r.cleanups, f) }
func (r *recorder) Fatalf(format string, args ...any) {
	r.fatals = append(r.fatals, fmt.Sprintf(format, args...))
	runtime.Goexit()
}

// on runs f as the recorder's test body would, on a goroutine Fatalf may end,
// and then the cleanups it registered, last first.
func (r *recorder) on(f func()) {
	done := make(chan struct{})
	go func() {
		defer close(done)
		f()
	}()
	<-done
	for i := len(r.cleanups) - 1; i >= 0; i-- {
		done := make(chan struct{})
		go func() {
			defer close(done)
			r.cleanups[i]()
		}()
		<-done
	}
}

func sockPath(t *testing.T) string {
	return filepath.Join(tempdirstest.ShortDir(t, "hl"), "h.sock")
}

// answering serves an http server answering want on the listener, and the
// server, for the test to shut down.
func answering(want string) *http.Server {
	return &http.Server{ReadHeaderTimeout: time.Second, Handler: http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		_, _ = w.Write([]byte(want))
	})}
}

// get answers the body a GET over the unix socket at path answered.
func get(t *testing.T, path string) string {
	t.Helper()
	client := &http.Client{Timeout: ServeReturnBound, Transport: &http.Transport{DialContext: func(ctx context.Context, _, _ string) (net.Conn, error) {
		var d net.Dialer
		return d.DialContext(ctx, "unix", path)
	}}}
	defer client.CloseIdleConnections()
	resp, err := client.Get("http://held/")
	if err != nil {
		t.Fatalf("GET: %v", err)
	}
	defer resp.Body.Close()
	body, err := io.ReadAll(resp.Body)
	if err != nil {
		t.Fatalf("read the body: %v", err)
	}
	return string(body)
}

func TestTheNextServerServesOnlyAfterTheLastOneReturned(t *testing.T) {
	// Arrange: the first server's Serve returns late, closing the listener as
	// net/http's does on its way out.
	path := sockPath(t)
	held := Listen(t, path)
	var firstReturned atomic.Bool
	release := make(chan struct{})
	held.Serve(func(ln net.Listener) error {
		<-release
		_ = ln.Close()
		firstReturned.Store(true)
		return http.ErrServerClosed
	})
	go close(release)

	// Act
	var servedAfter atomic.Bool
	next := answering("next")
	held.Serve(func(ln net.Listener) error {
		servedAfter.Store(firstReturned.Load())
		return next.Serve(ln)
	})
	t.Cleanup(func() { _ = next.Shutdown(context.Background()) })

	// Assert
	if got := get(t, path); got != "next" {
		t.Fatalf("GET answered %q, want the next server's", got)
	}
	if !servedAfter.Load() {
		t.Fatal("the next server began serving before the last one's Serve returned")
	}
}

func TestShutdownLeavesTheSocketOpenForTheNextServer(t *testing.T) {
	// Arrange
	path := sockPath(t)
	held := Listen(t, path)
	first := answering("first")
	held.Serve(first.Serve)
	if got := get(t, path); got != "first" {
		t.Fatalf("GET answered %q, want the first server's", got)
	}

	// Act
	if err := first.Shutdown(context.Background()); err != nil {
		t.Fatal(err)
	}
	next := answering("next")
	held.Serve(next.Serve)
	t.Cleanup(func() { _ = next.Shutdown(context.Background()) })

	// Assert
	if got := get(t, path); got != "next" {
		t.Fatalf("GET answered %q, want the next server's", got)
	}
}

func TestTheListenerFailsTheTest(t *testing.T) {
	tests := []struct {
		name string
		act  func(t *testing.T, r *recorder)
		want string
	}{
		{
			name: "a socket it cannot listen on",
			act:  func(t *testing.T, r *recorder) { Listen(r, filepath.Join(t.TempDir(), "no", "such", "dir", "h.sock")) },
			want: "heldlistenertest: listen on",
		},
		{
			name: "a last server whose Serve outlasts the bound",
			act: func(t *testing.T, r *recorder) {
				held := Listen(r, sockPath(t))
				stuck := make(chan struct{})
				t.Cleanup(func() { close(stuck) })
				held.Serve(func(net.Listener) error { <-stuck; return http.ErrServerClosed })
				held.Serve(func(net.Listener) error { return http.ErrServerClosed })
			},
			want: "has not returned within " + ServeReturnBound.String(),
		},
		{
			name: "a last server whose Serve returned anything but ErrServerClosed",
			act: func(t *testing.T, r *recorder) {
				held := Listen(r, sockPath(t))
				held.Serve(func(net.Listener) error { return errors.New("accept: broken") })
			},
			want: "returned accept: broken, want http.ErrServerClosed",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := &recorder{TB: t}

			// Act
			r.on(func() { tt.act(t, r) })

			// Assert
			if len(r.fatals) == 0 || !strings.Contains(r.fatals[0], tt.want) {
				t.Fatalf("fatals = %q, want the first containing %q", r.fatals, tt.want)
			}
		})
	}
}

func TestTheSocketClosesWhenTheTestEnds(t *testing.T) {
	// Arrange
	path := sockPath(t)
	r := &recorder{TB: t}
	var held *Listener

	// Act
	r.on(func() {
		held = Listen(r, path)
		held.Serve(func(net.Listener) error { return http.ErrServerClosed })
	})

	// Assert
	if _, err := held.UnixListener.Accept(); !errors.Is(err, net.ErrClosed) {
		t.Fatalf("Accept after the test ended = %v, want net.ErrClosed", err)
	}
	if len(r.fatals) != 0 {
		t.Fatalf("fatals = %q, want none", r.fatals)
	}
}

// handRolledHeld matches a test's own held listener: a Close that only sets
// the deadline, which every held socket must take from this package instead.
var handRolledHeld = regexp.MustCompile(`func \(\w+ \*?\w+\) Close\(\) error\s*\{\s*return \w+\.SetDeadline\(time\.Now\(\)\)`)

func TestEveryHeldSocketInTheDaemonIsThisPackages(t *testing.T) {
	// Arrange
	root := filepath.Join("..", "..")
	self, err := filepath.Abs(".")
	if err != nil {
		t.Fatal(err)
	}
	var found []string

	// Act
	err = filepath.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() || !strings.HasSuffix(path, ".go") {
			return nil
		}
		if abs, _ := filepath.Abs(filepath.Dir(path)); abs == self {
			return nil
		}
		src, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if handRolledHeld.Match(src) {
			found = append(found, path)
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if len(found) != 0 {
		t.Fatalf("hand-rolled held listeners in %v; serve a held socket through heldlistenertest.Listener, whose Serve waits out the last server", found)
	}
}
