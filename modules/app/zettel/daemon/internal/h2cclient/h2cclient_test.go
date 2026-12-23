package h2cclient

import (
	"context"
	"errors"
	"io"
	"net"
	"net/http"
	"path/filepath"
	"testing"
	"zettel/daemon/internal/tempdirs/tempdirstest"

	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"
)

func serveHello(t *testing.T) string {
	t.Helper()
	dir := tempdirstest.ShortDir(t, "uh")
	sock := filepath.Join(dir, "s.sock")
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	srv := &http.Server{Handler: h2c.NewHandler(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		_, _ = io.WriteString(w, r.Proto)
	}), &http2.Server{})}
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() { _ = srv.Close() })
	return sock
}

func TestClientSpeaksH2CToTheSocketWhateverTheAuthority(t *testing.T) {
	// Arrange
	sock := serveHello(t)

	// Act
	resp, err := UnixClient(sock).Get("http://any.authority/path")

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	if string(body) != "HTTP/2.0" {
		t.Errorf("served over %q, want HTTP/2.0", body)
	}
}

func TestTransportHandsEachDialedConnectionToTrack(t *testing.T) {
	// Arrange
	sock := serveHello(t)
	tracked := 0
	client := &http.Client{Transport: UnixTransport(sock, func(c net.Conn) net.Conn { tracked++; return c })}

	// Act
	resp, err := client.Get("http://x/")

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	_ = resp.Body.Close()
	if tracked != 1 {
		t.Errorf("tracked = %d, want the one dialed connection", tracked)
	}
}

func TestADialFailureIsAnError(t *testing.T) {
	// Arrange
	client := UnixClient(filepath.Join(t.TempDir(), "absent.sock"))

	// Act
	_, err := client.Get("http://x/")

	// Assert
	if err == nil {
		t.Fatal("a request to an absent socket succeeded")
	}
}

func TestTransportDialsTheRequestsOwnAddress(t *testing.T) {
	// Arrange
	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	srv := &http.Server{Handler: h2c.NewHandler(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		_, _ = io.WriteString(w, r.Proto)
	}), &http2.Server{})}
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() { _ = srv.Close() })

	// Act
	resp, err := Client().Get("http://" + ln.Addr().String() + "/")

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	if string(body) != "HTTP/2.0" {
		t.Errorf("served over %q, want HTTP/2.0", body)
	}
}

func TestDialTransportUsesTheConnectionItsDialAnswers(t *testing.T) {
	// Arrange
	sock := serveHello(t)
	dials := 0
	client := &http.Client{Transport: DialTransport(func(ctx context.Context) (net.Conn, error) {
		dials++
		var d net.Dialer
		return d.DialContext(ctx, "unix", sock)
	})}

	// Act
	resp, err := client.Get("http://any.authority/")

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	if string(body) != "HTTP/2.0" || dials != 1 {
		t.Errorf("served over %q after %d dials, want HTTP/2.0 over the one", body, dials)
	}
}

func TestDialTransportAnswersItsDialsFailure(t *testing.T) {
	// Arrange
	boom := errors.New("no peer")
	client := &http.Client{Transport: DialTransport(func(context.Context) (net.Conn, error) { return nil, boom })}

	// Act
	_, err := client.Get("http://x/")

	// Assert
	if !errors.Is(err, boom) {
		t.Fatalf("Get = %v, want the dial's failure", err)
	}
}
