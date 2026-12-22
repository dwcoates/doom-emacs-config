// Package h2cserver is the one way a service serves a Connect handler to the
// daemon over a unix socket: prior-knowledge HTTP/2 cleartext on a listener
// the caller hands it, with a drain that ends every standing stream.
//
// The h2c handler hijacks each connection, so the HTTP server's own drain
// never sees it. This server keeps every accepted connection until it closes
// and closes the open ones itself at Shutdown, and it closes Draining first,
// so a streaming handler that watches Draining ends its stream and its caller
// reopens on the service that replaces this one.
package h2cserver

import (
	"context"
	"net"
	"net/http"
	"sync"
	"time"

	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"
)

// Admit decides whether an accepted connection is served. It answers the
// connection to serve (usually conn itself), a release called once when that
// connection closes, and false for a connection it refused, which the
// server has then closed.
type Admit func(conn net.Conn) (admitted net.Conn, release func(), ok bool)

// Server serves one handler over h2c.
type Server struct {
	http  *http.Server
	admit Admit
	// draining is closed by Shutdown.
	draining     chan struct{}
	drainingOnce sync.Once
	connsMu      sync.Mutex
	conns        map[net.Conn]struct{}
}

// New builds a Server over handler. readHeaderTimeout bounds a client's
// request headers. admit may be nil, and then every connection is served.
func New(handler http.Handler, readHeaderTimeout time.Duration, admit Admit) *Server {
	return &Server{
		http:     &http.Server{Handler: h2c.NewHandler(handler, &http2.Server{}), ReadHeaderTimeout: readHeaderTimeout},
		admit:    admit,
		draining: make(chan struct{}),
		conns:    map[net.Conn]struct{}{},
	}
}

// Draining is closed when Shutdown begins.
func (s *Server) Draining() <-chan struct{} { return s.draining }

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error {
	return s.http.Serve(trackingListener{Listener: ln, server: s})
}

// BeginDrain closes Draining without stopping the server: the listener still
// accepts, and a handler that refuses new standing streams once draining
// answers them. Shutdown calls it first.
func (s *Server) BeginDrain() { s.drainingOnce.Do(func() { close(s.draining) }) }

// OpenConns counts the connections the server admitted and has not yet
// closed; Shutdown leaves it at zero.
func (s *Server) OpenConns() int {
	s.connsMu.Lock()
	defer s.connsMu.Unlock()
	return len(s.conns)
}

// Shutdown ends every standing stream, drains the remaining requests within
// ctx and closes the connections still open.
func (s *Server) Shutdown(ctx context.Context) error {
	s.BeginDrain()
	err := s.http.Shutdown(ctx)
	s.connsMu.Lock()
	open := make([]net.Conn, 0, len(s.conns))
	for conn := range s.conns {
		open = append(open, conn)
	}
	s.connsMu.Unlock()
	for _, conn := range open {
		_ = conn.Close()
	}
	return err
}

// trackingListener hands every accepted connection to its Server.
type trackingListener struct {
	net.Listener
	server *Server
}

func (t trackingListener) Accept() (net.Conn, error) {
	for {
		conn, err := t.Listener.Accept()
		if err != nil {
			return nil, err
		}
		if tracked, ok := t.server.track(conn); ok {
			return tracked, nil
		}
	}
}

// trackedConn forgets itself when it closes.
type trackedConn struct {
	net.Conn
	server  *Server
	release func()
	once    sync.Once
}

func (c *trackedConn) Close() error {
	c.once.Do(func() {
		c.server.connsMu.Lock()
		delete(c.server.conns, c)
		c.server.connsMu.Unlock()
		if c.release != nil {
			c.release()
		}
	})
	return c.Conn.Close()
}

// track admits conn and registers it, answering false for a connection the
// admit function refused.
func (s *Server) track(conn net.Conn) (net.Conn, bool) {
	release := func() {}
	if s.admit != nil {
		admitted, rel, ok := s.admit(conn)
		if !ok {
			return nil, false
		}
		conn, release = admitted, rel
	}
	tracked := &trackedConn{Conn: conn, server: s, release: release}
	s.connsMu.Lock()
	s.conns[tracked] = struct{}{}
	s.connsMu.Unlock()
	return tracked, true
}
