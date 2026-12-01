// Package newsdigestrpc is the news digest service's Connect surface
// (newsdigest.v1.NewsDigest). The service (cmd/agent-repl-newsdigest) owns the
// digest (internal/newsdigest); the daemon's client (internal/newsdigestfront)
// follows the standing digest and passes the dismissal, the refresh and the
// redisplay through. This package imports no core proto: the service's
// closure holds only newsdigest.v1.
package newsdigestrpc

import (
	"context"
	"errors"
	"net"
	"net/http"
	"sync"
	"time"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"

	newsdigestv1 "agentrepl/proto/newsdigest/v1"
	"agentrepl/proto/newsdigest/v1/newsdigestv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agent-repld/internal/publish"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket without editing a
// command line. The daemon's --newsdigest-socket beats it.
const EnvSocket = "AGENT_REPL_NEWS_DIGEST_SOCKET"

// errDraining refuses a watch asked of a server that is shutting down.
var errDraining = errors.New("newsdigestrpc: the news digest service is shutting down")

// Operations every record of this package carries.
const (
	opServe  = "daemon.newsdigestrpc.serve"
	opWatch  = "daemon.newsdigestrpc.watch"
	opFailed = "daemon.newsdigestrpc.failed"
)

// readHeaderTimeout bounds a client's request headers on the unix socket. The
// only caller is the local daemon, so this bound only ever ends a connection
// that is stuck. It is the persistent-wifi service's bound (wifirpc), which
// measured 1.31ms for a fresh connection's headers worst over 300
// connections on 2026-11-26, taken at five times a 20ms stall a gate's load
// makes plausible: this server's request has the same shape.
const readHeaderTimeout = 100 * time.Millisecond

// Digest is the slice of the digest (internal/newsdigest.Digester) the
// service serves.
type Digest interface {
	// Dismiss takes the standing digest down; an error is the store failing.
	Dismiss(ctx context.Context, req *newsdigestv1.DismissDigestRequest) (*newsdigestv1.DismissDigestResponse, error)
	// Refresh makes a digest now; an error is a failure outside the
	// contract's arms.
	Refresh(ctx context.Context) (*newsdigestv1.RefreshDigestResponse, error)
	// Redisplay stands the day's dismissed digest again; an error is the
	// store failing.
	Redisplay(ctx context.Context) error
	// Topic is the standing's publication.
	Topic() *publish.Topic[*newsdigestv1.WatchDigestResponse]
}

// Server serves newsdigest.v1.NewsDigest over Connect.
//
// LOGGING OWNERSHIP. The digest records every run, dismiss and redisplay
// where it happens, with its cause. This layer records only a watch's end (at
// DEBUG) and the failure answer it makes of an error the digest returned (at
// ERROR, so the answer is in the shared log beside the digest's own record).
type Server struct {
	digest Digest
	log    dlog.Logger
	http   *http.Server
	// draining is closed by Shutdown, which ends every standing watch: a
	// watch outlives its request otherwise, and the drain would wait on it.
	draining     chan struct{}
	drainingOnce sync.Once
	// conns are the connections accepted and not yet closed: the h2c handler
	// hijacks each one, so the HTTP server's own drain never sees it, and
	// Shutdown closes them itself.
	connsMu sync.Mutex
	conns   map[net.Conn]struct{}
}

var _ newsdigestv1connect.NewsDigestHandler = (*Server)(nil)

// NewServer builds a Server over the digest. Both arguments are required.
func NewServer(digest Digest, log dlog.Logger) *Server {
	if digest == nil || log == nil {
		panic("newsdigestrpc: a digest and a logger are required")
	}
	s := &Server{digest: digest, log: log, draining: make(chan struct{}), conns: map[net.Conn]struct{}{}}
	mux := http.NewServeMux()
	path, handler := newsdigestv1connect.NewNewsDigestHandler(s)
	mux.Handle(path, handler)
	s.http = &http.Server{Handler: h2c.NewHandler(mux, &http2.Server{}), ReadHeaderTimeout: readHeaderTimeout}
	return s
}

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error {
	return s.http.Serve(trackingListener{Listener: ln, server: s})
}

// trackingListener hands every accepted connection to its Server, which
// closes the ones still open at Shutdown.
type trackingListener struct {
	net.Listener
	server *Server
}

func (t trackingListener) Accept() (net.Conn, error) {
	conn, err := t.Listener.Accept()
	if err != nil {
		return nil, err
	}
	return t.server.track(conn), nil
}

// trackedConn forgets itself when it closes.
type trackedConn struct {
	net.Conn
	server *Server
	once   *sync.Once
}

func (c trackedConn) Close() error {
	c.once.Do(func() {
		c.server.connsMu.Lock()
		delete(c.server.conns, c)
		c.server.connsMu.Unlock()
	})
	return c.Conn.Close()
}

func (s *Server) track(conn net.Conn) net.Conn {
	tracked := trackedConn{Conn: conn, server: s, once: &sync.Once{}}
	s.connsMu.Lock()
	s.conns[tracked] = struct{}{}
	s.connsMu.Unlock()
	return tracked
}

// Shutdown ends every standing watch in flight, whose watcher watches again,
// and drains the remaining requests within ctx.
func (s *Server) Shutdown(ctx context.Context) error {
	s.drainingOnce.Do(func() { close(s.draining) })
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

// WatchDigest sends the standing digest, then every change, until the caller
// goes away.
func (s *Server) WatchDigest(
	ctx context.Context,
	_ *connect.Request[newsdigestv1.WatchDigestRequest],
	stream *connect.ServerStream[newsdigestv1.WatchDigestResponse],
) error {
	// A watch asked of a draining server is refused with Unavailable, so its
	// caller reopens on the service that replaces this one rather than reading
	// an empty stream as a service that stands nothing.
	select {
	case <-s.draining:
		return connect.NewError(connect.CodeUnavailable, errDraining)
	default:
	}
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	inflight.Standing(func() {
		select {
		case <-s.draining:
			cancel()
		case <-ctx.Done():
		}
	})
	for standing := range s.digest.Topic().Subscribe(ctx) {
		if err := stream.Send(standing); err != nil {
			s.log.Debug(opWatch, "a digest watch ended: its caller is gone", dlog.Context{"cause": err.Error()})
			return err
		}
	}
	return nil
}

// DismissDigest takes the standing digest down for every watcher.
func (s *Server) DismissDigest(
	ctx context.Context,
	req *connect.Request[newsdigestv1.DismissDigestRequest],
) (*connect.Response[newsdigestv1.DismissDigestResponse], error) {
	resp, err := s.digest.Dismiss(ctx, req.Msg)
	if err != nil {
		s.log.Error(opFailed, "the news digest could not be dismissed", dlog.Context{"digest": req.Msg.GetId().GetValue(), "cause": err.Error()})
		resp = &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Error{
			Error: &newsdigestv1.DismissDigestError{Cause: &newsdigestv1.DismissDigestError_Failed{
				Failed: &newsdigestv1.DismissDigestFailed{Reason: err.Error()},
			}},
		}}
	}
	return connect.NewResponse(resp), nil
}

// RedisplayDigest stands the day's dismissed digest again.
func (s *Server) RedisplayDigest(
	ctx context.Context,
	_ *connect.Request[newsdigestv1.RedisplayDigestRequest],
) (*connect.Response[newsdigestv1.RedisplayDigestResponse], error) {
	if err := s.digest.Redisplay(ctx); err != nil {
		s.log.Error(opFailed, "the news digest could not be redisplayed", dlog.Context{"cause": err.Error()})
		return connect.NewResponse(&newsdigestv1.RedisplayDigestResponse{Result: &newsdigestv1.RedisplayDigestResponse_Error{
			Error: &newsdigestv1.RedisplayDigestError{Cause: &newsdigestv1.RedisplayDigestError_Failed{
				Failed: &newsdigestv1.RedisplayDigestFailed{Reason: err.Error()},
			}},
		}}), nil
	}
	return connect.NewResponse(&newsdigestv1.RedisplayDigestResponse{Result: &newsdigestv1.RedisplayDigestResponse_Success{
		Success: &newsdigestv1.RedisplayDigestSuccess{},
	}}), nil
}

// RefreshDigest makes a digest now.
func (s *Server) RefreshDigest(
	ctx context.Context,
	_ *connect.Request[newsdigestv1.RefreshDigestRequest],
) (*connect.Response[newsdigestv1.RefreshDigestResponse], error) {
	resp, err := s.digest.Refresh(ctx)
	if err != nil {
		s.log.Error(opFailed, "a news digest refresh failed outside the contract's arms", dlog.Context{"cause": err.Error()})
		resp = &newsdigestv1.RefreshDigestResponse{Result: &newsdigestv1.RefreshDigestResponse_Error{
			Error: &newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_Failed{
				Failed: &newsdigestv1.RefreshDigestFailed{Reason: err.Error()},
			}},
		}}
	}
	return connect.NewResponse(resp), nil
}
