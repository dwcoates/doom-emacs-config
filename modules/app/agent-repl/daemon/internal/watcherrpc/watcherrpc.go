// Package watcherrpc is the Watcher service's two connections: the service's
// own socket (watcher.v1.Watcher), which the daemon dials, and the daemon's
// host service (watcher.v1.WatcherHost), which the service dials.
//
// BOTH ENDS ARE HELD. The service's socket is a socket holder's
// (com.agentrepl.sockethold.watcher), so a daemon's call made while the
// service restarts queues until it accepts; the daemon's address is its own
// holder's shared one, read from daemon.addr at each dial, so a host call made
// while the daemon hands over queues for the daemon that accepts next.
package watcherrpc

import (
	"context"
	"crypto/tls"
	"errors"
	"fmt"
	"net"
	"net/http"
	"sync"
	"time"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"

	watcherv1 "agentrepl/proto/watcher/v1"
	"agentrepl/proto/watcher/v1/watcherv1connect"

	"agent-repld/internal/daemonaddr"
	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket.
const EnvSocket = "AGENT_REPL_WATCHER_SOCKET"

// readHeaderTimeout bounds a client's request headers on the unix socket.
// The only caller is the local daemon, whose headers arrive in well under a
// millisecond; the persistent-wifi service measured its connect-to-first-
// answer worst at 1.31ms over 300 fresh connections (2026-11-26) and set the
// same 100ms bound, five times a 20ms stall under a gate's load. It only ever
// ends a connection that is stuck.
const readHeaderTimeout = 100 * time.Millisecond

// Server serves watcher.v1.Watcher over Connect on a listener.
type Server struct {
	http *http.Server
	log  dlog.Logger
	// conns are the connections accepted and not yet closed, closed by
	// Shutdown so the drain never waits on an idle h2c connection.
	connsMu sync.Mutex
	conns   map[net.Conn]struct{}
}

// NewServer builds the service's server around HANDLER.
func NewServer(handler watcherv1connect.WatcherHandler, log dlog.Logger) *Server {
	if handler == nil || log == nil {
		panic("watcherrpc: a handler and a logger are required")
	}
	mux := http.NewServeMux()
	path, h := watcherv1connect.NewWatcherHandler(handler)
	mux.Handle(path, h)
	return &Server{log: log, conns: map[net.Conn]struct{}{},
		http: &http.Server{Handler: h2c.NewHandler(mux, &http2.Server{}), ReadHeaderTimeout: readHeaderTimeout}}
}

// Serve serves LN until Shutdown; it answers http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error {
	return s.http.Serve(trackingListener{Listener: ln, server: s})
}

// Shutdown stops accepting, waits for every request in flight within CTX, and
// closes every connection still open.
func (s *Server) Shutdown(ctx context.Context) error {
	err := s.http.Shutdown(ctx)
	s.connsMu.Lock()
	open := make([]net.Conn, 0, len(s.conns))
	for c := range s.conns {
		open = append(open, c)
	}
	s.connsMu.Unlock()
	for _, c := range open {
		_ = c.Close()
	}
	return err
}

type trackingListener struct {
	net.Listener
	server *Server
}

func (t trackingListener) Accept() (net.Conn, error) {
	conn, err := t.Listener.Accept()
	if err != nil {
		return nil, err
	}
	tracked := &trackedConn{Conn: conn, server: t.server}
	t.server.connsMu.Lock()
	t.server.conns[tracked] = struct{}{}
	t.server.connsMu.Unlock()
	return tracked, nil
}

type trackedConn struct {
	net.Conn
	server *Server
	once   sync.Once
}

func (c *trackedConn) Close() error {
	c.once.Do(func() {
		c.server.connsMu.Lock()
		delete(c.server.conns, c)
		c.server.connsMu.Unlock()
	})
	return c.Conn.Close()
}

// Dial answers the daemon's client of the service on its socket, and the
// function that closes its idle connections.
func Dial(socketPath string) (watcherv1connect.WatcherClient, func()) {
	transport := h2cclient.UnixTransport(socketPath, nil)
	return watcherv1connect.NewWatcherClient(&http.Client{Transport: transport}, "http://watcher.uds"), transport.CloseIdleConnections
}

// ErrNoDaemon is a host call made while daemon.addr names no daemon.
var ErrNoDaemon = errors.New("watcherrpc: daemon.addr names no daemon")

// DialHost answers the service's client of the daemon's host service: each
// connection dials the address daemon.addr at ADDRPATH names when it is
// dialed, the daemons' shared address while their socket holder keeps one.
func DialHost(addrPath string) (*HostClient, func()) {
	transport := &http2.Transport{
		AllowHTTP: true,
		DialTLSContext: func(ctx context.Context, network, _ string, _ *tls.Config) (net.Conn, error) {
			adv, err := daemonaddr.ReadAdvertisement(addrPath)
			if err != nil {
				return nil, err
			}
			if adv.Address == "" {
				return nil, fmt.Errorf("%w (%s)", ErrNoDaemon, addrPath)
			}
			var d net.Dialer
			return d.DialContext(ctx, network, adv.Address)
		},
	}
	return &HostClient{rpc: watcherv1connect.NewWatcherHostClient(&http.Client{Transport: transport}, "http://daemon.local")}, transport.CloseIdleConnections
}

// HostClient is the daemon's host service as the Watcher calls it
// (watcherhost.Host): each call answers the message alone, or the Connect
// error.
type HostClient struct {
	rpc watcherv1connect.WatcherHostClient
}

// NewHostClient wraps RPC (a test's in-memory client, or DialHost's).
func NewHostClient(rpc watcherv1connect.WatcherHostClient) *HostClient { return &HostClient{rpc: rpc} }

func unwrap[T any](resp *connect.Response[T], err error) (*T, error) {
	if err != nil {
		return nil, err
	}
	return resp.Msg, nil
}

func (c *HostClient) SubmitNotice(ctx context.Context, req *watcherv1.SubmitNoticeRequest) (*watcherv1.SubmitNoticeResponse, error) {
	return unwrap(c.rpc.SubmitNotice(ctx, connect.NewRequest(req)))
}

func (c *HostClient) SupersedeNotice(ctx context.Context, req *watcherv1.SupersedeNoticeRequest) (*watcherv1.SupersedeNoticeResponse, error) {
	return unwrap(c.rpc.SupersedeNotice(ctx, connect.NewRequest(req)))
}

func (c *HostClient) ReportPullRequestEnded(ctx context.Context, req *watcherv1.ReportPullRequestEndedRequest) (*watcherv1.ReportPullRequestEndedResponse, error) {
	return unwrap(c.rpc.ReportPullRequestEnded(ctx, connect.NewRequest(req)))
}

func (c *HostClient) CreateIntake(ctx context.Context, req *watcherv1.CreateIntakeRequest) (*watcherv1.CreateIntakeResponse, error) {
	return unwrap(c.rpc.CreateIntake(ctx, connect.NewRequest(req)))
}

func (c *HostClient) ReportLinksChanged(ctx context.Context, req *watcherv1.ReportLinksChangedRequest) (*watcherv1.ReportLinksChangedResponse, error) {
	return unwrap(c.rpc.ReportLinksChanged(ctx, connect.NewRequest(req)))
}

func (c *HostClient) ReportGithubDeployments(ctx context.Context, req *watcherv1.ReportGithubDeploymentsRequest) (*watcherv1.ReportGithubDeploymentsResponse, error) {
	return unwrap(c.rpc.ReportGithubDeployments(ctx, connect.NewRequest(req)))
}

func (c *HostClient) ReportComments(ctx context.Context, req *watcherv1.ReportCommentsRequest) (*watcherv1.ReportCommentsResponse, error) {
	return unwrap(c.rpc.ReportComments(ctx, connect.NewRequest(req)))
}

func (c *HostClient) ReadGateChecks(ctx context.Context, req *watcherv1.ReadGateChecksRequest) (*watcherv1.ReadGateChecksResponse, error) {
	return unwrap(c.rpc.ReadGateChecks(ctx, connect.NewRequest(req)))
}
