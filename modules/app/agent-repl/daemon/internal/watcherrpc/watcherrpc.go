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
	"errors"
	"fmt"
	"net"
	"net/http"

	"connectrpc.com/connect"

	watcherv1 "agentrepl/proto/watcher/v1"
	"agentrepl/proto/watcher/v1/watcherv1connect"

	"agent-repld/internal/daemonaddr"
	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
	"agent-repld/internal/h2cserver"
	"agent-repld/internal/servicemain"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket.
const EnvSocket = "AGENT_REPL_WATCHER_SOCKET"

// Server serves watcher.v1.Watcher over Connect on a listener.
type Server struct {
	// h2c serves the handler, tracks every connection and closes each still
	// open at Shutdown (internal/h2cserver).
	h2c *h2cserver.Server
	log dlog.Logger
}

// NewServer builds the service's server around HANDLER.
func NewServer(handler watcherv1connect.WatcherHandler, log dlog.Logger) *Server {
	if handler == nil || log == nil {
		panic("watcherrpc: a handler and a logger are required")
	}
	mux := http.NewServeMux()
	path, h := watcherv1connect.NewWatcherHandler(handler)
	mux.Handle(path, h)
	return &Server{log: log, h2c: h2cserver.New(mux, servicemain.ReadHeaderTimeout, nil)}
}

// Serve serves LN until Shutdown; it answers http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error { return s.h2c.Serve(ln) }

// Shutdown stops accepting, waits for every request in flight within CTX, and
// closes every connection still open.
func (s *Server) Shutdown(ctx context.Context) error { return s.h2c.Shutdown(ctx) }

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
	transport := h2cclient.DialTransport(func(ctx context.Context) (net.Conn, error) {
		adv, err := daemonaddr.ReadAdvertisement(addrPath)
		if err != nil {
			return nil, err
		}
		if adv.Address == "" {
			return nil, fmt.Errorf("%w (%s)", ErrNoDaemon, addrPath)
		}
		var d net.Dialer
		return d.DialContext(ctx, "tcp", adv.Address)
	})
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

// ErrHotspotWatchEnded is a hotspot watch the daemon ended cleanly, as a
// daemon draining for a restart does.
var ErrHotspotWatchEnded = errors.New("watcherrpc: the daemon ended the hotspot watch")

// WatchHotspot follows the daemon's hotspot reading (watcher.v1.WatchHotspot),
// handing each reading to take (true on the hotspot), until the stream ends:
// it answers the Connect error that ended it, or ErrHotspotWatchEnded when the
// daemon ended it cleanly. CTX ending ends it too, answering CTX's error.
func (c *HostClient) WatchHotspot(ctx context.Context, take func(on bool)) error {
	stream, err := c.rpc.WatchHotspot(ctx, connect.NewRequest(&watcherv1.WatchHotspotRequest{}))
	if err != nil {
		return err
	}
	defer func() { _ = stream.Close() }()
	for stream.Receive() {
		take(stream.Msg().GetOn() != nil)
	}
	if err := stream.Err(); err != nil {
		return err
	}
	return ErrHotspotWatchEnded
}
