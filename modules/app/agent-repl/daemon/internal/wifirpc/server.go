// Package wifirpc is the persistent-wifi service's Connect surface
// (persistentwifi.v1.PersistentWifi) and the daemon's client of it.
//
// The service (cmd/agent-repl-wifi) owns the persistent-wifi controller
// (internal/persistentwifi); the daemon passes the topbar's mode change
// through to it and follows the standing it publishes. The messages carried
// are agentrepl.v1's, whole, so nothing is respelled between the topbar's
// request and the controller's answer.
package wifirpc

import (
	"context"
	"errors"
	"net"
	"net/http"
	"time"

	"connectrpc.com/connect"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
	"agentrepl/proto/persistentwifi/v1/persistentwifiv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cserver"
	"agent-repld/internal/inflight"
	"agent-repld/internal/persistentwifi"
	"agent-repld/internal/publish"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket without editing a
// command line. The daemon's --wifi-socket beats it.
const EnvSocket = "AGENT_REPL_PERSISTENT_WIFI_SOCKET"

// errDraining refuses a watch asked of a server that is shutting down.
var errDraining = errors.New("wifirpc: the persistent-wifi service is shutting down")

// Operations every record of this package carries.
const (
	opServe  = "daemon.wifirpc.serve"
	opUpdate = "daemon.wifirpc.update"
	opWatch  = "daemon.wifirpc.watch"
)

// readHeaderTimeout bounds a client's request headers on the unix socket. The
// headers arrive inside the measured connect-to-first-standing time (worst
// 1.31ms over 300 fresh connections on an idle-host measurement, 2026-11-26,
// under the test runner's CPU governor), and a bound of five times that
// (7ms) was too tight for the same reason the service's stop bounds were
// (cmd/agent-repl-wifi, main.go): under a gate's host load a stall of tens of
// milliseconds is plausible. 100ms is five times a 20ms stall. The only caller
// is the local daemon, so this bound only ever ends a connection that is stuck.
const readHeaderTimeout = 100 * time.Millisecond

// Controller is the slice of the persistent-wifi controller the service
// serves.
type Controller interface {
	// Update runs one validated action and answers its response whole.
	Update(ctx context.Context, update persistentwifi.ValidUpdate) *persistentwifiv1.UpdatePersistentWifiModeResponse
	// Topic is the standing's publication.
	Topic() *publish.Topic[*persistentwifiv1.PersistentWifiState]
}

// Server serves persistentwifi.v1.PersistentWifi over Connect.
//
// LOGGING OWNERSHIP. The controller records every change and read where it
// happens. This layer records only a request it refuses (at ERROR) and a
// watch's end (at DEBUG), and never re-records what the controller did.
type Server struct {
	controller Controller
	log        dlog.Logger
	// h2c serves the handler, tracks every connection and ends every standing
	// watch at Shutdown (internal/h2cserver).
	h2c *h2cserver.Server
	// peers holds the pid of every process connected.
	peers *Peers
	// peerPID reads a connection's peer pid; peerPID the function, but a
	// field so a test stands in a connection the kernel cannot name.
	peerPID func(net.Conn) (int, error)
}

var _ persistentwifiv1connect.PersistentWifiHandler = (*Server)(nil)

// NewServer builds a Server over the controller. All three are required. A
// connection whose peer pid the kernel will not name is refused and
// recorded, since the service could not then protect that peer's tree from
// the application freeze.
func NewServer(controller Controller, log dlog.Logger, peers *Peers) *Server {
	if controller == nil || log == nil || peers == nil {
		panic("wifirpc: a controller, a logger and a peer set are required")
	}
	s := &Server{controller: controller, log: log, peers: peers, peerPID: peerPID}
	mux := http.NewServeMux()
	path, handler := persistentwifiv1connect.NewPersistentWifiHandler(s)
	mux.Handle(path, handler)
	s.h2c = h2cserver.New(mux, readHeaderTimeout, s.admit)
	return s
}

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error { return s.h2c.Serve(ln) }

// admit reads conn's peer pid from the kernel and registers it, answering
// false for a connection it refused: a peer whose pid cannot be read is
// closed and recorded. The pid is forgotten when the connection closes.
func (s *Server) admit(conn net.Conn) (net.Conn, func(), bool) {
	pid, err := s.peerPID(conn)
	if err != nil {
		s.log.Error(opServe, "refused a connection whose peer the kernel will not name", dlog.Context{"cause": err.Error()})
		_ = conn.Close()
		return nil, nil, false
	}
	s.peers.add(pid)
	return conn, func() { s.peers.remove(pid) }, true
}

// Shutdown ends every standing watch in flight, whose watcher watches again,
// and drains the remaining requests within ctx.
func (s *Server) Shutdown(ctx context.Context) error { return s.h2c.Shutdown(ctx) }

// UpdateMode validates the mode change through persistentwifi.ValidateUpdate,
// the one validator, and runs it on the controller. A request naming no action
// is refused as an invalid argument and recorded, whoever sent it.
func (s *Server) UpdateMode(
	ctx context.Context,
	req *connect.Request[persistentwifiv1.UpdateModeRequest],
) (*connect.Response[persistentwifiv1.UpdateModeResponse], error) {
	valid, err := persistentwifi.ValidateUpdate(req.Msg.GetRequest())
	if err != nil {
		s.log.Error(opUpdate, "refused a mode change that is not valid", dlog.Context{"cause": err.Error()})
		return nil, connect.NewError(connect.CodeInvalidArgument, err)
	}
	return connect.NewResponse(&persistentwifiv1.UpdateModeResponse{Response: s.controller.Update(ctx, valid)}), nil
}

// WatchStanding sends the current standing, then every change, until the
// caller goes away.
func (s *Server) WatchStanding(
	ctx context.Context,
	_ *connect.Request[persistentwifiv1.WatchStandingRequest],
	stream *connect.ServerStream[persistentwifiv1.WatchStandingResponse],
) error {
	// A watch asked of a draining server is refused with Unavailable, so its
	// caller reopens on the service that replaces this one rather than reading
	// an empty stream as a service that serves nothing.
	select {
	case <-s.h2c.Draining():
		return connect.NewError(connect.CodeUnavailable, errDraining)
	default:
	}
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	inflight.Standing(func() {
		select {
		case <-s.h2c.Draining():
			cancel()
		case <-ctx.Done():
		}
	})
	for standing := range s.controller.Topic().Subscribe(ctx) {
		if err := stream.Send(&persistentwifiv1.WatchStandingResponse{Standing: standing}); err != nil {
			s.log.Debug(opWatch, "a standing watch ended: its caller is gone", dlog.Context{"cause": err.Error()})
			return err
		}
	}
	return nil
}
