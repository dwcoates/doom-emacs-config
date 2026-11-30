// Package loginrpc is the Login service's Connect surface (login.v1.Login)
// and the daemon's client of it.
//
// The service (cmd/agent-repl-login) owns the login terminal per account root
// (internal/loginpty); the daemon routes a workspace to its account root and
// passes OpenLogin, SendLoginInput, CloseLogin and WatchLoginTerminal through
// to it. Everything this package says is login.v1's own messages, so it
// imports no core proto package.
package loginrpc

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

	loginv1 "agentrepl/proto/login/v1"
	"agentrepl/proto/login/v1/loginv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agent-repld/internal/loginpty"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket without editing a
// command line. The daemon's --login-socket beats it.
const EnvSocket = "AGENT_REPL_LOGIN_SOCKET"

// errDraining refuses a stream asked of a server that is shutting down.
var errDraining = errors.New("loginrpc: the login service is shutting down")

// Operations every record of this package carries.
const (
	opServe      = "login.rpc.serve"
	opOpen       = "login.rpc.open"
	opSendInput  = "login.rpc.send_input"
	opClose      = "login.rpc.close"
	opWatch      = "login.rpc.watch"
	opWatchFlows = "login.rpc.watch_flows"
)

// readHeaderTimeout bounds a client's request headers on the unix socket. The
// only caller is the local daemon, so this bound only ever ends a connection
// that is stuck: 100ms is the persistent-wifi service's own (wifirpc), whose
// measurement (worst 1.31ms over 300 fresh connections, 2026-11-26, under the
// test runner's CPU governor, with a 20ms stall plausible under a gate's load)
// holds for the same transport.
const readHeaderTimeout = 100 * time.Millisecond

// Server serves login.v1.Login over Connect.
//
// LOGGING OWNERSHIP. The manager records every spawn, join, close and refusal
// where it happens. This layer records only a request it refuses (at ERROR)
// and a stream's end (at DEBUG), and never re-records what the manager did.
type Server struct {
	manager loginpty.Manager
	flows   *Flows
	log     dlog.Logger
	http    *http.Server
	// draining is closed by Shutdown, which ends every stream: a stream
	// outlives its request otherwise, and the drain would wait on it.
	draining     chan struct{}
	drainingOnce sync.Once
	connsMu      sync.Mutex
	conns        map[net.Conn]struct{}
}

var _ loginv1connect.LoginHandler = (*Server)(nil)

// NewServer builds a Server over the manager and the flow feed the manager
// reports to. All three are required.
func NewServer(manager loginpty.Manager, flows *Flows, log dlog.Logger) *Server {
	if manager == nil || flows == nil || log == nil {
		panic("loginrpc: a manager, a flow feed and a logger are required")
	}
	s := &Server{manager: manager, flows: flows, log: log, draining: make(chan struct{}), conns: map[net.Conn]struct{}{}}
	mux := http.NewServeMux()
	path, handler := loginv1connect.NewLoginHandler(s)
	mux.Handle(path, handler)
	s.http = &http.Server{Handler: h2c.NewHandler(mux, &http2.Server{}), ReadHeaderTimeout: readHeaderTimeout}
	return s
}

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error {
	return s.http.Serve(trackingListener{Listener: ln, server: s})
}

// trackingListener hands every accepted connection to its Server, which
// closes the ones still open at Shutdown (the h2c handler hijacks each one,
// so the HTTP server's own drain never sees it).
type trackingListener struct {
	net.Listener
	server *Server
}

func (t trackingListener) Accept() (net.Conn, error) {
	conn, err := t.Listener.Accept()
	if err != nil {
		return nil, err
	}
	tracked := trackedConn{Conn: conn, server: t.server, once: &sync.Once{}}
	t.server.connsMu.Lock()
	t.server.conns[tracked] = struct{}{}
	t.server.connsMu.Unlock()
	return tracked, nil
}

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

// Shutdown ends every stream in flight and drains the remaining requests
// within ctx. The login ptys are the manager's to close.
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

// requireConfigDir refuses a request naming no account root: the daemon
// resolves it before it calls, so an empty one is a defect of the caller.
func (s *Server) requireConfigDir(op, configDir string) error {
	if configDir != "" {
		return nil
	}
	err := errors.New("loginrpc: the request names no account root (config_dir)")
	s.log.Error(op, "refused a request that names no account root", dlog.Context{"branch": "invalid-request", "cause": err.Error()})
	return connect.NewError(connect.CodeInvalidArgument, err)
}

// Open starts the account root's login flow or joins the one running.
func (s *Server) Open(ctx context.Context, req *connect.Request[loginv1.OpenRequest]) (*connect.Response[loginv1.OpenResponse], error) {
	if err := s.requireConfigDir(opOpen, req.Msg.GetConfigDir()); err != nil {
		return nil, err
	}
	if err := s.manager.Open(ctx, req.Msg.GetConfigDir()); err != nil {
		return connect.NewResponse(&loginv1.OpenResponse{Result: &loginv1.OpenResponse_SpawnFailed{SpawnFailed: &loginv1.OpenSpawnFailed{Detail: err.Error()}}}), nil
	}
	return connect.NewResponse(&loginv1.OpenResponse{Result: &loginv1.OpenResponse_Success{Success: &loginv1.OpenSuccess{}}}), nil
}

// SendInput writes keystrokes or sets the geometry of the account root's pty.
func (s *Server) SendInput(ctx context.Context, req *connect.Request[loginv1.SendInputRequest]) (*connect.Response[loginv1.SendInputResponse], error) {
	configDir := req.Msg.GetConfigDir()
	if err := s.requireConfigDir(opSendInput, configDir); err != nil {
		return nil, err
	}
	var err error
	switch input := req.Msg.GetInput().(type) {
	case *loginv1.SendInputRequest_Keystrokes:
		err = s.manager.SendKeystrokes(ctx, configDir, input.Keystrokes.GetData())
	case *loginv1.SendInputRequest_Resize:
		err = s.manager.SendResize(ctx, configDir, loginpty.Resize{Rows: input.Resize.GetRows(), Cols: input.Resize.GetCols()})
	default:
		bad := errors.New("loginrpc: the request carries neither keystrokes nor a resize")
		s.log.Error(opSendInput, "refused a request that carries no input", dlog.Context{"config_dir": configDir, "branch": "invalid-request", "cause": bad.Error()})
		return nil, connect.NewError(connect.CodeInvalidArgument, bad)
	}
	switch {
	case errors.Is(err, loginpty.ErrNoSession):
		return connect.NewResponse(&loginv1.SendInputResponse{Result: &loginv1.SendInputResponse_NoLoginOpen{NoLoginOpen: &loginv1.SendInputNoLoginOpen{}}}), nil
	case err != nil:
		// The manager and the session recorded the failure where it happened.
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	return connect.NewResponse(&loginv1.SendInputResponse{Result: &loginv1.SendInputResponse_Success{Success: &loginv1.SendInputSuccess{}}}), nil
}

// Close ends the account root's login flow. An absent flow is success.
func (s *Server) Close(ctx context.Context, req *connect.Request[loginv1.CloseRequest]) (*connect.Response[loginv1.CloseResponse], error) {
	if err := s.requireConfigDir(opClose, req.Msg.GetConfigDir()); err != nil {
		return nil, err
	}
	if err := s.manager.Close(ctx, req.Msg.GetConfigDir()); err != nil && !errors.Is(err, loginpty.ErrNoSession) {
		return connect.NewResponse(&loginv1.CloseResponse{Result: &loginv1.CloseResponse_Failed{Failed: &loginv1.CloseFailed{Detail: err.Error()}}}), nil
	}
	return connect.NewResponse(&loginv1.CloseResponse{Result: &loginv1.CloseResponse_Success{Success: &loginv1.CloseSuccess{}}}), nil
}

// streamContext ends with the request, or when the server drains.
func (s *Server) streamContext(ctx context.Context) (context.Context, context.CancelFunc, error) {
	select {
	case <-s.draining:
		return nil, nil, connect.NewError(connect.CodeUnavailable, errDraining)
	default:
	}
	ctx, cancel := context.WithCancel(ctx)
	inflight.Standing(func() {
		select {
		case <-s.draining:
			cancel()
		case <-ctx.Done():
		}
	})
	return ctx, cancel, nil
}

// Watch streams the account root's terminal: the scrollback, then live output,
// ending on the closed frame. A root with no flow is answered by the
// no_login_open frame alone.
func (s *Server) Watch(ctx context.Context, req *connect.Request[loginv1.WatchRequest], stream *connect.ServerStream[loginv1.WatchResponse]) error {
	configDir := req.Msg.GetConfigDir()
	if err := s.requireConfigDir(opWatch, configDir); err != nil {
		return err
	}
	ctx, cancel, err := s.streamContext(ctx)
	if err != nil {
		return err
	}
	defer cancel()
	frames, err := s.manager.Watch(ctx, configDir)
	if errors.Is(err, loginpty.ErrNoSession) {
		return stream.Send(&loginv1.WatchResponse{Frame: &loginv1.WatchResponse_NoLoginOpen{NoLoginOpen: &loginv1.WatchNoLoginOpen{}}})
	}
	if err != nil {
		return connect.NewError(connect.CodeInternal, err)
	}
	for {
		select {
		case <-ctx.Done():
			s.log.Debug(opWatch, "a terminal watch ended on cancellation", dlog.Context{"config_dir": configDir})
			return nil
		case frame, ok := <-frames:
			if !ok {
				return nil
			}
			if err := stream.Send(terminalFrame(frame)); err != nil {
				s.log.Debug(opWatch, "a terminal watch ended: its caller is gone", dlog.Context{"config_dir": configDir, "cause": err.Error()})
				return err
			}
			if frame.Closed {
				return nil
			}
		}
	}
}

// terminalFrame renders one pty frame. Closed is the stream's last frame, and
// the two arms are never both set.
func terminalFrame(frame loginpty.Output) *loginv1.WatchResponse {
	if frame.Closed {
		return &loginv1.WatchResponse{Frame: &loginv1.WatchResponse_Closed{Closed: &loginv1.WatchClosed{}}}
	}
	return &loginv1.WatchResponse{Frame: &loginv1.WatchResponse_Bytes{Bytes: &loginv1.WatchBytes{Data: frame.Bytes}}}
}

// WatchFlows sends the account roots whose flow is open now, then every
// opening and ending, until the caller goes away.
func (s *Server) WatchFlows(ctx context.Context, _ *connect.Request[loginv1.WatchFlowsRequest], stream *connect.ServerStream[loginv1.WatchFlowsResponse]) error {
	ctx, cancel, err := s.streamContext(ctx)
	if err != nil {
		return err
	}
	defer cancel()
	watcher, unwatch := s.flows.watch()
	defer unwatch()
	for {
		batch, err := watcher.next(ctx)
		if err != nil {
			return nil
		}
		for _, event := range batch {
			if err := stream.Send(event); err != nil {
				s.log.Debug(opWatchFlows, "a flow watch ended: its caller is gone", dlog.Context{"cause": err.Error()})
				return err
			}
		}
	}
}
