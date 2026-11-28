package loginrpc

import (
	"context"
	"errors"
	"fmt"
	"net/http"

	"connectrpc.com/connect"

	loginv1 "agentrepl/proto/login/v1"
	"agentrepl/proto/login/v1/loginv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
)

// Operations the client's records carry.
const (
	opClientOpen       = "login.rpc.client.open"
	opClientSendInput  = "login.rpc.client.send_input"
	opClientClose      = "login.rpc.client.close"
	opClientWatch      = "login.rpc.client.watch"
	opClientWatchFlows = "login.rpc.client.watch_flows"
)

// ErrUnavailable is a call that never reached the service or never came back:
// the service is down, restarting, or its socket is absent.
var ErrUnavailable = errors.New("loginrpc: the login service is unavailable")

// ErrNoLoginOpen answers a verb or a watch that addresses an account root with
// no login flow running.
var ErrNoLoginOpen = errors.New("loginrpc: no login flow is open for this account root")

// SpawnFailed is the service's answer that the vendor's login could not be
// started.
type SpawnFailed struct{ Detail string }

func (e *SpawnFailed) Error() string { return e.Detail }

// Output is one frame of an account root's terminal. Exactly one field is
// set.
type Output struct {
	// Bytes is raw terminal output, drawn verbatim.
	Bytes []byte
	// Closed reports that the pty ended; it is the stream's last frame.
	Closed bool
}

// Resize is a terminal geometry change.
type Resize struct {
	Rows int32
	Cols int32
}

// FlowObserver is told when an account root's login flow opens and ends, in
// that order and once each per flow.
type FlowObserver interface {
	LoginOpened(configDir string)
	LoginEnded(configDir string)
}

// Client is the daemon's view of the Login service. It speaks login.v1's own
// messages and no core message: the daemon's server translates between the
// two.
//
// LOGGING OWNERSHIP. A call that cannot reach the service is recorded here,
// once, where the connection failed. What the service refuses is the service's
// own record.
type Client struct {
	rpc       loginv1connect.LoginClient
	closeIdle func()
	log       dlog.Logger
}

// NewClient answers a client over rpc. closeIdle closes the idle connections
// rpc holds, so a follow's next connection dials fresh: a connection that
// ended is never reused, since the service behind it may be the one going
// away.
func NewClient(rpc loginv1connect.LoginClient, closeIdle func(), log dlog.Logger) (*Client, error) {
	switch {
	case rpc == nil:
		return nil, errors.New("loginrpc: a service client is required")
	case closeIdle == nil:
		return nil, errors.New("loginrpc: a way to close idle connections is required")
	case log == nil:
		return nil, errors.New("loginrpc: a logger is required")
	}
	return &Client{rpc: rpc, closeIdle: closeIdle, log: log}, nil
}

// Dial answers a service client over the unix socket at socketPath, and the
// function that closes its idle connections. Nothing is dialed until the first
// call.
func Dial(socketPath string) (loginv1connect.LoginClient, func()) {
	transport := h2cclient.UnixTransport(socketPath, nil)
	return loginv1connect.NewLoginClient(&http.Client{Transport: transport}, "http://login.uds"), transport.CloseIdleConnections
}

// unavailable records a call that did not come back and answers it as
// ErrUnavailable.
func (c *Client) unavailable(op, what, configDir string, err error) error {
	c.log.Error(op, "the login service could not complete {call}", dlog.Context{"call": what, "config_dir": configDir, "cause": err.Error(), "code": connect.CodeOf(err).String()})
	return fmt.Errorf("%w: %v", ErrUnavailable, err)
}

// Open starts the account root's login flow or joins the running one.
func (c *Client) Open(ctx context.Context, configDir string) error {
	resp, err := c.rpc.Open(ctx, connect.NewRequest(&loginv1.OpenRequest{ConfigDir: configDir}))
	if err != nil {
		return c.unavailable(opClientOpen, "open the login", configDir, err)
	}
	if failed := resp.Msg.GetSpawnFailed(); failed != nil {
		return &SpawnFailed{Detail: failed.GetDetail()}
	}
	return nil
}

// SendKeystrokes writes raw bytes to the account root's pty.
func (c *Client) SendKeystrokes(ctx context.Context, configDir string, data []byte) error {
	return c.sendInput(ctx, &loginv1.SendInputRequest{ConfigDir: configDir, Input: &loginv1.SendInputRequest_Keystrokes{Keystrokes: &loginv1.Keystrokes{Data: data}}})
}

// SendResize sets the account root's pty geometry.
func (c *Client) SendResize(ctx context.Context, configDir string, size Resize) error {
	return c.sendInput(ctx, &loginv1.SendInputRequest{ConfigDir: configDir, Input: &loginv1.SendInputRequest_Resize{Resize: &loginv1.Resize{Rows: size.Rows, Cols: size.Cols}}})
}

func (c *Client) sendInput(ctx context.Context, req *loginv1.SendInputRequest) error {
	resp, err := c.rpc.SendInput(ctx, connect.NewRequest(req))
	if err != nil {
		return c.unavailable(opClientSendInput, "carry the input", req.GetConfigDir(), err)
	}
	if resp.Msg.GetNoLoginOpen() != nil {
		return ErrNoLoginOpen
	}
	return nil
}

// Close ends the account root's login flow. An absent flow is success.
func (c *Client) Close(ctx context.Context, configDir string) error {
	resp, err := c.rpc.Close(ctx, connect.NewRequest(&loginv1.CloseRequest{ConfigDir: configDir}))
	if err != nil {
		return c.unavailable(opClientClose, "close the login", configDir, err)
	}
	if failed := resp.Msg.GetFailed(); failed != nil {
		return errors.New(failed.GetDetail())
	}
	return nil
}

// Watch attaches to the account root's terminal: the scrollback, then live
// output until the pty closes or ctx ends. The channel's last frame is
// Output{Closed: true} when the pty ended, and it is closed after the last
// frame. A root with no flow is ErrNoLoginOpen.
func (c *Client) Watch(ctx context.Context, configDir string) (<-chan Output, error) {
	ctx, cancel := context.WithCancel(ctx)
	stream, err := c.rpc.Watch(ctx, connect.NewRequest(&loginv1.WatchRequest{ConfigDir: configDir}))
	if err != nil {
		cancel()
		return nil, c.unavailable(opClientWatch, "open the terminal watch", configDir, err)
	}
	if !stream.Receive() {
		cancel()
		_ = stream.Close()
		return nil, c.unavailable(opClientWatch, "read the terminal watch's first frame", configDir, streamErr(stream.Err()))
	}
	first := stream.Msg()
	if first.GetNoLoginOpen() != nil {
		cancel()
		_ = stream.Close()
		return nil, ErrNoLoginOpen
	}
	out := make(chan Output)
	// inflight: joined: it ends with the stream or ctx, and closes out.
	go func() {
		defer close(out)
		defer cancel()
		defer func() { _ = stream.Close() }()
		for msg := first; ; {
			frame := Output{Bytes: msg.GetBytes().GetData(), Closed: msg.GetClosed() != nil}
			select {
			case out <- frame:
			case <-ctx.Done():
				return
			}
			if frame.Closed || !stream.Receive() {
				if err := stream.Err(); err != nil && ctx.Err() == nil {
					c.log.Error(opClientWatch, "the login service's terminal watch ended on a failure", dlog.Context{"config_dir": configDir, "cause": err.Error()})
				}
				return
			}
			msg = stream.Msg()
		}
	}()
	return out, nil
}

// streamErr answers err, or a stand-in for a stream that ended without one.
func streamErr(err error) error {
	if err == nil {
		return errors.New("the stream ended before its first frame")
	}
	return err
}

// FollowFlows follows the service's login flows until ctx ends, telling
// observer each opening and ending in order.
//
// THE FOLLOW IS CONNECTION-SCOPED. Each connection begins with the account
// roots whose flow is open, and the follow reconciles that standing with the
// roots it knows to be open: a root open now that it did not know is an
// opening, and one it knew that is absent is an ending. So a flow that began
// or ended while no connection was held, and every flow a restarted service
// lost with its ptys, is told on the next connection, with no timer and no
// retry. The socket is held by a socket holder, so a connection made while the
// service restarts queues until the next one accepts.
//
// A connection that served at least one message and ends is reopened at once.
// One that never served any ends the follow with an error, since reopening it
// at once would only spin.
func (c *Client) FollowFlows(ctx context.Context, observer FlowObserver) error {
	open := map[string]struct{}{}
	for {
		served, answered, err := c.followOnce(ctx, observer, open)
		if ctx.Err() != nil {
			return nil
		}
		// The next connection is a fresh one, never the one that ended.
		c.closeIdle()
		if !served && !answered {
			c.log.Error(opClientWatchFlows, "the login service's flow watch ended before it served; it is not reopened", dlog.Context{"cause": errString(err)})
			return fmt.Errorf("%w: %v", ErrUnavailable, errString(err))
		}
		c.log.Info(opClientWatchFlows, "the login service's flow watch ended; it is reopened on a fresh connection", dlog.Context{"cause": errString(err)})
	}
}

// followOnce runs one connection, telling observer what it serves.
func (c *Client) followOnce(ctx context.Context, observer FlowObserver, open map[string]struct{}) (served, answered bool, err error) {
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	stream, err := c.rpc.WatchFlows(ctx, connect.NewRequest(&loginv1.WatchFlowsRequest{}))
	if err != nil {
		return false, false, err
	}
	defer func() { _ = stream.Close() }()
	for stream.Receive() {
		served = true
		switch event := stream.Msg().GetEvent().(type) {
		case *loginv1.WatchFlowsResponse_Standing:
			reconcile(observer, open, event.Standing.GetOpenConfigDirs())
		case *loginv1.WatchFlowsResponse_Opened:
			dir := event.Opened.GetConfigDir()
			open[dir] = struct{}{}
			observer.LoginOpened(dir)
		case *loginv1.WatchFlowsResponse_Ended:
			dir := event.Ended.GetConfigDir()
			delete(open, dir)
			observer.LoginEnded(dir)
		}
	}
	err = stream.Err()
	return served, len(stream.ResponseHeader()) > 0, err
}

// reconcile tells observer the difference between the roots it knew open and
// the standing's: endings first, so a root never reads as opened twice.
func reconcile(observer FlowObserver, open map[string]struct{}, standing []string) {
	now := make(map[string]struct{}, len(standing))
	for _, dir := range standing {
		now[dir] = struct{}{}
	}
	for dir := range open {
		if _, ok := now[dir]; !ok {
			delete(open, dir)
			observer.LoginEnded(dir)
		}
	}
	for _, dir := range standing {
		if _, ok := open[dir]; !ok {
			open[dir] = struct{}{}
			observer.LoginOpened(dir)
		}
	}
}

func errString(err error) string {
	if err == nil {
		return "the stream ended cleanly"
	}
	return err.Error()
}
