// Package resourcesclient is the daemon's side of the Resource Manager
// service (resourcemanager.v1; docs/protobuf-design/resource-manager.md):
// the client the daemon passes the agent API's storage prune and worktree
// reap through, asks for the memory popups' process snapshot and sends its
// restart windows to, and the host verb the daemon serves the service.
//
// It holds no business logic: every message is passed through whole, and the
// daemon's agent API translates its own one to one (internal/server). It
// imports no service package, so the daemon's closure never carries the
// service's code.
package resourcesclient

import (
	"context"
	"errors"
	"fmt"
	"net/http"
	"time"

	"connectrpc.com/connect"

	rmv1 "agentrepl/proto/resourcemanager/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
)

// Operations the client's records carry.
const (
	opCall   = "daemon.resourcesclient.call"
	opWindow = "daemon.resourcesclient.window"
)

// EnvSocket overrides the service socket's default path for a test harness;
// the daemon's --resources-socket beats it. It is the service's own
// resourcesrpc.EnvSocket, spelled again so the daemon does not import the
// service's package.
const EnvSocket = "AGENT_REPL_RESOURCES_SOCKET"

// ErrUnavailable is a call that never reached the service or never came
// back: the service is down, restarting, or its socket is absent.
var ErrUnavailable = errors.New("resourcesclient: the Resource Manager is unavailable")

// SnapshotBound bounds the snapshot a memory popup asks for. The service
// answers it from memory (its last sample), so its time is the connection:
// a fresh connection to a serving Connect server over a unix socket took at
// worst 1.31ms over 300 connections on 2026-11-26 under the test runner's CPU
// governor (wifirpc), and under a gate's load a stall of tens of milliseconds
// is plausible, so 100ms is five times a 20ms stall.
const SnapshotBound = 100 * time.Millisecond

// Dial answers a service client over the unix socket at socketPath. Nothing
// is dialed until the first call.
func Dial(socketPath string) resourcemanagerv1connect.ResourceManagerClient {
	transport := h2cclient.UnixTransport(socketPath, nil)
	return resourcemanagerv1connect.NewResourceManagerClient(&http.Client{Transport: transport}, "http://resources.uds")
}

// Client is the daemon's view of the Resource Manager.
type Client struct {
	rpc resourcemanagerv1connect.ResourceManagerClient
	log dlog.Logger
}

// New builds a client over rpc.
func New(rpc resourcemanagerv1connect.ResourceManagerClient, log dlog.Logger) *Client {
	if rpc == nil || log == nil {
		panic("resourcesclient: a service client and a logger are required")
	}
	return &Client{rpc: rpc, log: log}
}

// unavailable records a call that failed and answers it as ErrUnavailable,
// with the call's own cause.
func (c *Client) unavailable(verb string, err error) error {
	c.log.Error(opCall, "a call to the Resource Manager failed", dlog.Context{"verb": verb, "cause": err.Error()})
	return fmt.Errorf("%w: %s: %w", ErrUnavailable, verb, err)
}

// PruneStorage passes the storage prune through, answering the service's
// response whole.
func (c *Client) PruneStorage(ctx context.Context, req *rmv1.PruneStorageRequest) (*rmv1.PruneStorageResponse, error) {
	resp, err := c.rpc.PruneStorage(ctx, connect.NewRequest(req))
	if err != nil {
		return nil, c.unavailable("PruneStorage", err)
	}
	return resp.Msg, nil
}

// ReapWorktrees passes the worktree reap through, answering the service's
// response whole.
func (c *Client) ReapWorktrees(ctx context.Context, req *rmv1.ReapWorktreesRequest) (*rmv1.ReapWorktreesResponse, error) {
	resp, err := c.rpc.ReapWorktrees(ctx, connect.NewRequest(req))
	if err != nil {
		return nil, c.unavailable("ReapWorktrees", err)
	}
	return resp.Msg, nil
}

// Snapshot answers the service's latest samples within SnapshotBound.
func (c *Client) Snapshot(ctx context.Context) (*rmv1.SnapshotResponse, error) {
	ctx, cancel := context.WithTimeout(ctx, SnapshotBound)
	defer cancel()
	resp, err := c.rpc.Snapshot(ctx, connect.NewRequest(&rmv1.SnapshotRequest{}))
	if err != nil {
		return nil, c.unavailable("Snapshot", err)
	}
	return resp.Msg, nil
}
