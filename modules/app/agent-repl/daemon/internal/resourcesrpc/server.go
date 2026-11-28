// Package resourcesrpc is the Resource Manager service's Connect surface
// (resourcemanager.v1.ResourceManager) and its client of the daemon's host
// service (resourcemanager.v1.ResourceManagerHost).
//
// The service (cmd/agent-repl-resources) owns the process collector
// (internal/procmetrics) and its restart windows, the web-content sampler
// (internal/webfootprint), the storage sweep (internal/storagesweep) and the
// landed-worktree reaper (internal/worktreereap). Every message is the
// service's own package's; the daemon translates the agent API's one to one
// (internal/resourcesclient), so a change to a core proto never reaches here.
package resourcesrpc

import (
	"cmp"
	"context"
	"errors"
	"net"
	"net/http"
	"slices"
	"sync"
	"time"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"

	rmv1 "agentrepl/proto/resourcemanager/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/procmetrics"
	"agent-repld/internal/restarttiming"
	"agent-repld/internal/webfootprint"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket without editing a
// command line. The daemon's --resources-socket beats it.
const EnvSocket = "AGENT_REPL_RESOURCES_SOCKET"

// Operations every record of this package carries.
const (
	opServe  = "daemon.resourcesrpc.serve"
	opWindow = "daemon.resourcesrpc.window"
)

// readHeaderTimeout bounds a client's request headers on the unix socket,
// as wifirpc's does and for its reason: a fresh connection's headers took at
// worst 1.31ms over 300 connections on 2026-11-26 under the test runner's CPU
// governor, and under a gate's load a stall of tens of milliseconds is
// plausible, so 100ms is five times a 20ms stall. The only caller is the local
// daemon, so this bound only ever ends a connection that is stuck.
const readHeaderTimeout = 100 * time.Millisecond

// Processes is the process collector's latest sample (procmetrics.Collector).
type Processes interface {
	Latest() (procmetrics.Snapshot, bool)
}

// Footprint is the web-content sampler's latest reading (webfootprint.Sampler).
type Footprint interface {
	Latest() (webfootprint.Reading, bool)
}

// Deps are the server's collaborators, every one required.
type Deps struct {
	Storage   StorageSweep
	Worktrees WorktreeReaper
	Processes Processes
	Footprint Footprint
	// Windows measures a restart's watched processes (procmetrics.Windows).
	Windows restarttiming.Windows
	Log     dlog.Logger
}

// Server serves resourcemanager.v1.ResourceManager.
type Server struct {
	deps Deps
	http *http.Server

	// windows holds each open restart window's close by the daemon's id,
	// until CloseWindow or its bound.
	windowsMu sync.Mutex
	windows   map[string]func()
}

var _ resourcemanagerv1connect.ResourceManagerHandler = (*Server)(nil)

// NewServer builds a server over deps.
func NewServer(deps Deps) *Server {
	if deps.Storage == nil || deps.Worktrees == nil || deps.Processes == nil || deps.Footprint == nil || deps.Windows == nil || deps.Log == nil {
		panic("resourcesrpc: the storage sweep, the reaper, the process collector, the web sampler, the windows and a logger are required")
	}
	s := &Server{deps: deps, windows: map[string]func(){}}
	mux := http.NewServeMux()
	path, handler := resourcemanagerv1connect.NewResourceManagerHandler(s)
	mux.Handle(path, handler)
	s.http = &http.Server{Handler: h2c.NewHandler(mux, &http2.Server{}), ReadHeaderTimeout: readHeaderTimeout}
	return s
}

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error { return s.http.Serve(ln) }

// Shutdown drains the requests in flight within ctx. A sweep in flight is
// cut by ctx, and the daemon's caller answers its cut.
func (s *Server) Shutdown(ctx context.Context) error { return s.http.Shutdown(ctx) }

// Snapshot answers the latest process and web-content samples.
func (s *Server) Snapshot(context.Context, *connect.Request[rmv1.SnapshotRequest]) (*connect.Response[rmv1.SnapshotResponse], error) {
	resp := &rmv1.SnapshotResponse{}
	if snap, sampled := s.deps.Processes.Latest(); sampled {
		resp.ProcessesSampled = true
		if snap.Failed != nil {
			resp.ProcessesFailed = snap.Failed.Error()
		}
		for group, bytes := range snap.Footprints {
			resp.Footprints = append(resp.Footprints, &rmv1.GroupFootprint{Process: group.Process, Workspace: group.Workspace, Bytes: bytes})
		}
		sortFootprints(resp.Footprints)
	}
	if reading, read := s.deps.Footprint.Latest(); read {
		resp.WebSampled = true
		resp.Web = &rmv1.WebFootprint{AtUnixMicros: reading.At.UnixMicro(), Processes: int64(reading.Processes), LargestBytes: reading.LargestBytes}
	}
	return connect.NewResponse(resp), nil
}

// OpenWindow opens a restart window under the daemon's id. A repeated id
// opens nothing more. The window is forgotten at its bound, when the
// collector has already closed it unrecorded.
func (s *Server) OpenWindow(_ context.Context, req *connect.Request[rmv1.OpenWindowRequest]) (*connect.Response[rmv1.OpenWindowResponse], error) {
	m := req.Msg
	if m.GetWindowId() == "" || m.GetRestart() == "" || m.GetBoundNanos() == 0 {
		err := errors.New("a window needs its id, its restart and its bound")
		s.deps.Log.Error(opWindow, "refused a restart window the daemon asked for", dlog.Context{
			"window": m.GetWindowId(), "restart": m.GetRestart(), "phase": m.GetPhase(), "bound_nanos": m.GetBoundNanos(), "cause": err.Error()})
		return nil, connect.NewError(connect.CodeInvalidArgument, err)
	}
	bound := time.Duration(m.GetBoundNanos())
	watch := make([]restarttiming.Watched, 0, len(m.GetWatch()))
	for _, w := range m.GetWatch() {
		watch = append(watch, restarttiming.Watched{Process: w.GetProcess(), Workspace: ids.WorkspaceID(w.GetWorkspace())})
	}
	s.windowsMu.Lock()
	defer s.windowsMu.Unlock()
	if _, open := s.windows[m.GetWindowId()]; open {
		return connect.NewResponse(&rmv1.OpenWindowResponse{}), nil
	}
	s.windows[m.GetWindowId()] = s.deps.Windows.OpenWindow(restarttiming.Restart(m.GetRestart()), m.GetPhase(), bound, watch...)
	id := m.GetWindowId()
	time.AfterFunc(bound, func() { s.forget(id) })
	return connect.NewResponse(&rmv1.OpenWindowResponse{}), nil
}

// CloseWindow closes the window the daemon's id names. One already closed,
// past its bound or never opened is answered alike: the close is idempotent.
func (s *Server) CloseWindow(_ context.Context, req *connect.Request[rmv1.CloseWindowRequest]) (*connect.Response[rmv1.CloseWindowResponse], error) {
	if closeWindow := s.forget(req.Msg.GetWindowId()); closeWindow != nil {
		closeWindow()
	}
	return connect.NewResponse(&rmv1.CloseWindowResponse{}), nil
}

// sortFootprints orders the groups by process, then workspace, so the
// answer reads the same however the map iterates.
func sortFootprints(f []*rmv1.GroupFootprint) {
	slices.SortFunc(f, func(a, b *rmv1.GroupFootprint) int {
		return cmp.Or(cmp.Compare(a.GetProcess(), b.GetProcess()), cmp.Compare(a.GetWorkspace(), b.GetWorkspace()))
	})
}

// forget drops a window's close, answering it, nil when none is held.
func (s *Server) forget(id string) func() {
	s.windowsMu.Lock()
	defer s.windowsMu.Unlock()
	closeWindow := s.windows[id]
	delete(s.windows, id)
	return closeWindow
}
