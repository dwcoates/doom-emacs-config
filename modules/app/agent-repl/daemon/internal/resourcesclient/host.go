package resourcesclient

import (
	"context"
	"maps"
	"slices"

	"connectrpc.com/connect"

	rmv1 "agentrepl/proto/resourcemanager/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"

	"agent-repld/internal/ids"
)

// Emacs answers the pid of the Emacs whose WatchDaemon stream stands
// (runtimemetrics.Surface.EmacsPID).
type Emacs interface {
	EmacsPID() (int, bool)
}

// Pages answers the workspace of every page view whose web content process
// Emacs reported, by pid (pageheld.Table).
type Pages interface {
	Processes() map[int]ids.WorkspaceID
}

// Host serves resourcemanager.v1.ResourceManagerHost, the daemon's one verb
// for the Resource Manager: the daemon's own pid, its standing Emacs, and
// each page view's web content process.
type Host struct {
	// Self is this daemon's pid.
	Self  int
	Emacs Emacs
	Pages Pages
}

var _ resourcemanagerv1connect.ResourceManagerHostHandler = Host{}

// HostProcesses answers the daemon's pid, its standing Emacs and each page
// view's process, ordered by pid.
func (h Host) HostProcesses(context.Context, *connect.Request[rmv1.HostProcessesRequest]) (*connect.Response[rmv1.HostProcessesResponse], error) {
	resp := &rmv1.HostProcessesResponse{DaemonPid: int64(h.Self)}
	if pid, standing := h.Emacs.EmacsPID(); standing {
		resp.EmacsStanding, resp.EmacsPid = true, int64(pid)
	}
	pages := h.Pages.Processes()
	for _, pid := range slices.Sorted(maps.Keys(pages)) {
		resp.PageProcesses = append(resp.PageProcesses, &rmv1.HostPageProcess{Pid: uint32(pid), Workspace: string(pages[pid])})
	}
	return connect.NewResponse(resp), nil
}
