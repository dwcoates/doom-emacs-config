package resourcesclient

import (
	"context"

	"connectrpc.com/connect"

	rmv1 "agentrepl/proto/resourcemanager/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"
)

// Emacs answers the pid of the Emacs whose WatchDaemon stream stands
// (runtimemetrics.Surface.EmacsPID).
type Emacs interface {
	EmacsPID() (int, bool)
}

// Host serves resourcemanager.v1.ResourceManagerHost, the daemon's one verb
// for the Resource Manager: the daemon's own pid and its standing Emacs.
type Host struct {
	// Self is this daemon's pid.
	Self  int
	Emacs Emacs
}

var _ resourcemanagerv1connect.ResourceManagerHostHandler = Host{}

// HostProcesses answers the daemon's pid and its standing Emacs.
func (h Host) HostProcesses(context.Context, *connect.Request[rmv1.HostProcessesRequest]) (*connect.Response[rmv1.HostProcessesResponse], error) {
	resp := &rmv1.HostProcessesResponse{DaemonPid: int64(h.Self)}
	if pid, standing := h.Emacs.EmacsPID(); standing {
		resp.EmacsStanding, resp.EmacsPid = true, int64(pid)
	}
	return connect.NewResponse(resp), nil
}
