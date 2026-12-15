package resourcesrpc

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"net/http"
	"sync"
	"time"

	"connectrpc.com/connect"

	rmv1 "agentrepl/proto/resourcemanager/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"

	"agent-repld/internal/daemonaddr"
	"agent-repld/internal/dlog"
	"agent-repld/internal/procmetrics"
)

// opHost is the operation of every record of the host client.
const opHost = "daemon.resourcesrpc.host"

// HostBound bounds one HostProcesses call. The daemon answers it from two
// slots it holds in memory, over loopback, so a serving daemon answers in
// about a millisecond. But the address daemon.addr advertises is published
// at the START of the daemon's boot, before its server serves (cmd/agent-repld
// publishOwnership), and by design a connection made meanwhile waits in the
// listener's backlog until the boot reaches serving. So the call's expected
// time is the daemon's boot: from its process start to its serving record it
// took 3.4s to 5.0s across fifteen production boots on 2026-12-01 (worst
// 5039ms), and 322ms in a test daemon under a merge gate's load. The bound is
// three times that worst boot (measuredBootToServing). Before, a 100ms bound
// sized for a serving daemon fired on the Resource Manager's first sample
// when it started beside a booting daemon, and recorded a daemon that was
// merely booting as one that did not answer (the 2026-12-01 merge gate,
// TestTheHarnessCountsTheLogRecordsOfEachTestsDaemon). A call past the bound
// is answered as no daemon, and recorded.
//
// A sample a booting daemon holds up waits out that boot, once a minute at
// most; a daemon that is advertised and never serves holds a sample for the
// whole bound, and that is the fault the record names.
const HostBound = 3 * measuredBootToServing

// measuredBootToServing is the worst daemon boot measured from its process
// start to its serving record, over fifteen production boots on 2026-12-01.
const measuredBootToServing = 5039 * time.Millisecond

// HostCaller makes one HostProcesses call to the daemon at address.
type HostCaller func(ctx context.Context, address string) (*rmv1.HostProcessesResponse, error)

// DialHost is the production HostCaller: a Connect call over loopback to the
// address daemon.addr advertises.
func DialHost(client *http.Client) HostCaller {
	return func(ctx context.Context, address string) (*rmv1.HostProcessesResponse, error) {
		rpc := resourcemanagerv1connect.NewResourceManagerHostClient(client, "http://"+address)
		resp, err := rpc.HostProcesses(ctx, connect.NewRequest(&rmv1.HostProcessesRequest{}))
		if err != nil {
			return nil, err
		}
		return resp.Msg, nil
	}
}

// HostPeer is the process collector's view of the daemon
// (procmetrics.DaemonPeer): each sample asks the daemon advertised in
// AddrPath for its pid and its standing Emacs. THE SERVICE NEVER HOLDS A PID
// THE DAEMON DID NOT ANSWER FOR THAT SAMPLE, so a daemon restart, a handover
// or a service restart is followed at the next sample with nothing to
// recover.
type HostPeer struct {
	AddrPath string
	Call     HostCaller
	Log      dlog.Logger

	// mu guards standing, which records each change of how the daemon
	// answered, so a daemon that stays down is recorded once.
	mu       sync.Mutex
	standing hostStanding
}

// hostStanding is how the daemon last answered.
type hostStanding int

const (
	hostUnasked hostStanding = iota
	hostAnswered
	// hostUnadvertised is no daemon advertised in daemon.addr: none has
	// started yet, or one is between a restart's exit and its successor's
	// publication. An expected state, recorded at INFO.
	hostUnadvertised
	// hostSilent is an advertised daemon that did not answer within
	// HostBound, recorded at ERROR.
	hostSilent
)

// errUnadvertised is a daemon.addr that is absent or names no address.
var errUnadvertised = errors.New("no daemon is advertised")

var _ procmetrics.DaemonPeer = (*HostPeer)(nil)

// Processes answers the daemon's processes, zero when it did not answer.
func (h *HostPeer) Processes() procmetrics.HostProcesses {
	resp, err := h.ask()
	h.note(err)
	if err != nil {
		return procmetrics.HostProcesses{}
	}
	out := procmetrics.HostProcesses{Daemon: int(resp.GetDaemonPid()), Pages: map[int]string{}}
	if resp.GetEmacsStanding() {
		out.Emacs = int(resp.GetEmacsPid())
	}
	for _, p := range resp.GetPageProcesses() {
		out.Pages[int(p.GetPid())] = p.GetWorkspace()
	}
	return out
}

// ask reads the advertisement and makes the bounded call.
func (h *HostPeer) ask() (*rmv1.HostProcessesResponse, error) {
	ad, err := daemonaddr.ReadAdvertisement(h.AddrPath)
	if errors.Is(err, fs.ErrNotExist) {
		return nil, fmt.Errorf("%w: %s does not exist", errUnadvertised, h.AddrPath)
	}
	if err != nil {
		return nil, err
	}
	if ad.Address == "" {
		return nil, fmt.Errorf("%w: %s names no address", errUnadvertised, h.AddrPath)
	}
	ctx, cancel := context.WithTimeout(context.Background(), HostBound)
	defer cancel()
	resp, err := h.Call(ctx, ad.Address)
	if err != nil {
		return nil, fmt.Errorf("ask the daemon at %s for its processes within %s: %w", ad.Address, HostBound, err)
	}
	return resp, nil
}

// note records a change of how the daemon answered.
func (h *HostPeer) note(err error) {
	standing := hostAnswered
	switch {
	case errors.Is(err, errUnadvertised):
		standing = hostUnadvertised
	case err != nil:
		standing = hostSilent
	}
	h.mu.Lock()
	defer h.mu.Unlock()
	if standing == h.standing {
		return
	}
	h.standing = standing
	switch standing {
	case hostAnswered:
		h.Log.Info(opHost, "the daemon answers its processes; the daemon and its Emacs are measured", nil)
	case hostUnadvertised:
		h.Log.Info(opHost, "no daemon is advertised; the daemon and Emacs are not measured until one is", dlog.Context{
			"addr_path": h.AddrPath, "cause": err.Error()})
	case hostSilent:
		h.Log.Error(opHost, "the daemon did not answer its processes; the daemon and Emacs are not measured until it does", dlog.Context{
			"addr_path": h.AddrPath, "bound": HostBound.String(), "cause": err.Error()})
	}
}
