package procmetrics

import (
	"errors"
	"path/filepath"
	"sort"
	"strings"

	"zettel/daemon/internal/restarttiming"
)

// The process label's values, spelled once in restarttiming, whose resource
// windows name the groups they watch by them.
const (
	ProcessDaemon         = restarttiming.ProcessDaemon
	ProcessDaemonTools    = restarttiming.ProcessDaemonTools
	ProcessStore          = restarttiming.ProcessStore
	ProcessSidecar        = restarttiming.ProcessSidecar
	ProcessPersistentWifi = restarttiming.ProcessPersistentWifi
	ProcessWatcher        = restarttiming.ProcessWatcher
	ProcessChessboard     = restarttiming.ProcessChessboard
	ProcessNewsDigest     = restarttiming.ProcessNewsDigest
	ProcessResources      = restarttiming.ProcessResources
	ProcessShim           = restarttiming.ProcessShim
	ProcessShimTools      = restarttiming.ProcessShimTools
	ProcessEmacs          = restarttiming.ProcessEmacs
	// The WebKit processes Emacs is responsible for, by role.
	ProcessWebKitWebContent = restarttiming.ProcessWebKitWebContent
	ProcessWebKitNetworking = restarttiming.ProcessWebKitNetworking
	ProcessWebKitGPU        = restarttiming.ProcessWebKitGPU
)

// webkitRoles maps a WebKit process's role to its group. It is the closed
// set of WebKit groups: a role not named here is no group at all
// (classification.unknownWebKit). Each Platform names its own processes'
// roles (Platform.WebKitRole).
var webkitRoles = map[string]string{
	"WebContent": ProcessWebKitWebContent,
	"Networking": ProcessWebKitNetworking,
	"GPU":        ProcessWebKitGPU,
}

// The binaries' process names (buildreport.ServiceStore and ServiceSidecar
// name the same binaries).
const (
	storeName   = "shim-store"
	sidecarName = "shim-claude-sidecar"
	// wifiName is the persistent-wifi service's binary (buildreport.ServicePersistentWifi
	// names the same one).
	wifiName = "zettel-wifi"
	// watcherName is the Watcher service's binary (buildreport.ServiceWatcher
	// names the same one).
	watcherName = "zettel-watcher"
	// chessboardName is the chess board service's binary
	// (buildreport.ServiceChessboard names the same one).
	chessboardName = "zettel-chessboard"
	// newsDigestName is the news digest service's binary
	// (buildreport.ServiceNewsDigest names the same one).
	newsDigestName = "zettel-newsdigest"
	nodeName       = "node"
	// holderName is the vendor holder's binary (deploy.VendorHolderBinary
	// names the same one).
	holderName = "vendor-holder"
)

// Group is a set of processes measured together. Workspace is set for a
// shim and its tools only.
type Group struct {
	Process   string
	Workspace string
}

// classification is one scrape's answer: each Zettel process's group,
// the argv reads that failed for a reason other than the process exiting,
// and the names of Emacs's WebKit processes whose role webkitRoles does not
// name, which are measured in no group.
type classification struct {
	groups        map[int]Group
	errs          []error
	unknownWebKit []string
}

// classify sorts the host's processes into Zettel's groups (see the
// package comment for the rules). self is the Resource Manager, daemon the
// daemon (0 while it is down), emacs the pid of the
// Emacs whose stream stands (0 for none), sockDir the directory its shims
// listen in, holderDir the one their vendor holders listen in, and platform the rules of the kernel the identities came from.
func classify(platform Platform, ids map[int]Identity, self, daemon, emacs int, sockDir, holderDir string, args func(int) ([]string, error)) classification {
	out := classification{groups: map[int]Group{}}
	// AN EMACS THAT HAS EXITED IS NOBODY: its stream's end has not been
	// observed yet, and a pid it no longer holds names no process of ours.
	if _, alive := ids[emacs]; !alive {
		emacs = 0
	}
	children := map[int][]int{}
	pids := make([]int, 0, len(ids))
	for pid, id := range ids {
		pids = append(pids, pid)
		children[id.PPID] = append(children[id.PPID], pid)
	}
	sort.Ints(pids)
	// shims are the shims and the vendor holders, whose descendants are both
	// their workspace's tools.
	var shims, services []int
	// services are the auxiliary services' pids, whose descendants are
	// their own; servicesGroup is each one's group.
	servicesGroup := map[int]Group{}
	for _, pid := range pids {
		id := ids[pid]
		role, webkit := platform.WebKitRole(ids, id, emacs)
		switch {
		case pid == self:
			out.groups[pid] = Group{Process: ProcessResources}
		case daemon != 0 && pid == daemon:
			out.groups[pid] = Group{Process: ProcessDaemon}
		case pid == emacs:
			out.groups[pid] = Group{Process: ProcessEmacs}
		case id.Name == storeName && platform.ServiceParent(ids, id.PPID):
			out.groups[pid] = Group{Process: ProcessStore}
		case id.Name == sidecarName && platform.ServiceParent(ids, id.PPID):
			out.groups[pid] = Group{Process: ProcessSidecar}
		case id.Name == wifiName && platform.ServiceParent(ids, id.PPID):
			out.groups[pid] = Group{Process: ProcessPersistentWifi}
			services = append(services, pid)
			servicesGroup[pid] = out.groups[pid]
		case id.Name == watcherName && platform.ServiceParent(ids, id.PPID):
			out.groups[pid] = Group{Process: ProcessWatcher}
			services = append(services, pid)
			servicesGroup[pid] = out.groups[pid]
		case id.Name == chessboardName && platform.ServiceParent(ids, id.PPID):
			out.groups[pid] = Group{Process: ProcessChessboard}
		case id.Name == newsDigestName && platform.ServiceParent(ids, id.PPID):
			out.groups[pid] = Group{Process: ProcessNewsDigest}
			services = append(services, pid)
			servicesGroup[pid] = out.groups[pid]
		case emacs != 0 && webkit:
			group, ok := webkitRoles[role]
			if !ok {
				out.unknownWebKit = append(out.unknownWebKit, id.Name)
				continue
			}
			out.groups[pid] = Group{Process: group}
		case id.Name == nodeName || id.Name == holderName:
			argv, err := args(pid)
			if err != nil {
				if !errors.Is(err, ErrGone) {
					out.errs = append(out.errs, err)
				}
				continue
			}
			if ws, ok := shimWorkspace(argv, sockDir); ok {
				out.groups[pid] = Group{Process: ProcessShim, Workspace: ws}
				shims = append(shims, pid)
			} else if ws, ok := socketWorkspace(argv, "--socket", holderDir, ""); ok {
				out.groups[pid] = Group{Process: ProcessShimTools, Workspace: ws}
				shims = append(shims, pid)
			}
		}
	}
	// A SHIM'S DESCENDANTS ARE ITS TOOLS, the daemon's other descendants are
	// the daemon's: shims first, so a shim the daemon spawned keeps its own.
	for _, shim := range shims {
		claimDescendants(out.groups, children, shim, Group{Process: ProcessShimTools, Workspace: out.groups[shim].Workspace})
	}
	// AN AUXILIARY SERVICE'S DESCENDANTS ARE ITS OWN: the tools the
	// persistent-wifi, Watcher, chess board and news digest services run are measured with each, not
	// with the daemon.
	for _, service := range services {
		claimDescendants(out.groups, children, service, servicesGroup[service])
	}
	// THE RESOURCE MANAGER'S DESCENDANTS ARE ITS OWN (the git its reaper
	// runs), as the persistent-wifi service's are.
	claimDescendants(out.groups, children, self, Group{Process: ProcessResources})
	if daemon != 0 {
		claimDescendants(out.groups, children, daemon, Group{Process: ProcessDaemonTools})
	}
	return out
}

// claimDescendants puts every unclassified descendant of root in group,
// without descending into an already classified one (a shim under the
// daemon).
func claimDescendants(groups map[int]Group, children map[int][]int, root int, group Group) {
	for _, child := range children[root] {
		if _, classified := groups[child]; classified {
			continue
		}
		groups[child] = group
		claimDescendants(groups, children, child, group)
	}
}

// shimWorkspace answers the workspace a shim's argv serves: the name of the
// socket it listens on in sockDir, `<workspace>[.nN].sock`.
func shimWorkspace(argv []string, sockDir string) (string, bool) {
	return socketWorkspace(argv, "--listen", sockDir, ".sock")
}

// socketWorkspace answers the workspace that the socket argv names under flag
// belongs to, when that socket is in dir and named with suffix: the socket's
// name up to its first dot.
func socketWorkspace(argv []string, flag, dir, suffix string) (string, bool) {
	for i := 0; i+1 < len(argv); i++ {
		if argv[i] != flag {
			continue
		}
		socket := argv[i+1]
		if filepath.Dir(socket) != filepath.Clean(dir) || !strings.HasSuffix(socket, suffix) {
			return "", false
		}
		ws, _, _ := strings.Cut(filepath.Base(socket), ".")
		return ws, ws != ""
	}
	return "", false
}
