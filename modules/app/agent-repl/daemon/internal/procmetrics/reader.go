// Package procmetrics is the Resource Manager's PROCESS COLLECTOR
// (docs/PLAN-runtime-metrics.md; docs/protobuf-design/resource-manager.md):
// CPU, memory, disk, energy, threads and descriptors for every process
// agent-repl runs, and the host's own CPU, memory, disk and power, read from
// the kernel at scrape time.
//
// It runs in the Resource Manager service (daemon/cmd/agent-repl-resources),
// never in the daemon, and reads the kernel and, once per sample, the two pids
// only the daemon knows (Host). A slow kernel read therefore never stalls a
// prompt or a switch, and a daemon deploy never cuts its counters.
//
// WHAT IS AGENT-REPL'S is decided from the kernel's own records, so a shim
// adopted from a previous daemon or a process a successor inherited is
// counted exactly like one this daemon spawned:
//   - the Resource Manager is this process, and the daemon the pid the daemon
//     states (DaemonPeer);
//   - Emacs is the process whose WatchDaemon stream stands, which the daemon
//     states too;
//   - the WebKit processes are the ones macOS holds Emacs responsible for,
//     or on Linux WebKitGTK's processes descending from Emacs (Platform);
//   - the store and the sidecar are the processes named for their binaries
//     that the platform's service manager runs;
//   - a shim is a node process whose argv listens on
//     a shim socket, and the socket's name is its workspace;
//   - a vendor-holder listening on a socket in the holders' directory holds
//     one workspace's vendor CLI, and the socket's name is that workspace. It
//     is counted by its own argv because it outlives the shim that spawned it
//     and is then no shim's descendant;
//   - a shim's and a vendor-holder's descendants are its workspace's tools
//     (the vendor CLI, shim-lock, every command the agent runs), the daemon's
//     other descendants are its tools,
//     and the Resource Manager's are its own.
package procmetrics

import (
	"errors"
	"fmt"

	"agentrepl/logging/hostcpu"
)

// ErrGone is a process that exited between the listing and the read: an
// ordinary schedule, never an error worth recording.
var ErrGone = errors.New("procmetrics: the process is gone")

// Identity is what classifying a process needs, read for every process on
// the host.
type Identity struct {
	PID  int
	PPID int
	Name string
	// Responsible is the process macOS holds responsible for this one; Linux
	// has no such record and leaves it zero (Platform.WebKitRole).
	Responsible int
	// StartUnixMicros tells a reused pid from the process that held it.
	StartUnixMicros int64
}

// Usage is what is measured, read only for agent-repl's processes.
type Usage struct {
	CPUSeconds float64
	// ChildCPUSeconds is the CPU (user and system) of every child the
	// process has reaped, each with its own reaped children: a tool that
	// starts and exits between two samples is counted only through it.
	ChildCPUSeconds float64
	ResidentBytes   uint64
	FootprintBytes  uint64
	DiskReadBytes   uint64
	DiskWriteBytes  uint64
	// EnergyJoules is zero where the kernel attributes no energy
	// (Platform.MeasuresEnergy).
	EnergyJoules float64
	Threads      int
	OpenFDs      int
}

// Host is the host's own record.
type Host struct {
	// CPUSeconds is the time every processor spent in each mode since boot.
	CPUSeconds map[string]float64
	// MemoryBytes is physical memory by state, and MemoryTotalBytes all of it.
	MemoryBytes      map[string]uint64
	MemoryTotalBytes uint64
	// MemoryPressure is the kernel's pressure level: 1 normal, 2 warning, 4
	// critical; zero where the kernel has no level
	// (Platform.MeasuresMemoryPressure).
	MemoryPressure int
	// DiskFreeBytes and DiskTotalBytes are the volume holding the state root.
	DiskFreeBytes  uint64
	DiskTotalBytes uint64
}

// Reader reads the kernel. The real ones are reader_darwin.go's and
// reader_linux.go's; tests fake it.
type Reader interface {
	// Platform answers the rules of the kernel this reader reads.
	Platform() Platform
	// PIDs lists every process on the host.
	PIDs() ([]int, error)
	// Identity reads one process's identity; ErrGone when it already exited.
	Identity(pid int) (Identity, error)
	// Usage reads one process's usage; ErrGone when it already exited.
	Usage(pid int) (Usage, error)
	// Args reads one process's argv; ErrGone when it already exited.
	Args(pid int) ([]string, error)
	// Host reads the host, its disk figures for the volume holding path.
	Host(path string) (Host, error)
}

// hostCPUSeconds reads the host's CPU time in each mode through hostcpu, the
// one reader testrun's CPU governor shares, so the two never disagree on the
// host's load. Every platform's Host reads it here.
func hostCPUSeconds() (map[string]float64, error) {
	load, err := hostcpu.Read()
	if err != nil {
		return nil, fmt.Errorf("procmetrics: %w", err)
	}
	return map[string]float64{"user": load.User, "system": load.System, "idle": load.Idle, "nice": load.Nice}, nil
}
