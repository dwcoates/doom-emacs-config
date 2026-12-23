// Package webfootprint records the memory footprint of every WebKit web
// content process on the host, once a minute.
//
// WHY IT EXISTS (2026-10-15). Every workspace page was then an iframe of the
// one webhost, so all of them lived in ONE web content process. On 2026-10-15
// that process had run 25 hours and stood at a 10 GB footprint (1.8 GB
// resident), and its main thread stalled every 30 seconds for 0.4-1.5s
// (`webhost.stall`). Nothing recorded the footprint, so whether it grows
// with the day, and whether the stalls follow it, could not be read from
// the logs.
//
// EACH PROCESS NAMES ITS PAGE (2026-12-14). Each workspace page is now a web
// view of its own, in a process of its own, so a sample names the workspace
// whose page each process holds: the daemon answers every page view's process
// as Emacs reported it (procmetrics.HostProcesses.Pages), asked once per
// sample. A process no page view claims (the webhost's, the sidebar's, another
// app's) is listed with no workspace.
//
// The footprint is macOS's phys_footprint: what the kernel charges the
// process, compressed and swapped pages included, which resident size alone
// misses by a factor of five here (on Linux, its private anonymous memory,
// resident or swapped). It is read through the metrics
// collector's kernel reader (procmetrics), so the log record and the
// zettel_process_footprint_bytes series read the same figure, and no tool
// is spawned to read it.
package webfootprint

import (
	"context"
	"errors"
	"fmt"
	"sort"
	"sync"
	"time"

	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/procmetrics"
)

// Every is how often the footprints are sampled.
const Every = time.Minute

const op = "daemon.webfootprint"

// Deps are the sampler's collaborators, every one required.
type Deps struct {
	Reader procmetrics.Reader
	Clock  clock.Clock
	Log    dlog.Logger
	// Peer answers the daemon's page view processes; an unreachable daemon
	// answers none, and the sample names no page.
	Peer procmetrics.DaemonPeer
}

// Sampler samples the web content processes' footprints.
type Sampler struct {
	deps Deps

	mu     sync.Mutex
	latest Reading
	read   bool
}

// Reading is one sample's measure: when it was read, how many web content
// processes the host ran, the largest one's footprint, and every process it
// read, largest first.
type Reading struct {
	At           time.Time
	Processes    int
	LargestBytes int64
	Footprints   []Process
}

// Latest answers the last sample that read every process, false before one
// has (the stall beat states it beside the pages it names).
func (s *Sampler) Latest() (Reading, bool) {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.latest, s.read
}

// New builds a sampler.
func New(deps Deps) (*Sampler, error) {
	if deps.Reader == nil || deps.Clock == nil || deps.Log == nil || deps.Peer == nil {
		return nil, errors.New("webfootprint: a reader, a clock, a logger and the daemon peer are required")
	}
	return &Sampler{deps: deps}, nil
}

// Process is one web content process's sample.
type Process struct {
	PID            int
	FootprintBytes int64
	ResidentBytes  int64
	Elapsed        string
	// Workspace is the workspace whose page the process holds, empty for a
	// process no page view claims.
	Workspace string
}

// Run samples every Every until ctx ends.
func (s *Sampler) Run(ctx context.Context) {
	_ = clock.Repeat(ctx, s.deps.Clock, Every, Every, s.Sample)
}

// Sample records one sample: every web content process's footprint, the
// largest first, in one record. A read that fails is recorded at ERROR and
// the sample is skipped; a process that exits while it is read is left out.
func (s *Sampler) Sample(context.Context) {
	procs, err := s.list()
	if err != nil {
		s.deps.Log.Error(op, "could not list the web content processes", dlog.Context{"cause": err.Error()})
		return
	}
	read := procs[:0]
	for _, p := range procs {
		u, err := s.deps.Reader.Usage(p.PID)
		if errors.Is(err, procmetrics.ErrGone) {
			continue
		}
		if err != nil {
			s.deps.Log.Error(op, "could not read a web content process's footprint", dlog.Context{
				"pid": p.PID, "cause": err.Error(),
			})
			return
		}
		p.FootprintBytes, p.ResidentBytes = int64(u.FootprintBytes), int64(u.ResidentBytes)
		read = append(read, p)
	}
	procs = read
	pages := s.deps.Peer.Processes().Pages
	for i := range procs {
		procs[i].Workspace = pages[procs[i].PID]
	}
	sort.Slice(procs, func(i, j int) bool { return procs[i].FootprintBytes > procs[j].FootprintBytes })
	listed := make([]map[string]any, 0, len(procs))
	for _, p := range procs {
		entry := map[string]any{
			"pid": p.PID, "footprint_mb": p.FootprintBytes >> 20, "resident_mb": p.ResidentBytes >> 20, "elapsed": p.Elapsed,
		}
		if p.Workspace != "" {
			entry["workspace"] = p.Workspace
		}
		listed = append(listed, entry)
	}
	largest := int64(0)
	if len(procs) > 0 {
		largest = procs[0].FootprintBytes >> 20
	}
	reading := Reading{At: s.deps.Clock.Now(), Processes: len(procs), Footprints: append([]Process(nil), procs...)}
	if len(procs) > 0 {
		reading.LargestBytes = procs[0].FootprintBytes
	}
	s.mu.Lock()
	s.latest, s.read = reading, true
	s.mu.Unlock()
	s.deps.Log.Info(op, "the largest web content process's footprint is {largest_footprint_mb} MB", dlog.Context{
		"processes": listed, "largest_footprint_mb": largest,
	})
}

// list answers every web content process on the host with its age.
func (s *Sampler) list() ([]Process, error) {
	pids, err := s.deps.Reader.PIDs()
	if err != nil {
		return nil, err
	}
	now := s.deps.Clock.Now()
	name := s.deps.Reader.Platform().WebContentName
	var procs []Process
	for _, pid := range pids {
		id, err := s.deps.Reader.Identity(pid)
		if errors.Is(err, procmetrics.ErrGone) {
			continue
		}
		if err != nil {
			return nil, err
		}
		if id.Name != name {
			continue
		}
		started := time.UnixMicro(id.StartUnixMicros)
		procs = append(procs, Process{PID: pid, Elapsed: FormatElapsed(now.Sub(started))})
	}
	return procs, nil
}

// FormatElapsed renders an age the way `ps -o etime` does, which is how
// these records have always spelled it: [[dd-]hh:]mm:ss.
func FormatElapsed(d time.Duration) string {
	if d < 0 {
		d = 0
	}
	total := int64(d / time.Second)
	days, rem := total/86400, total%86400
	hours, rem := rem/3600, rem%3600
	minutes, seconds := rem/60, rem%60
	switch {
	case days > 0:
		return fmt.Sprintf("%d-%02d:%02d:%02d", days, hours, minutes, seconds)
	case hours > 0:
		return fmt.Sprintf("%02d:%02d:%02d", hours, minutes, seconds)
	default:
		return fmt.Sprintf("%02d:%02d", minutes, seconds)
	}
}
