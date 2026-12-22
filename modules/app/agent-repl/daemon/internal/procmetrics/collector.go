package procmetrics

import (
	"context"
	"errors"
	"sort"
	"strings"
	"sync"
	"time"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"

	"agentrepl/logging/causelog"

	"github.com/prometheus/client_golang/prometheus"
)

// Operation is the canonical log operation of every record this package
// writes.
const Operation = "daemon.metrics.process"

// Deps are the collector's collaborators, every one required.
type Deps struct {
	Reader Reader
	// Self is the Resource Manager's own pid, measured with the tools it
	// runs (ProcessResources).
	Self int
	// Host answers the processes only the daemon knows, read once per
	// sample: the daemon itself, and the Emacs whose WatchDaemon stream
	// stands, measured with the WebKit processes it is responsible for.
	Peer DaemonPeer
	// SockDir is the directory the daemon's shims listen in.
	SockDir string
	// HolderDir is the directory the shims' vendor holders listen in.
	HolderDir string
	// DiskPath is a path on the volume whose free space is reported (the
	// state root).
	DiskPath string
	// OnBattery answers whether the host runs on battery
	// (cpugov.Host.Power).
	OnBattery func() (bool, error)
	Log       dlog.Logger
}

// HostProcesses are the processes only the daemon knows, each zero when
// there is none: the daemon is down, or no Emacs stream stands.
type HostProcesses struct {
	Daemon int
	Emacs  int
	// Pages names the workspace whose page each web content process holds,
	// by pid: every page view Emacs reported a process for. Nil when the
	// daemon did not answer.
	Pages map[int]string
}

// DaemonPeer answers the daemon's HostProcesses. An unreachable daemon is answered
// as zero processes; the implementation records why.
type DaemonPeer interface {
	Processes() HostProcesses
}

// pidState is what the last sample read for one process.
type pidState struct {
	group Group
	start int64
	ppid  int
	usage Usage
}

// lifetime is the CPU a process and every child it reaped had used when it
// was read: what its parent's ChildCPUSeconds grows by once it is reaped.
func (s pidState) lifetime() float64 {
	return s.usage.CPUSeconds + s.usage.ChildCPUSeconds
}

// counted is CPU already counted for a parent's children that have exited
// but whose reap the parent's ChildCPUSeconds has not yet shown: the next
// child-time growth of that same process (its start) consumes it first.
type counted struct {
	start   int64
	seconds float64
}

// totals are a group's monotonic counters.
type totals struct {
	cpu, read, write, energy float64
}

// Collector is the process and host collector.
//
// COUNTERS STAY MONOTONIC ACROSS PROCESS CHURN. A group's CPU, disk and
// energy are not the sum of its live processes' lifetimes (a process exiting
// would make that sum fall, which a rate reads as a reset and a spike).
// Each sample (a scrape, or the daemon's own, Run) adds every live process's
// growth since the last sample; a process new to the group adds all it has
// used, except at the first sample, which only takes the baseline, so a
// daemon restart starts every counter from zero rather than from the
// lifetimes of processes that predate it. A reused pid is told from its
// predecessor by its start time.
//
// ONLY A PROCESS STARTED SINCE THE LAST SAMPLE COUNTS ITS LIFETIME. A process
// the last sample listed but measured in no group (an Emacs whose stream
// stood only after it, its WebKit processes, a process whose usage read
// failed) used its lifetime before that sample, so it takes its baseline
// when it joins a group: counting it would put hours of CPU from before the
// daemon started into the window that holds a takeover. A measured process
// that moves to another group carries only its growth there.
//
// A CHILD EXITING BETWEEN SAMPLES IS COUNTED THROUGH ITS PARENT. A process's
// CPU here is its own and its reaped children's (Usage.ChildCPUSeconds), so a
// tool that starts and exits between two samples still counts, in its
// parent's group. A child that WAS sampled is already counted up to its last
// read, so when it leaves, that last read's lifetime is owed against its
// parent's next child-time growth (reaped) and only the remainder counts.
type Collector struct {
	deps   Deps
	causes causelog.Tracker

	// sampling serializes whole process reads, the scrape's and the
	// daemon's own (Run): two reads folding into the counters out of order
	// would count the growth between them twice. Latest takes only mu, so a
	// popup never waits on a read.
	sampling sync.Mutex

	mu     sync.Mutex
	primed bool
	seen   map[int]pidState
	reaped map[int]counted
	// listed is every process the last sample listed, by pid, with its start
	// (unknownStart when its identity read failed): what tells a process
	// that predates that sample from one started since (account).
	listed map[int]int64
	totals map[Group]*totals
	// latest is the last sample's per-group footprints, for the rail's memory
	// popups (memorypopup), which read it between samples.
	latest Snapshot
	// sampled is whether any sample has run.
	sampled bool
	// hostBase is each CPU mode's host total at the first host read, so the
	// host's CPU counts from the daemon's start like every other counter
	// here: a counter since the host's boot read as all of the host's
	// history the first time a new run's series was queried.
	hostBase map[string]float64

	cpu, read, write, energy             *prometheus.Desc
	resident, footprint, threads, fds    *prometheus.Desc
	count                                *prometheus.Desc
	hostCPU, hostMemory, hostMemoryTotal *prometheus.Desc
	hostPressure, hostDiskFree           *prometheus.Desc
	hostDiskTotal, hostOnBattery         *prometheus.Desc
}

// New builds a collector.
func New(deps Deps) (*Collector, error) {
	if deps.Reader == nil || deps.Self <= 0 || deps.Peer == nil || deps.SockDir == "" || deps.HolderDir == "" || deps.DiskPath == "" || deps.OnBattery == nil || deps.Log == nil {
		return nil, errors.New("procmetrics: a reader, the service's own pid, the host, the socket directory, a disk path, a power source and a logger are required")
	}
	labels := []string{"process", "workspace"}
	desc := func(name, help string, l []string) *prometheus.Desc { return prometheus.NewDesc(name, help, l, nil) }
	return &Collector{
		deps:            deps,
		seen:            map[int]pidState{},
		totals:          map[Group]*totals{},
		hostBase:        map[string]float64{},
		cpu:             desc("agentrepl_process_cpu_seconds_total", "CPU seconds (user and system) a group of agent-repl processes, and every child they reaped, used since the daemon started.", labels),
		read:            desc("agentrepl_process_disk_read_bytes_total", "Bytes a group read from disk since the daemon started.", labels),
		write:           desc("agentrepl_process_disk_written_bytes_total", "Bytes a group wrote to disk since the daemon started.", labels),
		energy:          desc("agentrepl_process_energy_joules_total", "Energy the kernel attributes to a group since the daemon started (macOS only: Linux attributes none).", labels),
		resident:        desc("agentrepl_process_resident_bytes", "Resident memory of a group's live processes.", labels),
		footprint:       desc("agentrepl_process_footprint_bytes", "Physical footprint (compressed and swapped included) of a group's live processes.", labels),
		threads:         desc("agentrepl_process_threads", "Threads in a group's live processes.", labels),
		fds:             desc("agentrepl_process_open_fds", "Open file descriptors in a group's live processes.", labels),
		count:           desc("agentrepl_process_count", "Live processes in a group.", labels),
		hostCPU:         desc("agentrepl_host_cpu_seconds_total", "CPU seconds every processor spent in each mode since the daemon started.", []string{"mode"}),
		hostMemory:      desc("agentrepl_host_memory_bytes", "Physical memory by state.", []string{"state"}),
		hostMemoryTotal: desc("agentrepl_host_memory_total_bytes", "All physical memory.", nil),
		hostPressure:    desc("agentrepl_host_memory_pressure", "The kernel's memory pressure level: 1 normal, 2 warning, 4 critical (macOS only).", nil),
		hostDiskFree:    desc("agentrepl_host_disk_free_bytes", "Free bytes on the volume holding the state root.", nil),
		hostDiskTotal:   desc("agentrepl_host_disk_total_bytes", "Size of the volume holding the state root.", nil),
		hostOnBattery:   desc("agentrepl_host_on_battery", "1 while the host runs on battery, 0 on AC.", nil),
	}, nil
}

// Describe implements prometheus.Collector.
func (c *Collector) Describe(ch chan<- *prometheus.Desc) {
	for _, d := range []*prometheus.Desc{
		c.cpu, c.read, c.write, c.energy, c.resident, c.footprint, c.threads, c.fds, c.count,
		c.hostCPU, c.hostMemory, c.hostMemoryTotal, c.hostPressure, c.hostDiskFree, c.hostDiskTotal, c.hostOnBattery,
	} {
		ch <- d
	}
}

// Collect implements prometheus.Collector. Every read that fails for a
// reason other than a process exiting is recorded once per cause and omits
// only what it would have measured.
func (c *Collector) Collect(ch chan<- prometheus.Metric) {
	c.collectProcesses(ch)
	c.collectHost(ch)
	c.collectPower(ch)
}

// gauges are a group's point-in-time sums.
type gauges struct {
	resident, footprint uint64
	threads, fds, count int
}

// goneSince answers whether the process listed as WAS has gone since: a
// failed usage read of a process that exited meanwhile is the race of a
// process exiting, not a failure. The kernel need not answer ESRCH for it (a
// process mid-exit answered EPERM, 2026-10-22), so the process is asked for
// again, and gone, or replaced by another process under its pid, is gone.
func (c *Collector) goneSince(pid int, was Identity) bool {
	now, err := c.deps.Reader.Identity(pid)
	if errors.Is(err, ErrGone) {
		return true
	}
	return err == nil && now.StartUnixMicros != was.StartUnixMicros
}

// Snapshot is one sample's physical footprint per group: what the rail's
// memory popups draw.
type Snapshot struct {
	// Footprints holds every group a live process was in, summed.
	Footprints map[Group]uint64
	// Failed is set when the sample could not list the host's processes, so
	// it measured nothing; Footprints is then empty.
	Failed error
}

// Latest answers the latest sample's snapshot, false before the first one.
// The figures are at most SampleEvery old (Run), fresher while the metrics
// store scrapes.
func (c *Collector) Latest() (Snapshot, bool) {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.latest, c.sampled
}

// SampleEvery is how often the daemon samples its processes itself (Run).
const SampleEvery = time.Minute

// Run samples the processes once at once and then every SampleEvery until
// ctx ends, answering ctx.Err(). THE POPUPS' FIGURES ARE THE DAEMON'S OWN:
// they never wait on the metrics store's first scrape, nor go stale while it
// is down or before a successor's target is scraped. One sample is a kernel
// read of the host's process table, the same read every scrape makes.
func (c *Collector) Run(ctx context.Context, clk clock.Clock) error {
	return clock.Repeat(ctx, clk, 0, SampleEvery, func(context.Context) { c.sample() })
}

func (c *Collector) collectProcesses(ch chan<- prometheus.Metric) {
	sums, snapshot, ok := c.sample()
	if !ok {
		return
	}
	groups := make([]Group, 0, len(snapshot))
	for g := range snapshot {
		groups = append(groups, g)
	}
	sort.Slice(groups, func(i, j int) bool {
		return groups[i].Process+"/"+groups[i].Workspace < groups[j].Process+"/"+groups[j].Workspace
	})
	measuresEnergy := c.deps.Reader.Platform().MeasuresEnergy
	for _, g := range groups {
		t, s := snapshot[g], sums[g]
		lv := []string{g.Process, g.Workspace}
		ch <- prometheus.MustNewConstMetric(c.cpu, prometheus.CounterValue, t.cpu, lv...)
		ch <- prometheus.MustNewConstMetric(c.read, prometheus.CounterValue, t.read, lv...)
		ch <- prometheus.MustNewConstMetric(c.write, prometheus.CounterValue, t.write, lv...)
		if measuresEnergy {
			ch <- prometheus.MustNewConstMetric(c.energy, prometheus.CounterValue, t.energy, lv...)
		}
		ch <- prometheus.MustNewConstMetric(c.resident, prometheus.GaugeValue, float64(s.resident), lv...)
		ch <- prometheus.MustNewConstMetric(c.footprint, prometheus.GaugeValue, float64(s.footprint), lv...)
		ch <- prometheus.MustNewConstMetric(c.threads, prometheus.GaugeValue, float64(s.threads), lv...)
		ch <- prometheus.MustNewConstMetric(c.fds, prometheus.GaugeValue, float64(s.fds), lv...)
		ch <- prometheus.MustNewConstMetric(c.count, prometheus.GaugeValue, float64(s.count), lv...)
	}
}

// sample reads every agent-repl process once, folds the read into the
// counters and the latest snapshot, and answers each group's gauges and a
// copy of its counters; false when the host's processes could not be listed.
func (c *Collector) sample() (map[Group]gauges, map[Group]totals, bool) {
	c.sampling.Lock()
	defer c.sampling.Unlock()
	pids, err := c.deps.Reader.PIDs()
	if !c.note("list", err) {
		c.mu.Lock()
		c.latest, c.sampled = Snapshot{Failed: err}, true
		c.mu.Unlock()
		return nil, nil, false
	}
	ids := make(map[int]Identity, len(pids))
	listed := make(map[int]int64, len(pids))
	var identityErr error
	for _, pid := range pids {
		id, err := c.deps.Reader.Identity(pid)
		switch {
		case err == nil:
			ids[pid] = id
			listed[pid] = id.StartUnixMicros
		case !errors.Is(err, ErrGone):
			identityErr = err
			listed[pid] = unknownStart
		}
	}
	c.note("identity", identityErr)
	host := c.deps.Peer.Processes()
	classified := classify(c.deps.Reader.Platform(), ids, c.deps.Self, host.Daemon, host.Emacs, c.deps.SockDir, c.deps.HolderDir, c.deps.Reader.Args)
	c.note("argv", errors.Join(classified.errs...))
	c.noteUnknownWebKit(classified.unknownWebKit)

	live := map[int]pidState{}
	var usageErr error
	for pid, group := range classified.groups {
		u, err := c.deps.Reader.Usage(pid)
		switch {
		case err == nil:
			live[pid] = pidState{group: group, start: ids[pid].StartUnixMicros, ppid: ids[pid].PPID, usage: u}
		case !errors.Is(err, ErrGone) && !c.goneSince(pid, ids[pid]):
			usageErr = err
		}
	}
	c.note("usage", usageErr)

	c.mu.Lock()
	sums := c.account(live, listed)
	footprints := make(map[Group]uint64, len(sums))
	for g, s := range sums {
		footprints[g] = s.footprint
	}
	c.latest, c.sampled = Snapshot{Footprints: footprints}, true
	snapshot := make(map[Group]totals, len(c.totals))
	for g, t := range c.totals {
		snapshot[g] = *t
	}
	c.mu.Unlock()
	return sums, snapshot, true
}

// unknownStart is a listed process whose identity read failed: it was alive,
// but its start is unknown.
const unknownStart = -1

// account folds one scrape's live processes into the counters and answers
// each group's gauges; listed is every process the scrape listed. A group
// keeps its counters after its last process leaves (its gauges read zero),
// so a workspace's shim restarting continues one series. Called with c.mu
// held.
func (c *Collector) account(live map[int]pidState, listed map[int]int64) map[Group]gauges {
	c.oweLeavers(live)
	sums := map[Group]gauges{}
	for pid, now := range live {
		t := c.totals[now.group]
		if t == nil {
			t = &totals{}
			c.totals[now.group] = t
		}
		prev, known := c.seen[pid]
		switch {
		case !c.primed:
			// The baseline: nothing counted.
		case known && prev.start == now.start:
			t.cpu += nonNegative(now.usage.CPUSeconds - prev.usage.CPUSeconds)
			t.cpu += c.unowed(pid, now.start, nonNegative(now.usage.ChildCPUSeconds-prev.usage.ChildCPUSeconds))
			t.read += nonNegative(float64(now.usage.DiskReadBytes) - float64(prev.usage.DiskReadBytes))
			t.write += nonNegative(float64(now.usage.DiskWriteBytes) - float64(prev.usage.DiskWriteBytes))
			t.energy += nonNegative(now.usage.EnergyJoules - prev.usage.EnergyJoules)
		case c.listedBefore(pid, now.start):
			// Alive at the last sample, measured in no group then: its
			// lifetime predates that sample, so it takes its baseline.
		default:
			t.cpu += now.lifetime()
			t.read += float64(now.usage.DiskReadBytes)
			t.write += float64(now.usage.DiskWriteBytes)
			t.energy += now.usage.EnergyJoules
		}
		s := sums[now.group]
		s.resident += now.usage.ResidentBytes
		s.footprint += now.usage.FootprintBytes
		s.threads += now.usage.Threads
		s.fds += now.usage.OpenFDs
		s.count++
		sums[now.group] = s
	}
	c.seen = live
	c.listed = listed
	c.primed = true
	return sums
}

// listedBefore answers whether the last sample listed the process pid
// started at start: a pid it listed with an unknown start counts as the same
// process, so a failed identity read never counts a lifetime. Called with
// c.mu held.
func (c *Collector) listedBefore(pid int, start int64) bool {
	was, ok := c.listed[pid]
	return ok && (was == start || was == unknownStart)
}

// oweLeavers records, for every sampled process that has left since the last
// sample, its last lifetime against the live parent that will reap it, and
// drops what is owed by a process that has itself left. A child whose parent
// is no process of agent-repl's (reparented to launchd) is reaped elsewhere,
// so nothing is owed. Called with c.mu held.
func (c *Collector) oweLeavers(live map[int]pidState) {
	if c.reaped == nil {
		c.reaped = map[int]counted{}
	}
	for pid, owed := range c.reaped {
		if now, ok := live[pid]; !ok || now.start != owed.start {
			delete(c.reaped, pid)
		}
	}
	for pid, prev := range c.seen {
		if now, ok := live[pid]; ok && now.start == prev.start {
			continue
		}
		parent, ok := c.seen[prev.ppid]
		if now, alive := live[prev.ppid]; !ok || !alive || now.start != parent.start {
			continue
		}
		owed := c.reaped[prev.ppid]
		c.reaped[prev.ppid] = counted{start: parent.start, seconds: owed.seconds + prev.lifetime()}
	}
}

// unowed answers how much of a process's child-time growth is new CPU: the
// growth less what its exited children were already counted for, which the
// growth consumes. Called with c.mu held.
func (c *Collector) unowed(pid int, start int64, growth float64) float64 {
	owed, ok := c.reaped[pid]
	if !ok || owed.start != start {
		return growth
	}
	paid := min(owed.seconds, growth)
	if owed.seconds -= paid; owed.seconds > 0 {
		c.reaped[pid] = owed
	} else {
		delete(c.reaped, pid)
	}
	return growth - paid
}

func nonNegative(v float64) float64 {
	if v < 0 {
		return 0
	}
	return v
}

func (c *Collector) collectHost(ch chan<- prometheus.Metric) {
	h, err := c.deps.Reader.Host(c.deps.DiskPath)
	if !c.note("host", err) {
		return
	}
	for _, mode := range sortedKeys(h.CPUSeconds) {
		ch <- prometheus.MustNewConstMetric(c.hostCPU, prometheus.CounterValue, c.hostCPUSinceStart(mode, h.CPUSeconds[mode]), mode)
	}
	for _, state := range sortedKeys(h.MemoryBytes) {
		ch <- prometheus.MustNewConstMetric(c.hostMemory, prometheus.GaugeValue, float64(h.MemoryBytes[state]), state)
	}
	ch <- prometheus.MustNewConstMetric(c.hostMemoryTotal, prometheus.GaugeValue, float64(h.MemoryTotalBytes))
	if c.deps.Reader.Platform().MeasuresMemoryPressure {
		ch <- prometheus.MustNewConstMetric(c.hostPressure, prometheus.GaugeValue, float64(h.MemoryPressure))
	}
	ch <- prometheus.MustNewConstMetric(c.hostDiskFree, prometheus.GaugeValue, float64(h.DiskFreeBytes))
	ch <- prometheus.MustNewConstMetric(c.hostDiskTotal, prometheus.GaugeValue, float64(h.DiskTotalBytes))
}

// hostCPUSinceStart answers mode's host CPU seconds since the first host read
// that carried the mode.
func (c *Collector) hostCPUSinceStart(mode string, total float64) float64 {
	c.mu.Lock()
	defer c.mu.Unlock()
	base, ok := c.hostBase[mode]
	if !ok {
		c.hostBase[mode] = total
		return 0
	}
	return nonNegative(total - base)
}

func (c *Collector) collectPower(ch chan<- prometheus.Metric) {
	battery, err := c.deps.OnBattery()
	if !c.note("power", err) {
		return
	}
	v := 0.0
	if battery {
		v = 1
	}
	ch <- prometheus.MustNewConstMetric(c.hostOnBattery, prometheus.GaugeValue, v)
}

// note records a step's failure once per cause and its recovery once,
// answering whether the step succeeded.
func (c *Collector) note(step string, err error) bool {
	return c.causes.Note(step, err, func(cause string) {
		c.deps.Log.Error(Operation, "a process metrics read failed; what it measures is omitted until it succeeds", dlog.Context{"step": step, "error": cause})
	}, func() {
		c.deps.Log.Info(Operation, "a process metrics read succeeds again", dlog.Context{"step": step})
	})
}

// noteUnknownWebKit records, once per set of names, Emacs's WebKit processes
// whose role no WebKit group names: they are measured nowhere until the
// closed set (webkitRoles) names their role.
func (c *Collector) noteUnknownWebKit(names []string) {
	const step = "webkit_role"
	if len(names) == 0 {
		if c.causes.Succeeded(step) {
			c.deps.Log.Info(Operation, "every WebKit process of Emacs's is in a WebKit group again", dlog.Context{"step": step})
		}
		return
	}
	sorted := append([]string(nil), names...)
	sort.Strings(sorted)
	if c.causes.Failed(step, strings.Join(sorted, ",")) {
		c.deps.Log.Error(Operation, "a WebKit process of Emacs's has a role no WebKit group names; it is measured in no group", dlog.Context{
			"step": step, "names": sorted,
		})
	}
}

func sortedKeys[V any](m map[string]V) []string {
	keys := make([]string, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	return keys
}
