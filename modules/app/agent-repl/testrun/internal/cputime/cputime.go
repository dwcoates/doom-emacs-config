// Package cputime is each running unit's CPU over time: what every process
// of the unit's tree used between two reads, so each test can be given the
// CPU of the intervals it ran in (testtimes.AttributeCPU).
//
// EVERY PROCESS OF A UNIT CARRIES ITS TAG. The runner starts each unit with
// cores.UnitEnv set to the unit's tag (cores.UnitTag), which every process the
// unit starts inherits, whatever group or session it moves to, as the CPU
// governor's mark is (cores.NestedEnv). A read scans the processes carrying
// cores.UnitEnv and counts
// what each tag's tree used since the last read (cores.TestsCPU.ReadByMark),
// a reaped child's use once, through its parent.
package cputime

import (
	"context"
	"strings"
	"sync"
	"time"

	"agentrepl/testrun/internal/cores"
	"agentrepl/testrun/internal/run"
	"agentrepl/testrun/internal/testtimes"
)

// Every is how often the sampler reads. A test shorter than it shares its
// interval's CPU with the tests beside it by how long each ran, so a shorter
// interval tells short tests apart better; each read scans every process of
// the user once (proctable.Marked), so a longer one costs less.
const Every = 500 * time.Millisecond

// Sampler reads every tagged unit's CPU at each tick, keeping each tag's
// intervals until the runner takes them.
type Sampler struct {
	// Read answers the CPU each tag's processes used since the last read, and
	// how many each started (cores.TestsCPU.ReadGrowthByMark over
	// proctable.Marked of cores.UnitEnv).
	Read  func() (map[string]cores.MarkGrowth, error)
	Now   func() time.Time
	Ticks <-chan time.Time
	Log   *run.Log
	// Pid tells this run's tags from every other run's on the host.
	Pid int

	mu     sync.Mutex
	last   time.Time
	primed bool
	slices map[string][]testtimes.CPUSlice
}

// Tag is the tag of unit ID in this run (cores.UnitTag).
func (s *Sampler) Tag(id string) string { return cores.UnitTag(s.Pid, id) }

// Run reads at every tick until ctx ends. The first read only takes the
// baseline.
func (s *Sampler) Run(ctx context.Context) {
	s.read()
	for {
		select {
		case <-ctx.Done():
			return
		case <-s.Ticks:
			s.read()
		}
	}
}

// read takes one read. A failed read is logged and leaves the last good
// read standing, so the next one counts everything since it.
func (s *Sampler) read() {
	growth, err := s.Read()
	now := s.Now()
	if err != nil {
		s.Log.Errorf("cputime: reading the units' CPU at %s failed, so the interval since the last read at %s is counted by the next read: %v",
			now.Format(time.RFC3339Nano), s.last.Format(time.RFC3339Nano), err)
		return
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.slices == nil {
		s.slices = map[string][]testtimes.CPUSlice{}
	}
	if s.primed {
		own := cores.UnitTag(s.Pid, "")
		for tag, g := range growth {
			// Every run's units carry cores.UnitEnv; only this run's are kept.
			if (g.CPU == 0 && g.Started == 0) || !strings.HasPrefix(tag, own) {
				continue
			}
			s.slices[tag] = append(s.slices[tag], testtimes.CPUSlice{From: s.last, To: now, CPU: g.CPU, Started: g.Started, Programs: labels(g.Programs)})
		}
	}
	s.last, s.primed = now, true
}

// labels folds CPU by executable (cores.MarkGrowth.Programs) into CPU by
// program label (testtimes.Program); none for a read that split nothing.
func labels(byExe map[string]float64) map[string]float64 {
	if len(byExe) == 0 {
		return nil
	}
	out := make(map[string]float64, len(byExe))
	for exe, cpu := range byExe {
		out[testtimes.Program(exe)] += cpu
	}
	return out
}

// Take answers unit ID's intervals and forgets them.
func (s *Sampler) Take(id string) []testtimes.CPUSlice {
	s.mu.Lock()
	defer s.mu.Unlock()
	tag := s.Tag(id)
	out := s.slices[tag]
	delete(s.slices, tag)
	return out
}

// Meter is the CPU each running unit's tree has used in all, read at every
// tick, so the runner can tell a unit starved of CPU from one that hangs
// when its time limit passes (run.Runner.Used). It runs in every run, since
// a unit's limit applies in every run.
type Meter struct {
	// Read is as Sampler.Read.
	Read  func() (map[string]cores.MarkGrowth, error)
	Ticks <-chan time.Time
	Log   *run.Log
	// Pid tells this run's tags from every other run's on the host.
	Pid int

	mu     sync.Mutex
	totals map[string]float64
	failed error
}

// Run reads at every tick until ctx ends. The first read only takes the
// baseline.
func (m *Meter) Run(ctx context.Context) {
	m.read()
	for {
		select {
		case <-ctx.Done():
			return
		case <-m.Ticks:
			m.read()
		}
	}
}

func (m *Meter) read() {
	growth, err := m.Read()
	m.mu.Lock()
	defer m.mu.Unlock()
	if err != nil {
		m.failed = err
		m.Log.Errorf("cputime: reading the units' CPU for their time limits failed: %v", err)
		return
	}
	m.failed = nil
	if m.totals == nil {
		m.totals = map[string]float64{}
	}
	for tag, g := range growth {
		m.totals[tag] += g.CPU
	}
}

// Used is the CPU seconds unit ID's tree has used so far, or the error of the
// last failed read.
func (m *Meter) Used(id string) (float64, error) {
	m.mu.Lock()
	defer m.mu.Unlock()
	if m.failed != nil {
		return 0, m.failed
	}
	return m.totals[cores.UnitTag(m.Pid, id)], nil
}
