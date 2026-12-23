package resourcesrpc

import (
	"context"
	"sync"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/procmetrics"
	"zettel/daemon/internal/restarttiming/restarttimingtest"
	"zettel/daemon/internal/storagesweep"
	"zettel/daemon/internal/webfootprint"
	"zettel/daemon/internal/worktreereap"
)

// harness is a Server over fakes; its handlers are called directly.
type harness struct {
	Client    *Server
	Storage   *fakeStorageSweep
	Worktrees *fakeWorktreeReaper
	Processes *fakeProcesses
	Footprint *fakeFootprint
	Windows   *restarttimingtest.Windows
	Log       *dlog.TestLogger
}

func newHarness(t *testing.T) *harness {
	t.Helper()
	h := &harness{Storage: &fakeStorageSweep{}, Worktrees: &fakeWorktreeReaper{}, Processes: &fakeProcesses{}, Footprint: &fakeFootprint{},
		Windows: &restarttimingtest.Windows{}, Log: dlog.NewTestLogger()}
	h.Client = NewServer(Deps{Storage: h.Storage, Worktrees: h.Worktrees, Processes: h.Processes, Footprint: h.Footprint, Windows: h.Windows, Log: h.Log})
	return h
}

// fakeStorageSweep answers PruneStorage's sweep with a scripted report and
// error, recording each dry-run flag it was asked with.
type fakeStorageSweep struct {
	mu     sync.Mutex
	report storagesweep.Report
	err    error
	asked  []bool
}

func (f *fakeStorageSweep) Sweep(_ context.Context, dryRun bool) (storagesweep.Report, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.asked = append(f.asked, dryRun)
	return f.report, f.err
}

// fakeWorktreeReaper answers ReapWorktrees' sweep with a scripted report and
// error, recording the options it was asked with.
type fakeWorktreeReaper struct {
	mu     sync.Mutex
	report worktreereap.Report
	err    error
	asked  []worktreereap.Options
}

func (f *fakeWorktreeReaper) SweepWith(_ context.Context, opts worktreereap.Options) (worktreereap.Report, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.asked = append(f.asked, opts)
	return f.report, f.err
}

// fakeProcesses answers a scripted latest process sample.
type fakeProcesses struct {
	snap    procmetrics.Snapshot
	sampled bool
}

func (f *fakeProcesses) Latest() (procmetrics.Snapshot, bool) { return f.snap, f.sampled }

// fakeFootprint answers a scripted latest web-content reading.
type fakeFootprint struct {
	reading webfootprint.Reading
	read    bool
}

func (f *fakeFootprint) Latest() (webfootprint.Reading, bool) { return f.reading, f.read }
