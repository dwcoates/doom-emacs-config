// Package runtimemetrics is the daemon's always-on metrics surface
// (docs/PLAN-runtime-metrics.md): the shared agentrepl/metrics listener, the
// daemon's registry, and the collectors only the daemon owns.
//
// Every collector here runs on the scrape's own goroutine, inside the
// /metrics handler, and reads only what it can read without a lock the
// daemon's request handling takes. A slow scrape therefore never stalls a
// prompt or a switch.
package runtimemetrics

import (
	"fmt"
	"sync/atomic"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/powerlabels"
	"agent-repld/internal/restarttiming"

	"agentrepl/logging/metrics"

	"github.com/prometheus/client_golang/prometheus"
)

// Operation is the canonical log operation of every record this package
// writes.
const Operation = "daemon.metrics"

// Surface is the daemon's open metrics surface.
type Surface struct {
	// root is the metrics root the surface advertises under, which the merge
	// queue hands its test runs so they push their timings to the same store.
	root string
	// power reads the host's power for the labels of every deployment series.
	power          powerlabels.Reader
	srv            *metrics.Server
	log            dlog.Logger
	version        *deployedVersion
	latencies      *latencies
	spend          *vendorSpend
	restarts       *restarts
	rpcs           *prometheus.HistogramVec
	records        *prometheus.CounterVec
	merges         merges
	cache          cacheTelemetry
	shimLife       shimLifeTelemetry
	quiet          quietTelemetry
	prompts        promptTelemetry
	visibility     visibilityTelemetry
	idleBeforePark *prometheus.HistogramVec
	pages          pageTelemetry
	// windows measures the processes a restart's phase watches while it
	// runs (OpenWindow): the Resource Manager's, which measures every
	// process (resourcesrpc.Windows); nil until SetWindows.
	windows atomic.Pointer[restarttiming.Windows]
	// emacs is the Emacs whose WatchDaemon stream stands, which the Resource
	// Manager's process collector asks the daemon for (EmacsPID).
	emacs *EmacsProcess
}

// Open opens, without advertising, the daemon's metrics surface under root.
// POWER labels the deployment series. An empty root is OFF and answers (nil, nil); every method of a nil Surface
// is the off surface's.
func Open(log dlog.Logger, root string, power powerlabels.Reader) (*Surface, error) {
	if root == "" {
		log.Info(Operation, "the metrics surface is off: no metrics root was configured", nil)
		return nil, nil
	}
	version := newDeployedVersion()
	lat := newLatencies(log)
	spend := newVendorSpend(log)
	rst := newRestarts(power)
	rpcs := newRPCs()
	records := newRecords()
	mrg := newMerges()
	cache := newCacheTelemetry()
	life := newShimLifeTelemetry()
	quiet := newQuietTelemetry()
	prompts := newPromptTelemetry()
	visibility := newVisibilityTelemetry()
	idleBeforePark := newIdleBeforePark()
	pages := newPageTelemetry()
	srv, err := metrics.OpenRunning(metrics.ProgramDaemon, root, func(op string, err error) {
		log.Error(Operation, "the metrics surface failed", dlog.Context{"step": op, "error": err.Error()})
	}, version, lat, spend, rst, rpcs, records, mrg.steps, mrg.spans, mrg.mediations, mrg.remediations, mrg.remediationGates, mrg.chainRedeploys, mrg.chainSpans, mrg.inARow, mrg.rounds, mrg.roundCounts, mrg.heads, mrg.changes, mrg.noticeSizes, mrg.noticesSuppressed, mrg.mediatorTurnTokens, mrg.mediatorCompactions, mrg.mediatorActivities, mrg.deployHolds, mrg.mediatorRuns, mrg.productionChecks, mrg.productionChildren, mrg.raceFindings, cache.lateness, cache.lapses, cache.coldIdle, cache.runBeats, cache.runTokens, life.starts, life.standDowns, life.gateAnswers,
		quiet.skipped, prompts.submitted,
		visibility.visible, visibility.changes, visibility.read, idleBeforePark, pages.loads, pages.unloads)
	if err != nil {
		return nil, fmt.Errorf("runtimemetrics: %w", err)
	}
	log.Info(Operation, "the metrics surface is listening", dlog.Context{
		"address": srv.Addr(),
		"target":  srv.TargetPath(),
	})
	return &Surface{power: power, root: root, srv: srv, log: log, version: version, latencies: lat, spend: spend, restarts: rst, rpcs: rpcs, records: records, merges: mrg, cache: cache, shimLife: life, quiet: quiet, prompts: prompts, visibility: visibility, idleBeforePark: idleBeforePark, pages: pages,
		emacs: NewEmacsProcess(log)}, nil
}

// Root is the metrics root the surface was opened under; the off surface's
// is empty.
func (s *Surface) Root() string {
	if s == nil {
		return ""
	}
	return s.root
}

// AttachEmacs measures the Emacs of pid while the WatchDaemon stream that
// stated it stands, answering the release the stream calls when it ends. The
// off surface measures nothing.
func (s *Surface) AttachEmacs(pid int) (release func()) {
	if s == nil {
		return func() {}
	}
	return s.emacs.Attach(pid)
}

// Registry answers the registry every daemon collector registers on, nil
// when the surface is off.
func (s *Surface) Registry() *prometheus.Registry {
	if s == nil {
		return nil
	}
	return s.srv.Registry()
}

// Advertise publishes the surface's target file. The daemon calls it at the
// moment it publishes daemon.addr, so the target and the address always name
// the same owner.
func (s *Surface) Advertise() error {
	if s == nil {
		return nil
	}
	if err := s.srv.Advertise(); err != nil {
		return fmt.Errorf("runtimemetrics: %w", err)
	}
	s.log.Debug(Operation, "advertised the metrics target", dlog.Context{"address": s.srv.Addr(), "target": s.srv.TargetPath()})
	return nil
}

// Close stops the listener, recording a failure to stop.
func (s *Surface) Close() {
	if s == nil {
		return
	}
	if err := s.srv.Close(); err != nil {
		s.log.Error(Operation, "the metrics surface did not stop cleanly", dlog.Context{"error": err.Error()})
	}
}

// SetWindows names where the restart windows go: the Resource Manager's
// process collector, which measures every process agent-repl runs. The off
// surface keeps none.
func (s *Surface) SetWindows(w restarttiming.Windows) {
	if s == nil {
		return
	}
	if w == nil {
		s.windows.Store(nil)
		return
	}
	s.windows.Store(&w)
}

// OpenWindow implements restarttiming.Windows through the windows SetWindows
// named. With none set, and on the off surface, the window measures nothing.
func (s *Surface) OpenWindow(r restarttiming.Restart, phase string, bound time.Duration, watch ...restarttiming.Watched) func() {
	if s == nil || s.windows.Load() == nil {
		return func() {}
	}
	return (*s.windows.Load()).OpenWindow(r, phase, bound, watch...)
}

// EmacsPID answers the pid of the Emacs whose WatchDaemon stream stands, and
// whether one does: what the Resource Manager's host verb answers. The off
// surface measures no Emacs.
func (s *Surface) EmacsPID() (int, bool) {
	if s == nil {
		return 0, false
	}
	return s.emacs.PID()
}
