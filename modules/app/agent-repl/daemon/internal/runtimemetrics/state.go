package runtimemetrics

import (
	"context"
	"fmt"
	"os"
	"strings"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"

	"agentrepl/logging/causelog"
	"agentrepl/logging/metrics"

	"github.com/prometheus/client_golang/prometheus"
)

// The state series: what agent-repl keeps on disk and how many workspaces
// it holds, read when scraped.
const (
	LogBytesName   = "agentrepl_log_bytes"
	LogFilesName   = "agentrepl_log_files"
	WorkspacesName = "agentrepl_workspaces"
)

// logRuntimes are the runtimes a log file's name can carry
// (agent-repl-<id>-<runtime>-<n>.log); any other file in the logs
// directory is counted under "other".
var logRuntimes = map[string]bool{"daemon": true, "shim": true, "webapp": true, "sidecar": true, "emacs": true}

// workspacesReadBound bounds the scrape's one state database read of the
// registry (collectWorkspaces): the workspaces counted per repository and
// standing (wsm.CountWorkspaces), on the state database's one connection.
// Measured 2026-12-14 on the live 3.25GB database: the count read the
// workspaces table's 211 pages (864KB) in under 10ms warm, about 20ms from
// disk, and the daemon's `daemon.wsm.conn_hold` records of 2026-12-02 to
// 2026-12-05 put the scrape's waits at most 15ms, except behind the loaded
// pages' read that Prometheus gathers beside it (under 250ms). The healthy
// worst case is about 270ms, so the bound is two and a half times it. The
// 4.5s bound it replaces bounded a full listing of every workspace, which
// missed it once, at 4407ms, as the machine woke from sleep on 2026-12-07.
const workspacesReadBound = 700 * time.Millisecond

// pageSessionsReadBound bounds the scrape's one read of the loaded pages'
// session records (pagesCollector.countUnheld). Measured from the daemon's
// `daemon.wsm.conn_hold` records of 2026-12-02 to 2026-12-05: the read itself
// never held the connection past 250ms, and it may wait behind the workspaces
// count Prometheus gathers beside it, which holds it for about 20ms
// (workspacesReadBound, 2026-12-14). The healthy worst case is about 270ms, so
// the bound is two and a half times it.
const pageSessionsReadBound = 700 * time.Millisecond

// WorkspaceCounter counts the registry's workspaces per repository and
// standing. wsm.DB is the production one.
type WorkspaceCounter interface {
	CountWorkspaces(ctx context.Context) ([]wsm.WorkspaceCount, error)
}

// stateCollector serves the logs directory's size and file count per
// runtime, and the workspaces per repository and state.
type stateCollector struct {
	logsDir string
	counter WorkspaceCounter
	log     dlog.Logger
	causes  causelog.Tracker

	logBytes, logFiles, workspaces *prometheus.Desc
}

// logRuntime answers the runtime a log file's name carries: a workspace
// sink's agent-repl-<id>-<runtime>-<n>.log, or a central file named for its
// runtime (daemon.run.log and its rotations, daemon.stdio.log,
// emacs.central.log and its rotations).
func logRuntime(name string) string {
	if central, _, ok := strings.Cut(name, "."); ok && logRuntimes[central] {
		return central
	}
	rest, ok := strings.CutPrefix(name, "agent-repl-")
	if !ok {
		return "other"
	}
	parts := strings.SplitN(rest, "-", 3)
	if len(parts) < 2 || !logRuntimes[parts[1]] {
		return "other"
	}
	return parts[1]
}

// Describe implements prometheus.Collector.
func (c *stateCollector) Describe(ch chan<- *prometheus.Desc) {
	ch <- c.logBytes
	ch <- c.logFiles
	ch <- c.workspaces
}

// Collect implements prometheus.Collector. A read that fails is recorded once
// per cause and omits only what it would have served.
func (c *stateCollector) Collect(ch chan<- prometheus.Metric) {
	c.collectLogs(ch)
	c.collectWorkspaces(ch)
}

func (c *stateCollector) note(step string, err error) bool {
	return c.causes.Note(step, err, func(cause string) {
		c.log.Error(Operation, "a state metrics read failed; what it measures is omitted until it succeeds", dlog.Context{"step": step, "error": cause})
	}, func() {
		c.log.Info(Operation, "a state metrics read succeeds again", dlog.Context{"step": step})
	})
}

func (c *stateCollector) collectLogs(ch chan<- prometheus.Metric) {
	entries, err := os.ReadDir(c.logsDir)
	if !c.note("logs", err) {
		return
	}
	bytes, files := map[string]float64{}, map[string]float64{}
	var statErr error
	for _, e := range entries {
		if !e.Type().IsRegular() {
			continue
		}
		info, err := e.Info()
		if err != nil {
			if !os.IsNotExist(err) {
				statErr = fmt.Errorf("stat %s: %w", e.Name(), err)
			}
			continue
		}
		rt := logRuntime(e.Name())
		bytes[rt] += float64(info.Size())
		files[rt]++
	}
	c.note("log_stat", statErr)
	for rt, n := range files {
		ch <- prometheus.MustNewConstMetric(c.logBytes, prometheus.GaugeValue, bytes[rt], rt)
		ch <- prometheus.MustNewConstMetric(c.logFiles, prometheus.GaugeValue, n, rt)
	}
}

func (c *stateCollector) collectWorkspaces(ch chan<- prometheus.Metric) {
	ctx, cancel := context.WithTimeout(context.Background(), workspacesReadBound)
	defer cancel()
	counts, err := c.counter.CountWorkspaces(ctx)
	if !c.note("workspaces", err) {
		return
	}
	for _, n := range counts {
		ch <- prometheus.MustNewConstMetric(c.workspaces, prometheus.GaugeValue, float64(n.Count), n.Repository, n.Standing)
	}
}

// RegisterState registers the state collector (the logs under logsDir, the
// workspaces counter answers) and the sizes of the state database at dbPath
// (metrics.NewDBFiles, db="wsm"). The off surface registers nothing.
func (s *Surface) RegisterState(logsDir, dbPath string, counter WorkspaceCounter) error {
	if s == nil {
		return nil
	}
	c := &stateCollector{
		logsDir: logsDir, counter: counter, log: s.log,
		logBytes:   prometheus.NewDesc(LogBytesName, "Bytes of agent-repl's log files, by the runtime that wrote them.", []string{"runtime"}, nil),
		logFiles:   prometheus.NewDesc(LogFilesName, "agent-repl's log files, by the runtime that wrote them.", []string{"runtime"}, nil),
		workspaces: prometheus.NewDesc(WorkspacesName, "Workspaces in the registry, by repository and state (open, backlogged, closed).", []string{"repository", "state"}, nil),
	}
	if err := s.srv.Registry().Register(c); err != nil {
		return fmt.Errorf("runtimemetrics: register the state collector: %w", err)
	}
	if err := s.srv.Registry().Register(metrics.NewDBFiles("wsm", dbPath)); err != nil {
		return fmt.Errorf("runtimemetrics: register the state database's sizes: %w", err)
	}
	return nil
}
