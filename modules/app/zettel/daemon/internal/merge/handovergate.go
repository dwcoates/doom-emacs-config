package merge

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/handovercheck"
	"zettel/daemon/internal/resolve/footer"
)

// This file is the gate's HANDOVER CHECK (internal/handovercheck): once a
// landing's suites pass, the target tip's build, which serves when the
// landing deploys, and the branch's build, which joins it, are run through
// one handover against one state file. The suites cannot prove it: each runs
// one build's reader on both sides (2026-12-05: an additive wsm step the
// serving build could not read landed, and every workspace read failed until
// a forced bounce).
//
// IT RUNS AFTER THE SUITES PASS, so a branch that does not build or whose
// tests fail goes to its fixing attempts first, and runs for every landing
// that does: a queued merge's (testAndFix) and a merge queue lead's direct
// remediation (remediationGate).
//
// AN INCOMPATIBLE BRANCH FAILS ITS MERGE, with no fixing attempt: the repair
// is a design decision about a migration (split it into an additive step and
// a contract step), which belongs to the branch's author, never to a fixing
// turn's attempt to make a gate pass. A CHECK THAT COULD NOT RUN (an
// unreadable tip, a tip probe that does not build, a check past its bound)
// fails the merge too, said as the check's own failure: the gate never lands
// what it could not check.

const opHandoverCheck = "daemon.merge.handover_check"

// handoverCheckSuite is the suite whose selection means the branch changes
// what the state probe builds from: the daemon's.
const handoverCheckSuite = "daemon"

// handoverCheckResult is a check's end: Failed names the branch's
// incompatibility, empty when it is compatible, skipped or exempt; Log is the
// check's whole output.
type handoverCheckResult struct {
	Failed string
	Log    string
}

// HandoverLogPath is where the handover check of KEY (a merge's lease, a
// remediation's workspace) at HEAD keeps its whole output, among the queue's
// logs.
func HandoverLogPath(stateDir, key, head string) string {
	return filepath.Join(LogsDir(stateDir), fmt.Sprintf("%s-handover-%s.log", key, short(head)))
}

// checkHandover runs the handover check of the branch in DIR at HEAD,
// rebased onto TIP, recording its end through LOG. KEY names its log. An
// error is a check that could not run.
func (o *orchestrator) checkHandover(ctx context.Context, log dlog.Logger, key, dir, tip, head string) (handoverCheckResult, error) {
	fields := dlog.Context{"key": key, "dir": dir, "tip": tip, "head": head}
	paths, err := o.deps.Git.ChangedPaths(ctx, dir, tip+".."+head)
	if err != nil {
		log.Warn(opHandoverCheck, "the branch's changed paths could not be read; the handover check runs", withField(fields, "error", err.Error()))
	} else if selection := SelectSuites(paths); !selection.Full && !slices.Contains(selection.Suites, handoverCheckSuite) {
		log.Debug(opHandoverCheck, "the branch changes nothing the state probe builds from; no handover check runs", dlog.Merge(fields, dlog.Context{"suites": strings.Join(selection.Suites, ",")}))
		return handoverCheckResult{}, nil
	}
	path := HandoverLogPath(o.deps.StateDir, key, head)
	work := strings.TrimSuffix(path, ".log") + ".d"
	fields = dlog.Merge(fields, dlog.Context{"log": path})
	result, err := o.runHandoverCheck(ctx, dir, tip, path, work)
	switch {
	case err != nil:
		log.Error(opHandoverCheck, "the handover check could not run; the landing fails", withField(fields, "error", err.Error()))
		return handoverCheckResult{}, fmt.Errorf("the handover check could not run: %w; its log is %s", err, path)
	case result.Skipped != "":
		log.Info(opHandoverCheck, "the handover check was skipped", withField(fields, "why", result.Skipped))
	case result.Exempt != "":
		log.Info(opHandoverCheck, "the branch is exempt from the handover check", withField(fields, "why", result.Exempt))
	case result.Failed != "":
		log.Info(opHandoverCheck, "the branch's build and the tip's cannot hand over to each other; the landing fails", withField(fields, "failed", result.Failed))
		return handoverCheckResult{Failed: result.Failed, Log: path}, nil
	default:
		log.Info(opHandoverCheck, "the handover check passed", fields)
	}
	return handoverCheckResult{Log: path}, nil
}

// runHandoverCheck runs the check with its output at PATH and its work
// directory WORK, which it removes once the check ends.
func (o *orchestrator) runHandoverCheck(ctx context.Context, dir, tip, path, work string) (v handovercheck.Verdict, err error) {
	if err := os.MkdirAll(work, 0o755); err != nil {
		return v, fmt.Errorf("make its work directory: %w", err)
	}
	defer func() { err = errors.Join(err, os.RemoveAll(work)) }()
	out, err := createLog(path)
	if err != nil {
		return v, fmt.Errorf("make its log: %w", err)
	}
	defer func() { err = errors.Join(err, out.Close()) }()
	return o.deps.HandoverCheck(ctx, handovercheck.Request{
		Repo: dir, Module: strings.TrimSuffix(moduleRoot, "/"), Tip: tip, WorkDir: work, Log: out,
	})
}

// handoverIncompatible runs the handover check of the queued merge's
// rebased branch at HEAD, rebased onto TIP, and answers the failed outcome
// when its builds cannot hand over or the check could not run.
func (r *run) handoverIncompatible(ctx context.Context, tip, head string) *outcome {
	result, err := r.o.checkHandover(ctx, r.o.log(ctx, r.ws), string(r.lease.ID), r.subject.dir, tip, head)
	switch {
	case err != nil:
		summary := err.Error()
		r.settleTesting(summary)
		out := failedIn(footer.FailedOther, summary)
		return &out
	case result.Failed != "":
		summary := fmt.Sprintf("the handover check failed: %s; its log is %s", result.Failed, result.Log)
		r.settleTesting(summary)
		out := failedIn(footer.FailedTests, summary)
		return &out
	}
	return nil
}
