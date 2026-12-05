package merge

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"agent-repld/internal/dlog"
	"agent-repld/internal/handovercheck"
	"agent-repld/internal/resolve/footer"
)

// daemonChange is a change the state probe builds from.
const daemonChange = "modules/app/agent-repl/daemon/internal/wsm/x.go"

// handoverMerge is a merge of agent-repl's own repository whose suites pass
// on CHANGED, with the handover check answering V and ERR.
func handoverMerge(t *testing.T, changed string, v handovercheck.Verdict, err error) *harness {
	t.Helper()
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{changed}
	h.gatePasses("daemon")
	h.handover.answer(v, err)
	enqueue(t, h)
	_ = h.admit(context.Background())
	return h
}

func TestTheHandoverCheckRunsOnceTheSuitesPass(t *testing.T) {
	// Arrange / Act
	h := handoverMerge(t, daemonChange, handovercheck.Verdict{}, nil)

	// Assert: one check of the rebased branch, in a work directory among
	// the queue's logs that is gone once it ended, its output kept.
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateMerged {
		t.Fatalf("the merge is %q (%s), want it merged", facts.State, facts.Detail)
	}
	asked := h.handover.asked()
	if len(asked) != 1 {
		t.Fatalf("the check ran %d times, want once", len(asked))
	}
	req := asked[0]
	if req.Module != "modules/app/agent-repl" || req.Tip == "" || req.Repo == "" || filepath.Dir(req.WorkDir) != LogsDir(h.stateDir) {
		t.Fatalf("the check was asked %+v, want the module, the tip, the branch and a work directory among the queue's logs", req)
	}
	if _, err := os.Stat(req.WorkDir); !os.IsNotExist(err) {
		t.Errorf("the work directory %s outlived the check: %v", req.WorkDir, err)
	}
	logs, _ := filepath.Glob(filepath.Join(LogsDir(h.stateDir), "*-handover-*.log"))
	if len(logs) != 1 || !IsLog(filepath.Base(logs[0])) {
		t.Fatalf("handover logs %v, want one the retention pass knows", logs)
	}
	if body, _ := os.ReadFile(logs[0]); !strings.Contains(string(body), "checked "+req.Repo) {
		t.Errorf("the log holds %q, want the check's output", body)
	}
	if len(h.recordsFor("info", opHandoverCheck, "the handover check passed")) != 1 {
		t.Errorf("no record of the passed check")
	}
}

func TestABranchChangingNothingTheProbeBuildsFromIsNotChecked(t *testing.T) {
	// Arrange / Act
	h := handoverMerge(t, "modules/app/agent-repl/webapp/src/App.tsx", handovercheck.Verdict{Failed: "never asked"}, nil)

	// Assert
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
		t.Fatalf("the merge is %q (%s), want it merged", facts.State, facts.Detail)
	}
	if asked := h.handover.asked(); len(asked) != 0 {
		t.Fatalf("the check ran for a webapp change: %+v", asked)
	}
}

func TestAHandoverCheckThatDoesNotFailLetsTheMergeLand(t *testing.T) {
	tests := []struct {
		name    string
		verdict handovercheck.Verdict
		record  string
	}{
		{name: "a tip with no probe", verdict: handovercheck.Verdict{Skipped: "the tip carries no state probe"}, record: "the handover check was skipped"},
		{name: "a breaking chain", verdict: handovercheck.Verdict{Exempt: "a breaking step"}, record: "the branch is exempt from the handover check"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange / Act
			h := handoverMerge(t, daemonChange, tc.verdict, nil)

			// Assert
			if facts, _ := h.o.Facts(theWorkspace); facts.State != StateMerged {
				t.Fatalf("the merge is %q (%s), want it merged", facts.State, facts.Detail)
			}
			if len(h.recordsFor("info", opHandoverCheck, tc.record)) != 1 {
				t.Errorf("no record %q", tc.record)
			}
		})
	}
}

func TestAnIncompatibleBranchFailsItsMergeWithNoFixingAttempt(t *testing.T) {
	// Arrange / Act
	h := handoverMerge(t, daemonChange, handovercheck.Verdict{Failed: "the tip's incumbent could not read the file the branch joined: a workspace leads at most one space"}, nil)

	// Assert
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateFailed || facts.FailedArea != footer.FailedTests {
		t.Fatalf("the merge is %q in %q, want it failed in tests", facts.State, facts.FailedArea)
	}
	if !strings.Contains(facts.Detail, "the handover check failed: the tip's incumbent could not read") || !strings.Contains(facts.Detail, "-handover-") {
		t.Fatalf("the failure reads %q, want the check's step and its log named", facts.Detail)
	}
	if subs := h.queue.submissions; len(subs) != 0 {
		t.Fatalf("submitted %+v, want no fixing attempt", subs)
	}
	if len(h.git.landed) == 0 || h.handover.asked() == nil {
		t.Fatalf("the harness lost its arrangement")
	}
	if len(h.recordsFor("info", opHandoverCheck, "the branch's build and the tip's cannot hand over to each other; the landing fails")) != 1 {
		t.Errorf("no record of the incompatible branch")
	}
}

func TestAHandoverCheckThatCouldNotRunFailsTheMerge(t *testing.T) {
	// Arrange / Act
	h := handoverMerge(t, daemonChange, handovercheck.Verdict{}, errors.New("build the tip's state probe: undefined: wsm.SeedCorpus"))

	// Assert
	facts, _ := h.o.Facts(theWorkspace)
	if facts.State != StateFailed || facts.FailedArea != footer.FailedOther {
		t.Fatalf("the merge is %q in %q, want it failed as other", facts.State, facts.FailedArea)
	}
	if !strings.Contains(facts.Detail, "the handover check could not run: build the tip's state probe") {
		t.Fatalf("the failure reads %q, want the check's own failure", facts.Detail)
	}
	if len(h.recordsFor("error", opHandoverCheck, "the handover check could not run; the landing fails")) != 1 {
		t.Errorf("no error record of the unrun check")
	}
}

func TestUnreadableChangedPathsStillRunTheHandoverCheck(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changedErr = errors.New("bad revision")
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act
	_ = h.admit(context.Background())

	// Assert
	if asked := h.handover.asked(); len(asked) != 1 {
		t.Fatalf("the check ran %d times, want once", len(asked))
	}
	if len(h.recordsFor("warn", opHandoverCheck, "the branch's changed paths could not be read; the handover check runs")) != 1 {
		t.Errorf("no warning of the unread paths")
	}
}

func TestAGateThatDidNotPassRunsNoHandoverCheck(t *testing.T) {
	// Arrange: a gate whose script is gone fails the merge before any suite
	// passes.
	h := newHarness(t)
	h.emacsRepo()
	h.git.changed = []string{daemonChange}
	if err := os.Remove(h.script); err != nil {
		t.Fatal(err)
	}
	enqueue(t, h)

	// Act
	_ = h.admit(context.Background())

	// Assert
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateFailed {
		t.Fatalf("the merge is %q, want it failed", facts.State)
	}
	if asked := h.handover.asked(); len(asked) != 0 {
		t.Fatalf("the check ran on a gate that did not pass: %+v", asked)
	}
}

func TestTheOrchestratorNeedsAHandoverCheck(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.deps()
	deps.HandoverCheck = nil

	// Act
	_, err := newOrchestrator(deps)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "HandoverCheck") {
		t.Fatalf("newOrchestrator without a handover check = %v, want it refused", err)
	}
}

func TestARemediationWhoseHandoverCheckCouldNotRunIsNotLanded(t *testing.T) {
	// Arrange
	h := finishing(t)
	h.git.mu.Lock()
	h.git.changed = []string{daemonChange}
	h.git.mu.Unlock()
	h.handover.answer(handovercheck.Verdict{}, errors.New("archive the tip: not a tree"))

	// Act
	err := h.o.FinishRemediation(context.Background(), "ws-fixer", aRemediationPatch)

	// Assert: the step fails as any step that could not run does, and
	// nothing lands.
	if err != nil {
		t.Fatalf("FinishRemediation: %v", err)
	}
	rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRemediationFinish, Message: stepFailedRecord})
	if !ok || !strings.Contains(fmt.Sprint(rec.Context), "the handover check could not run: archive the tip") {
		t.Fatalf("records = %v, want the failed step naming the unrun check", h.logs.Records())
	}
	if len(h.recordsFor("error", opHandoverCheck, "the handover check could not run; the landing fails")) != 1 {
		t.Errorf("no error record of the unrun check")
	}
	if len(h.hooks.runs) != 0 || h.rollout.fired != 0 {
		t.Fatalf("landing runs %+v, rollouts %d; want nothing landed", h.hooks.runs, h.rollout.fired)
	}
}
