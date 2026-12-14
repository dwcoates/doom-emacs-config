package merge

import (
	"context"
	"errors"
	"fmt"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	"agentrepl/logging/logsite"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"
)

// TestHookTabsCannotPark covers the tab family's legality: the hook tabs have
// no parked arm, because a failed hook fails the deploy.
func TestHookTabsCannotPark(t *testing.T) {
	settled := tabRound{kind: TabPreDeploy, n: 1, started: time.UnixMilli(500)}.settled(1000, "")
	tests := []struct {
		name    string
		tab     *frontendv1.FeedMergeTab
		settled func(*frontendv1.FeedMergeTab) bool
	}{
		{name: "a prompt hook's tab", tab: hookPromptTab(settled), settled: func(tab *frontendv1.FeedMergeTab) bool {
			_, ok := tab.GetHookPrompt().GetState().(*frontendv1.FeedMergeTabHookPrompt_Settled)
			return ok
		}},
		{name: "a script hook's tab", tab: hookScriptTab(settled, scriptView{path: "bin/deploy.sh"}), settled: func(tab *frontendv1.FeedMergeTab) bool {
			_, ok := tab.GetHookScript().GetState().(*frontendv1.FeedMergeTabHookScript_Settled)
			return ok
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act / Assert: a settled round draws the settled arm.
			if !tc.settled(tc.tab) {
				t.Fatalf("the tab is %v, want settled", tc.tab)
			}
		})
	}
}

// TestPromptTabCarriesItsFailureSummary covers what a failed prompt tab draws:
// the daemon's one-line account, with the detail in the tab's own content.
func TestPromptTabCarriesItsFailureSummary(t *testing.T) {
	// Arrange: a failed pre-deploy prompt hook's tab.
	tab := hookPromptTab(tabRound{kind: TabPreDeploy, n: 1, started: time.UnixMilli(500)}.settled(1000, "the pre-deploy prompt did not complete"))

	// Act.
	settled := tab.GetHookPrompt().GetSettled()

	// Assert.
	if settled.GetFailed().GetSummary() != "the pre-deploy prompt did not complete" {
		t.Fatalf("the tab reads %q, want the composed summary", settled.GetFailed().GetSummary())
	}
}

// TestTheAdmissionPauseRunsAfterTheDisplacedCapture covers the test seam's one
// guarantee: it is reached with the capture already durable, which is the
// window a crash has to land in.
func TestTheAdmissionPauseRunsAfterTheDisplacedCapture(t *testing.T) {
	// Arrange: a merge that displaces a turn, with the seam wired.
	h := newHarness(t)
	captured := false
	h.pauseAfterCapture = func(_ context.Context, ws ids.WorkspaceID) {
		// THE RUN IS NOT REGISTERED YET at this point, by design: the seam
		// sits between the capture and everything after it. What it can see is
		// the capture's own durable effect, which is the mark on the turn.
		turns, err := h.db.AllDisplacedTurns(context.Background())
		if err != nil {
			t.Errorf("AllDisplacedTurns inside the pause: %v", err)
			return
		}
		captured = ws == theWorkspace && len(turns) == 1
	}
	h.emacsRepo()
	h.displaceTurn("carry on with the refactor")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	o, err := newOrchestrator(h.deps())
	if err != nil {
		t.Fatalf("building the orchestrator: %v", err)
	}
	h.o = o
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	if !captured {
		t.Fatal("the admission pause was never called, want it called once the displaced turn was captured")
	}
}

// TestNoAdmissionPauseIsCalledWhenTheSeamIsUnwired covers production, where the
// seam is nil and a run passes straight through the window.
func TestNoAdmissionPauseIsCalledWhenTheSeamIsUnwired(t *testing.T) {
	// Arrange: the harness's default deps leave PauseAfterCapture nil.
	h := newHarness(t)
	h.emacsRepo()
	h.displaceTurn("carry on with the refactor")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act / Assert: the run completes with no pause to call.
	if h.o.deps.PauseAfterCapture != nil {
		t.Fatal("the production deps carry an admission pause, want nil")
	}
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}
}

// --- a git the daemon stopped is not a merge failure --------------------

// TestACancelledGitAtShutdownRecordsNoAbort is the caller half of the
// classification: at an orderly exit every in-flight git is cancelled, and
// aborting the run there wrote a merge FAILURE into the log and the bubble for
// something that never failed.
func TestACancelledGitAtShutdownRecordsNoAbort(t *testing.T) {
	// Arrange: the main worktree's lookup is the first git a run performs,
	// and here it reports the cancellation a shutdown causes.
	h := newHarness(t)
	enqueue(t, h)
	h.git.mu.Lock()
	h.git.mainWorktreeErr = &gitclient.Cancelled{
		Args: []string{"worktree", "list", "--porcelain"}, Dir: h.targetD, Cause: context.Canceled,
	}
	h.git.mu.Unlock()

	// Act. The pump's own policy decides whether one run's error rides up out
	// of admit; what this test is about is what the run RECORDED.
	_ = h.admit(context.Background())

	// Assert: nothing claims a failure.
	if _, found := recordAt(h, "info", "daemon.merge.abort"); found {
		t.Fatalf("a cancelled git was recorded as a merge abort; records = %v", h.logs.Records())
	}
	for _, record := range h.logs.Records() {
		if record.Level == "error" {
			t.Fatalf("a cancelled git produced an ERROR record: %+v", record)
		}
	}
}

// TestACancelledGitAtShutdownIsRecordedOnce keeps the cancellation diagnosable
// rather than silent: it is not an abort, but it IS in the log.
func TestACancelledGitAtShutdownIsRecordedOnce(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	enqueue(t, h)
	h.git.mu.Lock()
	h.git.mainWorktreeErr = &gitclient.Cancelled{
		Args: []string{"worktree", "list", "--porcelain"}, Dir: h.targetD, Cause: context.Canceled,
	}
	h.git.mu.Unlock()

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	if _, found := recordAt(h, "info", "daemon.merge.stop"); !found {
		t.Fatalf("the cancellation was not recorded at all; records = %v", h.logs.Records())
	}
}

// TestAGitTheGateRefusedAfterTheRunsCancellationIsAStop covers the gate's
// half of the classification: a run's cancellation no longer kills its git,
// the gate refuses the next command instead, and that refusal ends the run as
// the killed git did, at INFO with no abort.
func TestAGitTheGateRefusedAfterTheRunsCancellationIsAStop(t *testing.T) {
	// Arrange: the run's first git answers the gate's refusal.
	h := newHarness(t)
	enqueue(t, h)
	h.git.mu.Lock()
	h.git.mainWorktreeErr = &gitRefused{name: "MainWorktree", err: context.Canceled, cause: context.Canceled}
	h.git.mu.Unlock()

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	if _, found := recordAt(h, "info", "daemon.merge.stop"); !found {
		t.Fatalf("the refusal was not recorded as a stop; records = %v", h.logs.Records())
	}
}

// TestARealGitFailureStillAborts is the guard on the other side: the
// classification must not have weakened what a genuine failure does.
func TestARealGitFailureStillAborts(t *testing.T) {
	// Arrange: a git that really failed, with an exit status of its own.
	h := newHarness(t)
	enqueue(t, h)
	h.git.mu.Lock()
	h.git.mainWorktreeErr = &gitclient.Error{
		Args: []string{"worktree", "list", "--porcelain"}, Dir: h.targetD, ExitCode: 128,
		Stderr: "fatal: not a git repository\n",
	}
	h.git.mu.Unlock()

	// Act.
	_ = h.admit(context.Background())

	// Assert.
	if _, found := recordAt(h, "error", "daemon.merge.fault"); !found {
		t.Fatalf("a real git failure was not recorded as a fault; records = %v", h.logs.Records())
	}
	if _, found := recordAt(h, "info", "daemon.merge.abort"); !found {
		t.Fatalf("a real git failure did not abort the run; records = %v", h.logs.Records())
	}
	if facts, _ := h.o.Facts(theWorkspace); facts.State != StateFailed {
		t.Fatalf("the merge is %q, want %q", facts.State, StateFailed)
	}
}

// recordAt finds the first captured record with that level and operation.
func recordAt(h *harness, level, operation string) (dlog.Record, bool) {
	return dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: level, Operation: operation})
}

// --- an admitted merge waits for the workspace to fall free --------------

// TestAnAdmittedMergeWaitsForTheWorkspaceToFallFree covers the merge's half of
// "an interrupt ends only the turn": the displaced turn was ended unforced, so
// its detached work runs on, and the merge WAITS for it on the fleet's
// freeness before it drives the session. It never stops that work, and a wait
// that ends without the workspace falling free aborts the merge loudly.
func TestAnAdmittedMergeWaitsForTheWorkspaceToFallFree(t *testing.T) {
	tests := []struct {
		name       string
		busy       bool
		awaitErr   error
		wantAwaits int
		wantLanded bool
		wantLevel  string
		wantOp     string
		wantText   string
	}{
		{
			name: "a free workspace is not waited on", wantLanded: true,
			wantLevel: "debug", wantOp: "daemon.merge.await_free", wantText: "the workspace is free; the merge proceeds",
		},
		{
			name: "a busy workspace holds the merge until it falls free", busy: true,
			wantAwaits: 1, wantLanded: true,
			wantLevel: "info", wantOp: "daemon.merge.await_free", wantText: "the workspace fell free; the merge proceeds",
		},
		{
			name: "a wait that fails aborts the merge", busy: true, awaitErr: errors.New("the watcher closed"),
			wantAwaits: 1,
			wantLevel:  "error", wantOp: "daemon.merge.fault", wantText: "the watcher closed",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.emacsRepo()
			h.displaceTurn("carry on with the refactor")
			h.landsCleanly("abc123def4567")
			h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
			h.gatePasses("daemon")
			h.freeness.busy = tt.busy
			h.freeness.awaitErr = tt.awaitErr
			if tt.busy {
				h.freeness.waiting = make(chan struct{})
				h.freeness.release = make(chan struct{})
			}
			enqueue(t, h)

			// Act
			done := admitAsync(h, context.Background())
			if tt.busy {
				select {
				case <-h.freeness.waiting:
				case <-done:
					t.Fatal("the merge ran to its end without waiting for the busy workspace to fall free")
				}
				if h.git.seen("merge_no_ff") {
					t.Fatal("the merge ran its git while the workspace was still busy")
				}
				h.mu.Lock()
				stopped := len(h.stoppedSessions)
				h.mu.Unlock()
				if stopped != 0 {
					t.Fatal("the merge stopped the session while waiting, want its detached work left running")
				}
				close(h.freeness.release)
			}
			// The pump's own policy decides whether one run's error rides up
			// out of it; what the run RECORDED is asserted below.
			<-done

			// Assert
			if got := h.freeness.awaits(); got != tt.wantAwaits {
				t.Fatalf("freeness waits = %d, want %d", got, tt.wantAwaits)
			}
			if got := h.git.seen("merge_no_ff"); got != tt.wantLanded {
				t.Fatalf("the merge ran merge_no_ff = %v, want %v", got, tt.wantLanded)
			}
			for _, record := range h.logs.Records() {
				if record.Level == tt.wantLevel && record.Operation == tt.wantOp &&
					(record.Message == tt.wantText || strings.Contains(fmt.Sprint(record.Context["summary"]), tt.wantText)) {
					return
				}
			}
			t.Fatalf("records = %+v, want %s %s %q", h.logs.Records(), tt.wantLevel, tt.wantOp, tt.wantText)
		})
	}
}

// --- a one-shot merge never kills the turn that asked for it --------------
//
// 2026-09-28, prompt-bubble-height: the agent asked for its merge from inside
// its own turn, and the admission's displacement ended that very turn ("the
// turn was interrupted") and marked it for resubmission.

// ledgeredRun is a run of the harness workspace whose lease has an open
// ledger, so its openTab and closeTab record intervals as a real run's do.
func ledgeredRun(t *testing.T, h *harness) *run {
	t.Helper()
	lease := wsm.Lease{ID: "lease-ledgered"}
	if err := h.db.OpenMergeLedger(context.Background(), theWorkspace, lease.ID); err != nil {
		t.Fatalf("opening the ledger: %v", err)
	}
	return &run{
		o: h.o, ws: theWorkspace, repo: h.repoKey(), lease: lease,
		startedMS:  h.clock().UnixMilli(),
		rounds:     map[string]int{},
		openRounds: map[string]tabRound{},
		git:        newGatedGit(h.o.deps.Git, h.o.deps.Now),
	}
}

// ledgerIntervals answers every interval the harness workspace's ledger holds.
func ledgerIntervals(h *harness) []wsm.TabInterval {
	entries, _ := h.db.MergeLedger(context.Background(), theWorkspace)
	var out []wsm.TabInterval
	for _, entry := range entries {
		out = append(out, entry.Intervals...)
	}
	return out
}

// TestATabRoundsLiveBadgeCarriesItsStart covers the live badge a round mints:
// it ticks from the instant the round opened.
func TestATabRoundsLiveBadgeCarriesItsStart(t *testing.T) {
	// Arrange.
	round := tabRound{kind: TabTests, n: 1, started: time.UnixMilli(1500)}

	// Act.
	state := round.live()

	// Assert.
	if state.settled || state.startedMS != 1500 {
		t.Fatalf("the live badge is %+v, want live from 1500", state)
	}
}

// TestATabRoundsSettledBadgeCarriesItsStartAndEnd covers the settled badge a
// round mints: its fixed run time is its end less the instant it opened.
func TestATabRoundsSettledBadgeCarriesItsStartAndEnd(t *testing.T) {
	// Arrange.
	round := tabRound{kind: TabTests, n: 1, started: time.UnixMilli(1500)}

	// Act.
	state := round.settled(9000, "it failed")

	// Assert.
	if !state.settled || state.startedMS != 1500 || state.endedMS != 9000 || state.failure != "it failed" {
		t.Fatalf("the settled badge is %+v, want 1500..9000 failed", state)
	}
}

// TestOpenTabStampsTheRoundWithItsLedgerStart covers the source of every tab's
// start: the round openTab answers carries exactly the instant its ledger
// interval recorded.
func TestOpenTabStampsTheRoundWithItsLedgerStart(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)

	// Act.
	round := r.openTab(context.Background(), TabTests)

	// Assert.
	intervals := ledgerIntervals(h)
	if len(intervals) != 1 || !intervals[0].StartedAt.Equal(round.started) || round.started.IsZero() {
		t.Fatalf("the round began at %v and the ledger holds %+v, want one interval starting at the round's start", round.started, intervals)
	}
}

// TestARunOnALedgerEarlierRunsWroteNumbersItsRoundsPastTheirs covers the one
// ledger a merge's runs share (openLedger): a run at the front, opening the
// ledger its background rebases recorded under, numbers each round past every
// round of its kind the ledger already holds, so no earlier interval is
// overwritten (2026-11-09).
func TestARunOnALedgerEarlierRunsWroteNumbersItsRoundsPastTheirs(t *testing.T) {
	// THE EARLIER RUNS' ROUNDS ARE SETTLED, as every ledger's are but its
	// current one (wsm.RecordTabInterval keeps one live round per ledger).
	started := time.UnixMilli(1_000)
	ended := time.UnixMilli(1_500)
	tests := []struct {
		name      string
		held      []wsm.TabInterval
		other     []wsm.TabInterval
		kind      string
		wantRound int
	}{
		{name: "a fresh ledger opens round one", kind: TabRebasing, wantRound: 1},
		{
			name: "a rebasing round after a waiting rebase's two rounds is the third",
			held: []wsm.TabInterval{{Round: 1, Kind: TabRebasing, StartedAt: started, EndedAt: &ended, Outcome: "failed"},
				{Round: 1, Kind: TabConflicts, StartedAt: started, EndedAt: &ended, Outcome: "succeeded"},
				{Round: 2, Kind: TabRebasing, StartedAt: started, EndedAt: &ended, Outcome: "succeeded"}},
			kind:      TabRebasing,
			wantRound: 3,
		},
		{
			name:      "a kind the ledger does not hold opens round one",
			held:      []wsm.TabInterval{{Round: 2, Kind: TabRebasing, StartedAt: started, EndedAt: &ended, Outcome: "succeeded"}},
			kind:      TabQueue,
			wantRound: 1,
		},
		{
			name:      "another lease's rounds are not counted",
			other:     []wsm.TabInterval{{Round: 4, Kind: TabRebasing, StartedAt: started}},
			kind:      TabRebasing,
			wantRound: 1,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := ledgeredRun(t, h)
			h.db.mu.Lock()
			entries := h.db.ledger[theWorkspace]
			entries[0].Intervals = append(entries[0].Intervals, tc.held...)
			h.db.ledger[theWorkspace] = append(entries, wsm.MergeLedgerEntry{Workspace: theWorkspace, Lease: "lease-other", Intervals: tc.other})
			h.db.mu.Unlock()

			// Act.
			if err := r.openLedger(context.Background()); err != nil {
				t.Fatalf("openLedger = %v, want nil", err)
			}
			round := r.openTab(context.Background(), tc.kind)

			// Assert.
			if round.n != tc.wantRound {
				t.Fatalf("opened %s round %d, want %d", tc.kind, round.n, tc.wantRound)
			}
			for _, held := range tc.held {
				if !slices.ContainsFunc(ledgerIntervals(h), func(got wsm.TabInterval) bool { return got == held }) {
					t.Fatalf("the ledger lost %+v: %+v", held, ledgerIntervals(h))
				}
			}
		})
	}
}

// TestALedgerThatCannotBeOpenedOrReadAnswersItsCauseAndNumbersNothing covers
// openLedger's failures: each is answered to the run, which ends on it, and
// leaves the run's rounds as they stood.
func TestALedgerThatCannotBeOpenedOrReadAnswersItsCauseAndNumbersNothing(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fakeDB)
		want    string
	}{
		{name: "the open fails", arrange: func(f *fakeDB) { f.ledgerOpenErr = errors.New("disk gone") }, want: "could not open the merge ledger: disk gone"},
		{name: "the read fails", arrange: func(f *fakeDB) { f.ledgerReadErr = errors.New("disk gone") }, want: "could not read the merge ledger's rounds: disk gone"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := ledgeredRun(t, h)
			h.db.mu.Lock()
			h.db.ledger[theWorkspace][0].Intervals = []wsm.TabInterval{{Round: 2, Kind: TabRebasing, StartedAt: time.UnixMilli(1_000)}}
			tc.arrange(h.db)
			h.db.mu.Unlock()

			// Act.
			err := r.openLedger(context.Background())

			// Assert.
			if err == nil || err.Error() != tc.want {
				t.Fatalf("openLedger = %v, want %q", err, tc.want)
			}
			if len(r.rounds) != 0 {
				t.Fatalf("rounds = %v, want none numbered", r.rounds)
			}
		})
	}
}

// TestATabRoundsLedgerWritesOutliveTheRunsCancellation covers a cancel that
// lands between a round's exiting check and its ledger write (the daemon's
// drain, an abandon): the interval the check decided on is still recorded,
// begun and ended, so no interval is left open with nothing to close it.
func TestATabRoundsLedgerWritesOutliveTheRunsCancellation(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	round := r.openTab(ctx, TabRebasing)
	r.closeTab(ctx, round, "failed")

	// Assert.
	// The store records the end over the begun interval (RecordTabInterval
	// updates the same round and kind), so the round is ONE interval, begun
	// at its start and ended as failed.
	intervals := ledgerIntervals(h)
	if len(intervals) != 1 || !intervals[0].StartedAt.Equal(round.started) || intervals[0].EndedAt == nil || intervals[0].Outcome != "failed" {
		t.Fatalf("the ledger holds %+v, want the round begun and then ended as failed", intervals)
	}
	for _, rec := range h.logs.Records() {
		if rec.Level == "error" && (rec.Operation == "daemon.merge.tab_open" || rec.Operation == "daemon.merge.tab_close") {
			t.Fatalf("a ledger write was refused: %+v", rec)
		}
	}
}

// TestOpenTabMakesTheRoundTheActiveOne covers what the queue's front reads:
// the round opened last, with its own start.
func TestOpenTabMakesTheRoundTheActiveOne(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	r.openTab(context.Background(), TabRebasing)

	// Act.
	tests := r.openTab(context.Background(), TabTests)

	// Assert.
	if got := r.activeRound(); got != tests {
		t.Fatalf("the active round is %+v, want the tests round %+v", got, tests)
	}
}

// tabFailureRecords answers the harness's records of OP above DEBUG: a tab
// write's failure, never the DEBUG "opened a merge tab" beside it.
func tabFailureRecords(h *harness, op string) []dlog.Record {
	var out []dlog.Record
	for _, rec := range h.logs.Records() {
		if rec.Operation == op && rec.Level != "debug" {
			out = append(out, rec)
		}
	}
	return out
}

// TestATabRecordFailureIsLeveledByItsCause covers the one classification both
// tab writes share: a write the run's context ended under is INFO, any other
// failure ERROR, each naming the tab, its round and the cause.
func TestATabRecordFailureIsLeveledByItsCause(t *testing.T) {
	tests := []struct {
		name      string
		err       error
		close     bool
		wantOp    string
		wantLevel string
	}{
		{name: "an open cut by the context's end", err: fmt.Errorf("wsm: begin transaction: %w", context.Canceled), wantOp: "daemon.merge.tab_open", wantLevel: "info"},
		{name: "an open the store refused", err: errors.New("database is locked"), wantOp: "daemon.merge.tab_open", wantLevel: "error"},
		{name: "a close cut by the context's end", err: fmt.Errorf("wsm: begin transaction: %w", context.Canceled), close: true, wantOp: "daemon.merge.tab_close", wantLevel: "info"},
		{name: "a close the store refused", err: errors.New("database is locked"), close: true, wantOp: "daemon.merge.tab_close", wantLevel: "error"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := ledgeredRun(t, h)
			var round tabRound
			if tt.close {
				round = r.openTab(context.Background(), TabTests)
			}
			h.db.tabErr = tt.err

			// Act.
			if tt.close {
				r.closeTab(context.Background(), round, "failed")
			} else {
				round = r.openTab(context.Background(), TabTests)
			}

			// Assert.
			recs := tabFailureRecords(h, tt.wantOp)
			if len(recs) != 1 {
				t.Fatalf("records of %s = %+v, want exactly one", tt.wantOp, recs)
			}
			rec := recs[0]
			if rec.Level != tt.wantLevel || rec.Context["tab"] != TabTests || rec.Context["round"] != round.n || rec.Context["error"] != tt.err.Error() {
				t.Fatalf("record = %+v, want %s naming tab %s round %d and the cause", rec, tt.wantLevel, TabTests, round.n)
			}
		})
	}
}

// TestACloseThatFailedToRecordLeavesTheRoundOpen covers the invariant
// openRounds states: a round whose end was not recorded is still open.
func TestACloseThatFailedToRecordLeavesTheRoundOpen(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	round := r.openTab(context.Background(), TabTests)
	h.db.tabErr = context.Canceled

	// Act.
	r.closeTab(context.Background(), round, "failed")

	// Assert.
	if _, open := r.openRounds[round.key()]; !open {
		t.Fatalf("open rounds = %+v, want %s still open", r.openRounds, round.key())
	}
}

// TestAnAbandonClosesARoundWhoseCloseWasCut covers the ledger gap the
// invariant closes: an abandon that cut a close short still ends its interval.
func TestAnAbandonClosesARoundWhoseCloseWasCut(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	round := r.openTab(context.Background(), TabTests)
	h.db.tabErr = context.Canceled
	r.closeTab(context.Background(), round, "failed")
	h.db.tabErr = nil

	// Act.
	r.closeOpenRounds(context.Background(), "abandoned")

	// Assert.
	intervals := ledgerIntervals(h)
	closed := intervals[len(intervals)-1]
	if closed.EndedAt == nil || closed.Outcome != "abandoned" || closed.Round != round.n {
		t.Fatalf("the last interval is %+v, want round %d ended as abandoned", closed, round.n)
	}
}

// TestARecordedCloseLeavesTheOpenRounds covers the other half: a close that
// recorded its end takes the round out, so nothing closes it twice.
func TestARecordedCloseLeavesTheOpenRounds(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	round := r.openTab(context.Background(), TabTests)

	// Act.
	r.closeTab(context.Background(), round, "succeeded")

	// Assert.
	if _, open := r.openRounds[round.key()]; open {
		t.Fatalf("open rounds = %+v, want %s closed", r.openRounds, round.key())
	}
}

// TestCloseTabRecordsTheRoundsOwnStart covers the interval's close: it keeps
// the start the round opened with, so the ledger's span and the tab's drawn
// run time agree.
func TestCloseTabRecordsTheRoundsOwnStart(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	round := r.openTab(context.Background(), TabCommitting)

	// Act.
	r.closeTab(context.Background(), round, "succeeded")

	// Assert.
	intervals := ledgerIntervals(h)
	closed := intervals[len(intervals)-1]
	if closed.EndedAt == nil || !closed.StartedAt.Equal(round.started) {
		t.Fatalf("the closing interval is %+v, want it ended and starting at %v", closed, round.started)
	}
}

// TestEveryPublishedTabCarriesItsRoundsLedgerStart covers every call site at
// once: across a run that rebases, fails its gate, fixes, tests again and
// commits, each tab push -- live and settled alike -- ships the start its
// round's ledger interval recorded.
func TestEveryPublishedTabCarriesItsRoundsLedgerStart(t *testing.T) {
	// Arrange: a gate that fails once and then passes.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gateFails("daemon")
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act.
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert.
	starts := map[string]int64{}
	for _, interval := range ledgerIntervals(h) {
		starts[roundKey(interval.Kind, interval.Round)] = interval.StartedAt.UnixMilli()
	}
	checked := 0
	for _, row := range h.feed.rows {
		tab := row.Row.GetMergeTab()
		// The queue's start is its entry's; a commit's is when git reached it.
		if tab == nil || tabKindOf(tab) == TabQueue || tabKindOf(tab) == rowRebaseCommit {
			continue
		}
		kind, round := tabKindOf(tab), int(tab.GetLabel().GetRound())
		switch kind {
		case rowTestsRun:
			// Run n is tests round n.
			kind, round = TabTests, runNumber(t, tab)
		case rowTestsRunFixing:
			kind, round = TabFixes, int(tab.GetTestsRunFixing().GetAttempt().GetAttempt())
		}
		live, settled := tabBadgeOf(t, tab)
		got := live.GetStartedAtMs() + settled.GetStartedAtMs()
		want, ok := starts[roundKey(kind, round)]
		if !ok || got != want {
			t.Fatalf("the %s round %d tab began at %d, want its ledger start %d", kind, round, got, want)
		}
		checked++
	}
	if checked == 0 {
		t.Fatal("the run published no tab to check")
	}
}

// runNumber reads n off a run subtab's "run n" label.
func runNumber(t *testing.T, tab *frontendv1.FeedMergeTab) int {
	t.Helper()
	var n int
	if _, err := fmt.Sscanf(tab.GetLabel().GetText(), "run %d", &n); err != nil {
		t.Fatalf("run label %q: %v", tab.GetLabel().GetText(), err)
	}
	return n
}

func TestDrawLiveStandsAnAgenticRoundLive(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	round := r.openTab(context.Background(), TabFixes)

	// Act.
	r.drawLive(context.Background(), round, footer.StepFixing, fixingLine([]string{"daemon"}),
		func(f *footer.MergeFacts) { f.Attempt = 2 }, fixingKey(1), func(waiting bool) {
			st := round.live()
			st.waiting = waiting
			r.publish(fixingKey(1), fixingTab(1, st, 2))
		})

	// Assert: the turns are addressed, the footer is on the step with its
	// line and facts, and the tab is drawn.
	if len(h.feed.installed()) != 1 {
		t.Fatalf("addresses = %v, want the round addressed once", h.feed.installed())
	}
	facts := h.footer.last()
	if facts.Step != footer.StepFixing || facts.Attempt != 2 || facts.Line.GetFixing() == nil {
		t.Fatalf("facts = %+v, want the fixing step with its attempt and line", facts)
	}
	if h.feed.lastTabOfKind(rowTestsRunFixing) == nil {
		t.Fatal("the round's tab was not drawn")
	}
}

func TestTakeSessionHoldsTheOccupancyGuard(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)

	// Act.
	err := r.takeSession(context.Background())

	// Assert.
	if err != nil || r.releaseOccupancy == nil {
		t.Fatalf("takeSession = %v with release %v, want the guard held", err, r.releaseOccupancy != nil)
	}
}

func TestTakeSessionFailsOnAnUnusableDeployConfig(t *testing.T) {
	// Arrange: the repository's config was broken after the deploy queued.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	h.mu.Lock()
	h.configErr = &lifecycleconfig.InvalidError{Path: "/repo/.agent-repl/lifecycle.yaml", Detail: "pre_deploy is required"}
	h.mu.Unlock()

	// Act.
	err := r.takeSession(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "deploy config") || r.releaseOccupancy != nil {
		t.Fatalf("takeSession = %v, want the config's failure and no guard taken", err)
	}
	if refusal, refused := Refused(err); !refused || refusal.Arm != ArmDeployConfigInvalid {
		t.Fatalf("takeSession = %v, want the %s refusal", err, ArmDeployConfigInvalid)
	}
}

func TestAwaitWorkspacesFreeWaitsForTheOtherWorkspaceToo(t *testing.T) {
	// Arrange: a merge of another workspace's branch, both busy.
	h := newHarness(t)
	h.registerOther(otherWorkspace, "ws-two", "agent/two")
	r := ledgeredRun(t, h)
	r.subject.other = otherWorkspace
	h.freeness.busy = true

	// Act.
	err := r.awaitWorkspacesFree(context.Background())

	// Assert.
	if err != nil || h.freeness.awaits() != 2 {
		t.Fatalf("awaitWorkspacesFree = %v after %d waits, want both workspaces waited for", err, h.freeness.awaits())
	}
}

func TestAwaitWorkspacesFreeAnswersTheFailedWait(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	h.freeness.busy = true
	h.freeness.awaitErr = errors.New("watcher closed")

	// Act.
	err := r.awaitWorkspacesFree(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "watcher closed") {
		t.Fatalf("awaitWorkspacesFree = %v, want the wait's failure", err)
	}
}

func TestASuspendedRunTellsThePumpNothingFailed(t *testing.T) {
	// Arrange: a merge held inside its test gate.
	h := newHarness(t)
	h.emacsRepo()
	inGate, release := make(chan struct{}), make(chan struct{})
	t.Cleanup(func() { close(release) })
	h.runner.before = func() {
		close(inGate)
		<-release
	}
	enqueue(t, h)
	done := admitAsync(h, context.Background())
	<-inGate

	// Act.
	h.o.Drain(context.Background())

	// Assert.
	if err := <-done; err != nil {
		t.Fatalf("the pump was told %v, want no failure for a suspended run", err)
	}
}

func TestAMergeWaitingForItsWorkspaceNamesWhatItWaitsOn(t *testing.T) {
	// Arrange: the 2026-10-08 wait named nothing, so a shell that never left
	// the live set held a merge for 52 minutes with no record of why.
	h := newHarness(t)
	h.emacsRepo()
	h.landsCleanly("abc123def4567")
	h.gatePasses("daemon")
	h.freeness.busy = true
	h.freeness.blockers = []string{"shell:toolu_left_live"}
	h.freeness.waiting = make(chan struct{})
	h.freeness.release = make(chan struct{})
	enqueue(t, h)

	// Act
	done := admitAsync(h, context.Background())
	<-h.freeness.waiting
	h.freeness.busy = false
	close(h.freeness.release)
	<-done

	// Assert
	for _, record := range h.logs.Global().(*dlog.TestLogger).Records() {
		if record.Operation == "daemon.merge.await_free" && record.Level == "info" &&
			record.Message == "the merge waits for the workspace's turn and detached work to end; nothing is stopped to hurry it" {
			if !reflect.DeepEqual(record.Context["blockers"], []string{"shell:toolu_left_live"}) {
				t.Fatalf("the wait's record names %v, want the live shell", record.Context["blockers"])
			}
			return
		}
	}
	t.Fatal("no record of the merge's wait")
}

func TestAMergePromptIsHandedToTheQueueWholeAfterItsRunWasCut(t *testing.T) {
	// Arrange: the run's context is cut before the hand-off.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	_, _ = h.o.submit(ctx, theWorkspace, "turn-1", "resolve the conflict", conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR)

	// Assert
	h.queue.mu.Lock()
	defer h.queue.mu.Unlock()
	if len(h.queue.submitCtxErrs) != 1 || h.queue.submitCtxErrs[0] != nil {
		t.Fatalf("submissions made under %v, want one under a live context", h.queue.submitCtxErrs)
	}
}

func TestRecordFailedLevelsByTheCause(t *testing.T) {
	tests := []struct {
		name        string
		err         error
		wantLevel   string
		wantMessage string
	}{
		{name: "cancelled", err: context.Canceled, wantLevel: dlog.LevelInfo, wantMessage: "cut"},
		{name: "a wrapped deadline", err: fmt.Errorf("git diff: %w", context.DeadlineExceeded), wantLevel: dlog.LevelInfo, wantMessage: "cut"},
		{name: "a failure", err: errors.New("database is locked"), wantLevel: dlog.LevelError, wantMessage: "failed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			fields := dlog.Context{"workspace": "ws-1"}

			// Act.
			recordFailed(h.logs.Global(), "daemon.merge.test", logsite.Msg("failed"), logsite.Msg("cut"), fields, tt.err)

			// Assert.
			rec, ok := h.recordFor(tt.wantLevel, "daemon.merge.test")
			if !ok || rec.Message != tt.wantMessage || rec.Context["error"] != tt.err.Error() || rec.Context["workspace"] != "ws-1" {
				t.Fatalf("record %+v (found %v), want %s %q carrying the cause and the fields", rec, ok, tt.wantLevel, tt.wantMessage)
			}
			if _, stamped := fields["error"]; stamped {
				t.Fatalf("the caller's fields were mutated: %v", fields)
			}
		})
	}
}

func TestRecordFailedUnderLevelsOnlyItsOwnContextsEndingAsACut(t *testing.T) {
	tests := []struct {
		name        string
		ended       bool
		err         error
		wantLevel   string
		wantMessage string
	}{
		{name: "its context ended under a cancellation", ended: true, err: fmt.Errorf("git: %w", context.Canceled), wantLevel: dlog.LevelInfo, wantMessage: "cut"},
		{name: "a cancellation while its context stands", err: fmt.Errorf("git: %w", context.Canceled), wantLevel: dlog.LevelError, wantMessage: "failed"},
		{name: "a failure after its context ended", ended: true, err: errors.New("database is locked"), wantLevel: dlog.LevelError, wantMessage: "failed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			fields := dlog.Context{"workspace": "ws-1"}
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			if tt.ended {
				cancel()
			}

			// Act.
			recordFailedUnder(ctx, h.logs.Global(), "daemon.merge.test", logsite.Msg("failed"), logsite.Msg("cut"), fields, tt.err)

			// Assert.
			rec, ok := h.recordFor(tt.wantLevel, "daemon.merge.test")
			if !ok || rec.Message != tt.wantMessage || rec.Context["error"] != tt.err.Error() || rec.Context["workspace"] != "ws-1" {
				t.Fatalf("record %+v (found %v), want %s %q carrying the cause and the fields", rec, ok, tt.wantLevel, tt.wantMessage)
			}
			wantSite := logsite.Key(dlog.RuntimeDaemon, "agent-repld/internal/merge.TestRecordFailedUnderLevelsOnlyItsOwnContextsEndingAsACut", tt.wantMessage)
			if rec.Site != wantSite {
				t.Fatalf("site = %s, want %s: the record names the function that wrote its message", rec.Site, wantSite)
			}
			if _, stamped := fields["error"]; stamped {
				t.Fatalf("the caller's fields were mutated: %v", fields)
			}
		})
	}
}

func TestRunCutNamesOnlyItsOwnContextEndingUnderTheError(t *testing.T) {
	tests := []struct {
		name      string
		cancelled bool
		err       error
		want      bool
	}{
		{name: "the run's context ended under a context error", cancelled: true, err: fmt.Errorf("git: %w", context.Canceled), want: true},
		{name: "a context error while the run is wanted", cancelled: false, err: context.DeadlineExceeded, want: false},
		{name: "another error after the run's context ended", cancelled: true, err: errors.New("git diff failed"), want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			ctx, cancel := context.WithCancelCause(context.Background())
			defer cancel(nil)
			r := &run{ctx: ctx, cancel: cancel}
			if tt.cancelled {
				cancel(errors.New("abandoned"))
			}

			// Act.
			got := r.cut(tt.err)

			// Assert.
			if got != tt.want {
				t.Fatalf("cut(%v) = %v, want %v", tt.err, got, tt.want)
			}
		})
	}
}

func TestCutUnder(t *testing.T) {
	tests := []struct {
		name  string
		ended bool
		err   error
		want  bool
	}{
		{name: "a cancellation under an ended context is a cut", ended: true, err: fmt.Errorf("git diff: %w", context.Canceled), want: true},
		{name: "a cancellation under a live context is not", ended: false, err: fmt.Errorf("git diff: %w", context.Canceled), want: false},
		{name: "another error under an ended context is not", ended: true, err: errors.New("git diff failed"), want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			ctx, cancel := context.WithCancelCause(context.Background())
			defer cancel(nil)
			if tt.ended {
				cancel(errors.New("the gate was cut"))
			}

			// Act.
			got := cutUnder(ctx, tt.err)

			// Assert.
			if got != tt.want {
				t.Fatalf("cutUnder(%v) = %v, want %v", tt.err, got, tt.want)
			}
		})
	}
}

// TestNewRunAndNewBackgroundRunBuildTheShapeBuildRunMakes covers the run
// builders: a run built for the head is no background rebase, and a waiting
// member's rebase is built background.
func TestNewRunAndNewBackgroundRunBuildTheShapeBuildRunMakes(t *testing.T) {
	cases := []struct {
		name           string
		build          func(o *orchestrator, ctx context.Context, cancel context.CancelCauseFunc, repo wsm.RepoKey, ws ids.WorkspaceID, queuedMS int64) *run
		wantBackground bool
	}{
		{name: "a run of the queue", build: (*orchestrator).newRun},
		{name: "a waiting member's rebase is background", build: (*orchestrator).newBackgroundRun, wantBackground: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancelCause(context.Background())
			defer cancel(nil)

			// Act.
			r := tc.build(h.o, ctx, cancel, h.repoKey(), theWorkspace, 1)

			// Assert.
			if r.background != tc.wantBackground || r.resolving || r.ws != theWorkspace || r.repo != h.repoKey() || r.finished == nil || r.atBoundary == nil {
				t.Fatalf("built run = %+v, want background %v and the shape buildRun makes", r, tc.wantBackground)
			}
		})
	}
}

// TestAMergeBringsUpASessionThatIsRecordedButNotLive pins that a recorded
// session does not stand in for a live one: a merge workspace records its
// session at its create and brings it up only when its merge first needs a
// turn, so the bring-up is asked whatever the record says.
func TestAMergeBringsUpASessionThatIsRecordedButNotLive(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.sessions[theWorkspace] = wsm.Session{Workspace: theWorkspace}
	h.db.mu.Unlock()

	// Act
	err := h.o.ensureSession(context.Background(), theWorkspace)

	// Assert
	if err != nil || len(h.startedSessions) != 1 || h.startedSessions[0] != theWorkspace {
		t.Fatalf("ensureSession = %v, starts %v; want the recorded session brought up", err, h.startedSessions)
	}
}

func TestEveryTabIntervalTheRunRecordsReachesTheRosterQueue(t *testing.T) {
	// Arrange
	h := newHarness(t)
	landing(h, 1)
	enqueue(t, h)

	// Act
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("admit: %v", err)
	}

	// Assert: the roster saw the rebasing stage open live, and then settle.
	h.sidebar.mu.Lock()
	told := append([]sidebar.MergeQueue(nil), h.sidebar.told...)
	h.sidebar.mu.Unlock()
	var sawLive, sawSettled bool
	for _, queue := range told {
		if len(queue.Line) == 0 {
			continue
		}
		for _, st := range queue.Line[0].Stages {
			if st.GetLabel().GetText() != "rebasing" {
				continue
			}
			sawLive = sawLive || st.GetLive() != nil
			sawSettled = sawSettled || st.GetSucceeded() != nil
		}
	}
	if !sawLive || !sawSettled {
		t.Fatalf("the roster saw the rebasing stage live=%v settled=%v, want both", sawLive, sawSettled)
	}
}

func TestCausedRunReadsTheCauseItsRunWasCutWith(t *testing.T) {
	cases := []struct {
		name string
		cut  error
	}{
		{name: "an uncut run reads no cause"},
		{name: "a cut run reads its cut's cause", cut: errPaused},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r, cause := causedRun(t, h)

			// Act.
			if tc.cut != nil {
				r.cancel(tc.cut)
			}

			// Assert.
			if got := cause(); !errors.Is(got, tc.cut) || (tc.cut == nil && got != nil) {
				t.Fatalf("cause = %v, want %v", got, tc.cut)
			}
			if r.ws != theWorkspace || r.repo != h.repoKey() || r.finished == nil {
				t.Fatalf("run = %+v, want the harness's merge as newRun builds it", r)
			}
		})
	}
}

// TestWorkspaceNameRecordsAReadFailureByWhetherItsContextEnded covers both
// failure branches of workspaceName: a read cut by the merge's own context
// ending is the merge winding down with its daemon (DEBUG, never ERROR), and
// any other read failure, even one under an ended context, is recorded at
// ERROR. Either way the failure is returned, and no id stands in for the name.
func TestWorkspaceNameAnswersTheRecordsName(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	want := h.db.workspaces[theWorkspace].Name
	h.db.mu.Unlock()

	// Act
	got, err := h.o.workspaceName(context.Background(), "daemon.merge.await_free", theWorkspace)

	// Assert
	if err != nil || got != want || got == "" {
		t.Fatalf("workspaceName = %q, %v, want %q", got, err, want)
	}
}

func TestWorkspaceNameRecordsAReadFailureByWhetherItsContextEnded(t *testing.T) {
	tests := []struct {
		name      string
		cancel    bool
		readErr   error
		wantLevel string
		absent    string
	}{
		{name: "canceled context", cancel: true, readErr: context.Canceled, wantLevel: dlog.LevelDebug, absent: dlog.LevelError},
		{name: "store failure", readErr: errors.New("store unavailable"), wantLevel: dlog.LevelError, absent: dlog.LevelDebug},
		{name: "store failure under an ended context", cancel: true, readErr: errors.New("store unavailable"), wantLevel: dlog.LevelError, absent: dlog.LevelDebug},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.db.workspaceErr = tt.readErr
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			if tt.cancel {
				cancel()
			}

			// Act
			got, err := h.o.workspaceName(ctx, "daemon.merge.await_free", theWorkspace)

			// Assert
			if got != "" || !errors.Is(err, tt.readErr) {
				t.Fatalf("workspaceName = %q, %v, want no name and the read's error", got, err)
			}
			record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: "daemon.merge.await_free"})
			if !ok {
				t.Fatalf("no %s daemon.merge.await_free record: %+v", tt.wantLevel, h.logs.Records())
			}
			if record.Context["workspace"] != string(theWorkspace) || record.Context["error"] != tt.readErr.Error() {
				t.Fatalf("record context = %+v, want the workspace and the read's error", record.Context)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: tt.absent, Operation: "daemon.merge.await_free"}); ok {
				t.Fatalf("a %s daemon.merge.await_free record was written: %+v", tt.absent, h.logs.Records())
			}
		})
	}
}

func TestAwaitFreeFailsWhenTheAwaitedWorkspacesNameCannotBeRead(t *testing.T) {
	// Arrange: the awaited workspace is busy, and the registry does not hold it.
	h := newHarness(t)
	r := ledgeredRun(t, h)
	h.freeness.busyWS = map[ids.WorkspaceID]bool{"ws-gone": true}

	// Act.
	err := r.awaitFree(context.Background(), "ws-gone")

	// Assert.
	if !errors.Is(err, wsm.ErrNotFound) {
		t.Fatalf("awaitFree = %v, want the name's read failure", err)
	}
	h.freeness.mu.Lock()
	awaited := h.freeness.awaited
	h.freeness.mu.Unlock()
	if awaited != 0 {
		t.Fatalf("the merge waited %d times on a workspace it could not name, want none", awaited)
	}
	if !loggedLike(h, logLike{level: "error", op: "daemon.merge.await_free", text: "could not read a workspace's name", context: map[string]string{"workspace": "ws-gone"}}) {
		t.Fatalf("no ERROR record names the unreadable workspace: %+v", h.logs.Records())
	}
}

// TestTheHarnessAwaitTurnEndAnswersAWaitCutBeforeItBegan pins the harness's
// AwaitTurnEnd to production's: a wait whose context is already cut answers
// the cut, gate or no gate, never the turn completed.
func TestTheHarnessAwaitTurnEndAnswersAWaitCutBeforeItBegan(t *testing.T) {
	tests := []struct {
		name  string
		gated bool
	}{
		{name: "no gate"},
		{name: "a gate", gated: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			if tt.gated {
				h.mu.Lock()
				h.awaitGate = make(chan struct{})
				h.mu.Unlock()
			}
			ctx, cancel := context.WithCancel(context.Background())
			cancel()

			// Act.
			_, err := h.o.deps.AwaitTurnEnd(ctx, theWorkspace, "turn-1")

			// Assert.
			if !errors.Is(err, context.Canceled) {
				t.Fatalf("AwaitTurnEnd = %v, want the cut answered", err)
			}
		})
	}
}

// TestARunsLabelIsItsSubjectOrItsWorkspace covers the run's head line: its
// resolved branch and target, or the workspace's own id while the run has
// not resolved its subject (an admission that failed).
func TestARunsLabelIsItsSubjectOrItsWorkspace(t *testing.T) {
	tests := []struct {
		name    string
		subject subject
		want    branchLine
	}{
		{name: "a resolved subject", subject: subject{branch: "feature", targetDir: "/repo"}, want: branchLineOf("feature", "/repo")},
		{name: "an unresolved subject", want: unreadLine(theWorkspace)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := &run{ws: theWorkspace, subject: tt.subject}

			// Act
			got := r.label()

			// Assert
			if got != tt.want {
				t.Fatalf("label = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestAMergeTurnRefusedByItsColdGateAfterTheGateWasPassedIsAnInvariantViolation(t *testing.T) {
	// Arrange: the gate's answer brings the session up, yet the queue still
	// refuses the turn by the gate's name.
	h := newHarness(t)
	standAtColdGate(h, theWorkspace)
	h.queue.mu.Lock()
	h.queue.onSubmit = nil
	h.queue.err = &promptqueue.ColdGateRefusal{Detail: "the conversation is cold at 574,592 context tokens"}
	h.queue.mu.Unlock()

	// Act
	err := h.o.handOff(context.Background(), theWorkspace, "turn-1", "the brief", conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION)

	// Assert
	if !errors.Is(err, promptqueue.ErrColdGate) || !strings.Contains(err.Error(), "invariant violated") {
		t.Fatalf("handOff = %v, want the refusal failed loudly as an invariant violation", err)
	}
	if got := compacted(h); !slices.Equal(got, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("gates compacted = %v, want one answer and no retry", got)
	}
	if subs := submitted(h); len(subs) != 1 {
		t.Fatalf("submissions = %+v, want one and no retry", subs)
	}
	rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opColdGate,
		Message: "a merge turn was refused by its workspace's cold gate after the gate was passed; the invariant that no merge turn meets a standing gate is broken, and the turn fails"})
	if !ok || rec.Context["workspace"] != string(theWorkspace) || rec.Context["turn"] != "turn-1" {
		t.Fatalf("the violation was recorded as %+v, want an ERROR naming the workspace and the turn", rec)
	}
}

// TestARunItsAbandonmentEndedIsNoPumpFailure covers runAdmitted's abandoned
// rule: a running merge abandoned in its gate ends on the abandoned terminal,
// and the pump is told nothing went wrong, whether the cause takes the entry
// off the queue or puts it back at its place (2026-12-14: a merge put back at
// its cold gate stopped the pump at ERROR on "context canceled").
func TestARunItsAbandonmentEndedIsNoPumpFailure(t *testing.T) {
	tests := []struct {
		name    string
		abandon func(c *chain) error
	}{
		{"an eviction takes the entry off the queue", func(c *chain) error {
			return c.h.o.Evict(context.Background(), theWorkspace)
		}},
		{"a cold gate puts the entry back at its place", func(c *chain) error {
			c.h.o.ColdGateRaised(theWorkspace)
			return nil
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the head holds in its gate.
			c, done := headInGate(t)

			// Act.
			if err := tt.abandon(c); err != nil {
				t.Fatalf("abandoning: %v", err)
			}
			err := <-done

			// Assert.
			if err != nil {
				t.Fatalf("pumpOnce after the abandonment = %v, want no queue-level error", err)
			}
		})
	}
}
