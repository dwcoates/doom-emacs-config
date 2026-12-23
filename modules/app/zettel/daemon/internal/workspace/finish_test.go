package workspace

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync/atomic"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/wsm"
)

func TestFinishSucceedsOnAQuietWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold); err != nil {
		t.Fatalf("Finish: %v", err)
	}

	// Assert.
	if !f.db.closedFlags["w1"] {
		t.Fatal("Finish did not record the workspace as finished")
	}
}

// A FINISH OCCUPIES THE WORKSPACE WITH ITS OWN LEASE, from before its
// judgment until its record is written, and gives it back telling the queue
// (2026-12-14 22:27:28, landed-record-gone-compaction: without the lease a
// stale-build bounce taken on the same turn end relaunched the shim in the
// worktree the finish was removing).
func TestFinishTakesTheWorkspacesLeaseAndReleasesItOnceRecorded(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	heldWhenTheMergeQueueWasTold := true
	f.merge.onFinished = func(ids.WorkspaceID) { heldWhenTheMergeQueueWasTold = f.db.lease != nil }

	// Act.
	if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold); err != nil {
		t.Fatalf("Finish: %v", err)
	}

	// Assert: released before the tail that submits the merge queue's notice to the workspace.
	if heldWhenTheMergeQueueWasTold {
		t.Fatal("the finish's lease was still held when the merge queue was told, so its notice would be refused")
	}
	if len(f.db.leaseTakes) != 1 || f.db.leaseTakes[0].Holder != wsm.HolderFinish || f.db.leaseTakes[0].Policy != wsm.PolicyRefuse {
		t.Fatalf("lease takes = %+v, want one finish lease refusing new prompts", f.db.leaseTakes)
	}
	if f.db.lease != nil || !slices.Equal(f.db.leaseReleases, []wsm.LeaseID{f.db.leaseTakes[0].ID}) {
		t.Fatalf("lease = %+v, releases = %v; want the finish's lease released", f.db.lease, f.db.leaseReleases)
	}
	if !slices.Equal(f.queue.leaseChanges, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("lease edges told to the queue = %v, want [w1]", f.queue.leaseChanges)
	}
	if !f.db.closedFlags["w1"] {
		t.Fatal("the workspace was not finished")
	}
}

func TestFinishIsBlockedByAnOccupantsLease(t *testing.T) {
	tests := []struct {
		name   string
		holder wsm.LeaseHolder
		detail string
	}{
		{name: "a shim relaunch", holder: wsm.HolderRestart, detail: "its shim is being replaced; the finish waits for the replacement to end"},
		{name: "a stand-down", holder: wsm.HolderHibernate, detail: "its shim is being stood down; the finish waits for the stand-down to end"},
		{name: "a merge", holder: wsm.HolderMerge, detail: "a merge holds it; the finish waits for the merge to let go"},
		{name: "the drain", holder: wsm.HolderDrain, detail: "the daemon is draining it; the finish waits for the drain to end"},
		{name: "another finish", holder: wsm.HolderFinish, detail: "another finish of it is under way"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.lease = &wsm.Lease{ID: "occupant-1", Holder: tt.holder, Policy: wsm.PolicyHold}

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert: refused as blocked, the occupant named in the footer, nothing changed.
			if err == nil || !isFinishRefusal(err) {
				t.Fatalf("Finish = %v, want it refused as blocked", err)
			}
			blocked := f.footer.closing["w1"]
			if blocked == nil || blocked.Reason != "lease_held" || blocked.LeaseHolder != tt.holder.String() || blocked.Detail != tt.detail {
				t.Fatalf("footer = %+v, want the %s lease blocking with %q", blocked, tt.holder, tt.detail)
			}
			if f.db.closedFlags["w1"] || len(f.db.leaseTakes) != 0 || f.db.lease.ID != "occupant-1" {
				t.Fatalf("closed = %v, takes = %v, lease = %+v; want nothing changed", f.db.closedFlags["w1"], f.db.leaseTakes, f.db.lease)
			}
			if len(f.shim.killedTurns) != 0 {
				t.Fatalf("killed turns = %+v, want nothing interrupted under an occupant's lease", f.shim.killedTurns)
			}
		})
	}
}

func TestAFinishRefusedAfterItsLeaseReleasesTheLeaseAndTellsTheQueue(t *testing.T) {
	// Arrange: a finish that nothing else occupies, blocked by a queued merge.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.merge.facts["w1"] = footer.MergeFacts{State: "queued"}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err == nil || !isFinishRefusal(err) {
		t.Fatalf("Finish = %v, want it refused", err)
	}
	if f.db.lease != nil || len(f.db.leaseReleases) != 1 || !slices.Equal(f.queue.leaseChanges, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("lease = %+v, releases = %v, edges = %v; want the lease given back and the queue told", f.db.lease, f.db.leaseReleases, f.queue.leaseChanges)
	}
}

func TestAFinishWhoseLeaseCannotBeTakenFinishesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.acquireLeaseErr = errFake

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("Finish = %v, want the take's failure", err)
	}
	if f.db.closedFlags["w1"] || len(f.shim.killedTurns) != 0 {
		t.Fatal("the finish changed something although its lease could not be taken")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFinish,
		Message: "could not take the workspace's lease for the finish; nothing was changed"}); !ok {
		t.Fatalf("records = %+v, want the failed take at ERROR", f.log.logger.Records())
	}
}

func TestAFinishWhoseLeaseCannotBeReleasedStillFinishesAndSaysSo(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.releaseLeaseErr = errFake

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert: the record stands, the leak is recorded, and no edge is told.
	if err != nil || !f.db.closedFlags["w1"] {
		t.Fatalf("Finish = %v, closed = %v; want the finish recorded", err, f.db.closedFlags["w1"])
	}
	if len(f.queue.leaseChanges) != 0 {
		t.Fatalf("lease edges = %v, want none for a release that failed", f.queue.leaseChanges)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFinish,
		Message: "could not release the finish's lease; the workspace reads occupied until this daemon exits"}); !ok {
		t.Fatalf("records = %+v, want the failed release at ERROR", f.log.logger.Records())
	}
}

func TestFinishTellsTheMergeQueueWhatItEnded(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold); err != nil {
		t.Fatalf("Finish: %v", err)
	}

	// Assert.
	if len(f.merge.finished) != 1 || f.merge.finished[0] != "w1" {
		t.Fatalf("finishes told to the merge queue = %v, want [w1]", f.merge.finished)
	}
}

func TestFinishRecordsWhoAskedForItAndHowTheWorkEnded(t *testing.T) {
	tests := []struct {
		name    string
		by      wsm.FinishCause
		outcome wsm.FinishOutcome
	}{
		{name: "the user's delivered finish", by: wsm.FinishByUser, outcome: wsm.OutcomeDelivered},
		{name: "the user's abandoned finish", by: wsm.FinishByUser, outcome: wsm.OutcomeAbandoned},
		{name: "an agent's delivered finish", by: wsm.FinishByAgent, outcome: wsm.OutcomeDelivered},
		{name: "an agent's abandoned finish", by: wsm.FinishByAgent, outcome: wsm.OutcomeAbandoned},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())

			// Act.
			if err := f.verbs.Finish(context.Background(), "w1", tt.by, tt.outcome, wsm.ChildrenHold); err != nil {
				t.Fatalf("Finish: %v", err)
			}

			// Assert.
			closures := f.db.closures["w1"]
			if len(closures) != 1 || closures[0].By != tt.by || closures[0].At.IsZero() || closures[0].Outcome != tt.outcome {
				t.Fatalf("finish records = %+v, want one by %s as %s with its instant", closures, tt.by, tt.outcome)
			}
		})
	}
}

func TestFinishInterruptsATurnInFlightThenFinishes(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert: the turn is stopped ahead of the close, which is not refused.
	if err != nil {
		t.Fatalf("Close: %v", err)
	}
	if len(f.shim.killedTurns) != 1 || !f.shim.killedTurns[0].Force {
		t.Fatalf("killed turns = %+v, want one confirmed kill", f.shim.killedTurns)
	}
	if !f.db.closedFlags["w1"] {
		t.Fatal("the workspace was not closed after its turn was interrupted")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opFinish, Message: "interrupted the running turn ahead of the verb"}); !ok {
		t.Fatal("no info record of the interrupt ahead of the close")
	}
}

// TestCloseLeavesATurnAloneWhenSomethingElseBlocksIt covers a close that
// cannot go ahead whatever the turn does: the turn, which may be a merge's own
// enqueue compaction, runs on rather than being cut short for nothing.
func TestFinishLeavesATurnAloneWhenSomethingElseBlocksIt(t *testing.T) {
	for _, tt := range blockers {
		switch tt.name {
		case "a turn in flight":
			continue // the turn alone is what a close interrupts.
		case "a shim relaunch's lease":
			continue // an occupant's lease refuses the finish before it judges the turn (TestFinishIsBlockedByAnOccupantsLease).
		}
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)
			turn := wsm.TurnID("t1")
			f.running.Turn = &turn

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert.
			if err == nil || !isFinishRefusal(err) {
				t.Fatalf("Close() = %v, want it refused", err)
			}
			if len(f.shim.killedTurns) != 0 {
				t.Fatalf("killed turns = %+v, want the turn left running", f.shim.killedTurns)
			}
			if f.db.closedFlags["w1"] {
				t.Fatal("the workspace was closed although something else blocks it")
			}
			rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opFinish,
				Message: "left the running turn alone: the finish waits on more than the turn, so an interrupt would only cut it short"})
			if !ok || rec.Context["turn_id"] != "t1" || rec.Context["waits_on"] == "" {
				t.Fatalf("records = %+v, want the spared turn recorded with what the close waits on", f.log.logger.Records())
			}
		})
	}
}

// TestAFinishWhoseTurnEndedUnderTheInterruptFinishes covers a turn that ended
// on its own between the freeness read and the kill: the shim answers
// no_turn_open, the finish goes ahead, and the record says the turn had
// already ended rather than that it was interrupted.
func TestAFinishWhoseTurnEndedUnderTheInterruptFinishes(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = &ShimRefusal{Verb: "KillTurn", Arm: ArmShimNoTurnOpen}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err != nil || !f.db.closedFlags["w1"] {
		t.Fatalf("Finish = %v, closed %v; want finished", err, f.db.closedFlags["w1"])
	}
	records := f.log.logger.Records()
	if rec, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: "info", Operation: opFinish,
		Message: "the running turn had already ended when the verb's interrupt landed"}); !ok || rec.Context["turn_id"] != "t1" || rec.Context["verb"] != "finish" {
		t.Fatalf("records = %+v, want the ended turn recorded", records)
	}
	if _, ok := dlog.FindRecord(records, dlog.RecordQuery{Operation: opFinish, Message: "interrupted the running turn ahead of the verb"}); ok {
		t.Fatalf("records = %+v, want no claim that the turn was interrupted", records)
	}
}

func TestAFinishWhoseInterruptFailsFinishesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.shim.killTurnErr = errors.New("shim unreachable")

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err == nil {
		t.Fatal("Close succeeded although the turn could not be interrupted")
	}
	if f.db.closedFlags["w1"] {
		t.Fatal("the workspace was closed although its turn could not be interrupted")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFinish}); !ok {
		t.Fatal("no error record of the failed interrupt")
	}
}

func TestFinishRefusesLiveDetachedWork(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.running.LiveWork = sessionwatcher.LiveWorkSet{
		Agents: []*conversationv1.AgentId{{Value: "agent-1"}},
	}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	asRefusal(t, err, "blocked")
	if f.footer.closing["w1"].Reason != "live_work" {
		t.Fatalf("footer reason = %q, want live_work", f.footer.closing["w1"].Reason)
	}
}

func TestFinishGoesAheadOverAHeldPrompt(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.held["w1"] = []wsm.HeldPrompt{{Workspace: "w1", Turn: "t1"}}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err != nil {
		t.Fatalf("Finish() = %v, want the workspace finished over its held prompt", err)
	}
	if len(f.db.closures["w1"]) != 1 {
		t.Fatalf("closures = %+v, want one", f.db.closures["w1"])
	}
}

func TestFinishRefusesALiveDetachedShellWithNoTurnOpen(t *testing.T) {
	// Arrange: a detached shell outlives its turn; no turn is open.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.running.Turn = nil
	f.running.LiveWork = sessionwatcher.LiveWorkSet{Shells: []*conversationv1.DetachedWorkId{{Value: "work-close-1"}}}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	asRefusal(t, err, "blocked")
	closing := f.footer.closing["w1"]
	if closing.Reason != "live_work" {
		t.Fatalf("footer reason = %q, want live_work", closing.Reason)
	}
	if want := "0 detached agents and 1 detached shells are still live"; closing.Detail != want {
		t.Fatalf("footer detail = %q, want %q", closing.Detail, want)
	}
	if f.db.closedFlags["w1"] {
		t.Fatal("the workspace was closed although detached work was live")
	}
}

func TestFinishIsAllowedWithAStandingColdGate(t *testing.T) {
	// Arrange: a standing cold gate holds no undelivered user intent, so it
	// deliberately does NOT block a close.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.footer.coldGates["w1"] = footer.ColdGate{Standing: true}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err != nil {
		t.Fatalf("Close: %v", err)
	}
}

func TestFinishIsAllowedWithAFinishedMerge(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.merge.facts["w1"] = footer.MergeFacts{State: "merged"}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err != nil {
		t.Fatalf("Close: %v", err)
	}
}

func TestFinishIsAllowedWithNoLiveSession(t *testing.T) {
	// Arrange: a parked session runs nothing, so it blocks nothing.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.hasSession = false

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err != nil {
		t.Fatalf("Close: %v", err)
	}
}

func TestFinishManifestsTheRefusalInTheFooter(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.running.LiveWork = sessionwatcher.LiveWorkSet{
		Agents: []*conversationv1.AgentId{{Value: "agent-1"}},
	}

	// Act.
	_ = f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	blocked := f.footer.closing["w1"]
	if blocked == nil || blocked.Detail == "" {
		t.Fatalf("footer close refusal = %+v, want a drawn reason", blocked)
	}
}

func TestFinishRetiresTheFooterRefusalOnSuccess(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Assert.
	if f.footer.closing["w1"] != nil {
		t.Fatalf("footer close refusal = %+v, want it cleared", f.footer.closing["w1"])
	}
}

func TestFinishEvictsTheWorkspaceLogSink(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())

	// Act.
	if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold); err != nil {
		t.Fatalf("Close: %v", err)
	}
	awaitTreeRemovals(f)

	// Assert.
	if len(f.log.evicted) != 1 || f.log.evicted[0] != ws.Dir {
		t.Fatalf("evicted sinks = %v, want the workspace's own", f.log.evicted)
	}
}

func TestFinishSucceedsWhenTheSinkEvictionFails(t *testing.T) {
	// Arrange: a sink that will not release is a LEAK, not a reason to refuse a
	// close the record already says happened.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.log.evictErr = errors.New("the sink is already closed")

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err != nil {
		t.Fatalf("Close: %v", err)
	}
	if !f.db.closedFlags["w1"] {
		t.Fatal("Close() did not record the workspace as closed")
	}
}

func TestFinishRefusalIsNotLoggedAsAWarning(t *testing.T) {
	// Arrange: `blocked` is a LANDED CloseWorkspaceError arm, so the refusal is
	// an ordinary answer the client reads rather than a fault.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.running.LiveWork = sessionwatcher.LiveWorkSet{
		Agents: []*conversationv1.AgentId{{Value: "agent-1"}},
	}

	// Act.
	_ = f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	for _, record := range f.log.logger.Records() {
		if record.Operation == opFinish && (record.Level == "warn" || record.Level == "error") {
			t.Fatalf("record = %+v, want the landed refusal recorded below warning", record)
		}
	}
}

func TestFinishRefusesAMergeWaitingInLine(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.merge.facts["w1"] = footer.MergeFacts{State: "queued", Step: footer.StepEnqueued, QueuePlace: 2, QueueWaiting: 2}

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	asRefusal(t, err, "blocked")
	if f.footer.closing["w1"].Reason != "merge_queued" {
		t.Fatalf("footer reason = %q, want merge_queued", f.footer.closing["w1"].Reason)
	}
}

func TestFinishAnswersAParentWithOpenChildren(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.setClosedErr = errOpenChildren

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	requireFamilyAnswer(t, f, err, errOpenChildren, opFinish)
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a refused close", len(f.sidebar.registries))
	}
}

// ownedPullRequest is an owned link to pull request NUMBER, ended merged when
// MERGED and still followed and open otherwise.
func ownedPullRequest(number uint32, merged bool) wsm.WorkspaceLink {
	key := wsm.PullRequestKey{Owner: "o", Repo: "r", Number: number}
	sub := &wsm.LinkFollow{}
	if merged {
		sub.Ended = &wsm.PullRequestEnd{Merged: true}
	}
	return wsm.WorkspaceLink{URL: key.String(), Owned: true, PullRequest: &key, Follow: sub}
}

// mergedNoticeFixture is a fixture whose merged-pull-requests brief is shipped.
func mergedNoticeFixture(t *testing.T) *fixture {
	t.Helper()
	f := newFixture(t)
	f.briefs[BriefOwnedPullRequestsMerged] = prompts.Prompt{
		Name: BriefOwnedPullRequestsMerged, Body: "merged: {{pull_requests}}", Placeholders: []string{"pull_requests"},
	}
	return f
}

func TestTellOwnedPullRequestsMerged(t *testing.T) {
	tests := []struct {
		name     string
		links    []wsm.WorkspaceLink
		turn     bool
		wantTold bool
	}{
		{name: "a workspace whose owned pull requests all merged is told so", links: []wsm.WorkspaceLink{ownedPullRequest(1, true), ownedPullRequest(2, true)}, wantTold: true},
		{name: "a workspace mid-turn is told so too, never closed", links: []wsm.WorkspaceLink{ownedPullRequest(1, true)}, turn: true, wantTold: true},
		{name: "a workspace with an owned pull request still open is told nothing", links: []wsm.WorkspaceLink{ownedPullRequest(1, true), ownedPullRequest(2, false)}},
		{name: "a workspace that owns no pull request is told nothing"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := mergedNoticeFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": tt.links}
			if tt.turn {
				turn := wsm.TurnID("t1")
				f.running.Turn = &turn
			}

			// Act
			err := f.verbs.TellOwnedPullRequestsMerged(context.Background(), "w1")

			// Assert
			if err != nil {
				t.Fatalf("TellOwnedPullRequestsMerged: %v", err)
			}
			if f.db.closedFlags["w1"] || f.db.workspaces["w1"].FinishRequest != nil {
				t.Fatalf("closed %v, close requested %v; want the workspace left open with no close request", f.db.closedFlags["w1"], f.db.workspaces["w1"].FinishRequest != nil)
			}
			var told []string
			for _, sub := range f.queue.submissions {
				if sub.WS == "w1" && sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE {
					told = append(told, submittedText(sub.Said))
				}
			}
			if (len(told) == 1) != tt.wantTold || len(told) > 1 {
				t.Fatalf("notices = %q, want told %v once", told, tt.wantTold)
			}
			if tt.wantTold && !strings.Contains(told[0], tt.links[0].URL) {
				t.Fatalf("notice = %q, want it to name the merged pull requests", told[0])
			}
		})
	}
}

func TestTellOwnedPullRequestsMergedSurfacesAnUnreadableLinkSet(t *testing.T) {
	// Arrange
	f := mergedNoticeFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.linksReadErr = errFake

	// Act
	err := f.verbs.TellOwnedPullRequestsMerged(context.Background(), "w1")

	// Assert
	if !errors.Is(err, errFake) || len(f.queue.submissions) != 0 {
		t.Fatalf("err %v, submissions %+v; want the read's failure and nothing told", err, f.queue.submissions)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFinish, Message: "could not read the workspace's links; it is not told its pull requests merged"}); !ok {
		t.Fatalf("records = %+v, want the failure at error", f.log.logger.Records())
	}
}

func TestFinishRefusesAWorkspaceWhoseMergeStandsOnItsQueueWithNoFacts(t *testing.T) {
	tests := []struct {
		name  string
		close func(f *fixture) error
	}{
		{name: "a close", close: func(f *fixture) error {
			return f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a merge a pause suspended, which this daemon published
			// no facts for, still holds its queue's line.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.mergeQueues = map[wsm.RepoKey][]wsm.MergeQueueEntry{"/repo/.git": {{Workspace: "w1", State: wsm.MergeAdmitted}}}

			// Act.
			err := tt.close(f)

			// Assert.
			refusal := asRefusal(t, err, "blocked")
			if f.footer.closing["w1"].Reason != "merge_queued" || !strings.Contains(refusal.Reason, "on its queue") {
				t.Fatalf("footer reason = %q, refusal %q; want merge_queued naming the queue", f.footer.closing["w1"].Reason, refusal.Reason)
			}
			if f.db.closedFlags["w1"] {
				t.Fatal("the workspace closed with its merge standing on its queue")
			}
		})
	}
}

func TestFinishWhoseMergeQueuesCannotBeReadFinishesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.mergeQueuesErr = errors.New("database locked")

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "database locked") {
		t.Fatalf("Close = %v, want the read's failure", err)
	}
	if f.db.closedFlags["w1"] {
		t.Fatal("the workspace closed though its merge queues could not be read")
	}
	found := false
	for _, r := range f.log.logger.Records() {
		if r.Level == "error" && r.Operation == opFinish && r.Message == "could not judge whether the workspace is quiet" {
			found = true
		}
	}
	if !found {
		t.Fatalf("no ERROR record of the failed judgment: %+v", f.log.logger.Records())
	}
}

func TestFinishJudgesTheFamilyRuleOnlyForAnOpenWorkspacesGesture(t *testing.T) {
	tests := []struct {
		name      string
		by        wsm.FinishCause
		closed    bool
		wantAsked bool
	}{
		{name: "the user's close", by: wsm.FinishByUser, wantAsked: true},
		{name: "an agent's close", by: wsm.FinishByAgent, wantAsked: true},
		{name: "a merge's close", by: wsm.FinishByMerge},
		{name: "the daemon's close", by: wsm.FinishByDaemon},
		{name: "a user's close of a closed workspace", by: wsm.FinishByUser, closed: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			ws := f.db.workspaces["w1"]
			ws.Finished = tt.closed
			f.db.workspaces["w1"] = ws

			// Act
			err := f.verbs.Finish(context.Background(), "w1", tt.by, wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert
			if err != nil {
				t.Fatalf("Close: %v", err)
			}
			if asked := slices.Contains(f.db.noOpenChildrenAsked, "w1"); asked != tt.wantAsked {
				t.Errorf("asked the family rule = %v, want %v", asked, tt.wantAsked)
			}
		})
	}
}

func TestFinishRefusesAParentWithOpenChildrenBeforeItsWrite(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.noOpenChildrenErr = errOpenChildren

	// Act
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	requireFamilyAnswer(t, f, err, errOpenChildren, opFinish)
	if len(f.db.closures["w1"]) != 0 {
		t.Fatalf("closures = %+v, want none written", f.db.closures["w1"])
	}
}

func TestFinishFailsWhenItsOpenChildrenCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.noOpenChildrenErr = errors.New("db gone")

	// Act
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err == nil || isFinishRefusal(err) || len(f.db.closures["w1"]) != 0 {
		t.Fatalf("Close = %v, closures %+v; want a hard failure with nothing written", err, f.db.closures["w1"])
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opFinish,
		Message: "could not read whether the workspace has open children"}); !ok {
		t.Errorf("no error record: %+v", f.log.logger.Records())
	}
}

func TestIsFinishRefusal(t *testing.T) {
	tests := []struct {
		name string
		err  error
		want bool
	}{
		{name: "the blocked arm", err: &Refusal{Rpc: "FinishWorkspace", Arm: "blocked"}, want: true},
		{name: "the uncommitted_changes arm", err: &Refusal{Rpc: "FinishWorkspace", Arm: ArmUncommittedChanges}, want: true},
		{name: "a family rule", err: errOpenChildren, want: true},
		{name: "a failure", err: errors.New("db gone")},
		{name: "no error"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := isFinishRefusal(tt.err)

			// Assert
			if got != tt.want {
				t.Errorf("isFinishRefusal(%v) = %v, want %v", tt.err, got, tt.want)
			}
		})
	}
}

// selfFinishing is a fixture whose workspace w1 runs turn t1.
func selfFinishing(t *testing.T) *fixture {
	t.Helper()
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	turn := wsm.TurnID("t1")
	f.running.Turn = &turn
	return f
}

func TestFinishSelfWithItsAskingTurnRunningStandsOnThatTurnAlone(t *testing.T) {
	// Arrange
	f := selfFinishing(t)

	// Act
	later, waits, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || !later || waits != nil {
		t.Fatalf("CloseSelf = %v, %+v, %v; want closes when the turn ends", later, waits, err)
	}
	request := f.db.workspaces["w1"].FinishRequest
	if f.db.closedFlags["w1"] || request == nil || request.By != wsm.FinishByAgent {
		t.Fatalf("closed %v, request %+v; want open with the agent's request standing", f.db.closedFlags["w1"], request)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want the asking turn left running", f.shim.killedTurns)
	}
	if got := f.standingFinishes.reconsidered; len(got) != 1 || got[0] != "w1" {
		t.Fatalf("reconsidered = %v, want w1 owed a judgment once registered", got)
	}
}

func TestFinishSelfWithNoTurnRunningFinishesNow(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act
	later, waits, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || later || waits != nil {
		t.Fatalf("CloseSelf = %v, %+v, %v; want closed now", later, waits, err)
	}
	if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].By != wsm.FinishByAgent {
		t.Fatalf("closures = %+v, want one by the agent", closures)
	}
}

func TestFinishSelfStandsOnEverythingButItsOwnTurn(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		check   func(t *testing.T, waits *FinishWaits)
	}{
		{name: "an open child", arrange: func(f *fixture) { f.db.noOpenChildrenErr = errOpenChildren },
			check: func(t *testing.T, waits *FinishWaits) {
				if waits.Blocked != nil || waits.Family != errOpenChildren {
					t.Fatalf("waits = %+v, want the open child alone", waits)
				}
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := selfFinishing(t)
			tt.arrange(f)

			// Act
			later, waits, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert
			if err != nil || later || waits == nil {
				t.Fatalf("CloseSelf = %v, %+v, %v; want it to stand", later, waits, err)
			}
			tt.check(t, waits)
			if f.db.workspaces["w1"].FinishRequest == nil || f.db.closedFlags["w1"] {
				t.Fatalf("request %+v, closed %v; want standing and open", f.db.workspaces["w1"].FinishRequest, f.db.closedFlags["w1"])
			}
			if blocked := f.footer.closing["w1"]; blocked == nil || !blocked.Standing {
				t.Fatalf("footer = %+v, want the standing close waiting", blocked)
			}
		})
	}
}

func TestFinishSelfFails(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(f *fixture)
		operation string
		message   string
	}{
		{name: "the request cannot be registered", arrange: func(f *fixture) { f.db.requestCloseErr = errors.New("db gone") },
			operation: opStandingFinish, message: "could not register the standing finish request"},
		{name: "the open children cannot be read", arrange: func(f *fixture) { f.db.noOpenChildrenErr = errors.New("db gone") },
			operation: opFinish, message: "could not read whether the workspace has open children"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := selfFinishing(t)
			tt.arrange(f)

			// Act
			_, _, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert
			if _, refused := AsRefusal(err); err == nil || refused {
				t.Fatalf("CloseSelf = %v, want a hard failure", err)
			}
			if f.db.closedFlags["w1"] || f.db.workspaces["w1"].FinishRequest != nil || len(f.standingFinishes.reconsidered) != 0 {
				t.Fatalf("closed %v, request %+v, reconsidered %v; want nothing changed", f.db.closedFlags["w1"], f.db.workspaces["w1"].FinishRequest, f.standingFinishes.reconsidered)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: tt.operation, Message: tt.message}); !ok {
				t.Errorf("no error record %q: %+v", tt.message, f.log.logger.Records())
			}
		})
	}
}

func TestFinishQuietlyIsRefusedByATurnInFlight(t *testing.T) {
	// Arrange
	f := selfFinishing(t)

	// Act
	err := f.verbs.(*verbs).finishQuietly(context.Background(), "w1", wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	refusal := asRefusal(t, err, "blocked")
	if refusal.Fields["turn_in_flight"] != true || len(f.shim.killedTurns) != 0 || f.db.closedFlags["w1"] {
		t.Fatalf("fields %+v, killed %+v, closed %v; want refused for the turn, which runs on", refusal.Fields, f.shim.killedTurns, f.db.closedFlags["w1"])
	}
}

func TestASelfFinishStandsOnAMergeStandingOnItsQueueWithNoFacts(t *testing.T) {
	// Arrange: a merge a pause suspended, which this daemon published no
	// facts for, still holds its queue's line.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.mergeQueues = map[wsm.RepoKey][]wsm.MergeQueueEntry{"/repo/.git": {{Workspace: "w1", State: wsm.MergeAdmitted}}}

	// Act
	_, waits, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || waits == nil || waits.Blocked == nil || waits.Blocked.Reason != "merge_queued" {
		t.Fatalf("CloseSelf = %+v, %v; want it to stand on the queued merge", waits, err)
	}
	if !strings.Contains(f.footer.closing["w1"].Detail, "on its queue") || f.db.closedFlags["w1"] {
		t.Fatalf("footer %+v, closed %v; want the standing close naming the queue, open", f.footer.closing["w1"], f.db.closedFlags["w1"])
	}
}

// refusalRecord finds the typed refusal record naming ARM, which every
// Refusal writes at info (refuseWith).
func refusalRecord(f *fixture, arm string) (dlog.Record, bool) {
	for _, r := range f.log.logger.Records() {
		if r.Operation == opRefusal && r.Context["arm"] == arm {
			return r, true
		}
	}
	return dlog.Record{}, false
}

// awaitTreeRemovals waits for every finished workspace's worktree removal F's
// verbs still run in the background (leaveTreeBehind).
func awaitTreeRemovals(f *fixture) { f.verbs.(*verbs).treeRemovals.Wait() }

// TestFinishLeavesTheTreeAsItsOutcomeSays covers a finish's success arms: a
// finish ends the session and removes the linked worktree, a delivered one
// only when it is clean and an abandoned one forced, and records the outcome
// with the footer's finish state retired.
func TestFinishLeavesTheTreeAsItsOutcomeSays(t *testing.T) {
	tests := []struct {
		name        string
		outcome     wsm.FinishOutcome
		dirty       bool
		wantClean   bool
		wantForced  bool
		wantMessage string
	}{
		{name: "delivered on a clean tree removes it cleanly", outcome: wsm.OutcomeDelivered, wantClean: true, wantMessage: "removed the worktree; its branch is kept"},
		{name: "abandoned on a clean tree removes it forced", outcome: wsm.OutcomeAbandoned, wantForced: true, wantMessage: "removed the worktree; its branch is kept"},
		{name: "abandoned on a dirty tree removes it forced", outcome: wsm.OutcomeAbandoned, dirty: true, wantForced: true, wantMessage: "removed the worktree; its branch is kept"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			f.git.dirty = tt.dirty
			f.footer.closing["w1"] = &footer.FinishBlocked{Reason: "merge_queued", Detail: "earlier refusal"}

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, tt.outcome, wsm.ChildrenHold)
			awaitTreeRemovals(f)

			// Assert.
			if err != nil {
				t.Fatalf("Finish: %v", err)
			}
			if len(f.shim.killedSession) != 1 || len(f.fleet.stopped) != 1 {
				t.Fatalf("kills %v, stops %+v; want the session ended", f.shim.killedSession, f.fleet.stopped)
			}
			if terminal := f.db.terminals["w1"]; terminal.Kind != "killed" || terminal.Detail != "FinishWorkspace" {
				t.Fatalf("terminal = %+v, want the session's end recorded by the finish", terminal)
			}
			want := []nukedWorktree{{RepoDir: filepath.Dir(ws.Dir), WorktreeDir: ws.Dir}}
			if tt.wantClean != slices.Equal(f.git.removedClean, want) || tt.wantForced != slices.Equal(f.git.removed, want) {
				t.Fatalf("removed clean %+v, removed forced %+v; want clean %v, forced %v of %+v", f.git.removedClean, f.git.removed, tt.wantClean, tt.wantForced, want)
			}
			if len(f.git.nuked) != 0 {
				t.Fatalf("nuked %+v, want the branch kept", f.git.nuked)
			}
			if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].Outcome != tt.outcome {
				t.Fatalf("finish records = %+v, want one as %s", closures, tt.outcome)
			}
			if f.footer.closing["w1"] != nil {
				t.Fatalf("footer = %+v, want the finish state retired", f.footer.closing["w1"])
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opFinish, Message: tt.wantMessage}); !ok {
				t.Fatalf("records = %+v, want %q at info", f.log.logger.Records(), tt.wantMessage)
			}
		})
	}
}

// TestFinishRemovesNoTreeItDoesNotHave covers the finishes with nothing to
// remove: a repository workspace whose tree is already gone, and a learn
// chat thread, which has none. Each still ends the session and records.
func TestFinishRemovesNoTreeItDoesNotHave(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, f *fixture) wsm.Workspace
	}{
		{name: "a repository workspace whose tree is gone", arrange: func(t *testing.T, f *fixture) wsm.Workspace {
			ws := f.workspace("w1", t.TempDir())
			if err := os.RemoveAll(ws.Dir); err != nil {
				t.Fatal(err)
			}
			return ws
		}},
		{name: "a learn chat thread", arrange: func(t *testing.T, f *fixture) wsm.Workspace {
			ws := wsm.Workspace{ID: "w1", Kind: wsm.WorkspaceKindThread, Dir: t.TempDir(), Name: "why"}
			f.db.with(ws)
			return ws
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.git.dirty = true // never asked: a delivered finish of no tree has nothing uncommitted.
			ws := tt.arrange(t, f)

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)
			awaitTreeRemovals(f)

			// Assert.
			if err != nil {
				t.Fatalf("Finish: %v", err)
			}
			if len(f.git.removed) != 0 || len(f.git.removedClean) != 0 || len(f.git.nuked) != 0 || len(f.threads.deleted) != 0 {
				t.Fatalf("removed %+v, removed clean %+v, nuked %+v, threads deleted %v; want nothing removed", f.git.removed, f.git.removedClean, f.git.nuked, f.threads.deleted)
			}
			if ws.Kind == wsm.WorkspaceKindThread {
				if _, err := os.Stat(ws.Dir); err != nil {
					t.Fatalf("the thread's directory went: %v", err)
				}
			}
			if len(f.fleet.stopped) != 1 || len(f.db.closures["w1"]) != 1 {
				t.Fatalf("stops %+v, finish records %+v; want the session ended and the finish recorded", f.fleet.stopped, f.db.closures["w1"])
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelDebug, Operation: opFinish, Message: "no worktree to remove"}); !ok {
				t.Fatalf("records = %+v, want the absent tree recorded at debug", f.log.logger.Records())
			}
		})
	}
}

// TestFinishRefusesBeforeAnythingEnds covers every refusal a finish answers
// before its session is ended: nothing is ended, removed or recorded.
func TestFinishRefusesBeforeAnythingEnds(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		arm     string
		footer  string
	}{
		{name: "a delivered finish of a dirty tree", arrange: func(f *fixture) { f.git.dirty = true }, arm: ArmUncommittedChanges},
		{name: "a blocked finish", arrange: func(f *fixture) {
			f.running.LiveWork = sessionwatcher.LiveWorkSet{Agents: []*conversationv1.AgentId{{Value: "agent-1"}}}
		}, arm: "blocked", footer: "live_work"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert.
			refusal := asRefusal(t, err, tt.arm)
			if tt.arm == ArmUncommittedChanges {
				if refusal.Fields["dir"] != ws.Dir || refusal.Fields["detail"] == "" {
					t.Fatalf("refusal fields = %+v, want the worktree and the account", refusal.Fields)
				}
				if _, ok := refusalRecord(f, tt.arm); !ok {
					t.Fatalf("records = %+v, want the refusal recorded", f.log.logger.Records())
				}
			}
			if tt.footer != "" && (f.footer.closing["w1"] == nil || f.footer.closing["w1"].Reason != tt.footer) {
				t.Fatalf("footer = %+v, want %s drawn", f.footer.closing["w1"], tt.footer)
			}
			if len(f.shim.killedSession) != 0 || len(f.fleet.stopped) != 0 {
				t.Fatalf("kills %v, stops %+v; want the session left running", f.shim.killedSession, f.fleet.stopped)
			}
			if len(f.git.removed) != 0 || len(f.git.removedClean) != 0 || len(f.db.closures["w1"]) != 0 {
				t.Fatalf("removed %+v, removed clean %+v, finish records %+v; want nothing removed or recorded", f.git.removed, f.git.removedClean, f.db.closures["w1"])
			}
		})
	}
}

// TestFinishThatCannotJudgeItsTreeChangesNothing covers the failures read
// before the session is ended: each is returned and recorded, and leaves the
// session running and the workspace open with no finish record.
func TestFinishThatCannotJudgeItsTreeChangesNothing(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(f *fixture)
		wantRecord string
	}{
		{name: "the tree's cleanliness cannot be read", arrange: func(f *fixture) { f.git.isCleanErr = errors.New("git status failed") },
			wantRecord: "could not tell whether the worktree is clean; nothing was changed"},
		{name: "the repository cannot be resolved", arrange: func(f *fixture) { f.db.repositories = nil },
			wantRecord: "could not resolve the repository to remove the worktree from; nothing was changed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert.
			if err == nil {
				t.Fatal("Finish = nil, want the failure")
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opFinish, Message: tt.wantRecord}); !ok {
				t.Fatalf("records = %+v, want %q at error", f.log.logger.Records(), tt.wantRecord)
			}
			if len(f.fleet.stopped) != 0 || f.db.closedFlags["w1"] || len(f.db.closures["w1"]) != 0 || len(f.sidebar.registries) != 0 {
				t.Fatalf("stops %+v, finished %v, records %+v, republishes %d; want nothing changed", f.fleet.stopped, f.db.closedFlags["w1"], f.db.closures["w1"], len(f.sidebar.registries))
			}
		})
	}
}

// TestFinishAnswersBeforeItsWorktreeIsRemoved covers the order a finish keeps:
// it is recorded, published and answered while the worktree's removal still
// runs, and the workspace's directory gate is held until that removal ends.
func TestFinishAnswersBeforeItsWorktreeIsRemoved(t *testing.T) {
	for _, outcome := range []wsm.FinishOutcome{wsm.OutcomeDelivered, wsm.OutcomeAbandoned} {
		t.Run(outcome.String(), func(t *testing.T) {
			// Arrange: the removal is held until the test lets it go.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			finishRemoval := make(chan struct{})
			f.git.onRemove = func() { <-finishRemoval }
			gate := f.verbs.(*verbs).dirGates.For("w1")

			// Act: Finish returns although the removal cannot end yet.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, outcome, wsm.ChildrenHold)

			// Assert.
			if err != nil {
				t.Errorf("Finish: %v", err)
			}
			if len(f.db.closures["w1"]) != 1 || len(f.sidebar.registries) == 0 {
				t.Errorf("finish records %+v, republishes %d; want the finish recorded and published", f.db.closures["w1"], len(f.sidebar.registries))
			}
			if gate.TryLock() {
				gate.Unlock()
				t.Error("the directory gate is free while the worktree is being removed")
			}
			close(finishRemoval)
			awaitTreeRemovals(f)
			if removed := len(f.git.removed) + len(f.git.removedClean); removed != 1 {
				t.Errorf("removals = %d, want the worktree removed once", removed)
			}
			if !gate.TryLock() {
				t.Fatal("the directory gate is still held after the removal ended")
			}
			gate.Unlock()
		})
	}
}

// TestFinishStandsWhenItsWorktreeCannotBeRemoved covers a removal that fails
// after the finish was answered: the workspace stays finished, the failure is
// recorded at ERROR with its evidence, and the directory gate is given back.
func TestFinishStandsWhenItsWorktreeCannotBeRemoved(t *testing.T) {
	tests := []struct {
		name    string
		outcome wsm.FinishOutcome
		arrange func(f *fixture, err error)
	}{
		{name: "a delivered finish", outcome: wsm.OutcomeDelivered, arrange: func(f *fixture, err error) { f.git.removeCleanErr = err }},
		{name: "an abandoned finish", outcome: wsm.OutcomeAbandoned, arrange: func(f *fixture, err error) { f.git.removeErr = err }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			tt.arrange(f, errors.New("fatal: the tree is locked"))

			// Act.
			err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, tt.outcome, wsm.ChildrenHold)
			awaitTreeRemovals(f)

			// Assert.
			if err != nil || len(f.db.closures["w1"]) != 1 {
				t.Fatalf("Finish = %v, finish records %+v; want the finish to stand", err, f.db.closures["w1"])
			}
			r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opFinish, Message: "could not remove the finished workspace's worktree; it stays on disk until the workspace is purged"})
			if !ok || r.Context["dir"] != ws.Dir || r.Context["cause"] != "fatal: the tree is locked" {
				t.Fatalf("record = %+v (%v), want the failure at error with the worktree and git's account", r, ok)
			}
			gate := f.verbs.(*verbs).dirGates.For("w1")
			if !gate.TryLock() {
				t.Fatal("the directory gate is still held after the removal failed")
			}
			gate.Unlock()
		})
	}
}

// TestFinishThatCannotBeRecordedKeepsItsWorktree covers a store that refuses
// the finish: the failure is returned and recorded, the worktree is kept, and
// the directory gate is given back.
func TestFinishThatCannotBeRecordedKeepsItsWorktree(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.setClosedErr = errors.New("store down")

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)
	awaitTreeRemovals(f)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "store down") {
		t.Fatalf("Finish = %v, want the store's failure", err)
	}
	if len(f.git.removed) != 0 {
		t.Fatalf("removed %+v, want the worktree of a workspace still open kept", f.git.removed)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opFinish, Message: "could not record the finish; the session is ended, and the workspace stays open with its worktree"}); !ok {
		t.Fatalf("records = %+v, want the failure at error", f.log.logger.Records())
	}
	gate := f.verbs.(*verbs).dirGates.For("w1")
	if !gate.TryLock() {
		t.Fatal("the directory gate is still held after the finish failed")
	}
	gate.Unlock()
}

// TestFinishRemovesOneWorktreeOfARepositoryAtATime covers two finishes of one
// repository's workspaces: the second is answered at once, and its removal
// waits for the first's.
func TestFinishRemovesOneWorktreeOfARepositoryAtATime(t *testing.T) {
	// Arrange: two worktrees side by side, so they share a repository, with
	// the test holding the repository's removals. The turn is taken under the
	// registered directory, whose symlinks are resolved, as production's is.
	f := newFixture(t)
	parent, repo := t.TempDir(), ""
	for _, id := range []ids.WorkspaceID{"w1", "w2"} {
		dir := filepath.Join(parent, string(id))
		if err := os.Mkdir(dir, 0o755); err != nil {
			t.Fatal(err)
		}
		repo = filepath.Dir(f.workspace(id, dir).Dir)
	}
	var running atomic.Int32
	var overlapped atomic.Bool
	f.git.onRemove = func() {
		if running.Add(1) > 1 {
			overlapped.Store(true)
		}
	}
	f.git.afterRemove = func() { running.Add(-1) }
	release := f.verbs.(*verbs).repoTreeRemovals.Lock(repo)

	// Act: both finishes are answered while no removal may run.
	first := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)
	second := f.verbs.Finish(context.Background(), "w2", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)
	began := running.Load()
	release()
	awaitTreeRemovals(f)

	// Assert.
	if first != nil || second != nil || began != 0 {
		t.Fatalf("finishes = %v, %v with %d removals begun; want both answered and none begun", first, second, began)
	}
	if overlapped.Load() || len(f.git.removed) != 2 {
		t.Fatalf("overlapped %v, removed %+v; want both removed, one at a time", overlapped.Load(), f.git.removed)
	}
}

// TestAReopenWaitsForAFinishStillRemovingTheWorktree covers the two ways a
// finished workspace is reopened while its finish's removal still runs: each
// returns only once the removal has ended.
func TestAReopenWaitsForAFinishStillRemovingTheWorktree(t *testing.T) {
	tests := []struct {
		name   string
		reopen func(f *fixture, dir string) error
	}{
		{name: "an open", reopen: func(f *fixture, _ string) error {
			return f.verbs.Open(context.Background(), "w1", nil)
		}},
		{name: "a registration of its directory", reopen: func(f *fixture, dir string) error {
			_, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := f.workspace("w1", worktreeDir(t))
			finishRemoval := make(chan struct{})
			f.git.onRemove = func() { <-finishRemoval }
			if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold); err != nil {
				t.Fatalf("Finish: %v", err)
			}
			type outcome struct {
				removed int
				err     error
			}
			reopened := make(chan outcome, 1)

			// Act.
			go func() {
				err := tt.reopen(f, ws.Dir)
				reopened <- outcome{len(f.git.removed), err}
			}()
			close(finishRemoval)
			got := <-reopened
			awaitTreeRemovals(f)

			// Assert.
			if got.err != nil || got.removed != 1 {
				t.Fatalf("reopen = %v with %d removals ended, want it to wait for the finish's one removal", got.err, got.removed)
			}
			if f.db.workspaces["w1"].Finished {
				t.Fatal("the workspace is still finished after its reopen")
			}
		})
	}
}

func TestFinishFailsWhenTheTreeCannotBeStatted(t *testing.T) {
	// Arrange: the workspace's directory sits under a file, so stat answers
	// ENOTDIR, which is neither present nor absent.
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	file := filepath.Join(ws.Dir, "file")
	if err := os.WriteFile(file, []byte("x"), 0o644); err != nil {
		t.Fatal(err)
	}
	ws.Dir = filepath.Join(file, "tree")
	f.db.with(ws)

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "stat the worktree") {
		t.Fatalf("Finish = %v, want the stat's failure", err)
	}
	if len(f.fleet.stopped) != 0 || len(f.db.closures["w1"]) != 0 {
		t.Fatalf("stops %+v, records %+v; want nothing changed", f.fleet.stopped, f.db.closures["w1"])
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opFinish, Message: "could not tell whether the worktree is present; nothing was changed"}); !ok {
		t.Fatalf("records = %+v, want the failure at error", f.log.logger.Records())
	}
}

func TestFinishPanicsOnALandedOutcome(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	defer func() {
		// Assert: a landing finishes with its merge, never here.
		if recover() == nil {
			t.Fatal("Finish as landed did not panic")
		}
	}()

	// Act.
	_ = f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeLanded, wsm.ChildrenHold)
}

func TestFinishSelfAndFinishStandingRefuseADeliveredFinishOfADirtyTree(t *testing.T) {
	tests := []struct {
		name   string
		finish func(f *fixture) error
	}{
		{name: "the agent's own finish", finish: func(f *fixture) error {
			_, _, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)
			return err
		}},
		{name: "a standing finish", finish: func(f *fixture) error {
			_, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a held prompt would make it stand, but uncommitted
			// changes never clear on their own, so they never stand.
			f := selfFinishing(t)
			f.git.dirty = true
			f.merge.facts["w1"] = footer.MergeFacts{State: "queued"}

			// Act.
			err := tt.finish(f)

			// Assert.
			asRefusal(t, err, ArmUncommittedChanges)
			if f.db.workspaces["w1"].FinishRequest != nil || len(f.standingFinishes.reconsidered) != 0 || f.db.closedFlags["w1"] {
				t.Fatalf("request %+v, reconsidered %v, finished %v; want nothing standing", f.db.workspaces["w1"].FinishRequest, f.standingFinishes.reconsidered, f.db.closedFlags["w1"])
			}
			if len(f.shim.killedTurns) != 0 || len(f.fleet.stopped) != 0 {
				t.Fatalf("killed turns %+v, stops %+v; want nothing ended", f.shim.killedTurns, f.fleet.stopped)
			}
		})
	}
}

func TestFinishSelfAndFinishStandingAbandonADirtyTree(t *testing.T) {
	tests := []struct {
		name   string
		finish func(f *fixture) error
	}{
		{name: "the agent's own finish", finish: func(f *fixture) error {
			_, _, err := f.verbs.FinishSelf(context.Background(), "w1", wsm.OutcomeAbandoned, wsm.ChildrenHold)
			return err
		}},
		{name: "a standing finish", finish: func(f *fixture) error {
			_, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.git.dirty = true

			// Act.
			err := tt.finish(f)
			awaitTreeRemovals(f)

			// Assert.
			if err != nil {
				t.Fatalf("finish: %v", err)
			}
			if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].Outcome != wsm.OutcomeAbandoned || len(f.git.removed) != 1 {
				t.Fatalf("records %+v, removed %+v; want one abandoned finish with the tree removed forced", closures, f.git.removed)
			}
		})
	}
}

func TestFinishSelfStandsWithTheOutcomeItAsked(t *testing.T) {
	for _, outcome := range []wsm.FinishOutcome{wsm.OutcomeDelivered, wsm.OutcomeAbandoned} {
		t.Run(string(outcome), func(t *testing.T) {
			// Arrange.
			f := selfFinishing(t)

			// Act.
			later, _, err := f.verbs.FinishSelf(context.Background(), "w1", outcome, wsm.ChildrenHold)

			// Assert.
			request := f.db.workspaces["w1"].FinishRequest
			if err != nil || !later || request == nil || request.Outcome != outcome {
				t.Fatalf("FinishSelf = %v, %v, request %+v; want it to stand as %s", later, err, request, outcome)
			}
		})
	}
}

func TestFinishDropsTheWorkspacesWaitingPromptsUnderItsLease(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	leaseHeldAtTheDrop := false
	f.queue.onWaitDrop = func() { leaseHeldAtTheDrop = f.db.lease != nil }

	// Act.
	if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold); err != nil {
		t.Fatalf("Finish: %v", err)
	}

	// Assert: the waits were dropped once, with the finish's lease standing.
	if !slices.Equal(f.queue.waitDrops, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("wait drops = %v, want [w1]", f.queue.waitDrops)
	}
	if !leaseHeldAtTheDrop {
		t.Fatal("the waits were dropped without the finish's lease held, so a notice could wait beside the drop")
	}
}

func TestAFinishWhoseWaitingPromptsCannotBeDroppedFinishesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.queue.waitDropErr = errors.New("store gone")

	// Act.
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert: the finish fails, the lease is given back, and the workspace stays open.
	if err == nil || !strings.Contains(err.Error(), "store gone") {
		t.Fatalf("Finish = %v, want the drop's failure", err)
	}
	if f.db.closedFlags["w1"] {
		t.Fatal("the workspace was finished despite the drop failing")
	}
	if f.db.lease != nil || len(f.db.leaseReleases) != 1 {
		t.Fatalf("lease = %+v, releases = %v; want the finish's lease given back", f.db.lease, f.db.leaseReleases)
	}
}

func TestFinishUnderDeparentWritesTheDeparentingFinish(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenDeparent)

	// Assert
	if err != nil {
		t.Fatalf("Finish: %v", err)
	}
	if len(f.db.deparentingFinishes) != 1 || f.db.deparentingFinishes[0].Outcome != wsm.OutcomeAbandoned {
		t.Fatalf("de-parenting finishes = %+v, want the one abandoned finish", f.db.deparentingFinishes)
	}
	if !f.db.closedFlags["w1"] {
		t.Fatal("Finish did not record the workspace as finished")
	}
}

func TestFinishUnderHoldWritesThePlainFinish(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)

	// Assert
	if err != nil {
		t.Fatalf("Finish: %v", err)
	}
	if len(f.db.deparentingFinishes) != 0 || len(f.db.closures["w1"]) != 1 {
		t.Fatalf("de-parenting finishes %+v, closures %+v; want one plain finish", f.db.deparentingFinishes, f.db.closures["w1"])
	}
}

func TestFinishJudgesTheFamilyUnderTheAskedPolicy(t *testing.T) {
	for _, policy := range []wsm.ChildrenPolicy{wsm.ChildrenHold, wsm.ChildrenDeparent} {
		t.Run(policy.String(), func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())

			// Act
			if err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, policy); err != nil {
				t.Fatalf("Finish: %v", err)
			}

			// Assert
			if len(f.db.familyFinishPolicies) == 0 || slices.ContainsFunc(f.db.familyFinishPolicies, func(p wsm.ChildrenPolicy) bool { return p != policy }) {
				t.Fatalf("family judged under %v, want %s every time", f.db.familyFinishPolicies, policy)
			}
		})
	}
}

func TestFinishUnderDeparentRefusedByAStandingLanderMergeWritesNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.noOpenChildrenErr = &wsm.HasOpenChildrenError{Parent: wsm.FamilyRef{ID: "w1"}, LandingInto: []wsm.FamilyRef{{ID: "w2", Name: "lander"}}}

	// Act
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenDeparent)

	// Assert
	if !wsm.IsFamilyRefusal(err) {
		t.Fatalf("Finish = %v, want the family refusal", err)
	}
	if f.db.closedFlags["w1"] || len(f.db.deparentingFinishes) != 0 {
		t.Fatalf("closed %v, de-parenting finishes %+v; want nothing written", f.db.closedFlags["w1"], f.db.deparentingFinishes)
	}
}
