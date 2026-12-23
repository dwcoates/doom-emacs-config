package rollout

import (
	"context"
	"errors"
	"fmt"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// TestARestartOverASuspendedMergesLeaseRelaunches pins the 2026-10-08 fix: a
// RestartWorkspace whose workspace's merge holds the lease (the verb suspended
// the merge first) relaunches without a hold of its own.
func TestARestartOverASuspendedMergesLeaseRelaunches(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws, _ := h.workspace(t)
	if _, err := h.db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyHold); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act.
	err := runRelaunch(t, h, ws, ReasonRestartVerb)

	// Assert.
	if err != nil {
		t.Fatalf("bounce = %v, want the relaunch to run under the merge's lease", err)
	}
	if len(h.fleet.resumes) != 1 {
		t.Fatalf("resumes = %v, want the session resumed once", h.fleet.resumes)
	}
}

// TestARestartOverAMergesLeaseLeavesTheLeaseToTheMerge pins the lease's
// owner: the restart releases nothing it did not take.
func TestARestartOverAMergesLeaseLeavesTheLeaseToTheMerge(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws, _ := h.workspace(t)
	if _, err := h.db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyHold); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act.
	_ = runRelaunch(t, h, ws, ReasonRestartVerb)

	// Assert.
	lease, held, err := h.db.Lease(context.Background(), ws)
	if err != nil || !held || lease.Holder != wsm.HolderMerge {
		t.Fatalf("lease = %+v held %v (%v), want the merge's lease still standing", lease, held, err)
	}
}

// TestAStaleBuildBounceOverAMergesLeaseIsDeferred pins the scope: only the
// restart verb suspends the merge first, so a stale-build bounce never
// replaces a shim a merge drives. It gives itself back unperformed, before
// any prelaunch, and the registry reruns it once the merge releases the lease
// (owner ruling 2026-10-12: a graceful restart that fails to restart a
// session is a defect; before this it failed at ERROR and was never retried).
//
// A stale skill set waits the same way: it, too, owes the session only a
// fresher process, and nothing is waiting on it.
func TestAStaleBuildBounceOverAMergesLeaseIsDeferred(t *testing.T) {
	for _, reason := range []RelaunchReason{ReasonBuildStale, ReasonSkillsChanged} {
		t.Run(string(reason), func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ws, _ := h.workspace(t)
			if _, err := h.db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyHold); err != nil {
				t.Fatalf("AcquireLease: %v", err)
			}

			// Act.
			err := h.c.shimBounce(reason, false, nil)(context.Background(), ws)

			// Assert.
			if !errors.Is(err, bounce.ErrDeferredBehindLease) {
				t.Fatalf("bounce = %v, want it deferred behind the merge's lease", err)
			}
			if len(h.fleet.resumes) != 0 {
				t.Fatalf("resumes = %v, want nothing replaced under the merge", h.fleet.resumes)
			}
		})
	}
}

// TestABounceWhoseRestartHoldAMergeTookFirstIsDeferred pins the race of
// 2026-11-18 13:46:37: the lease read before the prelaunch found none, a
// merge's admission took the lease during the prelaunch, and the restart
// hold's take lost to it. The take is the arbiter, so the bounce is given
// back behind the merge's lease, never failed.
func TestABounceWhoseRestartHoldAMergeTookFirstIsDeferred(t *testing.T) {
	tests := []struct {
		name         string
		reason       RelaunchReason
		force        bool
		wantDeferred bool
	}{
		{name: "a stale skill set waits for the merge", reason: ReasonSkillsChanged, wantDeferred: true},
		{name: "a stale build waits for the merge", reason: ReasonBuildStale, wantDeferred: true},
		{name: "a forced bounce is not deferred", reason: ReasonSkillsChanged, force: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ws, _ := h.workspace(t)
			h.fleet.onPrelaunch = func(ids.WorkspaceID) {
				if _, err := h.db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyHold); err != nil {
					t.Errorf("AcquireLease: %v", err)
				}
			}

			// Act.
			err := h.c.shimBounce(tt.reason, tt.force, nil)(context.Background(), ws)

			// Assert.
			if errors.Is(err, bounce.ErrDeferredBehindLease) != tt.wantDeferred {
				t.Fatalf("bounce = %v, want deferred behind the merge's lease %v", err, tt.wantDeferred)
			}
			if tt.wantDeferred && len(h.fleet.resumes) != 0 {
				t.Fatalf("resumes = %v, want nothing replaced under the merge", h.fleet.resumes)
			}
		})
	}
}

// TestABounceWhoseRestartHoldAHibernateTookFirstIsDeferred pins the race of
// 2026-11-25 14:27:28 (plain-lead-names-3): an idle park's hibernate took
// the lease during the prelaunch, and the restart hold's take lost to it. A
// park is brief and its release takes the bounce, so every bounce, forced or
// not, is given back behind it with its prelaunch retired, recorded at INFO
// and never at ERROR.
func TestABounceWhoseRestartHoldAHibernateTookFirstIsDeferred(t *testing.T) {
	tests := []struct {
		name   string
		reason RelaunchReason
		force  bool
	}{
		{name: "a stale skill set waits for the park", reason: ReasonSkillsChanged},
		{name: "a stale build waits for the park", reason: ReasonBuildStale},
		{name: "the restart verb waits for the park", reason: ReasonRestartVerb},
		{name: "a forced bounce waits for the park", reason: ReasonSkillsChanged, force: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ws, _ := h.workspace(t)
			h.fleet.onPrelaunch = func(ids.WorkspaceID) {
				if _, err := h.db.AcquireLease(context.Background(), ws, wsm.HolderHibernate, wsm.PolicyHold); err != nil {
					t.Errorf("AcquireLease: %v", err)
				}
			}

			// Act.
			err := h.c.shimBounce(tt.reason, tt.force, nil)(context.Background(), ws)

			// Assert.
			if !errors.Is(err, bounce.ErrDeferredBehindLease) {
				t.Fatalf("bounce = %v, want it deferred behind the hibernate's lease", err)
			}
			if len(h.fleet.resumes) != 0 {
				t.Fatalf("resumes = %v, want nothing replaced under the park", h.fleet.resumes)
			}
			relaunch := records(h.log, opRelaunch)
			if len(levelRecords(relaunch, "error")) != 0 {
				t.Fatalf("relaunch records = %v, want no ERROR", relaunch)
			}
			deferred := false
			for _, r := range levelRecords(relaunch, "info") {
				if r.Context["held_by"] == "hibernate" {
					deferred = true
				}
			}
			if !deferred {
				t.Fatalf("relaunch records = %v, want the deferral stated at INFO naming the hibernate", relaunch)
			}
		})
	}
}

// TestDeferredBehindLeaseNamesWhichHoldersDeferWhichBounces pins the
// classification every take failure goes through.
func TestDeferredBehindLeaseNamesWhichHoldersDeferWhichBounces(t *testing.T) {
	held := func(holder wsm.LeaseHolder) error {
		return fmt.Errorf("take: %w", &wsm.LeaseHeldError{Workspace: "ws-1", Lease: "lease-1", Holder: holder, Policy: wsm.PolicyHold})
	}
	tests := []struct {
		name       string
		reason     RelaunchReason
		force      bool
		err        error
		wantHolder wsm.LeaseHolder
		wantDefer  bool
	}{
		{name: "a merge defers a stale build", reason: ReasonBuildStale, err: held(wsm.HolderMerge), wantHolder: wsm.HolderMerge, wantDefer: true},
		{name: "a merge does not defer a forced stale build", reason: ReasonBuildStale, force: true, err: held(wsm.HolderMerge), wantHolder: wsm.HolderMerge},
		{name: "a merge does not defer the query's death", reason: ReasonQueryDied, err: held(wsm.HolderMerge), wantHolder: wsm.HolderMerge},
		{name: "a hibernate defers the query's death", reason: ReasonQueryDied, err: held(wsm.HolderHibernate), wantHolder: wsm.HolderHibernate, wantDefer: true},
		{name: "a hibernate defers a forced bounce", reason: ReasonRestartVerb, force: true, err: held(wsm.HolderHibernate), wantHolder: wsm.HolderHibernate, wantDefer: true},
		{name: "a finish defers a stale build", reason: ReasonBuildStale, err: held(wsm.HolderFinish), wantHolder: wsm.HolderFinish, wantDefer: true},
		{name: "a finish defers a forced bounce", reason: ReasonRestartVerb, force: true, err: held(wsm.HolderFinish), wantHolder: wsm.HolderFinish, wantDefer: true},
		{name: "a drain does not defer", reason: ReasonBuildStale, err: held(wsm.HolderDrain), wantHolder: wsm.HolderDrain},
		{name: "another restart does not defer", reason: ReasonBuildStale, err: held(wsm.HolderRestart), wantHolder: wsm.HolderRestart},
		{name: "a failure that is no lease refusal does not defer", reason: ReasonBuildStale, err: errors.New("the store is down")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			holder, deferred := deferredBehindLease(tt.reason, tt.force, tt.err)

			// Assert.
			if deferred != tt.wantDefer || (tt.wantDefer && holder != tt.wantHolder) {
				t.Fatalf("deferredBehindLease = %v, %v, want %v, %v", holder, deferred, tt.wantHolder, tt.wantDefer)
			}
		})
	}
}

func TestOnlyTheReplacementsNothingWaitsOnWaitBehindAMerge(t *testing.T) {
	tests := []struct {
		reason RelaunchReason
		waits  bool
	}{
		{ReasonBuildStale, true},
		{ReasonSkillsChanged, true},
		{ReasonRestartVerb, false},
		{ReasonQueryDied, false},
		{ReasonShimLogCeiling, false},
		{ReasonHandoverTransfer, false},
	}
	for _, tc := range tests {
		t.Run(string(tc.reason), func(t *testing.T) {
			// Act
			got := tc.reason.waitsBehindAMerge()

			// Assert
			if got != tc.waits {
				t.Fatalf("waitsBehindAMerge = %v, want %v", got, tc.waits)
			}
		})
	}
}

// TestAFailedStaleBuildBounceLeavesItsBuildToBeBouncedAgain pins the stamp: a
// bounce that failed replaced nothing, so the same build is bounced again at
// its next judgement rather than called already bounced.
func TestAFailedStaleBuildBounceLeavesItsBuildToBeBouncedAgain(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws, _ := h.workspace(t)
	if got := h.c.claimStaleBounce(ws, "old-build"); got != staleBounceClaimed {
		t.Fatalf("first claim = %v, want claimed", got)
	}

	// Act.
	h.c.settleStaleBounce(ws, errors.New("the bounce failed"))

	// Assert.
	if got := h.c.claimStaleBounce(ws, "old-build"); got != staleBounceClaimed {
		t.Fatalf("claim after a failed bounce = %v, want the build claimed again", got)
	}
}

// A shim's own refusal is a deferral behind its WORK, never behind a lease: a
// lease change must not re-judge it (promptqueue edgeSet).
func TestAStandDownRefusalIsNeverADeferralBehindALease(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "refused as live", err: ErrStandDownLive},
		{name: "refused as live, carrying the shim's statement", err: &StandDownLiveError{Workspace: "ws-1", Live: &conversationv1.SessionLive{}}},
		{name: "unanswered", err: ErrStandDownUnanswered},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			behindLease := errors.Is(tc.err, bounce.ErrDeferredBehindLease)

			// Assert
			if behindLease || !errors.Is(tc.err, bounce.ErrDeferred) {
				t.Fatalf("%v: behind a lease = %v, want a deferral behind work only", tc.err, behindLease)
			}
		})
	}
}

// A WORKSPACE FINISHED DURING ITS BOUNCE ends the bounce unregistered too: the
// store refuses the restart hold on a finished workspace, so the take decides
// it after the record was read open, the prelaunch is stopped, and nothing is
// recorded at ERROR (2026-12-14 22:27:28, landed-record-gone-compaction).
func TestABounceWhoseWorkspaceFinishedBeforeItsHoldEndsUnregistered(t *testing.T) {
	// Arrange: a linked worktree's workspace, since a repository's lead is never finished.
	h := newHarness(t)
	ws, _ := h.linkedWorkspace(t)
	h.fleet.onPrelaunch = func(ids.WorkspaceID) {
		if err := h.db.MarkFinished(context.Background(), ws, wsm.Finish{At: time.Now(), By: wsm.FinishByAgent, Outcome: wsm.OutcomeAbandoned}); err != nil {
			t.Errorf("MarkFinished: %v", err)
		}
	}

	// Act.
	err := h.c.shimBounce(ReasonBuildStale, false, nil)(context.Background(), ws)

	// Assert.
	if bounce.OutcomeOf(err) != bounce.OutcomeUnregistered {
		t.Fatalf("bounce = %v, want it unregistered", err)
	}
	if len(h.fleet.resumes) != 0 {
		t.Fatalf("resumes = %v, want nothing replaced", h.fleet.resumes)
	}
	if _, held, _ := h.db.Lease(context.Background(), ws); held {
		t.Fatal("a restart hold was taken on the finished workspace")
	}
	relaunch := records(h.log, opRelaunch)
	if len(levelRecords(relaunch, "error")) != 0 {
		t.Fatalf("relaunch records = %v, want no ERROR", relaunch)
	}
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRelaunch,
		Message: "the workspace finished before the restart hold; a closed workspace's session is never brought back, so the bounce is dropped"}); !ok {
		t.Fatalf("relaunch records = %v, want the finished workspace stated at INFO", relaunch)
	}
}

// A WORKSPACE FORGOTTEN DURING ITS BOUNCE ends the bounce unregistered:
// nothing is left to replace, the prelaunch is stopped, and nothing is
// recorded at ERROR (2026-11-20 e2e QueryEofEndsTheTurnAsQueryDied).
func TestABounceWhoseWorkspaceIsForgottenEndsUnregistered(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws, _ := h.workspace(t)
	h.fleet.onPrelaunch = func(ids.WorkspaceID) {
		if _, err := h.db.Forget(context.Background(), ws); err != nil {
			t.Errorf("Forget: %v", err)
		}
	}

	// Act.
	err := h.c.shimBounce(ReasonSkillsChanged, false, nil)(context.Background(), ws)

	// Assert.
	if bounce.OutcomeOf(err) != bounce.OutcomeUnregistered {
		t.Fatalf("bounce = %v, want it unregistered", err)
	}
	if len(h.fleet.resumes) != 0 {
		t.Fatalf("resumes = %v, want nothing replaced", h.fleet.resumes)
	}
	relaunch := records(h.log, opRelaunch)
	if len(levelRecords(relaunch, "error")) != 0 || len(levelRecords(relaunch, "info")) == 0 {
		t.Fatalf("relaunch records = %v, want the forgotten workspace stated at INFO and no ERROR", relaunch)
	}
}
