package boot

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/sessionlock"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/shimsocket"
	"zettel/daemon/internal/wsm"
)

// TestAdoptsASurvivingShimRatherThanRespawningIt pins the adoption path: a held
// workspace lock means a shim outlived the last daemon, and the sequence dials
// it instead of starting a second process against the same transcript.
func TestAdoptsASurvivingShimRatherThanRespawningIt(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if got := h.supervisor.calls(); len(got) != 1 || got[0] != ws.ID {
		t.Fatalf("Adopt calls = %v, want exactly %v", got, ws.ID)
	}
	if len(report.Adopted) != 1 || report.Adopted[0] != ws.ID {
		t.Fatalf("report.Adopted = %v, want [%v]", report.Adopted, ws.ID)
	}
}

// AN ADOPTION IS A HEALTHY ATTACH, and the boot fires its recovery edge AFTER
// the manifest is reconciled. The reconcile never records a bounce_unknown
// for a workspace this boot adopted, so the one this closes is one standing
// from before -- an earlier boot's survivor it could not adopt -- which stood
// for over 30 minutes on 2026-09-27. A workspace this boot did NOT adopt keeps
// its bounce_unknown standing.
func TestTheBootClosesAnAdoptedWorkspacesUndeterminedBounce(t *testing.T) {
	tests := []struct {
		name string
		lock sessionlock.State
		// unreachable makes the survivor's adoption overrun its bound, so a
		// held lock is left unadopted.
		unreachable bool
		closes      bool
	}{
		{"an adopted workspace attached healthy", sessionlock.StateHeld, false, true},
		{"a client-less workspace has not attached yet", sessionlock.StateFree, false, false},
		{"a held survivor this boot could not adopt has not attached", sessionlock.StateHeld, true, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, func(deps *Deps, h *harness) {
				if tt.unreachable {
					deps.AdoptBound = 20 * time.Millisecond
					h.supervisor.hang = true
				}
			})
			ws := h.register(t, t.TempDir(), tt.lock)
			workspace := ws.ID
			h.rollout.onReconcile = func() {
				if _, err := h.db.OpenFault(context.Background(), wsm.Fault{
					Workspace: &workspace, Kind: health.KindBounceUnknown,
				}); err != nil {
					t.Errorf("OpenFault: %v", err)
				}
			}

			// Act.
			if _, err := h.seq.Run(context.Background()); err != nil {
				t.Fatalf("Run: %v", err)
			}
			open, err := h.db.OpenFaults(context.Background(), wsm.FaultScope{Workspace: &workspace, Kind: health.KindBounceUnknown})

			// Assert.
			if err != nil {
				t.Fatalf("OpenFaults: %v", err)
			}
			if closed := len(open) == 0; closed != tt.closes {
				t.Fatalf("bounce_unknown closed = %v, want %v", closed, tt.closes)
			}
		})
	}
}

// TestAnAdoptedClientIsInstalled pins that an adoption reaches the session
// fleet: a client nothing installed would leave the daemon believing it serves
// a workspace it cannot reach.
func TestAnAdoptedClientIsInstalled(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if len(h.installed) != 1 || h.installed[0] != ws.ID {
		t.Fatalf("installed = %v, want [%v]", h.installed, ws.ID)
	}
}

// An adopted survivor holding its session is stated to hold it, so the
// fleet delivers prompts to it rather than holding them for a reconnect.
func TestAnAdoptedSurvivorIsStatedToHoldItsSession(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if len(h.sessionsAdopted) != 1 || h.sessionsAdopted[0] != ws.ID {
		t.Fatalf("sessions adopted = %v, want [%v]", h.sessionsAdopted, ws.ID)
	}
}

// An adopted session is a session up: once the holds are restored, the prompts
// a previous daemon held until it reconnected are released to it.
func TestAnAdoptedSessionsReconnectHoldsAreReleasedAfterTheRestore(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if got := h.queue.reconnects; len(got) != 1 || got[0] != ws.ID {
		t.Fatalf("reconnect releases = %v, want [%v]", got, ws.ID)
	}
}

func TestTheBootDrivesTheArrivalWaitsOnceTheAdoptedSessionsAreReleased(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if h.queue.drives != 1 || h.queue.reconnectsAtDrive != 1 {
		t.Fatalf("drives = %d after %d releases, want one drive after the adopted session's release", h.queue.drives, h.queue.reconnectsAtDrive)
	}
}

func TestAnArrivalDriveThatFailsRefusesTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(_ *Deps, h *harness) { h.queue.driveErr = errBoom })

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
	if _, found := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Message: "the arrival waits could not be driven"}); !found {
		t.Fatalf("no ERROR record of the failed drive; records %+v", h.log.Records())
	}
}

// TestAFailedAdoptionFailsTheBoot pins the loudness rule: a shim that could not
// be adopted is not a workspace to carry on without.
func TestAFailedAdoptionFailsTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(_ *Deps, h *harness) { h.supervisor.err = errBoom })
	h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestAFailedInstallFailsTheBoot pins the same rule one step later: an adopted
// client the fleet refused is not a workspace to carry on without either.
func TestAFailedInstallFailsTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(d *Deps, _ *harness) {
		d.Adopted = func(context.Context, ids.WorkspaceID, shimclient.Client) error { return errBoom }
	})
	h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestAClientLessWorkspaceHasItsOrphanedTurnsClosed pins the queue's half of the
// split reconciliation: a free lock means nothing survives, so every turn
// without a terminal is closed in one transaction.
func TestAClientLessWorkspaceHasItsOrphanedTurnsClosed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	turn := wsm.NewTurnID()
	if err := h.db.PutTurn(context.Background(), wsm.Turn{ID: turn, Workspace: ws.ID, Text: "hi", Origin: "PROMPT_ORIGIN_USER", StartedAt: instant}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Orphaned) != 1 || report.Orphaned[0] != turn {
		t.Fatalf("report.Orphaned = %v, want [%v]", report.Orphaned, turn)
	}
}

// TestAnAdoptedWorkspaceKeepsItsInFlightTurns pins the sessionwatcher's half of
// the same split: an adopted workspace's turns are still running, and closing
// them as orphans would retire a turn the shim is about to answer.
func TestAnAdoptedWorkspaceKeepsItsInFlightTurns(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)
	turn := wsm.NewTurnID()
	if err := h.db.PutTurn(context.Background(), wsm.Turn{ID: turn, Workspace: ws.ID, Text: "hi", Origin: "PROMPT_ORIGIN_USER", StartedAt: instant}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Orphaned) != 0 {
		t.Fatalf("report.Orphaned = %v, want nothing closed for an adopted workspace", report.Orphaned)
	}
}

// TestAnUndeterminedProbeIsNeverReadAsFree pins the probe rule: a lock the
// daemon could not read is neither adopted nor orphan-closed, and it is
// recorded rather than counted.
func TestAnUndeterminedProbeIsNeverReadAsFree(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateUnknown)
	h.probeErrs[ws.Dir] = errBoom

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Undetermined) != 1 || report.Undetermined[0] != ws.ID {
		t.Fatalf("report.Undetermined = %v, want [%v]", report.Undetermined, ws.ID)
	}
	if got := h.supervisor.calls(); len(got) != 0 {
		t.Fatalf("Adopt calls = %v, want none for an unreadable lock", got)
	}
}

// TestAClosedWorkspaceIsSkipped pins that a torn-down workspace is not probed:
// it has no session to adopt and no turns to orphan.
func TestAClosedWorkspaceIsSkipped(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)
	if err := h.db.MarkFinished(context.Background(), ws.ID, wsm.Finish{At: time.Now(), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Adopted) != 0 {
		t.Fatalf("report.Adopted = %v, want nothing for a closed workspace", report.Adopted)
	}
}

// TestBootReleasesAClosedWorkspacesServing pins the boot heal: a closed row
// still naming a serving instance (498b3b658c074bf4, 2026-09-27) is released
// and stated at ERROR, while an open row this daemon serves is left untouched.
func TestBootReleasesAClosedWorkspacesServing(t *testing.T) {
	tests := []struct {
		name        string
		closed      bool
		wantServed  bool
		wantHealed  bool
		wantErrLine bool
	}{
		{name: "a closed but served row is released and logged", closed: true, wantServed: false, wantHealed: true, wantErrLine: true},
		{name: "an open served row is untouched", closed: false, wantServed: true, wantHealed: false, wantErrLine: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			ctx := context.Background()
			h := newHarness(t)
			ws := h.register(t, t.TempDir(), sessionlock.StateHeld)
			if tt.closed {
				if err := h.db.MarkFinished(ctx, ws.ID, wsm.Finish{At: time.Now(), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
					t.Fatalf("MarkFinished: %v", err)
				}
			}
			// The closed row carries the stale claim a leaked close path left
			// behind. The open row is this daemon's own: one naming another
			// instance is released whatever its standing (releaseGoneServing).
			claimant := wsm.NewInstanceID()
			if !tt.closed {
				claimant = testInstance
			}
			if err := h.db.ClaimServing(ctx, ws.ID, claimant); err != nil {
				t.Fatalf("ClaimServing: %v", err)
			}

			// Act.
			report, err := h.seq.Run(ctx)

			// Assert.
			if err != nil {
				t.Fatalf("Run: %v", err)
			}
			owner, err := h.db.Serving(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Serving: %v", err)
			}
			if (owner != nil) != tt.wantServed {
				t.Fatalf("serving owner = %v, want present=%v", owner, tt.wantServed)
			}
			if healed := len(report.ClosedServingReleased) == 1; healed != tt.wantHealed {
				t.Fatalf("report.ClosedServingReleased = %v, want healed=%v", report.ClosedServingReleased, tt.wantHealed)
			}
			if got := h.hasRecord("error", "daemon.boot.release_closed_serving"); got != tt.wantErrLine {
				t.Fatalf("error record = %v, want %v", got, tt.wantErrLine)
			}
		})
	}
}

// TestEveryManifestDispositionIsCarriedWhole pins the bounce accounting: the
// four dispositions ride the report as values, so nothing downstream can
// collapse a DIED into a count of survivors.
func TestEveryManifestDispositionIsCarriedWhole(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	want := []rollout.Disposition{
		{Workspace: "a", Intent: rollout.IntentPreserve, Lock: sessionlock.StateHeld, Kind: rollout.DispositionPreserved},
		{Workspace: "b", Intent: rollout.IntentStandDown, Lock: sessionlock.StateFree, Kind: rollout.DispositionRolled},
		{Workspace: "c", Intent: rollout.IntentPreserve, Lock: sessionlock.StateFree, Kind: rollout.DispositionDied},
		{Workspace: "d", Intent: rollout.IntentStandDown, Lock: sessionlock.StateHeld, Kind: rollout.DispositionUnknown},
	}
	h.rollout.dispositions = want

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Dispositions) != len(want) {
		t.Fatalf("report.Dispositions = %v, want %v", report.Dispositions, want)
	}
	for i, d := range report.Dispositions {
		if d != want[i] {
			t.Fatalf("report.Dispositions[%d] = %v, want %v", i, d, want[i])
		}
	}
}

// TestAFailedManifestReconciliationFailsTheBoot pins that a manifest the daemon
// could not reconcile is not a startup to continue from.
func TestAFailedManifestReconciliationFailsTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(_ *Deps, h *harness) { h.rollout.reconcileErr = errBoom })

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestACorruptHoldStoreRefusesTheBoot pins the all-or-nothing rule: a restore
// that could not be completed loads nothing and fails loudly rather than
// silently losing what a user typed.
func TestACorruptHoldStoreRefusesTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(_ *Deps, h *harness) { h.queue.err = errBoom })

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestACorruptHoldReadRefusesTheBoot pins the same rule at the count: a durable
// record that cannot be read back is a refused load, never a zero.
func TestACorruptHoldReadRefusesTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(d *Deps, h *harness) { d.DB = failingHolds{DB: h.db, err: errBoom} })

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestTheRestoredHoldsAreCounted pins that the report answers for what came
// back, so a boot can say what it restored rather than only that it tried.
func TestTheRestoredHoldsAreCounted(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	turn := wsm.NewTurnID()
	if err := h.db.PutHeldPrompt(context.Background(), wsm.HeldPrompt{
		Turn:      turn,
		Workspace: ws.ID,
		Said:      userSaid("hello"),
		Origin:    "PROMPT_ORIGIN_USER",
		QueuedAt:  instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if report.HoldsRestored != 1 {
		t.Fatalf("report.HoldsRestored = %d, want 1", report.HoldsRestored)
	}
}

// TestAMergeHeldLeaseIsReportedAsRecovered pins the merge recovery's record: a
// workspace whose lease the merge orchestrator still holds is a merge that was
// in flight when the last daemon went away.
func TestAMergeHeldLeaseIsReportedAsRecovered(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	if _, err := h.db.AcquireLease(context.Background(), ws.ID, wsm.HolderMerge, wsm.PolicyRefuse); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.MergesRecovered) != 1 || report.MergesRecovered[0] != ws.ID {
		t.Fatalf("report.MergesRecovered = %v, want [%v]", report.MergesRecovered, ws.ID)
	}
}

// TestTheMergeRecoveryRuns pins that the orchestrator is asked to recover on
// every boot, not only when a lease happens to stand: a merge queued but never
// started is recovered by the same call.
func TestTheMergeRecoveryRuns(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if got := h.merge.recoveries(); got != 1 {
		t.Fatalf("Recover calls = %d, want 1", got)
	}
}

// TestAFailedMergeRecoveryFailsTheBoot pins that a merge the orchestrator could
// not resume is never silently abandoned.
func TestAFailedMergeRecoveryFailsTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(_ *Deps, h *harness) { h.merge.err = errBoom })

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestAJoiningDaemonRunsTheJoin pins the successor's path: it takes ownership
// workspace by workspace through the rollout's rendezvous.
func TestAJoiningDaemonRunsTheJoin(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if got := h.rollout.joinCalls(); got != 1 {
		t.Fatalf("Join calls = %d, want 1", got)
	}
}

// TestAJoiningDaemonTellsTheRosterTheMergeQueuesBeforeItJoins pins that a
// successor's roster holds every merge queue before its first adoption, so an
// adopted row is never projected without its merge.
func TestAJoiningDaemonTellsTheRosterTheMergeQueuesBeforeItJoins(t *testing.T) {
	cases := []struct {
		name          string
		joining       string
		wantPublished int
		wantAtJoin    int
	}{
		{name: "a joining daemon publishes the queues before the join", joining: "127.0.0.1:41111", wantPublished: 1, wantAtJoin: 1},
		{name: "an incumbent publishes none at boot", joining: "", wantPublished: 0, wantAtJoin: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = tc.joining })

			// Act.
			if _, err := h.seq.Run(context.Background()); err != nil {
				t.Fatalf("Run: %v", err)
			}

			// Assert.
			if got := h.merge.publications(); got != tc.wantPublished || h.rollout.publishedAtJoin != tc.wantAtJoin {
				t.Fatalf("publications = %d (%d at the join), want %d (%d)", got, h.rollout.publishedAtJoin, tc.wantPublished, tc.wantAtJoin)
			}
		})
	}
}

// TestAFailedRosterQueuePublicationFailsTheJoin pins that a successor whose
// roster could not learn the queues joins nothing: it would project its
// adopted rows without their merges.
func TestAFailedRosterQueuePublicationFailsTheJoin(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(d *Deps, h *harness) {
		d.JoiningAddress = "127.0.0.1:41111"
		h.merge.publishErr = errBoom
	})

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) || h.rollout.joinCalls() != 0 {
		t.Fatalf("Run error = %v with %d joins, want it to wrap %v and no join", err, h.rollout.joinCalls(), errBoom)
	}
}

// TestAnIncumbentDoesNotJoin pins the other side: a daemon nobody spawned owns
// its workspaces already and has no incumbent to take them from.
func TestAnIncumbentDoesNotJoin(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if got := h.rollout.joinCalls(); got != 0 {
		t.Fatalf("Join calls = %d, want none for an incumbent", got)
	}
}

// TestAFailedJoinFailsTheBoot pins that a successor which could not take over
// exits rather than serving nothing at an address Emacs was told about.
func TestAFailedJoinFailsTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(d *Deps, h *harness) {
		d.JoiningAddress = "127.0.0.1:41111"
		h.rollout.joinErr = errBoom
	})

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run error = %v, want it to wrap %v", err, errBoom)
	}
}

// TestJoiningReportsTheSuccessorFlag pins that the joining answer comes from
// the explicit argument, never from a race that was lost elsewhere.
func TestJoiningReportsTheSuccessorFlag(t *testing.T) {
	// Arrange.
	tests := []struct {
		name    string
		address string
		want    bool
	}{
		{name: "an incumbent has no incumbent to join", address: "", want: false},
		{name: "a successor was spawned with one", address: "127.0.0.1:41111", want: true},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = test.address })

			// Act.
			got := h.seq.Joining()

			// Assert.
			if got != test.want {
				t.Fatalf("Joining() = %v, want %v", got, test.want)
			}
		})
	}
}

// TestNewRefusesAMissingCollaborator pins that a boot with a hole in its
// dependencies is refused at construction: a sequence that skipped a step would
// report a reconciliation it never ran.
func TestNewRefusesAMissingCollaborator(t *testing.T) {
	// Arrange.
	base := func(h *harness) Deps { return h.deps }
	tests := []struct {
		name     string
		breakDep func(*Deps)
	}{
		{name: "no state client", breakDep: func(d *Deps) { d.DB = nil }},
		{name: "no shim supervisor", breakDep: func(d *Deps) { d.Supervisor = nil }},
		{name: "no prompt queue", breakDep: func(d *Deps) { d.Queue = nil }},
		{name: "no merge orchestrator", breakDep: func(d *Deps) { d.Merge = nil }},
		{name: "no rollout controller", breakDep: func(d *Deps) { d.Rollout = nil }},
		{name: "no adoption installer", breakDep: func(d *Deps) { d.Adopted = nil }},
		{name: "no run directory", breakDep: func(d *Deps) { d.RunDir = "" }},
		{name: "no log surfaces", breakDep: func(d *Deps) { d.Log = nil }},
		{name: "no restart recorder", breakDep: func(d *Deps) { d.Restarts = nil }},
		{name: "no moving-move finisher", breakDep: func(d *Deps) { d.FinishMovingMoves = nil }},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			h := newHarness(t)
			deps := base(h)
			test.breakDep(&deps)

			// Act.
			_, err := New(deps)

			// Assert.
			if err == nil {
				t.Fatalf("New with %s returned no error", test.name)
			}
		})
	}
}

// TestTheOrphanCloseIsStampedWithTheInjectedInstant pins that the sequence
// stamps the clock it was given rather than reading the wall clock.
func TestTheOrphanCloseIsStampedWithTheInjectedInstant(t *testing.T) {
	// Arrange.
	stamp := instant.Add(3 * time.Hour)
	h := newHarness(t, func(d *Deps, _ *harness) { d.Now = func() time.Time { return stamp } })
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	turn := wsm.NewTurnID()
	if err := h.db.PutTurn(context.Background(), wsm.Turn{ID: turn, Workspace: ws.ID, Text: "hi", Origin: "PROMPT_ORIGIN_USER", StartedAt: instant}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	turns, err := h.db.OpenTurns(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("OpenTurns: %v", err)
	}
	if len(turns) != 0 {
		t.Fatalf("OpenTurns = %v, want the orphan closed at %v", turns, stamp)
	}
}

// TestRunRefusesWhenTheWorkspaceRegistryCannotBeRead pins the first step's
// failure: a boot that could not read the registry does not start degraded,
// because it would go on to answer for state it never read.
func TestRunRefusesWhenTheWorkspaceRegistryCannotBeRead(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(d *Deps, h *harness) {
		d.DB = failingList{DB: h.db, err: errBoom}
	})

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run() = %v, want the registry read failure surfaced", err)
	}
	if h.merge.recoveries() != 0 {
		t.Fatal("the boot went on reconciling after the registry could not be read")
	}
}

// TestRunRefusesWhenAStaleSocketCannotBeCleared pins the adopt path's clear:
// a socket path the boot could not clear fails the BOOT, rather than leaving a
// path the next spawn will trip over for a reason that no longer exists.
func TestRunRefusesWhenAStaleSocketCannotBeCleared(t *testing.T) {
	// Arrange: nothing holds the lock and nothing listens, so the path is
	// swept — but what sits there is an ordinary FILE, which is not ours to
	// unlink and is never read as free.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	socket := h.deps.Layout.ShimSocket(string(ws.ID))
	if err := os.MkdirAll(filepath.Dir(socket), 0o755); err != nil {
		t.Fatalf("mkdir %q: %v", filepath.Dir(socket), err)
	}
	if err := os.WriteFile(socket, []byte("not a socket"), 0o600); err != nil {
		t.Fatalf("write %q: %v", socket, err)
	}

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if err == nil {
		t.Fatal("Run() = nil error, want the uncleanable socket path to fail the boot")
	}
	if !strings.Contains(err.Error(), string(ws.ID)) {
		t.Fatalf("err = %v, want it to name the workspace whose socket could not be cleared", err)
	}
}

// TestRunRefusesWhenAClientLessWorkspacesTurnsCannotBeClosed pins the orphan
// close: a turn left without a terminal is a conversation the daemon would
// answer for as if it were still running.
func TestRunRefusesWhenAClientLessWorkspacesTurnsCannotBeClosed(t *testing.T) {
	// Arrange.
	var ws wsm.Workspace
	h := newHarness(t, func(d *Deps, h *harness) {
		d.DB = failingCloseOrphans{DB: h.db, only: &ws.ID, err: errBoom}
	})
	ws = h.register(t, t.TempDir(), sessionlock.StateFree)
	h.registerMain(t, h.repoDir)

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run() = %v, want the orphan close failure surfaced", err)
	}
	if !strings.Contains(err.Error(), string(ws.ID)) {
		t.Fatalf("err = %v, want it to name the workspace whose turns could not be closed", err)
	}
}

// TestRunRefusesWhenAWorkspacesLeaseCannotBeRead pins the merge recovery's
// first half: the leases say which merges were in flight across the crash, and
// a lease that could not be read is never guessed at.
func TestRunRefusesWhenAWorkspacesLeaseCannotBeRead(t *testing.T) {
	// Arrange.
	var only wsm.WorkspaceID
	h := newHarness(t, func(d *Deps, h *harness) {
		d.DB = failingLease{DB: h.db, err: errBoom, only: &only}
	})
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	only = ws.ID

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run() = %v, want the lease read failure surfaced", err)
	}
	if !strings.Contains(err.Error(), string(ws.ID)) {
		t.Fatalf("err = %v, want it to name the workspace whose lease could not be read", err)
	}
}

// TestRunDoesNotRecoverMergesAfterAnUnreadableLease pins that the recovery
// itself never runs on a lease set the boot could not read: re-queueing a
// merge whose in-flight set is unknown is worse than refusing the boot.
func TestRunDoesNotRecoverMergesAfterAnUnreadableLease(t *testing.T) {
	// Arrange.
	var only wsm.WorkspaceID
	h := newHarness(t, func(d *Deps, h *harness) {
		d.DB = failingLease{DB: h.db, err: errBoom, only: &only}
	})
	only = h.register(t, t.TempDir(), sessionlock.StateFree).ID

	// Act.
	if _, err := h.seq.Run(context.Background()); err == nil {
		t.Fatal("Run() = nil error, want the lease read failure surfaced")
	}

	// Assert.
	if got := h.merge.recoveries(); got != 0 {
		t.Fatalf("Recover calls = %d, want 0", got)
	}
}

// TestAnUnreachableSurvivorDoesNotWedgeTheBoot pins the bound that keeps the
// daemon serving. The listener is already bound and daemon.addr already
// published while this reconciliation runs, so an adoption that never answers
// is a daemon that listens and accepts nothing — observed on pid 31984, whose
// accept queue stood at 128/128 for ten hours because one workspace's lock
// read HELD for a shim whose socket path was gone.
func TestAnUnreachableSurvivorDoesNotWedgeTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) { deps.AdoptBound = 20 * time.Millisecond })
	h.supervisor.hang = true
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot: one unreachable survivor must not fail the boot", err)
	}
	if len(report.Undetermined) != 1 || report.Undetermined[0] != ws.ID {
		t.Fatalf("report.Undetermined = %v, want [%v]: the lock reads held, so the workspace is owned and undetermined", report.Undetermined, ws.ID)
	}
}

// TestTheReconcileIsHandedEverySessionTheBootCouldNotAdopt pins what the
// bounce accounting keys on: a workspace whose lock says a session may
// survive (held but unanswered within the bound, or unreadable) and that this
// boot did not adopt is handed over as UNADOPTED, the one kind of session the
// accounting cannot account for. An adopted one never is.
func TestTheReconcileIsHandedEverySessionTheBootCouldNotAdopt(t *testing.T) {
	tests := []struct {
		name    string
		lock    sessionlock.State
		hang    bool
		wantAdp int
		wantUnd []rollout.UnadoptedSession
	}{
		{name: "an adopted survivor is adopted, never unadopted", lock: sessionlock.StateHeld, wantAdp: 1},
		{name: "a held survivor past the adoption bound is unadopted", lock: sessionlock.StateHeld, hang: true, wantUnd: []rollout.UnadoptedSession{{Lock: sessionlock.StateHeld}}},
		{name: "an unreadable lock is unadopted", lock: sessionlock.StateUnknown, wantUnd: []rollout.UnadoptedSession{{Lock: sessionlock.StateUnknown}}},
		{name: "a free lock is no session at all", lock: sessionlock.StateFree},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, func(deps *Deps, _ *harness) { deps.AdoptBound = 20 * time.Millisecond })
			h.supervisor.hang = tt.hang
			ws := h.register(t, t.TempDir(), tt.lock)
			if tt.lock == sessionlock.StateUnknown {
				h.probeErrs[ws.Dir] = errBoom
			}
			for i := range tt.wantUnd {
				tt.wantUnd[i].Workspace = ws.ID
			}

			// Act.
			if _, err := h.seq.Run(context.Background()); err != nil {
				t.Fatalf("Run: %v", err)
			}

			// Assert.
			if got := len(h.rollout.adopted); got != tt.wantAdp {
				t.Fatalf("adopted sessions handed to Reconcile = %d, want %d", got, tt.wantAdp)
			}
			if !reflect.DeepEqual(h.rollout.unadopted, tt.wantUnd) {
				t.Fatalf("unadopted sessions handed to Reconcile = %+v, want %+v", h.rollout.unadopted, tt.wantUnd)
			}
		})
	}
}

// TestAnUnreachableSurvivorKeepsItsInFlightTurns pins the other half of the
// undetermined disposition: the lock says a living process owns the
// conversation, so its turns are NOT closed as orphans just because this
// daemon could not reach it.
func TestAnUnreachableSurvivorKeepsItsInFlightTurns(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) { deps.AdoptBound = 20 * time.Millisecond })
	h.supervisor.hang = true
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)
	turn := wsm.NewTurnID()
	if err := h.db.PutTurn(context.Background(), wsm.Turn{ID: turn, Workspace: ws.ID, Text: "hi", Origin: "PROMPT_ORIGIN_USER", StartedAt: instant}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Orphaned) != 0 {
		t.Fatalf("report.Orphaned = %v, want nothing closed: a held lock is a living owner, reachable or not", report.Orphaned)
	}
}

// TestAnOverrunAdoptionIsReportedAtError pins that the bound's expiry is LOUD.
// It is the only record that says why a workspace the daemon was serving
// yesterday is undetermined today.
func TestAnOverrunAdoptionIsReportedAtError(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) { deps.AdoptBound = 20 * time.Millisecond })
	h.supervisor.hang = true
	h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	var found bool
	for _, r := range h.log.Records() {
		if r.Level == "error" && r.Operation == "daemon.boot.adopt" {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want an error daemon.boot.adopt record for the overrun adoption", h.log.Records())
	}
}

// TestABoundedAdoptionIsNotCancelledByTheBoundWhenItAnswers pins that the
// bound does not cut an ordinary adoption short: a survivor that answers is
// adopted, and the report says so.
func TestABoundedAdoptionIsNotCancelledByTheBoundWhenItAnswers(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) { deps.AdoptBound = time.Second })
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Adopted) != 1 || report.Adopted[0] != ws.ID {
		t.Fatalf("report.Adopted = %v, want [%v]", report.Adopted, ws.ID)
	}
}

// TestAdoptionDialsTheShimsRolledGeneration pins the path the boot dials. A
// relaunch moved the workspace's shim onto `<base>.nN.sock` and the counter
// that minted N lived in the last daemon's memory, so a boot that dials the
// layout's base name dials a path the survivor has not held since — while its
// lock reads HELD, which is what makes the redial ladder endless.
func TestAdoptionDialsTheShimsRolledGeneration(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld)
	base := h.deps.Layout.ShimSocket(string(ws.ID))
	if err := os.MkdirAll(filepath.Dir(base), 0o755); err != nil {
		t.Fatalf("create the socket directory: %v", err)
	}
	rolled := strings.TrimSuffix(base, ".sock") + ".n1.sock"
	if err := os.WriteFile(rolled, nil, 0o600); err != nil {
		t.Fatalf("create the rolled socket path: %v", err)
	}
	h.socketProbes[rolled] = shimsocket.StateLive

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if got := h.supervisor.paths(); len(got) != 1 || got[0] != rolled {
		t.Fatalf("Adopt paths = %v, want [%q]: the survivor listens on its rolled generation", got, rolled)
	}
}

// TestSilentSurvivorsPayTheAdoptionBoundOnce pins the concurrency of the dial
// pass. Every instant this step spends is an instant the daemon's already-bound
// listener queues connections nobody accepts, so N survivors that never answer
// must cost ONE bound rather than N: the realtest-1 boot paid its full 10s
// before it served at all.
func TestSilentSurvivorsPayTheAdoptionBoundOnce(t *testing.T) {
	// Arrange: four survivors whose locks read held and whose dials hang.
	const bound = 100 * time.Millisecond
	const survivors = 4
	h := newHarness(t, func(deps *Deps, _ *harness) { deps.AdoptBound = bound })
	h.supervisor.hang = true
	for i := 0; i < survivors; i++ {
		h.register(t, t.TempDir(), sessionlock.StateHeld)
	}

	// Act.
	started := time.Now()
	report, err := h.seq.Run(context.Background())
	elapsed := time.Since(started)

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.Undetermined) != survivors {
		t.Fatalf("report.Undetermined = %v, want all %d survivors undetermined", report.Undetermined, survivors)
	}
	// Two bounds is the generous ceiling that still fails a SERIAL pass, which
	// would take four.
	if ceiling := 2 * bound; elapsed >= ceiling {
		t.Fatalf("the boot spent %v adopting %d silent survivors, want under %v: the bound is paid once for all of them",
			elapsed, survivors, ceiling)
	}
}

// TestSurvivorsAreReportedInWorkspaceOrder pins what the concurrent dial pass
// must not cost: the report is built on the boot's own goroutine in the order
// the registry lists the workspaces, never in the order the dials answered.
func TestSurvivorsAreReportedInWorkspaceOrder(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	var want []ids.WorkspaceID
	for i := 0; i < 5; i++ {
		want = append(want, h.register(t, t.TempDir(), sessionlock.StateHeld).ID)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.Adopted) != len(want) {
		t.Fatalf("report.Adopted = %v, want %v", report.Adopted, want)
	}
	for i := range want {
		if report.Adopted[i] != want[i] {
			t.Fatalf("report.Adopted = %v, want the registry's order %v", report.Adopted, want)
		}
	}
}

// TestAWorkspaceWhoseDirectoryIsGoneIsClosed pins the owner's ruling: a
// registry row naming a directory that no longer exists is closed by the
// daemon, so Emacs never reads it as a live workspace and opens a tab it
// cannot then serve.
func TestAWorkspaceWhoseDirectoryIsGoneIsClosed(t *testing.T) {
	// Arrange: a registered workspace whose directory is then removed.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.MissingDirClosed) != 1 || report.MissingDirClosed[0] != ws.ID {
		t.Fatalf("report.MissingDirClosed = %v, want [%v]", report.MissingDirClosed, ws.ID)
	}
	record, err := h.db.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace(%v): %v", ws.ID, err)
	}
	if !record.Finished {
		t.Fatalf("workspace %v is still open; a directory that is gone must close the row", ws.ID)
	}
}

// restoringDir makes the harness's restorer RECREATE the directory, as a
// worktree add from a surviving branch does.
func restoringDir(ws wsm.Workspace) (bool, error) {
	return true, os.MkdirAll(ws.Dir, 0o755)
}

// TestAnOpenWorkspaceWhoseBranchSurvivesIsRecreatedNotClosed pins the owner's
// ruling of 2026-10-06: a deleted worktree of an OPEN workspace whose branch
// still exists is recreated, and the row stays open.
func TestAnOpenWorkspaceWhoseBranchSurvivesIsRecreatedNotClosed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	h.restore = restoringDir

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.MissingDirRestored) != 1 || report.MissingDirRestored[0] != ws.ID || len(report.MissingDirClosed) != 0 {
		t.Fatalf("report restored = %v, closed = %v, want [%v] restored and nothing closed",
			report.MissingDirRestored, report.MissingDirClosed, ws.ID)
	}
	record, err := h.db.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace(%v): %v", ws.ID, err)
	}
	if record.Finished {
		t.Fatalf("workspace %v was closed though its worktree was recreated", ws.ID)
	}
}

func TestTheMissingDirectoryStepSettlesUnderItsOwnOperation(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	dir := t.TempDir()
	h.register(t, dir, sessionlock.StateFree)
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if len(h.settleAsked) != 1 {
		t.Fatalf("settlements asked = %+v, want one", h.settleAsked)
	}
	ask := h.settleAsked[0]
	if ask.op != "daemon.boot.close_missing_dir" || !errors.Is(ask.statErr, fs.ErrNotExist) {
		t.Fatalf("settlement asked with %+v, want the boot's operation and the not-exist stat", ask)
	}
}

func TestAFailedSettlementFailsTheBoot(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	dir := t.TempDir()
	h.register(t, dir, sessionlock.StateFree)
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	h.settleErr = errors.New("database is locked")

	// Act.
	_, err := h.seq.Run(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "database is locked") {
		t.Fatalf("Run = %v, want the settlement's failure", err)
	}
}

func TestAWorkspaceWhoseRestoreFailsIsClosedAndTheBootCompletes(t *testing.T) {
	// Arrange: git could not recreate the tree; the restorer recorded its own
	// ERROR, and the boot must still finish.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	h.restore = func(wsm.Workspace) (bool, error) { return false, errors.New("git exploded") }

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.MissingDirClosed) != 1 || report.MissingDirClosed[0] != ws.ID {
		t.Fatalf("report.MissingDirClosed = %v, want [%v]", report.MissingDirClosed, ws.ID)
	}
	record, err := h.db.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace(%v): %v", ws.ID, err)
	}
	if record.Finish == nil || record.Finish.By != wsm.FinishByDaemon {
		t.Fatalf("close record = %v, want the daemon's own close", record.Finish)
	}
}

func TestAnAlreadyClosedMissingDirectoryIsNeverRecreated(t *testing.T) {
	// Arrange: a closed row -- a merged, nuked or user-closed workspace --
	// is not the boot's to bring back; only an explicit open restores one.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	if err := h.db.MarkFinished(context.Background(), ws.ID, wsm.Finish{At: time.Now(), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	h.restore = restoringDir

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if len(h.restoreAsked) != 0 {
		t.Fatalf("the restorer was asked about %v, want nothing for a closed row", h.restoreAsked)
	}
}

func TestAPresentDirectoryIsNeverRestored(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.register(t, t.TempDir(), sessionlock.StateFree)
	h.restore = restoringDir

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if len(h.restoreAsked) != 0 {
		t.Fatalf("the restorer was asked about %v, want nothing for a directory that is there", h.restoreAsked)
	}
}

// TestAWorkspaceWhoseDirectoryExistsIsLeftOpen is the negative arm: the step
// closes nothing it was not asked to.
func TestAWorkspaceWhoseDirectoryExistsIsLeftOpen(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.MissingDirClosed) != 0 {
		t.Fatalf("report.MissingDirClosed = %v, want none", report.MissingDirClosed)
	}
	record, err := h.db.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace(%v): %v", ws.ID, err)
	}
	if record.Finished {
		t.Fatalf("workspace %v was closed though its directory is there", ws.ID)
	}
}

// TestAnAlreadyClosedMissingDirectoryIsNotReClosed pins the merged and nuked
// case: those rows keep their directory removed and are already closed, so the
// step passes over them and the report does not claim them.
func TestAnAlreadyClosedMissingDirectoryIsNotReClosed(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	if err := h.db.MarkFinished(context.Background(), ws.ID, wsm.Finish{At: time.Now(), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.MissingDirClosed) != 0 {
		t.Fatalf("report.MissingDirClosed = %v, want none: the row was already closed", report.MissingDirClosed)
	}
}

// TestAClosedMissingDirectoryIsNeverAdopted pins the ORDER: the close runs
// before the adopt walk, so a workspace whose directory is gone is never
// dialled for a surviving shim.
func TestAClosedMissingDirectoryIsNeverAdopted(t *testing.T) {
	// Arrange: the lock reads HELD, which is what would otherwise select the
	// adopt path.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateHeld)
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run = error %v, want a completed boot", err)
	}
	if len(report.Adopted) != 0 {
		t.Fatalf("report.Adopted = %v, want none: a workspace with no directory is closed, not adopted", report.Adopted)
	}
	if got := len(h.supervisor.calls()); got != 0 {
		t.Fatalf("Adopt was called %d times for a workspace whose directory is gone, want 0", got)
	}
	if len(report.MissingDirClosed) != 1 || report.MissingDirClosed[0] != ws.ID {
		t.Fatalf("report.MissingDirClosed = %v, want [%v]", report.MissingDirClosed, ws.ID)
	}
}

// TestABootAbandonedMidAdoptionRecordsAtInfo pins the level of an adoption
// that ended because the BOOT'S OWN CONTEXT was cancelled. The process is
// going away under the reconciliation, so there is nothing to remediate about
// a survivor nobody will serve; a shim that genuinely refused keeps its ERROR.
// The boot still fails either way -- the caller decides what an abandoned boot
// means -- it just stops reporting a defect that is not one.
func TestABootAbandonedMidAdoptionRecordsAtInfo(t *testing.T) {
	tests := []struct {
		name      string
		adoptErr  error
		wantLevel string
	}{
		{name: "the boot was abandoned", adoptErr: context.Canceled, wantLevel: "info"},
		{name: "the shim refused the dial", adoptErr: errors.New("connection refused"), wantLevel: "error"},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.supervisor.err = tt.adoptErr
			h.register(t, t.TempDir(), sessionlock.StateHeld)

			// Act.
			if _, err := h.seq.Run(context.Background()); err == nil {
				t.Fatal("Run = nil, want the failed adoption to fail the boot")
			}

			// Assert.
			if !h.hasRecord(tt.wantLevel, "daemon.boot.adopt") {
				t.Fatalf("no %s record under daemon.boot.adopt: %v", tt.wantLevel, h.log.Records())
			}
			if tt.wantLevel == "info" && h.hasRecord("error", "daemon.boot.adopt") {
				t.Fatalf("an abandoned boot was reported at error: %v", h.log.Records())
			}
		})
	}
}

// TestABootStartsANonAdoptedOpenWorkspace pins the owner's ruling of
// 2026-09-13: an open workspace is never session-less, so a row the user left
// open whose shim did not survive gets its session started at boot.
func TestABootStartsANonAdoptedOpenWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	_, brought := h.runAndBringUp(t)

	// Assert.
	if len(h.started) != 1 || h.started[0] != ws.ID {
		t.Fatalf("started = %v, want [%v]", h.started, ws.ID)
	}
	if len(brought.BroughtUp) != 1 || brought.BroughtUp[0] != ws.ID {
		t.Fatalf("BroughtUp = %v, want [%v]", brought.BroughtUp, ws.ID)
	}
}

// TestABootTimesEachWorkspaceItStarts pins that the boot's bring-up states
// each workspace's start as a boot's (restarttiming.StartBoot).
func TestABootTimesEachWorkspaceItStarts(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	got := h.restarts.Of(restarttiming.WorkspaceStart)
	if len(got) != 1 || got[0].Workspace() != ws.ID || got[0].Cause() != string(restarttiming.StartBoot) {
		t.Fatalf("workspace starts = %+v, want one boot start of %v", got, ws.ID)
	}
}

// TestABootWakesAHibernatedWorkspace pins the owner's ruling of 2026-09-30:
// Emacs never opens a workspace asleep, so the boot starts a hibernated
// workspace's session and counts it as woken.
func TestABootLeavesAWorkspaceWhoseShimWasNotUpAsItIs(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(t *testing.T, h *harness, ws wsm.Workspace)
	}{
		{name: "a hibernated workspace stays hibernated", arrange: func(t *testing.T, h *harness, ws wsm.Workspace) { h.hibernate(t, ws) }},
		{name: "a killed workspace stays down", arrange: func(t *testing.T, h *harness, ws wsm.Workspace) {
			if err := h.db.SetSessionTerminal(context.Background(), ws.ID, wsm.SessionTerminal{Kind: "killed", At: instant}); err != nil {
				t.Fatalf("SetSessionTerminal: %v", err)
			}
		}},
		{name: "a workspace that never started stays unstarted"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			if tc.arrange == nil {
				h.registerNeverStarted(t, t.TempDir(), sessionlock.StateFree)
			} else {
				tc.arrange(t, h, h.register(t, t.TempDir(), sessionlock.StateFree))
			}

			// Act.
			_, brought := h.runAndBringUp(t)

			// Assert.
			if len(h.started) != 0 || len(brought.Woken) != 0 {
				t.Fatalf("started = %v, woken = %v; want nothing brought up: only a shim that was up comes back", h.started, brought.Woken)
			}
		})
	}
}

func TestABootLeavesACycleParkedWorkspaceParked(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.cycleParked(t, ws)

	// Act
	_, _ = h.runAndBringUp(t)

	// Assert
	if len(h.started) != 0 {
		t.Fatalf("started = %v, want the keep-alive cycle's parked session left parked", h.started)
	}
}

func TestABootStillStartsTheOthersBesideACycleParkedOne(t *testing.T) {
	// Arrange
	h := newHarness(t)
	parked := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.cycleParked(t, parked)
	other := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act
	_, _ = h.runAndBringUp(t)

	// Assert
	if len(h.started) != 1 || h.started[0] != other.ID {
		t.Fatalf("started = %v, want only %v", h.started, other.ID)
	}
}

func TestOneFailedBringUpDoesNotStopTheNext(t *testing.T) {
	// Arrange: two client-less workspaces, the FIRST of which will not start.
	h := newHarness(t)
	first := h.register(t, t.TempDir(), sessionlock.StateFree)
	second := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.startErrs[first.ID] = errBoom

	// Act.
	_, brought := h.runAndBringUp(t)

	// Assert.
	if len(brought.BringUpFailed) != 1 || brought.BringUpFailed[0] != first.ID {
		t.Fatalf("BringUpFailed = %v, want [%v]", brought.BringUpFailed, first.ID)
	}
	if len(brought.BroughtUp) != 1 || brought.BroughtUp[0] != second.ID {
		t.Fatalf("BroughtUp = %v, want [%v]", brought.BroughtUp, second.ID)
	}
}

// TestABringUpEnsuresTheServicesBeforeItsFirstStart pins that the store is
// made to exist before any shim is brought up against it. MEASURED, 2026-09-30
// 22:41:12: five shims brought up with the store booted out sat in ~80s of
// `connect ENOENT .../store.sock` with blank feeds.
func TestABringUpEnsuresTheServicesBeforeItsFirstStart(t *testing.T) {
	// Arrange: the start records how many ensures had run when it began.
	var ensuredBeforeStart int32
	h := newHarness(t, func(deps *Deps, h *harness) {
		deps.StartSession = func(_ context.Context, ws ids.WorkspaceID) error {
			ensuredBeforeStart = h.ensures.Load()
			h.noteStarted(ws)
			return nil
		}
	})
	h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	if ensuredBeforeStart != 1 {
		t.Fatalf("ensures before the first start = %d, want 1", ensuredBeforeStart)
	}
}

// TestABringUpStartsItsSessionsWhileTheSidecarRestarts pins that the
// sidecar's half of the service step runs BESIDE the starts: it is held until
// a start has begun, so a bring-up that waited on it would never start one.
func TestABringUpStartsItsSessionsWhileTheSidecarRestarts(t *testing.T) {
	// Arrange.
	started := make(chan struct{})
	var once sync.Once
	var sidecarSawAStart bool
	h := newHarness(t, func(deps *Deps, h *harness) {
		deps.StartSession = func(_ context.Context, ws ids.WorkspaceID) error {
			once.Do(func() { close(started) })
			h.noteStarted(ws)
			return nil
		}
		deps.EnsureSidecar = func(context.Context) error {
			select {
			case <-started:
				sidecarSawAStart = true
			case <-time.After(bringUpBound):
			}
			return nil
		}
	})
	h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	if !sidecarSawAStart {
		t.Fatal("no start began while the sidecar's half ran; the bring-up waited on the sidecar")
	}
}

// TestABringUpReturnsOnlyOnceTheSidecarsHalfHas pins the join: the half runs
// on the bring-up's own loop, so the exit's join covers it.
func TestABringUpReturnsOnlyOnceTheSidecarsHalfHas(t *testing.T) {
	// Arrange.
	var finished atomic.Bool
	h := newHarness(t, func(deps *Deps, _ *harness) {
		deps.EnsureSidecar = func(context.Context) error {
			finished.Store(true)
			return nil
		}
	})

	// Act.
	h.seq.BringUp(context.Background(), nil)

	// Assert.
	if !finished.Load() {
		t.Fatal("BringUp returned before the sidecar's half finished")
	}
}

// TestAFailedSidecarHalfIsRecordedAsAnError pins that a sidecar the boot
// could not make current is a fault, stated at ERROR.
func TestAFailedSidecarHalfIsRecordedAsAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) {
		deps.EnsureSidecar = func(context.Context) error { return errBoom }
	})

	// Act.
	h.seq.BringUp(context.Background(), nil)

	// Assert.
	if !h.hasRecord("error", "daemon.boot.bring_up") {
		t.Fatalf("no error record under daemon.boot.bring_up: %v", h.log.Records())
	}
}

// TestASidecarHalfTheExitCutIsNotAnError pins that the exit cutting the
// sidecar's restart is this daemon's own decision, recorded at INFO.
func TestASidecarHalfTheExitCutIsNotAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) {
		deps.EnsureServices = func(context.Context) error { return nil }
		deps.EnsureSidecar = func(ctx context.Context) error { return ctx.Err() }
	})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.seq.BringUp(ctx, nil)

	// Assert.
	if h.hasRecord("error", "daemon.boot.bring_up") || !h.hasRecord("info", "daemon.boot.bring_up") {
		t.Fatalf("records = %v; want the cut at INFO and no ERROR", h.log.Records())
	}
}

// TestAFailedServiceEnsureStillBringsTheSessionsUp pins that a store that will
// not come back is reported, not a reason to leave every workspace
// session-less: each shim raises its own store fault on its surfaces.
func TestAFailedServiceEnsureStillBringsTheSessionsUp(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.ensureErr = errBoom
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	_, brought := h.runAndBringUp(t)

	// Assert.
	if len(brought.BroughtUp) != 1 || brought.BroughtUp[0] != ws.ID {
		t.Fatalf("BroughtUp = %v, want [%v]", brought.BroughtUp, ws.ID)
	}
}

// TestAFailedServiceEnsureIsRecordedAsAnError pins the log half: a store the
// boot could not bring back is a fault, stated at ERROR.
func TestAFailedServiceEnsureIsRecordedAsAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.ensureErr = errBoom
	h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	if !h.hasRecord("error", "daemon.boot.bring_up") {
		t.Fatalf("no error record under daemon.boot.bring_up: %v", h.log.Records())
	}
}

// TestTheBringUpsServiceStepEndsWithTheServingLifetime pins that the daemon's
// exit cuts the service step: run detached from the serving lifetime, it kept
// the exit waiting on its `launchctl` runs past the loops' join bound.
func TestTheBringUpsServiceStepEndsWithTheServingLifetime(t *testing.T) {
	// Arrange: a serving lifetime that has already ended.
	var stepErr error
	h := newHarness(t, func(deps *Deps, _ *harness) {
		deps.EnsureServices = func(ctx context.Context) error {
			stepErr = ctx.Err()
			return stepErr
		}
	})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.seq.BringUp(ctx, nil)

	// Assert.
	if !errors.Is(stepErr, context.Canceled) {
		t.Fatalf("the service step's context error = %v, want it cancelled with the serving lifetime", stepErr)
	}
}

// TestAServiceStepTheExitCutIsNotAnError pins the log half: the exit cutting
// the step short is this daemon's own decision, recorded at INFO.
func TestAServiceStepTheExitCutIsNotAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) {
		deps.EnsureServices = func(ctx context.Context) error { return ctx.Err() }
	})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.seq.BringUp(ctx, nil)

	// Assert.
	if h.hasRecord("error", "daemon.boot.bring_up") {
		t.Fatalf("an error record under daemon.boot.bring_up for a step the exit cut: %v", h.log.Records())
	}
}

// TestAServiceStepTheExitCutIsRecordedAtInfo pins that the cut is still said.
func TestAServiceStepTheExitCutIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t, func(deps *Deps, _ *harness) {
		deps.EnsureServices = func(ctx context.Context) error { return ctx.Err() }
	})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.seq.BringUp(ctx, nil)

	// Assert.
	if !h.hasRecord("info", "daemon.boot.bring_up") {
		t.Fatalf("no info record under daemon.boot.bring_up for the cut: %v", h.log.Records())
	}
}

// bringUpBound bounds a bring-up test's wait on its own fakes. A healthy run
// clears every barrier in microseconds; reaching it means the starts did not
// overlap.
const bringUpBound = 5 * time.Second

// TestABootStartsItsWorkspacesConcurrently pins that no workspace's start
// waits on another's: every start is held until ALL of them have begun, which
// only a concurrent bring-up can satisfy. MEASURED: run back to back, the boot
// of 2026-09-27 20:52:08 took 64.9s to bring four sessions up.
func TestABootStartsItsWorkspacesConcurrently(t *testing.T) {
	// Arrange.
	const n = 3
	var entered sync.WaitGroup
	entered.Add(n)
	allIn := make(chan struct{})
	go func() { entered.Wait(); close(allIn) }()
	h := newHarness(t, func(deps *Deps, h *harness) {
		deps.StartSession = func(_ context.Context, ws ids.WorkspaceID) error {
			h.noteStarted(ws)
			entered.Done()
			select {
			case <-allIn:
				return nil
			case <-time.After(bringUpBound):
				return fmt.Errorf("start of %q never saw the other starts begin", ws)
			}
		}
	})
	for range n {
		h.register(t, t.TempDir(), sessionlock.StateFree)
	}

	// Act.
	_, brought := h.runAndBringUp(t)

	// Assert.
	if len(brought.BroughtUp) != n || len(brought.BringUpFailed) != 0 {
		t.Fatalf("BroughtUp = %v, BringUpFailed = %v, want all %d started together", brought.BroughtUp, brought.BringUpFailed, n)
	}
}

// TestABringUpReportsWorkspacesInPendingOrder pins that the report does not
// depend on which concurrent start finished first: the starts here finish in
// REVERSE pending order, and the report still lists them as they were pending.
func TestABringUpReportsWorkspacesInPendingOrder(t *testing.T) {
	// Arrange: each start waits for the one pending after it to finish.
	var order []ids.WorkspaceID
	finished := map[ids.WorkspaceID]chan struct{}{}
	next := map[ids.WorkspaceID]ids.WorkspaceID{}
	h := newHarness(t, func(deps *Deps, h *harness) {
		deps.StartSession = func(_ context.Context, ws ids.WorkspaceID) error {
			defer close(finished[ws])
			after, ok := next[ws]
			if !ok {
				return nil
			}
			select {
			case <-finished[after]:
				return nil
			case <-time.After(bringUpBound):
				return fmt.Errorf("start of %q never saw %q finish", ws, after)
			}
		}
	})
	for range 3 {
		h.register(t, t.TempDir(), sessionlock.StateFree)
	}
	report, err := h.seq.Run(context.Background())
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	for i, ws := range report.PendingBringUp {
		order = append(order, ws.ID)
		finished[ws.ID] = make(chan struct{})
		if i > 0 {
			next[report.PendingBringUp[i-1].ID] = ws.ID
		}
	}

	// Act.
	brought := h.seq.BringUp(context.Background(), report.PendingBringUp)

	// Assert.
	if fmt.Sprint(brought.BroughtUp) != fmt.Sprint(order) {
		t.Fatalf("BroughtUp = %v, want the pending order %v", brought.BroughtUp, order)
	}
}

func TestABootStartsNoSessionForAClosedRow(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	if err := h.db.MarkFinished(context.Background(), ws.ID, wsm.Finish{At: time.Now(), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Act.
	_, brought := h.runAndBringUp(t)

	// Assert.
	if len(h.started) != 0 {
		t.Fatalf("started = %v, want none for a closed row", h.started)
	}
	if len(brought.BroughtUp) != 0 {
		t.Fatalf("BroughtUp = %v, want none for a closed row", brought.BroughtUp)
	}
}

// TestTheReconciliationRaisesTheBringUpBeforeTheDaemonServes pins that a
// workspace named for bring-up is held `pending` from before the listener is
// up: Run alone, with no BringUp yet, has already raised it.
func TestTheReconciliationRaisesTheBringUpBeforeTheDaemonServes(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	want := []bringingEdge{{ws.ID, true}}
	if fmt.Sprint(h.bringing) != fmt.Sprint(want) {
		t.Fatalf("BringingUp edges = %v, want %v", h.bringing, want)
	}
}

// TestABringUpNeverBegunStillLowersTheBringUp pins that a workspace whose
// start is never begun — the daemon left first — is not held `pending`
// forever.
func TestABringUpNeverBegunStillLowersTheBringUp(t *testing.T) {
	// Arrange: the daemon is leaving, so no start is begun.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	report, err := h.seq.Run(context.Background())
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	leaving, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.seq.BringUp(leaving, report.PendingBringUp)

	// Assert.
	want := []bringingEdge{{ws.ID, true}, {ws.ID, false}}
	if fmt.Sprint(h.bringing) != fmt.Sprint(want) {
		t.Fatalf("BringingUp edges = %v, want %v", h.bringing, want)
	}
}

// TestAnUndeterminedWorkspaceIsMarkedUnserved pins that a workspace the boot
// neither adopts nor starts still resolves on its views: nothing else would
// ever state a link for it, and an editor opening rows in registry order would
// wait on its `pending` row forever.
func TestAnUndeterminedWorkspaceIsMarkedUnserved(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateUnknown)
	h.probeErrs[ws.Dir] = errBoom

	// Act.
	h.runAndBringUp(t)

	// Assert.
	if len(h.unserved) != 1 || h.unserved[0] != ws.ID {
		t.Fatalf("unserved = %v, want [%v]", h.unserved, ws.ID)
	}
}

// TestAStartedWorkspaceIsNotMarkedUnserved pins the other side: a workspace
// the bring-up starts is resolved by its own link, never marked dead.
func TestAStartedWorkspaceIsNotMarkedUnserved(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	if len(h.unserved) != 0 {
		t.Fatalf("unserved = %v, want none for a workspace the bring-up starts", h.unserved)
	}
}

// TestAnUndeterminedWorkspaceIsNeverStarted pins the other half of "could not
// tell is never read as free": spawning a second shim onto a conversation a
// survivor may still own is the loss that discipline prevents.
func TestAnUndeterminedWorkspaceIsNeverStarted(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateUnknown)
	h.probeErrs[ws.Dir] = errBoom

	// Act.
	report, _ := h.runAndBringUp(t)

	// Assert.
	if len(h.started) != 0 {
		t.Fatalf("started = %v, want none for an undetermined workspace", h.started)
	}
	if len(report.Undetermined) != 1 || report.Undetermined[0] != ws.ID {
		t.Fatalf("report.Undetermined = %v, want [%v]", report.Undetermined, ws.ID)
	}
}

func TestTheBringUpSummaryIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	if !h.hasRecord("info", "daemon.boot.bring_up") {
		t.Fatalf("records = %+v, want an info bring-up summary", h.log.Records())
	}
}

// TestTheReconciliationStartsNoSessionOfItsOwn pins the invariant the
// 2026-09-13 deploy regression named: the daemon answers no unary until the
// reconciliation has RETURNED, so a session start inside it is a shim spawn in
// front of the editor's 3s DaemonHealth bound. Run therefore only NAMES the
// workspaces to bring up.
func TestTheReconciliationStartsNoSessionOfItsOwn(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)

	// Act.
	report, err := h.seq.Run(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(h.started) != 0 {
		t.Fatalf("started = %v, want none: the reconciliation must not spend a shim spawn before the daemon answers", h.started)
	}
	if len(report.PendingBringUp) != 1 || report.PendingBringUp[0].ID != ws.ID {
		t.Fatalf("report.PendingBringUp = %v, want the client-less workspace %v", report.PendingBringUp, ws.ID)
	}
}

// TestTheReconciliationDoesNotWaitOnASlowSessionStart is the same invariant
// stated as the failure it prevents: N slow starts used to be N delays in
// front of the first health answer. The start here never returns until the
// test lets it, and the reconciliation still completes.
func TestTheReconciliationDoesNotWaitOnASlowSessionStart(t *testing.T) {
	// Arrange: three workspaces whose starts BLOCK until released.
	release := make(chan struct{})
	entered := make(chan ids.WorkspaceID, 3)
	h := newHarness(t, func(deps *Deps, h *harness) {
		deps.StartSession = func(_ context.Context, ws ids.WorkspaceID) error {
			entered <- ws
			<-release
			return nil
		}
	})
	defer close(release)
	for i := 0; i < 3; i++ {
		h.register(t, t.TempDir(), sessionlock.StateFree)
	}

	// Act: the reconciliation, with nothing released.
	report, err := h.seq.Run(context.Background())

	// Assert: it returned, which is what lets the daemon serve.
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.PendingBringUp) != 3 {
		t.Fatalf("report.PendingBringUp = %v, want all three workspaces", report.PendingBringUp)
	}
	select {
	case ws := <-entered:
		t.Fatalf("the reconciliation started %v, want no start until the bring-up runs", ws)
	default:
	}
}

// TestABringUpStartsNothingFurtherOnceTheDaemonIsLeaving pins the half of the
// split that the exit sees: the step now runs beside the accept loop, so a
// shutdown can land in the middle of it, and the workspaces it has not reached
// are simply not started.
func TestABringUpStartsNothingFurtherOnceTheDaemonIsLeaving(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.register(t, t.TempDir(), sessionlock.StateFree)
	h.register(t, t.TempDir(), sessionlock.StateFree)
	report, err := h.seq.Run(context.Background())
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	leaving, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	brought := h.seq.BringUp(leaving, report.PendingBringUp)

	// Assert.
	if len(h.started) != 0 {
		t.Fatalf("started = %v, want none once the daemon is leaving", h.started)
	}
	if len(brought.BroughtUp) != 0 {
		t.Fatalf("BroughtUp = %v, want none once the daemon is leaving", brought.BroughtUp)
	}
}

// TestTheExitReachesAStartAlreadyBegun pins the other half: a start under way
// runs on the serving lifetime, so the exit ends its waits rather than waiting
// them out past the exit's own join (2026-12-23 13:36:50, loops
// ["bring_up"]). What the start had already settled still counts, and a start
// the exit cut is stood down, never failed. That a cut start leaves no record
// half-written is the fleet's to hold: see internal/workspace's
// TestASessionThatStartedAsItsCallerLeftIsRecorded.
func TestTheExitReachesAStartAlreadyBegun(t *testing.T) {
	tests := []struct {
		name string
		// end is what the start answers once the exit has landed inside it.
		end           func(ctx context.Context) error
		wantBroughtUp int
		wantStoodDown int
	}{
		{
			name:          "a start that completed anyway is brought up",
			end:           func(context.Context) error { return nil },
			wantBroughtUp: 1,
		},
		{
			name:          "a start the exit cut is stood down",
			end:           func(ctx context.Context) error { return ctx.Err() },
			wantStoodDown: 1,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the exit lands INSIDE the start, and the start reads
			// its own context back afterwards.
			leaving, cancel := context.WithCancel(context.Background())
			defer cancel()
			var startCtxErr error
			h := newHarness(t, func(deps *Deps, h *harness) {
				deps.StartSession = func(ctx context.Context, ws ids.WorkspaceID) error {
					cancel()
					startCtxErr = ctx.Err()
					h.noteStarted(ws)
					return tt.end(ctx)
				}
			})
			h.register(t, t.TempDir(), sessionlock.StateFree)
			report, err := h.seq.Run(context.Background())
			if err != nil {
				t.Fatalf("Run: %v", err)
			}

			// Act.
			brought := h.seq.BringUp(leaving, report.PendingBringUp)

			// Assert.
			if !errors.Is(startCtxErr, context.Canceled) {
				t.Fatalf("the start ran under a context reading %v, want the exit's cancellation", startCtxErr)
			}
			if len(brought.BroughtUp) != tt.wantBroughtUp {
				t.Fatalf("BroughtUp = %v, want %d", brought.BroughtUp, tt.wantBroughtUp)
			}
			if len(brought.StoodDown) != tt.wantStoodDown {
				t.Fatalf("StoodDown = %v, want %d", brought.StoodDown, tt.wantStoodDown)
			}
			if len(brought.BringUpFailed) != 0 {
				t.Fatalf("BringUpFailed = %v, want none: the daemon is leaving", brought.BringUpFailed)
			}
		})
	}
}

// TestAStandDownDuringTheBringUpIsNotAFailedBringUp covers the exit landing
// inside the step. The bring-up runs BESIDE the accept loop, so a deploy's
// SIGTERM reaches the drain while a start is in flight; the drain force-stops
// every workspace session, and the start then comes back from a shim this same
// process just killed.
//
// MEASURED, realtest run 2026-09-13T16:20:34. Three daemon generations in a row
// (pids 58458, 68787, 80526) recorded `daemon.boot.bring_up: an open
// workspace's session did not come up` at ERROR, nine milliseconds after
// recording their own `daemon.shimclient.standdown` for the same shim at info.
func TestAStandDownDuringTheBringUpIsNotAFailedBringUp(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.startErrs[ws.ID] = fmt.Errorf("start session for %q: %w", ws.ID, shimclient.ErrStandDownOrdered)

	// Act.
	_, brought := h.runAndBringUp(t)

	// Assert.
	if len(brought.StoodDown) != 1 || brought.StoodDown[0] != ws.ID {
		t.Fatalf("StoodDown = %v, want [%v]", brought.StoodDown, ws.ID)
	}
	if len(brought.BringUpFailed) != 0 {
		t.Fatalf("BringUpFailed = %v, want none: the daemon ordered the stand-down", brought.BringUpFailed)
	}
}

// TestAStandDownDuringTheBringUpIsNotRecordedAsAnError is the log half of the
// edge above: the count and the record have to agree, or a harvest still reads
// the ordered teardown as a defect.
func TestAStandDownDuringTheBringUpIsNotRecordedAsAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.startErrs[ws.ID] = fmt.Errorf("start session for %q: %w", ws.ID, shimclient.ErrStandDownOrdered)

	// Act.
	h.runAndBringUp(t)

	// Assert.
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.boot.bring_up" && (r.Level == "error" || r.Level == "warn") {
			t.Fatalf("the ordered stand-down was recorded at %q: %q", r.Level, r.Message)
		}
	}
}

// bootStepClock is a Clock that never sleeps: After fires at once and ADVANCES
// the clock, so a bounded poll pays its real number of passes in no wall time.
type bootStepClock struct {
	mu  sync.Mutex
	now time.Time
	// held are the bounds that never elapse: a wait on one ends on its event
	// alone.
	held map[time.Duration]bool
}

func (c *bootStepClock) Now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.now
}

func (c *bootStepClock) After(d time.Duration) <-chan time.Time {
	c.mu.Lock()
	if c.held[d] {
		c.mu.Unlock()
		return nil
	}
	c.now = c.now.Add(d)
	fired := c.now
	c.mu.Unlock()
	ch := make(chan time.Time, 1)
	ch <- fired
	return ch
}

// bindAfter makes one socket path read ABSENT for the first n probes and LIVE
// from then on, which is a shim finishing its Node startup partway through the
// wait. Every other path keeps the harness's scripted answer.
//
// Each of the n binds is a change of the socket's directory, which the
// starting-shim wait probes again on, and the adoption bound is held so the
// wait ends on the bind rather than racing it.
func bindAfter(h *harness, path string, n int) func(*Deps, *harness) {
	var seen int
	return func(deps *Deps, _ *harness) {
		changes := make(chan error, n+1)
		for range n + 1 {
			changes <- nil
		}
		deps.ShimSocketChanges = func(context.Context, string) (<-chan error, func()) { return changes, func() {} }
		if clock, ok := deps.Clock.(*bootStepClock); ok {
			clock.held = map[time.Duration]bool{deps.AdoptBound: true}
		}
		deps.SocketProbe = func(probed string) (shimsocket.State, error) {
			if probed != path {
				if state, ok := h.socketProbes[probed]; ok {
					return state, nil
				}
				return shimsocket.StateAbsent, nil
			}
			seen++
			if seen > n {
				return shimsocket.StateLive, nil
			}
			return shimsocket.StateAbsent, nil
		}
	}
}

// TestABootWaitsForAShimItsPredecessorSpawned pins the whole starting-shim
// invariant at the boot. A free lock and an absent socket are ALSO what a shim
// forked tens of milliseconds ago looks like -- it takes its conversation lock
// inside StartSession and Node binds its socket later still -- so a boot that
// read that as "no shim survives" spawned a SECOND shim onto one session
// socket and the shim refused the bind and died (2026-09-13: spawn at T+0,
// daemon killed at T+60ms, successor spawning at T+80ms, the survivor binding
// at T+110ms, the newcomer dying at T+190ms). The registry's recorded spawn
// pid is the fact that separates the two, and the three outcomes below are the
// whole of what it can say.
func TestABootWaitsForAShimItsPredecessorSpawned(t *testing.T) {
	tests := []struct {
		name string
		// arrange
		recordPID bool
		alive     bool
		bindAfter int // -1 never binds
		// assert
		wantAdopted      bool
		wantClientless   bool
		wantUndetermined bool
	}{
		{
			name:        "a live recorded spawn that announces itself is adopted, not spawned over",
			recordPID:   true,
			alive:       true,
			bindAfter:   2,
			wantAdopted: true,
		},
		{
			name:           "a recorded spawn whose process is dead leaves the workspace client-less",
			recordPID:      true,
			alive:          false,
			bindAfter:      -1,
			wantClientless: true,
		},
		{
			name:           "no recorded spawn at all is the ordinary client-less workspace",
			recordPID:      false,
			alive:          true,
			bindAfter:      -1,
			wantClientless: true,
		},
		{
			name:             "a live recorded spawn that never announces itself leaves the workspace undetermined",
			recordPID:        true,
			alive:            true,
			bindAfter:        -1,
			wantUndetermined: true,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			const recordedPID = 4242
			var h *harness
			h = newHarness(t, func(deps *Deps, harn *harness) {
				h = harn
				deps.Clock = &bootStepClock{now: instant}
				deps.ShimAlive = func(recorded ids.ProcessIdentity) (bool, error) {
					if recorded != recordedSpawn(recordedPID) {
						t.Fatalf("liveness asked about %v, want the recorded %v", recorded, recordedSpawn(recordedPID))
					}
					return tt.alive, nil
				}
				deps.AdoptBound = 200 * time.Millisecond
			})
			ws := h.register(t, t.TempDir(), sessionlock.StateFree)
			socket := h.deps.Layout.ShimSocket(string(ws.ID))
			if tt.bindAfter >= 0 {
				bindAfter(h, socket, tt.bindAfter)(&h.deps, h)
				seq, err := New(h.deps)
				if err != nil {
					t.Fatalf("boot.New: %v", err)
				}
				h.seq = seq
			}
			if tt.recordPID {
				spawn := recordedSpawn(recordedPID)
				if err := h.db.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
					t.Fatalf("SetSpawnedShim: %v", err)
				}
			}

			// Act.
			report, err := h.seq.Run(context.Background())
			if err != nil {
				t.Fatalf("Run: %v", err)
			}

			// Assert.
			if got := contains(report.Adopted, ws.ID); got != tt.wantAdopted {
				t.Fatalf("report.Adopted contains %s = %v, want %v (%+v)", ws.ID, got, tt.wantAdopted, report.Adopted)
			}
			if got := containsWorkspace(report.PendingBringUp, ws.ID); got != tt.wantClientless {
				t.Fatalf("report.PendingBringUp contains %s = %v, want %v", ws.ID, got, tt.wantClientless)
			}
			if got := contains(report.Undetermined, ws.ID); got != tt.wantUndetermined {
				t.Fatalf("report.Undetermined contains %s = %v, want %v", ws.ID, got, tt.wantUndetermined)
			}
		})
	}
}

// TestAnAnnouncedStartingShimIsAdoptedAsTheInertSurvivorItIs pins WHICH
// adoption a starting shim gets. It has taken no conversation lock, so it
// carries no session and must not reach the bounce accounting as one.
func TestAnAnnouncedStartingShimIsAdoptedAsTheInertSurvivorItIs(t *testing.T) {
	// Arrange.
	const recordedPID = 4242
	var h *harness
	h = newHarness(t, func(deps *Deps, harn *harness) {
		h = harn
		deps.Clock = &bootStepClock{now: instant}
		deps.ShimAlive = func(ids.ProcessIdentity) (bool, error) { return true, nil }
		deps.AdoptBound = 200 * time.Millisecond
	})
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	socket := h.deps.Layout.ShimSocket(string(ws.ID))
	bindAfter(h, socket, 1)(&h.deps, h)
	seq, err := New(h.deps)
	if err != nil {
		t.Fatalf("boot.New: %v", err)
	}
	h.seq = seq
	spawn := recordedSpawn(recordedPID)
	if err := h.db.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
		t.Fatalf("SetSpawnedShim: %v", err)
	}

	// Act.
	report, err := h.seq.Run(context.Background())
	if err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if !contains(report.AdoptedInert, ws.ID) {
		t.Fatalf("report.AdoptedInert = %v, want the starting shim carried as inert", report.AdoptedInert)
	}
	if len(report.AdoptedSessions) != 0 {
		t.Fatalf("report.AdoptedSessions = %+v, want none: a starting shim has no session", report.AdoptedSessions)
	}
	if len(h.sessionsAdopted) != 0 {
		t.Fatalf("sessions adopted = %v, want none: an inert survivor holds no session", h.sessionsAdopted)
	}
}

// TestAnInertSurvivorsHoldsAreSettledAfterItsCarriedGateStands pins the boot
// recovery of the 2026-10-10 doom prompt: a survivor with no session (a shim
// parked at its cold gate) has its holds settled, and only after the carries
// are taken up, which is where its gate is raised again.
func TestAnInertSurvivorsHoldsAreSettledAfterItsCarriedGateStands(t *testing.T) {
	// Arrange: the starting-shim arrangement above, an inert survivor.
	const recordedPID = 4242
	var h *harness
	h = newHarness(t, func(deps *Deps, harn *harness) {
		h = harn
		deps.Clock = &bootStepClock{now: instant}
		deps.ShimAlive = func(ids.ProcessIdentity) (bool, error) { return true, nil }
		deps.AdoptBound = 200 * time.Millisecond
	})
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	socket := h.deps.Layout.ShimSocket(string(ws.ID))
	bindAfter(h, socket, 1)(&h.deps, h)
	seq, err := New(h.deps)
	if err != nil {
		t.Fatalf("boot.New: %v", err)
	}
	h.seq = seq
	spawn := recordedSpawn(recordedPID)
	if err := h.db.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
		t.Fatalf("SetSpawnedShim: %v", err)
	}
	settledAtTakeUp := -1
	h.rollout.onTakeUp = func() {
		h.queue.mu.Lock()
		settledAtTakeUp = len(h.queue.reconnects)
		h.queue.mu.Unlock()
	}

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	h.queue.mu.Lock()
	got := append([]wsm.WorkspaceID(nil), h.queue.reconnects...)
	h.queue.mu.Unlock()
	if settledAtTakeUp != 0 || len(got) != 1 || got[0] != ws.ID {
		t.Fatalf("settled at take-up = %d, settled = %v, want [%v] settled after the carries", settledAtTakeUp, got, ws.ID)
	}
}

// TestAStartingShimThatNeverAnnouncesItselfIsRecordedAtError pins the one loud
// record of this path. Every other outcome is the ordinary course of a boot
// and stays at INFO.
func TestAStartingShimThatNeverAnnouncesItselfIsRecordedAtError(t *testing.T) {
	// Arrange.
	var h *harness
	h = newHarness(t, func(deps *Deps, harn *harness) {
		h = harn
		deps.Clock = &bootStepClock{now: instant}
		deps.ShimAlive = func(ids.ProcessIdentity) (bool, error) { return true, nil }
		deps.AdoptBound = 200 * time.Millisecond
	})
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	spawn := recordedSpawn(4242)
	if err := h.db.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
		t.Fatalf("SetSpawnedShim: %v", err)
	}

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	if !h.hasRecord("error", "daemon.boot.adopt") {
		t.Fatalf("no error record for a spawn that never announced itself: %v", h.log.Records())
	}
}

// TestAWaitedStartingShimIsAnnouncedAtInfo pins the two INFO records the wait
// states: that it is waiting, and that the shim announced itself. Without them
// a boot that paid its adoption bound reads on disk as an unexplained pause.
func TestAWaitedStartingShimIsAnnouncedAtInfo(t *testing.T) {
	// Arrange.
	var h *harness
	h = newHarness(t, func(deps *Deps, harn *harness) {
		h = harn
		deps.Clock = &bootStepClock{now: instant}
		deps.ShimAlive = func(ids.ProcessIdentity) (bool, error) { return true, nil }
		deps.AdoptBound = 200 * time.Millisecond
	})
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	bindAfter(h, h.deps.Layout.ShimSocket(string(ws.ID)), 1)(&h.deps, h)
	seq, err := New(h.deps)
	if err != nil {
		t.Fatalf("boot.New: %v", err)
	}
	h.seq = seq
	spawn := recordedSpawn(4242)
	if err := h.db.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
		t.Fatalf("SetSpawnedShim: %v", err)
	}

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	var waited, announced bool
	for _, r := range h.log.Records() {
		if r.Level != "info" || r.Operation != "daemon.boot.adopt" {
			continue
		}
		if strings.Contains(r.Message, "still starting") {
			waited = true
		}
		if strings.Contains(r.Message, "announced itself") {
			announced = true
		}
	}
	if !waited || !announced {
		t.Fatalf("waited=%v announced=%v, want both stated at info: %v", waited, announced, h.log.Records())
	}
}

// contains reports whether a list of workspace ids holds one.
func contains(list []ids.WorkspaceID, want ids.WorkspaceID) bool {
	for _, id := range list {
		if id == want {
			return true
		}
	}
	return false
}

// containsWorkspace reports whether a list of workspace records holds one id.
func containsWorkspace(list []wsm.Workspace, want ids.WorkspaceID) bool {
	for _, ws := range list {
		if ws.ID == want {
			return true
		}
	}
	return false
}

// TestTheBootBindsTheViewsBeforeItReconcilesTheManifest pins the order that
// keeps a reconciliation fault off an unbound footer: every disposition used to
// reach the footer before PublishRegistry had bound a single directory.
func TestTheBootBindsTheViewsBeforeItReconcilesTheManifest(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if !h.rollout.boundAtReconcile {
		t.Fatalf("the manifest was reconciled before the views were bound")
	}
}

func TestAViewBindingFailureFailsTheBoot(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.bindErr = errors.New("the log sink could not be opened")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, h.bindErr) {
		t.Fatalf("Run = %v, want the binding failure", err)
	}
}

func TestTheBootEnsuresTheMainWorktreesOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if got := h.mainEnsures.Load(); got != 1 {
		t.Fatalf("EnsureMainWorktrees calls = %d, want 1", got)
	}
}

func TestTheBootEnsuresTheHomeRepositoryOnceBeforeTheMainWorktrees(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if got := h.homeEnsures.Load(); got != 1 {
		t.Fatalf("EnsureHomeRepository calls = %d, want 1", got)
	}
	if h.mainEnsuresAtHome != 0 {
		t.Fatalf("EnsureHomeRepository ran after %d EnsureMainWorktrees calls, want before any", h.mainEnsuresAtHome)
	}
}

func TestAHomeRepositoryEnsureFailureFailsTheBoot(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.homeEnsureErr = errors.New("git could not say what repository the checkout is in")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, h.homeEnsureErr) {
		t.Fatalf("Run = %v, want the home-repository failure", err)
	}
}

func TestTheMainWorktreesAreEnsuredAfterTheGoneRepositoriesAreRetired(t *testing.T) {
	// Arrange
	h := newHarness(t)
	gone := t.TempDir()
	main := h.registerMain(t, gone)
	mustRemove(t, gone)

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if _, found := wsm.RepositoryWithID(h.reposAtMainEnsure, main.Repo); found {
		t.Fatalf("EnsureMainWorktrees ran while the gone repository %s was still registered", main.Repo)
	}
}

func TestAMainWorktreeEnsureFailureFailsTheBoot(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.mainEnsureErr = errors.New("git could not read the main worktree's branch")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, h.mainEnsureErr) {
		t.Fatalf("Run = %v, want the main-worktree failure", err)
	}
	if !h.hasRecord("error", "daemon.boot.run") {
		t.Fatal("the failed main-worktree ensure was not recorded at ERROR")
	}
}

func TestAJoiningDaemonEnsuresNoMainWorktree(t *testing.T) {
	// Arrange
	h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if got := h.mainEnsures.Load(); got != 0 {
		t.Fatalf("EnsureMainWorktrees calls = %d on a joining daemon, want 0", got)
	}
}

func TestNewRefusesASequenceWithNoMainWorktreeEnsurer(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.deps
	deps.EnsureMainWorktrees = nil

	// Act
	_, err := New(deps)

	// Assert
	if err == nil {
		t.Fatalf("New accepted a sequence that cannot ensure the main worktrees")
	}
}

func TestNewRefusesASequenceWithNoViewBinder(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.deps
	deps.BindViews = nil

	// Act
	_, err := New(deps)

	// Assert
	if err == nil {
		t.Fatalf("New accepted a sequence that cannot bind the views")
	}
}

func TestNewRefusesASequenceWithNoMissingDirectorySettler(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.deps
	deps.SettleMissingDirectory = nil

	// Act
	_, err := New(deps)

	// Assert
	if err == nil {
		t.Fatalf("New accepted a sequence that cannot settle a missing directory")
	}
}

// TestTheBootReleasesALeaseItsOwnerLeftBehind pins invariant A's boot half: a
// lease a previous daemon took and never released -- it died without the
// orderly close that releases what it holds -- has no living owner once an
// incumbent holds the boot claim, and is released at ERROR with the queue
// told. Measured 2026-09-27: five quiesce leases of a failed handover
// survived a fresh boot and refused every prompt of their workspaces.
func TestTheBootReleasesALeaseItsOwnerLeftBehind(t *testing.T) {
	// Arrange
	h := newFileHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	orphan := h.previousProcessLease(t, ws.ID, wsm.HolderRestart)

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if _, held, err := h.db.Lease(context.Background(), ws.ID); err != nil || held {
		t.Fatalf("Lease after the boot = (held %v, %v), want the orphan released", held, err)
	}
	if len(report.OrphanLeases) != 1 || report.OrphanLeases[0].ID != orphan.ID {
		t.Fatalf("report.OrphanLeases = %+v, want exactly %s", report.OrphanLeases, orphan.ID)
	}
	if changes := h.queue.leaseChanges(); len(changes) != 1 || changes[0] != ws.ID {
		t.Fatalf("the queue was told of lease changes %v, want [%s]", changes, ws.ID)
	}
	if !h.hasRecord("error", "daemon.boot.orphan_leases") {
		t.Fatalf("the orphan's release was not stated at ERROR: %v", h.log.Records())
	}
}

// TestTheBootKeepsALeaseItsOwnLiveOperationHolds pins the other side: a lease
// THIS process's handle took belongs to an operation that is still running,
// and the sweep leaves it standing.
func TestTheBootKeepsALeaseItsOwnLiveOperationHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	own, err := h.db.AcquireLease(context.Background(), ws.ID, wsm.HolderRestart, wsm.PolicyHold)
	if err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	got, held, err := h.db.Lease(context.Background(), ws.ID)
	if err != nil || !held || got.ID != own.ID {
		t.Fatalf("Lease after the boot = (%+v, held %v, %v), want this process's own %s kept", got, held, err, own.ID)
	}
	if len(report.OrphanLeases) != 0 || h.hasRecord("error", "daemon.boot.orphan_leases") {
		t.Fatalf("the boot released a live operation's lease: %+v", report.OrphanLeases)
	}
}

// TestAJoiningBootReleasesNoLease pins that a joining successor never sweeps:
// the incumbent that spawned it is alive and owns its leases.
func TestAJoiningBootReleasesNoLease(t *testing.T) {
	// Arrange
	h := newFileHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	incumbents := h.previousProcessLease(t, ws.ID, wsm.HolderRestart)

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	got, held, err := h.db.Lease(context.Background(), ws.ID)
	if err != nil || !held || got.ID != incumbents.ID {
		t.Fatalf("Lease after a joining boot = (%+v, held %v, %v), want the incumbent's %s kept", got, held, err, incumbents.ID)
	}
	if len(report.OrphanLeases) != 0 {
		t.Fatalf("a joining boot released leases: %+v", report.OrphanLeases)
	}
}

func TestTheBootFailsWhenAnOrphanLeaseCannotBeReleased(t *testing.T) {
	// Arrange
	h := newFileHarness(t, func(d *Deps, _ *harness) { d.DB = failingRelease{DB: d.DB, err: errBoom} })
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.previousProcessLease(t, ws.ID, wsm.HolderRestart)

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run = %v, want the release failure", err)
	}
}

// TestABootAloneReleasesTheServingRowsOfGoneDaemons pins that a boot joining
// no handover clears the row of a workspace it does not bring up when that
// row names another instance: the daemon runs alone, so that instance is
// gone (2026-12-22, fb8cff6ef3444e8b named a daemon that died with the host).
func TestABootAloneReleasesTheServingRowsOfGoneDaemons(t *testing.T) {
	// Arrange
	ctx := context.Background()
	h := newHarness(t)
	ws := h.registerNeverStarted(t, t.TempDir(), sessionlock.StateFree)
	gone := wsm.NewInstanceID()
	if err := h.db.ClaimServing(ctx, ws.ID, gone); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	report, err := h.seq.Run(ctx)
	if err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	t.Run("the row is cleared", func(t *testing.T) {
		owner, err := h.db.Serving(ctx, ws.ID)
		if err != nil || owner != nil {
			t.Fatalf("Serving = (%v, %v), want none", owner, err)
		}
	})
	t.Run("the report names the row and the gone instance", func(t *testing.T) {
		want := wsm.ServingRelease{Workspace: ws.ID, Instance: gone}
		if len(report.GoneServingReleased) != 1 || report.GoneServingReleased[0] != want {
			t.Fatalf("report.GoneServingReleased = %+v, want %+v", report.GoneServingReleased, want)
		}
	})
	t.Run("the release is recorded at INFO with both", func(t *testing.T) {
		record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.boot.release_gone_serving"})
		if !ok {
			t.Fatalf("no INFO record of the release: %v", h.log.Records())
		}
		context := fmt.Sprint(record.Context)
		if !strings.Contains(context, string(ws.ID)) || !strings.Contains(context, string(gone)) {
			t.Fatalf("the record's context = %s, want the workspace and the gone instance", context)
		}
	})
}

// TestAJoiningBootReleasesNoServingRow pins that a joining successor clears
// nothing: the rows name the incumbent, which is alive and still serves.
func TestAJoiningBootReleasesNoServingRow(t *testing.T) {
	// Arrange
	ctx := context.Background()
	h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })
	ws := h.registerNeverStarted(t, t.TempDir(), sessionlock.StateFree)
	incumbent := wsm.NewInstanceID()
	if err := h.db.ClaimServing(ctx, ws.ID, incumbent); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	report, err := h.seq.Run(ctx)

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	owner, err := h.db.Serving(ctx, ws.ID)
	if err != nil || owner == nil || *owner != incumbent {
		t.Fatalf("Serving after a joining boot = (%v, %v), want the incumbent %s kept", owner, err, incumbent)
	}
	if len(report.GoneServingReleased) != 0 {
		t.Fatalf("a joining boot released serving rows: %+v", report.GoneServingReleased)
	}
}

func TestTheBootFailsWhenTheGoneDaemonsServingRowsCannotBeReleased(t *testing.T) {
	// Arrange
	ctx := context.Background()
	h := newHarness(t, func(d *Deps, _ *harness) { d.DB = failingOthersServing{DB: d.DB, err: errBoom} })
	ws := h.registerNeverStarted(t, t.TempDir(), sessionlock.StateFree)
	gone := wsm.NewInstanceID()
	if err := h.db.ClaimServing(ctx, ws.ID, gone); err != nil {
		t.Fatalf("ClaimServing: %v", err)
	}

	// Act
	_, err := h.seq.Run(ctx)

	// Assert
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run = %v, want the release failure", err)
	}
	record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.boot.release_gone_serving"})
	if !ok || !strings.Contains(fmt.Sprint(record.Context), string(testInstance)) {
		t.Fatalf("no ERROR record naming this daemon's instance: %v", h.log.Records())
	}
	owner, err := h.db.Serving(ctx, ws.ID)
	if err != nil || owner == nil || *owner != gone {
		t.Fatalf("Serving after the failed boot = (%v, %v), want %s kept", owner, err, gone)
	}
}

func TestTheBootFailsWhenTheLeasesCannotBeRead(t *testing.T) {
	// Arrange
	h := newHarness(t, func(d *Deps, _ *harness) { d.DB = failingForeign{DB: d.DB, err: errBoom} })

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, errBoom) {
		t.Fatalf("Run = %v, want the read failure", err)
	}
}

// A LAYOUT RESTART'S CARRIES ARE TAKEN UP BEFORE ITS HOLDS ARE RELEASED: the
// release drains the intake, and the drain runs the carried queue memory ahead
// of the held prompts. What each carry leaves for after the drain runs after
// it.
func TestTheBootTakesUpTheCarriesBeforeReleasingTheOutgoingDaemonsHolds(t *testing.T) {
	// Arrange
	h := newFileHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.previousProcessLease(t, ws.ID, wsm.HolderRestart)
	releasedAtTakeUp, releasedAtFinish := -1, -1
	h.rollout.onTakeUp = func() { releasedAtTakeUp = len(h.queue.leaseChanges()) }
	h.rollout.onFinish = func() { releasedAtFinish = len(h.queue.leaseChanges()) }

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if releasedAtTakeUp != 0 {
		t.Fatalf("the holds released before the take-up = %d, want none", releasedAtTakeUp)
	}
	if releasedAtFinish != 1 {
		t.Fatalf("the holds released before the finish = %d, want the one", releasedAtFinish)
	}
}

func TestTheBootHandsTheTakeUpEveryAdoptedShim(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateHeld).ID

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.Adopted) != 1 || len(h.rollout.takenUp) != 1 || h.rollout.takenUp[0] != ws {
		t.Fatalf("taken up = %v, want the adopted %v", h.rollout.takenUp, report.Adopted)
	}
}

func TestTheBootFailsWhenTheCarriesCannotBeTakenUp(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.rollout.takeUpErr = errors.New("unreadable carry")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if err == nil {
		t.Fatalf("Run succeeded over carries it could not take up")
	}
	if h.rollout.finishes != 0 {
		t.Fatalf("the carries were finished after the take-up failed")
	}
	if !h.hasRecord("error", "daemon.boot.take_up_carries") {
		t.Fatalf("the failed take-up was not stated at ERROR: %v", h.log.Records())
	}
}

// TestAShimThatWasUpComesBackBackloggedOrNot pins the owner ruling of 2026-10-28:
// the session record alone decides the bring-up, and a backlogged or collapsed
// workspace whose shim was up comes back (it was up for a reason: a turn, a
// one-shot, a merge, a cache not yet lapsed).
func TestAShimThatWasUpComesBackBackloggedOrNot(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(t *testing.T, h *harness, ws wsm.Workspace)
	}{
		{name: "a backlogged workspace", arrange: func(t *testing.T, h *harness, ws wsm.Workspace) {
			if err := h.db.SetBacklogged(context.Background(), ws.ID, true, time.Unix(1_700_000_000, 0)); err != nil {
				t.Fatalf("SetBacklogged: %v", err)
			}
		}},
		{name: "a workspace in a collapsed repository section", arrange: func(t *testing.T, h *harness, ws wsm.Workspace) {
			if err := h.db.SetRepositoryFolded(context.Background(), ws.Repo, true); err != nil {
				t.Fatalf("SetRepositoryFolded: %v", err)
			}
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ws := h.register(t, t.TempDir(), sessionlock.StateFree)
			tc.arrange(t, h, ws)

			// Act.
			report, err := h.seq.Run(context.Background())

			// Assert.
			if err != nil {
				t.Fatalf("Run: %v", err)
			}
			if len(report.PendingBringUp) != 1 || report.PendingBringUp[0].ID != ws.ID {
				t.Fatalf("PendingBringUp = %v, want %v", report.PendingBringUp, ws.ID)
			}
		})
	}
}

func TestAWithheldWorkspaceIsNeverMarkedBringingUp(t *testing.T) {
	// Arrange: parked between keep-alives, so not up at the last stop.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.cycleParked(t, ws)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	h.bringingMu.Lock()
	defer h.bringingMu.Unlock()
	if len(h.bringing) != 0 {
		t.Fatalf("bring-up marker edges = %v, want none for a workspace whose shim was not up", h.bringing)
	}
}

func TestTheWithheldWorkspacesAreStatedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	h.cycleParked(t, ws)

	// Act.
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert.
	for _, r := range h.log.Records() {
		if r.Level == "info" && r.Operation == "daemon.boot.run" && strings.Contains(r.Message, "was not up") {
			return
		}
	}
	t.Fatalf("records = %+v, want an info record naming the workspaces left as they are", h.log.Records())
}

// TestTheStandalonesStepRunsBesideTheBringUp pins that the standalone services' step runs
// on the bring-up, is joined before it returns, and that its outcome is
// recorded: a failure at ERROR naming learn, the exit's cut at INFO.
func TestTheStandalonesStepRunsBesideTheBringUp(t *testing.T) {
	cases := []struct {
		name      string
		err       func(ctx context.Context) error
		cancelled bool
		level     string
		message   string
	}{
		{name: "a failed learn step is an error", err: func(context.Context) error { return errBoom },
			level: "error", message: "a standalone service could not be made current; until it is, chat threads cannot record their graph (learn) or merge gates cannot run (the test service)"},
		{name: "a learn step the exit cut is info", err: func(ctx context.Context) error { return ctx.Err() }, cancelled: true,
			level: "info", message: "the daemon's exit cut the standalone services' step short; the next boot's service step completes it"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			var ran atomic.Bool
			h := newHarness(t, func(deps *Deps, _ *harness) {
				deps.EnsureServices = func(context.Context) error { return nil }
				deps.EnsureStandalones = func(ctx context.Context) error {
					ran.Store(true)
					return tc.err(ctx)
				}
			})
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			if tc.cancelled {
				cancel()
			}

			// Act.
			h.seq.BringUp(ctx, nil)

			// Assert.
			if !ran.Load() {
				t.Fatal("BringUp returned before learn's step ran")
			}
			if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: tc.level, Operation: "daemon.boot.bring_up", Message: tc.message}); !ok {
				t.Fatalf("records = %v, want %q at %s", h.log.Records(), tc.message, tc.level)
			}
		})
	}
}

func TestTheBootOpensTheThreadsOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if err != nil || h.threadOpens.Load() != 1 {
		t.Fatalf("Run = %v, OpenThreads calls = %d; want one", err, h.threadOpens.Load())
	}
}

func TestAThreadOpenFailureFailsTheBoot(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.threadOpenErr = errors.New("the registry could not be read")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, h.threadOpenErr) || !h.hasRecord("error", "daemon.boot.run") {
		t.Fatalf("Run = %v, want the open's failure, recorded at ERROR", err)
	}
}

func TestAJoiningDaemonOpensNoThread(t *testing.T) {
	// Arrange
	h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if got := h.threadOpens.Load(); got != 0 {
		t.Fatalf("OpenThreads calls = %d on a joining daemon, want 0", got)
	}
}

// TestTheBootFinishesTheOwedNukesBeforeItReadsTheRegistry pins the owed-nuke
// step's place: a workspace the sweep forgets is read by no later step, so
// its gone directory is neither restored nor closed.
func TestTheBootFinishesTheOwedNukesBeforeItReadsTheRegistry(t *testing.T) {
	// Arrange: a workspace whose tree a stopped nuke set aside.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	mustRemove(t, dir)
	h.finishNukes = func(ctx context.Context) {
		if _, err := h.db.Forget(ctx, ws.ID); err != nil {
			t.Fatalf("Forget: %v", err)
		}
	}

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if got := h.nukeFinishes.Load(); got != 1 {
		t.Fatalf("FinishOwedPurges calls = %d, want 1", got)
	}
	if slices.Contains(report.MissingDirClosed, ws.ID) || slices.Contains(report.MissingDirRestored, ws.ID) {
		t.Fatalf("report = %+v, want the nuked workspace read by no later step", report)
	}
}

// TestAnOwedNukeSweepFailureFailsTheBoot pins the step's one failure: a
// registry the sweep could not read fails the boot, recorded at ERROR.
func TestAnOwedNukeSweepFailureFailsTheBoot(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.nukeFinishErr = errors.New("the registry could not be listed")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, h.nukeFinishErr) {
		t.Fatalf("Run = %v, want the owed-nuke failure", err)
	}
	if !h.hasRecord("error", "daemon.boot.run") {
		t.Fatal("the failed owed-nuke sweep was not recorded at ERROR")
	}
}

// TestAJoiningDaemonFinishesNoOwedNuke pins that a successor, which writes
// nothing, leaves the owed nukes to the incumbent's next boot.
func TestAJoiningDaemonFinishesNoOwedNuke(t *testing.T) {
	// Arrange
	h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if got := h.nukeFinishes.Load(); got != 0 {
		t.Fatalf("FinishOwedPurges calls = %d on a joining daemon, want 0", got)
	}
}

func TestNewRefusesASequenceWithNoOwedNukeFinisher(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.deps
	deps.FinishOwedPurges = nil

	// Act
	_, err := New(deps)

	// Assert
	if err == nil {
		t.Fatalf("New accepted a sequence that cannot finish the owed nukes")
	}
}

// recordedSpawn is the identity a spawn records for PID.
func recordedSpawn(pid int) ids.ProcessIdentity {
	return ids.ProcessIdentity{PID: pid, StartUnixMicros: 1795284061244774}
}

// TestAWorkspaceAtItsRecordedColdGateIsNeverMarkedBringingUp pins that a
// boot's start of a gated workspace, which only raises its gate, draws no
// shim coming up: it is named for bring-up and never marked.
func TestAWorkspaceAtItsRecordedColdGateIsNeverMarkedBringingUp(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws := h.register(t, t.TempDir(), sessionlock.StateFree)
	if err := h.db.SetColdGate(context.Background(), ws.ID, wsm.ColdGateRecord{
		VendorSessionID: "vendor-" + string(ws.ID), Cold: &conversationv1.SessionCold{},
	}); err != nil {
		t.Fatalf("SetColdGate: %v", err)
	}

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if len(report.PendingBringUp) != 1 || report.PendingBringUp[0].ID != ws.ID {
		t.Fatalf("PendingBringUp = %v, want the gated workspace, whose start raises its gate", report.PendingBringUp)
	}
	h.bringingMu.Lock()
	defer h.bringingMu.Unlock()
	if len(h.bringing) != 0 {
		t.Fatalf("bring-up marker edges = %v, want none for a workspace whose start runs no shim", h.bringing)
	}
}

// TestTheBootFinishesTheMovingMovesBeforeItReadsTheRegistry pins the moving
// moves' place: a workspace whose move stopped part way is read by no later
// step at the directory it left, so it is not closed as gone.
func TestTheBootFinishesTheMovingMovesBeforeItReadsTheRegistry(t *testing.T) {
	// Arrange: a workspace whose recorded directory a stopped move vacated.
	h := newHarness(t)
	dir := t.TempDir()
	ws := h.register(t, dir, sessionlock.StateFree)
	mustRemove(t, dir)
	moved := t.TempDir()
	h.finishMoves = func(ctx context.Context) {
		to := moved
		if err := h.db.Rename(ctx, ws.ID, "moved", &wsm.MoveTarget{Branch: "moved", Dir: to}); err != nil {
			t.Fatalf("Rename: %v", err)
		}
		if _, _, err := h.db.CompleteMove(ctx, ws.ID); err != nil {
			t.Fatalf("CompleteMove: %v", err)
		}
	}

	// Act
	report, err := h.seq.Run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Run: %v", err)
	}
	if got := h.moveFinishes.Load(); got != 1 {
		t.Fatalf("FinishMovingMoves calls = %d, want 1", got)
	}
	if slices.Contains(report.MissingDirClosed, ws.ID) || slices.Contains(report.MissingDirRestored, ws.ID) {
		t.Fatalf("report = %+v, want the moved workspace read at its new directory", report)
	}
}

// TestAMovingMovesFailureFailsTheBoot pins the step's one failure: owed moves
// that could not be listed fail the boot, recorded at ERROR.
func TestAMovingMovesFailureFailsTheBoot(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.moveFinishErr = errors.New("the owed moves could not be listed")

	// Act
	_, err := h.seq.Run(context.Background())

	// Assert
	if !errors.Is(err, h.moveFinishErr) {
		t.Fatalf("Run = %v, want the moving-moves failure", err)
	}
	if !h.hasRecord("error", "daemon.boot.run") {
		t.Fatal("the failed moving-moves step was not recorded at ERROR")
	}
}

// TestAJoiningDaemonFinishesNoMovingMove pins that a successor, which writes
// nothing, leaves the moving moves to the incumbent's next boot.
func TestAJoiningDaemonFinishesNoMovingMove(t *testing.T) {
	// Arrange
	h := newHarness(t, func(d *Deps, _ *harness) { d.JoiningAddress = "127.0.0.1:41111" })

	// Act
	if _, err := h.seq.Run(context.Background()); err != nil {
		t.Fatalf("Run: %v", err)
	}

	// Assert
	if got := h.moveFinishes.Load(); got != 0 {
		t.Fatalf("FinishMovingMoves calls = %d on a joining daemon, want 0", got)
	}
}
