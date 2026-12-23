package rollout

import (
	"context"
	"fmt"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/wsm"
)

// successorFaults answers the standing daemon-scoped successor faults.
func successorFaults(t *testing.T, h *harness) []wsm.Fault {
	t.Helper()
	open, err := h.db.OpenFaults(context.Background(), wsm.FaultScope{Kind: health.KindSuccessorSpawnFailed})
	if err != nil {
		t.Fatalf("OpenFaults: %v", err)
	}
	return open
}

func TestASuccessorThatTookOverFromADeploySaysUpdated(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.c.recordDeployTakeover(deployManifest)

	// Act
	takeOver(h)

	// Assert
	stated := h.progress.statements()
	if len(stated) != 1 || stated[0] == nil || stated[0].Phase != deployprogress.Updated {
		t.Fatalf("statements = %+v, want one updated", stated)
	}
}

func TestASuccessorSaysUpdatedFromAManifestItsWatcherHasNotReadYet(t *testing.T) {
	// Arrange: the deploy's manifest is on disk, and nothing has told the
	// controller the handover is a deploy's.
	h := newHarness(t)
	h.workspace(t)
	if err := h.c.writeManifest(context.Background(), deployManifest); err != nil {
		t.Fatalf("writeManifest: %v", err)
	}

	// Act
	takeOver(h)

	// Assert
	stated := h.progress.statements()
	if len(stated) != 1 || stated[0] == nil || stated[0].Phase != deployprogress.Updated {
		t.Fatalf("statements = %+v, want one updated", stated)
	}
}

func TestTheUpdatedLineNotesAStaleShimRegisteredBehindItsWork(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws := staleReported(t, h)
	h.freeness.SetFree(ws, false)
	h.c.recordDeployTakeover(deployManifest)

	// Act
	takeOver(h)

	// Assert
	stated := h.progress.statements()
	if len(stated) != 1 {
		t.Fatalf("statements = %+v, want one updated", stated)
	}
	notes := stated[0].Notes[ws]
	if len(notes) != 1 || notes[0] != deployprogress.ShimWhenIdle {
		t.Fatalf("notes = %v, want shim_when_idle on the busy stale workspace", stated[0].Notes)
	}
}

func TestATakeoverThatWasNoDeploysSaysNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)

	// Act
	takeOver(h)

	// Assert
	if stated := h.progress.statements(); len(stated) != 0 {
		t.Fatalf("statements = %+v, want none: no deploy wrote the manifest", stated)
	}
}

func TestTheDeployStoryIsFinishedOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.c.recordDeployTakeover(deployManifest)
	takeOver(h)

	// Act
	takeOver(h)

	// Assert
	if stated := h.progress.statements(); len(stated) != 1 {
		t.Fatalf("statements = %d, want exactly one updated", len(stated))
	}
}

func TestTheManifestAHandoverWritesNamesTheDeploy(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)

	// Act
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err != nil {
		t.Fatalf("HandOver: %v", err)
	}

	// Assert
	m, found, err := ReadManifest(h.c.deps.IntentManifest)
	if err != nil || !found || !m.Deploy {
		t.Fatalf("manifest = (%+v, found %v, %v), want one naming the deploy", m, found, err)
	}
}

func TestASuccessorThatWillNotStartIsAFault(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
	}{
		{"its spawn fails", func(h *harness) { h.spawner.err = errFake }},
		{"it never proves it is serving", func(h *harness) { h.spawner.readyErr = errFake }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.workspace(t)
			tc.arrange(h)

			// Act
			_, err := h.c.HandOver(context.Background(), unforcedAsk)

			// Assert
			if err == nil {
				t.Fatalf("HandOver succeeded through the failure")
			}
			open := successorFaults(t, h)
			if len(open) != 1 || open[0].Workspace != nil {
				t.Fatalf("faults = %+v, want one daemon-scoped successor_spawn_failed", open)
			}
		})
	}
}

func TestASuccessorThatServesClosesTheStandingFault(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.spawner.readyErr = errFake
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err == nil {
		t.Fatalf("the first HandOver succeeded")
	}
	h.spawner.readyErr = nil

	// Act
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err != nil {
		t.Fatalf("HandOver: %v", err)
	}

	// Assert
	if open := successorFaults(t, h); len(open) != 0 {
		t.Fatalf("faults = %+v, want the successor fault closed", open)
	}
}

// A LATER FAILED HANDOVER SUPERSEDES THE STANDING FAULT: failures never pile
// up, and the one that stands is the latest.
func TestALaterFailedHandoverSupersedesTheStandingFault(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.spawner.readyErr = errFake
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err == nil {
		t.Fatalf("the first HandOver succeeded")
	}
	first := successorFaults(t, h)
	if len(first) != 1 {
		t.Fatalf("faults after the first failure = %+v, want one", first)
	}

	// Act
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err == nil {
		t.Fatalf("the second HandOver succeeded")
	}

	// Assert
	open := successorFaults(t, h)
	if len(open) != 1 || open[0].ID == first[0].ID {
		t.Fatalf("faults = %+v, want only the second failure's fault standing", open)
	}
}

// A SERVING SUCCESSOR IS THE RECOVERY EDGE of every daemon-scoped fault whose
// lifetime ends there (health/lifetime.go), and of no workspace's.
func TestAServingSuccessorClosesTheDaemonFaultsWhoseLifetimeEndsThere(t *testing.T) {
	tests := []struct {
		name      string
		kind      string
		workspace bool
		closes    bool
	}{
		{"an unclaimed handover", health.KindAdoptionWindowExpired, false, true},
		{"a workspace the incumbent took back waits for its own attach", health.KindAdoptionWindowExpired, true, false},
		{"a missing prompts directory waits for a served brief", health.KindPromptsDirMissing, false, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			ws, _ := h.workspace(t)
			fault := wsm.Fault{Kind: tt.kind}
			if tt.workspace {
				fault.Workspace = &ws
			}
			id, err := h.db.OpenFault(context.Background(), fault)
			if err != nil {
				t.Fatalf("OpenFault: %v", err)
			}

			// Act
			h.c.closeSuccessorFaults(context.Background(), nil)
			open, err := h.db.OpenFaults(context.Background(), wsm.FaultScope{Kind: tt.kind})

			// Assert
			if err != nil {
				t.Fatalf("OpenFaults: %v", err)
			}
			stands := false
			for _, f := range open {
				stands = stands || f.ID == id
			}
			if closed := !stands; closed != tt.closes {
				t.Fatalf("%s closed = %v, want %v", tt.kind, closed, tt.closes)
			}
		})
	}
}

func TestAHandoverThatCannotFinishTakesTheLineDown(t *testing.T) {
	// Arrange: the transfer fails and its take-back does too.
	h := newHarness(t)
	h.workspace(t)
	failTransferUncleanly(h)

	// Act
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err != nil {
		t.Fatalf("HandOver: %v", err)
	}
	h.registry.wait()
	h.c.handoverDone.Wait()

	// Assert
	stated := h.progress.statements()
	if len(stated) != 1 || stated[0] != nil {
		t.Fatalf("statements = %+v, want the line taken down", stated)
	}
}

func TestARestartThatCannotFinishTakesTheLineDown(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.spawner.replacementErr = errFake

	// Act
	runRestart(t, h)

	// Assert
	stated := h.progress.statements()
	if len(stated) != 1 || stated[0] != nil {
		t.Fatalf("statements = %+v, want the line taken down", stated)
	}
}

func TestNewRefusesAMissingProgressSink(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deps := h.c.deps
	deps.Progress = nil

	// Act
	_, err := New(deps)

	// Assert
	if err == nil {
		t.Fatalf("New accepted a controller with no progress sink")
	}
}

// ---- the landing reports a takeover and a fresh boot pay ----

func TestATakeoverPaysTheCoveredReportsAfterItJudgedTheAdoptedShims(t *testing.T) {
	// Arrange: an adopted shim on an older build.
	h := newHarness(t)
	staleReported(t, h)

	// Act
	takeOver(h)

	// Assert: one payment of the covered reports, after the stale shim's
	// bounce was asked.
	paid := h.reports.payments()
	if len(paid) != 1 || !paid[0].coveredOnly || paid[0].deployErr != nil || paid[0].bouncesAsked != 1 {
		t.Fatalf("payments = %+v, want the covered reports paid once, after the bounce was asked", paid)
	}
}

func TestAFreshBootJudgesEveryLiveShimThenPaysEveryReport(t *testing.T) {
	// Arrange
	h := newHarness(t)
	staleReported(t, h)

	// Act
	h.c.SettleBoot(context.Background())

	// Assert
	paid := h.reports.payments()
	if len(paid) != 1 || paid[0].coveredOnly || paid[0].deployErr != nil || paid[0].bouncesAsked != 1 {
		t.Fatalf("payments = %+v, want every report paid once, after the stale shim's bounce was asked", paid)
	}
}

func TestAFreshBootThatCannotListItsWorkspacesStillPaysTheReports(t *testing.T) {
	// Arrange: the report is owed whatever the judgement found; what the
	// boot runs carries every landing before it.
	h := newHarness(t)
	h.workspace(t)
	h.db.Close()

	// Act
	h.c.SettleBoot(context.Background())

	// Assert
	if paid := h.reports.payments(); len(paid) != 1 {
		t.Fatalf("payments = %+v, want one", paid)
	}
	if !hasRecord(h, opStaleness, "error", "could not list the workspaces to check for stale shims") {
		t.Fatalf("records = %+v, want the failed listing at ERROR", h.log.Records())
	}
}

func TestAFreshBootThatStandsDownBeforeJudgingSaysSoAtInfo(t *testing.T) {
	// Arrange: the daemon is standing down as the boot settles.
	h := newHarness(t)
	h.workspace(t)
	h.endLifetime()

	// Act
	h.c.SettleBoot(context.Background())

	// Assert
	if !hasRecord(h, opStaleness, "info", "the daemon stood down before the shims were judged against the installed build") {
		t.Fatalf("records = %+v, want the stand-down at INFO", h.log.Records())
	}
	if hasRecord(h, opStaleness, "error", "could not list the workspaces to check for stale shims") {
		t.Fatal("a stand-down was recorded as a failed listing at ERROR")
	}
}

// deployTimings answers the deploy phases a successor timed, each as
// phase=seconds.
func deployTimings(h *harness) []string {
	var out []string
	for _, o := range h.restarts.Of(restarttiming.Deploy) {
		out = append(out, fmt.Sprintf("%s=%v", o.Phase(), o.Seconds()))
	}
	return out
}

func TestASuccessorTimesTheDeployItTookOverFrom(t *testing.T) {
	tests := []struct {
		name     string
		manifest *Manifest
		want     []string
	}{
		{name: "a deploy's manifest times its handover and the whole deploy", manifest: &deployManifest, want: []string{"handover=20", "total=60"}},
		{name: "a deploy a landing waited 30s for times the landing's whole stretch too", manifest: withQueued(deployManifest, 30*time.Second),
			want: []string{"handover=20", "total=60", "landed_total=90"}},
		{name: "a manifest that does not say when the deploy began times nothing", manifest: &Manifest{Deploy: true, WrittenAt: instant}},
		{name: "a takeover no deploy asked for times nothing"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.workspace(t)
			if tc.manifest != nil {
				h.c.recordDeployTakeover(*tc.manifest)
			}

			// Act
			takeOver(h)

			// Assert
			if got := strings.Join(deployTimings(h), ","); got != strings.Join(tc.want, ",") {
				t.Fatalf("timed = %s, want %s", got, strings.Join(tc.want, ","))
			}
		})
	}
}

func TestAnUntimedDeployTakeoverSaysWhy(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.c.recordDeployTakeover(Manifest{Deploy: true, WrittenAt: instant})

	// Act
	takeOver(h)

	// Assert
	for _, r := range h.log.Records() {
		if r.Operation == opProgress && strings.Contains(r.Message, "is not timed") {
			return
		}
	}
	t.Fatalf("records = %+v, want the untimed deploy said", h.log.Records())
}

// ---- the deploy's hot reload ----

// toldHas reports whether EVENTS holds EVENT.
func toldHas(events []string, event string) bool {
	for _, e := range events {
		if e == event {
			return true
		}
	}
	return false
}

func TestASuccessorTakesTheDeploysHotReloadFromItsManifestOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	m := deployManifest
	m.HotReload = []byte("card")

	// Act
	h.c.recordDeployTakeover(m)
	h.c.recordDeployTakeover(m)

	// Assert
	if got := h.hotReload.told(); strings.Join(got, ",") != "resume:card" {
		t.Fatalf("told %v, want the card resumed once", got)
	}
}

func TestATakeoverFromADeployDrawsItsHotReloadThenJudgesItsShims(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	h.c.recordDeployTakeover(deployManifest)

	// Act
	takeOver(h)

	// Assert
	told := h.hotReload.told()
	took, judged := indexOf(told, "took_over"), indexOf(told, "shims_judged")
	if took < 0 || judged < took {
		t.Fatalf("told %v, want took_over then shims_judged", told)
	}
}

func TestATakeoverThatWasNoDeploysTellsTheHotReloadNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)

	// Act
	takeOver(h)

	// Assert
	if toldHas(h.hotReload.told(), "took_over") {
		t.Fatalf("told %v, want no takeover told for no deploy", h.hotReload.told())
	}
}

func TestAHandoverThatCannotFinishFailsItsHotReload(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	failTransferUncleanly(h)

	// Act
	if _, err := h.c.HandOver(context.Background(), unforcedAsk); err != nil {
		t.Fatalf("HandOver: %v", err)
	}
	h.registry.wait()
	h.c.handoverDone.Wait()

	// Assert
	if got := h.hotReload.told(); !toldHas(got, "handover_failed:the daemon's handover could not finish: workspaces did not transfer") &&
		!toldHas(got, "handover_failed:the daemon's handover could not finish: workspaces were reclaimed") {
		t.Fatalf("told %v, want the handover's failure", got)
	}
}

func TestTheManifestCarriesTheDeploysHotReload(t *testing.T) {
	tests := []struct {
		name string
		run  func(t *testing.T, h *harness, ask Ask)
	}{
		{"a handover", func(t *testing.T, h *harness, ask Ask) {
			if _, err := h.c.HandOver(context.Background(), ask); err != nil {
				t.Fatalf("HandOver: %v", err)
			}
		}},
		{"a restart", func(t *testing.T, h *harness, ask Ask) {
			if _, err := h.c.Restart(context.Background(), ask); err != nil {
				t.Fatalf("Restart: %v", err)
			}
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.workspace(t)
			ask := unforcedAsk
			ask.HotReload = []byte("card")

			// Act
			tc.run(t, h, ask)

			// Assert
			m, found, err := ReadManifest(h.c.deps.IntentManifest)
			if err != nil || !found || string(m.HotReload) != "card" {
				t.Fatalf("manifest = (%+v, found %v, %v), want the card carried", m, found, err)
			}
		})
	}
}

func TestNewRefusesAMissingHotReload(t *testing.T) {
	// Arrange
	deps := newHarness(t).c.deps
	deps.HotReload = nil

	// Act
	_, err := New(deps)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "hot reload tracker is required") {
		t.Fatalf("New = %v, want the missing hot reload refused", err)
	}
}

// withQueued is manifest m carrying the wait of the landing that asked for its
// deploy.
func withQueued(m Manifest, queued time.Duration) *Manifest {
	m.DeployQueued = queued
	return &m
}

func TestAHandoverWritesItsLandingsWaitIntoItsManifest(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t)
	ask := unforcedAsk
	ask.Queued = 12 * time.Second

	// Act
	if _, err := h.c.HandOver(context.Background(), ask); err != nil {
		t.Fatalf("HandOver: %v", err)
	}

	// Assert
	m, found, err := ReadManifest(h.c.deps.IntentManifest)
	if err != nil || !found {
		t.Fatalf("ReadManifest = found %v, %v; want the handover's manifest", found, err)
	}
	if m.DeployQueued != 12*time.Second {
		t.Fatalf("manifest DeployQueued = %v, want the ask's 12s", m.DeployQueued)
	}
}
