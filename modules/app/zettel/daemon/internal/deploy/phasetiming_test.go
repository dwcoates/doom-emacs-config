package deploy

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/restarttiming"
)

// phaseSeconds answers the seconds of the one observation of deploy phase p,
// failing the test when there is not exactly one.
func phaseSeconds(t *testing.T, h *harness, p restarttiming.DeployPhase) float64 {
	t.Helper()
	var got []float64
	for _, o := range h.restarts.Of(restarttiming.Deploy) {
		if o.Phase() == string(p) {
			got = append(got, o.Seconds())
		}
	}
	if len(got) != 1 {
		t.Fatalf("deploy phase %s observed %v, want exactly one", p, got)
	}
	return got[0]
}

// phaseAbsent fails the test when deploy phase p was observed.
func phaseAbsent(t *testing.T, h *harness, p restarttiming.DeployPhase) {
	t.Helper()
	for _, o := range h.restarts.Of(restarttiming.Deploy) {
		if o.Phase() == string(p) {
			t.Fatalf("deploy phase %s observed (%v s), want none", p, o.Seconds())
		}
	}
}

func TestADeployTimesItsSetupBuildAndGlueApart(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		phase   restarttiming.DeployPhase
		want    float64
	}{
		{"the landing reports covered before the build are the setup", func(h *harness) {
			h.reports.onCover = func() { h.wifiAsks.clock.advance(2 * time.Second) }
		}, restarttiming.DeploySetup, 2},
		{"the build's own time is the build, setup excluded", func(h *harness) {
			h.reports.onCover = func() { h.wifiAsks.clock.advance(2 * time.Second) }
			h.builder.during = func() { h.wifiAsks.clock.advance(5 * time.Second) }
		}, restarttiming.DeployBuild, 5},
		{"time after the decision is the gap", func(h *harness) {
			h.d.deps.Deployed = func() { h.wifiAsks.clock.advance(7 * time.Second) }
		}, restarttiming.DeployGap, 7},
		{"the total covers every phase and the gap", func(h *harness) {
			h.reports.onCover = func() { h.wifiAsks.clock.advance(2 * time.Second) }
			h.builder.during = func() { h.wifiAsks.clock.advance(5 * time.Second) }
			h.d.deps.Deployed = func() { h.wifiAsks.clock.advance(7 * time.Second) }
		}, restarttiming.DeployTotal, 14},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)

			// Act
			if _, err := h.d.Deploy(context.Background(), false); err != nil {
				t.Fatalf("Deploy: %v", err)
			}

			// Assert
			if got := phaseSeconds(t, h, tc.phase); got != tc.want {
				t.Fatalf("phase %s = %vs, want %vs", tc.phase, got, tc.want)
			}
		})
	}
}

func TestAMovingDeploysGapEndsWithItsDecision(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.d.deps.DaemonBuild = hashOf(t, theOld.daemon)
	h.rollout.onHandOver = func() { h.wifiAsks.clock.advance(4 * time.Second) }

	// Act
	if _, err := h.d.Deploy(context.Background(), false); err != nil {
		t.Fatalf("Deploy: %v", err)
	}

	// Assert: the handover's acceptance is inside decide, so nothing is left over.
	if got := phaseSeconds(t, h, restarttiming.DeployDecide); got != 4 {
		t.Fatalf("decide = %vs, want 4s", got)
	}
	if got := phaseSeconds(t, h, restarttiming.DeployGap); got != 0 {
		t.Fatalf("gap = %vs, want 0s: every second is in a phase", got)
	}
	phaseAbsent(t, h, restarttiming.DeployTotal)
}

func TestALandingsWaitAndWholeStretchAreTimed(t *testing.T) {
	tests := []struct {
		name         string
		landedBefore time.Duration
		wantQueued   bool
	}{
		{"a landing that waited three seconds", 3 * time.Second, true},
		{"a deploy no landing asked for has no wait", 0, false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if tc.landedBefore > 0 {
				h.d.landedAt = h.wifiAsks.clock.Now().Add(-tc.landedBefore)
			}
			h.builder.during = func() { h.wifiAsks.clock.advance(5 * time.Second) }

			// Act
			if _, err := h.d.Deploy(context.Background(), false); err != nil {
				t.Fatalf("Deploy: %v", err)
			}

			// Assert
			if !tc.wantQueued {
				phaseAbsent(t, h, restarttiming.DeployQueued)
				phaseAbsent(t, h, restarttiming.DeployLandedTotal)
				return
			}
			if got := phaseSeconds(t, h, restarttiming.DeployQueued); got != 3 {
				t.Fatalf("queued = %vs, want 3s", got)
			}
			if got := phaseSeconds(t, h, restarttiming.DeployLandedTotal); got != 8 {
				t.Fatalf("landed_total = %vs, want 8s: the wait plus the 5s deploy", got)
			}
			if !h.d.landedAt.IsZero() {
				t.Fatalf("landedAt = %v after the covering deploy committed, want zero", h.d.landedAt)
			}
		})
	}
}

func TestALandingArrivingDuringADeployKeepsItsFirstInstant(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.d.running = true
	first := h.wifiAsks.clock.Now()

	// Act
	h.d.Landed(context.Background(), nil)
	h.wifiAsks.clock.advance(10 * time.Second)
	h.d.Landed(context.Background(), nil)

	// Assert
	if !h.d.landedAt.Equal(first) {
		t.Fatalf("landedAt = %v, want the first landing's %v", h.d.landedAt, first)
	}
}

func TestAMovingDeployCarriesItsLandingsWaitToTheSuccessor(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.d.deps.DaemonBuild = hashOf(t, theOld.daemon)
	h.d.landedAt = h.wifiAsks.clock.Now().Add(-6 * time.Second)

	// Act
	if _, err := h.d.Deploy(context.Background(), false); err != nil {
		t.Fatalf("Deploy: %v", err)
	}

	// Assert
	if len(h.rollout.asks) != 1 || h.rollout.asks[0].Queued != 6*time.Second {
		t.Fatalf("asks = %+v, want one carrying the 6s wait", h.rollout.asks)
	}
}

func TestADeployWhosePhasesOutlastItsTotalRecordsItsGapAsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.d.timeGap(time.Second, 2*time.Second)

	// Assert
	phaseAbsent(t, h, restarttiming.DeployGap)
	if !logged(h.log, "error", opDeploy, "timed phases outlast its total") {
		t.Fatalf("records = %+v, want the error record", h.log.Records())
	}
}

func decideSteps(h *harness) []string {
	var out []string
	for _, o := range h.restarts.Of(restarttiming.DeployDecideStep) {
		out = append(out, o.Phase()+":"+string(o.Outcome()))
	}
	return out
}

func TestEachDecideStepIsTimed(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		want    string
	}{
		{"a daemon that stays judges its shims, pushes the webapp and the elisp", func(*testing.T, *harness) {},
			"shim_judgement:ok,webapp_reload:ok,elisp_push:ok"},
		{"a daemon that moves reads its layout and has its handover accepted", func(t *testing.T, h *harness) {
			h.d.deps.DaemonBuild = hashOf(t, theOld.daemon)
		}, "layout:ok,handover_accepted:ok,elisp_push:ok"},
		{"a restart across a layout has its acceptance timed", func(t *testing.T, h *harness) {
			h.d.deps.DaemonBuild = hashOf(t, theOld.daemon)
			h.freshLayout = runningLayout + 1
		}, "layout:ok,handover_accepted:ok,elisp_push:ok"},
		{"a refused handover is a failed acceptance, and no elisp is pushed", func(t *testing.T, h *harness) {
			h.d.deps.DaemonBuild = hashOf(t, theOld.daemon)
			h.rollout.handErr = errors.New("refused")
		}, "layout:ok,handover_accepted:failed"},
		{"an unreadable layout is a failed layout step", func(t *testing.T, h *harness) {
			h.d.deps.DaemonBuild = hashOf(t, theOld.daemon)
			h.layoutErr = errors.New("no layout")
		}, "layout:failed"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(t, h)

			// Act
			_, _ = h.d.Deploy(context.Background(), false)

			// Assert
			if got := strings.Join(decideSteps(h), ","); got != tc.want {
				t.Fatalf("decide steps = %s, want %s", got, tc.want)
			}
		})
	}
}

func installSteps(h *harness) []string {
	var out []string
	for _, o := range h.restarts.Of(restarttiming.DeployInstallStep) {
		out = append(out, o.Phase()+":"+string(o.Outcome()))
	}
	return out
}

func TestEachInstalledArtifactIsTimedByItsName(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.d.Deploy(context.Background(), false); err != nil {
		t.Fatalf("Deploy: %v", err)
	}

	// Assert: every artifact whose content differs from the installed one is
	// timed, and one the install found current is not.
	got := installSteps(h)
	for _, want := range []string{"shim:ok", "daemon:ok"} {
		if !slices.Contains(got, want) {
			t.Fatalf("install steps = %v, want %s among them", got, want)
		}
	}
	for _, step := range got {
		if strings.HasSuffix(step, ":failed") {
			t.Fatalf("install steps = %v, want none failed", got)
		}
	}
}

func TestAFailedArtifactInstallIsTimedAsFailed(t *testing.T) {
	// Arrange: the live daemon binary's directory is read-only.
	h := newHarness(t)
	dir := filepath.Dir(h.live.DaemonBin())
	if err := os.Chmod(dir, 0o555); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = os.Chmod(dir, 0o755) })

	// Act
	_, err := h.d.Deploy(context.Background(), false)

	// Assert
	if err == nil {
		t.Fatal("Deploy succeeded over a read-only install directory")
	}
	if got := installSteps(h); !slices.Contains(got, "daemon:failed") {
		t.Fatalf("install steps = %v, want the daemon's failed install", got)
	}
}
