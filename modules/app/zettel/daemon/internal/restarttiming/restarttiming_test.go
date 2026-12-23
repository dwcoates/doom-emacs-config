package restarttiming_test

import (
	"errors"
	"testing"
	"time"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/restarttiming/restarttimingtest"
)

func TestConstructorsLabelEachRestart(t *testing.T) {
	ws := ids.WorkspaceID("w1")
	cases := []struct {
		name      string
		got       restarttiming.Observation
		restart   restarttiming.Restart
		phase     string
		cause     string
		outcome   restarttiming.Outcome
		workspace ids.WorkspaceID
		seconds   float64
	}{
		{"deploy", restarttiming.OfDeploy(restarttiming.DeployBuild, restarttiming.OK, 2*time.Second), restarttiming.Deploy, "build", "", restarttiming.OK, "", 2},
		{"boot", restarttiming.OfBoot(restarttiming.BootServing, restarttiming.BootSuccessor, 1500*time.Millisecond), restarttiming.DaemonBoot, "serving", "successor", restarttiming.OK, "", 1.5},
		{"service", restarttiming.OfService(restarttiming.Store, restarttiming.Failed, time.Second), restarttiming.ServiceRestart, "store", "", restarttiming.Failed, "", 1},
		{"workspace start", restarttiming.OfWorkspaceStart(ws, restarttiming.StartWake, restarttiming.StartTakeover, restarttiming.OK, 3*time.Second), restarttiming.WorkspaceStart, "wake", "takeover", restarttiming.OK, ws, 3},
		{"shim restart", restarttiming.OfShimRestart(ws, restarttiming.ShimResume, "build_stale", restarttiming.OK, 4*time.Second), restarttiming.ShimRestart, "resume", "build_stale", restarttiming.OK, ws, 4},
		{"transfer", restarttiming.OfTransfer(ws, restarttiming.TransferRun, restarttiming.OK, 250*time.Millisecond), restarttiming.Transfer, "run", "", restarttiming.OK, ws, 0.25},
		{"editor start", restarttiming.OfEditorStart(restarttiming.EditorFirstTab, restarttiming.EditorRunning, 7*time.Second), restarttiming.EditorStart, "first_tab", "running", restarttiming.OK, "", 7},
		{"reconnect wave", restarttiming.OfReconnectWave(restarttiming.ReconnectHost, restarttiming.WaveLast, restarttiming.ReconnectSuccessor, 6*time.Second), restarttiming.ReconnectWave, "host_last", "successor", restarttiming.OK, "", 6},
		{"deploy build step", restarttiming.OfBuildStep("webapp", restarttiming.Failed, 9*time.Second), restarttiming.DeployBuildStep, "webapp", "", restarttiming.Failed, "", 9},
		{"deploy setup glue", restarttiming.OfDeploy(restarttiming.DeploySetup, restarttiming.OK, time.Second), restarttiming.Deploy, "setup", "", restarttiming.OK, "", 1},
		{"deploy gap", restarttiming.OfDeploy(restarttiming.DeployGap, restarttiming.OK, 3*time.Second), restarttiming.Deploy, "gap", "", restarttiming.OK, "", 3},
		{"deploy queued", restarttiming.OfDeploy(restarttiming.DeployQueued, restarttiming.OK, 4*time.Second), restarttiming.Deploy, "queued", "", restarttiming.OK, "", 4},
		{"deploy landed total", restarttiming.OfDeploy(restarttiming.DeployLandedTotal, restarttiming.OK, 5*time.Second), restarttiming.Deploy, "landed_total", "", restarttiming.OK, "", 5},
		{"deploy install step", restarttiming.OfInstallStep("shim-lock", restarttiming.Failed, 2*time.Second), restarttiming.DeployInstallStep, "shim-lock", "", restarttiming.Failed, "", 2},
		{"deploy decide step", restarttiming.OfDeployDecide(restarttiming.DecideShimJudgement, restarttiming.OK, 6*time.Second), restarttiming.DeployDecideStep, "shim_judgement", "", restarttiming.OK, "", 6},
		{"launcher service", restarttiming.OfService(restarttiming.Launcher, restarttiming.OK, 2*time.Second), restarttiming.ServiceRestart, "launcher", "", restarttiming.OK, "", 2},
		{"persistent-wifi service", restarttiming.OfService(restarttiming.PersistentWifi, restarttiming.OK, 2*time.Second), restarttiming.ServiceRestart, "persistent_wifi", "", restarttiming.OK, "", 2},
		{"session start", restarttiming.OfSessionStart(ws, restarttiming.SessionVendor, restarttiming.SessionWake, restarttiming.Failed, 5*time.Second), restarttiming.SessionStart, "vendor", "wake", restarttiming.Failed, ws, 5},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			o := tc.got

			// Assert
			if o.Restart() != tc.restart || o.Phase() != tc.phase || o.Cause() != tc.cause ||
				o.Outcome() != tc.outcome || o.Workspace() != tc.workspace || o.Seconds() != tc.seconds {
				t.Fatalf("observation = %+v, want restart %s phase %s cause %q outcome %s workspace %q seconds %v",
					o, tc.restart, tc.phase, tc.cause, tc.outcome, tc.workspace, tc.seconds)
			}
		})
	}
}

func TestEveryDeployDecideStepAndServiceHasItsOwnLabel(t *testing.T) {
	// Arrange
	decide := []restarttiming.DecideStep{restarttiming.DecideLayout, restarttiming.DecideHandoverAccepted,
		restarttiming.DecideShimJudgement, restarttiming.DecideWebappReload, restarttiming.DecideElispPush}
	services := []restarttiming.Service{restarttiming.Store, restarttiming.Sidecar, restarttiming.Holder, restarttiming.Learn,
		restarttiming.Tests, restarttiming.PersistentWifi, restarttiming.Watcher, restarttiming.Login, restarttiming.Chessboard,
		restarttiming.NewsDigest, restarttiming.Resources, restarttiming.Launcher}

	// Act
	seen := map[string]bool{}
	for _, s := range decide {
		seen["decide:"+string(s)] = true
	}
	for _, s := range services {
		seen["service:"+string(s)] = true
	}

	// Assert
	if len(seen) != len(decide)+len(services) {
		t.Fatalf("labels collide: %v", seen)
	}
}

func TestNegativeDurationPanics(t *testing.T) {
	// Arrange
	defer func() {
		if recover() == nil {
			t.Fatal("a negative duration did not panic")
		}
	}()

	// Act
	restarttiming.OfDeploy(restarttiming.DeployTotal, restarttiming.OK, -time.Millisecond)
}

func TestOutcomeOf(t *testing.T) {
	cases := []struct {
		name string
		err  error
		want restarttiming.Outcome
	}{
		{"nil is ok", nil, restarttiming.OK},
		{"an error is failed", errors.New("boom"), restarttiming.Failed},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if got := restarttiming.OutcomeOf(tc.err); got != tc.want {
				t.Fatalf("OutcomeOf(%v) = %s, want %s", tc.err, got, tc.want)
			}
		})
	}
}

func TestABootTimerTimesEachPhaseFromTheProcessStart(t *testing.T) {
	// Arrange
	started := time.Date(2026, 10, 19, 12, 0, 0, 0, time.UTC)
	now := started
	var rec restarttimingtest.Recorder
	timer := restarttiming.NewBootTimer(&rec, restarttiming.BootSuccessor, started, func() time.Time { return now })

	// Act
	now = started.Add(2 * time.Second)
	timer.Reached(restarttiming.BootClaim)
	now = started.Add(5 * time.Second)
	timer.Reached(restarttiming.BootServing)

	// Assert
	got := rec.Observations()
	if len(got) != 2 ||
		got[0].Phase() != "claim" || got[0].Seconds() != 2 || got[0].Cause() != "successor" ||
		got[1].Phase() != "serving" || got[1].Seconds() != 5 {
		t.Fatalf("observations = %+v, want claim at 2s and serving at 5s, both successor", got)
	}
}

func TestNoWindowsMeasuresNothingAndClosesQuietly(t *testing.T) {
	// Act
	closeWindow := restarttiming.NoWindows{}.OpenWindow(restarttiming.DaemonBoot, "sessions_up", time.Minute)

	// Assert: closing it twice is no fault.
	closeWindow()
	closeWindow()
}

func TestOfAffectedStatesWhatWasCounted(t *testing.T) {
	// Act
	a := restarttiming.OfAffected(restarttiming.AffectedShim, restarttiming.ReconnectSuccessor, 12)

	// Assert
	if a.Kind() != restarttiming.AffectedShim || a.Cause() != restarttiming.ReconnectSuccessor || a.Count() != 12 {
		t.Fatalf("affected = %v %v %v, want shim successor 12", a.Kind(), a.Cause(), a.Count())
	}
}

func TestAStartViaNamesItsRestartCause(t *testing.T) {
	cases := []struct {
		via    restarttiming.StartVia
		want   restarttiming.ReconnectCause
		wantOK bool
	}{
		{restarttiming.StartBoot, restarttiming.ReconnectCold, true},
		{restarttiming.StartTakeover, restarttiming.ReconnectSuccessor, true},
		{restarttiming.StartVia("editor"), "", false},
	}
	for _, tc := range cases {
		t.Run(string(tc.via), func(t *testing.T) {
			got, ok := tc.via.RestartCause()
			if got != tc.want || ok != tc.wantOK {
				t.Fatalf("RestartCause() = %q, %v, want %q, %v", got, ok, tc.want, tc.wantOK)
			}
		})
	}
}
