package runtimemetrics

import (
	"regexp"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/powerlabels"
	"zettel/daemon/internal/powerlabels/powerlabelstest"
	"zettel/daemon/internal/restarttiming"
)

// observeEveryDeploymentSeries drives one observation into each deployment
// series (the restart family and every zettel_deploy_ series).
func observeEveryDeploymentSeries(s *Surface) {
	s.ObserveRestart(restarttiming.OfWorkspaceStart("ws1", restarttiming.StartFresh, restarttiming.StartBoot, restarttiming.OK, time.Second))
	s.ObserveAffected(restarttiming.OfAffected(restarttiming.AffectedHost, restarttiming.ReconnectCold, 3))
	s.ObserveDeployCheckSpan("zettel", "total", "approved", time.Minute)
	s.ObserveDeployCheckChain("zettel", "approved", 1, time.Minute)
	s.ObserveRemediation("zettel", "landed", time.Minute)
	s.ObserveRemediationGateRounds("zettel", "landed", 1)
	s.ObserveLeadTurnTokens("assessing", "output", 3000)
	s.ObserveLeadCompaction("compacted", time.Second)
	s.ObserveLeadActivity("testing", "passed", time.Second)
	s.ObserveDeployHold(time.Minute)
	s.CountLeadRun("finished_remediation")
}

// deploymentSeriesLine matches every sample line of a deployment series
// except the one gauge that is a state, not a measurement of a deploy.
var deploymentSeriesLine = regexp.MustCompile(`(?m)^(zettel_(?:restart_[a-z_]+|workspace_restart_last_seconds|deploy_[a-z_]+))(?:\{[^}]*\})? `)

func TestEveryDeploymentSeriesCarriesBothPowerLabels(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)
	power := powerlabelstest.AC()
	power.Labels = powerlabels.Labels{Source: "battery", Mode: powerlabels.ModeLow}
	s.power = power
	s.restarts.power = power

	// Act
	observeEveryDeploymentSeries(s)
	body := scrape(t, s)

	// Assert
	seen := 0
	for _, line := range strings.Split(body, "\n") {
		m := deploymentSeriesLine.FindStringSubmatch(line)
		if m == nil || m[1] == "zettel_deploy_remediations_in_a_row" {
			continue
		}
		seen++
		if !strings.Contains(line, `power_source="battery"`) || !strings.Contains(line, `power_mode="low"`) {
			t.Errorf("%s lacks both power labels: %s", m[1], line)
		}
	}
	if seen == 0 {
		t.Fatalf("no deployment series was scraped:\n%s", body)
	}
}

func TestADeploymentSeriesSplitsWhenThePowerChanges(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)
	power := powerlabelstest.AC()
	s.power, s.restarts.power = power, power

	// Act
	s.ObserveRemediation("zettel", "landed", time.Minute)
	power.Labels = powerlabels.Labels{Source: "battery", Mode: powerlabels.ModeHigh}
	s.ObserveRemediation("zettel", "landed", 2*time.Minute)
	body := scrape(t, s)

	// Assert
	mustContain(t, body,
		`zettel_deploy_remediation_seconds_count{outcome="landed",power_mode="standard",power_source="ac",repository="zettel"} 1`,
		`zettel_deploy_remediation_seconds_count{outcome="landed",power_mode="high",power_source="battery",repository="zettel"} 1`,
	)
}

func TestAWorkspacesLatestRestartStaysOneSeriesWhenThePowerChanges(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)
	power := powerlabelstest.AC()
	s.restarts.power = power

	// Act
	s.ObserveRestart(restarttiming.OfWorkspaceStart("ws1", restarttiming.StartFresh, restarttiming.StartBoot, restarttiming.OK, 9*time.Second))
	power.Labels = powerlabels.Labels{Source: "battery", Mode: powerlabels.ModeLow}
	s.ObserveRestart(restarttiming.OfWorkspaceStart("ws1", restarttiming.StartFresh, restarttiming.StartBoot, restarttiming.OK, 3*time.Second))
	body := scrape(t, s)

	// Assert
	mustContain(t, body, `zettel_workspace_restart_last_seconds{phase="start",power_mode="low",power_source="battery",restart="workspace_start",workspace="ws1"} 3`)
	if n := strings.Count(body, "zettel_workspace_restart_last_seconds{"); n != 1 {
		t.Fatalf("a workspace's latest duration is %d series, want 1:\n%s", n, body)
	}
}
