package runtimemetrics

import (
	"testing"
	"time"
)

func TestMergeStagesAreServed(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)

	// Act
	s.ObserveMergeStep("agent-repl", "testing", 90*time.Second)
	s.ObserveMergeSpan("agent-repl", "total", "landed", 4*time.Minute)
	body := scrape(t, s)

	// Assert
	mustContain(t, body,
		`agentrepl_merge_step_seconds_bucket{repository="agent-repl",step="testing",le="120"} 1`,
		`agentrepl_merge_step_seconds_count{repository="agent-repl",step="testing"} 1`,
		`agentrepl_merge_seconds_bucket{outcome="landed",repository="agent-repl",span="total",le="300"} 1`,
		`agentrepl_merge_seconds_count{outcome="landed",repository="agent-repl",span="total"} 1`,
	)
}

func TestDeployChecksAreServed(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)

	// Act
	s.ObserveDeployCheckSpan("agent-repl", "assessment", "redeployed", 8*time.Minute)
	body := scrape(t, s)

	// Assert
	mustContain(t, body,
		`agentrepl_deploy_mediation_seconds_bucket{outcome="redeployed",power_mode="standard",power_source="ac",repository="agent-repl",span="assessment",le="600"} 1`,
		`agentrepl_deploy_mediation_seconds_count{outcome="redeployed",power_mode="standard",power_source="ac",repository="agent-repl",span="assessment"} 1`,
	)
}

func TestMergeQueueSeriesAreServed(t *testing.T) {
	tests := []struct {
		name    string
		observe func(s *Surface)
		want    []string
	}{
		{name: "a chain of remediations", observe: func(s *Surface) { s.ObserveDeployCheckChain("agent-repl", "approved", 2, 9*time.Minute) },
			want: []string{
				`agentrepl_deploy_remediation_chain_redeploys_bucket{outcome="approved",power_mode="standard",power_source="ac",repository="agent-repl",le="2"} 1`,
				`agentrepl_deploy_remediation_chain_redeploys_bucket{outcome="approved",power_mode="standard",power_source="ac",repository="agent-repl",le="1"} 0`,
				`agentrepl_deploy_remediation_chain_seconds_bucket{outcome="approved",power_mode="standard",power_source="ac",repository="agent-repl",le="600"} 1`,
			}},
		{name: "remediations in a row", observe: func(s *Surface) { s.SetRemediationsInARow("agent-repl", 3) },
			want: []string{`agentrepl_deploy_remediations_in_a_row{repository="agent-repl"} 3`}},
		{name: "a merge's round", observe: func(s *Surface) { s.ObserveMergeRound("agent-repl", "fixes", "failed", 4*time.Minute) },
			want: []string{`agentrepl_merge_round_seconds_bucket{outcome="failed",repository="agent-repl",round="fixes",le="300"} 1`}},
		{name: "a merge's round count", observe: func(s *Surface) { s.ObserveMergeRounds("agent-repl", "conflicts", "landed", 0) },
			want: []string{`agentrepl_merge_rounds_bucket{outcome="landed",repository="agent-repl",round="conflicts",le="0"} 1`}},
		{name: "a stay at the head", observe: func(s *Surface) { s.ObserveMergeHead("agent-repl", "needed_fixes", 90*time.Second) },
			want: []string{`agentrepl_merge_head_seconds_bucket{exit="needed_fixes",repository="agent-repl",le="120"} 1`,
				`agentrepl_merge_head_seconds_bucket{exit="needed_fixes",repository="agent-repl",le="60"} 0`}},
		{name: "a queue change", observe: func(s *Surface) { s.CountQueueChange("agent-repl", "dequeued", "evicted") },
			want: []string{`agentrepl_merge_queue_changes_total{cause="evicted",change="dequeued",repository="agent-repl"} 1`}},
		{name: "a notice sent to a workspace", observe: func(s *Surface) { s.ObserveNotice("workspace-sibling-notice", 100) },
			want: []string{`agentrepl_workspace_notice_bytes_bucket{notice="workspace-sibling-notice",le="128"} 1`,
				`agentrepl_workspace_notice_bytes_bucket{notice="workspace-sibling-notice",le="64"} 0`}},
		{name: "a notice suppressed", observe: func(s *Surface) { s.CountSuppressedNotice("workspace-sibling-notice") },
			want: []string{`agentrepl_workspace_notices_suppressed_total{notice="workspace-sibling-notice"} 1`}},
		{name: "a merge queue lead's turn tokens", observe: func(s *Surface) { s.ObserveLeadTurnTokens("assessing", "output", 3000) },
			want: []string{`agentrepl_deploy_mediator_turn_tokens_bucket{kind="output",phase="assessing",power_mode="standard",power_source="ac",le="4000"} 1`,
				`agentrepl_deploy_mediator_turn_tokens_bucket{kind="output",phase="assessing",power_mode="standard",power_source="ac",le="2000"} 0`}},
		{name: "a merge queue lead's compaction", observe: func(s *Surface) { s.ObserveLeadCompaction("compacted", 40*time.Second) },
			want: []string{`agentrepl_deploy_mediator_compaction_seconds_bucket{outcome="compacted",power_mode="standard",power_source="ac",le="60"} 1`,
				`agentrepl_deploy_mediator_compaction_seconds_bucket{outcome="compacted",power_mode="standard",power_source="ac",le="30"} 0`}},
		{name: "a merge queue lead's gate run", observe: func(s *Surface) { s.ObserveLeadActivity("testing", "failed", 90*time.Second) },
			want: []string{`agentrepl_deploy_mediator_activity_seconds_bucket{activity="testing",outcome="failed",power_mode="standard",power_source="ac",le="120"} 1`,
				`agentrepl_deploy_mediator_activity_seconds_bucket{activity="testing",outcome="failed",power_mode="standard",power_source="ac",le="60"} 0`}},
		{name: "a deploy hold", observe: func(s *Surface) { s.ObserveDeployHold(8 * time.Minute) },
			want: []string{`agentrepl_deploy_hold_seconds_bucket{power_mode="standard",power_source="ac",le="600"} 1`, `agentrepl_deploy_hold_seconds_bucket{power_mode="standard",power_source="ac",le="300"} 0`}},
		{name: "a merge queue lead's run", observe: func(s *Surface) { s.CountLeadRun("finished_remediation") },
			want: []string{`agentrepl_deploy_mediator_runs_total{outcome="finished_remediation",power_mode="standard",power_source="ac"} 1`}},
		{name: "a production check that dispatched", observe: func(s *Surface) { s.ObserveProductionCheck("dispatched", 2) },
			want: []string{`agentrepl_production_checks_total{outcome="dispatched"} 1`, `agentrepl_production_children_total{event="dispatched"} 2`}},
		{name: "a production check with nothing to do counts no child", observe: func(s *Surface) { s.ObserveProductionCheck("nothing_to_do", 0) },
			want: []string{`agentrepl_production_checks_total{outcome="nothing_to_do"} 1`}},
		{name: "a race finding found again after its fix", observe: func(s *Surface) { s.CountRaceFinding("agent-repl", "reopened") },
			want: []string{`agentrepl_merge_queue_race_findings_total{event="reopened",repository="agent-repl"} 1`}},
		{name: "a production child's event", observe: func(s *Surface) { s.ObserveProductionChild("landed") },
			want: []string{`agentrepl_production_children_total{event="landed"} 1`}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := openSurface(t)

			// Act
			tt.observe(s)
			body := scrape(t, s)

			// Assert
			mustContain(t, body, tt.want...)
		})
	}
}

func TestTheOffSurfaceTimesNoMerge(t *testing.T) {
	// Arrange
	var s *Surface

	// Act and assert: the off surface takes the timings and records nothing.
	s.ObserveMergeStep("agent-repl", "testing", time.Second)
	s.ObserveMergeSpan("agent-repl", "total", "landed", time.Second)
	s.ObserveDeployCheckSpan("agent-repl", "total", "approved", time.Second)
	s.ObserveDeployCheckChain("agent-repl", "approved", 1, time.Second)
	s.SetRemediationsInARow("agent-repl", 1)
	s.ObserveMergeRound("agent-repl", "tests", "succeeded", time.Second)
	s.ObserveMergeRounds("agent-repl", "tests", "landed", 1)
	s.CountRaceFinding("agent-repl", "new")
	s.CountQueueChange("agent-repl", "enqueued", "")
	s.ObserveMergeHead("agent-repl", "landed", time.Second)
	s.ObserveNotice("agent_sent", 1)
	s.CountSuppressedNotice("workspace-child-notice")
	s.ObserveLeadActivity("landing", "landed", time.Second)
	s.ObserveDeployHold(time.Second)
}

func TestTwoRepositoriesMergesLandInSeparateSeries(t *testing.T) {
	tests := []struct {
		name    string
		observe func(s *Surface, repository string)
		series  func(repository string) string
	}{
		{name: "a merge step", observe: func(s *Surface, r string) { s.ObserveMergeStep(r, "testing", time.Second) },
			series: func(r string) string {
				return `agentrepl_merge_step_seconds_count{repository="` + r + `",step="testing"} 1`
			}},
		{name: "a merge span", observe: func(s *Surface, r string) { s.ObserveMergeSpan(r, "total", "landed", time.Second) },
			series: func(r string) string {
				return `agentrepl_merge_seconds_count{outcome="landed",repository="` + r + `",span="total"} 1`
			}},
		{name: "a deploy check span", observe: func(s *Surface, r string) { s.ObserveDeployCheckSpan(r, "total", "approved", time.Second) },
			series: func(r string) string {
				return `agentrepl_deploy_mediation_seconds_count{outcome="approved",power_mode="standard",power_source="ac",repository="` + r + `",span="total"} 1`
			}},
		{name: "a deploy check chain", observe: func(s *Surface, r string) { s.ObserveDeployCheckChain(r, "approved", 1, time.Second) },
			series: func(r string) string {
				return `agentrepl_deploy_remediation_chain_seconds_count{outcome="approved",power_mode="standard",power_source="ac",repository="` + r + `"} 1`
			}},
		{name: "a remediation", observe: func(s *Surface, r string) { s.ObserveRemediation(r, "landed", time.Second) },
			series: func(r string) string {
				return `agentrepl_deploy_remediation_seconds_count{outcome="landed",power_mode="standard",power_source="ac",repository="` + r + `"} 1`
			}},
		{name: "a remediation's gate rounds", observe: func(s *Surface, r string) { s.ObserveRemediationGateRounds(r, "landed", 1) },
			series: func(r string) string {
				return `agentrepl_deploy_remediation_gate_rounds_count{outcome="landed",power_mode="standard",power_source="ac",repository="` + r + `"} 1`
			}},
		{name: "remediations in a row", observe: func(s *Surface, r string) { s.SetRemediationsInARow(r, 2) },
			series: func(r string) string { return `agentrepl_deploy_remediations_in_a_row{repository="` + r + `"} 2` }},
		{name: "a merge round", observe: func(s *Surface, r string) { s.ObserveMergeRound(r, "tests", "passed", time.Second) },
			series: func(r string) string {
				return `agentrepl_merge_round_seconds_count{outcome="passed",repository="` + r + `",round="tests"} 1`
			}},
		{name: "a merge's round count", observe: func(s *Surface, r string) { s.ObserveMergeRounds(r, "tests", "landed", 1) },
			series: func(r string) string {
				return `agentrepl_merge_rounds_count{outcome="landed",repository="` + r + `",round="tests"} 1`
			}},
		{name: "a stay at the head", observe: func(s *Surface, r string) { s.ObserveMergeHead(r, "landed", time.Second) },
			series: func(r string) string {
				return `agentrepl_merge_head_seconds_count{exit="landed",repository="` + r + `"} 1`
			}},
		{name: "a queue change", observe: func(s *Surface, r string) { s.CountQueueChange(r, "enqueued", "") },
			series: func(r string) string {
				return `agentrepl_merge_queue_changes_total{cause="",change="enqueued",repository="` + r + `"} 1`
			}},
		{name: "a race finding", observe: func(s *Surface, r string) { s.CountRaceFinding(r, "new") },
			series: func(r string) string {
				return `agentrepl_merge_queue_race_findings_total{event="new",repository="` + r + `"} 1`
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := openSurface(t)

			// Act
			tt.observe(s, "agent-repl")
			tt.observe(s, "zettel-emacs")
			body := scrape(t, s)

			// Assert
			mustContain(t, body, tt.series("agent-repl"), tt.series("zettel-emacs"))
		})
	}
}
