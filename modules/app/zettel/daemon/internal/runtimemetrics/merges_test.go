package runtimemetrics

import (
	"testing"
	"time"
)

func TestMergeStagesAreServed(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)

	// Act
	s.ObserveMergeStep("zettel", "testing", 90*time.Second)
	s.ObserveMergeSpan("zettel", "total", "landed", 4*time.Minute)
	body := scrape(t, s)

	// Assert
	mustContain(t, body,
		`zettel_merge_step_seconds_bucket{repository="zettel",step="testing",le="120"} 1`,
		`zettel_merge_step_seconds_count{repository="zettel",step="testing"} 1`,
		`zettel_merge_seconds_bucket{outcome="landed",repository="zettel",span="total",le="300"} 1`,
		`zettel_merge_seconds_count{outcome="landed",repository="zettel",span="total"} 1`,
	)
}

func TestDeployChecksAreServed(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)

	// Act
	s.ObserveDeployCheckSpan("zettel", "assessment", "redeployed", 8*time.Minute)
	body := scrape(t, s)

	// Assert
	mustContain(t, body,
		`zettel_deploy_mediation_seconds_bucket{outcome="redeployed",power_mode="standard",power_source="ac",repository="zettel",span="assessment",le="600"} 1`,
		`zettel_deploy_mediation_seconds_count{outcome="redeployed",power_mode="standard",power_source="ac",repository="zettel",span="assessment"} 1`,
	)
}

func TestMergeQueueSeriesAreServed(t *testing.T) {
	tests := []struct {
		name    string
		observe func(s *Surface)
		want    []string
	}{
		{name: "a chain of remediations", observe: func(s *Surface) { s.ObserveDeployCheckChain("zettel", "approved", 2, 9*time.Minute) },
			want: []string{
				`zettel_deploy_remediation_chain_redeploys_bucket{outcome="approved",power_mode="standard",power_source="ac",repository="zettel",le="2"} 1`,
				`zettel_deploy_remediation_chain_redeploys_bucket{outcome="approved",power_mode="standard",power_source="ac",repository="zettel",le="1"} 0`,
				`zettel_deploy_remediation_chain_seconds_bucket{outcome="approved",power_mode="standard",power_source="ac",repository="zettel",le="600"} 1`,
			}},
		{name: "remediations in a row", observe: func(s *Surface) { s.SetRemediationsInARow("zettel", 3) },
			want: []string{`zettel_deploy_remediations_in_a_row{repository="zettel"} 3`}},
		{name: "a merge's round", observe: func(s *Surface) { s.ObserveMergeRound("zettel", "fixes", "failed", 4*time.Minute) },
			want: []string{`zettel_merge_round_seconds_bucket{outcome="failed",repository="zettel",round="fixes",le="300"} 1`}},
		{name: "a merge's round count", observe: func(s *Surface) { s.ObserveMergeRounds("zettel", "conflicts", "landed", 0) },
			want: []string{`zettel_merge_rounds_bucket{outcome="landed",repository="zettel",round="conflicts",le="0"} 1`}},
		{name: "a stay at the head", observe: func(s *Surface) { s.ObserveMergeHead("zettel", "needed_fixes", 90*time.Second) },
			want: []string{`zettel_merge_head_seconds_bucket{exit="needed_fixes",repository="zettel",le="120"} 1`,
				`zettel_merge_head_seconds_bucket{exit="needed_fixes",repository="zettel",le="60"} 0`}},
		{name: "a queue change", observe: func(s *Surface) { s.CountQueueChange("zettel", "dequeued", "evicted") },
			want: []string{`zettel_merge_queue_changes_total{cause="evicted",change="dequeued",repository="zettel"} 1`}},
		{name: "a notice sent to a workspace", observe: func(s *Surface) { s.ObserveNotice("workspace-sibling-notice", 100) },
			want: []string{`zettel_workspace_notice_bytes_bucket{notice="workspace-sibling-notice",le="128"} 1`,
				`zettel_workspace_notice_bytes_bucket{notice="workspace-sibling-notice",le="64"} 0`}},
		{name: "a notice suppressed", observe: func(s *Surface) { s.CountSuppressedNotice("workspace-sibling-notice") },
			want: []string{`zettel_workspace_notices_suppressed_total{notice="workspace-sibling-notice"} 1`}},
		{name: "a merge queue lead's turn tokens", observe: func(s *Surface) { s.ObserveLeadTurnTokens("assessing", "output", 3000) },
			want: []string{`zettel_deploy_mediator_turn_tokens_bucket{kind="output",phase="assessing",power_mode="standard",power_source="ac",le="4000"} 1`,
				`zettel_deploy_mediator_turn_tokens_bucket{kind="output",phase="assessing",power_mode="standard",power_source="ac",le="2000"} 0`}},
		{name: "a merge queue lead's compaction", observe: func(s *Surface) { s.ObserveLeadCompaction("compacted", 40*time.Second) },
			want: []string{`zettel_deploy_mediator_compaction_seconds_bucket{outcome="compacted",power_mode="standard",power_source="ac",le="60"} 1`,
				`zettel_deploy_mediator_compaction_seconds_bucket{outcome="compacted",power_mode="standard",power_source="ac",le="30"} 0`}},
		{name: "a merge queue lead's gate run", observe: func(s *Surface) { s.ObserveLeadActivity("testing", "failed", 90*time.Second) },
			want: []string{`zettel_deploy_mediator_activity_seconds_bucket{activity="testing",outcome="failed",power_mode="standard",power_source="ac",le="120"} 1`,
				`zettel_deploy_mediator_activity_seconds_bucket{activity="testing",outcome="failed",power_mode="standard",power_source="ac",le="60"} 0`}},
		{name: "a deploy hold", observe: func(s *Surface) { s.ObserveDeployHold(8 * time.Minute) },
			want: []string{`zettel_deploy_hold_seconds_bucket{power_mode="standard",power_source="ac",le="600"} 1`, `zettel_deploy_hold_seconds_bucket{power_mode="standard",power_source="ac",le="300"} 0`}},
		{name: "a merge queue lead's run", observe: func(s *Surface) { s.CountLeadRun("finished_remediation") },
			want: []string{`zettel_deploy_mediator_runs_total{outcome="finished_remediation",power_mode="standard",power_source="ac"} 1`}},
		{name: "a production check that dispatched", observe: func(s *Surface) { s.ObserveProductionCheck("dispatched", 2) },
			want: []string{`zettel_production_checks_total{outcome="dispatched"} 1`, `zettel_production_children_total{event="dispatched"} 2`}},
		{name: "a production check with nothing to do counts no child", observe: func(s *Surface) { s.ObserveProductionCheck("nothing_to_do", 0) },
			want: []string{`zettel_production_checks_total{outcome="nothing_to_do"} 1`}},
		{name: "a race finding found again after its fix", observe: func(s *Surface) { s.CountRaceFinding("zettel", "reopened") },
			want: []string{`zettel_merge_queue_race_findings_total{event="reopened",repository="zettel"} 1`}},
		{name: "a production child's event", observe: func(s *Surface) { s.ObserveProductionChild("landed") },
			want: []string{`zettel_production_children_total{event="landed"} 1`}},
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
	s.ObserveMergeStep("zettel", "testing", time.Second)
	s.ObserveMergeSpan("zettel", "total", "landed", time.Second)
	s.ObserveDeployCheckSpan("zettel", "total", "approved", time.Second)
	s.ObserveDeployCheckChain("zettel", "approved", 1, time.Second)
	s.SetRemediationsInARow("zettel", 1)
	s.ObserveMergeRound("zettel", "tests", "succeeded", time.Second)
	s.ObserveMergeRounds("zettel", "tests", "landed", 1)
	s.CountRaceFinding("zettel", "new")
	s.CountQueueChange("zettel", "enqueued", "")
	s.ObserveMergeHead("zettel", "landed", time.Second)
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
				return `zettel_merge_step_seconds_count{repository="` + r + `",step="testing"} 1`
			}},
		{name: "a merge span", observe: func(s *Surface, r string) { s.ObserveMergeSpan(r, "total", "landed", time.Second) },
			series: func(r string) string {
				return `zettel_merge_seconds_count{outcome="landed",repository="` + r + `",span="total"} 1`
			}},
		{name: "a deploy check span", observe: func(s *Surface, r string) { s.ObserveDeployCheckSpan(r, "total", "approved", time.Second) },
			series: func(r string) string {
				return `zettel_deploy_mediation_seconds_count{outcome="approved",power_mode="standard",power_source="ac",repository="` + r + `",span="total"} 1`
			}},
		{name: "a deploy check chain", observe: func(s *Surface, r string) { s.ObserveDeployCheckChain(r, "approved", 1, time.Second) },
			series: func(r string) string {
				return `zettel_deploy_remediation_chain_seconds_count{outcome="approved",power_mode="standard",power_source="ac",repository="` + r + `"} 1`
			}},
		{name: "a remediation", observe: func(s *Surface, r string) { s.ObserveRemediation(r, "landed", time.Second) },
			series: func(r string) string {
				return `zettel_deploy_remediation_seconds_count{outcome="landed",power_mode="standard",power_source="ac",repository="` + r + `"} 1`
			}},
		{name: "a remediation's gate rounds", observe: func(s *Surface, r string) { s.ObserveRemediationGateRounds(r, "landed", 1) },
			series: func(r string) string {
				return `zettel_deploy_remediation_gate_rounds_count{outcome="landed",power_mode="standard",power_source="ac",repository="` + r + `"} 1`
			}},
		{name: "remediations in a row", observe: func(s *Surface, r string) { s.SetRemediationsInARow(r, 2) },
			series: func(r string) string { return `zettel_deploy_remediations_in_a_row{repository="` + r + `"} 2` }},
		{name: "a merge round", observe: func(s *Surface, r string) { s.ObserveMergeRound(r, "tests", "passed", time.Second) },
			series: func(r string) string {
				return `zettel_merge_round_seconds_count{outcome="passed",repository="` + r + `",round="tests"} 1`
			}},
		{name: "a merge's round count", observe: func(s *Surface, r string) { s.ObserveMergeRounds(r, "tests", "landed", 1) },
			series: func(r string) string {
				return `zettel_merge_rounds_count{outcome="landed",repository="` + r + `",round="tests"} 1`
			}},
		{name: "a stay at the head", observe: func(s *Surface, r string) { s.ObserveMergeHead(r, "landed", time.Second) },
			series: func(r string) string {
				return `zettel_merge_head_seconds_count{exit="landed",repository="` + r + `"} 1`
			}},
		{name: "a queue change", observe: func(s *Surface, r string) { s.CountQueueChange(r, "enqueued", "") },
			series: func(r string) string {
				return `zettel_merge_queue_changes_total{cause="",change="enqueued",repository="` + r + `"} 1`
			}},
		{name: "a race finding", observe: func(s *Surface, r string) { s.CountRaceFinding(r, "new") },
			series: func(r string) string {
				return `zettel_merge_queue_race_findings_total{event="new",repository="` + r + `"} 1`
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := openSurface(t)

			// Act
			tt.observe(s, "zettel")
			tt.observe(s, "zettel-emacs")
			body := scrape(t, s)

			// Assert
			mustContain(t, body, tt.series("zettel"), tt.series("zettel-emacs"))
		})
	}
}
