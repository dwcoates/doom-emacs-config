package unconfiguredtest

import (
	"testing"

	zettelv1 "zettel/proto/zettel/v1"
)

func slack(sub string) *zettelv1.UnconfiguredFeature {
	return &zettelv1.UnconfiguredFeature{Feature: &zettelv1.UnconfiguredFeature_SlackTeam{SlackTeam: &zettelv1.UnconfiguredSlackTeam{Subdomain: sub}}}
}

func TestARecorderRecordsEveryReportForItsWorkspace(t *testing.T) {
	// Arrange
	r := &Recorder{}

	// Act
	r.For("w1").Unconfigured(slack("a"))
	r.Report("w2", slack("b"))
	r.For("w1").Unconfigured(slack("c"))

	// Assert
	if all := r.All(); len(all) != 3 || all[1].WS != "w2" {
		t.Fatalf("All = %+v, want three reports in order", all)
	}
	got := r.Of("w1")
	if len(got) != 2 || got[0].GetSlackTeam().GetSubdomain() != "a" || got[1].GetSlackTeam().GetSubdomain() != "c" {
		t.Fatalf("Of(w1) = %v, want a then c", got)
	}
}

func TestArmNamesTheSetArm(t *testing.T) {
	tests := []struct {
		name    string
		feature *zettelv1.UnconfiguredFeature
		want    string
	}{
		{name: "a set arm", feature: slack("a"), want: "slack_team"},
		{name: "no arm", feature: &zettelv1.UnconfiguredFeature{}, want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			if got := Arm(tt.feature); got != tt.want {
				t.Fatalf("Arm = %q, want %q", got, tt.want)
			}
		})
	}
}
