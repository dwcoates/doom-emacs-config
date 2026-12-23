package chessboardmetrics

import (
	"testing"

	"github.com/prometheus/client_golang/prometheus"

	"zettel/daemon/internal/chessboard"
)

func TestCountResolutionCountsByOutcome(t *testing.T) {
	tests := []struct {
		name    string
		outcome string
		want    float64
	}{
		{name: "ready", outcome: chessboard.OutcomeReady, want: 2},
		{name: "unavailable", outcome: chessboard.OutcomeUnavailable, want: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			m := New()
			reg := prometheus.NewRegistry()
			for _, c := range m.Collectors() {
				reg.MustRegister(c)
			}

			// Act.
			m.CountResolution(chessboard.OutcomeReady)
			m.CountResolution(chessboard.OutcomeReady)
			m.CountResolution(chessboard.OutcomeUnavailable)

			// Assert.
			families, err := reg.Gather()
			if err != nil {
				t.Fatalf("Gather: %v", err)
			}
			for _, fam := range families {
				for _, metric := range fam.GetMetric() {
					if metric.GetLabel()[0].GetValue() == tt.outcome && metric.GetCounter().GetValue() == tt.want {
						return
					}
				}
			}
			t.Fatalf("no %s counter of %v in %v", tt.outcome, tt.want, families)
		})
	}
}
