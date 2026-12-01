// Package chessboardmetrics holds the chess board service's own series. It is
// its own package so internal/chessboard, which the service's closure holds,
// carries no metrics dependency (its Telemetry interface is implemented here).
package chessboardmetrics

import "github.com/prometheus/client_golang/prometheus"

// ResolutionsName counts each board resolution the service finished, by its
// outcome.
const ResolutionsName = "agentrepl_chessboard_resolutions_total"

// Metrics holds the service's series. Its collectors register on the
// service's own registry (Collectors).
type Metrics struct {
	resolutions *prometheus.CounterVec
}

// New builds the series, none registered yet.
func New() *Metrics {
	return &Metrics{resolutions: prometheus.NewCounterVec(prometheus.CounterOpts{
		Name: ResolutionsName, Help: "Chess board resolutions the service finished, by outcome.",
	}, []string{"outcome"})}
}

// Collectors are the series to register on the service's registry.
func (m *Metrics) Collectors() []prometheus.Collector { return []prometheus.Collector{m.resolutions} }

// CountResolution implements chessboard.Telemetry.
func (m *Metrics) CountResolution(outcome string) { m.resolutions.WithLabelValues(outcome).Inc() }
