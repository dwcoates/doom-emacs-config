// Package powerlabels is the one source of the two power labels every
// deployment metric carries: `power_source` (AC or battery) and `power_mode`
// (the energy mode, Low Power Mode or High Power Mode). A deploy's build and
// restart times move with both, so each deployment series splits by them.
package powerlabels

import (
	"agent-repld/internal/dlog"

	"agentrepl/logging/hostpower"
)

// Operation is the canonical log operation of every record this package
// writes.
const Operation = "daemon.powerlabels"

// The label names.
const (
	SourceLabel = "power_source"
	ModeLabel   = "power_mode"
)

// The label values. Source's are hostpower.Power's (`ac`, `battery`,
// `unknown`); mode's are these.
const (
	// ModeLow is Low Power Mode (`pmset` powermode 1).
	ModeLow = "low"
	// ModeHigh is High Power Mode (`pmset` powermode 2).
	ModeHigh = "high"
	// ModeStandard is the machine's default energy mode (powermode 0), and a
	// machine that has no energy mode at all.
	ModeStandard = "standard"
	// Unknown is a reading that failed or a powermode this vocabulary does
	// not name.
	Unknown = "unknown"
)

// Labels are the host's power at one instant.
type Labels struct {
	Source string
	Mode   string
}

// Reader reads the host's power now.
type Reader interface {
	Read() Labels
}

// WithNames answers names followed by the two power label names, the label
// names of a deployment series.
func WithNames(names ...string) []string {
	return append(append([]string(nil), names...), SourceLabel, ModeLabel)
}

// Append answers values followed by l's two label values, in WithNames's
// order.
func (l Labels) Append(values ...string) []string {
	return append(append([]string(nil), values...), l.Source, l.Mode)
}

// ModeOf maps a `pmset` powermode value (hostpower.ParseEnergyMode's) to a
// mode label value.
func ModeOf(energy string) string {
	switch energy {
	case hostpower.EnergyModeLowPower:
		return ModeLow
	case hostpower.EnergyModeHighPower:
		return ModeHigh
	case "", "0":
		return ModeStandard
	default:
		return Unknown
	}
}

// HostSource is what the host answers: hostpower.Host's two reads.
type HostSource interface {
	Power() (hostpower.Power, error)
	EnergyMode() (string, error)
}

// Host reads the labels from the host itself.
type Host struct {
	source HostSource
	log    dlog.Logger
}

// NewHost answers a reader of SOURCE, recording each failed read through LOG.
func NewHost(source HostSource, log dlog.Logger) *Host {
	return &Host{source: source, log: log}
}

// Read implements Reader. A read that fails is recorded at ERROR with the
// read and its cause, and its label is `unknown`.
func (h *Host) Read() Labels {
	l := Labels{Source: hostpower.PowerUnknown.String(), Mode: Unknown}
	power, err := h.source.Power()
	if err != nil {
		h.log.Error(Operation, "the host's power source could not be read", dlog.Context{"read": "power_source", "error": err.Error()})
	} else {
		l.Source = power.String()
	}
	energy, err := h.source.EnergyMode()
	if err != nil {
		h.log.Error(Operation, "the host's energy mode could not be read", dlog.Context{"read": "energy_mode", "error": err.Error()})
	} else {
		l.Mode = ModeOf(energy)
	}
	return l
}
