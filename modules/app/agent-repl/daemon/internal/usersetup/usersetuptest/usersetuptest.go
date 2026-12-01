// Package usersetuptest is the test double of the Configuration Monitor's
// reporting side: a Recorder records every unconfigured feature reported to
// it, whether through a workspace's Gaps (usersetup.Monitor) or directly
// (Report), so every package's tests read the reports the same way.
package usersetuptest

import (
	"sync"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/ids"
	"agent-repld/internal/usersetup"
)

// Reported is one unconfigured feature reported for a workspace.
type Reported struct {
	WS      ids.WorkspaceID
	Feature *agentreplv1.UnconfiguredFeature
}

// Recorder records every report, in order. The zero value is ready.
type Recorder struct {
	mu       sync.Mutex
	reported []Reported
}

var _ usersetup.Monitor = (*Recorder)(nil)

// For answers the Gaps whose reports are recorded for WS.
func (r *Recorder) For(ws ids.WorkspaceID) usersetup.Gaps { return gaps{r: r, ws: ws} }

// Report records FEATURE for WS, as the monitor's own Report takes it.
func (r *Recorder) Report(ws ids.WorkspaceID, feature *agentreplv1.UnconfiguredFeature) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.reported = append(r.reported, Reported{WS: ws, Feature: feature})
}

// All answers every report so far, in order.
func (r *Recorder) All() []Reported {
	r.mu.Lock()
	defer r.mu.Unlock()
	return append([]Reported(nil), r.reported...)
}

// Of answers the features reported for WS, in order.
func (r *Recorder) Of(ws ids.WorkspaceID) []*agentreplv1.UnconfiguredFeature {
	var out []*agentreplv1.UnconfiguredFeature
	for _, rep := range r.All() {
		if rep.WS == ws {
			out = append(out, rep.Feature)
		}
	}
	return out
}

// Arm answers the name of FEATURE's set arm ("slack_team"), empty for none.
func Arm(feature *agentreplv1.UnconfiguredFeature) string {
	m := feature.ProtoReflect()
	field := m.WhichOneof(m.Descriptor().Oneofs().ByName("feature"))
	if field == nil {
		return ""
	}
	return string(field.Name())
}

// gaps is For's answer.
type gaps struct {
	r  *Recorder
	ws ids.WorkspaceID
}

func (g gaps) Unconfigured(feature *agentreplv1.UnconfiguredFeature) { g.r.Report(g.ws, feature) }
