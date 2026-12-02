// Package unconfigured is how a daemon site reports that it met a feature of
// agent-repl the user has not configured (agentrepl.v1.UnconfiguredFeature),
// so the Configuration Monitor (internal/configmonitor) tells the workspace
// it served. It is the daemon's own: a service never imports it, so its core
// proto import never reaches a service's closure.
package unconfigured

import (
	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/ids"
)

// Gaps is told each unconfigured feature a site meets while it serves one
// workspace, so the Configuration Monitor tells that workspace
// (internal/configmonitor). A site reports IN ADDITION to surfacing its own
// outcome, never instead of it, and reporting never blocks.
type Gaps interface {
	Unconfigured(feature *agentreplv1.UnconfiguredFeature)
}

// NoWorkspace is the Gaps of a site that serves no workspace (a machine-wide
// renewal): a gap it meets tells no workspace, and the site's own outcome
// still names the gap.
type NoWorkspace struct{}

// Unconfigured implements Gaps.
func (NoWorkspace) Unconfigured(*agentreplv1.UnconfiguredFeature) {}

// Monitor answers the Gaps a site serving workspace WS reports through: the
// Configuration Monitor (configmonitor.Monitor), as every consumer of it
// names it.
type Monitor interface {
	For(ws ids.WorkspaceID) Gaps
}
