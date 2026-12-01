// Package usersetup names the one place a person running agent-repl sets the
// values that belong to them: their accounts, their browser profiles, their
// hardware. agent-repl carries no person's value as a default, so every such
// value is required, and every error raised for a missing or unmatched one
// points at the same Setup section of the user guide.
package usersetup

import (
	"fmt"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/ids"
)

// Doc is the Setup section every per-user value is documented in.
const Doc = "the Setup section of modules/app/agent-repl/docs/USER-GUIDE.md"

// Errorf is fmt.Errorf with the pointer to Doc appended, so every error about a
// per-user value tells its reader where the value is set.
func Errorf(format string, args ...any) error {
	return fmt.Errorf(format+" (see %s)", append(args, Doc)...)
}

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
