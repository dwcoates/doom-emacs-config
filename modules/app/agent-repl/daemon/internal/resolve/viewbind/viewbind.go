// Package viewbind resolves the log sink of a workspace a per-workspace view
// resolver (the footer, the topbar) was never bound to, and records the
// invariant violation when it cannot be resolved. Every such resolver shares
// it, so the resolution and the violation's record take one shape.
//
// A workspace is bound (SetWorkspaceDir) at registration, at the boot's view
// binding, and at every session start. A workspace whose directory did not
// exist at either of the first two (a space's lead, whose worktree is made
// when it is first opened) is not bound until its session starts, yet a
// participant stream of it can open before that. The registry still answers
// its directory, so its frames reach its own sink.
package viewbind

import (
	"errors"
	"fmt"

	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// Registry answers the directory the store registered a workspace at.
type Registry func(ws ids.WorkspaceID) (string, error)

// Resolve resolves the log sink of WS through REGISTRY: its directory's
// sink, or the central sink naming it when the directory has since been
// removed (dlog.WorkspaceUnlessGone). It answers the directory and the
// logger tagged with the workspace, or the cause it could not.
func Resolve(surfaces dlog.Surfaces, registry Registry, ws ids.WorkspaceID) (string, dlog.Logger, error) {
	if registry == nil {
		return "", nil, errors.New("the resolver has no registry to resolve an unbound workspace through (WithWorkspaceDir)")
	}
	dir, err := registry(ws)
	if err != nil {
		return "", nil, fmt.Errorf("the registry could not answer the workspace's directory: %w", err)
	}
	log, err := dlog.WorkspaceUnlessGone(surfaces, dir)
	if err != nil {
		return "", nil, fmt.Errorf("the log sink of directory %q could not be opened: %w", dir, err)
	}
	return dir, log.With(dlog.Context{"workspace_id": string(ws)}), nil
}

// Violation is one view resolver's statement of a frame for a workspace it
// neither bound nor could resolve.
type Violation struct {
	// Operation is the record's operation, daemon.<view>.unbound_workspace.
	Operation string
	// Message is the record's message, written in the resolver's own
	// function so the record's site is the resolver's.
	Message logsite.Message
	// Invariant names the broken invariant.
	Invariant string
}

// Record records the violation for WS at ERROR on the global sink, the only
// one that exists before a directory is known, naming CAUSE, why the registry
// could not resolve it.
func (v Violation) Record(surfaces dlog.Surfaces, ws ids.WorkspaceID, cause error) {
	surfaces.Global().Log(dlog.LevelError, v.Operation, v.Message, dlog.Context{
		"workspace_id":        string(ws),
		"invariant_violation": v.Invariant,
		"remediation":         "call SetWorkspaceDir at registration",
		"cause":               cause.Error(),
	})
}
