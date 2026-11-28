// Package ordinary is the session lifecycle of a workspace whose remote
// control is off. It owns what only such a workspace may do: parking (standing
// the shim down), the cold gate (raising it, answering it), and the
// keep-alives that bring a parked shim up and stand it back down.
//
// A WORKSPACE HOLDS EXACTLY ONE LIFECYCLE (owner ruling, 2026-11-27), chosen
// by its remote-control mode: this one, or the remote lifecycle
// (lifecycle/remote), which has no park and no gate. Every park path takes a
// *Lifecycle (drain's one park entry, the cold gate's raise, a parked
// keep-alive's restore), so a workspace in remote control cannot be handed to
// one: it is a compile error, not a check. The registry (lifecycle.Registry)
// is the one place a *Lifecycle is minted.
package ordinary

import (
	"context"
	"fmt"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/ids"
)

// GateRaiser raises the cold gate of an ordinary workspace from the facts its
// shim projected. The workspace fleet is the one implementation.
type GateRaiser interface {
	RaiseProjectedGate(ctx context.Context, life *Lifecycle, cold *conversationv1.SessionCold) (bool, error)
}

// Lifecycle is the lifecycle of one workspace whose remote control is off.
type Lifecycle struct {
	ws    ids.WorkspaceID
	gates GateRaiser
}

// New mints the ordinary lifecycle of WS. Only the registry
// (lifecycle.Registry) mints one outside a test, from the standing the store
// records.
func New(ws ids.WorkspaceID, gates GateRaiser) *Lifecycle {
	if ws == "" {
		panic("ordinary: a lifecycle names its workspace")
	}
	if gates == nil {
		panic(fmt.Sprintf("ordinary: the lifecycle of %s is built without its gate raiser", ws))
	}
	return &Lifecycle{ws: ws, gates: gates}
}

// Workspace answers the workspace this lifecycle belongs to.
func (l *Lifecycle) Workspace() ids.WorkspaceID { return l.ws }

// RaiseColdGate raises the workspace's cold gate from COLD, answering whether
// it stood one.
func (l *Lifecycle) RaiseColdGate(ctx context.Context, cold *conversationv1.SessionCold) (bool, error) {
	return l.gates.RaiseProjectedGate(ctx, l, cold)
}
