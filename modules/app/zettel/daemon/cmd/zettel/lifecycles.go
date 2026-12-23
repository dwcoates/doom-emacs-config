package main

import (
	"context"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/cachelapse"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycle"
	"zettel/daemon/internal/lifecycle/ordinary"
	"zettel/daemon/internal/lifecycle/remote"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

// newLifecycleRegistry builds the registry of each workspace's one session
// lifecycle (lifecycle.Registry). The fleet is late-bound, as every neighbour
// that is built before it is: the registry is the keeper's and the drain's
// dependency, and the fleet is built after both.
func newLifecycleRegistry(db wsm.DB, fleet func() *workspace.Fleet, log dlog.Logger) *lifecycle.Registry {
	return lifecycle.NewRegistry(db,
		func(ws ids.WorkspaceID) *ordinary.Lifecycle { return ordinary.New(ws, lateGates{fleet}) },
		func(ws ids.WorkspaceID) *remote.Lifecycle { return remote.New(ws, lateRemoteSession{fleet}, log) },
		log)
}

// lateGates is the ordinary lifecycle's gate raiser: the fleet, late-bound.
type lateGates struct{ fleet func() *workspace.Fleet }

// RaiseProjectedGate implements ordinary.GateRaiser.
func (g lateGates) RaiseProjectedGate(ctx context.Context, life *ordinary.Lifecycle, cold *conversationv1.SessionCold) (bool, error) {
	return g.fleet().RaiseProjectedGate(ctx, life, cold)
}

// lateRemoteSession is the remote lifecycle's live session: the fleet,
// late-bound.
type lateRemoteSession struct{ fleet func() *workspace.Fleet }

// KeepAlive implements remote.Session: the beat goes to the live shim as it is.
func (s lateRemoteSession) KeepAlive(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	shim, served := s.fleet().Keepalives(ws)
	if !served {
		return nil, cachelapse.ErrNoSession
	}
	return shim.Beat(ctx)
}
