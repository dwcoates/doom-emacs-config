// Package lifecycle holds each workspace's ONE session lifecycle.
//
// THE SESSION LIFECYCLE IS TWO CODE PATHS (owner ruling, 2026-11-27): the
// ordinary lifecycle (lifecycle/ordinary) parks, raises the cold gate and
// restores a parked shim for a keep-alive, and the remote lifecycle
// (lifecycle/remote) keeps its shim live, sends its keep-alives inside the live
// session and leaves a cache lapse to be paid by the next remote prompt (owner
// ruling, 2026-12-19) in place of a cold gate. A workspace
// holds exactly one at a time, chosen by its standing in the store
// (wsm.Standing): live with remote control on is the remote lifecycle, and
// live with it off or parked is the ordinary one. Turning remote control on
// swaps the remote lifecycle in, and turning it off swaps the ordinary one
// back; the prompt queue, the shim client and the store stay shared beneath
// both.
package lifecycle

import (
	"context"
	"fmt"
	"sync"

	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycle/ordinary"
	"zettel/daemon/internal/lifecycle/remote"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// OpRegistry is the operation every record of the registry names.
const OpRegistry = "daemon.lifecycle.registry"

// Lifecycle is a workspace's lifecycle: an *ordinary.Lifecycle or a
// *remote.Lifecycle, and nothing else.
type Lifecycle interface {
	Workspace() ids.WorkspaceID
}

// Standings is what the registry reads a workspace's standing through.
type Standings interface {
	Standing(ctx context.Context, id wsm.WorkspaceID) (wsm.Standing, error)
}

// Registry hands out each workspace's one lifecycle.
type Registry struct {
	standings   Standings
	newOrdinary func(ws ids.WorkspaceID) *ordinary.Lifecycle
	newRemote   func(ws ids.WorkspaceID) *remote.Lifecycle
	log         dlog.Logger

	mu   sync.Mutex
	held map[ids.WorkspaceID]Lifecycle
}

// NewRegistry builds the registry. NEWORDINARY and NEWREMOTE mint a
// workspace's lifecycle when its standing first names that kind, or changes to
// it.
func NewRegistry(standings Standings, newOrdinary func(ids.WorkspaceID) *ordinary.Lifecycle, newRemote func(ids.WorkspaceID) *remote.Lifecycle, log dlog.Logger) *Registry {
	if standings == nil || newOrdinary == nil || newRemote == nil {
		panic("lifecycle: the registry is built without its standings or its lifecycle constructors")
	}
	return &Registry{standings: standings, newOrdinary: newOrdinary, newRemote: newRemote, log: log, held: map[ids.WorkspaceID]Lifecycle{}}
}

// Of answers workspace WS's lifecycle, read from its standing in the store
// afresh. A standing that moved to the other kind swaps the lifecycle, and the
// swap is recorded. A standing that cannot be read is an error, recorded here,
// the one ownership point: at INFO when the caller's context ended (the
// daemon's own orderly exit cancels a read under way), and at ERROR otherwise.
func (r *Registry) Of(ctx context.Context, ws ids.WorkspaceID) (Lifecycle, error) {
	standing, err := r.standings.Standing(ctx, ws)
	if err != nil {
		ctxend.Log(err, r.log, dlog.LevelInfo, OpRegistry,
			logsite.Msg("the standing read ended with its caller's context, so the workspace's lifecycle is not decided"),
			logsite.Msg("could not read the workspace's standing, so its lifecycle is not decided"),
			dlog.Context{"workspace": string(ws), "cause": err.Error()})
		return nil, fmt.Errorf("decide the lifecycle of %q: %w", ws, err)
	}
	_, remoteOn := standing.(wsm.StandingLiveRemote)
	r.mu.Lock()
	defer r.mu.Unlock()
	held, had := r.held[ws]
	switch held.(type) {
	case *remote.Lifecycle:
		if remoteOn {
			return held, nil
		}
	case *ordinary.Lifecycle:
		if !remoteOn {
			return held, nil
		}
	}
	var next Lifecycle
	kind := "ordinary"
	if remoteOn {
		next, kind = r.newRemote(ws), "remote"
	} else {
		next = r.newOrdinary(ws)
	}
	r.held[ws] = next
	if had {
		r.log.Info(OpRegistry, "the workspace's remote-control mode swapped its lifecycle", dlog.Context{"workspace": string(ws), "standing": standing.String(), "lifecycle": kind})
	}
	return next, nil
}

// Ordinary answers WS's lifecycle when it is the ordinary one, and false when
// it is the remote one.
func (r *Registry) Ordinary(ctx context.Context, ws ids.WorkspaceID) (*ordinary.Lifecycle, bool, error) {
	life, err := r.Of(ctx, ws)
	if err != nil {
		return nil, false, err
	}
	o, ok := life.(*ordinary.Lifecycle)
	return o, ok, nil
}

// Remote answers WS's lifecycle when it is the remote one, and false when it
// is the ordinary one.
func (r *Registry) Remote(ctx context.Context, ws ids.WorkspaceID) (*remote.Lifecycle, bool, error) {
	life, err := r.Of(ctx, ws)
	if err != nil {
		return nil, false, err
	}
	rem, ok := life.(*remote.Lifecycle)
	return rem, ok, nil
}

// Forget drops WS's lifecycle, as its workspace is forgotten.
func (r *Registry) Forget(ws ids.WorkspaceID) {
	r.mu.Lock()
	defer r.mu.Unlock()
	delete(r.held, ws)
}
