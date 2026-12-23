package resourcesclient

import (
	"context"
	"crypto/rand"
	"encoding/hex"
	"time"

	"connectrpc.com/connect"

	rmv1 "zettel/proto/resourcemanager/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/restarttiming"
)

// WindowCallBound bounds one OpenWindow or CloseWindow call, each answered
// from the service's memory, sized as SnapshotBound is.
const WindowCallBound = SnapshotBound

// OpenWindow implements restarttiming.Windows through the service. IT NEVER
// BLOCKS: the open goes out on a goroutine of its own, and the close waits
// for that open on another, so the window's two calls reach the service in
// order whatever the caller's schedule. A call that fails is recorded; the
// window is then not measured, which a restart's own timing never depends on.
func (c *Client) OpenWindow(r restarttiming.Restart, phase string, bound time.Duration, watch ...restarttiming.Watched) func() {
	id := newWindowID()
	req := &rmv1.OpenWindowRequest{WindowId: id, Restart: string(r), Phase: phase, BoundNanos: uint64(bound)}
	for _, w := range watch {
		req.Watch = append(req.Watch, &rmv1.WatchedGroup{Process: w.Process, Workspace: string(w.Workspace)})
	}
	fields := func(err error) dlog.Context {
		return dlog.Context{"window": id, "restart": string(r), "phase": phase, "bound": WindowCallBound.String(), "cause": err.Error()}
	}
	opened := make(chan struct{})
	inflight.Go(func() {
		defer close(opened)
		ctx, cancel := context.WithTimeout(context.Background(), WindowCallBound)
		defer cancel()
		if _, err := c.rpc.OpenWindow(ctx, connect.NewRequest(req)); err != nil {
			c.log.Error(opWindow, "the Resource Manager did not open a restart window; it is not measured", fields(err))
		}
	})
	return func() {
		inflight.Go(func() {
			<-opened
			ctx, cancel := context.WithTimeout(context.Background(), WindowCallBound)
			defer cancel()
			if _, err := c.rpc.CloseWindow(ctx, connect.NewRequest(&rmv1.CloseWindowRequest{WindowId: id})); err != nil {
				c.log.Error(opWindow, "the Resource Manager did not close a restart window; it ends at its bound unrecorded", fields(err))
			}
		})
	}
}

// newWindowID mints a window's id.
func newWindowID() string {
	var b [8]byte
	if _, err := rand.Read(b[:]); err != nil {
		panic("resourcesclient: the kernel's random source failed: " + err.Error())
	}
	return hex.EncodeToString(b[:])
}
