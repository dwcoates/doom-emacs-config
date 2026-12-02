package watcherpass

import (
	"context"

	"connectrpc.com/connect"

	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/dlog"
)

// HotspotPace is whether the Mac is on the phone hotspot, as the daemon's
// persistent-wifi follow last said (hotspotpace.Pace).
type HotspotPace interface {
	On() bool
	// Changed answers a channel closed at the next change.
	Changed() <-chan struct{}
}

// HotspotReading is the arm a pace reading is served as.
func HotspotReading(on bool) *watcherv1.WatchHotspotResponse {
	if on {
		return &watcherv1.WatchHotspotResponse{Reading: &watcherv1.WatchHotspotResponse_On{On: &watcherv1.WatchHotspotOn{}}}
	}
	return &watcherv1.WatchHotspotResponse{Reading: &watcherv1.WatchHotspotResponse_Off{Off: &watcherv1.WatchHotspotOff{}}}
}

// WatchHotspot sends the current reading, then every change, until the
// Watcher goes away. The change channel is taken before the reading, so a
// change between the two is sent again rather than missed.
func (h *Host) WatchHotspot(ctx context.Context, _ *connect.Request[watcherv1.WatchHotspotRequest], stream *connect.ServerStream[watcherv1.WatchHotspotResponse]) error {
	const rpc = "WatchHotspot"
	for {
		changed := h.deps.Hotspot.Changed()
		if err := stream.Send(HotspotReading(h.deps.Hotspot.On())); err != nil {
			h.deps.Log.Debug(opHost, "a hotspot watch ended: the Watcher is gone", dlog.Context{"rpc": rpc, "cause": err.Error()})
			return err
		}
		select {
		case <-ctx.Done():
			return nil
		case <-changed:
		}
	}
}
