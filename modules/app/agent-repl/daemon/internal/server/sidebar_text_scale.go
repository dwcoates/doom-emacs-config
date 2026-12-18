package server

import (
	"context"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
)

// THE SIDEBAR TEXT ZOOM lives here, owned exactly as the feed's is
// (feed_text_scale.go, text_scale.go): the daemon takes the exact scale a
// trackpad pinch over the sidebar settled at (SetSidebarTextScale), clamps it
// to the range, persists it so the zoom survives a restart, and pushes it on
// every sidebar's `sidebar_text_scale` page subscription. See
// endpoint_set_sidebar_text_scale.proto and
// endpoint_watch_sidebar_text_scale.proto.

const (
	// sidebarTextScaleMin and sidebarTextScaleMax clamp the scale to the
	// feed's legible range, half size to triple size, so a pinch over either
	// surface reaches the same sizes.
	sidebarTextScaleMin = feedTextScaleMin
	sidebarTextScaleMax = feedTextScaleMax
)

// SetSidebarTextScale sets the single daemon-global sidebar text zoom to the
// scale a trackpad pinch settled at, clamped to the range, and answers the
// scale now in force. It is SetFeedTextScale's twin: the same clamp, the same
// persist-then-push, and the same lack of refusal arms. A scale that is not a
// finite positive number is a Connect InvalidArgument.
func (s *server) SetSidebarTextScale(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetSidebarTextScaleRequest],
) (*connect.Response[agentreplv1.SetSidebarTextScaleResponse], error) {
	const rpc = "SetSidebarTextScale"
	if err := validateSetSidebarTextScaleRequest(req.Msg); err != nil {
		return nil, err
	}
	wanted := req.Msg.GetScale()
	scale, err := s.sidebarText.move(ctx, s.log, "set", func(float64) float64 { return wanted })
	if err != nil {
		return nil, fail(s.log, rpc, err)
	}
	return connect.NewResponse(&agentreplv1.SetSidebarTextScaleResponse{Scale: scale}), nil
}

// sidebarTextScaleSurface is the sidebar's zoom: its range, its persistence
// in DB, and its push, the frame every sidebar's subscription carries.
func sidebarTextScaleSurface(db interface {
	PutSidebarTextScale(ctx context.Context, scale float64) error
}) textScaleSurface[*frontendv1.SidebarTextScale] {
	return textScaleSurface[*frontendv1.SidebarTextScale]{
		name:   "sidebar",
		moveOp: "daemon.server.set_sidebar_text_scale",
		seedOp: "daemon.server.seed_sidebar_text_scale",
		min:    sidebarTextScaleMin,
		max:    sidebarTextScaleMax,
		put:    db.PutSidebarTextScale,
		frame: func(scale, min, max float64) *frontendv1.SidebarTextScale {
			return &frontendv1.SidebarTextScale{Scale: scale, MinScale: min, MaxScale: max}
		},
	}
}

// currentSidebarTextScale reads the zoom in force, which the entry point
// stamps into every page it serves (assets.go).
func (s *server) currentSidebarTextScale() float64 {
	return s.sidebarText.current()
}

// SeedSidebarTextScale sets the in-memory scale and publishes it onto the
// sidebar's topic (textScale.seed). Prime calls it at boot with the persisted
// value so a sidebar mounted before the first pinch is handed the zoom the
// user last chose.
func (s *server) SeedSidebarTextScale(scale float64) {
	s.sidebarText.seed(s.log, scale)
}

// WatchSidebarTextScale serves a sidebar's zoom stream
// (endpoint_watch_sidebar_text_scale.proto); the sidebar opens it on its
// WatchPage.
func (s *server) WatchSidebarTextScale(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchSidebarTextScaleRequest],
	out *connect.ServerStream[agentreplv1.WatchSidebarTextScaleResponse],
) error {
	return serveThenEnd(s, "WatchSidebarTextScale", out, sidebarTextScaleEnding(), func() error { return s.watchSidebarTextScale(ctx, req.Msg, out) })
}

// watchSidebarTextScale is the `sidebar_text_scale` page subscription's body:
// the scale in force (the topic replays its latest value), then every change.
func (s *server) watchSidebarTextScale(
	ctx context.Context,
	_ *agentreplv1.WatchSidebarTextScaleRequest,
	out streamSink[agentreplv1.WatchSidebarTextScaleResponse],
) error {
	return serveTopic(s, ctx, "WatchSidebarTextScale", s.log, &s.sidebarText.topic, out,
		func(scale *frontendv1.SidebarTextScale) *agentreplv1.WatchSidebarTextScaleResponse {
			return &agentreplv1.WatchSidebarTextScaleResponse{Frame: &agentreplv1.WatchSidebarTextScaleResponse_Scale{Scale: scale}}
		})
}

// sidebarTextScaleEnding is the last frame of a sidebar's zoom subscription in
// a planned exit.
func sidebarTextScaleEnding() *agentreplv1.WatchSidebarTextScaleResponse {
	return &agentreplv1.WatchSidebarTextScaleResponse{Frame: &agentreplv1.WatchSidebarTextScaleResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}}}
}
