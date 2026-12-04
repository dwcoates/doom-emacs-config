package server

import (
	"context"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
)

// THE FEED TEXT ZOOM lives here: the daemon owns the scale, applies a fixed
// small step per AdjustFeedTextScale (or takes the exact scale a trackpad
// pinch settled at, SetFeedTextScale), clamps it to a sane range, persists it so
// the zoom survives a restart, and pushes it to every open feed's watch. See
// endpoint_adjust_feed_text_scale.proto and
// endpoint_set_feed_text_scale.proto.

const (
	// feedTextScaleStep is how much one AdjustFeedTextScale nudge moves the
	// scale. It is DELIBERATELY SMALL so the user can zoom the feed text in
	// fine increments by holding the key down (Emacs auto-repeat re-invokes the
	// command); 2% per press means many presses cross the range, which is the
	// point.
	feedTextScaleStep = 0.02
	// feedTextScaleMin and feedTextScaleMax clamp the scale to a legible range:
	// half size to triple size. A nudge past either end is not an error — it
	// answers the clamped value and pushes nothing new.
	feedTextScaleMin = 0.5
	feedTextScaleMax = 3.0
)

// AdjustFeedTextScale nudges the single daemon-global feed text zoom one small
// step and answers the scale now in force. The scale is GLOBAL — one value for
// every feed — so the request carries no workspace ref and the response has no
// refusal arms: an already-clamped nudge simply answers the current value, and
// an UNSPECIFIED direction is a Connect InvalidArgument (validated below), not
// an arm. On a change the daemon persists the new value and pushes it on every
// open feed's watch (FeedTextScale) so the webapp re-scales its feed text.
func (s *server) AdjustFeedTextScale(
	ctx context.Context,
	req *connect.Request[agentreplv1.AdjustFeedTextScaleRequest],
) (*connect.Response[agentreplv1.AdjustFeedTextScaleResponse], error) {
	const rpc = "AdjustFeedTextScale"
	if err := validateAdjustFeedTextScaleRequest(req.Msg); err != nil {
		return nil, err
	}
	scale, err := s.applyFeedTextScaleStep(ctx, req.Msg.GetDirection())
	if err != nil {
		return nil, fail(s.log, rpc, err)
	}
	return connect.NewResponse(&agentreplv1.AdjustFeedTextScaleResponse{Scale: scale}), nil
}

// SetFeedTextScale sets the single daemon-global feed text zoom to the scale a
// trackpad pinch settled at, clamped to the range, and answers the scale now in
// force. It is AdjustFeedTextScale's twin for an exact value: the same clamp,
// the same persist-then-push, and the same lack of refusal arms. A scale that
// is not a finite positive number is a Connect InvalidArgument.
func (s *server) SetFeedTextScale(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetFeedTextScaleRequest],
) (*connect.Response[agentreplv1.SetFeedTextScaleResponse], error) {
	const rpc = "SetFeedTextScale"
	if err := validateSetFeedTextScaleRequest(req.Msg); err != nil {
		return nil, err
	}
	wanted := req.Msg.GetScale()
	scale, err := s.moveFeedTextScale(ctx, "set", func(float64) float64 { return wanted })
	if err != nil {
		return nil, fail(s.log, rpc, err)
	}
	return connect.NewResponse(&agentreplv1.SetFeedTextScaleResponse{Scale: scale}), nil
}

// applyFeedTextScaleStep moves the scale one step in DIRECTION
// (moveFeedTextScale).
func (s *server) applyFeedTextScaleStep(
	ctx context.Context,
	direction agentreplv1.AdjustFeedTextScaleDirection,
) (float64, error) {
	return s.moveFeedTextScale(ctx, direction.String(), func(current float64) float64 {
		return nextFeedTextScale(current, direction)
	})
}

// moveFeedTextScale is the ONE way the scale changes after boot, for a nudge
// and an exact set alike: NEXT maps the scale in force to the one wanted, which
// is clamped and, when it actually changes, PERSISTED and PUSHED before
// returning. It holds feedTextScaleMu across the whole
// read-compute-persist-publish so two concurrent changes (a held key, a pinch,
// a second client) never race the value, and it uses the DEDICATED mutex rather
// than the server's main mu so a feed watch or a host push is never blocked on
// the state store. A persistence failure aborts with NO in-memory mutation and
// NO push, so the stored value and the pushed value never disagree. HOW names
// the change in the log.
func (s *server) moveFeedTextScale(ctx context.Context, how string, next func(current float64) float64) (float64, error) {
	s.feedTextScaleMu.Lock()
	defer s.feedTextScaleMu.Unlock()

	current := s.feedTextScale
	moved := clampFeedTextScale(next(current))
	if moved == current {
		return current, nil
	}
	if err := s.deps.DB.PutFeedTextScale(ctx, moved); err != nil {
		return 0, err
	}
	s.feedTextScale = moved
	s.feedTextScaleTopic.Publish(feedTextScaleFrame(moved))
	s.log.Debug("daemon.server.adjust_feed_text_scale", "moved the feed text scale",
		dlog.Context{"direction": how, "scale": moved})
	return moved, nil
}

// feedTextScaleFrame is the push for SCALE: the scale with the clamp range, so
// the webapp's live pinch clamps exactly where the daemon does.
func feedTextScaleFrame(scale float64) *frontendv1.FeedTextScale {
	return &frontendv1.FeedTextScale{Scale: scale, MinScale: feedTextScaleMin, MaxScale: feedTextScaleMax}
}

// nextFeedTextScale is the pure step arithmetic, factored out so the clamp and
// the direction rules are tested directly. It never touches server state and
// never clamps — clampFeedTextScale does that so a value already at a bound
// stays put rather than drifting past it.
func nextFeedTextScale(current float64, direction agentreplv1.AdjustFeedTextScaleDirection) float64 {
	switch direction {
	case agentreplv1.AdjustFeedTextScaleDirection_ADJUST_FEED_TEXT_SCALE_DIRECTION_INCREASE:
		return current + feedTextScaleStep
	case agentreplv1.AdjustFeedTextScaleDirection_ADJUST_FEED_TEXT_SCALE_DIRECTION_DECREASE:
		return current - feedTextScaleStep
	default:
		return current
	}
}

// clampFeedTextScale holds a scale inside [feedTextScaleMin, feedTextScaleMax].
func clampFeedTextScale(scale float64) float64 {
	if scale < feedTextScaleMin {
		return feedTextScaleMin
	}
	if scale > feedTextScaleMax {
		return feedTextScaleMax
	}
	return scale
}

// currentFeedTextScale reads the zoom in force, which the entry point stamps
// into every page it serves (assets.go).
func (s *server) currentFeedTextScale() float64 {
	s.feedTextScaleMu.Lock()
	defer s.feedTextScaleMu.Unlock()
	return s.feedTextScale
}

// SeedFeedTextScale sets the in-memory scale and publishes it onto the feed
// watch topic. Prime calls it at boot with the persisted value so a feed opened
// before the first nudge is handed the zoom the user last chose (a topic
// replays its latest value to a late subscriber). It is idempotent and safe to
// call before anything is served.
func (s *server) SeedFeedTextScale(scale float64) {
	s.feedTextScaleMu.Lock()
	defer s.feedTextScaleMu.Unlock()
	s.feedTextScale = scale
	s.feedTextScaleTopic.Publish(feedTextScaleFrame(scale))
	s.log.Debug("daemon.server.seed_feed_text_scale", "seeded the feed text scale from the store",
		dlog.Context{"scale": scale})
}
