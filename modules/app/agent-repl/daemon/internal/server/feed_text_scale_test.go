package server

import (
	"context"
	"errors"
	"math"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
)

const (
	scaleUp   = agentreplv1.AdjustFeedTextScaleDirection_ADJUST_FEED_TEXT_SCALE_DIRECTION_INCREASE
	scaleDown = agentreplv1.AdjustFeedTextScaleDirection_ADJUST_FEED_TEXT_SCALE_DIRECTION_DECREASE
)

// receiveScale reads the watch stream until a feed-text-scale frame arrives,
// skipping any row or selection frames.
func receiveScale(
	t *testing.T,
	stream *connect.ServerStreamForClient[agentreplv1.WatchFeedResponse],
) *frontendv1.FeedTextScale {
	t.Helper()
	return receivePush(t, stream, "a feed-text-scale frame", (*agentreplv1.WatchFeedResponse).GetFeedTextScale)
}

// TestNextFeedTextScale pins the pure step arithmetic: increase adds the step,
// decrease subtracts it, and it never clamps (clampFeedTextScale does that).
func TestNextFeedTextScale(t *testing.T) {
	tests := []struct {
		name      string
		current   float64
		direction agentreplv1.AdjustFeedTextScaleDirection
		want      float64
	}{
		{name: "increase adds the step", current: 1.0, direction: scaleUp, want: 1.0 + feedTextScaleStep},
		{name: "decrease subtracts the step", current: 1.0, direction: scaleDown, want: 1.0 - feedTextScaleStep},
		{name: "increase past the max is not clamped here", current: feedTextScaleMax, direction: scaleUp, want: feedTextScaleMax + feedTextScaleStep},
		{name: "decrease past the min is not clamped here", current: feedTextScaleMin, direction: scaleDown, want: feedTextScaleMin - feedTextScaleStep},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := nextFeedTextScale(tc.current, tc.direction)

			// Assert.
			if got != tc.want {
				t.Fatalf("nextFeedTextScale = %v, want %v", got, tc.want)
			}
		})
	}
}

// TestClampFeedTextScale pins the clamp: below the min snaps to the min, above
// the max snaps to the max, and a value inside the range is unchanged.
func TestClampFeedTextScale(t *testing.T) {
	tests := []struct {
		name  string
		scale float64
		want  float64
	}{
		{name: "below the min snaps to the min", scale: feedTextScaleMin - 1, want: feedTextScaleMin},
		{name: "above the max snaps to the max", scale: feedTextScaleMax + 1, want: feedTextScaleMax},
		{name: "inside the range is unchanged", scale: 1.5, want: 1.5},
		{name: "at the min is unchanged", scale: feedTextScaleMin, want: feedTextScaleMin},
		{name: "at the max is unchanged", scale: feedTextScaleMax, want: feedTextScaleMax},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := clampFeedTextScale(tc.scale)

			// Assert.
			if got != tc.want {
				t.Fatalf("clampFeedTextScale(%v) = %v, want %v", tc.scale, got, tc.want)
			}
		})
	}
}

// TestAdjustFeedTextScaleAppliesAndPersistsAStep pins that an increase from the
// default moves the scale up by one step, answers it, and persists it.
func TestAdjustFeedTextScaleAppliesAndPersistsAStep(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	want := clampFeedTextScale(nextFeedTextScale(1.0, scaleUp))

	// Act.
	resp, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleUp}))

	// Assert.
	if err != nil {
		t.Fatalf("AdjustFeedTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != want {
		t.Fatalf("scale = %v, want %v", got, want)
	}
	if len(h.DB.feedScalePut) != 1 || h.DB.feedScalePut[0] != want {
		t.Fatalf("persisted = %v, want one write of %v", h.DB.feedScalePut, want)
	}
}

// TestAdjustFeedTextScaleDecreaseAppliesAStep pins the mirror direction.
func TestAdjustFeedTextScaleDecreaseAppliesAStep(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	want := clampFeedTextScale(nextFeedTextScale(1.0, scaleDown))

	// Act.
	resp, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleDown}))

	// Assert.
	if err != nil {
		t.Fatalf("AdjustFeedTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != want {
		t.Fatalf("scale = %v, want %v", got, want)
	}
}

// TestAdjustFeedTextScaleClampsAtMax pins that a nudge up from the max answers
// the max and persists NOTHING new (the value did not change).
func TestAdjustFeedTextScaleClampsAtMax(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Server.SeedFeedTextScale(feedTextScaleMax)

	// Act.
	resp, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleUp}))

	// Assert.
	if err != nil {
		t.Fatalf("AdjustFeedTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != feedTextScaleMax {
		t.Fatalf("scale = %v, want the max %v", got, feedTextScaleMax)
	}
	if len(h.DB.feedScalePut) != 0 {
		t.Fatalf("persisted = %v, want no write for an unchanged clamp", h.DB.feedScalePut)
	}
}

// TestAdjustFeedTextScaleClampsAtMin pins the min end of the clamp.
func TestAdjustFeedTextScaleClampsAtMin(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Server.SeedFeedTextScale(feedTextScaleMin)

	// Act.
	resp, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleDown}))

	// Assert.
	if err != nil {
		t.Fatalf("AdjustFeedTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != feedTextScaleMin {
		t.Fatalf("scale = %v, want the min %v", got, feedTextScaleMin)
	}
	if len(h.DB.feedScalePut) != 0 {
		t.Fatalf("persisted = %v, want no write for an unchanged clamp", h.DB.feedScalePut)
	}
}

// TestAdjustFeedTextScalePushesOnTheFeedWatch pins that a change is pushed on
// the open feed's watch as a FeedTextScale frame carrying the new scale.
func TestAdjustFeedTextScalePushesOnTheFeedWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := openRootWatch(t, h, ctx)
	want := clampFeedTextScale(nextFeedTextScale(1.0, scaleUp))

	// Act.
	if _, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleUp})); err != nil {
		t.Fatalf("AdjustFeedTextScale: %v", err)
	}
	got := receiveScale(t, stream)

	// Assert.
	if got.GetScale() != want {
		t.Fatalf("pushed scale = %v, want %v", got.GetScale(), want)
	}
}

// TestAdjustFeedTextScaleRefusesAnUnspecifiedDirection pins that UNSPECIFIED is
// a validation failure (InvalidArgument), never an answer.
func TestAdjustFeedTextScaleRefusesAnUnspecifiedDirection(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{
			Direction: agentreplv1.AdjustFeedTextScaleDirection_ADJUST_FEED_TEXT_SCALE_DIRECTION_UNSPECIFIED,
		}))

	// Assert.
	if connectCode(t, err) != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", connectCode(t, err))
	}
}

// TestAdjustFeedTextScalePersistFailureAborts pins that a persistence failure
// surfaces to the caller and persists nothing — no partial state.
func TestAdjustFeedTextScalePersistFailureAborts(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.DB.feedScalePutErr = errors.New("state store closed")

	// Act.
	_, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleUp}))

	// Assert.
	if err == nil {
		t.Fatalf("AdjustFeedTextScale succeeded, want a surfaced persistence failure")
	}
	if len(h.DB.feedScalePut) != 0 {
		t.Fatalf("persisted = %v, want nothing after a failed write", h.DB.feedScalePut)
	}
}

// TestSeedFeedTextScaleReachesAFeedOpenedAfterIt pins the restart half of the
// persistence: the scale Prime seeds from the store at boot is handed to a feed
// watch opened afterward, so every workspace's page draws the size last chosen.
func TestSeedFeedTextScaleReachesAFeedOpenedAfterIt(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	const persisted = 1.26
	h.Server.SeedFeedTextScale(persisted)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	got := receiveScale(t, openRootWatch(t, h, ctx))

	// Assert.
	if got.GetScale() != persisted {
		t.Fatalf("scale on a later feed = %v, want the seeded %v", got.GetScale(), persisted)
	}
}

// TestAdjustFeedTextScaleStepsFromTheSeededScale pins that the first nudge
// after a restart moves from the restored scale, not from the default, and
// persists that result.
func TestAdjustFeedTextScaleStepsFromTheSeededScale(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	const persisted = 1.26
	h.Server.SeedFeedTextScale(persisted)
	want := clampFeedTextScale(nextFeedTextScale(persisted, scaleDown))

	// Act.
	resp, err := h.Client.AdjustFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.AdjustFeedTextScaleRequest{Direction: scaleDown}))

	// Assert.
	if err != nil {
		t.Fatalf("AdjustFeedTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != want {
		t.Fatalf("scale = %v, want %v", got, want)
	}
	if len(h.DB.feedScalePut) != 1 || h.DB.feedScalePut[0] != want {
		t.Fatalf("persisted = %v, want one write of %v", h.DB.feedScalePut, want)
	}
}

// TestSetFeedTextScale pins the exact set a trackpad pinch sends: a scale
// inside the range is taken as is, one outside is clamped, and either is
// answered, persisted once and pushed with the clamp range.
func TestSetFeedTextScale(t *testing.T) {
	tests := []struct {
		name  string
		scale float64
		want  float64
	}{
		{name: "inside the range is taken as is", scale: 1.37, want: 1.37},
		{name: "above the max is clamped to the max", scale: feedTextScaleMax + 2, want: feedTextScaleMax},
		{name: "below the min is clamped to the min", scale: feedTextScaleMin / 10, want: feedTextScaleMin},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			stream := openRootWatch(t, h, ctx)

			// Act.
			resp, err := h.Client.SetFeedTextScale(context.Background(),
				connect.NewRequest(&agentreplv1.SetFeedTextScaleRequest{Scale: tc.scale}))
			pushed := receiveScale(t, stream)

			// Assert.
			if err != nil {
				t.Fatalf("SetFeedTextScale: %v", err)
			}
			if got := resp.Msg.GetScale(); got != tc.want {
				t.Fatalf("scale = %v, want %v", got, tc.want)
			}
			if len(h.DB.feedScalePut) != 1 || h.DB.feedScalePut[0] != tc.want {
				t.Fatalf("persisted = %v, want one write of %v", h.DB.feedScalePut, tc.want)
			}
			if pushed.GetScale() != tc.want || pushed.GetMinScale() != feedTextScaleMin || pushed.GetMaxScale() != feedTextScaleMax {
				t.Fatalf("pushed = %v, want scale %v in [%v, %v]", pushed, tc.want, feedTextScaleMin, feedTextScaleMax)
			}
		})
	}
}

// TestSetFeedTextScaleToTheScaleInForcePersistsNothing pins that setting the
// scale already in force answers it and writes nothing.
func TestSetFeedTextScaleToTheScaleInForcePersistsNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	const current = 1.26
	h.Server.SeedFeedTextScale(current)

	// Act.
	resp, err := h.Client.SetFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.SetFeedTextScaleRequest{Scale: current}))

	// Assert.
	if err != nil {
		t.Fatalf("SetFeedTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != current {
		t.Fatalf("scale = %v, want %v", got, current)
	}
	if len(h.DB.feedScalePut) != 0 {
		t.Fatalf("persisted = %v, want no write for an unchanged scale", h.DB.feedScalePut)
	}
}

// TestSetFeedTextScaleRefusesAScaleThatIsNoSize pins that a scale that is not
// a finite number above zero is InvalidArgument, never clamped or persisted.
func TestSetFeedTextScaleRefusesAScaleThatIsNoSize(t *testing.T) {
	tests := []struct {
		name  string
		scale float64
	}{
		{name: "zero", scale: 0},
		{name: "negative", scale: -1},
		{name: "not a number", scale: math.NaN()},
		{name: "infinite", scale: math.Inf(1)},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.SetFeedTextScale(context.Background(),
				connect.NewRequest(&agentreplv1.SetFeedTextScaleRequest{Scale: tc.scale}))

			// Assert.
			if connectCode(t, err) != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", connectCode(t, err))
			}
			if len(h.DB.feedScalePut) != 0 {
				t.Fatalf("persisted = %v, want nothing for a refused scale", h.DB.feedScalePut)
			}
		})
	}
}

// TestSetFeedTextScalePersistFailureAborts pins that a persistence failure
// surfaces to the caller, is logged under the rpc, and leaves the scale in
// force unchanged.
func TestSetFeedTextScalePersistFailureAborts(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	h.DB.feedScalePutErr = errors.New("state store closed")

	// Act.
	_, err := h.Client.SetFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.SetFeedTextScaleRequest{Scale: 1.5}))

	// Assert.
	if err == nil {
		t.Fatalf("SetFeedTextScale succeeded, want a surfaced persistence failure")
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "SetFeedTextScale", Message: "the rpc failed"})
	if !ok || rec.Context["cause"] != "state store closed" {
		t.Fatalf("records = %+v, want the failure at ERROR under SetFeedTextScale with its cause", log.Records())
	}
	h.DB.feedScalePutErr = nil
	again, err := h.Client.SetFeedTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.SetFeedTextScaleRequest{Scale: 1.0}))
	if err != nil || again.Msg.GetScale() != 1.0 || len(h.DB.feedScalePut) != 0 {
		t.Fatalf("set back to 1.0 = %v (err %v, writes %v), want the untouched 1.0 answered with no write", again, err, h.DB.feedScalePut)
	}
}

// TestSeedFeedTextScalePushesTheClampRange pins that the seeded push carries
// the range too, so a page can clamp a pinch before any change is made.
func TestSeedFeedTextScalePushesTheClampRange(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Server.SeedFeedTextScale(1.1)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	got := receiveScale(t, openRootWatch(t, h, ctx))

	// Assert.
	if got.GetMinScale() != feedTextScaleMin || got.GetMaxScale() != feedTextScaleMax {
		t.Fatalf("pushed range = [%v, %v], want [%v, %v]", got.GetMinScale(), got.GetMaxScale(), feedTextScaleMin, feedTextScaleMax)
	}
}
