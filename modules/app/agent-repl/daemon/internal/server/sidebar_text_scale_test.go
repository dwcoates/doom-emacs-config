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

// subscribeSidebarTextScale attaches page PAGE and subscribes it to the
// sidebar's zoom, answering the page's stream.
func subscribeSidebarTextScale(t *testing.T, h *harness, ctx context.Context, page string) interface {
	Receive() bool
	Msg() *agentreplv1.WatchPageResponse
	Err() error
} {
	t.Helper()
	stream := attachPageStream(t, h, ctx, page)
	subscribePage(t, ctx, h, &agentreplv1.SubscribePageRequest{
		Page: page, Subscription: "zoom-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarTextScale{SidebarTextScale: &agentreplv1.WatchSidebarTextScaleRequest{}},
	})
	return stream
}

// receiveSidebarScale reads the page stream's next sidebar zoom push.
func receiveSidebarScale(t *testing.T, stream interface {
	Receive() bool
	Msg() *agentreplv1.WatchPageResponse
	Err() error
}) *frontendv1.SidebarTextScale {
	t.Helper()
	for stream.Receive() {
		push := stream.Msg().GetPush()
		if push == nil {
			continue
		}
		if push.GetSubscription() != "zoom-1" {
			t.Fatalf("a push was addressed to %q, want zoom-1", push.GetSubscription())
		}
		scale := push.GetSidebarTextScale().GetScale()
		if scale == nil {
			t.Fatalf("push = %v, want a sidebar text scale", push)
		}
		return scale
	}
	t.Fatalf("the page's stream ended before a sidebar text scale: %v", stream.Err())
	return nil
}

// TestSetSidebarTextScale pins the set end to end: the scale is clamped,
// persisted, answered, and pushed with its range on the sidebar's
// subscription.
func TestSetSidebarTextScale(t *testing.T) {
	tests := []struct {
		name  string
		scale float64
		want  float64
	}{
		{name: "inside the range is taken as is", scale: 1.37, want: 1.37},
		{name: "above the max is clamped to the max", scale: sidebarTextScaleMax + 2, want: sidebarTextScaleMax},
		{name: "below the min is clamped to the min", scale: sidebarTextScaleMin / 10, want: sidebarTextScaleMin},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			stream := subscribeSidebarTextScale(t, h, ctx, "sidebar-1")

			// Act.
			resp, err := h.Client.SetSidebarTextScale(context.Background(),
				connect.NewRequest(&agentreplv1.SetSidebarTextScaleRequest{Scale: tc.scale}))
			pushed := receiveSidebarScale(t, stream)

			// Assert.
			if err != nil {
				t.Fatalf("SetSidebarTextScale: %v", err)
			}
			if got := resp.Msg.GetScale(); got != tc.want {
				t.Fatalf("scale = %v, want %v", got, tc.want)
			}
			if len(h.DB.sidebarScalePut) != 1 || h.DB.sidebarScalePut[0] != tc.want {
				t.Fatalf("persisted = %v, want one write of %v", h.DB.sidebarScalePut, tc.want)
			}
			if pushed.GetScale() != tc.want || pushed.GetMinScale() != sidebarTextScaleMin || pushed.GetMaxScale() != sidebarTextScaleMax {
				t.Fatalf("pushed = %v, want scale %v in [%v, %v]", pushed, tc.want, sidebarTextScaleMin, sidebarTextScaleMax)
			}
			if len(h.DB.feedScalePut) != 0 {
				t.Fatalf("the feed's zoom was persisted %v, want the sidebar's alone", h.DB.feedScalePut)
			}
		})
	}
}

// TestSetSidebarTextScaleToTheScaleInForcePersistsNothing pins that setting
// the scale already in force answers it and writes nothing.
func TestSetSidebarTextScaleToTheScaleInForcePersistsNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	const current = 1.26
	h.Server.SeedSidebarTextScale(current)

	// Act.
	resp, err := h.Client.SetSidebarTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.SetSidebarTextScaleRequest{Scale: current}))

	// Assert.
	if err != nil {
		t.Fatalf("SetSidebarTextScale: %v", err)
	}
	if got := resp.Msg.GetScale(); got != current {
		t.Fatalf("scale = %v, want %v", got, current)
	}
	if len(h.DB.sidebarScalePut) != 0 {
		t.Fatalf("persisted = %v, want no write for an unchanged scale", h.DB.sidebarScalePut)
	}
}

// TestSetSidebarTextScaleRefusesAScaleThatIsNoSize pins that a scale that is
// not a finite number above zero is InvalidArgument, never clamped or
// persisted.
func TestSetSidebarTextScaleRefusesAScaleThatIsNoSize(t *testing.T) {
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
			_, err := h.Client.SetSidebarTextScale(context.Background(),
				connect.NewRequest(&agentreplv1.SetSidebarTextScaleRequest{Scale: tc.scale}))

			// Assert.
			if connectCode(t, err) != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", connectCode(t, err))
			}
			if len(h.DB.sidebarScalePut) != 0 {
				t.Fatalf("persisted = %v, want nothing for a refused scale", h.DB.sidebarScalePut)
			}
		})
	}
}

// TestSetSidebarTextScalePersistFailureAborts pins that a persistence failure
// surfaces to the caller, is logged under the rpc, and leaves the scale in
// force unchanged.
func TestSetSidebarTextScalePersistFailureAborts(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	h.DB.sidebarScalePutErr = errors.New("state store closed")

	// Act.
	_, err := h.Client.SetSidebarTextScale(context.Background(),
		connect.NewRequest(&agentreplv1.SetSidebarTextScaleRequest{Scale: 1.5}))

	// Assert.
	if err == nil {
		t.Fatalf("SetSidebarTextScale succeeded, want a surfaced persistence failure")
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "SetSidebarTextScale", Message: "the rpc failed"})
	if !ok || rec.Context["cause"] != "state store closed" {
		t.Fatalf("records = %+v, want the failure at ERROR under SetSidebarTextScale with its cause", log.Records())
	}
	if got := h.Server.(*server).currentSidebarTextScale(); got != 1.0 {
		t.Fatalf("scale in force = %v, want the untouched 1.0", got)
	}
}

// TestSeedSidebarTextScaleReachesASidebarSubscribedAfterIt pins the restart
// half: a sidebar that subscribes after the persisted zoom was seeded is
// handed it, with the range, as its first push.
func TestSeedSidebarTextScaleReachesASidebarSubscribedAfterIt(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Server.SeedSidebarTextScale(1.8)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	got := receiveSidebarScale(t, subscribeSidebarTextScale(t, h, ctx, "sidebar-1"))

	// Assert.
	if got.GetScale() != 1.8 || got.GetMinScale() != sidebarTextScaleMin || got.GetMaxScale() != sidebarTextScaleMax {
		t.Fatalf("pushed = %v, want 1.8 in [%v, %v]", got, sidebarTextScaleMin, sidebarTextScaleMax)
	}
}
