package server

import (
	"context"
	"errors"
	"math"
	"os"
	"regexp"
	"testing"

	"connectrpc.com/connect"

	"agent-repld/internal/dlog"
)

// TestClampTextScale pins the clamp every surface's zoom goes through.
func TestClampTextScale(t *testing.T) {
	tests := []struct {
		name  string
		scale float64
		want  float64
	}{
		{name: "inside the range is kept", scale: 1.3, want: 1.3},
		{name: "the min itself is kept", scale: 0.5, want: 0.5},
		{name: "the max itself is kept", scale: 3, want: 3},
		{name: "below the min is the min", scale: 0.1, want: 0.5},
		{name: "above the max is the max", scale: 9, want: 3},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := clampTextScale(tc.scale, 0.5, 3)

			// Assert.
			if got != tc.want {
				t.Fatalf("clampTextScale(%v) = %v, want %v", tc.scale, got, tc.want)
			}
		})
	}
}

// testSurface is a surface whose writes are recorded, or fail with putErr.
func testSurface(puts *[]float64, putErr error) textScaleSurface[[3]float64] {
	return textScaleSurface[[3]float64]{
		name: "test", moveOp: "test.move", seedOp: "test.seed", min: 0.5, max: 3,
		put: func(_ context.Context, scale float64) error {
			if putErr != nil {
				return putErr
			}
			*puts = append(*puts, scale)
			return nil
		},
		frame: func(scale, min, max float64) [3]float64 { return [3]float64{scale, min, max} },
	}
}

// TestTextScaleMove pins the one way a zoom changes: clamped, persisted,
// published with the range, and logged, or nothing at all.
func TestTextScaleMove(t *testing.T) {
	tests := []struct {
		name      string
		want      float64
		wantPuts  []float64
		wantFrame bool
	}{
		{name: "a change is persisted and pushed", want: 1.4, wantPuts: []float64{1.4}, wantFrame: true},
		{name: "a change past the max is clamped", want: 9, wantPuts: []float64{3}, wantFrame: true},
		{name: "the scale in force writes and pushes nothing", want: 1, wantPuts: nil, wantFrame: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			var puts []float64
			log := dlog.NewTestLogger()
			zoom := newTextScale(testSurface(&puts, nil), 1)

			// Act.
			got, err := zoom.move(context.Background(), log, "set", func(float64) float64 { return tc.want })

			// Assert.
			if err != nil {
				t.Fatalf("move: %v", err)
			}
			clamped := clampTextScale(tc.want, 0.5, 3)
			if got != clamped || zoom.current() != clamped {
				t.Fatalf("moved to %v (in force %v), want %v", got, zoom.current(), clamped)
			}
			if len(puts) != len(tc.wantPuts) || (len(puts) == 1 && puts[0] != tc.wantPuts[0]) {
				t.Fatalf("persisted %v, want %v", puts, tc.wantPuts)
			}
			latest, has := zoom.topic.Latest()
			if has != tc.wantFrame || (has && latest != [3]float64{clamped, 0.5, 3}) {
				t.Fatalf("published %v (has %v), want the scale with its range: %v", latest, has, tc.wantFrame)
			}
			_, logged := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "debug", Operation: "test.move"})
			if logged != tc.wantFrame {
				t.Fatalf("records = %+v, want a move record: %v", log.Records(), tc.wantFrame)
			}
		})
	}
}

// TestTextScaleMovePersistFailureChangesNothing pins that a failed write
// answers its error and leaves the scale and the topic untouched.
func TestTextScaleMovePersistFailureChangesNothing(t *testing.T) {
	// Arrange.
	var puts []float64
	zoom := newTextScale(testSurface(&puts, errors.New("state store closed")), 1)

	// Act.
	_, err := zoom.move(context.Background(), dlog.NewTestLogger(), "set", func(float64) float64 { return 2 })

	// Assert.
	if err == nil || err.Error() != "state store closed" {
		t.Fatalf("err = %v, want the write's failure", err)
	}
	if zoom.current() != 1 {
		t.Fatalf("scale in force = %v, want the untouched 1", zoom.current())
	}
	if _, has := zoom.topic.Latest(); has {
		t.Fatalf("a failed move published a frame")
	}
}

// TestTextScaleSeedPublishesTheStoredScale pins the boot path: a seed sets the
// scale and publishes it with the range, persisting nothing.
func TestTextScaleSeedPublishesTheStoredScale(t *testing.T) {
	// Arrange.
	var puts []float64
	log := dlog.NewTestLogger()
	zoom := newTextScale(testSurface(&puts, nil), 1)

	// Act.
	zoom.seed(log, 2.2)

	// Assert.
	if zoom.current() != 2.2 {
		t.Fatalf("scale in force = %v, want 2.2", zoom.current())
	}
	if latest, _ := zoom.topic.Latest(); latest != [3]float64{2.2, 0.5, 3} {
		t.Fatalf("published %v, want 2.2 with its range", latest)
	}
	if len(puts) != 0 {
		t.Fatalf("a seed persisted %v, want nothing", puts)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "debug", Operation: "test.seed"}); !ok {
		t.Fatalf("records = %+v, want a seed record", log.Records())
	}
}

// TestEveryTextZoomIsOneTextScale pins that the feed's and the sidebar's zooms
// are both the shared textScale over the same range, so a pinch over either
// surface clamps, persists and spreads alike; a surface that hand-rolled its
// own zoom would not compile here.
func TestEveryTextZoomIsOneTextScale(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	srv := h.Server.(*server)

	// Act.
	feed, sidebar := srv.feedText.surface, srv.sidebarText.surface

	// Assert.
	if feed.min != sidebar.min || feed.max != sidebar.max {
		t.Fatalf("feed range [%v, %v], sidebar range [%v, %v], want one range", feed.min, feed.max, sidebar.min, sidebar.max)
	}
	if feed.name != "feed" || sidebar.name != "sidebar" {
		t.Fatalf("surfaces named %q and %q, want feed and sidebar", feed.name, sidebar.name)
	}
}

// TestValidateTextScale pins the one check every surface's set makes of its
// scale: a finite number above zero passes, and anything else is
// InvalidArgument saying why.
func TestValidateTextScale(t *testing.T) {
	tests := []struct {
		name    string
		scale   float64
		wantErr bool
	}{
		{name: "a size passes", scale: 1.2},
		{name: "zero is refused", scale: 0, wantErr: true},
		{name: "a negative is refused", scale: -1, wantErr: true},
		{name: "not a number is refused", scale: math.NaN(), wantErr: true},
		{name: "infinity is refused", scale: math.Inf(1), wantErr: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			err := validateTextScale(tc.scale, "no size")

			// Assert.
			if (err != nil) != tc.wantErr {
				t.Fatalf("err = %v, want an error: %v", err, tc.wantErr)
			}
			if err != nil && err.Code() != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", err.Code())
			}
		})
	}
}

// TestEveryTextScaleSetValidatesThroughOneCheck pins that each surface's set
// validator calls validateTextScale rather than a check of its own.
func TestEveryTextScaleSetValidatesThroughOneCheck(t *testing.T) {
	// Arrange.
	source, err := os.ReadFile("validate.go")
	if err != nil {
		t.Fatalf("read validate.go: %v", err)
	}

	// Act.
	shared := regexp.MustCompile(`(?s)func validateSet(Feed|Sidebar)TextScaleRequest\([^)]*\) \*connect\.Error \{\s*return validateTextScale\(`).FindAllSubmatch(source, -1)

	// Assert.
	if len(shared) != 2 {
		t.Fatalf("%d set validators go through validateTextScale, want the feed's and the sidebar's", len(shared))
	}
}
