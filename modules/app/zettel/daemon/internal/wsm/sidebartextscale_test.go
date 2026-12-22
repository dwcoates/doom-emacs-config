package wsm

import (
	"context"
	"math"
	"testing"
)

// TestSidebarTextScale pins the sidebar zoom's persistence: an absent row is
// the default, a write round-trips and replaces the one in force, and a scale
// that is no size is refused.
func TestSidebarTextScale(t *testing.T) {
	tests := []struct {
		name    string
		puts    []float64
		want    float64
		wantErr bool
	}{
		{name: "an unset scale reads as the default", want: DefaultSidebarTextScale},
		{name: "a written scale round-trips", puts: []float64{1.5}, want: 1.5},
		{name: "a second write replaces the first", puts: []float64{1.5, 2}, want: 2},
		{name: "a non-positive scale is refused", puts: []float64{0}, want: DefaultSidebarTextScale, wantErr: true},
		{name: "a non-finite scale is refused", puts: []float64{math.Inf(1)}, want: DefaultSidebarTextScale, wantErr: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			s, _ := testStore(t)

			// Act.
			var putErr error
			for _, scale := range tc.puts {
				putErr = s.PutSidebarTextScale(context.Background(), scale)
			}
			got, err := s.SidebarTextScale(context.Background())

			// Assert.
			if (putErr != nil) != tc.wantErr {
				t.Fatalf("PutSidebarTextScale err = %v, want an error: %v", putErr, tc.wantErr)
			}
			if err != nil {
				t.Fatalf("SidebarTextScale: %v", err)
			}
			if got != tc.want {
				t.Fatalf("scale = %v, want %v", got, tc.want)
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM sidebar_text_scale`); n > 1 {
				t.Fatalf("%d rows are in force, want at most 1", n)
			}
		})
	}
}

// TestTextScalesAreKeptApart pins that the feed's and the sidebar's zooms are
// two preferences: writing one leaves the other as it was.
func TestTextScalesAreKeptApart(t *testing.T) {
	// Arrange.
	s, _ := testStore(t)

	// Act.
	if err := s.PutSidebarTextScale(context.Background(), 1.7); err != nil {
		t.Fatalf("PutSidebarTextScale: %v", err)
	}
	feed, err := s.FeedTextScale(context.Background())

	// Assert.
	if err != nil {
		t.Fatalf("FeedTextScale: %v", err)
	}
	if feed != DefaultFeedTextScale {
		t.Fatalf("feed scale = %v after a sidebar write, want the untouched default", feed)
	}
}
