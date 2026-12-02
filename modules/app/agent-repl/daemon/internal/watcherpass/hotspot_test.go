package watcherpass

import (
	"context"
	"net/http"
	"net/http/httptest"
	"testing"

	"connectrpc.com/connect"

	watcherv1 "agentrepl/proto/watcher/v1"
	"agentrepl/proto/watcher/v1/watcherv1connect"
)

// watchHotspot opens the rig's host service's hotspot watch over a local
// server, answering the stream and the function that ends it.
func watchHotspot(t *testing.T, r *hostRig) (*connect.ServerStreamForClient[watcherv1.WatchHotspotResponse], context.CancelFunc) {
	t.Helper()
	mux := http.NewServeMux()
	path, h := watcherv1connect.NewWatcherHostHandler(r.host)
	mux.Handle(path, h)
	srv := httptest.NewServer(mux)
	t.Cleanup(srv.Close)
	ctx, cancel := context.WithCancel(context.Background())
	t.Cleanup(cancel)
	stream, err := watcherv1connect.NewWatcherHostClient(srv.Client(), srv.URL).WatchHotspot(ctx, connect.NewRequest(&watcherv1.WatchHotspotRequest{}))
	if err != nil {
		t.Fatal(err)
	}
	return stream, cancel
}

func nextReading(t *testing.T, stream *connect.ServerStreamForClient[watcherv1.WatchHotspotResponse]) bool {
	t.Helper()
	if !stream.Receive() {
		t.Fatalf("the hotspot watch ended: %v", stream.Err())
	}
	return stream.Msg().GetOn() != nil
}

func TestWatchHotspotSendsTheCurrentReadingFirst(t *testing.T) {
	tests := []struct {
		name string
		on   bool
	}{
		{"off the hotspot", false},
		{"on the hotspot", true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)
			r.hotspot.Set(tt.on)

			// Act
			stream, _ := watchHotspot(t, r)

			// Assert
			if got := nextReading(t, stream); got != tt.on {
				t.Fatalf("first reading on the hotspot = %v, want %v", got, tt.on)
			}
		})
	}
}

func TestWatchHotspotSendsEveryChange(t *testing.T) {
	// Arrange
	r := newHostRig(t)
	stream, _ := watchHotspot(t, r)
	if nextReading(t, stream) {
		t.Fatal("first reading was on the hotspot, want off")
	}

	// Act and Assert: each change is sent, in order.
	for _, on := range []bool{true, false, true} {
		r.hotspot.Set(on)
		if got := nextReading(t, stream); got != on {
			t.Fatalf("reading after Set(%v) = %v", on, got)
		}
	}
}

func TestWatchHotspotEndsWithItsCaller(t *testing.T) {
	// Arrange
	r := newHostRig(t)
	stream, cancel := watchHotspot(t, r)
	nextReading(t, stream)

	// Act
	cancel()

	// Assert
	if stream.Receive() {
		t.Fatal("the watch sent a reading after its caller went away")
	}
}

func TestHotspotReadingNamesBothArms(t *testing.T) {
	// Assert
	if HotspotReading(true).GetOn() == nil || HotspotReading(true).GetOff() != nil {
		t.Fatal("HotspotReading(true) is not the on arm")
	}
	if HotspotReading(false).GetOff() == nil || HotspotReading(false).GetOn() != nil {
		t.Fatal("HotspotReading(false) is not the off arm")
	}
}
