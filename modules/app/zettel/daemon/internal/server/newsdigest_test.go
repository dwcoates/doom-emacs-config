package server

import (
	"context"
	"errors"
	"strings"
	"testing"

	"connectrpc.com/connect"

	frontendv1 "zettel/proto/frontend/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

// webviewDaemonRequest is a webview's WatchDaemon request.
var webviewDaemonRequest = &zettelv1.WatchDaemonRequest{
	Client: &zettelv1.WatchDaemonRequest_Webview{Webview: &zettelv1.WatchDaemonWebview{}},
}

// shownDigest is a standing digest with id.
func shownDigest(id string) *zettelv1.NewsDigestStanding {
	return &zettelv1.NewsDigestStanding{Standing: &zettelv1.NewsDigestStanding_Shown{
		Shown: &frontendv1.NewsDigestOverlay{Id: &frontendv1.NewsDigestId{Value: id}},
	}}
}

func TestDismissNewsDigestDelegatesAndAnswersTheDigestsResponse(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.NewsDigest.dismiss = &zettelv1.DismissNewsDigestResponse{Result: &zettelv1.DismissNewsDigestResponse_Success{
		Success: &zettelv1.DismissNewsDigestSuccess{},
	}}
	req := &zettelv1.DismissNewsDigestRequest{Id: &frontendv1.NewsDigestId{Value: "d1"}}

	// Act.
	resp, err := h.Client.DismissNewsDigest(context.Background(), connect.NewRequest(req))

	// Assert.
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("DismissNewsDigest = (%v, %v), want the digest's success", resp, err)
	}
	if len(h.NewsDigest.dismissals) != 1 || h.NewsDigest.dismissals[0].GetId().GetValue() != "d1" {
		t.Fatalf("the digest saw %v, want the one dismiss of d1", h.NewsDigest.dismissals)
	}
}

func TestDismissNewsDigestRefusesARequestNamingNoDigest(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.DismissNewsDigest(context.Background(), connect.NewRequest(&zettelv1.DismissNewsDigestRequest{}))

	// Assert.
	var cerr *connect.Error
	if !errors.As(err, &cerr) || cerr.Code() != connect.CodeInvalidArgument {
		t.Fatalf("error = %v, want InvalidArgument", err)
	}
	if len(h.NewsDigest.dismissals) != 0 {
		t.Fatal("the digest was handed an unvalidated request")
	}
}

func TestDismissNewsDigestAnswersAStoreFailureAsInternal(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.NewsDigest.dismissErr = errors.New("the store failed")
	req := &zettelv1.DismissNewsDigestRequest{Id: &frontendv1.NewsDigestId{Value: "d1"}}

	// Act.
	_, err := h.Client.DismissNewsDigest(context.Background(), connect.NewRequest(req))

	// Assert.
	var cerr *connect.Error
	if !errors.As(err, &cerr) || cerr.Code() != connect.CodeInternal {
		t.Fatalf("error = %v, want Internal", err)
	}
}

func TestRefreshNewsDigestDelegatesAndAnswersTheDigestsResponse(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.NewsDigest.refresh = &zettelv1.RefreshNewsDigestResponse{Result: &zettelv1.RefreshNewsDigestResponse_Error{
		Error: &zettelv1.RefreshNewsDigestError{Cause: &zettelv1.RefreshNewsDigestError_AlreadyRunning{
			AlreadyRunning: &zettelv1.RefreshNewsDigestAlreadyRunning{},
		}},
	}}

	// Act.
	resp, err := h.Client.RefreshNewsDigest(context.Background(), connect.NewRequest(&zettelv1.RefreshNewsDigestRequest{}))

	// Assert.
	if err != nil || resp.Msg.GetError().GetAlreadyRunning() == nil {
		t.Fatalf("RefreshNewsDigest = (%v, %v), want the digest's already_running", resp, err)
	}
	if h.NewsDigest.refreshes != 1 {
		t.Fatalf("refreshes = %d, want 1", h.NewsDigest.refreshes)
	}
}

func TestRefreshNewsDigestAnswersAFailureAsInternal(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.NewsDigest.refreshErr = errors.New("the store failed")

	// Act.
	_, err := h.Client.RefreshNewsDigest(context.Background(), connect.NewRequest(&zettelv1.RefreshNewsDigestRequest{}))

	// Assert.
	var cerr *connect.Error
	if !errors.As(err, &cerr) || cerr.Code() != connect.CodeInternal {
		t.Fatalf("error = %v, want Internal", err)
	}
}

func TestAWebviewDaemonStreamIsToldTheNewsDigestStanding(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := openDaemonStream(t, h, ctx, webviewDaemonRequest)

	// Act.
	h.NewsDigest.topic.Publish(shownDigest("d1"))

	// Assert.
	for stream.Receive() {
		if standing := stream.Msg().GetNewsDigest(); standing != nil {
			if standing.GetShown().GetId().GetValue() != "d1" {
				t.Fatalf("news_digest = %v, want d1 shown", standing)
			}
			return
		}
	}
	t.Fatalf("the stream ended without news_digest: %v", stream.Err())
}

func TestALateWebviewDaemonStreamIsHandedTheStandingDigest(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.NewsDigest.topic.Publish(shownDigest("d1"))
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	stream, err := h.Client.WatchDaemon(ctx, connect.NewRequest(webviewDaemonRequest))
	if err != nil {
		t.Fatalf("open the stream: %v", err)
	}

	// Assert.
	for stream.Receive() {
		if standing := stream.Msg().GetNewsDigest(); standing != nil {
			if standing.GetShown().GetId().GetValue() != "d1" {
				t.Fatalf("news_digest = %v, want d1 shown", standing)
			}
			return
		}
	}
	t.Fatalf("the stream ended without news_digest: %v", stream.Err())
}

func TestWhichDaemonStreamsSubscribeToTheNewsDigestStanding(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.WatchDaemonRequest
		want int
	}{
		{"a webview stream subscribes", webviewDaemonRequest, 1},
		{"an Emacs stream does not", emacsDaemonRequest, 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()

			// Act.
			openDaemonStream(t, h, ctx, tc.req)

			// Assert.
			if got := h.NewsDigest.topic.Subscribers(); got != tc.want {
				t.Fatalf("news digest subscribers = %d, want %d", got, tc.want)
			}
		})
	}
}

func TestNewRefusesAMissingNewsDigest(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	deps := h.withoutDep(func(d *Deps) { d.NewsDigest = nil })

	// Act.
	_, err := New(deps)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the news digest") {
		t.Fatalf("New = %v, want the refusal naming the news digest", err)
	}
}
