package server

import (
	"context"
	"errors"
	"strings"
	"testing"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"
)

// joinedOn is a standing: joined, mode on.
func joinedOn() *zettelv1.PersistentWifiState {
	return &zettelv1.PersistentWifiState{
		Wifi: &zettelv1.PersistentWifiState_Joined{Joined: &zettelv1.PersistentWifiJoined{}},
		Mode: &zettelv1.PersistentWifiState_On{On: &zettelv1.PersistentWifiModeOn{}},
	}
}

func TestUpdatePersistentWifiModeDelegatesAndAnswersTheControllersResponse(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.PersistentWifi.response = &zettelv1.UpdatePersistentWifiModeResponse{
		Result: &zettelv1.UpdatePersistentWifiModeResponse_Success{
			Success: &zettelv1.UpdatePersistentWifiModeSuccess{State: joinedOn()},
		},
	}
	req := &zettelv1.UpdatePersistentWifiModeRequest{
		Action: &zettelv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &zettelv1.UpdatePersistentWifiModeToggle{}},
	}

	// Act.
	resp, err := h.Client.UpdatePersistentWifiMode(context.Background(), connect.NewRequest(req))

	// Assert.
	if err != nil {
		t.Fatalf("UpdatePersistentWifiMode() error = %v", err)
	}
	if resp.Msg.GetSuccess().GetState().GetOn() == nil {
		t.Fatalf("response = %v, want the controller's success", resp.Msg)
	}
	if len(h.PersistentWifi.requests) != 1 || h.PersistentWifi.requests[0].GetToggle() == nil {
		t.Fatalf("controller saw %v, want the one toggle", h.PersistentWifi.requests)
	}
}

func TestUpdatePersistentWifiModeRefusesARequestWithNoAction(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.UpdatePersistentWifiMode(context.Background(),
		connect.NewRequest(&zettelv1.UpdatePersistentWifiModeRequest{}))

	// Assert.
	var cerr *connect.Error
	if !errors.As(err, &cerr) || cerr.Code() != connect.CodeInvalidArgument {
		t.Fatalf("error = %v, want InvalidArgument", err)
	}
	if len(h.PersistentWifi.requests) != 0 {
		t.Fatal("the controller was handed an unvalidated request")
	}
}

func TestUpdatePersistentWifiModeAnswersAnUnreachableServiceAsItsError(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.PersistentWifi.err = connect.NewError(connect.CodeUnavailable, errors.New("the service is down"))
	req := &zettelv1.UpdatePersistentWifiModeRequest{
		Action: &zettelv1.UpdatePersistentWifiModeRequest_On{On: &zettelv1.UpdatePersistentWifiModeOn{}},
	}

	// Act.
	_, err := h.Client.UpdatePersistentWifiMode(context.Background(), connect.NewRequest(req))

	// Assert.
	var cerr *connect.Error
	if !errors.As(err, &cerr) || cerr.Code() != connect.CodeUnavailable {
		t.Fatalf("error = %v, want Unavailable", err)
	}
}

func TestAnEmacsDaemonStreamIsToldThePersistentWifiStanding(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := openDaemonStream(t, h, ctx, emacsDaemonRequest)

	// Act.
	h.PersistentWifi.topic.Publish(joinedOn())

	// Assert.
	for stream.Receive() {
		if standing := stream.Msg().GetPersistentWifi(); standing != nil {
			if standing.GetOn() == nil || standing.GetJoined() == nil {
				t.Fatalf("persistent_wifi = %v, want joined and on", standing)
			}
			return
		}
	}
	t.Fatalf("the stream ended without persistent_wifi: %v", stream.Err())
}

func TestWhichDaemonStreamsSubscribeToThePersistentWifiStanding(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.WatchDaemonRequest
		want int
	}{
		{"an Emacs stream subscribes", emacsDaemonRequest, 1},
		{"a webview stream does not", &zettelv1.WatchDaemonRequest{
			Client: &zettelv1.WatchDaemonRequest_Webview{Webview: &zettelv1.WatchDaemonWebview{}},
		}, 0},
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
			if got := h.PersistentWifi.topic.Subscribers(); got != tc.want {
				t.Fatalf("persistent-wifi subscribers = %d, want %d", got, tc.want)
			}
		})
	}
}

func TestNewRefusesAMissingPersistentWifiController(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	deps := h.withoutDep(func(d *Deps) { d.PersistentWifi = nil })

	// Act.
	_, err := New(deps)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the persistent-wifi controller") {
		t.Fatalf("New = %v, want the refusal naming the persistent-wifi controller", err)
	}
}
