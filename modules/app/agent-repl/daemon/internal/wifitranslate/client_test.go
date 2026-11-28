package wifitranslate

import (
	"context"
	"errors"
	"net/http"
	"net/http/httptest"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
	"agentrepl/proto/persistentwifi/v1/persistentwifiv1connect"

	"agent-repld/internal/clock/clocktest"
	"agent-repld/internal/dlog"
)

// stubService is a persistent-wifi service whose answers are set by the test.
type stubService struct {
	persistentwifiv1connect.UnimplementedPersistentWifiHandler
	got      []*persistentwifiv1.UpdatePersistentWifiModeRequest
	response *persistentwifiv1.UpdatePersistentWifiModeResponse
	err      error
}

func (s *stubService) UpdateMode(_ context.Context, req *connect.Request[persistentwifiv1.UpdateModeRequest]) (*connect.Response[persistentwifiv1.UpdateModeResponse], error) {
	s.got = append(s.got, req.Msg.GetRequest())
	if s.err != nil {
		return nil, s.err
	}
	return connect.NewResponse(&persistentwifiv1.UpdateModeResponse{Response: s.response}), nil
}

// clientOver answers a Client whose service is stub, served in process.
func clientOver(t *testing.T, stub *stubService, log dlog.Logger, heard func(*agentreplv1.PersistentWifiState)) *Client {
	t.Helper()
	mux := http.NewServeMux()
	mux.Handle(persistentwifiv1connect.NewPersistentWifiHandler(stub))
	rpc := persistentwifiv1connect.NewPersistentWifiClient(&http.Client{Transport: handlerTransport{mux}}, "http://service")
	c, err := New(Deps{RPC: rpc, CloseIdle: func() {}, Log: log, Clock: clocktest.New(time.Unix(0, 0)), OnStanding: heard})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	return c
}

// handlerTransport serves a request on the handler directly.
type handlerTransport struct{ h http.Handler }

func (h handlerTransport) RoundTrip(r *http.Request) (*http.Response, error) {
	rec := httptest.NewRecorder()
	h.h.ServeHTTP(rec, r)
	return rec.Result(), nil
}

func TestNewRefusesNoStandingReceiver(t *testing.T) {
	// Act
	_, err := New(Deps{})

	// Assert
	if err == nil {
		t.Fatal("New with no OnStanding succeeded")
	}
}

func TestUpdateTranslatesTheRequestOutAndTheResponseBack(t *testing.T) {
	// Arrange
	stub := &stubService{response: &persistentwifiv1.UpdatePersistentWifiModeResponse{
		Result: &persistentwifiv1.UpdatePersistentWifiModeResponse_Success{Success: &persistentwifiv1.UpdatePersistentWifiModeSuccess{
			State: &persistentwifiv1.PersistentWifiState{Mode: &persistentwifiv1.PersistentWifiState_On{On: &persistentwifiv1.PersistentWifiModeOn{}}},
		}},
	}}
	c := clientOver(t, stub, dlog.NewTestLogger(), func(*agentreplv1.PersistentWifiState) {})

	// Act
	resp, err := c.Update(context.Background(), &agentreplv1.UpdatePersistentWifiModeRequest{Action: &agentreplv1.UpdatePersistentWifiModeRequest_On{On: &agentreplv1.UpdatePersistentWifiModeOn{}}})

	// Assert
	if err != nil {
		t.Fatalf("Update: %v", err)
	}
	if len(stub.got) != 1 || stub.got[0].GetOn() == nil {
		t.Fatalf("the service was handed %v, want one on request", stub.got)
	}
	want := &agentreplv1.UpdatePersistentWifiModeResponse{Result: &agentreplv1.UpdatePersistentWifiModeResponse_Success{Success: &agentreplv1.UpdatePersistentWifiModeSuccess{
		State: &agentreplv1.PersistentWifiState{Mode: &agentreplv1.PersistentWifiState_On{On: &agentreplv1.PersistentWifiModeOn{}}},
	}}}
	if !proto.Equal(resp, want) {
		t.Fatalf("response = %v, want %v", resp, want)
	}
}

func TestUpdateAnswersAServiceThatCannotBeReachedAsUnavailableAndRecordsIt(t *testing.T) {
	// Arrange
	stub := &stubService{err: connect.NewError(connect.CodeInternal, errors.New("boom"))}
	log := dlog.NewTestLogger()
	c := clientOver(t, stub, log, func(*agentreplv1.PersistentWifiState) {})

	// Act
	resp, err := c.Update(context.Background(), &agentreplv1.UpdatePersistentWifiModeRequest{Action: &agentreplv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &agentreplv1.UpdatePersistentWifiModeToggle{}}})

	// Assert
	if resp != nil || connect.CodeOf(err) != connect.CodeUnavailable {
		t.Fatalf("got %v, %v, want no response and Unavailable", resp, err)
	}
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.wifirpc.client.update"}); len(got) != 1 {
		t.Fatalf("ERROR records = %+v, want the one record of the failed call", got)
	}
}

func TestTheUnreachableStandingStartPublishesIsTranslatedTopicAndReceiver(t *testing.T) {
	// Arrange
	var heard []*agentreplv1.PersistentWifiState
	c := clientOver(t, &stubService{}, dlog.NewTestLogger(), func(s *agentreplv1.PersistentWifiState) { heard = append(heard, s) })

	// Act
	c.Start()

	// Assert
	want := &agentreplv1.PersistentWifiState{ServiceUnreachable: &agentreplv1.PersistentWifiServiceUnreachable{Detail: "the persistent-wifi service has not answered since this daemon started"}}
	if len(heard) != 1 || !proto.Equal(heard[0], want) {
		t.Fatalf("the receiver heard %v, want %v", heard, want)
	}
	if latest, ok := c.Topic().Latest(); !ok || !proto.Equal(latest, want) {
		t.Fatalf("the topic holds %v, %v, want %v", latest, ok, want)
	}
}
