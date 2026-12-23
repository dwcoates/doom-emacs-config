package main

import (
	"context"
	"errors"
	"net/http"
	"net/http/httptest"
	"testing"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"

	zettelv1 "zettel/proto/zettel/v1"
	"zettel/proto/zettel/v1/zettelv1connect"

	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/wsm"
)

// newestDaemon is the newest daemon's half of AcceptHandedWorkspace: it
// records each announcement and answers ANSWER.
type newestDaemon struct {
	zettelv1connect.UnimplementedZettelHandler
	got    []*zettelv1.AcceptHandedWorkspaceRequest
	answer *zettelv1.AcceptHandedWorkspaceResponse
}

func (d *newestDaemon) AcceptHandedWorkspace(ctx context.Context, req *connect.Request[zettelv1.AcceptHandedWorkspaceRequest]) (*connect.Response[zettelv1.AcceptHandedWorkspaceResponse], error) {
	d.got = append(d.got, req.Msg)
	if d.answer == nil {
		// A daemon that never answers: the call ends only on its caller's bound.
		<-ctx.Done()
		return nil, connect.NewError(connect.CodeDeadlineExceeded, ctx.Err())
	}
	return connect.NewResponse(d.answer), nil
}

// serveNewestDaemon serves D over h2c and answers its loopback address.
func serveNewestDaemon(t *testing.T, d *newestDaemon) string {
	t.Helper()
	path, handler := zettelv1connect.NewZettelHandler(d)
	mux := http.NewServeMux()
	mux.Handle(path, handler)
	server := httptest.NewServer(h2c.NewHandler(mux, &http2.Server{}))
	t.Cleanup(server.Close)
	return server.Listener.Addr().String()
}

func TestSendHandedTellsTheNewestDaemonOfTheMove(t *testing.T) {
	tests := []struct {
		name    string
		answer  *zettelv1.AcceptHandedWorkspaceResponse
		wantErr func(error) bool
	}{
		{name: "an accepted move", answer: &zettelv1.AcceptHandedWorkspaceResponse{Result: &zettelv1.AcceptHandedWorkspaceResponse_Success{Success: &zettelv1.AcceptHandedWorkspaceSuccess{}}},
			wantErr: func(err error) bool { return err == nil }},
		{name: "a daemon no longer the newest", answer: &zettelv1.AcceptHandedWorkspaceResponse{Result: &zettelv1.AcceptHandedWorkspaceResponse_Error{Error: &zettelv1.AcceptHandedWorkspaceError{
			Cause: &zettelv1.AcceptHandedWorkspaceError_NotNewest{NotNewest: &zettelv1.AcceptHandedWorkspaceNotNewest{}}}}},
			wantErr: func(err error) bool { return errors.Is(err, rollout.ErrNotNewest) }},
		{name: "any other refusal", answer: &zettelv1.AcceptHandedWorkspaceResponse{Result: &zettelv1.AcceptHandedWorkspaceResponse_Error{Error: &zettelv1.AcceptHandedWorkspaceError{
			Cause: &zettelv1.AcceptHandedWorkspaceError_UnknownWorkspace{UnknownWorkspace: &zettelv1.AcceptHandedWorkspaceUnknownWorkspace{}}}}},
			wantErr: func(err error) bool { return err != nil && !errors.Is(err, rollout.ErrNotNewest) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			d := &newestDaemon{answer: tt.answer}
			address := serveNewestDaemon(t, d)

			// Act: unbounded, so the answer's reading is tested apart from
			// the production bound, which a loaded test host can outlast.
			err := sendHanded(context.Background(), address, wsm.Workspace{ID: "ws-1", Dir: "/tmp/ws-1"}, "elder", rollout.Participants{Host: true})

			// Assert
			if !tt.wantErr(err) {
				t.Fatalf("sendHanded = %v", err)
			}
			if len(d.got) != 1 || d.got[0].GetWorkspace().GetId() != "ws-1" || d.got[0].GetOutgoingDaemon() != "elder" || !d.got[0].GetExpectedHost() || d.got[0].GetExpectedWeb() {
				t.Fatalf("announcements = %v, want ws-1 from elder with its host expected", d.got)
			}
		})
	}
}

func TestAnnounceHandedEndsAtItsBound(t *testing.T) {
	// Arrange: a newest daemon that never answers.
	d := &newestDaemon{}
	address := serveNewestDaemon(t, d)

	// Act
	err := announceHanded(context.Background(), address, wsm.Workspace{ID: "ws-1", Dir: "/tmp/ws-1"}, "elder", rollout.Participants{Host: true})

	// Assert
	if connect.CodeOf(err) != connect.CodeDeadlineExceeded {
		t.Fatalf("announceHanded = %v, want the call cut at acceptHandedBound", err)
	}
	if errors.Is(err, rollout.ErrNotNewest) {
		t.Fatalf("announceHanded = %v, want a failure, not a not_newest refusal", err)
	}
}
