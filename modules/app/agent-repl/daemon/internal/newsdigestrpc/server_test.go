package newsdigestrpc

import (
	"context"
	"errors"
	"net"
	"net/http"
	"path/filepath"
	"testing"

	"connectrpc.com/connect"

	newsdigestv1 "agentrepl/proto/newsdigest/v1"
	"agentrepl/proto/newsdigest/v1/newsdigestv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
	"agent-repld/internal/publish"
	"agent-repld/internal/tempdirs/tempdirstest"
)

var errStore = errors.New("the state file is locked")

// fakeDigest is the digest the server serves, with scripted answers.
type fakeDigest struct {
	dismiss     *newsdigestv1.DismissDigestResponse
	dismissErr  error
	dismissedID string
	refresh     *newsdigestv1.RefreshDigestResponse
	refreshErr  error
	redisplay   error
	topic       publish.Topic[*newsdigestv1.WatchDigestResponse]
}

func (f *fakeDigest) Dismiss(_ context.Context, req *newsdigestv1.DismissDigestRequest) (*newsdigestv1.DismissDigestResponse, error) {
	f.dismissedID = req.GetId().GetValue()
	return f.dismiss, f.dismissErr
}

func (f *fakeDigest) Refresh(context.Context) (*newsdigestv1.RefreshDigestResponse, error) {
	return f.refresh, f.refreshErr
}

func (f *fakeDigest) Redisplay(context.Context) error { return f.redisplay }

func (f *fakeDigest) Topic() *publish.Topic[*newsdigestv1.WatchDigestResponse] { return &f.topic }

func shown(id string) *newsdigestv1.WatchDigestResponse {
	return &newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_Shown{
		Shown: &newsdigestv1.DigestOverlay{Id: &newsdigestv1.DigestId{Value: id}}}}
}

func none() *newsdigestv1.WatchDigestResponse {
	return &newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_None{None: &newsdigestv1.DigestNone{}}}
}

// served starts a Server over digest on a unix socket and answers a client
// of it and the server.
func served(t *testing.T, digest Digest, log dlog.Logger) (newsdigestv1connect.NewsDigestClient, *Server) {
	t.Helper()
	path := filepath.Join(tempdirstest.ShortDir(t, "nr"), "n.sock")
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	t.Cleanup(func() { _ = ln.Close() })
	srv := NewServer(digest, log)
	go func() { _ = srv.Serve(ln) }()
	t.Cleanup(func() { _ = srv.Shutdown(context.Background()) })
	transport := h2cclient.UnixTransport(path, nil)
	t.Cleanup(transport.CloseIdleConnections)
	return newsdigestv1connect.NewNewsDigestClient(&http.Client{Transport: transport}, "http://news-digest.uds"), srv
}

func errorRecords(log *dlog.TestLogger) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "error", Operation: opFailed})
}

func TestNewServerRefusesAMissingCollaborator(t *testing.T) {
	tests := []struct {
		name   string
		digest Digest
		log    dlog.Logger
	}{
		{name: "no digest", log: dlog.NewTestLogger()},
		{name: "no logger", digest: &fakeDigest{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			defer func() {
				if recover() == nil {
					t.Fatal("NewServer did not panic")
				}
			}()
			NewServer(tt.digest, tt.log)
		})
	}
}

func TestDismissDigestPassesTheDigestsAnswerThrough(t *testing.T) {
	tests := []struct {
		name     string
		answer   *newsdigestv1.DismissDigestResponse
		wantFail bool
	}{
		{name: "success", answer: &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Success{Success: &newsdigestv1.DismissDigestSuccess{}}}},
		{name: "an unknown digest", answer: &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Error{
			Error: &newsdigestv1.DismissDigestError{Cause: &newsdigestv1.DismissDigestError_UnknownDigest{UnknownDigest: &newsdigestv1.DismissDigestUnknownDigest{}}}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			digest := &fakeDigest{dismiss: tt.answer}
			log := dlog.NewTestLogger()
			rpc, _ := served(t, digest, log)
			// Act
			resp, err := rpc.DismissDigest(context.Background(), connect.NewRequest(&newsdigestv1.DismissDigestRequest{Id: &newsdigestv1.DigestId{Value: "d1"}}))
			// Assert
			if err != nil || resp.Msg.GetResult() == nil || (resp.Msg.GetSuccess() != nil) != (tt.answer.GetSuccess() != nil) {
				t.Fatalf("DismissDigest = %v, %v, want %v", resp, err, tt.answer)
			}
			if digest.dismissedID != "d1" || len(errorRecords(log)) != 0 {
				t.Fatalf("dismissed %q with records %v, want d1 and no ERROR", digest.dismissedID, log.Records())
			}
		})
	}
}

func TestDismissDigestAnswersAStoreFailureAsTheFailedArmAndRecordsIt(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	rpc, _ := served(t, &fakeDigest{dismissErr: errStore}, log)
	// Act
	resp, err := rpc.DismissDigest(context.Background(), connect.NewRequest(&newsdigestv1.DismissDigestRequest{Id: &newsdigestv1.DigestId{Value: "d1"}}))
	// Assert
	failed := resp.Msg.GetError().GetFailed()
	if err != nil || failed.GetReason() != errStore.Error() {
		t.Fatalf("DismissDigest = %v, %v, want the failed arm carrying %q", resp, err, errStore)
	}
	got := errorRecords(log)
	if len(got) != 1 || got[0].Context["digest"] != "d1" || got[0].Context["cause"] != errStore.Error() {
		t.Fatalf("records = %v, want one ERROR naming the digest and the cause", log.Records())
	}
}

func TestRedisplayDigestAnswersSuccessOrTheFailedArm(t *testing.T) {
	tests := []struct {
		name       string
		err        error
		wantFailed bool
	}{
		{name: "handled", err: nil},
		{name: "a store failure", err: errStore, wantFailed: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			rpc, _ := served(t, &fakeDigest{redisplay: tt.err}, log)
			// Act
			resp, err := rpc.RedisplayDigest(context.Background(), connect.NewRequest(&newsdigestv1.RedisplayDigestRequest{}))
			// Assert
			if err != nil {
				t.Fatalf("RedisplayDigest: %v", err)
			}
			if tt.wantFailed {
				if resp.Msg.GetError().GetFailed().GetReason() != errStore.Error() || len(errorRecords(log)) != 1 {
					t.Fatalf("response = %v, records = %v, want the failed arm and one ERROR", resp.Msg, log.Records())
				}
				return
			}
			if resp.Msg.GetSuccess() == nil || len(errorRecords(log)) != 0 {
				t.Fatalf("response = %v, records = %v, want success and no ERROR", resp.Msg, log.Records())
			}
		})
	}
}

func TestRefreshDigestPassesTheDigestsAnswerOrAnswersTheFailedArm(t *testing.T) {
	shownRun := &newsdigestv1.RefreshDigestResponse{Result: &newsdigestv1.RefreshDigestResponse_Success{Success: &newsdigestv1.RefreshDigestSuccess{
		Produced: &newsdigestv1.RefreshDigestSuccess_Shown{Shown: &newsdigestv1.RefreshDigestShown{Items: 3}}}}}
	tests := []struct {
		name       string
		answer     *newsdigestv1.RefreshDigestResponse
		err        error
		wantItems  uint32
		wantFailed bool
	}{
		{name: "a digest was made", answer: shownRun, wantItems: 3},
		{name: "a store failure", err: errStore, wantFailed: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			rpc, _ := served(t, &fakeDigest{refresh: tt.answer, refreshErr: tt.err}, log)
			// Act
			resp, err := rpc.RefreshDigest(context.Background(), connect.NewRequest(&newsdigestv1.RefreshDigestRequest{}))
			// Assert
			if err != nil {
				t.Fatalf("RefreshDigest: %v", err)
			}
			if tt.wantFailed {
				if resp.Msg.GetError().GetFailed().GetReason() != errStore.Error() || len(errorRecords(log)) != 1 {
					t.Fatalf("response = %v, records = %v, want the failed arm and one ERROR", resp.Msg, log.Records())
				}
				return
			}
			if resp.Msg.GetSuccess().GetShown().GetItems() != tt.wantItems || len(errorRecords(log)) != 0 {
				t.Fatalf("response = %v, want %d items and no ERROR", resp.Msg, tt.wantItems)
			}
		})
	}
}

func TestWatchDigestServesTheCurrentStandingFirstThenEveryChange(t *testing.T) {
	// Arrange
	digest := &fakeDigest{}
	digest.topic.Publish(shown("d1"))
	rpc, _ := served(t, digest, dlog.NewTestLogger())
	ctx, cancel := context.WithCancel(context.Background())
	stream, err := rpc.WatchDigest(ctx, connect.NewRequest(&newsdigestv1.WatchDigestRequest{}))
	if err != nil {
		t.Fatalf("WatchDigest: %v", err)
	}
	// Close reads the stream out, which an open watch never ends: the context
	// is cancelled first (defers run last-in first).
	defer func() { _ = stream.Close() }()
	defer cancel()
	// Act
	if !stream.Receive() {
		t.Fatalf("no first message: %v", stream.Err())
	}
	first := stream.Msg().GetShown().GetId().GetValue()
	digest.topic.Publish(none())
	if !stream.Receive() {
		t.Fatalf("no second message: %v", stream.Err())
	}
	// Assert
	if first != "d1" || stream.Msg().GetNone() == nil {
		t.Fatalf("first = %q, second = %v, want d1 and then none", first, stream.Msg())
	}
}

func TestShutdownEndsAStandingWatchInFlight(t *testing.T) {
	// Arrange
	digest := &fakeDigest{}
	digest.topic.Publish(none())
	rpc, srv := served(t, digest, dlog.NewTestLogger())
	ctx, cancel := context.WithCancel(context.Background())
	stream, err := rpc.WatchDigest(ctx, connect.NewRequest(&newsdigestv1.WatchDigestRequest{}))
	if err != nil {
		t.Fatalf("WatchDigest: %v", err)
	}
	defer func() { _ = stream.Close() }()
	defer cancel()
	if !stream.Receive() {
		t.Fatalf("no first message: %v", stream.Err())
	}
	// Act: Shutdown drains the stream's handler, which ends only once its
	// caller has read the stream out, so the read runs beside it.
	shutdown := make(chan error, 1)
	go func() { shutdown <- srv.Shutdown(context.Background()) }()
	received := stream.Receive()
	// Assert
	if received {
		t.Fatalf("a message after Shutdown: %v", stream.Msg())
	}
	if err := <-shutdown; err != nil {
		t.Fatalf("Shutdown: %v", err)
	}
}

func TestAWatchAskedOfADrainingServerIsRefusedAsUnavailable(t *testing.T) {
	// Arrange
	srv := NewServer(&fakeDigest{}, dlog.NewTestLogger())
	close(srv.draining)
	srv.drainingOnce.Do(func() {})
	// Act
	err := srv.WatchDigest(context.Background(), connect.NewRequest(&newsdigestv1.WatchDigestRequest{}), nil)
	// Assert
	if connect.CodeOf(err) != connect.CodeUnavailable || !errors.Is(err, errDraining) {
		t.Fatalf("WatchDigest = %v, want Unavailable wrapping errDraining", err)
	}
}
