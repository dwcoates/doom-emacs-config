package newsdigestfront

import (
	"context"
	"errors"
	"net"
	"path/filepath"
	"testing"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	newsdigestv1 "agentrepl/proto/newsdigest/v1"

	"agent-repld/internal/clock/clocktest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/newsdigestrpc"
	"agent-repld/internal/publish"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// fakeDigest is the service's digest with scripted answers.
type fakeDigest struct {
	dismiss   *newsdigestv1.DismissDigestResponse
	refresh   *newsdigestv1.RefreshDigestResponse
	redisplay error
	topic     publish.Topic[*newsdigestv1.WatchDigestResponse]
	dismissed chan string
}

func (f *fakeDigest) Dismiss(_ context.Context, req *newsdigestv1.DismissDigestRequest) (*newsdigestv1.DismissDigestResponse, error) {
	if f.dismissed != nil {
		f.dismissed <- req.GetId().GetValue()
	}
	return f.dismiss, nil
}

func (f *fakeDigest) Refresh(context.Context) (*newsdigestv1.RefreshDigestResponse, error) {
	return f.refresh, nil
}

func (f *fakeDigest) Redisplay(context.Context) error { return f.redisplay }

func (f *fakeDigest) Topic() *publish.Topic[*newsdigestv1.WatchDigestResponse] { return &f.topic }

// world is a client over a real service socket.
type world struct {
	client *Client
	log    *dlog.TestLogger
	clock  *clocktest.Scripted
	socket string
	srv    *newsdigestrpc.Server
	sdk    string
}

// newWorld builds a client for socket; when digest is non-nil the service
// serves it there.
func newWorld(t *testing.T, digest newsdigestrpc.Digest) *world {
	t.Helper()
	w := &world{log: dlog.NewTestLogger(), clock: clocktest.New(time.Now()), sdk: "0.2.97"}
	w.socket = filepath.Join(tempdirstest.ShortDir(t, "nf"), "n.sock")
	if digest != nil {
		ln, err := net.Listen("unix", w.socket)
		if err != nil {
			t.Fatalf("listen: %v", err)
		}
		t.Cleanup(func() { _ = ln.Close() })
		w.srv = newsdigestrpc.NewServer(digest, dlog.NewTestLogger())
		go func() { _ = w.srv.Serve(ln) }()
		t.Cleanup(func() { _ = w.srv.Shutdown(context.Background()) })
	}
	rpc, closeIdle := Dial(w.socket)
	t.Cleanup(closeIdle)
	client, err := New(Deps{RPC: rpc, CloseIdle: closeIdle, Log: w.log, Clock: w.clock,
		SDKVersion: func() (string, bool) { return w.sdk, w.sdk != "" }})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	w.client = client
	return w
}

func errorRecords(log *dlog.TestLogger, operation string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "error", Operation: operation})
}

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	rpc, closeIdle := Dial("/nonexistent.sock")
	full := Deps{RPC: rpc, CloseIdle: closeIdle, Log: dlog.NewTestLogger(), Clock: clocktest.New(time.Now()), SDKVersion: func() (string, bool) { return "", false }}
	tests := []struct {
		name   string
		mutate func(*Deps)
	}{
		{name: "no service client", mutate: func(d *Deps) { d.RPC = nil }},
		{name: "no idle closer", mutate: func(d *Deps) { d.CloseIdle = nil }},
		{name: "no logger", mutate: func(d *Deps) { d.Log = nil }},
		{name: "no clock", mutate: func(d *Deps) { d.Clock = nil }},
		{name: "no sdk version answer", mutate: func(d *Deps) { d.SDKVersion = nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			deps := full
			tt.mutate(&deps)
			// Act
			_, err := New(deps)
			// Assert
			if err == nil {
				t.Fatal("New succeeded, want a refusal")
			}
		})
	}
}

func TestDismissPassesTheRequestAndTheAnswerThrough(t *testing.T) {
	// Arrange
	digest := &fakeDigest{dismissed: make(chan string, 1), dismiss: &newsdigestv1.DismissDigestResponse{
		Result: &newsdigestv1.DismissDigestResponse_Success{Success: &newsdigestv1.DismissDigestSuccess{}}}}
	w := newWorld(t, digest)
	// Act
	resp, err := w.client.Dismiss(context.Background(), &agentreplv1.DismissNewsDigestRequest{Id: &frontendv1.NewsDigestId{Value: "d1"}})
	// Assert
	if err != nil || resp.GetSuccess() == nil || <-digest.dismissed != "d1" {
		t.Fatalf("Dismiss = %v, %v, want success for d1", resp, err)
	}
}

func TestAServiceFailureIsSurfacedAsAFailureAndRecorded(t *testing.T) {
	failedDismiss := &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Error{
		Error: &newsdigestv1.DismissDigestError{Cause: &newsdigestv1.DismissDigestError_Failed{Failed: &newsdigestv1.DismissDigestFailed{Reason: "locked"}}}}}
	failedRefresh := &newsdigestv1.RefreshDigestResponse{Result: &newsdigestv1.RefreshDigestResponse_Error{
		Error: &newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_Failed{Failed: &newsdigestv1.RefreshDigestFailed{Reason: "locked"}}}}}
	tests := []struct {
		name string
		op   string
		call func(*Client) error
	}{
		{name: "dismiss", op: opDismiss, call: func(c *Client) error {
			_, err := c.Dismiss(context.Background(), &agentreplv1.DismissNewsDigestRequest{Id: &frontendv1.NewsDigestId{Value: "d1"}})
			return err
		}},
		{name: "refresh", op: opRefresh, call: func(c *Client) error { _, err := c.Refresh(context.Background()); return err }},
		{name: "redisplay", op: opRedisplay, call: func(c *Client) error { return c.Redisplay(context.Background()) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			digest := &fakeDigest{dismiss: failedDismiss, refresh: failedRefresh, redisplay: errors.New("locked")}
			w := newWorld(t, digest)
			// Act
			err := tt.call(w.client)
			// Assert
			var failure *ServiceFailure
			if !errors.As(err, &failure) || failure.Reason != "locked" {
				t.Fatalf("%s = %v, want the service's failure", tt.name, err)
			}
			if len(errorRecords(w.log, tt.op)) != 1 {
				t.Fatalf("records = %v, want one ERROR under %s", w.log.Records(), tt.op)
			}
		})
	}
}

func TestACallThatCannotReachTheServiceIsUnavailableAndRecorded(t *testing.T) {
	tests := []struct {
		name string
		op   string
		call func(*Client) error
	}{
		{name: "dismiss", op: opDismiss, call: func(c *Client) error {
			_, err := c.Dismiss(context.Background(), &agentreplv1.DismissNewsDigestRequest{Id: &frontendv1.NewsDigestId{Value: "d1"}})
			return err
		}},
		{name: "refresh", op: opRefresh, call: func(c *Client) error { _, err := c.Refresh(context.Background()); return err }},
		{name: "redisplay", op: opRedisplay, call: func(c *Client) error { return c.Redisplay(context.Background()) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: no service listens on the socket.
			w := newWorld(t, nil)
			// Act
			err := tt.call(w.client)
			// Assert
			if !errors.Is(err, ErrUnavailable) || connect.CodeOf(err) != connect.CodeUnavailable {
				t.Fatalf("%s = %v, want Unavailable wrapping ErrUnavailable", tt.name, err)
			}
			if got := errorRecords(w.log, tt.op); len(got) != 1 || got[0].Context["cause"] == nil {
				t.Fatalf("records = %v, want one ERROR under %s carrying the cause", w.log.Records(), tt.op)
			}
		})
	}
}

func TestRunPublishesEachStandingTranslatedWithTheSDKVersion(t *testing.T) {
	// Arrange
	digest := &fakeDigest{}
	digest.topic.Publish(&newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_Shown{Shown: fullDigest()}})
	w := newWorld(t, digest)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	standings := w.client.Topic().Subscribe(ctx)
	done := make(chan error, 1)
	go func() { done <- w.client.Run(ctx) }()
	// Act
	first := <-standings
	digest.topic.Publish(&newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_None{None: &newsdigestv1.DigestNone{}}})
	second := <-standings
	cancel()
	// Assert
	if first.GetShown().GetId().GetValue() != "d1" || first.GetShown().GetHeader().GetSdkVersion().GetKnown().GetVersion() != "0.2.97" {
		t.Fatalf("first = %v, want the translated digest d1 with the SDK version", first)
	}
	if second.GetNone() == nil {
		t.Fatalf("second = %v, want none", second)
	}
	if err := <-done; err != nil {
		t.Fatalf("Run = %v, want a clean end with its context", err)
	}
}

func TestRunPublishesNoneWhenAServedWatchEnds(t *testing.T) {
	// Arrange
	digest := &fakeDigest{}
	digest.topic.Publish(&newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_Shown{Shown: fullDigest()}})
	w := newWorld(t, digest)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	standings := w.client.Topic().Subscribe(ctx)
	done := make(chan error, 1)
	go func() { done <- w.client.Run(ctx) }()
	if first := <-standings; first.GetShown() == nil {
		t.Fatalf("first = %v, want the digest", first)
	}
	// Act: the service goes away under the watch.
	if err := w.srv.Shutdown(context.Background()); err != nil {
		t.Fatalf("Shutdown: %v", err)
	}
	second := <-standings
	cancel()
	<-done
	// Assert
	if second.GetNone() == nil {
		t.Fatalf("second = %v, want none while the service is gone", second)
	}
	if got := dlog.FilterRecords(w.log.Records(), dlog.RecordQuery{Level: "info", Operation: opWatch}); len(got) == 0 {
		t.Fatalf("records = %v, want the ended watch recorded", w.log.Records())
	}
}

func TestRunEndsWithAnErrorWhenTheServiceNeverServes(t *testing.T) {
	// Arrange: no service listens on the socket.
	w := newWorld(t, nil)
	// Act
	err := w.client.Run(context.Background())
	// Assert
	if !errors.Is(err, ErrUnavailable) || len(errorRecords(w.log, opWatch)) != 1 {
		t.Fatalf("Run = %v, records = %v, want ErrUnavailable and one ERROR", err, w.log.Records())
	}
}

func TestAConnectionServingNoStandingWithinTheBoundIsRecordedAndKept(t *testing.T) {
	// Arrange: the service accepts and has no standing to serve yet.
	digest := &fakeDigest{}
	w := newWorld(t, digest)
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- w.client.Run(ctx) }()
	<-w.clock.Asked
	// Act
	w.clock.Fire <- time.Now()
	// The bound's record is written before the standing arrives: publishing one
	// now proves the connection was kept.
	standings := w.client.Topic().Subscribe(ctx)
	digest.topic.Publish(&newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_None{None: &newsdigestv1.DigestNone{}}})
	got := <-standings
	cancel()
	<-done
	// Assert
	if got.GetNone() == nil || len(errorRecords(w.log, opWatch)) != 1 {
		t.Fatalf("standing = %v, records = %v, want none served late and one ERROR for the bound", got, w.log.Records())
	}
}
