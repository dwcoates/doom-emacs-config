package servicecmd

import (
	"context"
	"errors"
	"net"
	"net/http"
	"os"
	"strings"
	"syscall"
	"testing"

	"agent-repld/internal/dlog"
)

// fakeServer serves until Shutdown, or fails at once with serveErr.
type fakeServer struct {
	serveErr    error
	shutdownErr error
	stopped     chan struct{}
}

func newFakeServer() *fakeServer { return &fakeServer{stopped: make(chan struct{})} }

func (f *fakeServer) Serve(net.Listener) error {
	if f.serveErr != nil {
		return f.serveErr
	}
	<-f.stopped
	return http.ErrServerClosed
}

func (f *fakeServer) Shutdown(context.Context) error {
	select {
	case <-f.stopped:
	default:
		close(f.stopped)
	}
	return f.shutdownErr
}

// untilStopped is a loop that runs until the service stops, answering how it
// ends.
func untilStopped(answer error) Loop {
	return Loop{Name: "steady", Run: func(ctx context.Context) error {
		<-ctx.Done()
		return answer
	}}
}

func signalled() chan os.Signal {
	sigc := make(chan os.Signal, 1)
	sigc <- syscall.SIGTERM
	return sigc
}

func TestServeStopsCleanlyOnATerminationSignal(t *testing.T) {
	for _, tc := range []struct {
		name string
		loop Loop
	}{
		{"a loop that ends with nil", untilStopped(nil)},
		{"a loop that ends with its context's cancellation", untilStopped(context.Canceled)},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()

			// Act
			err := testService.Serve(context.Background(), log, signalled(), newFakeServer(), nil, []Loop{tc.loop})

			// Assert
			if err != nil {
				t.Fatalf("Serve = %v, want a clean stop", err)
			}
			for _, message := range []string{"received a termination signal", "the service's stop steps ended"} {
				if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: testService.Op, Message: message}); !ok {
					t.Errorf("records = %+v, want %q", log.Records(), message)
				}
			}
			if errs := records(log, dlog.LevelError, testService.Op); len(errs) != 0 {
				t.Fatalf("ERROR records = %+v, want none", errs)
			}
		})
	}
}

func TestServeEndsOnALoopsFailureAndRecordsIt(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	broken := Loop{Name: "broken", Run: func(context.Context) error { return errors.New("the watcher died") }}

	// Act
	err := testService.Serve(context.Background(), log, make(chan os.Signal), newFakeServer(), nil, []Loop{broken, untilStopped(nil)})

	// Assert
	if err == nil || !strings.Contains(err.Error(), testService.Program+": loop broken: the watcher died") {
		t.Fatalf("Serve = %v, want the loop's failure", err)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: testService.Op, Message: "a service loop ended on a failure"})
	if !ok || rec.Context["loop"] != "broken" || rec.Context["cause"] != "the watcher died" {
		t.Fatalf("records = %+v, want the failure recorded with its loop and cause", log.Records())
	}
}

func TestServeEndsOnAServeFailureAndRecordsIt(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	srv := newFakeServer()
	srv.serveErr = errors.New("accept failed")

	// Act
	err := testService.Serve(context.Background(), log, make(chan os.Signal), srv, nil, []Loop{untilStopped(nil)})

	// Assert
	if !errors.Is(err, srv.serveErr) {
		t.Fatalf("Serve = %v, want the serve failure", err)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: testService.Op, Message: "serving ended on a failure"}); !ok {
		t.Fatalf("records = %+v, want the serve failure recorded", log.Records())
	}
}

func TestServeRecordsADrainThatFailed(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	srv := newFakeServer()
	srv.shutdownErr = errors.New("a request outlived the drain")

	// Act
	err := testService.Serve(context.Background(), log, signalled(), srv, nil, nil)

	// Assert
	if !errors.Is(err, srv.shutdownErr) {
		t.Fatalf("Serve = %v, want the drain's failure", err)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: testService.Op, Message: "draining in-flight requests failed"}); !ok {
		t.Fatalf("records = %+v, want the drain's failure recorded", log.Records())
	}
}

func TestServeRecordsALoopThatOutlivesItsStopBound(t *testing.T) {
	// Arrange: a loop that ignores its context until the test releases it.
	log := dlog.NewTestLogger()
	release := make(chan struct{})
	defer close(release)
	stuck := Loop{Name: "stuck", Run: func(context.Context) error { <-release; return nil }}

	// Act
	err := testService.Serve(context.Background(), log, signalled(), newFakeServer(), nil, []Loop{stuck})

	// Assert
	if err == nil || !strings.Contains(err.Error(), "the loops did not end in time") {
		t.Fatalf("Serve = %v, want the overrun", err)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: testService.Op, Message: "the service's loops did not end within their bound"}); !ok {
		t.Fatalf("records = %+v, want the overrun recorded", log.Records())
	}
}
