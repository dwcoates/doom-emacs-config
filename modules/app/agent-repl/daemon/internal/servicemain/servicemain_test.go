package servicemain

import (
	"context"
	"errors"
	"net"
	"net/http"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"syscall"
	"testing"
	"time"

	"agentrepl/logging/buildreport"

	"agent-repld/internal/dlog"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// testService is a service as its command names itself.
var testService = Service{Program: "agent-repl-test", Op: "test.service", HolderSocket: "test", Build: buildreport.ServiceWatcher, ProbeTimeout: 100 * time.Millisecond}

// shortDir is a directory whose path fits a unix socket's length limit.
func shortDir(t *testing.T) string { return tempdirstest.ShortDir(t, "sm") }

func records(log *dlog.TestLogger, level, op string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: level, Operation: op})
}

func TestWaitForAnswersWhetherTheGroupFinishedWithinItsBound(t *testing.T) {
	tests := []struct {
		name  string
		hold  bool
		bound time.Duration
		want  bool
	}{
		{"a finished group is done", false, time.Second, true},
		{"a group still running past the bound is not", true, 20 * time.Millisecond, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var wg sync.WaitGroup
			release := make(chan struct{})
			if tt.hold {
				wg.Add(1)
				go func() { <-release; wg.Done() }()
				defer close(release)
			}

			// Act
			got := WaitFor(&wg, tt.bound)

			// Assert
			if got != tt.want {
				t.Fatalf("WaitFor() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestListenServesOnTheInheritedListener(t *testing.T) {
	// Arrange: a bound socket handed over as a file descriptor.
	ln, err := net.Listen("unix", filepath.Join(shortDir(t), "h.sock"))
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	t.Cleanup(func() { _ = ln.Close() })
	file, err := ln.(*net.UnixListener).File()
	if err != nil {
		t.Fatalf("File(): %v", err)
	}
	log := dlog.NewTestLogger()

	// Act
	got, err := testService.Listen(Listener{FD: int(file.Fd())}, log)

	// Assert
	if err != nil {
		t.Fatalf("Listen() error = %v", err)
	}
	_ = got.Close()
	if r := records(log, dlog.LevelInfo, "test.service.listen"); len(r) != 1 {
		t.Fatalf("INFO records = %+v, want the one inherited-listener record", r)
	}
}

func TestListenRefusesAnInheritedDescriptorThatIsNoListenerAndRecordsIt(t *testing.T) {
	// Arrange: a regular file's descriptor.
	file, err := os.Open(os.DevNull)
	if err != nil {
		t.Fatalf("open: %v", err)
	}
	log := dlog.NewTestLogger()

	// Act
	_, err = testService.Listen(Listener{FD: int(file.Fd())}, log)

	// Assert
	if err == nil {
		t.Fatal("Listen() accepted a descriptor that is no listener")
	}
	if r := records(log, dlog.LevelError, "test.service.listen"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one refusal", r)
	}
}

func TestListenBindsItsOwnSocketWithNoHolder(t *testing.T) {
	// Arrange
	socket := filepath.Join(shortDir(t), "own.sock")
	log := dlog.NewTestLogger()

	// Act
	ln, err := testService.Listen(Listener{Socket: socket, FD: -1}, log)

	// Assert
	if err != nil {
		t.Fatalf("Listen() error = %v", err)
	}
	defer func() { _ = ln.Close() }()
	if ln.Addr().String() != socket {
		t.Fatalf("listening on %s, want %s", ln.Addr(), socket)
	}
}

func TestListenRefusesASocketAnotherServiceHoldsAndRecordsIt(t *testing.T) {
	// Arrange: a live listener already holds the path.
	socket := filepath.Join(shortDir(t), "taken.sock")
	held, err := net.Listen("unix", socket)
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	defer func() { _ = held.Close() }()
	log := dlog.NewTestLogger()

	// Act
	_, err = testService.Listen(Listener{Socket: socket, FD: -1}, log)

	// Assert
	if err == nil {
		t.Fatal("Listen() bound a socket another service holds")
	}
	if r := records(log, dlog.LevelError, "test.service.listen"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one refusal", r)
	}
}

func TestListenFailsAndRecordsWhenTheHolderIsAbsent(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	_, err := testService.Listen(Listener{Holder: filepath.Join(shortDir(t), "no-holder.sock"), FD: -1}, log)

	// Assert
	if err == nil {
		t.Fatal("Listen() took a listener from a holder that is not there")
	}
	if r := records(log, dlog.LevelError, "test.service.listen"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one failed take", r)
	}
}

func TestAnnounceBuildWritesTheServicesReport(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	log := dlog.NewTestLogger()
	getenv := func(k string) string {
		if k == buildreport.DirEnv {
			return dir
		}
		return ""
	}

	// Act
	testService.AnnounceBuild(log, getenv)

	// Assert
	if _, err := os.Stat(buildreport.Path(dir, testService.Build)); err != nil {
		t.Fatalf("the report was not written: %v", err)
	}
	if r := records(log, dlog.LevelInfo, "test.service.buildreport"); len(r) != 1 {
		t.Fatalf("INFO records = %+v, want the one report record", r)
	}
}

func TestAnnounceBuildRecordsAReportItCannotWrite(t *testing.T) {
	// Arrange: the report directory is a file.
	blocker := filepath.Join(t.TempDir(), "file")
	if err := os.WriteFile(blocker, nil, 0o600); err != nil {
		t.Fatalf("write: %v", err)
	}
	log := dlog.NewTestLogger()

	// Act
	testService.AnnounceBuild(log, func(k string) string {
		if k == buildreport.DirEnv {
			return filepath.Join(blocker, "run")
		}
		return ""
	})

	// Assert
	if r := records(log, dlog.LevelError, "test.service.buildreport"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one failed write", r)
	}
}

// fakeServer serves until it is shut down, or answers serveErr at once;
// shutdownErr fails its drain.
type fakeServer struct {
	serveErr    error
	shutdownErr error
	stopped     chan struct{}
	shutdowns   int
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
	f.shutdowns++
	close(f.stopped)
	return f.shutdownErr
}

func TestServeStopsOnEachOfItsEnds(t *testing.T) {
	boom := errors.New("boom")
	tests := []struct {
		name    string
		arrange func(signals chan os.Signal, loopErrs chan error, srv *fakeServer)
		want    error
		record  string
	}{
		{name: "a termination signal", arrange: func(signals chan os.Signal, _ chan error, _ *fakeServer) { signals <- syscall.SIGTERM },
			record: "received a termination signal"},
		{name: "a loop's failure", arrange: func(_ chan os.Signal, loopErrs chan error, _ *fakeServer) { loopErrs <- boom }, want: boom},
		{name: "the server's own failure", arrange: func(_ chan os.Signal, _ chan error, srv *fakeServer) { srv.serveErr = boom }, want: boom,
			record: "serving ended on a failure"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			signals, loopErrs, srv := make(chan os.Signal, 1), make(chan error, 1), newFakeServer()
			tt.arrange(signals, loopErrs, srv)
			stopped := false
			log := dlog.NewTestLogger()

			// Act
			err := testService.Serve(Run{Server: srv, Signals: signals, LoopErrs: loopErrs, Stop: func() { stopped = true }, Loops: &sync.WaitGroup{},
				ShutdownGrace: time.Second, LoopsGrace: time.Second}, log)

			// Assert
			if !errors.Is(err, tt.want) && !(tt.want == nil && err == nil) {
				t.Fatalf("Serve = %v, want %v", err, tt.want)
			}
			if !stopped || srv.shutdowns != 1 {
				t.Fatalf("stopped %v, shutdowns %d; want the loops stopped and the server drained once", stopped, srv.shutdowns)
			}
			if tt.record != "" && len(dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "test.service", Message: tt.record})) != 1 {
				t.Fatalf("records = %+v, want %q", log.Records(), tt.record)
			}
			if len(dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "test.service", Message: "the service's stop steps ended"})) != 1 {
				t.Fatalf("records = %+v, want the stop recorded", log.Records())
			}
		})
	}
}

func TestServeAnswersAStopThatOverranItsBounds(t *testing.T) {
	// Arrange: the drain fails, and a loop outlives its bound.
	boom := errors.New("drain refused")
	signals := make(chan os.Signal, 1)
	signals <- syscall.SIGTERM
	srv := newFakeServer()
	srv.shutdownErr = boom
	var loops sync.WaitGroup
	loops.Add(1)
	release := make(chan struct{})
	go func() { <-release; loops.Done() }()
	defer close(release)
	log := dlog.NewTestLogger()

	// Act
	err := testService.Serve(Run{Server: srv, Signals: signals, Stop: func() {}, Loops: &loops, ShutdownGrace: time.Second, LoopsGrace: 20 * time.Millisecond}, log)

	// Assert
	if !errors.Is(err, boom) || !strings.Contains(err.Error(), "the loops did not end in time") {
		t.Fatalf("Serve = %v, want both the drain's failure and the loops' overrun", err)
	}
	for _, message := range []string{"draining in-flight requests failed", "the service's loops did not end within their bound"} {
		if len(dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "test.service", Message: message})) != 1 {
			t.Fatalf("records = %+v, want %q at ERROR", log.Records(), message)
		}
	}
}
