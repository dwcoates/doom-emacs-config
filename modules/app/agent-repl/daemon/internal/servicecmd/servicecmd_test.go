package servicecmd

import (
	"net"
	"net/http"
	"os"
	"path/filepath"
	"sync"
	"testing"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/logsite"
	"agentrepl/logging/metrics"

	"agent-repld/internal/dlog"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// MetricsRecord is a metrics.Record: the surface takes it as one.
var _ metrics.Record = testService.MetricsRecord(dlog.NewTestLogger())

// testService is a service named for these tests alone.
var testService = Service{Program: "agent-repl-test", Op: "daemon.servicecmd.test", Report: "agent-repl-test", HolderSocket: "test", Probe: 100 * time.Millisecond}

// shortDir is a directory whose path fits a unix socket's length limit.
func shortDir(t *testing.T) string { return tempdirstest.ShortDir(t, "sc") }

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
	got, err := testService.Listen(Where{ListenFD: int(file.Fd())}, log)

	// Assert
	if err != nil {
		t.Fatalf("Listen() error = %v", err)
	}
	_ = got.Close()
	if r := records(log, dlog.LevelInfo, testService.Op+".listen"); len(r) != 1 {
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
	_, err = testService.Listen(Where{ListenFD: int(file.Fd())}, log)

	// Assert
	if err == nil {
		t.Fatal("Listen() accepted a descriptor that is no listener")
	}
	if r := records(log, dlog.LevelError, testService.Op+".listen"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one refusal", r)
	}
}

func TestListenBindsItsOwnSocketWithNoHolder(t *testing.T) {
	// Arrange
	socket := filepath.Join(shortDir(t), "own.sock")
	log := dlog.NewTestLogger()

	// Act
	ln, err := testService.Listen(Where{Socket: socket, ListenFD: -1}, log)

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
	_, err = testService.Listen(Where{Socket: socket, ListenFD: -1}, log)

	// Assert
	if err == nil {
		t.Fatal("Listen() bound a socket another service holds")
	}
	if r := records(log, dlog.LevelError, testService.Op+".listen"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one refusal", r)
	}
}

func TestListenFailsAndRecordsWhenTheHolderIsAbsent(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	_, err := testService.Listen(Where{Holder: filepath.Join(shortDir(t), "no-holder.sock"), ListenFD: -1}, log)

	// Assert
	if err == nil {
		t.Fatal("Listen() took a listener from a holder that is not there")
	}
	if r := records(log, dlog.LevelError, testService.Op+".listen"); len(r) != 1 {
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
	if _, err := os.Stat(buildreport.Path(dir, testService.Report)); err != nil {
		t.Fatalf("the report was not written: %v", err)
	}
	if r := records(log, dlog.LevelInfo, testService.Op+".buildreport"); len(r) != 1 {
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
	if r := records(log, dlog.LevelError, testService.Op+".buildreport"); len(r) != 1 {
		t.Fatalf("ERROR records = %+v, want the one failed write", r)
	}
}

func TestMetricsRecordWritesUnderTheServicesOperation(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	testService.MetricsRecord(log)(dlog.LevelInfo, logsite.Msg("the surface is listening"), map[string]any{"address": "a"})

	// Assert
	if r := records(log, dlog.LevelInfo, testService.Op+".metrics"); len(r) != 1 || r[0].Context["address"] != "a" {
		t.Fatalf("records = %+v, want the one metrics record with its values", log.Records())
	}
}

func TestARefusalNamesTheProgram(t *testing.T) {
	_, err := testService.Listen(Where{Holder: filepath.Join(shortDir(t), "no-holder.sock"), ListenFD: -1}, dlog.NewTestLogger())

	if err == nil || err.Error()[:len(testService.Program)+1] != testService.Program+":" {
		t.Fatalf("Listen() = %v, want a refusal led by %s", err, testService.Program)
	}
}

func TestHTTPServerBoundsItsHeaders(t *testing.T) {
	srv := HTTPServer(http.NewServeMux())

	if srv.ReadHeaderTimeout != ReadHeaderTimeout || srv.Handler == nil {
		t.Fatalf("HTTPServer = %+v, want an h2c handler bounded by ReadHeaderTimeout", srv)
	}
}
