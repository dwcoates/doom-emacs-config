package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"agentrepl/logging/buildreport"

	"agent-repld/internal/dlog"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// shortDir is a directory whose path fits a unix socket's length limit.
func shortDir(t *testing.T) string { return tempdirstest.ShortDir(t, "cb") }

func records(log *dlog.TestLogger, level, op string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: level, Operation: op})
}

func TestListenBindsItsOwnSocketWithNoHolder(t *testing.T) {
	// Arrange
	socket := filepath.Join(shortDir(t), "own.sock")
	log := dlog.NewTestLogger()

	// Act
	ln, err := listen(options{socket: socket, listenFD: -1}, log)

	// Assert
	if err != nil {
		t.Fatalf("listen() error = %v", err)
	}
	defer func() { _ = ln.Close() }()
	if ln.Addr().String() != socket {
		t.Fatalf("listening on %s, want %s", ln.Addr(), socket)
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
	announceBuild(log, getenv)

	// Assert
	if _, err := os.Stat(buildreport.Path(dir, buildreport.ServiceChessboard)); err != nil {
		t.Fatalf("the report was not written: %v", err)
	}
	if r := records(log, dlog.LevelInfo, "daemon.chessboard.service.buildreport"); len(r) != 1 {
		t.Fatalf("INFO records = %+v, want the one report record", r)
	}
}

func TestRunLogIsInTheStateRootsLogsDir(t *testing.T) {
	// Arrange
	layout, err := stateroot.Root(t.TempDir(), "")
	if err != nil {
		t.Fatalf("Root(): %v", err)
	}

	// Act
	got := runLog(layout)

	// Assert
	if want := filepath.Join(layout.LogsDir(), "chessboard.run.log"); got != want {
		t.Fatalf("runLog() = %q, want %q", got, want)
	}
}

// TestTheServicesClosureImportsOnlyItsOwnProtoPackage pins the isolation
// contract (services/AGENTS.md, "An auxiliary service is isolated from the
// daemon"): the command's dependency closure holds chessboard.v1 and its
// Connect package, and no core proto package, so a core proto change never
// rebuilds the service.
func TestTheServicesClosureImportsOnlyItsOwnProtoPackage(t *testing.T) {
	// Arrange.
	cmd := exec.Command("go", "list", "-deps", "-f", "{{.ImportPath}}", ".")

	// Act.
	out, err := cmd.Output()
	if err != nil {
		t.Fatalf("go list -deps: %v", err)
	}

	// Assert.
	allowed := map[string]bool{
		"agentrepl/proto/chessboard/v1":                     true,
		"agentrepl/proto/chessboard/v1/chessboardv1connect": true,
	}
	var protos []string
	for _, pkg := range strings.Fields(string(out)) {
		if strings.HasPrefix(pkg, "agentrepl/proto/") {
			protos = append(protos, pkg)
			if !allowed[pkg] {
				t.Errorf("the service's closure imports %s, which is not its own proto package", pkg)
			}
		}
	}
	if len(protos) == 0 {
		t.Fatal("the service's closure imports no proto package: the check read nothing")
	}
}
