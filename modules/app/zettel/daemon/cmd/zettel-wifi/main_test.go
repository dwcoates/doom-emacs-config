package main

import (
	"os"
	"path/filepath"
	"syscall"
	"testing"

	"zettel/logging/buildreport"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/stateroot"
	"zettel/daemon/internal/tempdirs/tempdirstest"
)

// shortDir is a directory whose path fits a unix socket's length limit.
func shortDir(t *testing.T) string { return tempdirstest.ShortDir(t, "wf") }

func records(log *dlog.TestLogger, level, op string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: level, Operation: op})
}

func TestTheServiceIsThePersistentWifiServicesOwn(t *testing.T) {
	// Assert: the shared steps (servicemain) name this service.
	if service.Program != "zettel-wifi" || service.Op != "daemon.persistentwifi.service" || service.HolderSocket != holderSocketName || service.Build != buildreport.ServicePersistentWifi {
		t.Fatalf("service = %+v", service)
	}
}

func TestRunLogIsBesideTheThawGuardsInTheStateRoot(t *testing.T) {
	// Arrange
	layout, err := stateroot.Root(t.TempDir(), "")
	if err != nil {
		t.Fatalf("Root(): %v", err)
	}

	// Act
	got := runLog(layout)

	// Assert
	if want := filepath.Join(layout.LogsDir(), "persistent-wifi.run.log"); got != want {
		t.Fatalf("runLog() = %q, want %q", got, want)
	}
}

func TestHoldMachineKeepsAFreeMachine(t *testing.T) {
	// Act
	release, err := holdMachine(t.TempDir(), make(chan os.Signal), dlog.NewTestLogger())

	// Assert
	if err != nil || release == nil {
		t.Fatalf("holdMachine() = %v, %v; want a hold", release != nil, err)
	}
	release()
}

func TestASignalEndsTheWaitForTheMachine(t *testing.T) {
	// Arrange: another keeper holds the machine.
	dir := t.TempDir()
	other, err := holdMachine(dir, make(chan os.Signal), dlog.NewTestLogger())
	if err != nil || other == nil {
		t.Fatalf("holdMachine() = %v, %v; want a hold", other != nil, err)
	}
	defer other()
	sigc := make(chan os.Signal, 1)
	sigc <- syscall.SIGTERM

	// Act
	release, err := holdMachine(dir, sigc, dlog.NewTestLogger())

	// Assert
	if err != nil || release != nil {
		t.Fatalf("holdMachine() = %v, %v; want no hold and no error", release != nil, err)
	}
}
