package main

import (
	"path/filepath"
	"testing"

	"agentrepl/logging/buildreport"

	"agent-repld/internal/dlog"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// shortDir is a directory whose path fits a unix socket's length limit.
func shortDir(t *testing.T) string { return tempdirstest.ShortDir(t, "wf") }

func records(log *dlog.TestLogger, level, op string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: level, Operation: op})
}

func TestTheServiceIsThePersistentWifiServicesOwn(t *testing.T) {
	// Assert: the shared steps (servicemain) name this service.
	if service.Program != "agent-repl-wifi" || service.Op != "daemon.persistentwifi.service" || service.HolderSocket != holderSocketName || service.Build != buildreport.ServicePersistentWifi {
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
