package main

import (
	"path/filepath"
	"testing"

	"agentrepl/logging/buildreport"

	"agent-repld/internal/servicemain"
	"agent-repld/internal/stateroot"
)

func TestTheServiceIsTheLoginServicesOwn(t *testing.T) {
	// Assert: the shared steps (servicemain) name this service.
	if service.Program != "agent-repl-login" || service.Op != "login.service" || service.HolderSocket != holderSocketName ||
		service.Build != buildreport.ServiceLogin || service.ProbeTimeout != servicemain.ProbeTimeout {
		t.Fatalf("service = %+v", service)
	}
}

func TestRunLogIsInTheStateRootsLogsDirectory(t *testing.T) {
	// Arrange
	layout, err := stateroot.Root(t.TempDir(), "")
	if err != nil {
		t.Fatal(err)
	}

	// Act
	got := runLog(layout)

	// Assert
	if got != filepath.Join(layout.LogsDir(), "login.run.log") {
		t.Fatalf("runLog = %s, want login.run.log in %s", got, layout.LogsDir())
	}
}
