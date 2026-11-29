package main

import (
	"encoding/hex"
	"testing"

	"agentrepl/logging/buildreport"
)

func TestNewNonceIsSixteenHexDigitsAndFresh(t *testing.T) {
	// Act
	first, err1 := newNonce()
	second, err2 := newNonce()

	// Assert
	if err1 != nil || err2 != nil || len(first) != 16 || first == second {
		t.Fatalf("newNonce = %q, %q (%v, %v)", first, second, err1, err2)
	}
	if _, err := hex.DecodeString(first); err != nil {
		t.Fatalf("%q is not hex: %v", first, err)
	}
}

func TestTheServiceIsTheWatchersOwn(t *testing.T) {
	// Assert: the shared steps (servicemain) name this service.
	if service.Program != "agent-repl-watcher" || service.Op != "watcher.service" || service.HolderSocket != holderSocketName || service.Build != buildreport.ServiceWatcher {
		t.Fatalf("service = %+v", service)
	}
}
