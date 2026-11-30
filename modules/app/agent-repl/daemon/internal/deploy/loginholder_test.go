package deploy

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"
	"testing"
)

// loginHeld makes the harness's login service loaded from its definition, and
// its socket one the declared holder "login-holder" holds.
func loginHeld(t *testing.T, h *restarterHarness) {
	t.Helper()
	writeFile(t, filepath.Join(h.services.dir, LoginLabel+".plist"), "<plist/>")
	h.r.Holders = map[Component]string{ComponentLogin: "login-holder"}
}

func TestTheLoginServiceIsRestartedAfterItsSocketHolderIsEnsured(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	loginHeld(t, h)
	h.r.Holders[ComponentPersistentWifi] = "wifi-holder"

	// Act
	err := h.r.RestartStandalone(context.Background(), Login)

	// Assert: only the login service's own holder is ensured.
	if want := []string{"ensure-holder login-holder", "define " + LoginLabel, "restart " + LoginLabel}; err != nil || fmt.Sprint(h.acts()) != fmt.Sprint(want) {
		t.Fatalf("RestartStandalone = %v, acts %v; want %v", err, h.acts(), want)
	}
	if fmt.Sprint(h.ensuredHolders) != "[login-holder]" {
		t.Fatalf("ensured holders %v, want the login service's own holder once", h.ensuredHolders)
	}
}

func TestTheLoginServiceIsNotRestartedWhenItsHolderCannotBeEnsured(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	loginHeld(t, h)
	h.holderErr = errors.New("no holder serves")

	// Act
	err := h.r.RestartStandalone(context.Background(), Login)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "login-holder") || !strings.Contains(err.Error(), Login.Display) {
		t.Fatalf("RestartStandalone = %v, want the holder's failure naming the service and the holder", err)
	}
	if fmt.Sprint(h.acts()) != "[ensure-holder login-holder]" {
		t.Fatalf("acts %v, want only the holder's failed ensure, and no service act", h.acts())
	}
}

func TestEnsuringTheLoginServiceLoadedEnsuresItsHolderFirst(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	loginHeld(t, h)
	h.services.loaded[LoginLabel] = false

	// Act
	err := h.r.EnsureStandaloneLoaded(context.Background(), Login)

	// Assert
	if err != nil || fmt.Sprint(h.ensuredHolders) != "[login-holder]" {
		t.Fatalf("EnsureStandaloneLoaded = %v, holders %v; want the holder ensured", err, h.ensuredHolders)
	}
}

func TestALoginServiceWhoseSocketNoDeclaredHolderHoldsEnsuresNoHolder(t *testing.T) {
	// Arrange: a harness's own socket, no declared holder.
	h := newRestarter(t)
	loginHeld(t, h)
	h.r.Holders = nil

	// Act
	err := h.r.RestartStandalone(context.Background(), Login)

	// Assert
	if err != nil || len(h.ensuredHolders) != 0 {
		t.Fatalf("RestartStandalone = %v, holders %v; want none ensured", err, h.ensuredHolders)
	}
}
