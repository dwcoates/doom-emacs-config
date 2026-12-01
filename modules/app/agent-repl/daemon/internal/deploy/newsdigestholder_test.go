package deploy

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"
	"testing"
)

// newsDigestHeld makes the harness's news digest service loaded from its
// definition, and its socket one the declared holder "newsdigest-holder" holds.
func newsDigestHeld(t *testing.T, h *restarterHarness) {
	t.Helper()
	writeFile(t, filepath.Join(h.services.dir, NewsDigestLabel+".plist"), "<plist/>")
	h.r.Holders = map[Component]string{ComponentPersistentWifi: "wifi-holder", ComponentNewsDigest: "newsdigest-holder"}
}

func TestTheNewsDigestServiceIsRestartedAfterItsOwnSocketHolderIsEnsured(t *testing.T) {
	// Arrange: both held services' holders are declared, so the one ensured proves which was asked.
	h := newRestarter(t)
	newsDigestHeld(t, h)

	// Act
	err := h.r.RestartStandalone(context.Background(), NewsDigest)

	// Assert
	if want := []string{"ensure-holder newsdigest-holder", "define " + NewsDigestLabel, "restart " + NewsDigestLabel}; err != nil || fmt.Sprint(h.acts()) != fmt.Sprint(want) {
		t.Fatalf("RestartStandalone = %v, acts %v; want %v", err, h.acts(), want)
	}
	if fmt.Sprint(h.ensuredHolders) != "[newsdigest-holder]" {
		t.Fatalf("ensured holders %v, want the news digest service's own holder once", h.ensuredHolders)
	}
}

func TestTheNewsDigestServiceIsNotRestartedWhenItsHolderCannotBeEnsured(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	newsDigestHeld(t, h)
	h.holderErr = errors.New("no holder serves")

	// Act
	err := h.r.RestartStandalone(context.Background(), NewsDigest)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "newsdigest-holder") || !strings.Contains(err.Error(), NewsDigest.Display) {
		t.Fatalf("RestartStandalone = %v, want the holder's failure naming the service and the holder", err)
	}
	if fmt.Sprint(h.acts()) != "[ensure-holder newsdigest-holder]" {
		t.Fatalf("acts %v, want only the holder's failed ensure, and no service act", h.acts())
	}
}

func TestEnsuringTheNewsDigestServiceLoadedEnsuresItsHolderFirst(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	newsDigestHeld(t, h)
	h.services.loaded[NewsDigestLabel] = false

	// Act
	err := h.r.EnsureStandaloneLoaded(context.Background(), NewsDigest)

	// Assert
	if err != nil || fmt.Sprint(h.ensuredHolders) != "[newsdigest-holder]" {
		t.Fatalf("EnsureStandaloneLoaded = %v, holders %v; want the holder ensured", err, h.ensuredHolders)
	}
}

func TestANewsDigestServiceWhoseSocketNoDeclaredHolderHoldsEnsuresNoHolder(t *testing.T) {
	// Arrange: a harness's own socket, no declared holder.
	h := newRestarter(t)
	newsDigestHeld(t, h)
	h.r.Holders = map[Component]string{}

	// Act
	err := h.r.RestartStandalone(context.Background(), NewsDigest)

	// Assert
	if err != nil || len(h.ensuredHolders) != 0 {
		t.Fatalf("RestartStandalone = %v, holders %v; want no holder ensured", err, h.ensuredHolders)
	}
}
