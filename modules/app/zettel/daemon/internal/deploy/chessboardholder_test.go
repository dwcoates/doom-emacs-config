package deploy

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"
	"testing"
)

// chessboardHeld makes the harness's chess board service loaded from its
// definition, and its socket one the declared holder "chessboard-holder" holds.
func chessboardHeld(t *testing.T, h *restarterHarness) {
	t.Helper()
	writeFile(t, filepath.Join(h.services.dir, ChessboardLabel+".plist"), "<plist/>")
	h.r.Holders = map[Component]string{ComponentChessboard: "chessboard-holder"}
}

func TestTheChessBoardServiceIsRestartedAfterItsSocketHolderIsEnsured(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	chessboardHeld(t, h)

	// Act
	err := h.r.RestartStandalone(context.Background(), Chessboard)

	// Assert
	if want := []string{"ensure-holder chessboard-holder", "define " + ChessboardLabel, "restart " + ChessboardLabel}; err != nil || fmt.Sprint(h.acts()) != fmt.Sprint(want) {
		t.Fatalf("RestartStandalone = %v, acts %v; want %v", err, h.acts(), want)
	}
	if fmt.Sprint(h.ensuredHolders) != "[chessboard-holder]" {
		t.Fatalf("ensured holders %v, want the service's own holder once", h.ensuredHolders)
	}
}

func TestTheChessBoardServiceIsNotRestartedWhenItsHolderCannotBeEnsured(t *testing.T) {
	// Arrange
	h := newRestarter(t)
	chessboardHeld(t, h)
	h.holderErr = errors.New("no holder serves")

	// Act
	err := h.r.RestartStandalone(context.Background(), Chessboard)

	// Assert: the refusal names the service and its holder, and nothing was started or restarted.
	if err == nil || !strings.Contains(err.Error(), "chessboard-holder") || !strings.Contains(err.Error(), Chessboard.Display) {
		t.Fatalf("RestartStandalone = %v, want the holder's failure naming the service and the holder", err)
	}
	if fmt.Sprint(h.acts()) != "[ensure-holder chessboard-holder]" {
		t.Fatalf("acts %v, want only the holder's failed ensure, and no service act", h.acts())
	}
}

func TestEnsuringTheChessBoardServiceLoadedEnsuresItsHolderFirst(t *testing.T) {
	// Arrange: the service is unloaded, its definition written.
	h := newRestarter(t)
	chessboardHeld(t, h)
	h.services.loaded[ChessboardLabel] = false

	// Act
	err := h.r.EnsureStandaloneLoaded(context.Background(), Chessboard)

	// Assert
	if err != nil || fmt.Sprint(h.ensuredHolders) != "[chessboard-holder]" {
		t.Fatalf("EnsureStandaloneLoaded = %v, holders %v; want the holder ensured", err, h.ensuredHolders)
	}
}

func TestAChessBoardServiceWhoseSocketNoDeclaredHolderHoldsEnsuresNoHolder(t *testing.T) {
	// Arrange: a harness's own socket, no declared holder.
	h := newRestarter(t)
	chessboardHeld(t, h)
	h.r.Holders = nil

	// Act
	err := h.r.RestartStandalone(context.Background(), Chessboard)

	// Assert
	if err != nil || len(h.ensuredHolders) != 0 {
		t.Fatalf("RestartStandalone = %v, holders %v; want no holder ensured", err, h.ensuredHolders)
	}
}
