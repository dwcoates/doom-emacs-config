package loginpty_test

import (
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/envc"
	"zettel/daemon/internal/loginpty"
)

func TestNewRejectsAMissingLogger(t *testing.T) {
	// Arrange.
	guard := envc.NewVendorGuard(envc.Load())

	// Act.
	_, err := loginpty.New(guard, "/bin/true", nil, newFakeObserver())

	// Assert.
	if err == nil {
		t.Fatal("New() = nil error, want a refusal for the missing logger")
	}
}

func TestResizeWinsize(t *testing.T) {
	// Arrange.
	r := loginpty.Resize{Rows: 50, Cols: 200}

	// Act.
	got := r.Winsize()

	// Assert.
	if got.Rows != 50 || got.Cols != 200 {
		t.Fatalf("Winsize() = %dx%d, want 50x200", got.Rows, got.Cols)
	}
}

func TestNewRejectsAMissingObserver(t *testing.T) {
	// Arrange.

	// Act.
	_, err := loginpty.New(envc.NewVendorGuard(envc.Load()), "/bin/true", dlog.NewTestLogger(), nil)

	// Assert.
	if err == nil {
		t.Fatal("New() = nil error, want a refusal for the missing observer")
	}
}
