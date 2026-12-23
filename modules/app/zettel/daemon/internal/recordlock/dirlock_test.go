package recordlock

import (
	"context"
	"path/filepath"
	"testing"
)

func neverStandsBy(t *testing.T) func() {
	return func() { t.Error("the lock was read as held elsewhere") }
}

// holdDirectory takes DIR's lock, which must be free.
func holdDirectory(t *testing.T, dir string) func() {
	t.Helper()
	release, err := HoldDirectory(context.Background(), dir, neverStandsBy(t))
	if err != nil || release == nil {
		t.Fatalf("HoldDirectory() = %v, %v; want a hold", release != nil, err)
	}
	return release
}

func TestHoldDirectoryTakesAFreeLockAndLetsItGo(t *testing.T) {
	// Arrange
	dir := t.TempDir()

	// Act
	holdDirectory(t, dir)()

	// Assert
	holdDirectory(t, dir)()
}

func TestHoldDirectoryIsHandedTheLockWhenItsHolderLetsGo(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	first := holdDirectory(t, dir)

	// Act: the holder lets go once the second stands by.
	release, err := HoldDirectory(context.Background(), dir, first)

	// Assert
	if err != nil || release == nil {
		t.Fatalf("HoldDirectory() = %v, %v; want a hold", release != nil, err)
	}
	release()
}

func TestHoldDirectoryStandsDownWithItsContext(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	first := holdDirectory(t, dir)
	defer first()
	ctx, cancel := context.WithCancel(context.Background())

	// Act
	release, err := HoldDirectory(ctx, dir, cancel)

	// Assert
	if err != nil || release != nil {
		t.Fatalf("HoldDirectory() = %v, %v; want no hold and no error", release != nil, err)
	}
}

func TestHoldDirectoryRefusesADirectoryThatIsAbsent(t *testing.T) {
	// Act
	release, err := HoldDirectory(context.Background(), filepath.Join(t.TempDir(), "absent"), neverStandsBy(t))

	// Assert
	if err == nil || release != nil {
		t.Fatalf("HoldDirectory() = %v, %v; want an error", release != nil, err)
	}
}
