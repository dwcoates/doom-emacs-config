package persistentwifi

import (
	"context"
	"os"
	"path/filepath"
	"syscall"
	"testing"

	"zettel/daemon/internal/dlog"
)

// anotherKeeper takes dir's lock on an open file description of its own, as
// another install's process does, and answers what lets it go.
func anotherKeeper(t *testing.T, dir string) func() {
	t.Helper()
	f, err := os.Open(dir)
	if err != nil {
		t.Fatalf("open the lock: %v", err)
	}
	t.Cleanup(func() { _ = f.Close() })
	if err := syscall.Flock(int(f.Fd()), syscall.LOCK_EX|syscall.LOCK_NB); err != nil {
		t.Fatalf("take the lock: %v", err)
	}
	return func() { _ = f.Close() }
}

func TestHoldMachineKeepsAFreeMachineAtOnce(t *testing.T) {
	// Arrange
	dir, log := t.TempDir(), dlog.NewTestLogger()

	// Act
	release, err := HoldMachine(context.Background(), dir, log)

	// Assert
	if err != nil || release == nil {
		t.Fatalf("HoldMachine() = %v, %v; want a hold", release != nil, err)
	}
	release()
	anotherKeeper(t, dir)
}

func TestHoldMachineTakesOverWhenTheOtherKeeperEnds(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	end := anotherKeeper(t, dir)
	log := dlog.NewTestLogger()
	held := make(chan bool, 1)
	go func() {
		release, err := HoldMachine(context.Background(), dir, log)
		held <- err == nil && release != nil
	}()
	if _, err := log.Await(t.Context(), dlog.RecordQuery{Level: "info", Operation: opOneKeeper}); err != nil {
		t.Fatalf("the service never stood by: %v", err)
	}

	// Act
	end()

	// Assert
	if !<-held {
		t.Fatal("HoldMachine() did not take over from the keeper that ended")
	}
}

func TestHoldMachineStandsDownWithItsContext(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	anotherKeeper(t, dir)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	release, err := HoldMachine(ctx, dir, dlog.NewTestLogger())

	// Assert
	if err != nil || release != nil {
		t.Fatalf("HoldMachine() = %v, %v; want no hold and no error", release != nil, err)
	}
}

func TestHoldMachineRecordsALockItCannotOpen(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	_, err := HoldMachine(context.Background(), filepath.Join(t.TempDir(), "absent"), log)

	// Assert
	if err == nil {
		t.Fatal("HoldMachine() accepted a lock that does not exist")
	}
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "error", Operation: opOneKeeper}); len(got) != 1 {
		t.Fatalf("error records = %v, want one", got)
	}
}
