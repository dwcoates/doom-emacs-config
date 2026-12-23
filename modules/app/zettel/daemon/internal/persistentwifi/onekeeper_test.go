package persistentwifi

import (
	"context"
	"path/filepath"
	"testing"

	"zettel/daemon/internal/dlog"
)

func keeperRecords(log *dlog.TestLogger, level string) int {
	return len(dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: level, Operation: opOneKeeper}))
}

func TestHoldMachineKeepsAFreeMachine(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	release, err := HoldMachine(context.Background(), t.TempDir(), log)

	// Assert
	if err != nil || release == nil || keeperRecords(log, "info") != 1 {
		t.Fatalf("HoldMachine() = %v, %v with %v; want a hold, recorded", release != nil, err, log.Records())
	}
	release()
}

func TestHoldMachineStandsByWhileAnotherInstallKeeps(t *testing.T) {
	// Arrange: another keeper stands, and the wait is over before it begins.
	dir := t.TempDir()
	other, err := HoldMachine(context.Background(), dir, dlog.NewTestLogger())
	if err != nil || other == nil {
		t.Fatalf("HoldMachine() = %v, %v; want a hold", other != nil, err)
	}
	defer other()
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	log := dlog.NewTestLogger()

	// Act
	release, err := HoldMachine(ctx, dir, log)

	// Assert: it stood by, then stopped, and both are recorded.
	if err != nil || release != nil || keeperRecords(log, "info") != 2 {
		t.Fatalf("HoldMachine() = %v, %v with %v; want no hold and no error, both steps recorded", release != nil, err, log.Records())
	}
}

func TestHoldMachineRecordsALockItCannotTake(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	_, err := HoldMachine(context.Background(), filepath.Join(t.TempDir(), "absent"), log)

	// Assert
	if err == nil || keeperRecords(log, "error") != 1 {
		t.Fatalf("HoldMachine() = %v with %v; want an error, recorded once", err, log.Records())
	}
}
