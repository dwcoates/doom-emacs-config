package hostboot

import (
	"testing"
	"time"
)

// TestTimeAnswersAPlausibleBootInstant covers the one platform path this
// build has, whichever boot_*.go was compiled in.
func TestTimeAnswersAPlausibleBootInstant(t *testing.T) {
	// Arrange: the machine running the test booted after the epoch and
	// before now.
	now := time.Now()

	// Act
	got, err := Time()

	// Assert
	if err != nil {
		t.Fatalf("Time() error = %v", err)
	}
	if !got.After(time.Unix(0, 0)) || got.After(now) {
		t.Fatalf("Time() = %v, want an instant after the epoch and not after now (%v)", got, now)
	}
}

// TestTimeReadsOneFixedInstant pins the fact the daemon's life locks rest
// on: every read under one boot answers the same instant.
func TestTimeReadsOneFixedInstant(t *testing.T) {
	// Arrange / Act
	first, err1 := Time()
	second, err2 := Time()

	// Assert
	if err1 != nil || err2 != nil {
		t.Fatalf("Time() errors = %v, %v", err1, err2)
	}
	if !first.Equal(second) {
		t.Fatalf("Time() = %v then %v, want one fixed instant", first, second)
	}
}
