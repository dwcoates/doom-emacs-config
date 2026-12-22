package backoff

import (
	"testing"
	"time"
)

func TestDoubling(t *testing.T) {
	cases := []struct {
		name     string
		first    time.Duration
		most     time.Duration
		failures int
		want     time.Duration
	}{
		{"the first failure waits first", time.Minute, time.Hour, 1, time.Minute},
		{"each further failure doubles the wait", time.Minute, time.Hour, 3, 4 * time.Minute},
		{"the wait is capped at most", time.Minute, time.Hour, 7, time.Hour},
		{"a first past most is capped at most", 2 * time.Hour, time.Hour, 1, time.Hour},
		{"a long run of failures cannot overflow", time.Millisecond, time.Second, 1 << 20, time.Second},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := Doubling(tc.first, tc.most, tc.failures)

			// Assert.
			if got != tc.want {
				t.Fatalf("Doubling(%s, %s, %d) = %s, want %s", tc.first, tc.most, tc.failures, got, tc.want)
			}
		})
	}
}

func TestDoublingPanicsOnACallersBug(t *testing.T) {
	cases := []struct {
		name     string
		first    time.Duration
		most     time.Duration
		failures int
	}{
		{"no failure yet", time.Second, time.Minute, 0},
		{"a first that is not positive", 0, time.Minute, 1},
		{"a most that is not positive", time.Second, 0, 1},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			defer func() {
				if recover() == nil {
					t.Fatalf("Doubling(%s, %s, %d) did not panic", tc.first, tc.most, tc.failures)
				}
			}()

			// Act.
			Doubling(tc.first, tc.most, tc.failures)
		})
	}
}
