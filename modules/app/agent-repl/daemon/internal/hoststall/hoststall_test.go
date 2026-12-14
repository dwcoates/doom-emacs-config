package hoststall

import (
	"context"
	"testing"
	"time"
)

// clock is a manual clock the monitor reads.
type clock struct{ at time.Time }

func (c *clock) now() time.Time { return c.at }

// to moves the clock to MS milliseconds past its start.
func (c *clock) to(start time.Time, ms int) { c.at = start.Add(time.Duration(ms) * time.Millisecond) }

const period = 250 * time.Millisecond

func TestSinceMeasuresTheStallInItsWindow(t *testing.T) {
	// Each step moves the clock to a millisecond past the start and takes a
	// tick there ("tick") or marks the window's start there ("mark"); the
	// window is measured at endMS.
	type step struct {
		ms   int
		what string
	}
	tests := []struct {
		name        string
		steps       []step
		endMS       int
		wantElapsed time.Duration
		wantStalled time.Duration
	}{
		{
			name:        "ticks on time count no stall",
			steps:       []step{{0, "mark"}, {250, "tick"}, {500, "tick"}, {750, "tick"}, {1000, "tick"}},
			endMS:       1000,
			wantElapsed: time.Second, wantStalled: 0,
		},
		{
			name:        "a tick late by under a period counts no stall",
			steps:       []step{{0, "mark"}, {490, "tick"}, {740, "tick"}},
			endMS:       740,
			wantElapsed: 740 * time.Millisecond, wantStalled: 0,
		},
		{
			name:        "a gap of two periods or more counts all but its first period",
			steps:       []step{{0, "mark"}, {250, "tick"}, {2650, "tick"}, {2900, "tick"}},
			endMS:       2900,
			wantElapsed: 2900 * time.Millisecond, wantStalled: 2150 * time.Millisecond,
		},
		{
			name:        "a stall still under way counts to the moment it is asked about",
			steps:       []step{{0, "mark"}, {250, "tick"}},
			endMS:       2650,
			wantElapsed: 2650 * time.Millisecond, wantStalled: 2150 * time.Millisecond,
		},
		{
			name:        "a stall before the mark counts nothing",
			steps:       []step{{2400, "tick"}, {2400, "mark"}, {2650, "tick"}},
			endMS:       2650,
			wantElapsed: 250 * time.Millisecond, wantStalled: 0,
		},
		{
			name:        "a stall under way at the mark counts only its part after the mark",
			steps:       []step{{1000, "mark"}, {2400, "tick"}},
			endMS:       2400,
			wantElapsed: 1400 * time.Millisecond, wantStalled: 1400 * time.Millisecond,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			start := time.Unix(1000, 0)
			c := &clock{at: start}
			m := New(period, c.now)
			var mark Mark
			for _, s := range tt.steps {
				c.to(start, s.ms)
				switch s.what {
				case "tick":
					m.observe()
				case "mark":
					mark = m.Mark()
				}
			}
			c.to(start, tt.endMS)

			// Act
			elapsed, stalled := m.Since(mark)

			// Assert
			if elapsed != tt.wantElapsed || stalled != tt.wantStalled {
				t.Fatalf("Since = %v elapsed, %v stalled; want %v, %v", elapsed, stalled, tt.wantElapsed, tt.wantStalled)
			}
		})
	}
}

func TestFollowObservesEachTickUntilItsContextEnds(t *testing.T) {
	// Arrange
	start := time.Unix(1000, 0)
	c := &clock{at: start}
	m := New(period, c.now)
	mark := m.Mark()
	ticks := make(chan time.Time)
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan struct{})
	go func() {
		defer close(done)
		m.Follow(ctx, ticks)
	}()

	// Act: a tick after a 3s stall, then one more, whose receipt proves the
	// first was observed.
	c.to(start, 3000)
	ticks <- c.at
	c.to(start, 3250)
	ticks <- c.at
	cancel()
	<-done

	// Assert
	_, stalled := m.Since(mark)
	if stalled != 2750*time.Millisecond {
		t.Fatalf("stalled = %v, want the 3s gap less its first period", stalled)
	}
}

func TestNewRefusesAMonitorWithoutAPeriodOrAClock(t *testing.T) {
	tests := []struct {
		name   string
		period time.Duration
		now    func() time.Time
	}{
		{"no period", 0, time.Now},
		{"no clock", period, nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatalf("New(%v, clock) did not panic", tt.period)
				}
			}()

			// Act
			New(tt.period, tt.now)
		})
	}
}
