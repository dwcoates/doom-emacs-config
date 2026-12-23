package hotspotpace

import (
	"context"
	"errors"
	"testing"
	"time"

	"zettel/daemon/internal/clock/clocktest"
	"zettel/daemon/internal/dlog"
)

var cadence = Cadence{Normal: time.Minute, OnHotspot: 10 * time.Minute}

func TestCadenceValidate(t *testing.T) {
	tests := []struct {
		name    string
		c       Cadence
		wantErr bool
	}{
		{"slower on the hotspot", cadence, false},
		{"the same on the hotspot", Cadence{Normal: time.Minute, OnHotspot: time.Minute}, false},
		{"no normal interval", Cadence{OnHotspot: time.Minute}, true},
		{"faster on the hotspot", Cadence{Normal: time.Minute, OnHotspot: time.Second}, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := tt.c.Validate()

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("Validate() = %v, wantErr %v", err, tt.wantErr)
			}
		})
	}
}

func TestEveryFollowsThePace(t *testing.T) {
	tests := []struct {
		name string
		on   bool
		want time.Duration
	}{
		{"off the hotspot", false, cadence.Normal},
		{"on the hotspot", true, cadence.OnHotspot},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			p := New(dlog.NewTestLogger())
			p.Set(tt.on)

			// Act
			got := p.Every(cadence)

			// Assert
			if got != tt.want {
				t.Fatalf("Every() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestSetRecordsEachChangeOnce(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	p := New(log)

	// Act
	p.Set(false)
	p.Set(true)
	p.Set(true)
	p.Set(false)

	// Assert
	recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPace})
	want := []string{
		"the Mac joined the phone hotspot; background network work slows to its hotspot cadence",
		"the Mac left the phone hotspot; background network work is back at its normal cadence",
	}
	if len(recs) != len(want) {
		t.Fatalf("records = %v, want %v", recs, want)
	}
	for i, r := range recs {
		if r.Message != want[i] {
			t.Fatalf("record %d = %q, want %q", i, r.Message, want[i])
		}
	}
}

func TestChangedClosesOnAChangeOnly(t *testing.T) {
	// Arrange
	p := New(dlog.NewTestLogger())
	changed := p.Changed()

	// Act
	p.Set(false)
	unchanged := isClosed(changed)
	p.Set(true)

	// Assert
	if unchanged {
		t.Fatal("Changed closed on a Set that changed nothing")
	}
	if !isClosed(changed) {
		t.Fatal("Changed stayed open across a change")
	}
}

func isClosed(ch <-chan struct{}) bool {
	select {
	case <-ch:
		return true
	default:
		return false
	}
}

func TestLoopRunsAtOnceThenEveryInterval(t *testing.T) {
	// Arrange
	p := New(dlog.NewTestLogger())
	clk := clocktest.New(time.Time{})
	ran := make(chan struct{}, 8)
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)

	// Act
	go func() { done <- p.Loop(ctx, clk, cadence, func(context.Context) { ran <- struct{}{} }) }()
	<-ran
	first := <-clk.Asked
	clk.Fire <- time.Time{}
	<-ran
	second := <-clk.Asked
	cancel()

	// Assert
	if first != cadence.Normal || second != cadence.Normal {
		t.Fatalf("waits = %v, %v, want %v each", first, second, cadence.Normal)
	}
	if err := <-done; !errors.Is(err, context.Canceled) {
		t.Fatalf("Loop() = %v, want its context's end", err)
	}
}

func TestAWaitStartsAgainAtTheNewIntervalWhenThePaceChanges(t *testing.T) {
	// Arrange
	p := New(dlog.NewTestLogger())
	clk := clocktest.New(time.Time{})
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	done := make(chan error, 1)
	go func() { done <- p.Wait(ctx, clk, cadence) }()
	first := <-clk.Asked

	// Act
	p.Set(true)
	second := <-clk.Asked
	clk.Fire <- time.Time{}

	// Assert
	if first != cadence.Normal || second != cadence.OnHotspot {
		t.Fatalf("waits = %v then %v, want %v then %v", first, second, cadence.Normal, cadence.OnHotspot)
	}
	if err := <-done; err != nil {
		t.Fatalf("Wait() = %v, want nil once the interval passed", err)
	}
}

func TestNewRefusesNoLogger(t *testing.T) {
	// Arrange
	defer func() {
		if recover() == nil {
			t.Fatal("New(nil) did not panic")
		}
	}()

	// Act
	New(nil)
}
