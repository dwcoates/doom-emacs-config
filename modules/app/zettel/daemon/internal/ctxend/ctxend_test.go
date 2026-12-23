package ctxend

import (
	"context"
	"errors"
	"fmt"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/logging/logsite"
)

func TestIsNamesOnlyAContextEnding(t *testing.T) {
	tests := []struct {
		name string
		err  error
		want bool
	}{
		{name: "cancelled", err: context.Canceled, want: true},
		{name: "deadline exceeded", err: context.DeadlineExceeded, want: true},
		{name: "wrapped cancellation", err: fmt.Errorf("wsm: commit transaction: %w", context.Canceled), want: true},
		{name: "wrapped deadline", err: fmt.Errorf("outer: %w", fmt.Errorf("inner: %w", context.DeadlineExceeded)), want: true},
		{name: "a cancel cause's context error", err: func() error {
			ctx, cancel := context.WithCancelCause(context.Background())
			cancel(errors.New("the daemon is exiting"))
			return ctx.Err()
		}(), want: true},
		{name: "a failure", err: errors.New("database is locked"), want: false},
		{name: "no error", err: nil, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange in the table. Act.
			got := Is(tt.err)
			// Assert.
			if got != tt.want {
				t.Fatalf("Is(%v) = %v, want %v", tt.err, got, tt.want)
			}
		})
	}
}

func TestLogSplitsByWhetherTheContextEnded(t *testing.T) {
	tests := []struct {
		name         string
		err          error
		cutLevel     string
		wantLevel    string
		wantTemplate string
	}{
		{name: "cancelled", err: context.Canceled, cutLevel: dlog.LevelInfo, wantLevel: dlog.LevelInfo, wantTemplate: "the call was cut"},
		{name: "a debug cut", err: context.Canceled, cutLevel: dlog.LevelDebug, wantLevel: dlog.LevelDebug, wantTemplate: "the call was cut"},
		{name: "wrapped deadline", err: fmt.Errorf("read: %w", context.DeadlineExceeded), cutLevel: dlog.LevelInfo, wantLevel: dlog.LevelInfo, wantTemplate: "the call was cut"},
		{name: "a failure", err: errors.New("database is locked"), cutLevel: dlog.LevelInfo, wantLevel: dlog.LevelError, wantTemplate: "the call failed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()

			// Act.
			Log(tt.err, log, tt.cutLevel, "daemon.test", logsite.Msg("the call was cut"), logsite.Msg("the call failed"), dlog.Context{"k": "v"})

			// Assert.
			records := log.Records()
			if len(records) != 1 {
				t.Fatalf("records = %v, want one", records)
			}
			got := records[0]
			wantSite := logsite.Key(dlog.RuntimeDaemon, "zettel/daemon/internal/ctxend.TestLogSplitsByWhetherTheContextEnded", tt.wantTemplate)
			if got.Level != tt.wantLevel || got.Template != tt.wantTemplate || got.Operation != "daemon.test" || got.Context["k"] != "v" || got.Site != wantSite {
				t.Fatalf("recorded %+v, want %s %q with the fields, site %s", got, tt.wantLevel, tt.wantTemplate, wantSite)
			}
		})
	}
}

// TestWithLifeEndsWithEitherContext pins WithLife's guarantee to every
// caller: the answered context ends when its parent ends, when the lifetime
// ends, and when it is released, and not before any of them.
func TestWithLifeEndsWithEitherContext(t *testing.T) {
	tests := []struct {
		name string
		end  func(parent, life, release func())
		want bool
	}{
		{name: "nothing ended", end: func(_, _, _ func()) {}, want: false},
		{name: "the parent ended", end: func(parent, _, _ func()) { parent() }, want: true},
		{name: "the lifetime ended", end: func(_, life, _ func()) { life() }, want: true},
		{name: "released", end: func(_, _, release func()) { release() }, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			parent, endParent := context.WithCancel(context.Background())
			defer endParent()
			life, endLife := context.WithCancel(context.Background())
			defer endLife()
			ctx, release := WithLife(parent, life)
			defer release()

			// Act.
			tt.end(endParent, endLife, release)

			// Assert. The lifetime ends the context on its own goroutine
			// (context.AfterFunc), so an ending is awaited; the bound guards
			// a hang, and nothing ending is read at once.
			if !tt.want {
				if ctx.Err() != nil {
					t.Fatalf("the context ended with nothing ended: %v", ctx.Err())
				}
				return
			}
			select {
			case <-ctx.Done():
			case <-time.After(withLifeBound):
				t.Fatalf("the context did not end within %v", withLifeBound)
			}
		})
	}
}

// withLifeBound bounds a lifetime's end reaching the context: one goroutine
// woken by context.AfterFunc, microseconds on an idle host, left at a quarter
// second for a host the merge gate loads.
const withLifeBound = 250 * time.Millisecond

// TestWithLifeReleaseLeavesTheLifetime pins that releasing a call's context
// ends that context alone: the lifetime is its owner's to end, and outlives
// every call bound to it.
func TestWithLifeReleaseLeavesTheLifetime(t *testing.T) {
	// Arrange.
	life, endLife := context.WithCancel(context.Background())
	defer endLife()
	ctx, release := WithLife(context.Background(), life)

	// Act.
	release()

	// Assert.
	if !errors.Is(ctx.Err(), context.Canceled) {
		t.Fatalf("released context err = %v, want context.Canceled", ctx.Err())
	}
	if life.Err() != nil {
		t.Fatalf("the lifetime ended on release: %v", life.Err())
	}
}

// TestWithLifeOfAnEndedLifetimeIsEndedAtOnce pins that a lifetime already
// ended ends the answered context before WithLife returns, with no wait for
// context.AfterFunc's goroutine.
func TestWithLifeOfAnEndedLifetimeIsEndedAtOnce(t *testing.T) {
	// Arrange.
	life, endLife := context.WithCancel(context.Background())
	endLife()

	// Act.
	ctx, release := WithLife(context.Background(), life)
	defer release()

	// Assert.
	if !errors.Is(ctx.Err(), context.Canceled) {
		t.Fatalf("context err = %v, want context.Canceled at once", ctx.Err())
	}
}
