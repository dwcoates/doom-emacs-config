package loginrpc

import (
	"context"
	"testing"
	"time"

	loginv1 "agentrepl/proto/login/v1"
)

// nextEvent answers the watcher's next event, failing past awaitBound.
func nextEvent(t *testing.T, w *flowWatcher) *loginv1.WatchFlowsResponse {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), awaitBound)
	defer cancel()
	batch, err := w.next(ctx)
	if err != nil {
		t.Fatalf("next() = %v, want an event", err)
	}
	if len(batch) != 1 {
		t.Fatalf("batch = %v, want one event", batch)
	}
	return batch[0]
}

func TestAWatchersFirstEventIsTheStandingOfTheRootsOpenNow(t *testing.T) {
	// Arrange.
	flows := NewFlows()
	flows.LoginOpened("/roots/b")
	flows.LoginOpened("/roots/a")
	flows.LoginOpened("/roots/c")
	flows.LoginEnded("/roots/c")

	// Act.
	watcher, unwatch := flows.watch()
	defer unwatch()
	first := nextEvent(t, watcher).GetStanding()

	// Assert.
	got := first.GetOpenConfigDirs()
	if len(got) != 2 || got[0] != "/roots/a" || got[1] != "/roots/b" {
		t.Fatalf("standing = %v, want [/roots/a /roots/b] sorted, without the ended root", got)
	}
}

func TestAFreshServicesStandingIsEmptySoNoLostFlowReadsAsOpen(t *testing.T) {
	// Arrange / Act: a service that just booted has opened nothing.
	watcher, unwatch := NewFlows().watch()
	defer unwatch()

	// Assert.
	if got := nextEvent(t, watcher).GetStanding(); got == nil || len(got.GetOpenConfigDirs()) != 0 {
		t.Fatalf("first event = %v, want an empty standing", got)
	}
}

func TestEventsAfterTheStandingArriveInOrder(t *testing.T) {
	// Arrange.
	flows := NewFlows()
	watcher, unwatch := flows.watch()
	defer unwatch()
	nextEvent(t, watcher)

	// Act.
	flows.LoginOpened("/roots/a")
	flows.LoginEnded("/roots/a")
	ctx, cancel := context.WithTimeout(context.Background(), awaitBound)
	defer cancel()
	batch, err := watcher.next(ctx)

	// Assert.
	if err != nil || len(batch) != 2 || batch[0].GetOpened().GetConfigDir() != "/roots/a" || batch[1].GetEnded().GetConfigDir() != "/roots/a" {
		t.Fatalf("batch = %v (%v), want opened then ended for /roots/a", batch, err)
	}
}

func TestAnEventBeforeAWatcherRegistersIsInItsStandingNotAfterIt(t *testing.T) {
	// Arrange: the opening happens before the watcher exists.
	flows := NewFlows()
	flows.LoginOpened("/roots/a")

	// Act.
	watcher, unwatch := flows.watch()
	defer unwatch()
	flows.LoginOpened("/roots/b")
	ctx, cancel := context.WithTimeout(context.Background(), awaitBound)
	defer cancel()
	batch, err := watcher.next(ctx)

	// Assert: the standing and the later opening arrive together, once each.
	if err != nil || len(batch) != 2 {
		t.Fatalf("batch = %v (%v), want the standing and one opening", batch, err)
	}
	if got := batch[0].GetStanding().GetOpenConfigDirs(); len(got) != 1 || got[0] != "/roots/a" {
		t.Fatalf("standing = %v, want [/roots/a]", got)
	}
	if batch[1].GetOpened().GetConfigDir() != "/roots/b" {
		t.Fatalf("second event = %v, want the opening of /roots/b", batch[1])
	}
}

func TestAnUnwatchedWatcherHearsNothingMore(t *testing.T) {
	// Arrange.
	flows := NewFlows()
	watcher, unwatch := flows.watch()
	nextEvent(t, watcher)
	unwatch()

	// Act.
	flows.LoginOpened("/roots/a")

	// Assert.
	ctx, cancel := context.WithTimeout(context.Background(), 50*time.Millisecond)
	defer cancel()
	if batch, err := watcher.next(ctx); err == nil {
		t.Fatalf("an unwatched watcher heard %v", batch)
	}
}

func TestOpenCountFollowsOpeningsAndEndings(t *testing.T) {
	// Arrange.
	flows := NewFlows()

	// Act / Assert.
	flows.LoginOpened("/roots/a")
	flows.LoginOpened("/roots/b")
	if got := flows.OpenCount(); got != 2 {
		t.Fatalf("OpenCount() = %d, want 2", got)
	}
	flows.LoginEnded("/roots/a")
	if got := flows.OpenCount(); got != 1 {
		t.Fatalf("OpenCount() = %d, want 1", got)
	}
}
