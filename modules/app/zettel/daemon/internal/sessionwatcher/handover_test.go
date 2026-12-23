package sessionwatcher

import (
	"context"
	"errors"
	"testing"
	"time"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/sessionwatcher/watchtest"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// letGoHarness is a watcher whose shim handed on a session running turn-1 with
// a live shell, its main watch served through ptr-42, exactly as the relaunch
// engine leaves it: the old client is latched as standing down.
func letGoHarness(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t, Session{Started: sessionStarted("turn-1", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.main.Send(t, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-42"))
	h.rec.until(t, "footer.OnActivity")
	h.client.StandDown()
	h.w.LetGo()
	h.drainNow()
	return h
}

// TestLetGoClosesTheWatchesAndKeepsTheWork covers the moment between two
// shims: nothing is watched, and everything the session was doing stands.
func TestLetGoClosesTheWatchesAndKeepsTheWork(t *testing.T) {
	// Arrange, Act.
	h := letGoHarness(t)
	h.session.AwaitDrained(t)
	h.main.AwaitDrained(t)

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-1" {
		t.Fatalf("turn in flight = %v, want turn-1 still running", turn)
	}
	if live := h.w.LiveWork(); len(live.Shells) != 1 {
		t.Fatalf("live work = %+v, want the shell still live", live)
	}
	if !h.w.Connected() || h.w.Free() {
		t.Fatalf("connected = %v, free = %v; want the link drawn as it was and the workspace busy", h.w.Connected(), h.w.Free())
	}
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.let_go")["turn_in_flight"]; got != "turn-1" {
		t.Fatalf("the record names turn %v, want turn-1", got)
	}
}

// TestAShimThatLetGoLeavesUnheard covers the old shim's exit: it holds nothing
// of the session, so its death departs nothing and cuts nothing.
func TestAShimThatLetGoLeavesUnheard(t *testing.T) {
	// Arrange.
	h := letGoHarness(t)

	// Act.
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242})
	h.client.Links <- shimclient.LinkDead

	// Assert: the take-up below is ordered after the dead edge's read, so an
	// edge the watcher had acted on would show here.
	if h.w.ShimGone() {
		t.Fatal("ShimGone() = true between two shims, want the session standing")
	}
	next := watchtest.NewClient()
	if err := h.w.TakeUp(next); err != nil {
		t.Fatalf("TakeUp() = %v, want nil", err)
	}
	if _, gone := h.w.Departed(); gone || h.w.TurnInFlight() == nil {
		t.Fatalf("departed = %v, turn = %v; want the session running", gone, h.w.TurnInFlight())
	}
}

// TestTakeUpOpensEveryWatchOnTheNextShim covers the move: every watch opens on
// the new client, and the main agent's catches up from what was served.
func TestTakeUpOpensEveryWatchOnTheNextShim(t *testing.T) {
	// Arrange.
	h := letGoHarness(t)
	next := watchtest.NewClient()

	// Act.
	if err := h.w.TakeUp(next); err != nil {
		t.Fatalf("TakeUp() = %v, want nil", err)
	}

	// Assert.
	next.NextSessionOpen(t)
	main := next.NextAgentOpenFor(t, "")
	if got := main.Req.GetKnownThrough().GetValue(); got != "ptr-42" {
		t.Fatalf("the main watch opened known through %q, want ptr-42", got)
	}
	if shell := next.NextBashOpen(t); shell.Work.GetValue() != "w-1" {
		t.Fatalf("the shell watch opened on %q, want w-1", shell.Work.GetValue())
	}
	if h.hasRecord("warn", "daemon.sessionwatcher.reopen") {
		t.Fatal("an ordered move was warned about as a broken link's re-open")
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.take_up") {
		t.Fatal("the take-up has no info record")
	}
}

// TestAStandingTurnWaitIsAnsweredThroughTheNextShim covers what keeping the
// watcher is for: a wait begun on the old shim ends with the turn's own
// terminal, served by the new one.
func TestAStandingTurnWaitIsAnsweredThroughTheNextShim(t *testing.T) {
	// Arrange.
	h := letGoHarness(t)
	answered := make(chan error, 1)
	go func() {
		_, err := h.w.AwaitTurnEnd(context.Background(), "turn-1")
		answered <- err
	}()
	next := watchtest.NewClient()
	if err := h.w.TakeUp(next); err != nil {
		t.Fatalf("TakeUp() = %v, want nil", err)
	}
	main := next.NextAgentOpenFor(t, "")

	// Act.
	main.Stream.Send(t, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	select {
	case err := <-answered:
		if err != nil {
			t.Fatalf("AwaitTurnEnd() = %v, want the turn's end", err)
		}
	case <-time.After(waitDeadline):
		t.Fatal("the turn's end on the next shim never answered the standing wait")
	}
}

// TestTheNextShimsLinkIsTheOneRead covers the connectivity feed after a move.
func TestTheNextShimsLinkIsTheOneRead(t *testing.T) {
	// Arrange.
	h := letGoHarness(t)
	next := watchtest.NewClient()
	if err := h.w.TakeUp(next); err != nil {
		t.Fatalf("TakeUp() = %v, want nil", err)
	}

	// Act.
	next.SetReaped(shimclient.ExitInfo{PID: 4243, Code: 1})
	next.Links <- shimclient.LinkDead
	departed := h.awaitDeparture(t)

	// Assert.
	if departed.departure.Ordered || departed.departure.Cause != DepartureLinkDead {
		t.Fatalf("departure = %+v, want the new shim's own death", departed.departure)
	}
}

// TestTakeUpOnAClosedWatcherRefuses covers a workspace closed mid-move.
func TestTakeUpOnAClosedWatcherRefuses(t *testing.T) {
	// Arrange.
	h := letGoHarness(t)
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close() = %v, want nil", err)
	}
	next := watchtest.NewClient()

	// Act.
	err := h.w.TakeUp(next)

	// Assert.
	if !errors.Is(err, ErrWatcherClosed) {
		t.Fatalf("TakeUp() = %v, want ErrWatcherClosed", err)
	}
	next.NoSessionOpen(t)
}

// TestLostEndsTheWorkAsADeathDoes covers a let-go session no shim took up: its
// turn is cut and it departs unordered, though the daemon asked for the move.
func TestLostEndsTheWorkAsADeathDoes(t *testing.T) {
	// Arrange.
	h := letGoHarness(t)

	// Act.
	h.w.Lost("the next shim could not attach")
	departed := h.awaitDeparture(t)

	// Assert.
	ended, cut := find(h.rec.drain(), "lifecycle.OnTurnEnded")
	if !cut || *ended.turn != ids.TurnID("turn-1") || ended.close != wsm.CloseAgentDied {
		t.Fatalf("turn end = %+v (told %v), want turn-1 agent_died", ended, cut)
	}
	if departed.departure.Ordered || departed.departure.Cause != DepartureNotTakenUp {
		t.Fatalf("departure = %+v, want unordered, not taken up", departed.departure)
	}
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.lost")["reason"]; got != "the next shim could not attach" {
		t.Fatalf("the record's reason = %v, want the caller's", got)
	}
}

// TestLostWithoutALetGoSaysNothing covers the guard: only a session between
// two shims can be lost this way.
func TestLostWithoutALetGoSaysNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})

	// Act.
	h.w.Lost("nothing let it go")

	// Assert.
	if _, gone := h.w.Departed(); gone || h.w.TurnInFlight() == nil {
		t.Fatalf("departed = %v, turn = %v; want the session untouched", gone, h.w.TurnInFlight())
	}
}
