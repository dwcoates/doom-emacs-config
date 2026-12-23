package drain

import (
	"context"
	"errors"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// waitBound bounds each wait on the loop's goroutine. Every step it bounds
// takes under 50ms here; it is the package's failure ceiling, never a delay.
const waitBound = 5 * time.Second

// runBusy schedules a drain past its deadline over one busy workspace and runs
// the loop until its fire waits on that workspace. It answers the workspace,
// the gate its freeness waits on, and the loop's end.
func runBusy(t *testing.T, h *harness) (ids.WorkspaceID, chan struct{}, chan error) {
	t.Helper()
	ws := h.workspace(t, instant)
	h.freeness.SetFree(ws, false)
	gate := h.freeness.Gate(ws)
	if err := h.c.Schedule(context.Background(), wsm.DrainSchedule{Reason: deployReason(t), Deadline: instant, SetAt: instant}); err != nil {
		t.Fatalf("Schedule: %v", err)
	}
	return ws, gate, runLoop(t, h, func() { awaited(t, h.freeness.calls, "the fire's freeness wait") })
}

// runLoop runs the drain loop until the test ends, once REACHED returns.
func runLoop(t *testing.T, h *harness, reached func()) chan error {
	t.Helper()
	ctx, cancel := context.WithCancel(context.Background())
	ended := make(chan error, 1)
	go func() { ended <- h.c.Run(ctx) }()
	t.Cleanup(cancel)
	reached()
	return ended
}

// awaited receives from CH within the bound.
func awaited[T any](t *testing.T, ch <-chan T, what string) T {
	t.Helper()
	select {
	case v := <-ch:
		return v
	case <-time.After(waitBound):
		t.Fatalf("%s never came", what)
		panic("unreachable")
	}
}

func exited(h *harness) bool {
	select {
	case <-h.exits:
		return true
	default:
		return false
	}
}

// A WITHDRAWN FIRE NEVER STOPS THE DAEMON, however its workspace falls free
// afterwards (2026-12-23: a cancelled schedule's fire exited seventeen minutes
// after the cancel, in the middle of a handover).
func TestAFireWithdrawnWhileItWaitsNeverExits(t *testing.T) {
	tests := []struct {
		name     string
		withdraw func(t *testing.T, h *harness) error
	}{
		{name: "the schedule is cancelled", withdraw: func(_ *testing.T, h *harness) error {
			return h.c.Cancel(context.Background())
		}},
		{name: "the schedule is replaced by a later one", withdraw: func(t *testing.T, h *harness) error {
			return h.c.Schedule(context.Background(), wsm.DrainSchedule{
				Reason: deployReason(t), Deadline: instant.Add(time.Hour), SetAt: instant.Add(time.Second)})
		}},
		{name: "a handover begins", withdraw: func(_ *testing.T, h *harness) error { return h.c.StandAside() }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			_, gate, ended := runBusy(t, h)

			// Act
			if err := tt.withdraw(t, h); err != nil {
				t.Fatalf("withdraw: %v", err)
			}
			close(gate)
			awaited(t, h.clock.asked, "the loop's next wait")

			// Assert
			if exited(h) || len(h.announcer.Shutdowns()) != 0 {
				t.Fatalf("the withdrawn fire announced %d shutdowns or exited, want neither", len(h.announcer.Shutdowns()))
			}
			select {
			case err := <-ended:
				t.Fatalf("the loop ended with %v, want it to go on", err)
			default:
			}
			for _, rec := range records(h.log, opFire) {
				if rec.Level == "error" {
					t.Fatalf("a withdrawal was recorded as an error: %+v", rec)
				}
			}
		})
	}
}

func TestCancellingAFireUnderWayReleasesEveryDrainHold(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws, _, _ := runBusy(t, h)
	late := h.workspace(t, instant)

	// Act
	if err := h.c.Cancel(context.Background()); err != nil {
		t.Fatalf("Cancel: %v", err)
	}

	// Assert
	for _, id := range []ids.WorkspaceID{ws, late} {
		if _, held, err := h.db.Lease(context.Background(), id); err != nil || held {
			t.Fatalf("Lease(%s) after the cancel = (held %v, %v), want none", id, held, err)
		}
	}
}

// A WITHDRAWN FIRE LETS GO THE INTAKE IT HELD ITSELF, and tells the queue: this
// daemon goes on serving.
func TestAWithdrawnFireTellsTheQueueOfTheHoldsItReleased(t *testing.T) {
	// Arrange: no Schedule ran here, so the fire takes the hold itself.
	var told []ids.WorkspaceID
	h := newHarness(t, func(d *Deps) { d.LeaseChanged = func(ws ids.WorkspaceID) { told = append(told, ws) } })
	ws := h.workspace(t, instant)
	h.freeness.SetFree(ws, false)
	h.freeness.Gate(ws)
	done := make(chan error, 1)
	go func() {
		done <- h.fire(context.Background(), wsm.DrainSchedule{Reason: deployReason(t), Deadline: instant, SetAt: instant})
	}()
	awaited(t, h.freeness.calls, "the fire's freeness wait")

	// Act
	if err := h.c.StandAside(); err != nil {
		t.Fatalf("StandAside: %v", err)
	}

	// Assert
	if err := awaited(t, done, "the fire's end"); !errors.Is(err, errFireWithdrawn) {
		t.Fatalf("fire = %v, want it withdrawn", err)
	}
	if len(told) != 1 || told[0] != ws {
		t.Fatalf("lease changes told = %v, want [%s]", told, ws)
	}
}

func TestAReplacedSchedulesHoldsAreReleasedByTheCancel(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ws := h.workspace(t, instant)
	for _, after := range []time.Duration{time.Hour, 2 * time.Hour} {
		if err := h.c.Schedule(context.Background(), wsm.DrainSchedule{
			Reason: deployReason(t), Deadline: instant.Add(after), SetAt: instant}); err != nil {
			t.Fatalf("Schedule: %v", err)
		}
	}

	// Act
	if err := h.c.Cancel(context.Background()); err != nil {
		t.Fatalf("Cancel: %v", err)
	}

	// Assert
	if _, held, err := h.db.Lease(context.Background(), ws); err != nil || held {
		t.Fatalf("Lease after the cancel = (held %v, %v), want none", held, err)
	}
}

// PAST THE COMMIT NOTHING WITHDRAWS THE EXIT, and whoever asks is told so.
func TestAnExitAlreadyBegunIsNotWithdrawn(t *testing.T) {
	tests := []struct {
		name     string
		withdraw func(h *harness) error
		want     error
		op       string
	}{
		{name: "a cancel is refused", withdraw: func(h *harness) error { return h.c.Cancel(context.Background()) }, want: ErrNothingScheduled, op: opCancel},
		{name: "a handover is refused", withdraw: func(h *harness) error { return h.c.StandAside() }, want: ErrShuttingDown, op: opAside},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			s := wsm.DrainSchedule{Reason: deployReason(t), Deadline: instant, SetAt: instant}
			if err := h.c.Schedule(context.Background(), s); err != nil {
				t.Fatalf("Schedule: %v", err)
			}
			if err := h.fire(context.Background(), s); err != nil {
				t.Fatalf("fire: %v", err)
			}

			// Act
			err := tt.withdraw(h)

			// Assert
			if !errors.Is(err, tt.want) {
				t.Fatalf("withdraw = %v, want %v", err, tt.want)
			}
			if got := warnRecords(records(h.log, tt.op)); len(got) != 1 {
				t.Fatalf("warnings = %+v, want one", got)
			}
		})
	}
}

func TestACancelThatCannotClearTheScheduleLeavesItToFireAgain(t *testing.T) {
	// Arrange
	h := newHarness(t, func(d *Deps) { d.DB = failingClearDB{d.DB} })
	_, gate, _ := runBusy(t, h)

	// Act
	err := h.c.Cancel(context.Background())
	close(gate)

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("Cancel = %v, want the failed clear", err)
	}
	awaited(t, h.exits, "the standing schedule's exit")
}

func TestAScheduleFiresOnceAnAbandonedHandoverStandsBack(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.workspace(t, instant)
	if err := h.c.StandAside(); err != nil {
		t.Fatalf("StandAside: %v", err)
	}
	if err := h.c.Schedule(context.Background(), wsm.DrainSchedule{Reason: deployReason(t), Deadline: instant, SetAt: instant}); err != nil {
		t.Fatalf("Schedule: %v", err)
	}
	runLoop(t, h, func() { awaited(t, h.clock.asked, "the loop's wait while standing aside") })
	early := exited(h)

	// Act
	h.c.StandBack()

	// Assert
	if early {
		t.Fatalf("the schedule fired while the daemon stood aside")
	}
	awaited(t, h.exits, "the schedule's exit")
}

// THE NEWEST DAEMON NEVER EXITS FOR A SCHEDULE WHILE AN ELDER SERVES
// (2026-12-23 13:08:47: it did, and the elder had no successor for four
// minutes).
func TestAScheduleFiresOnlyOnceNoOlderDaemonRuns(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.elders = make(chan struct{})
	h.workspace(t, instant)
	if err := h.c.Schedule(context.Background(), wsm.DrainSchedule{Reason: deployReason(t), Deadline: instant, SetAt: instant}); err != nil {
		t.Fatalf("Schedule: %v", err)
	}
	runLoop(t, h, func() { awaited(t, h.clock.asked, "the loop's wait while an elder serves") })
	early := exited(h)

	// Act
	close(h.elders)

	// Assert
	if early {
		t.Fatalf("the schedule fired while an older daemon served")
	}
	awaited(t, h.exits, "the schedule's exit")
}

func TestNewRefusesWithoutAnEldersGoneAnswer(t *testing.T) {
	// Arrange
	var deps Deps
	newHarness(t, func(d *Deps) { deps = *d })
	deps.EldersGone = nil
	deps.Log = dlog.NewTestSurfaces()

	// Act
	_, err := New(deps)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "elders-gone") {
		t.Fatalf("New = %v, want the missing answer refused", err)
	}
}
