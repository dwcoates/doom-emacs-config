package merge

import (
	"errors"
	"strings"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agentrepl/testrun/seatwait"
)

// seatWaitLine is a runner's line waiting for a seat, all held by fix-footer.
func seatWaitLine() string {
	w := seatwait.Wait{Reason: seatwait.Ceiling, Reading: seatwait.Reading{Holders: []seatwait.Holder{{Workspace: "fix-footer"}}, AvailableMiB: 30720, WiredMiB: 20480, CeilingMiB: 20480, FloorMiB: 10240, Rank: 10}}
	return "[agent-repl-tests] " + w.Line()
}

// seatTookLine is a runner's line taking its seat.
func seatTookLine() string {
	return "[agent-repl-tests] " + seatwait.TookLine(1, 5, "1m40s", seatwait.Reading{})
}

func TestTheSuiteTrackerFollowsEachLine(t *testing.T) {
	tests := []struct {
		name      string
		before    []string
		line      string
		wantMoved bool
		wantSuite string
		wantState suiteState
		wantRows  int
	}{
		{name: "a suite starting stands its row", line: "[agent-repl-tests] daemon: starting",
			wantMoved: true, wantSuite: "daemon", wantState: suiteStateRunning, wantRows: 1},
		{name: "a suite passing moves its row", before: []string{"[agent-repl-tests] daemon: starting"}, line: "[agent-repl-tests] daemon: passed in 2s",
			wantMoved: true, wantSuite: "daemon", wantState: suiteStatePassed, wantRows: 1},
		{name: "a reused suite stands its row", line: reusedLine,
			wantMoved: true, wantSuite: "daemon", wantState: suiteStateReused, wantRows: 1},
		{name: "a started suite's planned total moves its row, as no edge", before: []string{"[agent-repl-tests] daemon: starting"}, line: "[agent-repl-tests] daemon: 3 units planned",
			wantMoved: true, wantRows: 1},
		{name: "an unstarted suite's planned total moves nothing", line: "[agent-repl-tests] daemon: 3 units planned"},
		{name: "a seat wait moves the view", line: seatWaitLine(), wantMoved: true},
		{name: "a seat taken after a wait moves the view", before: []string{seatWaitLine()}, line: seatTookLine(), wantMoved: true},
		{name: "a seat taken with no wait moves nothing", line: seatTookLine()},
		{name: "an ordinary line moves nothing", line: "ok  	agent-repld/internal/merge	1.2s"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tr := newSuiteTracker(func() int64 { return 7 }, nil)
			for _, line := range tt.before {
				if _, err := tr.take(line); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			got, err := tr.take(tt.line)

			// Assert
			view := tr.view(nil)
			if err != nil || got.moved != tt.wantMoved || got.suite != tt.wantSuite || (tt.wantSuite != "" && got.state != tt.wantState) || len(view.GetSuites()) != tt.wantRows {
				t.Fatalf("take = (%+v, %v), rows %d; want moved %v, suite %q %v, rows %d", got, err, len(view.GetSuites()), tt.wantMoved, tt.wantSuite, tt.wantState, tt.wantRows)
			}
		})
	}
}

func TestTheSuiteTrackerKeepsASeatWaitsStartAndClearsItOnTheSeat(t *testing.T) {
	// Arrange
	now := int64(7)
	tr := newSuiteTracker(func() int64 { return now }, nil)

	// Act
	_, _ = tr.take(seatWaitLine())
	now = 99
	_, _ = tr.take(seatWaitLine())
	waiting := tr.view(nil).GetSeatWait()
	_, _ = tr.take(seatTookLine())

	// Assert
	if waiting.GetStartedAtMs() != 7 || tr.view(nil).GetSeatWait() != nil {
		t.Fatalf("wait started %d, then %v; want the first wait's start kept and the seat clearing it", waiting.GetStartedAtMs(), tr.view(nil).GetSeatWait())
	}
}

func TestTheSuiteTrackerNamesALineItCannotRead(t *testing.T) {
	tests := []struct {
		name string
		line string
		want error
	}{
		{name: "an unreadable seat line", line: "[agent-repl-tests] " + seatwait.Marker + "waiting, reason=gremlins (x); holders=[]; available=1MiB wired=0MiB ceiling=1MiB floor=1MiB rank=0", want: errSeatLine},
		{name: "an uncountable line", line: strings.TrimSuffix(unreadableTotal, "\n"), want: errCountLine},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tr := newSuiteTracker(func() int64 { return 7 }, nil)

			// Act
			got, err := tr.take(tt.line)

			// Assert: the line moves nothing.
			if !errors.Is(err, tt.want) || got.moved || len(tr.view(nil).GetSuites()) != 0 || tr.view(nil).GetSeatWait() != nil {
				t.Fatalf("take = (%+v, %v); want %v and nothing moved", got, err, tt.want)
			}
		})
	}
}

func TestResettingTheSuiteTrackerForgetsEverySuiteAndWait(t *testing.T) {
	// Arrange
	tr := newSuiteTracker(func() int64 { return 7 }, nil)
	for _, line := range []string{"[agent-repl-tests] daemon: starting", seatWaitLine()} {
		if _, err := tr.take(line); err != nil {
			t.Fatal(err)
		}
	}

	// Act
	tr.reset()

	// Assert
	if view := tr.view(nil); len(view.GetSuites()) != 0 || view.GetSeatWait() != nil {
		t.Fatalf("view = %v; want nothing left", view)
	}
}

// suiteStanding names a tracked row's state, for comparing a whole view.
func suiteStanding(suite *frontendv1.FeedMergeTestSuite) string {
	switch {
	case suite.GetWaiting() != nil:
		return suite.GetName() + "=waiting"
	case suite.GetRunning() != nil:
		return suite.GetName() + "=running"
	case suite.GetPassed() != nil:
		return suite.GetName() + "=passed"
	case suite.GetFailed() != nil:
		return suite.GetName() + "=failed"
	case suite.GetReused() != nil:
		return suite.GetName() + "=reused"
	}
	return suite.GetName() + "=unset"
}

// THE TRACKER LISTS EVERY ANTICIPATED SUITE FROM ITS START, each waiting
// until the runner starts it, in the anticipated order; a suite the runner
// starts that was not anticipated follows them.
func TestTheSuiteTrackerListsEveryAnticipatedSuiteWaitingUntilItStarts(t *testing.T) {
	tests := []struct {
		name  string
		lines []string
		want  []string
	}{
		{name: "before any line every anticipated suite waits",
			want: []string{"daemon=waiting", "webapp=waiting", "e2e=waiting"}},
		{name: "a suite starting moves its own row in place",
			lines: []string{"[agent-repl-tests] webapp: starting"},
			want:  []string{"daemon=waiting", "webapp=running", "e2e=waiting"}},
		{name: "a seat wait leaves every anticipated suite waiting",
			lines: []string{seatWaitLine()},
			want:  []string{"daemon=waiting", "webapp=waiting", "e2e=waiting"}},
		{name: "a reused suite settles from waiting",
			lines: []string{reusedLine},
			want:  []string{"daemon=reused", "webapp=waiting", "e2e=waiting"}},
		{name: "an unanticipated suite follows the anticipated ones",
			lines: []string{"[agent-repl-tests] shellcheck: starting"},
			want:  []string{"daemon=waiting", "webapp=waiting", "e2e=waiting", "shellcheck=running"}},
		{name: "a waiting suite's planned total moves nothing",
			lines: []string{"[agent-repl-tests] daemon: 3 units planned"},
			want:  []string{"daemon=waiting", "webapp=waiting", "e2e=waiting"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tr := newSuiteTracker(func() int64 { return 7 }, []string{"daemon", "webapp", "e2e"})

			// Act
			for _, line := range tt.lines {
				if _, err := tr.take(line); err != nil {
					t.Fatal(err)
				}
			}

			// Assert
			var got []string
			for _, suite := range tr.view(nil).GetSuites() {
				got = append(got, suiteStanding(suite))
				if suite.GetWaiting() != nil && (suite.GetCounts() != nil || len(suite.GetOutput()) != 0) {
					t.Fatalf("waiting suite %v carries counts or output", suite)
				}
			}
			if !equal(got, tt.want) {
				t.Fatalf("suites = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestResettingTheSuiteTrackerListsEveryAnticipatedSuiteWaitingAgain(t *testing.T) {
	// Arrange
	tr := newSuiteTracker(func() int64 { return 7 }, []string{"daemon", "webapp"})
	for _, line := range []string{"[agent-repl-tests] daemon: starting", "[agent-repl-tests] daemon: passed in 2s"} {
		if _, err := tr.take(line); err != nil {
			t.Fatal(err)
		}
	}

	// Act
	tr.reset()

	// Assert
	var got []string
	for _, suite := range tr.view(nil).GetSuites() {
		got = append(got, suiteStanding(suite))
	}
	if want := []string{"daemon=waiting", "webapp=waiting"}; !equal(got, want) {
		t.Fatalf("suites = %v, want %v", got, want)
	}
}

func TestEndedSuitesStandsAWaitingSuiteAsNotRun(t *testing.T) {
	tests := []struct {
		name  string
		state suiteState
		want  bool
	}{
		{name: "waiting becomes not run", state: suiteStateWaiting, want: true},
		{name: "passed is kept", state: suiteStatePassed},
		{name: "failed is kept", state: suiteStateFailed},
		{name: "running is kept", state: suiteStateRunning},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			suite := tabSuite("shim", tt.state, nil, "")

			// Act
			got := endedSuites([]*frontendv1.FeedMergeTestSuite{suite})

			// Assert
			if got[0].GetName() != "shim" || (got[0].GetNotRun() != nil) != tt.want || got[0].GetWaiting() != nil {
				t.Fatalf("suite = %v, want not run = %v", got[0], tt.want)
			}
		})
	}
}
