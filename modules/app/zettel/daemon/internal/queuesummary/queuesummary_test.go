package queuesummary

import (
	"context"
	"errors"
	"math"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/metricsquery"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/semver"
	"zettel/daemon/internal/wsm"
)

var now = time.Date(2026, 11, 27, 12, 0, 0, 0, time.UTC)

// facts is a repository's queue with nothing in it.
func facts() merge.SummaryFacts {
	return merge.SummaryFacts{Status: merge.QueueStatus{Repository: wsm.Repository{ID: "repo-1", Name: "doom"}}}
}

// input is one repository's summary of a 24h window.
func input(f merge.SummaryFacts) Input {
	return Input{Now: now, Window: 24 * time.Hour, Scoped: true, Queues: []Queue{{Facts: f}}}
}

// lines splits a summary into its facts, failing when a line is not set apart
// from the next by exactly one blank line.
func lines(t *testing.T, text string) []string {
	t.Helper()
	if !strings.HasSuffix(text, "\n") || strings.HasSuffix(text, "\n\n") {
		t.Fatalf("text %q must end in exactly one newline", text)
	}
	out := strings.Split(strings.TrimSuffix(text, "\n"), "\n\n")
	for _, line := range out {
		if line == "" || strings.Contains(line, "\n") {
			t.Fatalf("text %q must be single lines with one blank line between", text)
		}
	}
	return out
}

func has(t *testing.T, got []string, want string) {
	t.Helper()
	if !slices.Contains(got, want) {
		t.Fatalf("lines = %q; want one reading %q", got, want)
	}
}

func TestRenderAnEmptyQueueSaysOnlyWhatApplies(t *testing.T) {
	// Act
	got := lines(t, Render(input(facts())))

	// Assert
	want := []string{"Queue: running", "Merge queue lead: idle", "Landed in the last 1d: 0"}
	if !slices.Equal(got, want) {
		t.Fatalf("lines = %q; want %q", got, want)
	}
}

func TestRenderPausedQueues(t *testing.T) {
	tests := []struct {
		name  string
		pause wsm.MergeQueuePause
		want  string
	}{
		{"by the user", wsm.MergeQueuePause{At: now.Add(-5 * time.Minute), By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser}}, "Queue: paused by the user, 5m ago"},
		{"by a workspace, to land", wsm.MergeQueuePause{At: now.Add(-90 * time.Minute), By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserWorkspace, Name: "bypass-fix"}, ToLand: true}, "Queue: paused by workspace bypass-fix, 1h30m ago, to land a change"},
		{"by the host, hard", wsm.MergeQueuePause{At: now.Add(-time.Minute), By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserHost, Cause: "reach the store"}, Hard: true}, "Queue: paused by the host, which could not reach the store, 1m ago, hard stop"},
		{"unrecorded", wsm.MergeQueuePause{}, "Queue: paused"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := facts()
			f.Pause = &tc.pause

			// Act
			got := lines(t, Render(input(f)))

			// Assert
			if got[0] != tc.want {
				t.Fatalf("first line = %q; want %q", got[0], tc.want)
			}
		})
	}
}

func TestRenderAStandingDeployHold(t *testing.T) {
	// Arrange
	f := facts()
	f.DeployHold = wsm.DeployHold{Held: true, Since: now.Add(-3 * time.Hour), Skipped: 1}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Deploy hold: standing 3h ago, 1 deploy skipped")
}

func TestRenderAQueueHeldForADeployCheck(t *testing.T) {
	// Arrange
	f := facts()
	f.Status.DeployCheck = &merge.OwedDeployCheck{Stage: merge.CheckAssessing}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	if got[0] != "Queue: running, held for a deploy check" {
		t.Fatalf("first line = %q", got[0])
	}
}

func TestRenderTheMergeQueueLead(t *testing.T) {
	tests := []struct {
		stage merge.CheckStage
		want  string
	}{
		{merge.CheckRollingOut, "checking"},
		{merge.CheckAssessing, "checking"},
		{merge.CheckFixing, "fixing"},
		{merge.CheckEscalated, "escalated"},
	}
	for _, tc := range tests {
		t.Run(tc.want, func(t *testing.T) {
			// Arrange
			f := facts()
			f.Status.DeployCheck = &merge.OwedDeployCheck{Stage: tc.stage}

			// Act
			got := lines(t, Render(input(f)))

			// Assert
			has(t, got, "Merge queue lead: "+tc.want)
		})
	}
}

func TestRenderAnUnnamedLeadStagePanics(t *testing.T) {
	// Arrange
	f := facts()
	f.Status.DeployCheck = &merge.OwedDeployCheck{Stage: 99}

	// Act and assert
	defer func() {
		if recover() == nil {
			t.Fatal("a stage the summary does not name is a defect and must panic")
		}
	}()
	Render(input(f))
}

func entry(name string, mutate func(*merge.SummaryEntry)) merge.SummaryEntry {
	e := merge.SummaryEntry{Member: merge.QueueMember{Name: name, Branch: name + "-branch"}}
	if mutate != nil {
		mutate(&e)
	}
	return e
}

func TestRenderWaitingMergesInOrderWithTheirMarks(t *testing.T) {
	// Arrange
	f := facts()
	f.Entries = []merge.SummaryEntry{
		entry("hotfix", func(e *merge.SummaryEntry) { e.Member.Front = true }),
		entry("follow-up", func(e *merge.SummaryEntry) { e.WaitsOnName = "hotfix" }),
		entry("sleepy", func(e *merge.SummaryEntry) { e.ColdGated = true; e.Member.Front = true; e.WaitsOnName = "hotfix" }),
		entry("plain", nil),
	}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	for _, want := range []string{
		"Waiting: 4 merges",
		"1. hotfix (front-placed)",
		"2. follow-up (waiting behind hotfix)",
		"3. sleepy (front-placed, waiting behind hotfix, parked at a cold gate)",
		"4. plain",
	} {
		has(t, got, want)
	}
}

func TestRenderASingleWaitingMergeIsSingular(t *testing.T) {
	// Arrange
	f := facts()
	f.Entries = []merge.SummaryEntry{entry("only", nil)}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Waiting: 1 merge")
}

func TestRenderMergesOutOfLineForARepair(t *testing.T) {
	// Arrange
	f := facts()
	f.Entries = []merge.SummaryEntry{entry("fixer", func(e *merge.SummaryEntry) { e.Out = true })}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Out of line, repairing: fixer")
	for _, line := range got {
		if strings.HasPrefix(line, "Waiting") {
			t.Fatalf("a merge out of line is not waiting: %q", got)
		}
	}
}

func activeFacts(mutate func(*merge.SummaryActive)) merge.SummaryFacts {
	f := facts()
	a := &merge.SummaryActive{SummaryEntry: entry("builder", func(e *merge.SummaryEntry) {
		e.Member.Started, e.Member.Step = true, footer.StepTesting
		e.ActiveSince = now.Add(-7 * time.Minute)
	})}
	if mutate != nil {
		mutate(a)
	}
	f.Active = a
	return f
}

func TestRenderTheActiveMerge(t *testing.T) {
	// Act
	got := lines(t, Render(input(activeFacts(nil))))

	// Assert
	has(t, got, "Active: builder on builder-branch, active 7m")
	has(t, got, "Step: test gate")
	for _, line := range got {
		if strings.HasPrefix(line, "Repairs") || strings.HasPrefix(line, "Will") {
			t.Fatalf("a merge with no repair and no version has no such line: %q", got)
		}
	}
}

func TestRenderTheActiveMergesStepInTheSummarysWords(t *testing.T) {
	tests := map[footer.MergeStep]string{
		footer.StepFinishing:          "finishing",
		footer.StepRebasing:           "rebase",
		footer.StepTesting:            "test gate",
		footer.StepCommitting:         "landing",
		footer.StepDeploying:          "deploy",
		footer.StepPostDeploy:         "deploy",
		footer.StepConflictResolution: "conflict resolution",
		footer.StepFixing:             "fixing tests",
	}
	for step, want := range tests {
		t.Run(string(step), func(t *testing.T) {
			// Arrange
			f := activeFacts(func(a *merge.SummaryActive) { a.Member.Step = step })

			// Act
			got := lines(t, Render(input(f)))

			// Assert
			has(t, got, "Step: "+want)
		})
	}
}

func TestRenderTheActiveMergesRepairsAndWhatFailed(t *testing.T) {
	// Arrange
	f := activeFacts(func(a *merge.SummaryActive) {
		a.FixAttempts, a.FailingSuites = 2, []string{"daemon/merge", "webapp", "lisp", "e2e", "proto"}
		a.ConflictAttempts, a.ConflictFiles = 1, []string{"service.proto"}
	})

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Repairs: 2 fixing rounds, failing daemon/merge, webapp, lisp and 2 more")
	has(t, got, "Repairs: 1 conflict round, conflicted service.proto")
}

func TestRenderTheVersionTheActiveMergeWillTag(t *testing.T) {
	// Arrange
	f := activeFacts(func(a *merge.SummaryActive) {
		a.Version = &wsm.VersionIncrement{Part: semver.Minor, ChangelogLine: "x"}
		a.NextVersion = "2.9.0"
	})

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Will tag version 2.9.0")
}

func TestRenderAVersionThatCouldNotBeTold(t *testing.T) {
	// Arrange
	f := activeFacts(func(a *merge.SummaryActive) {
		a.Version = &wsm.VersionIncrement{Part: semver.Patch, ChangelogLine: "x"}
		a.VersionErr = errors.New("git is gone")
	})

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Will move the patch version, but the next tag could not be read: git is gone")
}

func TestRenderTheLandedMergeStillDeploying(t *testing.T) {
	// Arrange
	f := facts()
	f.Status.Deploying = &merge.QueueMember{Name: "shipper"}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Deploying: shipper landed, its deploy check is owed")
}

func landing(name, version string, took, ago time.Duration) wsm.MergeLanding {
	return wsm.MergeLanding{WorkspaceName: name, Version: version, Duration: took, LandedAt: now.Add(-ago)}
}

func TestRenderTheWindowsLandingsNewestFirstAndOnlyTheLastFew(t *testing.T) {
	// Arrange
	in := input(facts())
	in.Queues[0].Landings.ThroughQueue = []wsm.MergeLanding{
		landing("oldest", "1.0.0", time.Minute, 5*time.Hour),
		landing("older", "1.0.1", 2*time.Minute, 4*time.Hour),
		landing("old", "", 0, 3*time.Hour),
		landing("new", "1.0.3", 90*time.Second, 30*time.Minute),
	}

	// Act
	got := lines(t, Render(in))

	// Assert
	want := []string{
		"Landed in the last 1d: 4",
		"Landed: new, version 1.0.3, took 1m, 30m ago",
		"Landed: old, 3h ago",
		"Landed: older, version 1.0.1, took 2m, 4h ago",
	}
	if !slices.Equal(got[2:], want) {
		t.Fatalf("lines = %q; want %q after the queue and lead lines", got, want)
	}
}

func TestRenderMergesThatLeftTheQueueWithoutLanding(t *testing.T) {
	// Arrange
	f := facts()
	f.Status.OffQueue = []merge.OffQueueMember{
		{Name: "lost", Cause: "failed", LeftAt: now.Add(-2 * time.Hour)},
		{Name: "evictee", Cause: "evicted", LeftAt: now.Add(-10 * time.Minute)},
	}

	// Act
	got := lines(t, Render(input(f)))

	// Assert
	has(t, got, "Left the queue without landing: lost, its gate or its landing failed, 2h ago. Requeue or discard it.")
	has(t, got, "Left the queue without landing: evictee, taken off the queue, 10m ago. Requeue or discard it.")
}

func TestRenderTheEstimateOfWhenTheLastWaitingMergeLands(t *testing.T) {
	tests := []struct {
		name    string
		active  bool
		average time.Duration
		want    string
	}{
		{"three ahead less the running's 7m", true, 10 * time.Minute, "Estimate: the last waiting merge lands in about 23m"},
		{"two waiting and none running", false, 10 * time.Minute, "Estimate: the last waiting merge lands in about 20m"},
		{"an overdue active merge never makes it negative", true, 2 * time.Minute, "Estimate: the last waiting merge lands in about 0s"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := facts()
			if tc.active {
				f = activeFacts(nil)
			}
			f.Entries = []merge.SummaryEntry{entry("a", nil), entry("b", nil)}
			in := input(f)
			in.Timings.AvgRunning = tc.average

			// Act
			got := lines(t, Render(in))

			// Assert
			has(t, got, tc.want)
		})
	}
}

func TestRenderNoEstimateWithoutWaitingMergesOrAnAverage(t *testing.T) {
	// Arrange
	none := input(facts())
	none.Timings.AvgRunning = time.Minute
	unmeasured := facts()
	unmeasured.Entries = []merge.SummaryEntry{entry("a", nil)}

	// Act and assert
	for name, in := range map[string]Input{"no waiting merge": none, "no average": input(unmeasured)} {
		for _, line := range lines(t, Render(in)) {
			if strings.HasPrefix(line, "Estimate") {
				t.Fatalf("%s: %q", name, line)
			}
		}
	}
}

func TestRenderTheWindowsFailuresEvictionsAndTimings(t *testing.T) {
	// Arrange
	in := input(facts())
	in.Timings = Timings{
		Failed:       []Count{{"failed", 3}, {"pick_failed", 1}},
		Left:         []Count{{"evicted", 5}, {"gave_up", 2}},
		AvgTotal:     14 * time.Minute,
		SlowestTotal: 20 * time.Minute,
		AvgGate:      6 * time.Minute,
	}

	// Act
	got := lines(t, Render(in))

	// Assert
	for _, want := range []string{
		"Failed in the last 1d: 3, its gate or its landing failed",
		"Failed in the last 1d: 1, its pick failed",
		"Evicted in the last 1d: 5, taken off the queue",
		"Evicted in the last 1d: 2, its agent gave it up",
		"Enqueue to landing: average 14m, slowest under 20m",
		"Test gate: average 6m",
		"Failure and timing figures count every repository.",
	} {
		has(t, got, want)
	}
}

func TestRenderTimingsOfAllRepositoriesNeedNoNote(t *testing.T) {
	// Arrange
	in := input(facts())
	in.Scoped = false
	in.Timings = Timings{AvgGate: time.Minute}

	// Act
	got := Render(in)

	// Assert
	if strings.Contains(got, "count every repository") {
		t.Fatalf("a summary of every repository needs no note: %q", got)
	}
}

func TestRenderTheMetricsStoreFailureInTheTextItself(t *testing.T) {
	// Arrange
	in := input(facts())
	in.TimingsErr = errors.New("connection refused")

	// Act
	got := lines(t, Render(in))

	// Assert
	has(t, got, "Failure and timing figures are unavailable: the metrics store could not be read: connection refused")
}

func TestRenderSeveralRepositoriesEachUnderItsName(t *testing.T) {
	// Arrange
	other := facts()
	other.Status.Repository.Name = "explanation-engine"
	in := input(facts())
	in.Scoped = false
	in.Queues = append(in.Queues, Queue{Facts: other})

	// Act
	got := lines(t, Render(in))

	// Assert
	if got[0] != "Repository: doom" || !slices.Contains(got, "Repository: explanation-engine") {
		t.Fatalf("lines = %q; want each queue under its repository's name", got)
	}
}

func TestRenderIsPlainTextEveryLineAFact(t *testing.T) {
	// Arrange
	f := activeFacts(func(a *merge.SummaryActive) { a.FixAttempts = 1 })
	f.Pause = &wsm.MergeQueuePause{At: now, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser}}
	f.Entries = []merge.SummaryEntry{entry("a", nil), entry("b", func(e *merge.SummaryEntry) { e.WaitsOnName = "a" })}
	f.Status.OffQueue = []merge.OffQueueMember{{Name: "x", Cause: "failed", LeftAt: now}}
	in := input(f)
	in.Timings = Timings{AvgRunning: time.Minute, AvgTotal: time.Minute}

	// Act
	text := Render(in)

	// Assert
	lines(t, text)
	for _, banned := range []string{"|", "**", "`", "# ", "\t", "{", "}"} {
		if strings.Contains(text, banned) {
			t.Fatalf("text contains %q: %q", banned, text)
		}
	}
}

func TestDuration(t *testing.T) {
	tests := []struct {
		in   time.Duration
		want string
	}{
		{0, "0s"}, {45 * time.Second, "45s"}, {59*time.Second + 600*time.Millisecond, "1m"}, {12 * time.Minute, "12m"},
		{time.Hour, "1h"}, {65 * time.Minute, "1h5m"}, {24 * time.Hour, "1d"}, {51 * time.Hour, "2d3h"},
	}
	for _, tc := range tests {
		t.Run(tc.want, func(t *testing.T) {
			if got := duration(tc.in); got != tc.want {
				t.Fatalf("duration(%s) = %q; want %q", tc.in, got, tc.want)
			}
		})
	}
}

func TestCauseWordsNamesARequestThatFailedBeforeItWasInLine(t *testing.T) {
	if got := causeWords("enqueue_failed"); !strings.Contains(got, "before it was put in line") {
		t.Fatalf("causeWords = %q", got)
	}
}

func TestCauseWordsSpellsAnUnnamedCauseInPlainWords(t *testing.T) {
	if got := causeWords("some_new_cause"); got != "some new cause" {
		t.Fatalf("causeWords = %q", got)
	}
}

// fakeReader answers each query from a function of its text, recording them.
type fakeReader struct {
	asked  []string
	answer func(query string) ([]metricsquery.Sample, error)
}

func (f *fakeReader) Query(_ context.Context, query string) ([]metricsquery.Sample, error) {
	f.asked = append(f.asked, query)
	return f.answer(query)
}

func one(v float64) []metricsquery.Sample { return []metricsquery.Sample{{Value: v}} }

func TestReadTimingsReadsTheWindowsFigures(t *testing.T) {
	// Arrange
	reader := &fakeReader{answer: func(q string) ([]metricsquery.Sample, error) {
		switch {
		case strings.Contains(q, "zettel_merge_queue_changes_total"):
			return []metricsquery.Sample{
				{Labels: map[string]string{"change": "failed", "cause": "failed"}, Value: 2.0000001},
				{Labels: map[string]string{"change": "failed", "cause": "pick_failed"}, Value: 0},
				{Labels: map[string]string{"change": "dequeued", "cause": "evicted"}, Value: 7},
				{Labels: map[string]string{"change": "dequeued", "cause": "gave_up"}, Value: 7},
			}, nil
		case strings.Contains(q, "histogram_quantile"):
			return one(1200), nil
		case strings.Contains(q, `span="total"`):
			return one(840), nil
		case strings.Contains(q, `span="running"`):
			return one(600), nil
		case strings.Contains(q, `round="tests"`):
			return one(360), nil
		}
		t.Fatalf("unexpected query %q", q)
		return nil, nil
	}}

	// Act
	got, err := ReadTimings(context.Background(), reader, 24*time.Hour)

	// Assert
	if err != nil {
		t.Fatalf("ReadTimings: %v", err)
	}
	want := Timings{
		Failed:       []Count{{"failed", 2}},
		Left:         []Count{{"evicted", 7}, {"gave_up", 7}},
		AvgTotal:     14 * time.Minute,
		SlowestTotal: 20 * time.Minute,
		AvgRunning:   10 * time.Minute,
		AvgGate:      6 * time.Minute,
	}
	if !slices.Equal(got.Failed, want.Failed) || !slices.Equal(got.Left, want.Left) ||
		got.AvgTotal != want.AvgTotal || got.SlowestTotal != want.SlowestTotal || got.AvgRunning != want.AvgRunning || got.AvgGate != want.AvgGate {
		t.Fatalf("timings = %+v; want %+v", got, want)
	}
	for _, q := range reader.asked {
		if !strings.Contains(q, "[86400s]") {
			t.Fatalf("query %q does not cover the 24h window", q)
		}
	}
}

func TestReadTimingsTellsNoFigureForNoMerges(t *testing.T) {
	// Arrange
	reader := &fakeReader{answer: func(q string) ([]metricsquery.Sample, error) {
		if strings.Contains(q, "changes_total") {
			return nil, nil
		}
		return []metricsquery.Sample{{Value: math.NaN()}}, nil
	}}

	// Act
	got, err := ReadTimings(context.Background(), reader, time.Hour)

	// Assert
	if err != nil || got.AvgTotal != 0 || got.AvgGate != 0 || got.SlowestTotal != 0 || len(got.Failed) != 0 {
		t.Fatalf("timings = %+v, %v; want none for a window with no merges", got, err)
	}
}

func TestReadTimingsFailsOnAnyQueryFailing(t *testing.T) {
	for _, failing := range []string{"changes_total", `span="total",outcome="landed"}[`, `span="running"`, `round="tests"`, "histogram_quantile"} {
		t.Run(failing, func(t *testing.T) {
			// Arrange
			cause := errors.New("store down")
			reader := &fakeReader{answer: func(q string) ([]metricsquery.Sample, error) {
				if strings.Contains(q, failing) {
					return nil, cause
				}
				return nil, nil
			}}

			// Act
			_, err := ReadTimings(context.Background(), reader, time.Hour)

			// Assert
			if !errors.Is(err, cause) {
				t.Fatalf("error = %v; want the store's, so no figure is told as zero", err)
			}
		})
	}
}

func TestCauseWordsSaysAForcedFinishClosedTheWorkspace(t *testing.T) {
	// Act.
	got := causeWords("closed_over_unfinished_work")

	// Assert.
	if got != "its workspace was closed over it" {
		t.Fatalf("causeWords = %q", got)
	}
}
