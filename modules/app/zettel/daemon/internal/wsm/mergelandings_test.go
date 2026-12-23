package wsm

import (
	"context"
	"errors"
	"reflect"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
)

// testProcessStarted is when the test binary's package variables were set,
// before any test made a store.
var testProcessStarted = time.Now()

// theLandingRepo is the repository every landing test lands on.
const theLandingRepo = RepoKey("/repos/a/.git")

// mergeLanding is a landing of HEAD by PATH at second AT.
func mergeLanding(head string, path LandingPath, at int64) MergeLanding {
	return MergeLanding{
		Repo: theLandingRepo, Head: head, Path: path, Branch: "branch-" + head,
		Workspace: WorkspaceID("ws-" + head), WorkspaceName: "name-" + head, LandedAt: time.Unix(at, 0).UTC(),
	}
}

// recordMergeLandings records each landing, failing the test on an error.
func recordMergeLandings(t *testing.T, s DB, landings ...MergeLanding) {
	t.Helper()
	for _, landing := range landings {
		if _, err := s.RecordMergeLanding(context.Background(), landing); err != nil {
			t.Fatalf("RecordMergeLanding(%s): %v", landing.Head, err)
		}
	}
}

func TestAMergeLandingIsReadBackWhole(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	want := mergeLanding("h1", LandingQueueBypass, 100)

	// Act
	added, err := s.RecordMergeLanding(context.Background(), want)

	// Assert
	got, _, readErr := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(0, 0), time.Unix(1000, 0))
	if err != nil || readErr != nil || !added || !reflect.DeepEqual(got, []MergeLanding{want}) {
		t.Fatalf("recorded (added %v, %v), read %+v, %v; want exactly %+v", added, err, got, readErr, want)
	}
}

func TestRecordingTheSameHeadTwiceKeepsTheFirstPath(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	first := mergeLanding("h1", LandingMergeQueueLead, 100)
	second := first
	second.Path, second.LandedAt = LandingDirect, time.Unix(101, 0).UTC()
	recordMergeLandings(t, s, first)

	// Act
	added, err := s.RecordMergeLanding(context.Background(), second)

	// Assert
	got, _, readErr := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(0, 0), time.Unix(1000, 0))
	if err != nil || readErr != nil || added || !reflect.DeepEqual(got, []MergeLanding{first}) {
		t.Fatalf("second record (added %v, %v), read %+v, %v; want only the first", added, err, got, readErr)
	}
}

func TestMergeLandingsInHoldsItsWindowEdgesAndItsRepositoryOnly(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	before := mergeLanding("before", LandingThroughQueue, 99)
	atSince := mergeLanding("at-since", LandingThroughQueue, 100)
	inside := mergeLanding("inside", LandingQueueBypass, 150)
	atUntil := mergeLanding("at-until", LandingMergeQueueLead, 200)
	after := mergeLanding("after", LandingThroughQueue, 201)
	elsewhere := mergeLanding("elsewhere", LandingThroughQueue, 150)
	elsewhere.Repo = "/repos/b/.git"
	recordMergeLandings(t, s, after, inside, atUntil, before, atSince, elsewhere)

	// Act
	got, _, err := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(100, 0), time.Unix(200, 0))

	// Assert
	want := []MergeLanding{atSince, inside, atUntil}
	if err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("MergeLandingsIn = %+v, %v; want both edges and the inside, oldest first: %+v", got, err, want)
	}
}

func TestRecordingOfLandingsBeganWhenTheTableWasMade(t *testing.T) {
	// Arrange: a test store is a copy of one template the test process
	// created, so its tables were made after the process started and before
	// this read.
	s, _ := testStore(t)

	// Act
	_, began, err := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(0, 0), time.Now())

	// Assert
	if err != nil || began.Before(testProcessStarted.Add(-time.Second)) || began.After(time.Now().Add(time.Second)) {
		t.Fatalf("recording began %v (%v); want when the test process made the store's tables, after %v", began, err, testProcessStarted)
	}
}

func TestAnIncompleteMergeLandingIsRefused(t *testing.T) {
	tests := []struct {
		name   string
		mutate func(*MergeLanding)
	}{
		{name: "no repository", mutate: func(l *MergeLanding) { l.Repo = "" }},
		{name: "no head", mutate: func(l *MergeLanding) { l.Head = "" }},
		{name: "no branch", mutate: func(l *MergeLanding) { l.Branch = "" }},
		{name: "no instant", mutate: func(l *MergeLanding) { l.LandedAt = time.Time{} }},
		{name: "an unknown path", mutate: func(l *MergeLanding) { l.Path = "sideways" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			landing := mergeLanding("h1", LandingThroughQueue, 100)
			tt.mutate(&landing)

			// Act
			added, err := s.RecordMergeLanding(context.Background(), landing)

			// Assert
			if !errors.Is(err, ErrIncompleteLanding) || added {
				t.Fatalf("RecordMergeLanding = %v, %v; want ErrIncompleteLanding", added, err)
			}
			if n := scalar[int](t, s, `SELECT COUNT(*) FROM merge_landings`); n != 0 {
				t.Fatalf("%d landings recorded after a refusal, want none", n)
			}
			found := false
			for _, r := range log.Records() {
				found = found || (r.Level == "error" && r.Operation == "daemon.wsm.record_merge_landing" && r.Context["head"] == landing.Head)
			}
			if !found {
				t.Fatalf("no daemon.wsm.record_merge_landing ERROR naming the landing in %+v", log.Records())
			}
		})
	}
}

func TestAReversedLandingWindowIsRefused(t *testing.T) {
	// Arrange
	s, log := testStore(t)

	// Act
	_, _, err := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(200, 0), time.Unix(100, 0))

	// Assert
	if err == nil {
		t.Fatal("MergeLandingsIn accepted a window ending before it starts")
	}
	found := false
	for _, r := range log.Records() {
		found = found || (r.Level == "error" && r.Operation == "daemon.wsm.merge_landings_in")
	}
	if !found {
		t.Fatalf("no daemon.wsm.merge_landings_in ERROR in %+v", log.Records())
	}
}

func TestAMergeLandingKeepsItsDurationAndVersion(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	want := mergeLanding("h1", LandingThroughQueue, 100)
	want.Duration, want.Version = 12*time.Minute, "2.9.0"

	// Act
	recordMergeLandings(t, s, want)

	// Assert
	got, _, err := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(0, 0), time.Unix(1000, 0))
	if err != nil || !reflect.DeepEqual(got, []MergeLanding{want}) {
		t.Fatalf("read %+v, %v; want exactly %+v", got, err, want)
	}
}

func TestAMergeLandingRecordedWithoutThemReadsBackWithNeither(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	recordMergeLandings(t, s, mergeLanding("h1", LandingDirect, 100))

	// Act
	got, _, err := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(0, 0), time.Unix(1000, 0))

	// Assert
	if err != nil || len(got) != 1 || got[0].Duration != 0 || got[0].Version != "" {
		t.Fatalf("read %+v, %v; want a landing with no duration and no version", got, err)
	}
}

func TestTakingTheUnjudgedLandingsMarksThemAndLeavesLaterOnes(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	recordMergeLandings(t, s, mergeLanding("h1", LandingThroughQueue, 100), mergeLanding("h2", LandingThroughQueue, 150), mergeLanding("h3", LandingThroughQueue, 200))
	at := time.Unix(300, 0).UTC()

	// Act
	taken, err := s.TakeUnjudgedMergeLandings(context.Background(), theLandingRepo, time.Unix(150, 0), at)

	// Assert
	if err != nil || len(taken) != 2 || taken[0].Head != "h1" || taken[1].Head != "h2" {
		t.Fatalf("taken = %+v, %v; want h1 then h2, the landings at or before the instant", taken, err)
	}
	all, _, err := s.MergeLandingsIn(context.Background(), theLandingRepo, time.Unix(0, 0), time.Unix(1000, 0))
	if err != nil || len(all) != 3 || !all[0].JudgedAt.Equal(at) || !all[1].JudgedAt.Equal(at) || !all[2].JudgedAt.IsZero() {
		t.Fatalf("landings = %+v, %v; want the two taken judged at %s and the later one unjudged", all, err, at)
	}
}

func TestASecondTakeAnswersNoLandingAlreadyJudged(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	recordMergeLandings(t, s, mergeLanding("h1", LandingThroughQueue, 100))
	if _, err := s.TakeUnjudgedMergeLandings(context.Background(), theLandingRepo, time.Unix(200, 0), time.Unix(300, 0)); err != nil {
		t.Fatal(err)
	}

	// Act
	taken, err := s.TakeUnjudgedMergeLandings(context.Background(), theLandingRepo, time.Unix(200, 0), time.Unix(400, 0))

	// Assert
	if err != nil || len(taken) != 0 {
		t.Fatalf("second take = %+v, %v; want none: a verdict is told to each landing once", taken, err)
	}
}

func TestUnjudgedLandingOfReportsALandingUntilItIsTaken(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	recordMergeLandings(t, s, mergeLanding("h1", LandingThroughQueue, 100))

	// Act
	before, beforeErr := s.UnjudgedLandingOf(context.Background(), theLandingRepo, "ws-h1")
	if _, err := s.TakeUnjudgedMergeLandings(context.Background(), theLandingRepo, time.Unix(200, 0), time.Unix(300, 0)); err != nil {
		t.Fatal(err)
	}
	after, afterErr := s.UnjudgedLandingOf(context.Background(), theLandingRepo, "ws-h1")
	never, neverErr := s.UnjudgedLandingOf(context.Background(), theLandingRepo, "ws-none")

	// Assert
	if beforeErr != nil || afterErr != nil || neverErr != nil || !before || after || never {
		t.Fatalf("awaits before %v (%v), after %v (%v), never landed %v (%v); want true, false, false", before, beforeErr, after, afterErr, never, neverErr)
	}
}

func TestTheJudgedMigrationMarksEveryRecordedLandingTold(t *testing.T) {
	// Arrange: a file at the layout before judged_at, holding one landing.
	path := fixtureAt(t, stepNamed(t, "merge_landings_judged")-1)
	execRaw(t, path, `INSERT INTO merge_landings (repo_key, head, path, branch, workspace_id, workspace_name, landed_at) VALUES ('/repos/a/.git', 'h1', 'queue', 'b1', 'ws-1', 'one', 100)`)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	handle.Close()

	// Assert
	if got := rawScalar[string](t, path, `SELECT coalesce(judged_at, 'null') FROM merge_landings WHERE head = 'h1'`); got != "100" {
		t.Fatalf("judged_at = %q, want the landing's own instant: every landing recorded before the layout was told its verdict", got)
	}
}
