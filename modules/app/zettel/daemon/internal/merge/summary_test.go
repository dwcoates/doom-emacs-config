package merge

import (
	"context"
	"encoding/json"
	"errors"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/semver"
	"zettel/daemon/internal/wsm"
)

// summaryOf reads the one queue's summary facts, failing the test on an error.
func summaryOf(t *testing.T, h *harness) SummaryFacts {
	t.Helper()
	got, err := h.o.Summary(context.Background(), nil)
	if err != nil || len(got) != 1 {
		t.Fatalf("Summary = %+v, %v; want one queue's facts", got, err)
	}
	return got[0]
}

// setEntry changes the stored queue entry of WS with CHANGE.
func setEntry(h *harness, ws ids.WorkspaceID, change func(*wsm.MergeQueueEntry)) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	queue := h.db.queues[h.repoKey()]
	for i := range queue {
		if queue[i].Workspace == ws {
			change(&queue[i])
		}
	}
}

func TestSummaryTellsEachMergeWithItsMarks(t *testing.T) {
	// Arrange
	h := statusHarness(t)
	at := time.Unix(1_700_000_000, 0)
	setEntry(h, theWorkspace, func(e *wsm.MergeQueueEntry) {
		e.Clock = wsm.MergeClock{Phase: wsm.MergeClockActive, Since: at}
		e.Source.Version = &wsm.VersionIncrement{Part: semver.Minor, ChangelogLine: "x"}
	})
	setEntry(h, otherWorkspace, func(e *wsm.MergeQueueEntry) {
		e.ColdGated, e.WaitsOn, e.WaitsOnName, e.EnqueuedAt = true, theWorkspace, "ws-one", at
	})
	h.git.mu.Lock()
	h.git.tagsMerged = []string{"1.2.3", "1.10.0", "not-a-version"}
	h.git.mu.Unlock()

	// Act
	got := summaryOf(t, h)

	// Assert
	if len(got.Entries) != 2 || got.Entries[0].Out || got.Entries[1].Out {
		t.Fatalf("entries = %+v; want the two merges in line", got.Entries)
	}
	head, waiting := got.Entries[0], got.Entries[1]
	if !head.ActiveSince.Equal(at) || head.Version == nil || head.Version.Part != semver.Minor {
		t.Fatalf("head = %+v; want its active stretch and its version increment", head)
	}
	if !waiting.ColdGated || waiting.WaitsOnName != "ws-one" || !waiting.EnqueuedAt.Equal(at) || !waiting.Member.Front || !waiting.ActiveSince.IsZero() {
		t.Fatalf("waiting = %+v; want front, cold gated, placed behind ws-one, enqueued at %s", waiting, at)
	}
	if got.Active == nil || got.Active.Member.Workspace != theWorkspace || got.Active.Member.Step != footer.StepTesting {
		t.Fatalf("active = %+v; want the running head at its step", got.Active)
	}
	if got.Active.NextVersion != "1.11.0" || got.Active.VersionErr != nil {
		t.Fatalf("next version = %q (%v); want the highest tag's next minor", got.Active.NextVersion, got.Active.VersionErr)
	}
}

func TestSummaryLeavesAMergeWhoseAheadLandedUnmarkedAsWaitingBehind(t *testing.T) {
	// Arrange
	h := statusHarness(t)
	setEntry(h, otherWorkspace, func(e *wsm.MergeQueueEntry) {
		e.WaitsOn, e.WaitsOnName, e.WaitsOnLeft = theWorkspace, "ws-one", wsm.MergeLeftLanded
	})

	// Act
	got := summaryOf(t, h)

	// Assert
	if got.Entries[1].WaitsOnName != "" {
		t.Fatalf("entry = %+v; a merge whose ahead landed waits behind nothing", got.Entries[1])
	}
}

func TestSummaryTellsTheRepairsOfTheActiveMerge(t *testing.T) {
	// Arrange
	h := statusHarness(t)
	doc := progressDoc{Version: progressVersion, Repo: string(h.repoKey()), Step: TabTests, Subject: subjectDoc{TargetDir: h.repoRoot},
		Active: roundDoc{Kind: TabTests, N: 1}, FixAttempt: 2, FailingSuites: []string{"daemon"}, ConflictAttempts: 1, ConflictFiles: []string{"a.go"}}
	encoded, err := json.Marshal(doc)
	if err != nil {
		t.Fatal(err)
	}
	h.db.mu.Lock()
	h.db.progress[theWorkspace] = wsm.MergeProgress{Workspace: theWorkspace, Document: encoded}
	h.db.mu.Unlock()

	// Act
	got := summaryOf(t, h)

	// Assert
	a := got.Active
	if a == nil || a.FixAttempts != 2 || len(a.FailingSuites) != 1 || a.FailingSuites[0] != "daemon" || a.ConflictAttempts != 1 || a.ConflictFiles[0] != "a.go" {
		t.Fatalf("active = %+v; want its two fixing rounds, one conflict round and what they were for", a)
	}
}

func TestSummaryTellsNoVersionForAMergeThatMovesNone(t *testing.T) {
	// Arrange
	h := statusHarness(t)

	// Act
	got := summaryOf(t, h)

	// Assert
	if got.Active == nil || got.Active.NextVersion != "" || got.Active.VersionErr != nil {
		t.Fatalf("active = %+v; want no version and no error for a merge with no increment", got.Active)
	}
	h.git.mu.Lock()
	defer h.git.mu.Unlock()
	for _, call := range h.git.calls {
		if call == "tags_merged" {
			t.Fatalf("git calls = %v; the repository's tags were read for a merge that moves no version", h.git.calls)
		}
	}
}

func TestSummaryTellsAVersionThatCouldNotBeReadAndLogsIt(t *testing.T) {
	tests := []struct {
		name    string
		tags    []string
		tagsErr error
	}{
		{name: "the tags cannot be read", tagsErr: errors.New("git is gone")},
		{name: "no version tag is reachable", tags: []string{"nightly"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := statusHarness(t)
			setEntry(h, theWorkspace, func(e *wsm.MergeQueueEntry) {
				e.Source.Version = &wsm.VersionIncrement{Part: semver.Patch, ChangelogLine: "x"}
			})
			h.git.mu.Lock()
			h.git.tagsMerged, h.git.tagsMergedErr = tc.tags, tc.tagsErr
			h.git.mu.Unlock()

			// Act
			got := summaryOf(t, h)

			// Assert
			if got.Active == nil || got.Active.NextVersion != "" || got.Active.VersionErr == nil {
				t.Fatalf("active = %+v; want a version error and no version", got.Active)
			}
			record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.summary_active"})
			if !ok {
				t.Fatalf("records = %v; want the canonical ERROR record", h.logs.Records())
			}
			for _, field := range []string{"repository", "workspace", "dir", "branch"} {
				if _, has := record.Context[field]; !has {
					t.Fatalf("record context = %+v; want %q", record.Context, field)
				}
			}
		})
	}
}

func TestSummaryCarriesThePauseAndTheDeployHold(t *testing.T) {
	// Arrange
	h := statusHarness(t)
	since := time.Unix(1_700_000_000, 0)
	h.db.mu.Lock()
	h.db.paused[h.repoKey()] = true
	h.db.pauses[h.repoKey()] = &wsm.MergeQueuePause{At: since, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserWorkspace, Name: "ws-two"}, Hard: true}
	h.db.deployHold = wsm.DeployHold{Held: true, Since: since, Skipped: 3}
	h.db.mu.Unlock()

	// Act
	got := summaryOf(t, h)

	// Assert
	if got.Pause == nil || got.Pause.By.Name != "ws-two" || !got.Pause.Hard || !got.DeployHold.Held || got.DeployHold.Skipped != 3 {
		t.Fatalf("facts = pause %+v, hold %+v; want the standing pause and hold", got.Pause, got.DeployHold)
	}
}

func TestSummaryOfAnUnpausedQueueHasNoPause(t *testing.T) {
	// Act
	got := summaryOf(t, statusHarness(t))

	// Assert
	if got.Pause != nil || got.DeployHold.Held {
		t.Fatalf("facts = pause %+v, hold %+v; want neither", got.Pause, got.DeployHold)
	}
}

func TestSummaryOfAnEmptyQueue(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.git.mu.Lock()
	h.git.commonDirs[h.repoRoot] = string(h.repoKey())
	h.git.mu.Unlock()

	// Act
	got := summaryOf(t, h)

	// Assert
	if len(got.Entries) != 0 || got.Active != nil {
		t.Fatalf("facts = %+v; want no merge", got)
	}
}

func TestSummaryRefusesAnUnknownRepositoryAsStatusDoes(t *testing.T) {
	// Arrange
	h := statusHarness(t)

	// Act
	_, err := h.o.Summary(context.Background(), &RepositoryScope{ID: "no-such-repo"})

	// Assert
	if refusal, ok := Refused(err); !ok || refusal.Arm != ArmUnknownRepository {
		t.Fatalf("error = %v; want the unknown_repository refusal", err)
	}
}

func TestSummaryFailsHardAndLogsWhenTheDeployHoldCannotBeRead(t *testing.T) {
	// Arrange
	h := statusHarness(t)
	h.db.mu.Lock()
	h.db.deployHoldErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	_, err := h.o.Summary(context.Background(), nil)

	// Assert
	if err == nil {
		t.Fatal("Summary answered no error for an unreadable deploy hold")
	}
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.summary",
		Message: "could not read the facts of a repository's merge queue summary"})
	if !ok || record.Context["repository"] != string(theRepository) {
		t.Fatalf("records = %v; want the failure at ERROR naming the repository", h.logs.Records())
	}
}

func TestSummaryFailsWhenTheQueueCannotBeRead(t *testing.T) {
	// Arrange
	h := statusHarness(t)
	h.db.mu.Lock()
	h.db.queueReadErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	_, err := h.o.Summary(context.Background(), nil)

	// Assert
	if err == nil {
		t.Fatal("Summary answered no error for an unreadable queue")
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.status"}); !ok {
		t.Fatalf("records = %v; want the status read's ERROR record", h.logs.Records())
	}
}
