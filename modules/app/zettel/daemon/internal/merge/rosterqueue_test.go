package merge

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

func TestTheOrchestratorWritesThroughTheRosterQueueDB(t *testing.T) {
	// Arrange, Act
	h := newHarness(t)

	// Assert: every queue write the orchestrator makes republishes the
	// roster's queue, because there is no unwrapped DB for it to write through.
	if _, ok := h.o.deps.DB.(rosterQueueDB); !ok {
		t.Fatalf("the orchestrator's DB is %T, want rosterQueueDB", h.o.deps.DB)
	}
}

func TestAnUnreadableQueueTellsTheRosterNothingAndIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.queueReadErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues, want none", told)
	}
	rec, ok := h.recordFor(dlog.LevelError, "daemon.merge.roster_queue")
	if !ok {
		t.Fatal("the unreadable queue was not recorded at ERROR")
	}
	if rec.Context["repo"] != string(h.repoKey()) || rec.Context["error"] != "database is locked" {
		t.Fatalf("record context = %v, want the repo and the cause", rec.Context)
	}
}

func TestAQueueReadCutByItsContextTellsTheRosterNothingAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.queueReadErr = context.Canceled
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues, want none", told)
	}
	if rec, ok := h.recordFor(dlog.LevelError, "daemon.merge.roster_queue"); ok {
		t.Fatalf("the cut read was recorded at ERROR: %+v", rec)
	}
	rec, ok := h.recordFor(dlog.LevelInfo, "daemon.merge.roster_queue")
	if !ok || rec.Context["repo"] != string(h.repoKey()) || rec.Context["error"] != context.Canceled.Error() {
		t.Fatalf("record %+v (found %v), want the cut at INFO with the repo and the cause", rec, ok)
	}
}

func TestAPauseReadCutByItsContextTellsTheRosterNothingAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.pausedReadErr = context.Canceled
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues, want none", told)
	}
	if rec, ok := h.recordFor(dlog.LevelError, "daemon.merge.roster_queue"); ok {
		t.Fatalf("the cut read was recorded at ERROR: %+v", rec)
	}
	rec, ok := h.recordFor(dlog.LevelInfo, "daemon.merge.roster_queue")
	if !ok || rec.Context["repo"] != string(h.repoKey()) || rec.Context["error"] != context.Canceled.Error() {
		t.Fatalf("record %+v (found %v), want the cut at INFO with the repo and the cause", rec, ok)
	}
}

func TestAFailedQueueWriteTellsTheRosterNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act: removing a row the queue does not hold fails.
	err := h.o.deps.DB.RemoveMergeQueueEntry(context.Background(), h.repoKey(), theWorkspace, string(CauseUserDrop))

	// Assert
	if err == nil {
		t.Fatal("RemoveMergeQueueEntry = nil, want the fake's refusal")
	}
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues after a failed write, want none", told)
	}
}

func TestASyncMergeIsOnItsRosterQueue(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	enqueue(t, h)

	// Assert
	if got := h.sidebar.queueOf(h.repoKey()).Workspaces; !slices.Equal(got, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("roster queue workspaces = %v, want the merging workspace", got)
	}
}

func TestPausingTheQueueTellsTheRosterItIsPaused(t *testing.T) {
	// Arrange
	h := newHarness(t)
	enqueue(t, h)

	// Act
	if err := h.o.Pause(context.Background(), nil, userPauser); err != nil {
		t.Fatalf("Pause: %v", err)
	}

	// Assert
	got := h.sidebar.queueOf(h.repoKey())
	if got.Pause == nil || !slices.Equal(got.Workspaces, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("roster queue = %+v, want paused with the merging workspace on it", got)
	}
}

func TestResumingTheQueueTellsTheRosterItIsNoLongerPaused(t *testing.T) {
	// Arrange
	h := newHarness(t)
	enqueue(t, h)
	if err := h.o.Pause(context.Background(), nil, userPauser); err != nil {
		t.Fatalf("Pause: %v", err)
	}

	// Act
	if err := h.o.Unpause(context.Background(), nil); err != nil {
		t.Fatalf("Unpause: %v", err)
	}

	// Assert
	if got := h.sidebar.queueOf(h.repoKey()); got.Pause != nil {
		t.Fatalf("roster queue = %+v, want it no longer paused", got)
	}
}

func TestPausingOneRepositoryTellsTheRosterOnlyThatQueueIsPaused(t *testing.T) {
	// Arrange: two repositories, each with a merge on its queue.
	h := newHarness(t)
	enqueue(t, h)
	other := wsm.RepoKey("/other/.git")
	h.db.mu.Lock()
	h.db.queues[other] = []wsm.MergeQueueEntry{{Repo: other, Workspace: otherWorkspace, State: wsm.MergeQueued,
		Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}}}
	h.db.mu.Unlock()
	h.registerRepo("target", h.targetD)
	h.registerRepo("other", "/other")
	h.o.publishRosterQueue(context.Background(), other)

	// Act
	if err := h.o.Pause(context.Background(), &RepositoryScope{ID: "target"}, userPauser); err != nil {
		t.Fatalf("Pause: %v", err)
	}

	// Assert
	if h.sidebar.queueOf(h.repoKey()).Pause == nil {
		t.Fatal("the paused repository's roster queue is not paused")
	}
	if h.sidebar.queueOf(other).Pause != nil {
		t.Fatal("the other repository's roster queue is paused")
	}
}

func TestAnUnreadablePauseTellsTheRosterNothingAndIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.pausedReadErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues, want none", told)
	}
	rec, ok := h.recordFor(dlog.LevelError, "daemon.merge.roster_queue")
	if !ok {
		t.Fatal("the unreadable pause was not recorded at ERROR")
	}
	if rec.Context["repo"] != string(h.repoKey()) || rec.Context["error"] != "database is locked" {
		t.Fatalf("record context = %v, want the repo and the cause", rec.Context)
	}
}

func TestAFailedPauseWriteTellsTheRosterNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.pauseWriteErr = errors.New("database is read-only")
	h.db.mu.Unlock()

	// Act
	err := h.o.deps.DB.SetMergeQueuePaused(context.Background(), h.repoKey(), &wsm.MergeQueuePause{At: time.Now(), By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser}})

	// Assert
	if err == nil {
		t.Fatal("SetMergeQueuePaused = nil, want the fake's refusal")
	}
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues after a failed pause write, want none", told)
	}
}

func TestTheRosterQueueStatesTheLineFrontFirst(t *testing.T) {
	// Arrange: the running merge, a waiting one, and one only requested.
	h := newHarness(t)
	h.register("ws-run", "run")
	h.register("ws-wait", "wait")
	h.register("ws-asked", "asked")
	h.db.mu.Lock()
	h.db.queues[h.repoKey()] = []wsm.MergeQueueEntry{
		{Repo: h.repoKey(), Workspace: "ws-run", State: wsm.MergeAdmitted, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
		{Repo: h.repoKey(), Workspace: "ws-asked", State: wsm.MergeRequested, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
		{Repo: h.repoKey(), Workspace: "ws-wait", State: wsm.MergeQueued, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
	}
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	got := h.sidebar.queueOf(h.repoKey())
	if want := []ids.WorkspaceID{"ws-run", "ws-wait"}; !slices.Equal(got.LineWorkspaces(), want) {
		t.Fatalf("roster line = %v, want %v", got.LineWorkspaces(), want)
	}
	if want := []ids.WorkspaceID{"ws-run", "ws-asked", "ws-wait"}; !slices.Equal(got.Workspaces, want) {
		t.Fatalf("roster workspaces = %v, want every row %v", got.Workspaces, want)
	}
}

func TestEveryWriteThatChangesTheLineRepublishesTheRosterQueue(t *testing.T) {
	own := wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}
	tests := []struct {
		name  string
		queue []wsm.MergeQueueEntry
		lease bool
		write func(h *harness, db wsm.DB) error
		want  []ids.WorkspaceID
	}{
		{
			name:  "a requested merge put in line",
			queue: []wsm.MergeQueueEntry{{Workspace: "ws-a", State: wsm.MergeQueued, Source: own}, {Workspace: "ws-b", State: wsm.MergeRequested, Source: own}},
			write: func(h *harness, db wsm.DB) error {
				_, err := db.QueueMerge(context.Background(), h.repoKey(), "ws-b", "lease-b")
				return err
			},
			want: []ids.WorkspaceID{"ws-a", "ws-b"},
		},
		{
			name:  "a waiting merge moved up",
			queue: []wsm.MergeQueueEntry{{Workspace: "ws-a", State: wsm.MergeQueued, Source: own}, {Workspace: "ws-b", State: wsm.MergeQueued, Source: own}},
			write: func(h *harness, db wsm.DB) error {
				_, err := db.MoveMerge(context.Background(), h.repoKey(), "ws-b", wsm.MergeMoveUp)
				return err
			},
			want: []ids.WorkspaceID{"ws-b", "ws-a"},
		},
		{
			name:  "a waiting merge put at the front",
			queue: []wsm.MergeQueueEntry{{Workspace: "ws-a", State: wsm.MergeQueued, Source: own}, {Workspace: "ws-b", State: wsm.MergeQueued, Source: own}},
			write: func(h *harness, db wsm.DB) error {
				_, err := db.PrioritizeMerge(context.Background(), h.repoKey(), "ws-b")
				return err
			},
			want: []ids.WorkspaceID{"ws-b", "ws-a"},
		},
		{
			name:  "an admitted merge dropped",
			queue: []wsm.MergeQueueEntry{{Workspace: "ws-a", State: wsm.MergeAdmitted, Source: own}, {Workspace: "ws-b", State: wsm.MergeQueued, Source: own}},
			lease: true,
			write: func(h *harness, db wsm.DB) error {
				return db.DropAdmittedMerge(context.Background(), h.repoKey(), "ws-a", "lease-a", string(CauseUserDrop))
			},
			want: []ids.WorkspaceID{"ws-b"},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.register("ws-a", "a")
			h.register("ws-b", "b")
			h.db.mu.Lock()
			for i := range tc.queue {
				tc.queue[i].Repo = h.repoKey()
			}
			h.db.queues[h.repoKey()] = tc.queue
			if tc.lease {
				h.db.leases["ws-a"] = wsm.Lease{ID: "lease-a", Holder: wsm.HolderMerge}
			}
			h.db.mu.Unlock()

			// Act
			if err := tc.write(h, h.o.deps.DB); err != nil {
				t.Fatalf("write: %v", err)
			}

			// Assert
			if told := h.sidebar.toldCount(); told != 1 {
				t.Fatalf("the roster was told %d queues, want exactly one", told)
			}
			if got := h.sidebar.queueOf(h.repoKey()).LineWorkspaces(); !slices.Equal(got, tc.want) {
				t.Fatalf("roster line = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestAMoveThatMovedNothingTellsTheRosterNothing(t *testing.T) {
	tests := []struct {
		name  string
		write func(h *harness, db wsm.DB) (bool, error)
	}{
		{"a move up from the front", func(h *harness, db wsm.DB) (bool, error) {
			outcome, err := db.MoveMerge(context.Background(), h.repoKey(), "ws-a", wsm.MergeMoveUp)
			return outcome.Moved(), err
		}},
		{"a prioritize of the front", func(h *harness, db wsm.DB) (bool, error) {
			return db.PrioritizeMerge(context.Background(), h.repoKey(), "ws-a")
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.register("ws-a", "a")
			h.db.mu.Lock()
			h.db.queues[h.repoKey()] = []wsm.MergeQueueEntry{{Repo: h.repoKey(), Workspace: "ws-a", State: wsm.MergeQueued,
				Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}}}
			h.db.mu.Unlock()

			// Act
			moved, err := tc.write(h, h.o.deps.DB)

			// Assert
			if err != nil || moved {
				t.Fatalf("write = %v, %v; want nothing moved", moved, err)
			}
			if told := h.sidebar.toldCount(); told != 0 {
				t.Fatalf("the roster was told %d queues, want none", told)
			}
		})
	}
}

func TestAFailedLineWriteTellsTheRosterNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.moveErr = errors.New("database is read-only")
	h.db.mu.Unlock()

	// Act
	_, err := h.o.deps.DB.MoveMerge(context.Background(), h.repoKey(), theWorkspace, wsm.MergeMoveUp)

	// Assert
	if err == nil {
		t.Fatal("MoveMerge = nil, want the fake's refusal")
	}
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues after a failed write, want none", told)
	}
}

func TestTheRosterLineCarriesEachMergesPlaceInLine(t *testing.T) {
	// Arrange: the admitted front, and a waiting merge put at the front.
	h := newHarness(t)
	h.register("ws-a", "a")
	h.register("ws-b", "b")
	clockA := wsm.MergeClock{Phase: wsm.MergeClockActive, Since: time.UnixMilli(1_000)}
	clockB := wsm.MergeClock{Phase: wsm.MergeClockWaiting, Since: time.UnixMilli(2_000), Waited: time.Minute}
	h.db.mu.Lock()
	h.db.queues[h.repoKey()] = []wsm.MergeQueueEntry{
		{Repo: h.repoKey(), Workspace: "ws-a", State: wsm.MergeAdmitted, Clock: clockA, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
		{Repo: h.repoKey(), Workspace: "ws-b", State: wsm.MergeQueued, Clock: clockB, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch, Front: true}},
	}
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	line := h.sidebar.queueOf(h.repoKey()).Line
	if len(line) != 2 {
		t.Fatalf("roster line = %v, want two merges", line)
	}
	if !line[0].Admitted {
		t.Fatalf("front = %+v, want admitted", line[0])
	}
	if line[1].Admitted {
		t.Fatalf("waiting = %+v, want waiting", line[1])
	}
}

func TestOnlyTheFrontOfTheRosterLineCarriesItsStages(t *testing.T) {
	// Arrange: both merges have a ledger with a live queue round.
	h := newHarness(t)
	h.register("ws-a", "a")
	h.register("ws-b", "b")
	started := time.UnixMilli(5_000)
	h.db.mu.Lock()
	h.db.queues[h.repoKey()] = []wsm.MergeQueueEntry{
		{Repo: h.repoKey(), Workspace: "ws-a", State: wsm.MergeAdmitted, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
		{Repo: h.repoKey(), Workspace: "ws-b", State: wsm.MergeQueued, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
	}
	h.db.ledger["ws-a"] = []wsm.MergeLedgerEntry{{Workspace: "ws-a", Lease: "lease-a", Intervals: []wsm.TabInterval{{Round: 1, Kind: TabQueue, StartedAt: started}}}}
	h.db.ledger["ws-b"] = []wsm.MergeLedgerEntry{{Workspace: "ws-b", Lease: "lease-b", Intervals: []wsm.TabInterval{{Round: 1, Kind: TabQueue, StartedAt: started}}}}
	h.db.mu.Unlock()
	h.o.mu.Lock()
	h.o.ledgerOf["ws-a"] = "lease-a"
	h.o.ledgerOf["ws-b"] = "lease-b"
	h.o.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	line := h.sidebar.queueOf(h.repoKey()).Line
	if len(line[0].Stages) != 1 || line[0].Stages[0].GetLabel().GetText() != "waiting" || line[0].Stages[0].GetLive().GetStartedAtMs() != started.UnixMilli() {
		t.Fatalf("front stages = %v, want its live queue stage", line[0].Stages)
	}
	if len(line[1].Stages) != 0 {
		t.Fatalf("waiting stages = %v, want none", line[1].Stages)
	}
}

func TestAHeadNotAdmittedCarriesNoStagesFromAnEarlierAttempt(t *testing.T) {
	// Arrange: the head waits with an earlier attempt's settled rebase.
	h := newHarness(t)
	h.register("ws-a", "a")
	started := time.UnixMilli(5_000)
	ended := started.Add(time.Second)
	h.db.mu.Lock()
	h.db.queues[h.repoKey()] = []wsm.MergeQueueEntry{
		{Repo: h.repoKey(), Workspace: "ws-a", State: wsm.MergeQueued, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}},
	}
	h.db.ledger["ws-a"] = []wsm.MergeLedgerEntry{{Workspace: "ws-a", Lease: "lease-a", Intervals: []wsm.TabInterval{
		{Round: 1, Kind: TabRebasing, StartedAt: started, EndedAt: &ended, Outcome: "succeeded"}}}}
	h.db.mu.Unlock()
	h.o.mu.Lock()
	h.o.ledgerOf["ws-a"] = "lease-a"
	h.o.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	line := h.sidebar.queueOf(h.repoKey()).Line
	if len(line) != 1 || line[0].Admitted || len(line[0].Stages) != 0 {
		t.Fatalf("line = %+v, want the waiting head drawn with no stages", line)
	}
}

func TestAnUnreadableLedgerTellsTheRosterNothingAndIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.register("ws-a", "a")
	h.db.mu.Lock()
	h.db.queues[h.repoKey()] = []wsm.MergeQueueEntry{{Repo: h.repoKey(), Workspace: "ws-a", State: wsm.MergeAdmitted, Source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}}}
	h.db.ledgerReadErr = errors.New("database is locked")
	h.db.mu.Unlock()
	h.o.mu.Lock()
	h.o.ledgerOf["ws-a"] = "lease-a"
	h.o.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues, want none", told)
	}
	rec, ok := h.recordFor(dlog.LevelError, "daemon.merge.roster_queue")
	if !ok {
		t.Fatal("the unreadable ledger was not recorded at ERROR")
	}
	if rec.Context["repo"] != string(h.repoKey()) || rec.Context["error"] == nil {
		t.Fatalf("record context = %v, want the repo and the cause", rec.Context)
	}
}

func TestAFailedMergeLeavesNothingStandingOnTheRosterQueue(t *testing.T) {
	// Arrange: the merge's conflict resolution gives up.
	h := newHarness(t)
	landing(h, 1)
	h.git.rebaseConflicts[1] = []string{"a.go"}
	h.git.conflicted = everyAttemptLeaves("a.go")
	enqueue(t, h)

	// Act
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("admit: %v", err)
	}

	// Assert: the line is empty, so the Merge Queue section lists nothing for
	// the repository (owner request, 2026-10-27).
	if queue := h.sidebar.queueOf(h.repoKey()); len(queue.Line) != 0 || len(queue.Workspaces) != 0 {
		t.Fatalf("roster queue = %+v, want the failed merge gone from it", queue)
	}
}

func TestAPauseTellsTheRosterItsRecord(t *testing.T) {
	tests := []struct {
		name   string
		act    func(h *harness) error
		wantBy wsm.MergeQueuePauser
		hard   bool
	}{
		{
			name:   "the user's pause",
			act:    func(h *harness) error { return h.o.Pause(context.Background(), nil, userPauser) },
			wantBy: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser},
		},
		{
			name: "a workspace's pause names the workspace",
			act: func(h *harness) error {
				return h.o.Pause(context.Background(), nil, Pauser{By: RequestedByAgent, Asker: theWorkspace})
			},
			wantBy: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserWorkspace, Name: "ws-one", Workspace: theWorkspace},
		},
		{
			name:   "a hard stop",
			act:    func(h *harness) error { return h.o.HardStop(context.Background(), nil, userPauser) },
			wantBy: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserUser},
			hard:   true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			enqueue(t, h)

			// Act
			if err := tt.act(h); err != nil {
				t.Fatalf("pause: %v", err)
			}

			// Assert
			pause := h.sidebar.queueOf(h.repoKey()).Pause
			if pause == nil || pause.By != tt.wantBy || pause.Hard != tt.hard || pause.At.IsZero() {
				t.Fatalf("roster pause = %+v, want by %+v, hard %v, at an instant", pause, tt.wantBy, tt.hard)
			}
		})
	}
}

func TestAHardStopOfAPausedQueueRecordsTheHardStop(t *testing.T) {
	// Arrange
	h := newHarness(t)
	enqueue(t, h)
	if err := h.o.Pause(context.Background(), nil, userPauser); err != nil {
		t.Fatalf("Pause: %v", err)
	}

	// Act
	if err := h.o.HardStop(context.Background(), nil, Pauser{By: RequestedByAgent, Asker: theWorkspace}); err != nil {
		t.Fatalf("HardStop: %v", err)
	}

	// Assert
	pause := h.sidebar.queueOf(h.repoKey()).Pause
	if pause == nil || !pause.Hard || pause.By.Kind != wsm.MergeQueuePauserWorkspace {
		t.Fatalf("roster pause = %+v, want the workspace's hard stop", pause)
	}
}

func TestAPauseByAWorkspaceTheRegistryCannotReadIsRefusedAndPausesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	enqueue(t, h)

	// Act
	err := h.o.Pause(context.Background(), nil, Pauser{By: RequestedByAgent, Asker: "ws-gone"})

	// Assert
	if err == nil {
		t.Fatal("Pause = nil, want the unreadable asker refused")
	}
	if paused, _ := h.db.MergeQueuePaused(context.Background(), h.repoKey()); paused {
		t.Fatal("the queue was paused")
	}
	rec, ok := h.recordFor(dlog.LevelError, "daemon.merge.pause")
	if !ok || rec.Context["asker"] != "ws-gone" || rec.Context["error"] == nil {
		t.Fatalf("record = %+v (%v), want the asker and the cause at ERROR", rec, ok)
	}
}

func TestTheRosterQueueOrderIsRecordedAtInfoOnlyWhenItChanges(t *testing.T) {
	const message = "the roster was told a new merge queue order: the line head first, the waiting merges numbered by their place after it"
	// Arrange: two merges in line, their order already published.
	h := twoInLine(t)
	ctx := context.Background()
	h.o.publishRosterQueue(ctx, h.repoKey())
	before := countRecords(h, "info", "daemon.merge.roster_queue", message)

	// Act
	h.o.publishRosterQueue(ctx, h.repoKey())
	unchanged := countRecords(h, "info", "daemon.merge.roster_queue", message)
	if outcome, err := h.o.deps.DB.MoveMerge(ctx, h.repoKey(), "ws-2", wsm.MergeMoveUp); err != nil || !outcome.Moved() {
		t.Fatalf("MoveMerge = %v, %v; want moved", outcome, err)
	}

	// Assert
	if before == 0 || unchanged != before {
		t.Fatalf("order records = %d then %d, want one for the first order and none for the same order again", before, unchanged)
	}
	var last dlog.Record
	n := 0
	for _, rec := range h.logs.Records() {
		if rec.Level == "info" && rec.Operation == "daemon.merge.roster_queue" && rec.Message == message {
			last, n = rec, n+1
		}
	}
	if n != before+1 || fmtAny(last.Context["line"]) != fmtAny([]string{"ws-2", string(theWorkspace)}) {
		t.Fatalf("after the move: %d records, the last %+v; want one more, naming ws-2 first", n, last)
	}
}

func TestTheRosterQueueIsPausedByItsDeployCheckWhileTheCheckOrAFinishHoldsIt(t *testing.T) {
	tests := []struct {
		name   string
		owe    bool
		finish wsm.RemediationStep
		want   *sidebar.DeployCheckHold
	}{
		{name: "a queue nothing holds is not held for its deploy check"},
		{name: "an owed check holds it since its chain began", owe: true, want: &sidebar.DeployCheckHold{Since: epochPause}},
		{name: "a finish standing with no check owed holds it since its first finish", finish: wsm.RemediationGating, want: &sidebar.DeployCheckHold{Since: epochPause}},
		{name: "a finish deployed holds nothing itself", finish: wsm.RemediationDeployed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			enqueue(t, h)
			ctx := context.Background()
			if tt.owe {
				if _, err := h.db.OweDeployCheck(ctx, h.repoKey(), epochPause, ""); err != nil {
					t.Fatal(err)
				}
			}
			if tt.finish != "" {
				standFinishAt(t, h, h.repoKey(), tt.finish)
			}

			// Act
			h.o.publishRosterQueue(ctx, h.repoKey())

			// Assert
			got := h.sidebar.queueOf(h.repoKey()).DeployCheck
			if (got == nil) != (tt.want == nil) || (got != nil && !got.Since.Equal(tt.want.Since)) {
				t.Fatalf("deploy check hold told = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestAnUnreadableDeployCheckHoldTellsTheRosterNothingAndIsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.deployCheckHoldErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues, want none", told)
	}
	if _, ok := h.recordFor(dlog.LevelError, "daemon.merge.roster_queue"); !ok {
		t.Fatal("the unreadable hold was not recorded at ERROR")
	}
}

func TestTheRosterQueueNamesItsRepository(t *testing.T) {
	tests := []struct {
		name      string
		repo      func(h *harness) wsm.RepoKey
		wantRepo  ids.RepoID
		wantNoted bool
	}{
		{name: "a registered repository's queue names it", repo: scopedKey, wantRepo: theRepository},
		{name: "a queue no registered repository keys names none and notes it at INFO", repo: func(*harness) wsm.RepoKey { return "/elsewhere/.git" }, wantNoted: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			repo := tt.repo(h)

			// Act
			h.o.publishRosterQueue(context.Background(), repo)

			// Assert
			if got := h.sidebar.queueOf(repo).Repository; got != tt.wantRepo || h.sidebar.toldCount() != 1 {
				t.Fatalf("the roster was told repository %q in %d queues, want %q in one", got, h.sidebar.toldCount(), tt.wantRepo)
			}
			rec, noted := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.merge.roster_queue",
				Match: func(rec dlog.Record) bool {
					return strings.HasPrefix(rec.Message, "no registered repository keys the merge queue")
				}})
			if noted != tt.wantNoted || (noted && rec.Context["repo"] != string(repo)) {
				t.Fatalf("noted = %v (%+v), want %v naming the queue", noted, rec.Context, tt.wantNoted)
			}
		})
	}
}

func TestAFailedRegistryReadTellsTheRosterNoQueue(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.reposErr = errors.New("database is locked")
	h.db.mu.Unlock()

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert
	if told := h.sidebar.toldCount(); told != 0 {
		t.Fatalf("the roster was told %d queues after a failed registry read, want none", told)
	}
	rec, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.roster_queue"})
	if !ok || rec.Context["repo"] != string(h.repoKey()) {
		t.Fatalf("no ERROR record names the queue whose repository could not be read: %+v", h.logs.Records())
	}
}

// landingDeployingOf is the admitted landing of theWorkspace as its teardown
// records it still deploying.
func landingDeployingOf(h *harness) wsm.DeployingMerge {
	return wsm.DeployingMerge{Repo: h.repoKey(), Workspace: theWorkspace, Lease: "lease-landing", Name: "ws-one",
		TargetDir: h.targetD, ActiveSince: deployingSince.Add(-time.Minute), DeployingSince: deployingSince, Timed: true}
}

func TestALandingLeavingItsLineDeployingIsToldTheRosterOnlyAsDeploying(t *testing.T) {
	// Arrange: the landing admitted at the head of its line.
	h := newHarness(t)
	rawInLine(t, h, theWorkspace)
	if err := h.db.AdmitMerge(context.Background(), h.repoKey(), theWorkspace); err != nil {
		t.Fatalf("AdmitMerge: %v", err)
	}

	// Act
	_, err := h.o.deps.DB.LeaveQueueDeploying(context.Background(), landingDeployingOf(h), causeMerged)

	// Assert: never both the deploying merge and the admitted head
	// (2026-12-14: the roster recorded a broken hold whose two merges were one).
	if err != nil {
		t.Fatalf("LeaveQueueDeploying: %v", err)
	}
	q := h.sidebar.queueOf(h.repoKey())
	if q.Deploying == nil || q.Deploying.Workspace != theWorkspace || slices.Contains(q.LineWorkspaces(), theWorkspace) {
		t.Fatalf("roster queue deploying %+v, line %v; want the landing deploying and out of line", q.Deploying, q.LineWorkspaces())
	}
}

func TestALandingLeavingItsLineDuringAPublishIsNeverToldAsBothDeployingAndAdmitted(t *testing.T) {
	// Arrange: the landing admitted at the head of its line, and its teardown
	// leaving the line deploying the moment a read of the queue's entries
	// alone has taken its copy (2026-12-18: a publish read the entries
	// before that write and the deploying merge after it, and the roster
	// recorded a broken hold whose two merges were the same landing).
	h := newHarness(t)
	rawInLine(t, h, theWorkspace)
	if err := h.db.AdmitMerge(context.Background(), h.repoKey(), theWorkspace); err != nil {
		t.Fatalf("AdmitMerge: %v", err)
	}
	left := false
	h.db.onQueueRead = func() {
		if left {
			return
		}
		left = true
		if _, err := h.db.LeaveQueueDeploying(context.Background(), landingDeployingOf(h), causeMerged); err != nil {
			t.Errorf("LeaveQueueDeploying: %v", err)
		}
	}

	// Act
	h.o.publishRosterQueue(context.Background(), h.repoKey())

	// Assert: the queue the roster was told is one snapshot, and it read the
	// entries and the deploying merge together.
	q := h.sidebar.queueOf(h.repoKey())
	if q.Deploying != nil && q.Deploying.Workspace == theWorkspace && slices.Contains(q.LineWorkspaces(), theWorkspace) {
		t.Fatalf("roster queue deploying %+v, line %v; want the landing in one place only", q.Deploying, q.LineWorkspaces())
	}
	if h.db.queueDeployingReads != 1 {
		t.Fatalf("MergeQueueDeployingOf read %d times, want the publish's one snapshot", h.db.queueDeployingReads)
	}
	if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error"}); ok {
		t.Fatalf("records = %v, want no ERROR", h.logs.Records())
	}
}
