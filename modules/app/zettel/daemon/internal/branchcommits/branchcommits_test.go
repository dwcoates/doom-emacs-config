package branchcommits

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

const theWorkspace ids.WorkspaceID = "ws-1"

type fakeDB struct {
	mu       sync.Mutex
	records  map[ids.WorkspaceID]wsm.Workspace
	readErr  error
	writeErr error
	// mergedOnWrite answers the live write as refused, as the store does for
	// a workspace that merged while it was counted.
	mergedOnWrite bool
	// forgetOnWrite forgets the workspace as its count is written, and the
	// write finds no workspace, as a forget landing between them leaves it.
	forgetOnWrite bool
	writes        []uint32
}

func (f *fakeDB) Workspace(ctx context.Context, id wsm.WorkspaceID) (wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if err := ctx.Err(); err != nil {
		return wsm.Workspace{}, err
	}
	if f.readErr != nil {
		return wsm.Workspace{}, f.readErr
	}
	rec, ok := f.records[id]
	if !ok {
		return wsm.Workspace{}, wsm.ErrNotFound
	}
	return rec, nil
}

func (f *fakeDB) SetLiveCommitCount(ctx context.Context, _ wsm.WorkspaceID, count uint32) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if err := ctx.Err(); err != nil {
		return false, err
	}
	if f.writeErr != nil {
		return false, f.writeErr
	}
	if f.forgetOnWrite {
		for id := range f.records {
			delete(f.records, id)
		}
		return false, fmt.Errorf("wsm: workspace %s: %w", theWorkspace, wsm.ErrNotFound)
	}
	if f.mergedOnWrite {
		return false, nil
	}
	f.writes = append(f.writes, count)
	return true, nil
}

func (f *fakeDB) written() []uint32 {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]uint32(nil), f.writes...)
}

type fakeGit struct {
	mu    sync.Mutex
	count uint32
	err   error
	asked [][3]string
	// hold, when set, blocks each count until a value arrives on it; entered
	// is told as each count starts.
	hold    chan struct{}
	entered chan struct{}
	// during, when set, runs as the count is taken (a test's daemon exit),
	// and the count answers the context's error if that ended it.
	during func()
}

func (g *fakeGit) CountCommits(ctx context.Context, dir, base, tip string) (uint32, error) {
	g.mu.Lock()
	g.asked = append(g.asked, [3]string{dir, base, tip})
	hold, entered, during := g.hold, g.entered, g.during
	g.mu.Unlock()
	if during != nil {
		during()
		if err := ctx.Err(); err != nil {
			return 0, err
		}
	}
	if entered != nil {
		entered <- struct{}{}
	}
	if hold != nil {
		<-hold
	}
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.count, g.err
}

type harness struct {
	// worktreeGone is what the WorktreeGone seam answers.
	worktreeGone bool
	db           *fakeDB
	git          *fakeGit
	log          *dlog.TestSurfaces
	published    chan struct{}
	publishOK    error
	r            *Recounter
}

func live() wsm.Workspace {
	return wsm.Workspace{ID: theWorkspace, Dir: "/work/ws-1", Branch: "feature", ParentBranch: "master"}
}

func newHarness(t *testing.T, rec wsm.Workspace) *harness {
	t.Helper()
	h := &harness{
		db:        &fakeDB{records: map[ids.WorkspaceID]wsm.Workspace{rec.ID: rec}},
		git:       &fakeGit{count: 4},
		log:       dlog.NewTestSurfaces(),
		published: make(chan struct{}, 16),
	}
	r, err := New(Deps{
		DB:  h.db,
		Git: h.git,
		PublishRegistry: func(ctx context.Context) error {
			if err := ctx.Err(); err != nil {
				return err
			}
			h.published <- struct{}{}
			return h.publishOK
		},
		Log:          h.log,
		WorktreeGone: func(string) bool { return h.worktreeGone },
	})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	h.r = r
	return h
}

func (h *harness) record(level, message string) (dlog.Record, bool) {
	for _, rec := range h.log.Records() {
		if rec.Level == level && rec.Operation == opRecount && rec.Message == message {
			return rec, true
		}
	}
	return dlog.Record{}, false
}

func countPtr(n uint32) *uint32 { return &n }

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	full := func() Deps {
		return Deps{DB: &fakeDB{}, Git: &fakeGit{}, PublishRegistry: func(context.Context) error { return nil }, Log: dlog.NewTestSurfaces()}
	}
	tests := []struct {
		name  string
		strip func(*Deps)
	}{
		{name: "state client", strip: func(d *Deps) { d.DB = nil }},
		{name: "git", strip: func(d *Deps) { d.Git = nil }},
		{name: "republish", strip: func(d *Deps) { d.PublishRegistry = nil }},
		{name: "log", strip: func(d *Deps) { d.Log = nil }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			deps := full()
			tc.strip(&deps)

			// Act
			_, err := New(deps)

			// Assert
			if err == nil {
				t.Fatalf("New without a %s succeeded", tc.name)
			}
		})
	}
}

func TestRecountRecordsAndRepublishesAMovedCount(t *testing.T) {
	tests := []struct {
		name   string
		stored *uint32
		count  uint32
	}{
		{name: "a first count", stored: nil, count: 4},
		{name: "a count that moved", stored: countPtr(2), count: 4},
		{name: "a count that fell to zero", stored: countPtr(2), count: 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			rec := live()
			rec.CommitCount = tc.stored
			h := newHarness(t, rec)
			h.git.count = tc.count

			// Act
			h.r.recount(context.Background(), theWorkspace)

			// Assert
			if got := h.db.written(); len(got) != 1 || got[0] != tc.count {
				t.Fatalf("writes = %v, want [%d]", got, tc.count)
			}
			if len(h.published) != 1 {
				t.Fatalf("the roster was republished %d times, want once", len(h.published))
			}
		})
	}
}

func TestRecountCountsTheBranchAgainstItsParent(t *testing.T) {
	// Arrange
	h := newHarness(t, live())

	// Act
	h.r.recount(context.Background(), theWorkspace)

	// Assert
	if len(h.git.asked) != 1 || h.git.asked[0] != [3]string{"/work/ws-1", "master", "feature"} {
		t.Fatalf("git was asked %v, want master..feature in the workspace's dir", h.git.asked)
	}
}

func TestRecountSkips(t *testing.T) {
	merged := time.Unix(1_700_000_000, 0)
	tests := []struct {
		name    string
		rec     func() wsm.Workspace
		message string
		asksGit bool
	}{
		{name: "a merged workspace", rec: func() wsm.Workspace { r := live(); r.MergedAt = &merged; return r }, message: "the workspace has merged; it keeps the count its merge landed"},
		{name: "a workspace with no branch", rec: func() wsm.Workspace { r := live(); r.Branch = ""; return r }, message: "the workspace names no branch pair to count between"},
		{name: "a workspace with no parent branch", rec: func() wsm.Workspace { r := live(); r.ParentBranch = ""; return r }, message: "the workspace names no branch pair to count between"},
		{name: "an unchanged count", rec: func() wsm.Workspace { r := live(); r.CommitCount = countPtr(4); return r }, message: "the branch's commit count is unchanged", asksGit: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tc.rec())

			// Act
			h.r.recount(context.Background(), theWorkspace)

			// Assert
			if got := h.db.written(); len(got) != 0 {
				t.Fatalf("writes = %v, want none", got)
			}
			if len(h.published) != 0 {
				t.Fatal("the roster was republished for a skipped recount")
			}
			if (len(h.git.asked) > 0) != tc.asksGit {
				t.Fatalf("git asked = %v, want asked %v", h.git.asked, tc.asksGit)
			}
			if _, ok := h.record("debug", tc.message); !ok {
				t.Fatalf("no debug %q record: %v", tc.message, h.log.Records())
			}
		})
	}
}

func TestRecountOfAForgottenWorkspaceWritesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t, live())

	// Act
	h.r.recount(context.Background(), "gone")

	// Assert
	if len(h.git.asked) != 0 || len(h.db.written()) != 0 {
		t.Fatalf("a forgotten workspace was counted: git %v, writes %v", h.git.asked, h.db.written())
	}
	if rec, ok := h.record("debug", "a workspace owed a recount is no longer registered"); !ok || rec.Context["workspace"] != "gone" {
		t.Fatalf("no debug record naming the forgotten workspace: %v", h.log.Records())
	}
}

func TestRecountWhoseWriteIsRefusedForAMergeDoesNotRepublish(t *testing.T) {
	// Arrange
	h := newHarness(t, live())
	h.db.mergedOnWrite = true

	// Act
	h.r.recount(context.Background(), theWorkspace)

	// Assert
	if len(h.published) != 0 {
		t.Fatal("the roster was republished for a refused write")
	}
	if _, ok := h.record("debug", "the workspace merged while its branch was counted; the landed count stands"); !ok {
		t.Fatalf("no record of the refused write: %v", h.log.Records())
	}
}

func TestRecountErrors(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(*harness)
		message string
		writes  int
		publish int
	}{
		{name: "the record will not read", arrange: func(h *harness) { h.db.readErr = errors.New("disk I/O error") }, message: "could not read the workspace owed a recount"},
		{name: "git fails", arrange: func(h *harness) { h.git.err = errors.New("fatal: bad revision") }, message: "could not count the branch's commits; the panel keeps the last count"},
		{name: "the write fails", arrange: func(h *harness) { h.db.writeErr = errors.New("database is locked") }, message: "could not record the branch's commit count"},
		{name: "the republish fails", arrange: func(h *harness) { h.publishOK = errors.New("verbs not bound") }, message: "could not republish the roster after a recount", writes: 1, publish: 1},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, live())
			tc.arrange(h)

			// Act
			h.r.recount(context.Background(), theWorkspace)

			// Assert
			rec, ok := h.record("error", tc.message)
			if !ok {
				t.Fatalf("no error %q record: %v", tc.message, h.log.Records())
			}
			if rec.Context["workspace"] != string(theWorkspace) || rec.Context["error"] == nil {
				t.Fatalf("error record context = %v, want the workspace and the cause", rec.Context)
			}
			if got := len(h.db.written()); got != tc.writes {
				t.Fatalf("writes = %d, want %d", got, tc.writes)
			}
			if got := len(h.published); got != tc.publish {
				t.Fatalf("republishes = %d, want %d", got, tc.publish)
			}
		})
	}
}

// TestARecountThatRacedItsTeardownIsNotAFault covers a count whose git fails
// because the workspace moved on while it ran: a landing closes the workspace
// and removes its worktree under the count.
func TestARecountThatRacedItsTeardownIsNotAFault(t *testing.T) {
	tests := []struct {
		name    string
		moveOn  func(*harness)
		movedOn string
	}{
		{name: "merged meanwhile", movedOn: "merged", moveOn: func(h *harness) {
			rec := h.db.records[theWorkspace]
			now := time.Now()
			rec.MergedAt = &now
			h.db.records[theWorkspace] = rec
		}},
		{name: "closed meanwhile", movedOn: "closed", moveOn: func(h *harness) {
			rec := h.db.records[theWorkspace]
			rec.Finished = true
			h.db.records[theWorkspace] = rec
		}},
		{name: "forgotten meanwhile", movedOn: "forgotten", moveOn: func(h *harness) {
			delete(h.db.records, theWorkspace)
		}},
		{name: "worktree removed meanwhile", movedOn: "worktree removed", moveOn: func(h *harness) {
			h.worktreeGone = true
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: git fails, and the workspace moves on as it runs.
			h := newHarness(t, live())
			h.git.err = errors.New("fatal: not a git repository")
			h.git.during = func() {
				h.db.mu.Lock()
				defer h.db.mu.Unlock()
				tc.moveOn(h)
			}

			// Act
			h.r.recount(context.Background(), theWorkspace)

			// Assert
			if _, ok := h.record("error", "could not count the branch's commits; the panel keeps the last count"); ok {
				t.Fatalf("a count that raced its workspace's teardown was logged as an error: %v", h.log.Records())
			}
			rec, ok := h.record("info", "the workspace moved on while its branch was counted; there is nothing left to count")
			if !ok || rec.Context["moved_on"] != tc.movedOn {
				t.Fatalf("info record = %v (found %v), want moved_on=%q", rec.Context, ok, tc.movedOn)
			}
			if got := len(h.db.written()); got != 0 {
				t.Fatalf("writes = %d, want none", got)
			}
		})
	}
}

func TestARecountWhoseWorkspaceWasForgottenBeforeItsWriteIsNotAFault(t *testing.T) {
	// Arrange: the count moved, and a forget lands before it is written.
	h := newHarness(t, live())
	h.db.forgetOnWrite = true

	// Act
	h.r.recount(context.Background(), theWorkspace)

	// Assert: recorded at INFO as moved on, never as an error, and nothing is
	// republished.
	if _, ok := h.record("error", "could not record the branch's commit count"); ok {
		t.Fatalf("a write that raced its workspace's forget was logged as an error: %v", h.log.Records())
	}
	rec, ok := h.record("info", "the workspace moved on before its branch's count was recorded; there is nothing left to record")
	if !ok || rec.Context["moved_on"] != "forgotten" {
		t.Fatalf("info record = %v (found %v), want moved_on=forgotten", rec.Context, ok)
	}
	if got := len(h.published); got != 0 {
		t.Fatalf("republishes = %d, want none", got)
	}
}

func TestTurnClosedOwesEachWorkspaceOnceInOrder(t *testing.T) {
	// Arrange
	h := newHarness(t, live())

	// Act
	h.r.TurnClosed("a")
	h.r.TurnClosed("b")
	h.r.TurnClosed("a")

	// Assert
	var got []ids.WorkspaceID
	for {
		ws, ok := h.r.next()
		if !ok {
			break
		}
		got = append(got, ws)
	}
	if len(got) != 2 || got[0] != "a" || got[1] != "b" {
		t.Fatalf("owed = %v, want [a b]", got)
	}
}

func TestRunRecountsAfterATurnCloses(t *testing.T) {
	// Arrange
	h := newHarness(t, live())
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- h.r.Run(ctx) }()

	// Act
	h.r.TurnClosed(theWorkspace)
	<-h.published
	cancel()

	// Assert
	if err := <-done; err != nil {
		t.Fatalf("Run = %v, want nil once its context ends", err)
	}
	if got := h.db.written(); len(got) != 1 || got[0] != 4 {
		t.Fatalf("writes = %v, want [4]", got)
	}
}

func TestRunRecountsAgainForACloseDuringACount(t *testing.T) {
	// Arrange: the first count is held in flight.
	h := newHarness(t, live())
	h.git.hold, h.git.entered = make(chan struct{}), make(chan struct{}, 2)
	go h.r.Run(t.Context())
	h.r.TurnClosed(theWorkspace)
	<-h.git.entered

	// Act: a second close lands while the first count runs.
	h.r.TurnClosed(theWorkspace)
	h.git.hold <- struct{}{}
	<-h.published
	<-h.git.entered
	h.git.hold <- struct{}{}

	// Assert: the second close was counted after it, not folded into the first.
	h.git.mu.Lock()
	asked := len(h.git.asked)
	h.git.mu.Unlock()
	if asked != 2 {
		t.Fatalf("git was asked %d times, want twice", asked)
	}
}

func (h *harness) errors() []dlog.Record {
	var out []dlog.Record
	for _, rec := range h.log.Records() {
		if rec.Level == "error" {
			out = append(out, rec)
		}
	}
	return out
}

func TestARecountTheExitCutsShortBeforeTheReadIsNotAFault(t *testing.T) {
	// Arrange
	h := newHarness(t, live())
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	h.r.recount(ctx, theWorkspace)

	// Assert
	if len(h.git.asked) != 0 || len(h.db.written()) != 0 {
		t.Fatalf("a cut-short recount went on: git %v, writes %v", h.git.asked, h.db.written())
	}
	if _, ok := h.record("info", "the daemon's exit cut a recount short before the workspace was read; the next turn close recounts"); !ok {
		t.Fatalf("no info record of the cut-short read: %v", h.log.Records())
	}
	if errs := h.errors(); len(errs) != 0 {
		t.Fatalf("error records = %v, want none", errs)
	}
}

func TestARecountTheExitCutsShortBeforeGitAnswersWritesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t, live())
	ctx, cancel := context.WithCancel(context.Background())
	h.git.during = cancel

	// Act
	h.r.recount(ctx, theWorkspace)

	// Assert
	if len(h.db.written()) != 0 || len(h.published) != 0 {
		t.Fatalf("a count git never answered was recorded: writes %v", h.db.written())
	}
	if _, ok := h.record("info", "the daemon's exit cut a recount short before git answered; the next turn close recounts"); !ok {
		t.Fatalf("no info record of the cut-short count: %v", h.log.Records())
	}
	if errs := h.errors(); len(errs) != 0 {
		t.Fatalf("error records = %v, want none", errs)
	}
}

func TestATakenCountIsRecordedEvenWhenTheExitFollows(t *testing.T) {
	// Arrange: git answers, and the exit lands as it does.
	h := newHarness(t, live())
	ctx, cancel := context.WithCancel(context.Background())
	h.git.hold, h.git.entered = make(chan struct{}), make(chan struct{}, 1)
	done := make(chan struct{})
	go func() {
		h.r.recount(ctx, theWorkspace)
		close(done)
	}()
	<-h.git.entered

	// Act
	cancel()
	h.git.hold <- struct{}{}
	<-done

	// Assert
	if got := h.db.written(); len(got) != 1 || got[0] != 4 {
		t.Fatalf("writes = %v, want the taken count recorded", got)
	}
	if len(h.published) != 1 {
		t.Fatalf("republishes = %d, want the recorded count republished", len(h.published))
	}
	if errs := h.errors(); len(errs) != 0 {
		t.Fatalf("error records = %v, want none", errs)
	}
}
