package cachelapse

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/clock/clocktest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/drain"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycle"
	"agent-repld/internal/lifecycle/ordinary"
	"agent-repld/internal/lifecycle/remote"
	"agent-repld/internal/netstate"
	"agent-repld/internal/sessionwhy"
	"agent-repld/internal/wsm"
)

const theWorkspace ids.WorkspaceID = "ws-backlogged"

var (
	now     = time.Unix(1_800_000_000, 0).UTC()
	lapseAt = now.Add(30 * time.Minute)
)

type fakeDB struct {
	mu        sync.Mutex
	records   map[ids.WorkspaceID]wsm.Workspace
	listErr   error
	readErr   error
	setErr    error
	setLapses []wsm.CacheLapse
	// projected are the projected cold gates kept; projectedErr fails every
	// operation on them.
	projected    map[ids.WorkspaceID]wsm.ProjectedColdGate
	projectedErr error
	// keepaliveErr fails SetLastKeepalive.
	keepaliveErr error
	// works are the RecordWork writes' causes, in order; workErr fails them.
	works   []wsm.WorkCause
	workErr error
	// queued are the workspaces with an entry standing in a merge queue;
	// queuesErr fails the queues' read.
	queued []ids.WorkspaceID
	// queuedAt is when every queued entry joined its queue.
	queuedAt  time.Time
	queuesErr error
	// sessions are the session records by workspace; sessionErr fails the read.
	sessions   map[ids.WorkspaceID]wsm.Session
	sessionErr error
	// coldErr fails MarkCacheCold; coldMarks counts every mark written.
	coldErr   error
	coldMarks int
	// bypass is each workspace's queue-bypass standing; parkedKeepalives are
	// the parked keep-alives recorded and parkedCold the parked caches marked
	// cold, both in order.
	bypass           map[ids.WorkspaceID]wsm.QueueBypass
	bypassErr        error
	parkedKeepalives []time.Time
	parkedCold       []ids.WorkspaceID
	// owingErr fails SetKeepaliveOwing; owingWrites counts every write.
	owingErr    error
	owingWrites int
	// runEndings are the moments EndKeepaliveRun was asked at, in order;
	// endedRun, when set, is the run it answers ended (once), and endErr
	// fails it.
	runEndings []wsm.KeepaliveRunEnding
	endedRun   *wsm.KeepaliveRun
	endErr     error
	// runSpends are the spends AddKeepaliveRunSpend added, in order; spendErr
	// fails it, and spendRefused answers that no standing run took it.
	runSpends    []wsm.KeepaliveRunTokens
	spendErr     error
	spendRefused bool
	// readOnly stands for a joining successor's unpromoted handle, and
	// promoted, when set, is its promotion latch, which the test closes after
	// clearing readOnly; unset, the latch is closed for a writing handle and
	// never closes for a read-only one.
	readOnly bool
	promoted chan struct{}
	// remote is each workspace's remote-control mode, off when absent;
	// remoteErr fails its read.
	remote    map[ids.WorkspaceID]bool
	remoteErr error
	// visitErr fails SetSettingsVisit and EndSettingsVisit.
	visitErr error
}

// Standing answers the workspace's standing the lifecycle registry decides
// from: live in remote control when its mode is on, else live without it.
func (f *fakeDB) Standing(_ context.Context, id wsm.WorkspaceID) (wsm.Standing, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.remoteErr != nil {
		return nil, f.remoteErr
	}
	if f.remote[id] {
		return wsm.StandingLiveRemote{}, nil
	}
	return wsm.StandingLiveOrdinary{}, nil
}

// SetSettingsVisit records the visit on the record, as the store does.
func (f *fakeDB) SetSettingsVisit(_ context.Context, id wsm.WorkspaceID, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.visitErr != nil {
		return f.visitErr
	}
	rec, ok := f.records[id]
	if !ok {
		return wsm.ErrNotFound
	}
	rec.SettingsVisitAt = &at
	f.records[id] = rec
	return nil
}

// EndSettingsVisit ends the visit begun at AT, as the store's one statement
// does.
func (f *fakeDB) EndSettingsVisit(_ context.Context, id wsm.WorkspaceID, at time.Time) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.visitErr != nil {
		return false, f.visitErr
	}
	rec, ok := f.records[id]
	if !ok || rec.SettingsVisitAt == nil || !rec.SettingsVisitAt.Equal(at) {
		return false, nil
	}
	rec.SettingsVisitAt = nil
	f.records[id] = rec
	return true, nil
}

func (f *fakeDB) ReadOnly() bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.readOnly
}

// writing is the promotion latch of a handle that writes from its open.
var writing = func() chan struct{} {
	latch := make(chan struct{})
	close(latch)
	return latch
}()

func (f *fakeDB) Promoted() <-chan struct{} {
	f.mu.Lock()
	defer f.mu.Unlock()
	switch {
	case f.promoted != nil:
		return f.promoted
	case f.readOnly:
		return nil
	default:
		return writing
	}
}

// promote stands for the store's promotion: the handle writes, then its latch
// closes, in the store's order.
func (f *fakeDB) promote() {
	f.mu.Lock()
	f.readOnly = false
	latch := f.promoted
	f.mu.Unlock()
	close(latch)
}

// SetKeepaliveOwing records the owing decision on the record, as the store's
// one statement each does.
func (f *fakeDB) SetKeepaliveOwing(_ context.Context, id wsm.WorkspaceID, owing bool, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.owingErr != nil {
		return f.owingErr
	}
	rec, ok := f.records[id]
	if !ok {
		return wsm.ErrNotFound
	}
	f.owingWrites++
	switch {
	case !owing && rec.KeepaliveOwedNoneAt == nil:
		rec.KeepaliveOwedNoneAt = &at
	case owing && rec.KeepaliveOwedNoneAt != nil:
		rec.KeepaliveOwedFrom, rec.KeepaliveOwedNoneAt = &at, nil
	}
	f.records[id] = rec
	return nil
}

func (f *fakeDB) QueueBypass(_ context.Context, id wsm.WorkspaceID) (wsm.QueueBypass, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.bypassErr != nil {
		return wsm.QueueBypass{}, f.bypassErr
	}
	return f.bypass[id], nil
}

// SetParkedKeepalive moves the parked clock, as the store's statement does.
func (f *fakeDB) SetParkedKeepalive(_ context.Context, id wsm.WorkspaceID, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.parkedKeepalives = append(f.parkedKeepalives, at)
	standing := f.bypass[id]
	standing.ParkedClockAt, standing.ParkedCold = &at, false
	f.bypass[id] = standing
	return nil
}

// MarkParkedCold marks the parked cache cold, as the store's statement does.
func (f *fakeDB) MarkParkedCold(_ context.Context, id wsm.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.parkedCold = append(f.parkedCold, id)
	standing := f.bypass[id]
	standing.ParkedCold = true
	f.bypass[id] = standing
	return nil
}

// MarkCacheCold marks the record cold at its last turn end, as the store's
// one statement does.
func (f *fakeDB) MarkCacheCold(_ context.Context, id wsm.WorkspaceID) (*time.Time, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.coldErr != nil {
		return nil, f.coldErr
	}
	rec, ok := f.records[id]
	if !ok {
		return nil, wsm.ErrNotFound
	}
	f.coldMarks++
	rec.CacheColdTurnAt = rec.LastTurnEndedAt
	f.records[id] = rec
	return rec.CacheColdTurnAt, nil
}

func (f *fakeDB) Session(_ context.Context, id wsm.WorkspaceID) (wsm.Session, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.sessionErr != nil {
		return wsm.Session{}, false, f.sessionErr
	}
	s, ok := f.sessions[id]
	return s, ok, nil
}

func (f *fakeDB) ReadArrangement(context.Context) (wsm.Arrangement, error) {
	return wsm.Arrangement{}, nil
}

func (f *fakeDB) AllMergeQueues(context.Context) (map[wsm.RepoKey][]wsm.MergeQueueEntry, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.queuesErr != nil {
		return nil, f.queuesErr
	}
	entries := make([]wsm.MergeQueueEntry, len(f.queued))
	for i, ws := range f.queued {
		entries[i] = wsm.MergeQueueEntry{Workspace: ws, EnqueuedAt: f.queuedAt}
	}
	return map[wsm.RepoKey][]wsm.MergeQueueEntry{"/repo/.git": entries}, nil
}

func (f *fakeDB) ListWorkspaces(context.Context) ([]wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.listErr != nil {
		return nil, f.listErr
	}
	out := make([]wsm.Workspace, 0, len(f.records))
	for _, rec := range f.records {
		out = append(out, rec)
	}
	// THE REGISTRY'S ORDER, made deterministic: the real store lists by
	// creation, and these records are created in ID order.
	slices.SortFunc(out, func(a, b wsm.Workspace) int { return strings.Compare(string(a.ID), string(b.ID)) })
	return out, nil
}

func (f *fakeDB) Workspace(_ context.Context, id wsm.WorkspaceID) (wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.readErr != nil {
		return wsm.Workspace{}, f.readErr
	}
	rec, ok := f.records[id]
	if !ok {
		return wsm.Workspace{}, wsm.ErrNotFound
	}
	return rec, nil
}

func (f *fakeDB) SetCacheLapse(_ context.Context, id wsm.WorkspaceID, lapse wsm.CacheLapse) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.setErr != nil {
		return false, f.setErr
	}
	rec, ok := f.records[id]
	if !ok {
		return false, wsm.ErrNotFound
	}
	if !rec.LetsCacheLapse() {
		return false, nil
	}
	f.setLapses = append(f.setLapses, lapse)
	rec.CacheLapse = &lapse
	f.records[id] = rec
	return true, nil
}

func (f *fakeDB) EndKeepaliveRun(_ context.Context, _ wsm.WorkspaceID, ending wsm.KeepaliveRunEnding) (wsm.KeepaliveRun, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.runEndings = append(f.runEndings, ending)
	if f.endErr != nil {
		return wsm.KeepaliveRun{}, false, f.endErr
	}
	if f.endedRun == nil {
		return wsm.KeepaliveRun{}, false, nil
	}
	run := *f.endedRun
	f.endedRun = nil
	return run, true, nil
}

func (f *fakeDB) AddKeepaliveRunSpend(_ context.Context, _ wsm.WorkspaceID, spent wsm.KeepaliveRunTokens) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.spendErr != nil {
		return false, f.spendErr
	}
	f.runSpends = append(f.runSpends, spent)
	return !f.spendRefused, nil
}

// RecordWork moves the record's idle clock forward, as wsm.RecordWork does,
// and keeps each write; workErr fails it.
func (f *fakeDB) RecordWork(_ context.Context, id wsm.WorkspaceID, at time.Time, cause wsm.WorkCause) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.workErr != nil {
		return f.workErr
	}
	rec, ok := f.records[id]
	if !ok {
		return wsm.ErrNotFound
	}
	if rec.LastWorkAt == nil || at.After(*rec.LastWorkAt) {
		rec.LastWorkAt = &at
	}
	f.records[id] = rec
	f.works = append(f.works, cause)
	return nil
}

func (f *fakeDB) SetLastKeepalive(_ context.Context, id wsm.WorkspaceID, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.keepaliveErr != nil {
		return f.keepaliveErr
	}
	rec, ok := f.records[id]
	if !ok {
		return wsm.ErrNotFound
	}
	rec.LastKeepaliveAt = &at
	rec.KeepaliveRunBeats++
	f.records[id] = rec
	return nil
}

type fakeShim struct {
	mu sync.Mutex
	// answer and beatErr are what Beat answers; beats counts its calls, and
	// beaten, when set, is told of each one.
	answer  *shimv1.SendKeepaliveSuccess
	beatErr error
	beats   int
	beaten  chan struct{}
	// parkedAnswer and parkedErr are what BeatParked answers; parked records
	// each request, and parkedBeaten, when set, is told of each one.
	parkedAnswer *shimv1.SendKeepaliveSuccess
	parkedErr    error
	parked       []*shimv1.SendKeepaliveParked
	parkedBeaten chan struct{}
}

func (f *fakeShim) BeatParked(_ context.Context, parked *shimv1.SendKeepaliveParked) (*shimv1.SendKeepaliveSuccess, error) {
	f.mu.Lock()
	f.parked = append(f.parked, parked)
	answer, err, beaten := f.parkedAnswer, f.parkedErr, f.parkedBeaten
	f.mu.Unlock()
	if beaten != nil {
		beaten <- struct{}{}
	}
	return answer, err
}

func (f *fakeShim) Beat(context.Context) (*shimv1.SendKeepaliveSuccess, error) {
	f.mu.Lock()
	f.beats++
	answer, err, beaten := f.answer, f.beatErr, f.beaten
	f.mu.Unlock()
	if beaten != nil {
		beaten <- struct{}{}
	}
	return answer, err
}

type fakeStandDowns struct {
	stood chan ids.WorkspaceID
	// triggers, when made, receives each stand-down's trigger before its
	// workspace reaches stood.
	triggers chan drain.WithheldTrigger
}

func (f *fakeStandDowns) StandDownWithheld(ws ids.WorkspaceID, trigger drain.WithheldTrigger) {
	if f.triggers != nil {
		f.triggers <- trigger
	}
	f.stood <- ws
}

// testHoldAfterWork is the hold the harness's roster states by default: the
// idle shim held up until twenty minutes after the workspace last did real
// work, so the parking tests run against a hold whose end they can time.
const testHoldAfterWork = 20 * time.Minute

type harness struct {
	// standing, when set, is the network outage standing now.
	standing *netstate.Verdict
	// hold, when set, answers every workspace's shim hold in place of the
	// default (testHoldAfterWork after its last work).
	hold   func(ids.WorkspaceID) wsm.ShimHold
	keeper *Keeper
	// why is the sessions' facts table the keeper mirrors its owners into.
	why  *sessionwhy.Table
	db   *fakeDB
	shim *fakeShim
	// shims, when set, is the shim serving each workspace; a workspace absent
	// from it is served by none.
	shims   map[ids.WorkspaceID]*fakeShim
	serving bool
	// contextTokens is the context every workspace's chip states; zero in a
	// literal harness is replaced by a context above SmallContextTokens.
	contextTokens int64
	// gate, when set, is the cold facts of the workspace's standing cold gate.
	gate       *conversationv1.SessionCold
	standDowns *fakeStandDowns
	publishes  int
	clock      *clocktest.Scripted
	log        *dlog.TestSurfaces
	telemetry  *fakeTelemetry
	// spent is each workspace's keep-alive spend the metrics surface answers.
	spent map[ids.WorkspaceID]*conversationv1.VendorTokens
	// cycled are the keep-alive cycle stand-downs asked for.
	cycled []cycleCall
	// raised are the projected gates the keeper asked to raise; raiseOutcome is
	// whether the raise answers it raised one, and raiseErr what it fails with.
	raised       []ids.WorkspaceID
	raiseOutcome bool
	raiseErr     error
	// compacted are the remote-control workspaces the keeper compacted in place
	// of a gate, and compactErr is what the compaction fails with.
	compacted  []ids.WorkspaceID
	compactErr error
	// coldDowns are the cold cache's parks asked for.
	coldDowns []cycleCall
	// cycleDones are the reports each keep-alive cycle stand-down in cycled
	// was asked with, nil for none: a keep-live run waits on its own.
	cycleDones []func(drain.CycleOutcome)
	// visitDowns are the settings visits' stand-downs asked for.
	visitDowns []cycleCall
	// idleDowns are the idle parks asked for.
	idleDowns []cycleCall
	// restoring are the restores asked for, each with the done that ends it.
	restoring []restoreCall
	// nextKeepalives are the next keep-alives stated to the views, in order.
	nextKeepalives []nextKeepaliveCall
	// parkedRequests is each workspace's parked keep-alive request, nil for
	// one that parks none.
	parkedRequests map[ids.WorkspaceID]*shimv1.SendKeepaliveParked
	// statErr, when set, is what stating each workspace directory answers;
	// a directory absent from it exists.
	statErr map[string]error
	// faults are the fault records the keeper opened and closed.
	faults *fakeFaults
}

type nextKeepaliveCall struct {
	ws   ids.WorkspaceID
	next time.Time
}

type cycleCall struct {
	ws     ids.WorkspaceID
	beat   time.Time
	atGate bool
}

type restoreCall struct {
	ws   ids.WorkspaceID
	done func(error)
}

// lastWorked is when every fixture workspace last did real work: ten minutes
// before now, inside the harness's default hold (testHoldAfterWork).
func lastWorked() *time.Time {
	at := now.Add(-10 * time.Minute)
	return &at
}

func backlogged() wsm.Workspace {
	at := now.Add(-time.Hour)
	return wsm.Workspace{ID: theWorkspace, Backlogged: true, BackloggedAt: &at, LastWorkAt: lastWorked()}
}

func visible() wsm.Workspace {
	return wsm.Workspace{ID: theWorkspace, LastWorkAt: lastWorked()}
}

func closed() wsm.Workspace {
	return wsm.Workspace{ID: theWorkspace, Finished: true, LastWorkAt: lastWorked()}
}

// selectedBacklogged is a backlogged workspace the user is looking at.
func selectedBacklogged() wsm.Workspace {
	rec := backlogged()
	rec.Current = true
	return rec
}

// workedAgo makes the harness workspace's last real work AGO before now.
func (h *harness) workedAgo(ago time.Duration) *harness {
	at := now.Add(-ago)
	rec := h.db.records[theWorkspace]
	rec.LastWorkAt = &at
	h.db.records[theWorkspace] = rec
	return h
}

// liveSession is a live session started two hours before now.
func liveSession(ws ids.WorkspaceID) wsm.Session {
	return wsm.Session{Workspace: ws, StartedAt: now.Add(-2 * time.Hour)}
}

func newHarness(t *testing.T, rec wsm.Workspace) *harness {
	t.Helper()
	h := &harness{
		db: &fakeDB{
			records:  map[ids.WorkspaceID]wsm.Workspace{rec.ID: rec},
			sessions: map[ids.WorkspaceID]wsm.Session{rec.ID: liveSession(rec.ID)},
			bypass:   map[ids.WorkspaceID]wsm.QueueBypass{},
		},
		shim:       &fakeShim{},
		serving:    true,
		standDowns: &fakeStandDowns{stood: make(chan ids.WorkspaceID, 4)},
		clock:      clocktest.New(now),
		log:        dlog.NewTestSurfaces(),
		telemetry:  &fakeTelemetry{},
		faults:     &fakeFaults{},
		why:        sessionwhy.NewTable(),
		// A context well above the small-context line: every other case keeps warm.
		contextTokens: 2 * SmallContextTokens,
	}
	keeper, err := New(Deps{
		DB:  h.db,
		Why: h.why,
		Shim: func(ws ids.WorkspaceID) (Keepalives, bool) {
			if h.shims != nil {
				shim, ok := h.shims[ws]
				return shim, ok
			}
			if !h.serving {
				return nil, false
			}
			return h.shim, true
		},
		ColdGate: func(ids.WorkspaceID) (*conversationv1.SessionCold, bool) {
			return h.gate, h.gate != nil
		},
		ContextTokens: func(ids.WorkspaceID) int64 { return h.contextTokens },
		SmallContext:  SmallContextTokens,
		Hold: func(ws ids.WorkspaceID) wsm.ShimHold {
			if h.hold != nil {
				return h.hold(ws)
			}
			h.db.mu.Lock()
			rec := h.db.records[ws]
			h.db.mu.Unlock()
			return wsm.ShimHold{Until: rec.IdleSince().Add(testHoldAfterWork)}
		},
		StandDowns:      h.standDowns,
		PublishRegistry: func(context.Context) error { h.publishes++; return nil },
		IdleCutoff:      6 * time.Hour,
		Interval:        KeepaliveInterval,
		CycleDown: func(ws ids.WorkspaceID, beat time.Time, done func(drain.CycleOutcome)) {
			h.cycled = append(h.cycled, cycleCall{ws: ws, beat: beat})
			h.cycleDones = append(h.cycleDones, done)
		},
		Lifecycles: lifecycle.NewRegistry(h.db,
			func(ws ids.WorkspaceID) *ordinary.Lifecycle { return ordinary.New(ws, harnessGates{h}) },
			func(ws ids.WorkspaceID) *remote.Lifecycle { return remote.New(ws, harnessRemote{h}, h.log.Global()) },
			h.log.Global()),
		ColdDown: func(ws ids.WorkspaceID, since time.Time, atGate bool) {
			h.coldDowns = append(h.coldDowns, cycleCall{ws: ws, beat: since, atGate: atGate})
		},
		VisitDown: func(ws ids.WorkspaceID, since time.Time) {
			h.visitDowns = append(h.visitDowns, cycleCall{ws: ws, beat: since})
		},
		IdleDown: func(ws ids.WorkspaceID, since time.Time) {
			h.idleDowns = append(h.idleDowns, cycleCall{ws: ws, beat: since})
		},
		Restore: func(ws ids.WorkspaceID, done func(error)) {
			h.restoring = append(h.restoring, restoreCall{ws: ws, done: done})
		},
		HandedOver: func(err error) bool { return errors.Is(err, errHandedOver) },
		Clock:      h.clock,
		Log:        h.log,
		Telemetry:  h.telemetry,
		NextKeepalive: func(ws ids.WorkspaceID, next time.Time) {
			h.nextKeepalives = append(h.nextKeepalives, nextKeepaliveCall{ws: ws, next: next})
		},
		Parked: func(_ context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveParked, error) {
			return h.parkedRequests[ws], nil
		},
		Stat:   func(dir string) (fs.FileInfo, error) { return nil, h.statErr[dir] },
		Faults: h.faults,
		KeepaliveSpent: func(ws ids.WorkspaceID) *conversationv1.VendorTokens {
			if t := h.spent[ws]; t != nil {
				return t
			}
			return &conversationv1.VendorTokens{}
		},
		NetworkStanding: func() (netstate.Verdict, bool) {
			if h.standing == nil {
				return netstate.Verdict{}, false
			}
			return *h.standing, true
		},
	})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	h.keeper = keeper
	return h
}

// applyQueued applies every edge queued so far, in order, as Run's loop does
// on a wake.
func (h *harness) applyQueued() {
	for _, e := range h.keeper.take() {
		h.keeper.apply(context.Background(), e)
	}
}

func (h *harness) found(q dlog.RecordQuery) bool {
	_, ok := dlog.FindRecord(h.log.Records(), q)
	return ok
}

func (h *harness) stoodDown() bool {
	select {
	case <-h.standDowns.stood:
		return true
	default:
		return false
	}
}

func stated(at time.Time, gated *uint64) *conversationv1.SessionCacheLapse {
	lapse := &conversationv1.SessionCacheLapse{LapsesAtMs: at.UnixMilli()}
	if gated != nil {
		lapse.AfterLapse = &conversationv1.SessionCacheLapse_Gated{Gated: &conversationv1.SessionCacheLapseGated{ContextTokens: *gated}}
	} else {
		lapse.AfterLapse = &conversationv1.SessionCacheLapse_Ungated{Ungated: &conversationv1.SessionCacheLapseUngated{}}
	}
	return lapse
}

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	full := func() Deps {
		return Deps{
			DB:              &fakeDB{},
			Shim:            func(ids.WorkspaceID) (Keepalives, bool) { return nil, false },
			ColdGate:        func(ids.WorkspaceID) (*conversationv1.SessionCold, bool) { return nil, false },
			Hold:            func(ids.WorkspaceID) wsm.ShimHold { return wsm.ShimHold{} },
			StandDowns:      &fakeStandDowns{},
			PublishRegistry: func(context.Context) error { return nil },
			Interval:        KeepaliveInterval,
			CycleDown:       func(ids.WorkspaceID, time.Time, func(drain.CycleOutcome)) {},
			Lifecycles:      testRegistry(&fakeDB{}),
			ColdDown:        func(ids.WorkspaceID, time.Time, bool) {},
			VisitDown:       func(ids.WorkspaceID, time.Time) {},
			Restore:         func(ids.WorkspaceID, func(error)) {},
			HandedOver:      func(error) bool { return false },
			Clock:           clocktest.New(now),
			Log:             dlog.NewTestSurfaces(),
			Telemetry:       &fakeTelemetry{},
			NextKeepalive:   func(ids.WorkspaceID, time.Time) {},
			Parked:          func(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveParked, error) { return nil, nil },
			Stat:            func(string) (fs.FileInfo, error) { return nil, nil },
			Faults:          &fakeFaults{},
			KeepaliveSpent:  func(ids.WorkspaceID) *conversationv1.VendorTokens { return &conversationv1.VendorTokens{} },
			NetworkStanding: func() (netstate.Verdict, bool) { return netstate.Verdict{}, false },
		}
	}
	tests := []struct {
		name  string
		strip func(*Deps)
	}{
		{name: "state client", strip: func(d *Deps) { d.DB = nil }},
		{name: "shim fleet", strip: func(d *Deps) { d.Shim = nil }},
		{name: "standing cold gates", strip: func(d *Deps) { d.ColdGate = nil }},
		{name: "shim holds", strip: func(d *Deps) { d.Hold = nil }},
		{name: "stand-downs", strip: func(d *Deps) { d.StandDowns = nil }},
		{name: "republish", strip: func(d *Deps) { d.PublishRegistry = nil }},
		{name: "keep-alive interval", strip: func(d *Deps) { d.Interval = 0 }},
		{name: "keep-alive cycle's stand-down", strip: func(d *Deps) { d.CycleDown = nil }},
		{name: "cold cache's stand-down", strip: func(d *Deps) { d.ColdDown = nil }},
		{name: "lifecycle registry", strip: func(d *Deps) { d.Lifecycles = nil }},
		{name: "settings visit's stand-down", strip: func(d *Deps) { d.VisitDown = nil }},
		{name: "idle park", strip: func(d *Deps) { d.IdleDown = nil }},
		{name: "parked sessions' restore", strip: func(d *Deps) { d.Restore = nil }},
		{name: "handover classifier", strip: func(d *Deps) { d.HandedOver = nil }},
		{name: "clock", strip: func(d *Deps) { d.Clock = nil }},
		{name: "telemetry", strip: func(d *Deps) { d.Telemetry = nil }},
		{name: "log", strip: func(d *Deps) { d.Log = nil }},
		{name: "views' next keep-alive", strip: func(d *Deps) { d.NextKeepalive = nil }},
		{name: "parked keep-alive requests", strip: func(d *Deps) { d.Parked = nil }},
		{name: "directory stat", strip: func(d *Deps) { d.Stat = nil }},
		{name: "fault records", strip: func(d *Deps) { d.Faults = nil }},
		{name: "keep-alive spend", strip: func(d *Deps) { d.KeepaliveSpent = nil }},
		{name: "network's standing outage", strip: func(d *Deps) { d.NetworkStanding = nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			deps := full()
			tt.strip(&deps)

			// Act
			_, err := New(deps)

			// Assert
			if err == nil {
				t.Fatalf("New without a %s succeeded", tt.name)
			}
		})
	}
}

func TestRecordStoresALapsingWorkspacesProjection(t *testing.T) {
	tokens := uint64(120_000)
	tests := []struct {
		name  string
		rec   func() wsm.Workspace
		gated *uint64
	}{
		{name: "a backlogged workspace's gated lapse", rec: backlogged, gated: &tokens},
		{name: "a backlogged workspace's ungated lapse", rec: backlogged, gated: nil},
		{name: "a closed workspace's gated lapse", rec: closed, gated: &tokens},
		{name: "a closed workspace's ungated lapse", rec: closed, gated: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tt.rec())

			// Act
			h.keeper.record(context.Background(), theWorkspace, stated(lapseAt, tt.gated))

			// Assert
			got := h.db.records[theWorkspace].CacheLapse
			if got == nil || !got.LapsesAt.Equal(lapseAt) || (got.GatedTokens == nil) != (tt.gated == nil) {
				t.Fatalf("CacheLapse = %+v, want lapsing at %v gated %v", got, lapseAt, tt.gated)
			}
			if !h.keeper.deadlines[theWorkspace].Equal(lapseAt) || h.publishes != 1 {
				t.Fatalf("deadline %v and %d publishes, want %v and 1", h.keeper.deadlines[theWorkspace], h.publishes, lapseAt)
			}
		})
	}
}

func TestALaterProjectionMovesTheRecordedLapse(t *testing.T) {
	// Arrange: a backlogged workspace's lapse recorded, then the keep-alive's
	// answer re-anchors it.
	h := newHarness(t, backlogged())
	h.keeper.record(context.Background(), theWorkspace, stated(lapseAt, nil))
	later := lapseAt.Add(time.Hour)

	// Act
	h.keeper.record(context.Background(), theWorkspace, stated(later, nil))

	// Assert
	got := h.db.records[theWorkspace].CacheLapse
	if got == nil || !got.LapsesAt.Equal(later) {
		t.Fatalf("CacheLapse = %+v, want lapsing at the later %v", got, later)
	}
	if !h.keeper.deadlines[theWorkspace].Equal(later) {
		t.Fatalf("deadline = %v, want the later %v", h.keeper.deadlines[theWorkspace], later)
	}
	if h.publishes != 2 {
		t.Fatalf("publishes = %d, want one per projection", h.publishes)
	}
}

func TestRecordDropsAProjectionForAVisibleWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t, visible())
	h.keeper.deadlines[theWorkspace] = lapseAt

	// Act
	h.keeper.record(context.Background(), theWorkspace, stated(lapseAt, nil))

	// Assert
	if _, armed := h.keeper.deadlines[theWorkspace]; armed || h.publishes != 0 {
		t.Fatalf("armed %v with %d publishes, want no deadline and no publish", armed, h.publishes)
	}
	if !h.found(dlog.RecordQuery{Level: "debug", Operation: opProjection, Message: "a cache lapse arrived for a workspace that is neither backlogged nor closed; it is dropped"}) {
		t.Fatalf("no record of the dropped projection: %v", h.log.Records())
	}
}

func TestRecordDropsAProjectionForTheSelectedBackloggedWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t, selectedBacklogged())

	// Act
	h.keeper.record(context.Background(), theWorkspace, stated(lapseAt, nil))

	// Assert
	if _, armed := h.keeper.deadlines[theWorkspace]; armed {
		t.Fatal("the selected backlogged workspace armed a lapse")
	}
}

func TestRecordLogsAWriteThatFails(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.db.setErr = errors.New("disk full")

	// Act
	h.keeper.record(context.Background(), theWorkspace, stated(lapseAt, nil))

	// Assert
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opProjection})
	if !ok || rec.Context["cause"] != "disk full" || rec.Context["workspace"] != string(theWorkspace) {
		t.Fatalf("error record = %+v, %v; want one naming the cause and the workspace", rec, ok)
	}
	if _, armed := h.keeper.deadlines[theWorkspace]; armed {
		t.Fatal("a projection that was not recorded was armed")
	}
}

func TestRecordForAWorkspaceForgottenMeanwhileIsRecordedAtInfoAndForgotten(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.db.setErr = fmt.Errorf("wsm: workspace %s: %w", theWorkspace, wsm.ErrNotFound)
	h.keeper.deadlines[theWorkspace] = lapseAt

	// Act
	h.keeper.record(context.Background(), theWorkspace, stated(lapseAt, nil))

	// Assert
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opProjection}); ok {
		t.Fatalf("records = %+v, want no error for a forgotten workspace's projection", h.log.Records())
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: opProjection, Message: "a cache lapse arrived for a workspace that is no longer registered; it is dropped"}) {
		t.Fatalf("records = %+v, want the info record", h.log.Records())
	}
	if _, armed := h.keeper.deadlines[theWorkspace]; armed {
		t.Fatal("a forgotten workspace's deadline stands")
	}
}

func TestRecordReadsAnUnnamedVerdictAsUngated(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	lapse := &conversationv1.SessionCacheLapse{LapsesAtMs: lapseAt.UnixMilli()}

	// Act
	h.keeper.record(context.Background(), theWorkspace, lapse)

	// Assert
	got := h.db.records[theWorkspace].CacheLapse
	if got == nil || got.GatedTokens != nil {
		t.Fatalf("CacheLapse = %+v, want an ungated lapse", got)
	}
	if !h.found(dlog.RecordQuery{Level: "info", Message: "the projected lapse states a verdict this daemon does not name; it is read as ungated"}) {
		t.Fatalf("no record of the unnamed verdict: %v", h.log.Records())
	}
}

// beatable gives REC a turn that ended TURN_AGO before now, so its cache has
// a clock to keep.
func beatable(rec wsm.Workspace, turnAgo time.Duration) wsm.Workspace {
	ended := now.Add(-turnAgo)
	rec.LastTurnEndedAt = &ended
	// A REAL TURN'S END IS WORK: the free edge after it records it
	// (Keeper.workEnded).
	rec.LastWorkAt = &ended
	return rec
}

func TestReconcileArmsTheBeatToMatchTheVisibility(t *testing.T) {
	merged := backlogged()
	mergedAt := now
	merged.MergedAt = &mergedAt
	closedBacklogged := backlogged()
	closedBacklogged.Finished = true
	closedOwed := closed()
	closedOwed.Finish = &wsm.Finish{At: now.Add(-time.Minute), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}
	closedSpent := closed()
	closedSpent.Finish = &wsm.Finish{At: now.Add(-time.Hour), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}
	tests := []struct {
		name   string
		rec    wsm.Workspace
		parked bool
		armed  bool
	}{
		{name: "a backlogged workspace beats no more", rec: backlogged(), armed: false},
		{name: "a visible workspace beats", rec: visible(), armed: true},
		{name: "a reopened merged workspace the user hid beats no more", rec: merged, armed: false},
		{name: "a closed workspace owed its last beat beats once more", rec: closedOwed, armed: true},
		{name: "a closed workspace owed its last beat whose session is parked beats no more", rec: closedOwed, parked: true, armed: false},
		{name: "a reopened workspace whose session is parked beats", rec: visible(), parked: true, armed: true},
		{name: "a closed workspace whose last beat is spent beats no more", rec: closedSpent, armed: false},
		{name: "a closed backlogged workspace beats no more", rec: closedBacklogged, armed: false},
		{name: "a backlogged workspace the user is looking at beats", rec: selectedBacklogged(), armed: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, beatable(tt.rec, 10*time.Minute))
			if tt.parked {
				h.db.sessions[theWorkspace] = parkedSession(theWorkspace)
			}

			// Act
			h.keeper.reconcile(context.Background(), theWorkspace, "test")

			// Assert
			if _, armed := h.keeper.beats[theWorkspace]; armed != tt.armed {
				t.Fatalf("beat armed = %v, want %v", armed, tt.armed)
			}
			if _, restoring := h.keeper.restores[theWorkspace]; restoring != (tt.armed && tt.parked) {
				t.Fatalf("restore armed = %v, want %v", restoring, tt.armed && tt.parked)
			}
		})
	}
}

func TestReconcileOfAClosedWorkspaceKeepsItsLapse(t *testing.T) {
	// Arrange
	h := newHarness(t, closed())
	h.keeper.deadlines[theWorkspace] = lapseAt

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	if _, armed := h.keeper.deadlines[theWorkspace]; !armed {
		t.Fatal("a closed workspace's lapse was disarmed")
	}
}

func TestReconcileOfAVisibleWorkspaceDisarmsItsLapse(t *testing.T) {
	// Arrange
	h := newHarness(t, visible())
	h.keeper.deadlines[theWorkspace] = lapseAt

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	if _, armed := h.keeper.deadlines[theWorkspace]; armed {
		t.Fatal("a visible workspace kept its lapse armed")
	}
}

func TestReconcileWithNoServedSessionRecordsNoError(t *testing.T) {
	// Arrange
	h := newHarness(t, beatable(visible(), 10*time.Minute))
	h.serving = false

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	if h.found(dlog.RecordQuery{Level: "error"}) {
		t.Fatalf("records %v, want no error", h.log.Records())
	}
}

func TestReconcileOfAWorkspaceNoLongerRegisteredForgetsIt(t *testing.T) {
	// Arrange
	h := newHarness(t, beatable(visible(), 10*time.Minute))
	h.keeper.deadlines[theWorkspace] = lapseAt
	h.keeper.beats[theWorkspace] = lapseAt
	delete(h.db.records, theWorkspace)

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	_, lapse := h.keeper.deadlines[theWorkspace]
	_, beat := h.keeper.beats[theWorkspace]
	if lapse || beat {
		t.Fatalf("lapse armed %v, beat armed %v, want everything kept for the workspace forgotten", lapse, beat)
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: opCadence}) || h.found(dlog.RecordQuery{Level: "error"}) {
		t.Fatalf("records %v, want the forgetting at INFO and no error", h.log.Records())
	}
}

func TestReconcileLogsAVisibilityThatCannotBeRead(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.db.readErr = errors.New("database is locked")

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opCadence})
	if !ok || rec.Context["cause"] != "database is locked" {
		t.Fatalf("error record = %+v, %v; want the cause", rec, ok)
	}
}

func TestLapseDueStandsDownALapsedWorkspace(t *testing.T) {
	tests := []struct {
		name string
		rec  func() wsm.Workspace
	}{
		{name: "a backlogged workspace", rec: backlogged},
		{name: "a closed workspace", rec: closed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			rec := tt.rec()
			rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
			h := newHarness(t, rec)
			h.keeper.deadlines[theWorkspace] = lapseAt
			h.clock.Set(lapseAt)

			// Act
			h.keeper.lapseDue(context.Background())

			// Assert
			if !h.stoodDown() || h.publishes != 1 {
				t.Fatalf("stood down %v with %d publishes, want a stand-down and one publish", h.stoodDown(), h.publishes)
			}
		})
	}
}

func TestLapseDueLeavesAWorkspaceItShouldNotStandDown(t *testing.T) {
	later := lapseAt.Add(time.Hour)
	tests := []struct {
		name     string
		rec      func() wsm.Workspace
		rearmed  bool
		deadline time.Time
	}{
		{name: "shown or reopened again", rec: visible},
		{name: "selected again", rec: func() wsm.Workspace {
			rec := selectedBacklogged()
			rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
			return rec
		}},
		{name: "a lapse that moved later", rec: func() wsm.Workspace {
			rec := backlogged()
			rec.CacheLapse = &wsm.CacheLapse{LapsesAt: later}
			return rec
		}, rearmed: true, deadline: later},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tt.rec())
			h.keeper.deadlines[theWorkspace] = lapseAt
			h.clock.Set(lapseAt)

			// Act
			h.keeper.lapseDue(context.Background())

			// Assert
			deadline, armed := h.keeper.deadlines[theWorkspace]
			if h.stoodDown() || armed != tt.rearmed || armed && !deadline.Equal(tt.deadline) || h.publishes != 0 {
				t.Fatalf("armed %v at %v with %d publishes, want armed %v at %v, no stand-down and no publish", armed, deadline, h.publishes, tt.rearmed, tt.deadline)
			}
		})
	}
}

func TestLapseDueKeepsALapseNotYetDue(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.keeper.deadlines[theWorkspace] = lapseAt

	// Act
	h.keeper.lapseDue(context.Background())

	// Assert
	if _, armed := h.keeper.deadlines[theWorkspace]; !armed || h.stoodDown() {
		t.Fatalf("armed %v, want the lapse still armed and nothing stood down", armed)
	}
}

func TestLapseDueLogsARecordThatCannotBeRead(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.keeper.deadlines[theWorkspace] = lapseAt
	h.clock.Set(lapseAt)
	h.db.readErr = errors.New("database is locked")

	// Act
	h.keeper.lapseDue(context.Background())

	// Assert
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opLapse})
	if !ok || rec.Context["cause"] != "database is locked" || h.stoodDown() {
		t.Fatalf("error record = %+v, %v; want the cause and no stand-down", rec, ok)
	}
}

func TestRunTakesARecordedLapseWhenItComes(t *testing.T) {
	// Arrange: idle past its grace, so no idle park is armed before the lapse.
	rec := backlogged()
	rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
	worked := now.Add(-2 * time.Hour)
	rec.LastWorkAt = &worked
	h := newHarness(t, rec)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	done := make(chan error, 1)
	go func() { done <- h.keeper.Run(ctx) }()

	// Act
	if waited := <-h.clock.Asked; waited != 30*time.Minute {
		t.Fatalf("the keeper waited %v, want the 30 minutes to the recorded lapse", waited)
	}
	h.clock.Set(lapseAt)
	h.clock.Fire <- lapseAt

	// Assert
	if got := <-h.standDowns.stood; got != theWorkspace {
		t.Fatalf("stood down %q, want %q", got, theWorkspace)
	}
	cancel()
	if err := <-done; err != nil {
		t.Fatalf("Run = %v, want nil", err)
	}
}

// sent is a shim's answer that the keep-alive went out.
func sent() *shimv1.SendKeepaliveSuccess {
	return &shimv1.SendKeepaliveSuccess{Outcome: &shimv1.SendKeepaliveSuccess_Sent{Sent: &shimv1.SendKeepaliveSent{}}}
}

func TestRunSendsAKeepaliveAQueuedEdgeFindsDue(t *testing.T) {
	// Arrange: shown again with its beat already due.
	h := newHarness(t, backlogged())
	h.shim.answer = sent()
	h.shim.beaten = make(chan struct{}, 1)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	go func() { _ = h.keeper.Run(ctx) }()
	h.db.mu.Lock()
	h.db.records[theWorkspace] = beatable(visible(), KeepaliveInterval+time.Minute)
	h.db.mu.Unlock()

	// Act
	h.keeper.VisibilityChanged(theWorkspace)

	// Assert
	<-h.shim.beaten
}

// The free edge comes before the turn's close is written, so it can find no
// turn ended; the close's own edge, raised after the write, times the beat
// (2026-10-26).
func TestRunTimesTheBeatFromATurnCloseRecordedAfterTheFreeEdge(t *testing.T) {
	// Arrange: the session fell free before its turn's close was on the row.
	h := newHarness(t, visible())
	h.shim.answer = sent()
	h.shim.beaten = make(chan struct{}, 1)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	go func() { _ = h.keeper.Run(ctx) }()
	h.keeper.SessionFree(theWorkspace, true)
	h.db.mu.Lock()
	h.db.records[theWorkspace] = beatable(visible(), KeepaliveInterval+time.Minute)
	h.db.mu.Unlock()

	// Act
	h.keeper.TurnClosed(theWorkspace)

	// Assert
	<-h.shim.beaten
}

func TestRunSendsAClosedWorkspacesLastKeepalive(t *testing.T) {
	// Arrange
	rec := beatable(closed(), KeepaliveInterval+time.Minute)
	rec.Finish = &wsm.Finish{At: now, By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}
	h := newHarness(t, backlogged())
	h.shim.answer = sent()
	h.shim.beaten = make(chan struct{}, 1)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	go func() { _ = h.keeper.Run(ctx) }()
	h.db.mu.Lock()
	h.db.records[theWorkspace] = rec
	h.db.mu.Unlock()

	// Act
	h.keeper.ClosureChanged(theWorkspace)

	// Assert
	<-h.shim.beaten
}

func TestRunRefusesAListThatFails(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.db.listErr = errors.New("database is locked")

	// Act
	err := h.keeper.Run(context.Background())

	// Assert
	if err == nil || !h.found(dlog.RecordQuery{Level: "error", Operation: opLapse}) {
		t.Fatalf("Run = %v with records %v, want an error and its record", err, h.log.Records())
	}
}

func TestAnOperationTheDaemonsExitCancelsIsRecordedAsLeaving(t *testing.T) {
	tests := []struct {
		name string
		act  func(ctx context.Context, h *harness)
	}{
		{name: "re-arming at the start", act: func(ctx context.Context, h *harness) {
			h.db.listErr = context.Canceled
			if err := h.keeper.Run(ctx); err != nil {
				t.Errorf("Run = %v, want nil when the daemon is leaving", err)
			}
		}},
		{name: "recording a projection", act: func(ctx context.Context, h *harness) {
			h.db.setErr = context.Canceled
			h.keeper.record(ctx, theWorkspace, stated(lapseAt, nil))
		}},
		{name: "reading a visibility", act: func(ctx context.Context, h *harness) {
			h.db.readErr = context.Canceled
			h.keeper.reconcile(ctx, theWorkspace, "test")
		}},
		{name: "sending a keep-alive", act: func(ctx context.Context, h *harness) {
			h.db.records[theWorkspace] = beatable(visible(), KeepaliveInterval+time.Minute)
			h.shim.beatErr = context.Canceled
			h.keeper.beats[theWorkspace] = now
			h.keeper.beatsDue(ctx)
		}},
		{name: "reading a lapsed workspace", act: func(ctx context.Context, h *harness) {
			h.db.readErr = context.Canceled
			h.keeper.deadlines[theWorkspace] = lapseAt
			h.clock.Set(lapseAt)
			h.keeper.lapseDue(ctx)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, backlogged())
			ctx, cancel := context.WithCancel(context.Background())
			cancel()

			// Act
			tt.act(ctx, h)

			// Assert
			if h.found(dlog.RecordQuery{Level: "error"}) || !h.found(dlog.RecordQuery{Level: "info"}) {
				t.Fatalf("records = %+v, want the leaving at INFO and no ERROR", h.log.Records())
			}
		})
	}
}

// coldLapsed is a standing gate's cold facts: the cache's lifetime passed
// after the last request.
func coldLapsed() *conversationv1.SessionCold {
	return &conversationv1.SessionCold{
		ContextTokens:   139_359,
		LastRequestAtMs: now.Add(-2 * time.Hour).UnixMilli(),
		Reason:          &conversationv1.SessionCold_Lapsed{Lapsed: &conversationv1.SessionColdLapsed{CacheTtlMs: time.Hour.Milliseconds()}},
	}
}

// coldModelSwitch is a standing gate's cold facts for a model switch.
func coldModelSwitch() *conversationv1.SessionCold {
	return &conversationv1.SessionCold{
		ContextTokens:   139_359,
		LastRequestAtMs: now.Add(-2 * time.Hour).UnixMilli(),
		Reason:          &conversationv1.SessionCold_ModelSwitch{ModelSwitch: &conversationv1.SessionColdModelSwitch{}},
	}
}

func TestGateLapseIsWhenTheConversationWentCold(t *testing.T) {
	tests := []struct {
		name string
		cold *conversationv1.SessionCold
		want time.Time
	}{
		{name: "a lapsed cache lapses a lifetime after the last request", cold: coldLapsed(), want: now.Add(-time.Hour)},
		{name: "a model switch is cold from the last request", cold: coldModelSwitch(), want: now.Add(-2 * time.Hour)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := gateLapse(tt.cold)

			// Assert
			if !got.LapsesAt.Equal(tt.want) || got.GatedTokens == nil || *got.GatedTokens != 139_359 {
				t.Fatalf("gateLapse = %+v, want lapsing at %v gated at 139359", got, tt.want)
			}
		})
	}
}

func TestGateLapsedAt(t *testing.T) {
	tests := []struct {
		name string
		cold *conversationv1.SessionCold
		want time.Time
	}{
		{name: "a lapsed cache went cold a lifetime after the last request", cold: coldLapsed(), want: now.Add(-time.Hour)},
		{name: "a model switch went cold at the last request", cold: coldModelSwitch(), want: now.Add(-2 * time.Hour)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := gateLapsedAt(tt.cold)

			// Assert
			if !got.Equal(tt.want) || got.Location() != time.UTC {
				t.Fatalf("gateLapsedAt = %v, want %v in UTC", got, tt.want)
			}
		})
	}
}

func TestGateLapsePanicsOnAGateOverNoContext(t *testing.T) {
	// Arrange
	cold := coldLapsed()
	cold.ContextTokens = 0
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("a gate over no context did not panic")
		}
	}()

	// Act
	gateLapse(cold)
}

func TestSameLapse(t *testing.T) {
	tokens, other := uint64(1), uint64(2)
	tests := []struct {
		name string
		a, b wsm.CacheLapse
		want bool
	}{
		{name: "the same gated lapse", a: wsm.CacheLapse{LapsesAt: lapseAt, GatedTokens: &tokens}, b: wsm.CacheLapse{LapsesAt: lapseAt, GatedTokens: &tokens}, want: true},
		{name: "the same ungated lapse", a: wsm.CacheLapse{LapsesAt: lapseAt}, b: wsm.CacheLapse{LapsesAt: lapseAt}, want: true},
		{name: "another instant", a: wsm.CacheLapse{LapsesAt: lapseAt}, b: wsm.CacheLapse{LapsesAt: now}, want: false},
		{name: "gated against ungated", a: wsm.CacheLapse{LapsesAt: lapseAt, GatedTokens: &tokens}, b: wsm.CacheLapse{LapsesAt: lapseAt}, want: false},
		{name: "another gated context", a: wsm.CacheLapse{LapsesAt: lapseAt, GatedTokens: &tokens}, b: wsm.CacheLapse{LapsesAt: lapseAt, GatedTokens: &other}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := sameLapse(tt.a, tt.b)

			// Assert
			if got != tt.want {
				t.Fatalf("sameLapse = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestReconcileRecordsAStandingColdGatesLapse(t *testing.T) {
	tests := []struct {
		name string
		rec  func() wsm.Workspace
	}{
		{name: "a backlogged workspace", rec: backlogged},
		{name: "a closed workspace", rec: closed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tt.rec())
			h.gate = coldLapsed()

			// Act
			h.keeper.reconcile(context.Background(), theWorkspace, "test")

			// Assert
			got := h.db.records[theWorkspace].CacheLapse
			want := now.Add(-time.Hour)
			if got == nil || !got.LapsesAt.Equal(want) || got.GatedTokens == nil || *got.GatedTokens != 139_359 {
				t.Fatalf("CacheLapse = %+v, want the gate's lapse at %v gated at 139359", got, want)
			}
			if !h.keeper.deadlines[theWorkspace].Equal(want) || h.publishes != 1 {
				t.Fatalf("deadline %v with %d publishes, want %v and one publish", h.keeper.deadlines[theWorkspace], h.publishes, want)
			}
			rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opProjection, Message: "recorded the workspace's cache lapse"})
			if !ok || rec.Context["source"] != "the standing cold gate" || rec.Context["gated_tokens"] != uint64(139_359) {
				t.Fatalf("record = %+v, %v; want one naming the gate as its source and its context", rec, ok)
			}
		})
	}
}

func TestReconcileLeavesAStandingColdGateOfAWorkspaceNotLeftToLapse(t *testing.T) {
	tests := []struct {
		name string
		rec  func() wsm.Workspace
	}{
		{name: "a visible workspace", rec: visible},
		{name: "the selected backlogged workspace", rec: selectedBacklogged},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tt.rec())
			h.gate = coldLapsed()

			// Act
			h.keeper.reconcile(context.Background(), theWorkspace, "test")

			// Assert
			if len(h.db.setLapses) != 0 || h.publishes != 0 {
				t.Fatalf("wrote %v with %d publishes, want nothing written", h.db.setLapses, h.publishes)
			}
			if _, armed := h.keeper.deadlines[theWorkspace]; armed {
				t.Fatal("a workspace not left to lapse armed its gate's lapse")
			}
		})
	}
}

// A STANDING COLD GATE NEVER BACKLOGS A WORKSPACE (owner ruling, 2026-12-01):
// the keeper dates every standing gate against its clock, and a shown
// workspace whose gate has stood for days stays shown, with nothing written.
func TestAColdGateStandingPastADayNeverBacklogsAShownWorkspace(t *testing.T) {
	// Arrange: a gate whose cache lapsed three weekdays before the clock.
	h := newHarness(t, visible())
	h.gate = &conversationv1.SessionCold{
		ContextTokens:   139_359,
		LastRequestAtMs: now.Add(-73 * time.Hour).UnixMilli(),
		Reason:          &conversationv1.SessionCold_Lapsed{Lapsed: &conversationv1.SessionColdLapsed{CacheTtlMs: time.Hour.Milliseconds()}},
	}

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	if got := h.db.records[theWorkspace]; got.Backlogged || got.BackloggedAt != nil {
		t.Fatalf("backlogged = %v at %v, want the workspace left shown", got.Backlogged, got.BackloggedAt)
	}
	if len(h.db.setLapses) != 0 || h.publishes != 0 {
		t.Fatalf("wrote %v with %d publishes, want nothing written", h.db.setLapses, h.publishes)
	}
}

func TestReconcileDoesNotRewriteTheGatesLapseItRecorded(t *testing.T) {
	// Arrange
	rec := backlogged()
	lapse := gateLapse(coldLapsed())
	rec.CacheLapse = &lapse
	h := newHarness(t, rec)
	h.gate = coldLapsed()

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	if len(h.db.setLapses) != 0 || h.publishes != 0 {
		t.Fatalf("wrote %v with %d publishes, want the recorded lapse left alone", h.db.setLapses, h.publishes)
	}
}

func TestReconcileReplacesAProjectionWithTheStandingGatesLapse(t *testing.T) {
	// Arrange
	rec := backlogged()
	rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
	h := newHarness(t, rec)
	h.gate = coldLapsed()

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	got := h.db.records[theWorkspace].CacheLapse
	if got == nil || !sameLapse(*got, gateLapse(coldLapsed())) {
		t.Fatalf("CacheLapse = %+v, want the gate's lapse", got)
	}
}

func TestReconcileLogsAGateLapseThatCannotBeRecorded(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.gate = coldLapsed()
	h.db.setErr = errors.New("disk full")

	// Act
	h.keeper.reconcile(context.Background(), theWorkspace, "test")

	// Assert
	rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opProjection})
	if !ok || rec.Context["cause"] != "disk full" || rec.Context["source"] != "the standing cold gate" || rec.Context["workspace"] != string(theWorkspace) {
		t.Fatalf("error record = %+v, %v; want one naming the cause, the gate and the workspace", rec, ok)
	}
	if _, armed := h.keeper.deadlines[theWorkspace]; armed || h.publishes != 0 {
		t.Fatalf("armed %v with %d publishes, want nothing armed", armed, h.publishes)
	}
}

func TestRunStandsDownABackloggedWorkspaceWhoseSessionParkedAtItsGate(t *testing.T) {
	// Arrange
	h := newHarness(t, backlogged())
	h.serving = false
	h.gate = coldLapsed()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	done := make(chan error, 1)
	go func() { done <- h.keeper.Run(ctx) }()

	// Act: the gate's lapse is already due, so it is taken at once, with no
	// timer asked of the clock.
	h.keeper.ColdGateRaised(theWorkspace, true)

	// Assert
	if got := <-h.standDowns.stood; got != theWorkspace {
		t.Fatalf("stood down %q, want %q", got, theWorkspace)
	}
	cancel()
	if err := <-done; err != nil {
		t.Fatalf("Run = %v, want nil", err)
	}
}

func TestLapseDueKeepsAWorkspaceWithAMergeQueued(t *testing.T) {
	for _, mk := range []func() wsm.Workspace{backlogged, closed} {
		// Arrange
		rec := mk()
		rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
		h := newHarness(t, rec)
		h.db.queued = []ids.WorkspaceID{theWorkspace}
		h.keeper.deadlines[theWorkspace] = lapseAt
		h.clock.Set(lapseAt)

		// Act
		h.keeper.lapseDue(context.Background())

		// Assert
		if h.stoodDown() || h.publishes != 0 {
			t.Fatalf("%+v: stood down %v with %d publishes, want a queued workspace kept", rec, h.stoodDown(), h.publishes)
		}
		if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opLapse}); !ok {
			t.Fatal("no record says why the lapse was not taken")
		}
	}
}

func TestLapseDueLeavesASessionRunningWhenTheQueuesCannotBeRead(t *testing.T) {
	// Arrange
	rec := backlogged()
	rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
	h := newHarness(t, rec)
	h.db.queuesErr = errors.New("database is locked")
	h.keeper.deadlines[theWorkspace] = lapseAt
	h.clock.Set(lapseAt)

	// Act
	h.keeper.lapseDue(context.Background())

	// Assert
	r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opLapse})
	if cause, _ := r.Context["cause"].(string); !ok || !strings.Contains(cause, "database is locked") || h.stoodDown() {
		t.Fatalf("error record = %+v, %v; want the cause and no stand-down", r, ok)
	}
}

func TestMergeEnteredQueueArmsABackloggedWorkspacesBeat(t *testing.T) {
	// Arrange
	h := newHarness(t, beatable(backlogged(), 10*time.Minute))
	h.db.queued = []ids.WorkspaceID{theWorkspace}

	// Act
	h.keeper.MergeEnteredQueue(theWorkspace)
	h.applyQueued()

	// Assert
	if _, armed := h.keeper.beats[theWorkspace]; !armed {
		t.Fatal("entering a queue armed no beat")
	}
}

func TestApplyQueuedAppliesEveryQueuedEdgeInOrder(t *testing.T) {
	// Arrange: a close then a reopen, each queued as Run would take them.
	h := newHarness(t, visible())
	h.keeper.ClosureChanged(theWorkspace)
	h.keeper.SessionUp(theWorkspace)

	// Act
	h.applyQueued()

	// Assert
	if left := h.keeper.take(); len(left) != 0 {
		t.Fatalf("edges left queued = %+v, want none", left)
	}
	var edges []string
	for _, r := range h.log.Records() {
		if r.Operation == opDrive || r.Operation == opCadence {
			if why, ok := r.Context["edge"].(string); ok && (len(edges) == 0 || edges[len(edges)-1] != why) {
				edges = append(edges, why)
			}
		}
	}
	if !slices.Equal(edges, []string{"the workspace was closed or reopened", "a session came up"}) {
		t.Fatalf("edges applied = %v, want the close then the session, in order", edges)
	}
}

// EVERY WITHHELD STAND-DOWN THE KEEPER ASKS FOR NAMES ITS TRIGGER, so the
// drain's record says which one stood the session down.
func TestEveryWithheldStandDownTheKeeperAsksNamesItsTrigger(t *testing.T) {
	tests := []struct {
		name string
		rec  func() wsm.Workspace
		ask  func(h *harness)
		want drain.WithheldTrigger
	}{
		{name: "a backlogged workspace's cache lapse", rec: func() wsm.Workspace {
			rec := backlogged()
			rec.CacheLapse = &wsm.CacheLapse{LapsesAt: lapseAt}
			return rec
		}, ask: func(h *harness) {
			h.keeper.deadlines[theWorkspace] = lapseAt
			h.clock.Set(lapseAt)
			h.keeper.lapseDue(context.Background())
		}, want: drain.WithheldCacheLapse},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tt.rec())
			h.standDowns.triggers = make(chan drain.WithheldTrigger, 1)

			// Act
			tt.ask(h)

			// Assert
			select {
			case got := <-h.standDowns.triggers:
				if got != tt.want {
					t.Fatalf("trigger = %s, want %s", got, tt.want)
				}
			default:
				t.Fatalf("no stand-down was asked for, want one naming %s", tt.want)
			}
		})
	}
}

func TestALapseWaitsForAnAwaitedKeepalivesAnswer(t *testing.T) {
	// Arrange: the cache lapsed while the keep-alive sent a second ago is
	// awaited.
	rec := backlogged()
	rec.CacheLapse = &wsm.CacheLapse{LapsesAt: now.Add(-time.Second)}
	h := newHarness(t, rec)
	sent := now.Add(-time.Second)
	h.keeper.answering[theWorkspace] = sent
	h.keeper.answerBy[theWorkspace] = sent.Add(AnswerBound)

	// Act
	took := h.keeper.lapse(context.Background(), theWorkspace, now)

	// Assert
	if stood := h.stoodDown(); took || stood {
		t.Fatalf("lapse = %v, stood down = %v; want neither under an awaited keep-alive", took, stood)
	}
	if got := h.keeper.deadlines[theWorkspace]; !got.Equal(sent.Add(AnswerBound)) {
		t.Fatalf("lapse re-armed at %v, want the answer's bound %v", got, sent.Add(AnswerBound))
	}
	if !h.found(dlog.RecordQuery{Level: "info", Operation: opLapse,
		Message: "the workspace's cache lapsed while its keep-alive's answer is awaited; the stand-down waits for the answer"}) {
		t.Fatalf("records = %v, want the deferred lapse at info", h.log.Records())
	}
}

func TestALapseDeferredForAnAnswerStandsDownOnceTheWaitSettled(t *testing.T) {
	// Arrange: the deferred lapse is taken again after the wait settled.
	rec := backlogged()
	rec.CacheLapse = &wsm.CacheLapse{LapsesAt: now.Add(-time.Second)}
	h := newHarness(t, rec)
	sent := now.Add(-time.Second)
	h.keeper.answering[theWorkspace] = sent
	h.keeper.answerBy[theWorkspace] = sent.Add(AnswerBound)
	h.keeper.lapse(context.Background(), theWorkspace, now)
	delete(h.keeper.answering, theWorkspace)
	delete(h.keeper.answerBy, theWorkspace)

	// Act
	took := h.keeper.lapse(context.Background(), theWorkspace, now.Add(AnswerBound))

	// Assert
	if !took {
		t.Fatalf("lapse = false, want the lapse taken once no answer is awaited")
	}
	if got := <-h.standDowns.stood; got != theWorkspace {
		t.Fatalf("stood down %q, want %q", got, theWorkspace)
	}
}

// harnessGates is the ordinary lifecycle's gate raiser under test: it records
// the raise and answers what the harness scripts.
type harnessGates struct{ h *harness }

// RaiseProjectedGate implements ordinary.GateRaiser.
func (g harnessGates) RaiseProjectedGate(_ context.Context, life *ordinary.Lifecycle, _ *conversationv1.SessionCold) (bool, error) {
	g.h.raised = append(g.h.raised, life.Workspace())
	return g.h.raiseOutcome, g.h.raiseErr
}

// harnessRemote is the remote lifecycle's live session under test: it records
// every compaction and answers what the harness scripts.
type harnessRemote struct{ h *harness }

// KeepAlive implements remote.Session over the harness's shim.
func (s harnessRemote) KeepAlive(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	shim, ok := s.h.keeper.deps.Shim(ws)
	if !ok {
		return nil, ErrNoSession
	}
	return shim.Beat(ctx)
}

// CompactInSession implements remote.Session.
func (s harnessRemote) CompactInSession(_ context.Context, ws ids.WorkspaceID, _ *conversationv1.SessionCold) error {
	s.h.compacted = append(s.h.compacted, ws)
	return s.h.compactErr
}

// testRegistry is a lifecycle registry over DB whose lifecycles do nothing.
func testRegistry(db *fakeDB) *lifecycle.Registry {
	return lifecycle.NewRegistry(db,
		func(ws ids.WorkspaceID) *ordinary.Lifecycle { return ordinary.New(ws, noGates{}) },
		func(ws ids.WorkspaceID) *remote.Lifecycle { return remote.New(ws, noSession{}, dlog.NewTestLogger()) },
		dlog.NewTestLogger())
}

type noGates struct{}

func (noGates) RaiseProjectedGate(context.Context, *ordinary.Lifecycle, *conversationv1.SessionCold) (bool, error) {
	return false, nil
}

type noSession struct{}

func (noSession) KeepAlive(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	return nil, ErrNoSession
}

func (noSession) CompactInSession(context.Context, ids.WorkspaceID, *conversationv1.SessionCold) error {
	return nil
}
