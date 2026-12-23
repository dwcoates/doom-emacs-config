package drain

import (
	"context"
	"errors"
	"path/filepath"
	"slices"
	"sync"
	"testing"
	"time"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/tempdirs/tempdirstest"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/bringup"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycle"
	"zettel/daemon/internal/lifecycle/ordinary"
	"zettel/daemon/internal/lifecycle/remote"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// instant is the fixed instant every test's arithmetic starts from: no test in
// this package reads the wall clock.
var instant = time.Date(2026, 8, 29, 12, 0, 0, 0, time.UTC)

// fakeClock is a Clock the test drives: Now is whatever the test set, and After
// hands out ONE channel the test ticks, so a loop iteration advances exactly
// when the test says so and never on a sleep.
type fakeClock struct {
	mu   sync.Mutex
	now  time.Time
	tick chan time.Time
	// waits records every duration After was asked for, so a test can assert
	// the wait was sized to the deadline rather than to the sweep cadence.
	waits []time.Duration
	// asked announces every After call, so a test synchronizes on the loop
	// having reached its wait instead of polling for it.
	asked chan time.Duration
}

func newFakeClock(now time.Time) *fakeClock {
	return &fakeClock{now: now, tick: make(chan time.Time, 1), asked: make(chan time.Duration, 16)}
}

func (c *fakeClock) Now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.now
}

func (c *fakeClock) Set(now time.Time) {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.now = now
}

func (c *fakeClock) After(d time.Duration) <-chan time.Time {
	c.mu.Lock()
	c.waits = append(c.waits, d)
	ch := c.tick
	c.mu.Unlock()
	c.asked <- d
	return ch
}

// Waits returns every duration After was asked for.
func (c *fakeClock) Waits() []time.Duration {
	c.mu.Lock()
	defer c.mu.Unlock()
	out := make([]time.Duration, len(c.waits))
	copy(out, c.waits)
	return out
}

// Tick releases the one outstanding wait.
func (c *fakeClock) Tick() {
	c.mu.Lock()
	ch := c.tick
	c.mu.Unlock()
	ch <- c.Now()
}

// fakeAnnouncer captures the WatchDaemon pushes.
type fakeAnnouncer struct {
	mu        sync.Mutex
	scheduled []*zettelv1.DaemonDrainScheduled
	cancelled int
	shutdowns []*zettelv1.DaemonShutdownAnnounced
}

func (a *fakeAnnouncer) DrainScheduled(push *zettelv1.DaemonDrainScheduled) {
	a.mu.Lock()
	defer a.mu.Unlock()
	a.scheduled = append(a.scheduled, push)
}

func (a *fakeAnnouncer) DrainCancelled(*zettelv1.DaemonDrainCancelled) {
	a.mu.Lock()
	defer a.mu.Unlock()
	a.cancelled++
}

func (a *fakeAnnouncer) ShutdownAnnounced(push *zettelv1.DaemonShutdownAnnounced) {
	a.mu.Lock()
	defer a.mu.Unlock()
	a.shutdowns = append(a.shutdowns, push)
}

func (a *fakeAnnouncer) Scheduled() []*zettelv1.DaemonDrainScheduled {
	a.mu.Lock()
	defer a.mu.Unlock()
	return append([]*zettelv1.DaemonDrainScheduled(nil), a.scheduled...)
}

func (a *fakeAnnouncer) Cancelled() int {
	a.mu.Lock()
	defer a.mu.Unlock()
	return a.cancelled
}

func (a *fakeAnnouncer) Shutdowns() []*zettelv1.DaemonShutdownAnnounced {
	a.mu.Lock()
	defer a.mu.Unlock()
	return append([]*zettelv1.DaemonShutdownAnnounced(nil), a.shutdowns...)
}

// fakeReviving answers the prompt queue's revival state from a set the test
// controls.
type fakeReviving struct {
	mu       sync.Mutex
	reviving map[ids.WorkspaceID]bool
}

func newFakeReviving() *fakeReviving {
	return &fakeReviving{reviving: make(map[ids.WorkspaceID]bool)}
}

func (f *fakeReviving) Reviving(ws ids.WorkspaceID) bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.reviving[ws]
}

func (f *fakeReviving) Set(ws ids.WorkspaceID, reviving bool) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.reviving[ws] = reviving
}

// fakeFreeness answers freeness from a set the test controls, and lets a test
// release a pending AwaitFree through a channel rather than a sleep.
type fakeFreeness struct {
	mu      sync.Mutex
	free    map[ids.WorkspaceID]bool
	release map[ids.WorkspaceID]chan struct{}
	awaited []ids.WorkspaceID
	// calls announces every AwaitFree entry, so a test synchronizes on the
	// wait having STARTED rather than polling for it.
	calls chan ids.WorkspaceID
}

func newFakeFreeness() *fakeFreeness {
	return &fakeFreeness{
		free:    make(map[ids.WorkspaceID]bool),
		release: make(map[ids.WorkspaceID]chan struct{}),
		calls:   make(chan ids.WorkspaceID, 16),
	}
}

func (f *fakeFreeness) Free(ws ids.WorkspaceID) bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.free[ws]
}

func (f *fakeFreeness) SetFree(ws ids.WorkspaceID, free bool) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.free[ws] = free
}

// Gate installs a channel a pending AwaitFree for ws blocks on.
func (f *fakeFreeness) Gate(ws ids.WorkspaceID) chan struct{} {
	f.mu.Lock()
	defer f.mu.Unlock()
	gate := make(chan struct{})
	f.release[ws] = gate
	return gate
}

func (f *fakeFreeness) AwaitFree(ctx context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	f.awaited = append(f.awaited, ws)
	gate := f.release[ws]
	f.mu.Unlock()
	f.calls <- ws
	if gate == nil {
		return nil
	}
	select {
	case <-gate:
		return nil
	case <-ctx.Done():
		return ctx.Err()
	}
}

func (f *fakeFreeness) Awaited() []ids.WorkspaceID {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]ids.WorkspaceID(nil), f.awaited...)
}

// fakeStand is the shim contact the sweep makes.
type fakeStand struct {
	mu sync.Mutex
	// db is where a stand-down that leaves no shim records the park, as the
	// fleet's stop does (workspace/terminalrecord.go), with the detail the
	// sweep stated; nil records nothing.
	db wsm.DB
	// at stamps each recorded park.
	at func() time.Time
	// answer is the Hibernate answer per workspace; the zero value is success.
	answer map[ids.WorkspaceID]*shimv1.HibernateResponse
	// hibernateErr fails the directive itself.
	hibernateErr map[ids.WorkspaceID]error
	// killErr fails the stand-down.
	killErr map[ids.WorkspaceID]error
	// wedge, when set, is the shim that ACCEPTS a call and never answers: both
	// verbs block on their own context until the caller's bound ends it. It is
	// the shape the idle-sweep hang was found in.
	wedge bool
	// wedgeKill wedges only the stand-down.
	wedgeKill bool
	// wedgeKillOnWS wedges the stand-down of NAMED workspaces only.
	wedgeKillOnWS map[ids.WorkspaceID]bool
	// notServing names the workspaces this stand holds no addressable shim
	// starting names the workspaces whose start is under way.
	starting map[ids.WorkspaceID]bool
	// for. The zero value serves every workspace, so a test states the
	// absence rather than every presence.
	notServing map[ids.WorkspaceID]bool

	// onHibernate, when set, runs as each directive arrives: a test's way to
	// act at exactly that instant, never after a delay.
	onHibernate func()

	hibernated []ids.WorkspaceID
	killed     []killCall
	// kills announces every stand-down, so a test synchronizes on one having
	// happened rather than polling for it.
	kills chan killCall
}

type killCall struct {
	WS    ids.WorkspaceID
	Force bool
	// Budget is the deadline left on the call's context as it arrived, and
	// Bounded whether it carried one at all: how a test pins that the
	// stand-down was BOUNDED without timing the whole call on a wall clock.
	Budget  time.Duration
	Bounded bool
	// Life is the stand-down reason the context carried (shimlife).
	Life shimlife.StandDownReason
}

func newFakeStand() *fakeStand {
	return &fakeStand{
		answer:        make(map[ids.WorkspaceID]*shimv1.HibernateResponse),
		hibernateErr:  make(map[ids.WorkspaceID]error),
		killErr:       make(map[ids.WorkspaceID]error),
		wedgeKillOnWS: make(map[ids.WorkspaceID]bool),
		notServing:    make(map[ids.WorkspaceID]bool),
		starting:      make(map[ids.WorkspaceID]bool),
		kills:         make(chan killCall, 16),
	}
}

func (s *fakeStand) StartUnderWay(ws ids.WorkspaceID) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.starting[ws]
}

// startUnderWay marks a start of ws as under way.
func (s *fakeStand) startUnderWay(ws ids.WorkspaceID) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.starting[ws] = true
}

func (s *fakeStand) Serving(ws ids.WorkspaceID) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	return !s.notServing[ws]
}

// standDown makes the stand hold no addressable shim for one workspace, the
// way the fleet answers a session it never installed or has already torn down.
func (s *fakeStand) standDown(ws ids.WorkspaceID) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.notServing[ws] = true
}

func (s *fakeStand) Hibernate(ctx context.Context, ws ids.WorkspaceID) (*shimv1.HibernateResponse, error) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.hibernated = append(s.hibernated, ws)
	if s.onHibernate != nil {
		s.onHibernate()
	}
	if s.wedge {
		<-ctx.Done()
		return nil, ctx.Err()
	}
	if err := s.hibernateErr[ws]; err != nil {
		return nil, err
	}
	if answer := s.answer[ws]; answer != nil {
		return answer, nil
	}
	return &shimv1.HibernateResponse{
		Result: &shimv1.HibernateResponse_Success{Success: &shimv1.HibernateSuccess{}},
	}, nil
}

func (s *fakeStand) KillSession(ctx context.Context, ws ids.WorkspaceID, force bool) error {
	s.mu.Lock()
	defer s.mu.Unlock()
	call := killCall{WS: ws, Force: force}
	call.Life, _ = shimlife.StandDownOf(ctx)
	if deadline, ok := ctx.Deadline(); ok {
		call.Budget, call.Bounded = time.Until(deadline), true
	}
	s.killed = append(s.killed, call)
	err := s.killErr[ws]
	s.kills <- call
	// A DEAD CONTEXT IS ANSWERED, NOT IGNORED. The real stand is a Connect
	// round trip: handed a context that is already done it never reaches the
	// shim. A fake that stood a session down on an expired budget anyway would
	// hide exactly the defect the bound-derivation tests are about.
	if cerr := ctx.Err(); cerr != nil {
		return cerr
	}
	if s.wedge || s.wedgeKill || s.wedgeKillOnWS[ws] {
		<-ctx.Done()
		return ctx.Err()
	}
	if s.db != nil && (err == nil || errors.Is(err, shimclient.ErrSIGKILLed)) {
		detail, _ := shimlife.StandDownDetailOf(ctx)
		if werr := s.db.ParkSession(context.WithoutCancel(ctx), ws, detail, s.at()); werr != nil {
			return werr
		}
	}
	return err
}

// wedgeKillOn wedges ONE workspace's stand-down, leaving its siblings
// answering. It is how a test states "this shim will not go" without also
// saying it of the workspaces the pass must still reach.
func (s *fakeStand) wedgeKillOn(ws ids.WorkspaceID) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.wedgeKillOnWS[ws] = true
}

// wedgeKillOnly leaves the directive answering and wedges only the
// stand-down, which is the half the idle-sweep hang was observed in.
func (s *fakeStand) wedgeKillOnly() {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.wedgeKill = true
}

// failKill makes one workspace's stand-down refuse.
func (s *fakeStand) failKill(ws ids.WorkspaceID, err error) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.killErr[ws] = err
}

func (s *fakeStand) Killed() []killCall {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]killCall(nil), s.killed...)
}

// fakeSpawns is the shim supervisor's spawn sweep. It records every call and
// can be made to refuse, which is how the "a spawn whose kill fails is
// reported" case is arranged.
type fakeSpawns struct {
	mu      sync.Mutex
	reasons []string
	// bounds records the deadline left on each call's context, so a test can
	// assert the sweep was given a bound at all rather than the caller's own.
	bounds []time.Duration
	err    error
	// wedge, when set, is the supervisor that accepts the sweep and never
	// answers until the caller's bound ends it.
	wedge bool
	// calls announces every sweep, so a test synchronizes on one having
	// happened rather than polling for it.
	calls chan string
	// witness reads how many registered sessions had been stood down at the
	// moment the sweep was asked for, which is how ORDER is asserted without a
	// clock.
	witness func() int
	// seen records that witness, once per call.
	seen []int
	// latched is the supervisor's stand-down latch, and latchedAt reads how
	// many registered sessions had been stood down when it went up -- which
	// is how the ORDER of the latch against the walk is asserted without a
	// clock.
	latched   bool
	latchedAt int
}

// fakeMerges is the merge orchestrator's drain. It records each drain and how
// many registered sessions had been stood down when it was asked for, which is
// how its ORDER against the session walk is asserted without a clock.
type fakeMerges struct {
	mu      sync.Mutex
	witness func() int
	seen    []int
	// cancelled records whether each drain's context was already done, so a
	// test can assert the drain was detached from its caller's deadline.
	cancelled []bool
}

// Drain implements MergeSuspension.
func (m *fakeMerges) Drain(ctx context.Context) {
	at := 0
	if m.witness != nil {
		at = m.witness()
	}
	m.mu.Lock()
	defer m.mu.Unlock()
	m.seen = append(m.seen, at)
	m.cancelled = append(m.cancelled, ctx.Err() != nil)
}

// Seen answers the witness reading of every drain, in order.
func (m *fakeMerges) Seen() []int {
	m.mu.Lock()
	defer m.mu.Unlock()
	return append([]int(nil), m.seen...)
}

// Cancelled answers whether each drain's context was already done.
func (m *fakeMerges) Cancelled() []bool {
	m.mu.Lock()
	defer m.mu.Unlock()
	return append([]bool(nil), m.cancelled...)
}

func newFakeSpawns() *fakeSpawns {
	return &fakeSpawns{calls: make(chan string, 16)}
}

// LatchedAt reads how many registered sessions had been stood down when the
// stand-down latched.
func (s *fakeSpawns) LatchedAt() int {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.latchedAt
}

// BeginStandDown latches the fake supervisor's stand-down, recording how far
// the caller's session walk had got when it did.
func (s *fakeSpawns) BeginStandDown() bool {
	s.mu.Lock()
	witness := s.witness
	already := s.latched
	s.latched = true
	s.mu.Unlock()
	if already {
		return false
	}
	at := 0
	if witness != nil {
		at = witness()
	}
	s.mu.Lock()
	s.latchedAt = at
	s.mu.Unlock()
	return true
}

// SpawnedFor answers the supervisor's live spawn registry. This fake holds no
// clients of its own, so it owns no spawn for any workspace.
func (s *fakeSpawns) SpawnedFor(ids.WorkspaceID) (int, bool) { return 0, false }

// StandingDown answers the fake supervisor's latch.
func (s *fakeSpawns) StandingDown() bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.latched
}

func (s *fakeSpawns) StandDownEverySpawn(ctx context.Context, reason string) error {
	s.mu.Lock()
	s.reasons = append(s.reasons, reason)
	if deadline, ok := ctx.Deadline(); ok {
		s.bounds = append(s.bounds, time.Until(deadline))
	}
	err := s.err
	wedge := s.wedge
	witness := s.witness
	s.mu.Unlock()
	if witness != nil {
		s.mu.Lock()
		s.seen = append(s.seen, witness())
		s.mu.Unlock()
	}
	s.calls <- reason
	if wedge {
		<-ctx.Done()
		return ctx.Err()
	}
	return err
}

// Reasons returns every reason the sweep was called with.
func (s *fakeSpawns) Reasons() []string {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]string(nil), s.reasons...)
}

// Bounds returns the remaining budget observed on each call's context.
func (s *fakeSpawns) Bounds() []time.Duration {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]time.Duration(nil), s.bounds...)
}

// Seen returns, per call, how many registered stand-downs had already
// happened when the sweep ran.
func (s *fakeSpawns) Seen() []int {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]int(nil), s.seen...)
}

// fail makes the sweep report a failure.
func (s *fakeSpawns) fail(err error) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.err = err
}

// fakeRemoteGate is the remote-control gate workspace.Fleet keeps: one real
// mutex per workspace, which a test may take itself to stand for a change of
// the mode under way.
type fakeRemoteGate struct {
	mu    sync.Mutex
	gates map[ids.WorkspaceID]*sync.Mutex
	// held counts the stand-downs that took a workspace's gate.
	held map[ids.WorkspaceID]int
	// asking, when made, is told each workspace whose gate a stand-down asks
	// for, before it waits for it.
	asking chan ids.WorkspaceID
}

// gate answers WS's mutex, minting it on first use.
func (g *fakeRemoteGate) gate(ws ids.WorkspaceID) *sync.Mutex {
	g.mu.Lock()
	defer g.mu.Unlock()
	if g.gates == nil {
		g.gates = map[ids.WorkspaceID]*sync.Mutex{}
	}
	gate, ok := g.gates[ws]
	if !ok {
		gate = &sync.Mutex{}
		g.gates[ws] = gate
	}
	return gate
}

// hold answers Deps.HoldRemoteControl.
func (g *fakeRemoteGate) hold(ws ids.WorkspaceID) func() {
	g.mu.Lock()
	asking := g.asking
	g.mu.Unlock()
	if asking != nil {
		asking <- ws
	}
	gate := g.gate(ws)
	gate.Lock()
	g.mu.Lock()
	if g.held == nil {
		g.held = map[ids.WorkspaceID]int{}
	}
	g.held[ws]++
	g.mu.Unlock()
	return gate.Unlock
}

// heldCount answers how many stand-downs took WS's gate.
func (g *fakeRemoteGate) heldCount(ws ids.WorkspaceID) int {
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.held[ws]
}

// harness is one controller under test with every fake reachable.
type harness struct {
	// elders is the elders-gone answer, closed from the start: a test in which
	// an older daemon still serves replaces it with an open one.
	elders    chan struct{}
	c         *controller
	db        wsm.DB
	clock     *fakeClock
	announcer *fakeAnnouncer
	freeness  *fakeFreeness
	reviving  *fakeReviving
	// delivering answers Deps.Delivering: nil answers false.
	delivering func(ws ids.WorkspaceID) bool
	// bouncing answers Deps.Bouncing: nil answers false.
	bouncing func(ws ids.WorkspaceID) bool
	stand    *fakeStand
	// remote is the remote-control gate Deps.HoldRemoteControl takes.
	remote *fakeRemoteGate
	spawns *fakeSpawns
	merges *fakeMerges
	// visibility overrides liveStanding's derived visibility, by workspace.
	visibility map[ids.WorkspaceID]wsm.Visibility
	t          *testing.T
	log        *dlog.TestSurfaces
	exits      chan struct{}
}

// newHarness builds a controller over a real (in-memory) WSM store —
// the state client is the one collaborator worth exercising for real, because
// the lease and the schedule row are what the drain's behavior is made of.
// fire claims the schedule's one fire, as Run does, and runs it.
func (h *harness) fire(ctx context.Context, s wsm.DrainSchedule) error {
	f := h.c.claimFire(ctx)
	if f == nil {
		return errors.New("the schedule's fire was not claimed")
	}
	return h.c.fire(f, s)
}

func newHarness(t *testing.T, adjust ...func(*Deps)) *harness {
	t.Helper()
	t.Setenv(IdleCutoffEnv, "")
	log := dlog.NewTestSurfaces()
	db, err := wsm.OpenInMemory(context.Background(), wsm.WithLogger(log.Global()), wsm.WithTemporaryGuard(tempdirstest.Guard(t)))
	if err != nil {
		t.Fatalf("wsm.OpenInMemory: %v", err)
	}
	t.Cleanup(func() { db.Close() })

	h := &harness{
		db:        db,
		clock:     newFakeClock(instant),
		announcer: &fakeAnnouncer{},
		freeness:  newFakeFreeness(),
		reviving:  newFakeReviving(),
		stand:     newFakeStand(),
		remote:    &fakeRemoteGate{},
		spawns:    newFakeSpawns(),
		merges:    &fakeMerges{},
		t:         t,
		log:       log,
		exits:     make(chan struct{}, 4),
		elders:    make(chan struct{}),
	}
	close(h.elders)
	h.stand.db, h.stand.at = db, h.clock.Now
	deps := Deps{
		DB:            withoutBuiltInLeads{db},
		IdleCutoff:    time.Hour,
		SweepEvery:    5 * time.Minute,
		RefusalWindow: time.Minute,
		Stand:         h.stand,
		Spawns:        h.spawns,
		Merges:        h.merges,
		Freeness:      h.freeness,
		Standing:      h.liveStanding,
		Reviving:      h.reviving.Reviving,
		Delivering: func(ws ids.WorkspaceID) bool {
			if h.delivering == nil {
				return false
			}
			return h.delivering(ws)
		},
		Bouncing: func(ws ids.WorkspaceID) bool {
			if h.bouncing == nil {
				return false
			}
			return h.bouncing(ws)
		},
		HoldRemoteControl: h.remote.hold,
		Announcer:         h.announcer,
		Exit:              func(context.Context) error { h.exits <- struct{}{}; return nil },
		EldersGone:        func() <-chan struct{} { return h.elders },
		// A WITHHELD STAND-DOWN RUNS IN LINE in tests, so its outcome is
		// settled when the call returns; a test that needs it parked
		// overrides this.
		Detach:     func(_ ids.WorkspaceID, run func(context.Context)) { run(context.Background()) },
		Lifecycles: testLifecycles(db, log.Global()),
		Clock:      h.clock,
		Log:        log,
	}
	h.spawns.witness = func() int { return len(h.stand.Killed()) }
	h.merges.witness = func() int { return len(h.stand.Killed()) }
	for _, a := range adjust {
		a(&deps)
	}
	controllerAny, err := New(deps)
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	c, ok := controllerAny.(*controller)
	if !ok {
		t.Fatalf("New returned %T, want *controller", controllerAny)
	}
	h.c = c
	return h
}

// liveStanding answers WS's visibility and fold as the roster would derive
// them for an idle row: the fold is the stored arrangement's, read from the
// harness's own store and never through Deps.DB, so a test can tell a read
// the controller made; the selection is selected, an open row no fold covers
// is visible, and every other is not (wsm.Visibilities over the record and
// its section's folds). A test that needs another visibility sets
// h.visibility.
func (h *harness) liveStanding(ws ids.WorkspaceID) (wsm.Visibility, *sidebar.Fold) {
	h.t.Helper()
	ctx := context.Background()
	record, err := h.db.Workspace(ctx, ws)
	if err != nil {
		h.t.Fatalf("Workspace: %v", err)
	}
	folded, err := bringup.Folds(ctx, h.db, dlog.NewTestLogger())
	if err != nil {
		h.t.Fatalf("Folds: %v", err)
	}
	fold, covered := folded[ws]
	var folds *sidebar.Fold
	if covered {
		folds = &fold
	}
	if v, set := h.visibility[ws]; set {
		return v, folds
	}
	return wsm.Visibilities([]wsm.VisibilityInput{{
		ID:       ws,
		Open:     !record.Finished && !record.Backlogged && !record.IsThread(),
		Covered:  covered,
		Selected: record.Current,
	}})[ws], folds
}

// workspace registers one workspace with a live session whose workspace last worked at workedAt,
// on its own repository's main checkout.
//
// IT IS A REPOSITORY'S MAIN WORKTREE, whose remote control is on by default
// (wsm.RemoteControl), so the mode is RECORDED OFF: every stand-down test
// stands for an ordinary workspace, and a test about the default arranges a
// main worktree that keeps it (mainWorktree). A repository's lead is never
// backlogged or closed, so a test that hides or closes its workspace, or
// files it in a subsection, needs one that is not the lead (sectionable).
func (h *harness) workspace(t *testing.T, workedAt time.Time) ids.WorkspaceID {
	t.Helper()
	ws := h.mainWorktree(t, workedAt)
	if _, err := h.db.SetRemoteControlMode(context.Background(), ws, wsm.RemoteControlOff); err != nil {
		t.Fatalf("SetRemoteControlMode: %v", err)
	}
	return ws
}

// sectionable is workspace on a LINKED worktree of a repository whose main
// checkout is registered first and stays open, as a repository's lead always
// is: a workspace that can be hidden, closed or filed in a subsection.
func (h *harness) sectionable(t *testing.T, workedAt time.Time) ids.WorkspaceID {
	t.Helper()
	ws := h.linkedWorkspace(t, workedAt)
	if _, err := h.db.SetRemoteControlMode(context.Background(), ws, wsm.RemoteControlOff); err != nil {
		t.Fatalf("SetRemoteControlMode: %v", err)
	}
	return ws
}

// mainWorktree registers a repository's main worktree workspace with a live
// session whose workspace last worked at workedAt, its remote control left at the default: on.
func (h *harness) mainWorktree(t *testing.T, workedAt time.Time) ids.WorkspaceID {
	t.Helper()
	dir := t.TempDir()
	return h.sessioned(t, dir, dir, workedAt)
}

// linkedWorkspace registers one workspace with a live session engaged at
// workedAt on a LINKED worktree of a repository whose main checkout it
// registers first, session-less: the shape of every created workspace, and
// the only one a one-shot can be (wsm.ErrMainWorkspaceOneShot).
func (h *harness) linkedWorkspace(t *testing.T, workedAt time.Time) ids.WorkspaceID {
	t.Helper()
	main := h.bare(t)
	record, err := h.db.Workspace(context.Background(), main)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	return h.sessioned(t, t.TempDir(), record.Dir, workedAt)
}

// sessioned registers the workspace at dir, in the repository whose main
// checkout is repoDir, with a live session whose workspace last worked at workedAt.
func (h *harness) sessioned(t *testing.T, dir, repoDir string, workedAt time.Time) ids.WorkspaceID {
	t.Helper()
	ws, _, err := h.db.RegisterWorkspace(context.Background(), dir, wsm.RegisterFacts{
		Name: filepath.Base(dir), Branch: "feature", ParentBranch: "master", RepoDir: repoDir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	pid := 4242
	if err := h.db.PutSession(context.Background(), wsm.Session{
		Workspace: ws.ID, HostSessionID: "host-" + string(ws.ID),
		VendorSessionID: "vendor-" + string(ws.ID), ConfigDir: dir,
		Model: "opus", PermissionMode: "default", StartedAt: instant,
		ShimPID: &pid,
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	if err := h.db.RecordWork(context.Background(), ws.ID, workedAt, wsm.WorkEnded); err != nil {
		t.Fatalf("RecordWork: %v", err)
	}
	h.freeness.SetFree(ws.ID, true)
	return ws.ID
}

// turnClosed records one real turn of WS, closed at ENDED, and the work its
// end recorded (the session watcher's free edge, through the cache keeper):
// the idle clock a stand-down reads (wsm.Workspace.WorkedSince).
func (h *harness) turnClosed(t *testing.T, ws ids.WorkspaceID, ended time.Time) {
	t.Helper()
	h.turnCut(t, ws, ended, wsm.CloseCompleted)
	if err := h.db.RecordWork(context.Background(), ws, ended, wsm.WorkEnded); err != nil {
		t.Fatalf("RecordWork: %v", err)
	}
}

// restarted records a bring-up of WS's session at AT, as every start does
// (workspace.Fleet.recordFacts): the session row rewritten, no work recorded.
func (h *harness) restarted(t *testing.T, ws ids.WorkspaceID, at time.Time) {
	t.Helper()
	session, found, err := h.db.Session(context.Background(), ws)
	if err != nil || !found {
		t.Fatalf("Session = %v, %v; want the workspace's session", found, err)
	}
	session.StartedAt = at
	if err := h.db.PutSession(context.Background(), session); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
}

// turnCut records one turn of WS closed at ENDED as HOW, with no work
// recorded: a turn a bounce orphaned (wsm.Store.CloseOrphans) closes so.
func (h *harness) turnCut(t *testing.T, ws ids.WorkspaceID, ended time.Time, how wsm.TurnClose) {
	t.Helper()
	turn := wsm.NewTurnID()
	if err := h.db.PutTurn(context.Background(), wsm.Turn{ID: turn, Workspace: ws, Text: "go on", Origin: "webapp", StartedAt: ended.Add(-time.Second)}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}
	if err := h.db.CloseTurn(context.Background(), turn, ended, how); err != nil {
		t.Fatalf("CloseTurn: %v", err)
	}
}

// subsectionLead makes a subsection of a repository whose main checkout it
// registers first, and answers its lead, session-less as the store files it.
func (h *harness) subsectionLead(t *testing.T) ids.WorkspaceID {
	t.Helper()
	main, err := h.db.Workspace(context.Background(), h.bare(t))
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	sub, err := h.db.CreateSubsection(context.Background(), main.Repo, "later")
	if err != nil {
		t.Fatalf("CreateSubsection: %v", err)
	}
	lead := ids.WorkspaceID(sub.ID)
	h.freeness.SetFree(lead, true)
	return lead
}

// bare registers one workspace with no session at all.
func (h *harness) bare(t *testing.T) ids.WorkspaceID {
	t.Helper()
	dir := t.TempDir()
	ws, _, err := h.db.RegisterWorkspace(context.Background(), dir, wsm.RegisterFacts{
		Name: filepath.Base(dir), Branch: "feature", ParentBranch: "master", RepoDir: dir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	h.freeness.SetFree(ws.ID, true)
	return ws.ID
}

// bareLinked registers a session-less workspace on a LINKED worktree of a
// repository whose main checkout is registered first: a workspace a test may
// back-log or close, which a repository's lead never may be.
func (h *harness) bareLinked(t *testing.T) ids.WorkspaceID {
	t.Helper()
	main := h.bare(t)
	record, err := h.db.Workspace(context.Background(), main)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	dir := t.TempDir()
	ws, _, err := h.db.RegisterWorkspace(context.Background(), dir, wsm.RegisterFacts{
		Name: filepath.Base(dir), Branch: "feature", ParentBranch: "master", RepoDir: record.Dir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	h.freeness.SetFree(ws.ID, true)
	return ws.ID
}

// deployReason is the typed reason every scheduling test uses.
func deployReason(t *testing.T) string {
	t.Helper()
	encoded, err := EncodeReason(&zettelv1.DrainReason{
		Kind: &zettelv1.DrainReason_Deploy{Deploy: &zettelv1.DrainReasonDeploy{}},
	})
	if err != nil {
		t.Fatalf("EncodeReason: %v", err)
	}
	return encoded
}

// records returns every captured record whose operation matches.
func records(log *dlog.TestSurfaces, operation string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: operation})
}

// errFake is the failure the fakes return when a test asks one to fail.
var errFake = errors.New("the fake refused")

// warnRecords narrows captured records to the WARN ones, in order.
func warnRecords(in []dlog.Record) []dlog.Record {
	var out []dlog.Record
	for _, rec := range in {
		if rec.Level == "warn" {
			out = append(out, rec)
		}
	}
	return out
}

// waitForWait blocks until the drain loop has reached its next wait, which is
// how a test knows one iteration finished without polling or sleeping.
func waitForWait(t *testing.T, h *harness) time.Duration {
	t.Helper()
	select {
	case d := <-h.clock.asked:
		return d
	case <-time.After(5 * time.Second):
		t.Fatalf("the drain loop never reached a wait")
		return 0
	}
}

// waitForHibernation blocks until one workspace has been stood down.
func waitForHibernation(t *testing.T, h *harness, ws ids.WorkspaceID) {
	t.Helper()
	for {
		select {
		case call := <-h.stand.kills:
			if call.WS == ws {
				return
			}
		case <-time.After(5 * time.Second):
			t.Fatalf("workspace %s was never stood down", ws)
			return
		}
	}
}

// noGates is the gate raiser of a test's ordinary lifecycles: the drain never
// raises a gate, so a call is a bug in the test.
type noGates struct{}

// RaiseProjectedGate implements ordinary.GateRaiser.
func (noGates) RaiseProjectedGate(context.Context, *ordinary.Lifecycle, *conversationv1.SessionCold) (bool, error) {
	panic("drain: a test's lifecycle raised a cold gate")
}

// noSession is the live session of a test's remote lifecycles: the drain never
// reaches one, so a call is a bug in the test.
type noSession struct{}

// KeepAlive implements remote.Session.
func (noSession) KeepAlive(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	panic("drain: a test's remote lifecycle sent a keep-alive")
}

// testLifecycles is the lifecycle registry over DB, the real in-memory store.
func testLifecycles(db wsm.DB, log dlog.Logger) *lifecycle.Registry {
	return lifecycle.NewRegistry(db,
		func(ws ids.WorkspaceID) *ordinary.Lifecycle { return ordinary.New(ws, noGates{}) },
		func(ws ids.WorkspaceID) *remote.Lifecycle { return remote.New(ws, noSession{}, log) },
		log)
}

// withoutBuiltInLeads is the state client the controller under test reads,
// whose workspace listing leaves out each repository's merge queue and
// one-shots leads: registering a repository files both beside its workspaces,
// and these tests count the workspaces they registered, each with its session.
// The controller treats such a lead as it treats any listed workspace; it is
// the tests' counts that it would shift. A subsection's lead, which a test
// makes on purpose, stays listed.
type withoutBuiltInLeads struct{ wsm.DB }

func (d withoutBuiltInLeads) ListWorkspaces(ctx context.Context) ([]wsm.Workspace, error) {
	all, err := d.DB.ListWorkspaces(ctx)
	if err != nil {
		return nil, err
	}
	return slices.DeleteFunc(all, func(ws wsm.Workspace) bool {
		return ws.Leads == wsm.SpaceMergeQueue || ws.Leads == wsm.SpaceOneShots
	}), nil
}
