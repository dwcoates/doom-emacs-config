package handover

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"sync"
	"testing"
	"time"
	"zettel/daemon/internal/tempdirs/tempdirstest"

	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/publish"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/vocab"
	"zettel/daemon/internal/wsm"
)

// fakeQueue records the lease re-evaluations the intake asked for.
type fakeQueue struct {
	promptqueue.Queue
	mu       sync.Mutex
	notified []ids.WorkspaceID
}

func (q *fakeQueue) OnLeaseChanged(ws ids.WorkspaceID) {
	q.mu.Lock()
	defer q.mu.Unlock()
	q.notified = append(q.notified, ws)
}

func (q *fakeQueue) calls() []ids.WorkspaceID {
	q.mu.Lock()
	defer q.mu.Unlock()
	return append([]ids.WorkspaceID(nil), q.notified...)
}

// newIntake arranges an intake over a real state client with one registered
// workspace: the lease row is what the behavior is made of.
func newIntake(t *testing.T) (*Intake, *fakeQueue, wsm.DB, ids.WorkspaceID) {
	t.Helper()
	intake, queue, db, ws, _ := newIntakeLogged(t)
	return intake, queue, db, ws
}

// newIntakeLogged is newIntake with the logger its records land on.
func newIntakeLogged(t *testing.T) (*Intake, *fakeQueue, wsm.DB, ids.WorkspaceID, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestSurfaces()
	db, err := wsm.OpenInMemory(context.Background(), wsm.WithLogger(log.Global()), wsm.WithTemporaryGuard(tempdirstest.Guard(t)))
	if err != nil {
		t.Fatalf("wsm.OpenInMemory: %v", err)
	}
	t.Cleanup(func() { db.Close() })
	dir := t.TempDir()
	ws, _, err := db.RegisterWorkspace(context.Background(), dir, wsm.RegisterFacts{
		Name: filepath.Base(dir), Branch: "feature", ParentBranch: "master", RepoDir: dir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	queue := &fakeQueue{}
	intake, err := NewIntake(db, queue, log.Global())
	if err != nil {
		t.Fatalf("NewIntake: %v", err)
	}
	return intake, queue, db, ws.ID, log.Global().(*dlog.TestLogger)
}

// TestQuiesceTakesTheHold covers the outgoing half: from the transfer notice
// on, every arrival is held rather than served.
func TestQuiesceTakesTheHold(t *testing.T) {
	// Arrange
	intake, _, db, ws := newIntake(t)

	// Act
	if _, err := intake.Quiesce(context.Background(), ws); err != nil {
		t.Fatalf("Quiesce: %v", err)
	}

	// Assert
	lease, held, err := db.Lease(context.Background(), ws)
	if err != nil {
		t.Fatalf("Lease: %v", err)
	}
	if !held || lease.Policy != wsm.PolicyHold {
		t.Fatalf("lease = %+v, held %v, want a hold policy lease", lease, held)
	}
}

// TestQuiesceTellsTheQueue covers the step the hold row alone does not
// accomplish: standing submissions are only re-evaluated when the queue is
// told.
func TestQuiesceTellsTheQueue(t *testing.T) {
	// Arrange
	intake, queue, _, ws := newIntake(t)

	// Act
	if _, err := intake.Quiesce(context.Background(), ws); err != nil {
		t.Fatalf("Quiesce: %v", err)
	}

	// Assert
	if got := queue.calls(); len(got) != 1 || got[0] != ws {
		t.Fatalf("the queue was told %v, want exactly one re-evaluation of %q", got, ws)
	}
}

// TestQuiesceOnAnAlreadyHeldWorkspaceSucceeds covers the state the caller
// asked for already holding: a merge that got there first holds the intake for
// its own reason, and that is quiet enough.
func TestQuiesceOnAnAlreadyHeldWorkspaceSucceeds(t *testing.T) {
	// Arrange
	intake, _, db, ws := newIntake(t)
	if _, err := db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyRefuse); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act
	_, err := intake.Quiesce(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Quiesce over an existing lease = %v, want success", err)
	}
}

func TestQuiesceAnswersTheLeaseItTook(t *testing.T) {
	// Arrange
	intake, _, db, ws := newIntake(t)

	// Act
	taken, err := intake.Quiesce(context.Background(), ws)

	// Assert
	if err != nil {
		t.Fatalf("Quiesce: %v", err)
	}
	lease, held, err := db.Lease(context.Background(), ws)
	if err != nil || !held || lease.ID != taken {
		t.Fatalf("Quiesce answered %q, want the held lease %+v (held %v, %v)", taken, lease, held, err)
	}
}

// TestQuiesceOverAnotherHoldersLeaseAnswersNoLease pins that the caller is
// never handed another holder's lease to release.
func TestQuiesceOverAnotherHoldersLeaseAnswersNoLease(t *testing.T) {
	// Arrange
	intake, _, db, ws := newIntake(t)
	if _, err := db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyRefuse); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act
	taken, err := intake.Quiesce(context.Background(), ws)

	// Assert
	if err != nil || taken != "" {
		t.Fatalf("Quiesce = (%q, %v), want no lease of its own", taken, err)
	}
}

// TestQuiesceOverAMergesHoldSucceeds covers the production case: a waiting
// merge holds the intake under the hold policy, and the handover finds it
// quiet, tells the queue, and leaves the merge's lease standing.
func TestQuiesceOverAMergesHoldSucceeds(t *testing.T) {
	// Arrange
	intake, queue, db, ws := newIntake(t)
	merge, err := db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyHold)
	if err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act
	taken, err := intake.Quiesce(context.Background(), ws)

	// Assert
	if err != nil || taken != "" {
		t.Fatalf("Quiesce = (%q, %v), want success with no lease of its own", taken, err)
	}
	if got := queue.calls(); len(got) != 1 || got[0] != ws {
		t.Fatalf("the queue was told %v, want exactly one re-evaluation of %q", got, ws)
	}
	lease, held, err := db.Lease(context.Background(), ws)
	if err != nil || !held || lease.ID != merge.ID || lease.Holder != wsm.HolderMerge || lease.Policy != wsm.PolicyHold {
		t.Fatalf("lease = %+v (held %v, %v), want the merge's lease %+v untouched", lease, held, err, merge)
	}
}

// raceDB is a state client whose lease read must never be consulted by the
// quiesce and whose acquire answers acquireErr: a held answer stands for a
// merge that took the lease the moment before.
type raceDB struct {
	wsm.DB
	t          *testing.T
	acquireErr error
}

func (d *raceDB) Lease(context.Context, ids.WorkspaceID) (wsm.Lease, bool, error) {
	d.t.Fatalf("Quiesce read the lease before acquiring it: a holder can take it between the two steps")
	return wsm.Lease{}, false, nil
}

func (d *raceDB) AcquireLease(context.Context, ids.WorkspaceID, wsm.LeaseHolder, wsm.LeasePolicy) (wsm.Lease, error) {
	return wsm.Lease{}, d.acquireErr
}

// newRaceIntake arranges an intake over a raceDB wrapping a real state client.
func newRaceIntake(t *testing.T, acquireErr error) (*Intake, *fakeQueue, ids.WorkspaceID, *dlog.TestLogger) {
	t.Helper()
	_, _, db, ws, log := newIntakeLogged(t)
	queue := &fakeQueue{}
	intake, err := NewIntake(&raceDB{DB: db, t: t, acquireErr: acquireErr}, queue, log)
	if err != nil {
		t.Fatalf("NewIntake: %v", err)
	}
	return intake, queue, ws, log
}

// TestQuiesceSeesAHeldLeaseThroughTheAcquire pins that the race is gone by
// construction: the lease is never read first, and the acquire's own
// already-held refusal is the success it reports (2026-11-30 17:59Z: a merge
// took the lease between the read and the acquire and failed the transfer).
func TestQuiesceSeesAHeldLeaseThroughTheAcquire(t *testing.T) {
	// Arrange
	intake, queue, ws, log := newRaceIntake(t, &wsm.LeaseHeldError{
		Lease: "merge-lease", Holder: wsm.HolderMerge, Policy: wsm.PolicyHold,
	})

	// Act
	taken, err := intake.Quiesce(context.Background(), ws)

	// Assert
	if err != nil || taken != "" {
		t.Fatalf("Quiesce = (%q, %v), want success with no lease of its own", taken, err)
	}
	if got := queue.calls(); len(got) != 1 || got[0] != ws {
		t.Fatalf("the queue was told %v, want exactly one re-evaluation of %q", got, ws)
	}
	got, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "debug", Operation: opQuiesce})
	if !ok || got.Context["holder"] != wsm.HolderMerge.String() || got.Context["lease"] != "merge-lease" || got.Context["policy"] != wsm.PolicyHold.String() {
		t.Fatalf("records = %v, want a debug record naming the merge's holder, lease and policy", log.Records())
	}
}

// TestQuiesceFailsOnAnAcquireErrorOtherThanHeld pins that only the held
// refusal is success: any other acquire failure fails the quiesce loudly.
func TestQuiesceFailsOnAnAcquireErrorOtherThanHeld(t *testing.T) {
	// Arrange
	cause := errors.New("the store is gone")
	intake, queue, ws, log := newRaceIntake(t, cause)

	// Act
	taken, err := intake.Quiesce(context.Background(), ws)

	// Assert
	if !errors.Is(err, cause) || taken != "" {
		t.Fatalf("Quiesce = (%q, %v), want the acquire's error", taken, err)
	}
	if want := fmt.Sprintf("handover: quiesce %q: take the hold: %v", ws, cause); err.Error() != want {
		t.Fatalf("Quiesce error = %q, want %q", err, want)
	}
	if got := queue.calls(); len(got) != 0 {
		t.Fatalf("the queue was told %v, want no re-evaluation", got)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opQuiesce, Message: "could not take the handover hold"}); !ok {
		t.Fatalf("records = %v, want the error record of the failed hold", log.Records())
	}
}

// TestDrainIntakeReleasesTheCarriedHold covers the incoming half: releasing
// the hold the incumbent's quiesce took, named by the carry, is what drains
// the held intake.
func TestDrainIntakeReleasesTheCarriedHold(t *testing.T) {
	// Arrange
	intake, queue, db, ws, log := newIntakeLogged(t)
	hold, err := intake.Quiesce(context.Background(), ws)
	if err != nil || hold == "" {
		t.Fatalf("Quiesce = (%q, %v), want the hold it took", hold, err)
	}
	before := len(queue.calls())

	// Act
	err = intake.DrainIntake(context.Background(), ws, &hold)

	// Assert
	if err != nil {
		t.Fatalf("DrainIntake: %v", err)
	}
	if _, held, err := db.Lease(context.Background(), ws); err != nil || held {
		t.Fatalf("lease held = %v (err %v) after the drain, want it released", held, err)
	}
	if got := queue.calls()[before:]; len(got) != 1 || got[0] != ws {
		t.Fatalf("queue re-evaluations after the drain = %v, want one for %s", got, ws)
	}
	got, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: opDrain})
	if !ok || got.Context["lease"] != string(hold) {
		t.Fatalf("drain record = %+v (found %v), want one INFO naming the released hold", got, ok)
	}
}

// TestDrainIntakeLeavesARelaunchsHoldWhenTheHandoverTookNone is the
// 2026-11-16 regression: the incumbent's quiesce took no hold, a relaunch on
// the successor took its restart-pending hold during the adoption, and the
// drain released that hold as the handover's -- the relaunch's own release
// then failed `wsm: not found`.
func TestDrainIntakeLeavesARelaunchsHoldWhenTheHandoverTookNone(t *testing.T) {
	// Arrange
	intake, queue, db, ws := newIntake(t)
	relaunch, err := db.AcquireLease(context.Background(), ws, wsm.HolderRestart, wsm.PolicyHold)
	if err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}
	none := ids.LeaseID("")

	// Act
	err = intake.DrainIntake(context.Background(), ws, &none)

	// Assert
	if err != nil {
		t.Fatalf("DrainIntake: %v", err)
	}
	lease, held, err := db.Lease(context.Background(), ws)
	if err != nil || !held || lease.ID != relaunch.ID {
		t.Fatalf("lease = %+v, held %v (err %v), want the relaunch's hold %s untouched", lease, held, err, relaunch.ID)
	}
	if got := queue.calls(); len(got) != 1 || got[0] != ws {
		t.Fatalf("queue re-evaluations = %v, want one for %s", got, ws)
	}
}

// TestDrainIntakeOfAHoldAlreadyGoneFails covers a carried hold whose lease no
// longer stands: nothing else releases it, so the drain fails loudly, records
// the hold at ERROR, and tells the queue nothing changed.
func TestDrainIntakeOfAHoldAlreadyGoneFails(t *testing.T) {
	// Arrange
	intake, queue, _, ws, log := newIntakeLogged(t)
	gone := ids.LeaseID("0000000000000000")

	// Act
	err := intake.DrainIntake(context.Background(), ws, &gone)

	// Assert
	if !errors.Is(err, wsm.ErrNotFound) {
		t.Fatalf("DrainIntake = %v, want the release's not-found refusal", err)
	}
	got, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opDrain})
	if !ok || got.Context["lease"] != string(gone) || got.Context["workspace"] != string(ws) {
		t.Fatalf("drain record = %+v (found %v), want one ERROR naming the hold and workspace", got, ok)
	}
	if got := queue.calls(); len(got) != 0 {
		t.Fatalf("queue re-evaluations = %v, want none: no lease changed", got)
	}
}

// TestDrainIntakeByHolderReleasesTheHandoverHold covers a carry from an
// incumbent that predates the hold field: its quiesce hold is found by its
// holder.
func TestDrainIntakeByHolderReleasesTheHandoverHold(t *testing.T) {
	// Arrange
	intake, _, db, ws := newIntake(t)
	if _, err := intake.Quiesce(context.Background(), ws); err != nil {
		t.Fatalf("Quiesce: %v", err)
	}

	// Act
	if err := intake.DrainIntake(context.Background(), ws, nil); err != nil {
		t.Fatalf("DrainIntake: %v", err)
	}

	// Assert
	if _, held, err := db.Lease(context.Background(), ws); err != nil || held {
		t.Fatalf("lease held = %v (err %v) after the drain, want it released", held, err)
	}
}

// TestDrainIntakeByHolderLeavesAnotherHoldersLeaseAlone covers the lease this
// half does not own: a merge that was running when the handover began still
// owns the workspace on the successor.
func TestDrainIntakeByHolderLeavesAnotherHoldersLeaseAlone(t *testing.T) {
	// Arrange
	intake, _, db, ws := newIntake(t)
	if _, err := db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyRefuse); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act
	if err := intake.DrainIntake(context.Background(), ws, nil); err != nil {
		t.Fatalf("DrainIntake: %v", err)
	}

	// Assert
	lease, held, err := db.Lease(context.Background(), ws)
	if err != nil || !held || lease.Holder != wsm.HolderMerge {
		t.Fatalf("lease = %+v, held %v (err %v), want the merge's lease untouched", lease, held, err)
	}
}

// TestDrainIntakeByHolderRecordsAnotherHoldersLeaseAtInfo pins the level: a
// merge running across a deploy is the ordinary case, never a warning.
func TestDrainIntakeByHolderRecordsAnotherHoldersLeaseAtInfo(t *testing.T) {
	// Arrange
	intake, _, db, ws, log := newIntakeLogged(t)
	if _, err := db.AcquireLease(context.Background(), ws, wsm.HolderMerge, wsm.PolicyRefuse); err != nil {
		t.Fatalf("AcquireLease: %v", err)
	}

	// Act
	if err := intake.DrainIntake(context.Background(), ws, nil); err != nil {
		t.Fatalf("DrainIntake: %v", err)
	}

	// Assert
	if warns := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "warn"}); len(warns) != 0 {
		t.Fatalf("warnings = %+v, want none", warns)
	}
	got, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: opDrain})
	if !ok || got.Context["holder"] != wsm.HolderMerge.String() {
		t.Fatalf("drain record = %+v (found %v), want one INFO naming the merge holder", got, ok)
	}
}

// TestDrainIntakeByHolderOnAnUnheldWorkspaceSucceeds covers the adoption of a
// workspace nothing was holding.
func TestDrainIntakeByHolderOnAnUnheldWorkspaceSucceeds(t *testing.T) {
	// Arrange
	intake, _, _, ws := newIntake(t)

	// Act
	err := intake.DrainIntake(context.Background(), ws, nil)

	// Assert
	if err != nil {
		t.Fatalf("DrainIntake with nothing held = %v, want success", err)
	}
}

// viewFixture is the three real resolvers plus one subscription per topic, so
// a republication is OBSERVED on the topic rather than inferred.
type viewFixture struct {
	topbar  topbar.Resolver
	footer  footer.Resolver
	sidebar sidebar.Resolver

	topbarRows  <-chan *frontendv1.TopbarView
	footerRows  <-chan *frontendv1.FooterView
	sidebarRows <-chan *frontendv1.RosterPush
}

// testColors is the repository's own render-colors table: every resolver
// here refuses to serve an unpainted state, and reading the real file (as the
// sidebar's tests do) keeps this fixture from drifting when an arm is renamed.
func testColors(t *testing.T) vocab.RenderColors {
	t.Helper()
	colors, err := vocab.LoadRenderColors("../../../proto/vocab")
	if err != nil {
		t.Fatalf("load render colors: %v", err)
	}
	return colors
}

// waitDeadline bounds every wait below. It is a FAILURE deadline, never a
// synchronization device: each wait returns the moment its value arrives.
const waitDeadline = 5 * time.Second

// newViewFixture arranges the three resolvers with the workspace bound and one
// value published on each, then subscribes and consumes that first delivery,
// so every later delivery is a republication.
func newViewFixture(t *testing.T, ws ids.WorkspaceID) *viewFixture {
	t.Helper()
	log := dlog.NewTestSurfaces()
	dir := t.TempDir()

	top, err := topbar.New(testColors(t), log)
	if err != nil {
		t.Fatalf("topbar.New: %v", err)
	}
	foot, err := footer.New(testColors(t), log)
	if err != nil {
		t.Fatalf("footer.New: %v", err)
	}
	roster, err := sidebar.New(testColors(t), log, foot)
	if err != nil {
		t.Fatalf("sidebar.New: %v", err)
	}
	for _, bind := range []func(ids.WorkspaceID, string) error{top.SetWorkspaceDir, foot.SetWorkspaceDir} {
		if err := bind(ws, dir); err != nil {
			t.Fatalf("SetWorkspaceDir: %v", err)
		}
	}

	// One publication on each topic, so every one holds a latest value. They
	// are published DIRECTLY: what a resolver needs before its own view is
	// complete is that resolver's contract, and this fixture is about the
	// republication rather than about any of them.
	top.Topic(ws).Publish(&frontendv1.TopbarView{})
	foot.Topic(ws).Publish(&frontendv1.FooterView{})
	roster.Topic().Publish(&frontendv1.RosterPush{})

	ctx, cancel := context.WithCancel(context.Background())
	t.Cleanup(cancel)
	f := &viewFixture{
		topbar: top, footer: foot, sidebar: roster,
		topbarRows:  top.Topic(ws).Subscribe(ctx),
		footerRows:  foot.Topic(ws).Subscribe(ctx),
		sidebarRows: roster.Topic().Subscribe(ctx),
	}
	// Subscribe delivers the latest value first; consuming it leaves every
	// later delivery a republication.
	awaitTopbar(t, f.topbarRows)
	awaitFooter(t, f.footerRows)
	awaitRoster(t, f.sidebarRows)
	return f
}

func awaitTopbar(t *testing.T, ch <-chan *frontendv1.TopbarView) {
	t.Helper()
	select {
	case <-ch:
	case <-time.After(waitDeadline):
		t.Fatal("the topbar topic delivered nothing")
	}
}

func awaitFooter(t *testing.T, ch <-chan *frontendv1.FooterView) {
	t.Helper()
	select {
	case <-ch:
	case <-time.After(waitDeadline):
		t.Fatal("the footer topic delivered nothing")
	}
}

func awaitRoster(t *testing.T, ch <-chan *frontendv1.RosterPush) {
	t.Helper()
	select {
	case <-ch:
	case <-time.After(waitDeadline):
		t.Fatal("the roster topic delivered nothing")
	}
}

// TestPublishViewsRepublishesEveryStandingView covers the repaint an adoption
// owes a re-attached client: all three standing views are pushed again.
func TestPublishViewsRepublishesEveryStandingView(t *testing.T) {
	// Arrange
	ws := ids.WorkspaceID("ws-1")
	f := newViewFixture(t, ws)
	views, err := NewViews(f.topbar, f.footer, f.sidebar, dlog.NewTestLogger())
	if err != nil {
		t.Fatalf("NewViews: %v", err)
	}

	// Act
	if err := views.PublishViews(context.Background(), ws); err != nil {
		t.Fatalf("PublishViews: %v", err)
	}

	// Assert
	awaitTopbar(t, f.topbarRows)
	awaitFooter(t, f.footerRows)
	awaitRoster(t, f.sidebarRows)
}

// TestPublishViewsSkipsAViewNothingHasPublished covers the view with no value:
// an empty repaint drawn over a client's real one is worse than leaving it
// alone, so nothing is published and the record says so.
func TestPublishViewsSkipsAViewNothingHasPublished(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	surfaces := dlog.NewTestSurfaces()
	top, err := topbar.New(testColors(t), surfaces)
	if err != nil {
		t.Fatalf("topbar.New: %v", err)
	}
	foot, err := footer.New(testColors(t), surfaces)
	if err != nil {
		t.Fatalf("footer.New: %v", err)
	}
	roster, err := sidebar.New(testColors(t), surfaces, foot)
	if err != nil {
		t.Fatalf("sidebar.New: %v", err)
	}
	views, err := NewViews(top, foot, roster, log)
	if err != nil {
		t.Fatalf("NewViews: %v", err)
	}

	// Act
	if err := views.PublishViews(context.Background(), ids.WorkspaceID("ws-1")); err != nil {
		t.Fatalf("PublishViews: %v", err)
	}

	// Assert
	var found bool
	for _, r := range log.Records() {
		if r.Operation == opPublish && r.Context["views"] == 0 {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %v, want a republish record naming zero views", log.Records())
	}
}

// TestRepublishReportsAnEmptyTopic covers the helper's own answer, which is
// what makes the skip above legible in the record.
func TestRepublishReportsAnEmptyTopic(t *testing.T) {
	// Arrange
	var topic publish.Topic[int]

	// Act
	got := republish(&topic)

	// Assert
	if got {
		t.Fatal("republish reported a publication on a topic that never had one")
	}
}
