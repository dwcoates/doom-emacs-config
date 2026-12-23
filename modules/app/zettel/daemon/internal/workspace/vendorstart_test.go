package workspace

import (
	"context"
	"errors"
	"os"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/netstate"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/wsm"
)

func TestVendorRetryDelayFollowsTheOwnersSchedule(t *testing.T) {
	tests := []struct {
		failed uint32
		want   time.Duration
	}{
		{1, 200 * time.Millisecond},
		{2, 300 * time.Millisecond},
		{3, 450 * time.Millisecond},
		{4, 675 * time.Millisecond},
		{5, 1013 * time.Millisecond},
		{6, 1519 * time.Millisecond},
		{7, 2278 * time.Millisecond},
		{8, 3417 * time.Millisecond},
		{9, 5000 * time.Millisecond},
	}
	for _, tt := range tests {
		t.Run(strconv.Itoa(int(tt.failed)), func(t *testing.T) {
			// Arrange in the table. Act.
			got := vendorRetryDelay(tt.failed)

			// Assert.
			if got != tt.want {
				t.Fatalf("vendorRetryDelay(%d) = %s, want %s", tt.failed, got, tt.want)
			}
		})
	}
}

func TestVendorRetryDelayStaysAtTheCap(t *testing.T) {
	// Arrange / Act.
	got := vendorRetryDelay(40)

	// Assert.
	if got != 5*time.Second {
		t.Fatalf("vendorRetryDelay(40) = %s, want the 5s cap", got)
	}
}

// openKinds is the kinds of the faults standing in the fake store.
func openKinds(f *fleetFixture) map[string]int {
	out := map[string]int{}
	for _, fault := range f.db.dbFaults {
		out[fault.Kind]++
	}
	return out
}

func TestARetryableVendorStartIsRetriedUntilItStarts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "supportedModels did not answer in 3s"),
		vendorRefusal(retryableVendorStart(), "supportedModels did not answer in 3s"),
	}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("Start = %v, want the session up on the third attempt", err)
	}
	if len(f.client.requests) != 3 {
		t.Fatalf("StartSession calls = %d, want 3", len(f.client.requests))
	}
}

func TestTheRetriesWaitOnTheBackoff(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "silent"),
		vendorRefusal(retryableVendorStart(), "silent"),
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.retryWaits) != 2 || f.retryWaits[0] != 200*time.Millisecond || f.retryWaits[1] != 300*time.Millisecond {
		t.Fatalf("waits = %v, want [200ms 300ms]", f.retryWaits)
	}
}

func TestASuccessfulRetryLeavesNoVendorFaultStanding(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "silent"),
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if got := openKinds(f); got[health.KindVendorStartRetrying] != 0 {
		t.Fatalf("open faults = %v, want no retrying fault once the session is up", got)
	}
}

// THE RETRYING FAULT IS REPLACED, never stacked: the second failure's fault
// is the only one standing, and it names the second attempt.
func TestTheRetryingFaultIsReplacedOnEachFailure(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "first"),
		vendorRefusal(retryableVendorStart(), "second"),
	}
	var standing []wsm.Fault
	f.retryAfter = func(time.Duration) <-chan time.Time {
		standing = append([]wsm.Fault(nil), f.db.dbFaults...)
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert: as the second wait began.
	if len(standing) != 1 || standing[0].Kind != health.KindVendorStartRetrying {
		t.Fatalf("standing faults = %+v, want one retrying fault", standing)
	}
	if got := standing[0].Evidence[health.EvidenceFailedAttempts]; got != "2" {
		t.Fatalf("failed_attempts = %q, want 2", got)
	}
	if got := standing[0].Evidence[health.EvidenceCause]; got != "second" {
		t.Fatalf("cause = %q, want the latest attempt's", got)
	}
}

// THE WINDOW IS ANCHORED AT THE RUN'S FIRST FAILURE: a later attempt's fault
// keeps that instant, however much time the retries spent.
func TestTheRunsAnchorIsItsFirstFailure(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "first"),
		vendorRefusal(retryableVendorStart(), "second"),
	}
	var standing []wsm.Fault
	f.retryAfter = func(d time.Duration) <-chan time.Time {
		standing = append([]wsm.Fault(nil), f.db.dbFaults...)
		f.now = f.now.Add(d)
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	want := strconv.FormatInt(fixedNow.UnixMilli(), 10)
	if len(standing) != 1 || standing[0].Evidence[health.EvidenceFailingSinceMs] != want {
		t.Fatalf("standing = %+v, want failing_since_ms %s on the second attempt", standing, want)
	}
}

// A SUCCESS ENDS THE RUN: the next failure opens a fresh window anchored at
// its own instant.
func TestASuccessResetsTheRunsAnchor(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "first run"),
		startedResponse("vendor-1"),
		vendorRefusal(retryableVendorStart(), "second run"),
	}
	if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("first Resume: %v", err)
	}
	secondRunAt := f.now
	var standing []wsm.Fault
	f.retryAfter = func(time.Duration) <-chan time.Time {
		standing = append([]wsm.Fault(nil), f.db.dbFaults...)
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("second Resume: %v", err)
	}

	// Assert.
	want := strconv.FormatInt(secondRunAt.UnixMilli(), 10)
	if len(standing) != 1 || standing[0].Evidence[health.EvidenceFailingSinceMs] != want ||
		standing[0].Evidence[health.EvidenceFailedAttempts] != "1" {
		t.Fatalf("standing = %+v, want a fresh run: attempt 1 anchored at %s", standing, want)
	}
}

func TestARejectedVendorStartIsNeverRetried(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedVendorStart(), "invalid api key")

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil || len(f.client.requests) != 1 || len(f.retryWaits) != 0 {
		t.Fatalf("Start = %v after %d calls and waits %v, want one refused call and no retry", err, len(f.client.requests), f.retryWaits)
	}
}

func TestARejectedVendorStartFilesTheRejectionFault(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedVendorStart(), "invalid api key")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.db.dbFaults) != 1 || f.db.dbFaults[0].Kind != health.KindVendorStartRejected ||
		f.db.dbFaults[0].Evidence[health.EvidenceCause] != "invalid api key" {
		t.Fatalf("faults = %+v, want one vendor_start_rejected carrying the shim's cause", f.db.dbFaults)
	}
}

func TestARejectionAfterRetriesClosesTheRetryingFault(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(retryableVendorStart(), "silent")}
	f.client.response = vendorRefusal(rejectedVendorStart(), "model missing")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if got := openKinds(f); got[health.KindVendorStartRetrying] != 0 || got[health.KindVendorStartRejected] != 1 {
		t.Fatalf("open faults = %v, want the rejection alone", got)
	}
}

// AN UNLABELED vendor_start_failed IS MALFORMED: treated as a rejection, and
// said at ERROR.
func TestAnUnlabeledVendorStartFailureIsARejection(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(&shimv1.StartSessionVendorStartFailed{}, "no label")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.client.requests) != 1 || openKinds(f)[health.KindVendorStartRejected] != 1 {
		t.Fatalf("calls = %d, faults = %v, want one call and a rejection", len(f.client.requests), openKinds(f))
	}
}

func TestAnUnlabeledVendorStartFailureIsRecordedAtError(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(&shimv1.StartSessionVendorStartFailed{}, "no label")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError && r.Context["invariant_violation"] == "StartSessionVendorStartFailed.retry is always set" {
			return
		}
	}
	t.Fatalf("records = %+v, want the malformed label at ERROR", f.log.logger.Records())
}

func TestAnUnavailableLockHolderIsRetried(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause: &shimv1.StartSessionFailure_LockHolderUnavailable{
				LockHolderUnavailable: &shimv1.StartSessionLockHolderUnavailable{Failure: exitedHolder()},
			},
		}},
	}}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil || len(f.client.requests) != 2 {
		t.Fatalf("Start = %v after %d calls, want the session up on the retry", err, len(f.client.requests))
	}
}

func TestAnOwnedConversationIsNotRetried(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause: &shimv1.StartSessionFailure_ConversationOwned{ConversationOwned: &shimv1.StartSessionConversationOwned{}},
		}},
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.client.requests) != 1 || openKinds(f)[health.KindResumeFailed] != 1 {
		t.Fatalf("calls = %d, faults = %v, want one call and resume_failed", len(f.client.requests), openKinds(f))
	}
}

func TestATransportErrorIsNotRetried(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.startErr = errors.New("unavailable: unexpected EOF")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.client.requests) != 1 || len(f.retryWaits) != 0 {
		t.Fatalf("calls = %d, waits = %v, want one call and no retry", len(f.client.requests), f.retryWaits)
	}
}

// THE WINDOW SPENT, the run stops: vendor_start_failed stands and the
// retrying fault is gone.
func TestAnExhaustedWindowFilesVendorStartFailed(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(retryableVendorStart(), "silent")

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start = nil, want the exhausted run's failure")
	}
	if got := openKinds(f); got[health.KindVendorStartFailed] != 1 || got[health.KindVendorStartRetrying] != 0 {
		t.Fatalf("open faults = %v, want vendor_start_failed alone", got)
	}
}

func TestAnExhaustedWindowStopsAtTenMinutes(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(retryableVendorStart(), "silent")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert: the last attempt is the first one at or past the window.
	var waited time.Duration
	for _, d := range f.retryWaits {
		waited += d
	}
	if waited < DefaultVendorRetryWindow || waited-f.retryWaits[len(f.retryWaits)-1] >= DefaultVendorRetryWindow {
		t.Fatalf("waited %s over %d waits, want the run to stop on the first attempt past %s", waited, len(f.retryWaits), DefaultVendorRetryWindow)
	}
}

// A RESTART ENDS THE RUN: CancelVendorStart ends the wait, the bring-up
// answers the cancellation the relaunch engine relaunches over, and the
// retrying fault is closed.
func TestARestartCancelsTheRetryRun(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(retryableVendorStart(), "silent")
	waiting := make(chan struct{})
	f.retryAfter = func(time.Duration) <-chan time.Time {
		close(waiting)
		return make(chan time.Time) // never fires: the cancel ends the wait
	}
	result := make(chan error, 1)
	go func() { result <- f.fleet.Start(context.Background(), ws.ID) }()
	<-waiting

	// Act.
	cancelled := f.fleet.CancelVendorStart(context.Background(), ws.ID)

	// Assert.
	err := <-result
	if !cancelled || !errors.Is(err, ErrVendorStartCancelled) || !errors.Is(err, rollout.ErrResumeRestarted) {
		t.Fatalf("cancelled = %v, Start = %v, want the run ended by the restart", cancelled, err)
	}
	if got := openKinds(f); got[health.KindVendorStartRetrying] != 0 {
		t.Fatalf("open faults = %v, want the retrying fault closed", got)
	}
}

func TestCancelVendorStartWithNoRunReportsNone(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	got := f.fleet.CancelVendorStart(context.Background(), ws.ID)

	// Assert.
	if got {
		t.Fatal("CancelVendorStart = true, want false with no run in flight")
	}
}

func TestTheRosterIsToldARunIsBeingRetried(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(retryableVendorStart(), "silent")}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert: retrying, then nothing once the session is up.
	want := []sidebar.VendorStart{sidebar.VendorStartRetrying, sidebar.VendorStartNone}
	if !slices.Equal(f.vendorStarts, want) {
		t.Fatalf("roster vendor states = %v, want %v", f.vendorStarts, want)
	}
}

func TestTheRosterIsToldARejectionStopsTheRun(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedVendorStart(), "invalid api key")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if n := len(f.vendorStarts); n == 0 || f.vendorStarts[n-1] != sidebar.VendorStartStopped {
		t.Fatalf("roster vendor states = %v, want the run stopped", f.vendorStarts)
	}
}

func TestASessionComingUpOnAStartTellsTheQueue(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if len(f.sessionsUp) != 1 || f.sessionsUp[0] != ws.ID {
		t.Fatalf("sessions up = %v, want the started workspace", f.sessionsUp)
	}
}

func TestASessionComingUpOnAResumeTellsTheQueue(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}

	// Act.
	if _, err := f.fleet.Resume(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Resume: %v", err)
	}

	// Assert.
	if len(f.sessionsUp) != 1 || f.sessionsUp[0] != ws.ID {
		t.Fatalf("sessions up = %v, want the resumed workspace", f.sessionsUp)
	}
}

func TestAFailedStartTellsTheQueueNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedVendorStart(), "invalid api key")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.sessionsUp) != 0 {
		t.Fatalf("sessions up = %v, want none for a start that failed", f.sessionsUp)
	}
}

func TestAnAdoptedSessionIsStarted(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}

	// Act.
	f.fleet.NoteAdoptedSession(ws.ID)

	// Assert.
	if !f.fleet.Serving(ws.ID) {
		t.Fatal("serving = false, want the adopted session started")
	}
}

func TestAnOfflineVendorStartIsRetriedUntilItStarts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(offlineVendorStart(), "getaddrinfo ENOTFOUND api.anthropic.com"),
		vendorRefusal(offlineVendorStart(), "getaddrinfo ENOTFOUND api.anthropic.com"),
	}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil || len(f.client.requests) != 3 {
		t.Fatalf("Start = %v after %d calls, want the session up on the third", err, len(f.client.requests))
	}
}

func TestAnOfflineAttemptFilesNoVendorFault(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(offlineVendorStart(), "offline"),
	}
	var standing []wsm.Fault
	f.retryAfter = func(time.Duration) <-chan time.Time {
		standing = append([]wsm.Fault(nil), f.db.dbFaults...)
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert: as the wait began.
	if len(standing) != 0 {
		t.Fatalf("standing faults = %+v, want none: the network fault is the shim's to report", standing)
	}
}

func TestAnOfflineAttemptClosesTheStandingVendorRetry(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(retryableVendorStart(), "silent"),
		vendorRefusal(offlineVendorStart(), "offline"),
	}
	var standing [][]wsm.Fault
	f.retryAfter = func(time.Duration) <-chan time.Time {
		standing = append(standing, append([]wsm.Fault(nil), f.db.dbFaults...))
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert: as the second wait began.
	if len(standing) != 2 || len(standing[1]) != 0 {
		t.Fatalf("standing at each wait = %+v, want the vendor retry closed by the offline attempt", standing)
	}
}

// THE NETWORK SPENDS NONE OF THE VENDOR'S WINDOW: the offline attempts before
// the vendor's own failure count as none of its attempts.
func TestOfflineAttemptsAreNotTheVendorsAttempts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(offlineVendorStart(), "offline"),
		vendorRefusal(offlineVendorStart(), "offline"),
		vendorRefusal(retryableVendorStart(), "silent"),
	}
	var standing []wsm.Fault
	f.retryAfter = func(time.Duration) <-chan time.Time {
		standing = append([]wsm.Fault(nil), f.db.dbFaults...)
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert: as the third wait began.
	if len(standing) != 1 || standing[0].Evidence[health.EvidenceFailedAttempts] != "1" {
		t.Fatalf("standing = %+v, want one retrying fault naming the vendor's first attempt", standing)
	}
}

func TestAnOfflineRunNeverExhaustsTheVendorWindow(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	responses := make([]*shimv1.StartSessionResponse, 0, 400)
	for range 400 {
		responses = append(responses, vendorRefusal(offlineVendorStart(), "offline"))
	}
	f.client.responses = responses

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert: 400 capped waits are far past ten minutes, and the start still
	// came up on the attempt after them.
	if err != nil {
		t.Fatalf("Start = %v, want the session up once the network came back", err)
	}
	if got := openKinds(f); got[health.KindVendorStartFailed] != 0 {
		t.Fatalf("open faults = %v, want no exhausted vendor window", got)
	}
}

func TestOfflineAttemptsBackOff(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(offlineVendorStart(), "offline"),
		vendorRefusal(offlineVendorStart(), "offline"),
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(f.retryWaits) != 2 || f.retryWaits[0] != 200*time.Millisecond || f.retryWaits[1] != 300*time.Millisecond {
		t.Fatalf("waits = %v, want [200ms 300ms]", f.retryWaits)
	}
}

func TestARetryableVendorStartNamingNoCauseIsTheVendorsAndRecordedAtError(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{
		vendorRefusal(&shimv1.StartSessionVendorStartFailed{
			Retry: &shimv1.StartSessionVendorStartFailed_Retryable{Retryable: &shimv1.StartSessionVendorStartRetryable{}}}, "no cause"),
	}
	var standing []wsm.Fault
	f.retryAfter = func(time.Duration) <-chan time.Time {
		standing = append([]wsm.Fault(nil), f.db.dbFaults...)
		fired := make(chan time.Time, 1)
		fired <- f.now
		return fired
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if len(standing) != 1 || standing[0].Kind != health.KindVendorStartRetrying {
		t.Fatalf("standing = %+v, want the vendor's retrying fault", standing)
	}
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError && r.Context["invariant_violation"] == "StartSessionVendorStartRetryable.cause is always set" {
			return
		}
	}
	t.Fatalf("records = %+v, want the missing cause at ERROR", f.log.logger.Records())
}

// A RECONNECT CUTS AN OFFLINE BACKOFF SHORT: the wait never fires on its
// own, so only the network change can have retried the start.
func TestAReconnectRetriesAnOfflineVendorStartAtOnce(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(offlineVendorStart(), "offline")}
	f.retryAfter = func(time.Duration) <-chan time.Time { return make(chan time.Time) }
	f.networkChanged = make(chan struct{})
	close(f.networkChanged)

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("Start = %v, want the session up on the attempt the reconnect made", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opBringUp,
		Message: "the network changed while the vendor start waited to retry; it is retried now"}); !ok {
		t.Fatalf("no info record of the reconnect: %+v", f.log.logger.Records())
	}
}

// A CONFIRMED OUTAGE IS WAITED OUT ON ITS RESTORATION: the network comes back
// the moment the run begins to wait, and no timer was ever asked for.
func TestAConfirmedOutageRetriesTheVendorStartAtItsRestoration(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(offlineVendorStart(), "getaddrinfo ENOTFOUND api.anthropic.com")}
	f.network.down(netstate.EvidenceCLIWords)
	f.network.onAwait = f.network.restore

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil || len(f.client.requests) != 2 || len(f.retryWaits) != 0 {
		t.Fatalf("Start = %v after %d calls and waits %v, want the session up on the second with no timer", err, len(f.client.requests), f.retryWaits)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opBringUp,
		Message: "the network was restored; the vendor start is retried now"}); !ok {
		t.Fatalf("no info record of the restoration: %+v", f.log.logger.Records())
	}
}

// THE NETWORK STATE IS TOLD OF THE FAILURE in the shim's own words, so an
// outage nothing else holds starts netstate's probe beat.
func TestAnOfflineVendorStartIsClassifiedInTheShimsWords(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(offlineVendorStart(), "getaddrinfo ENOTFOUND api.anthropic.com")}
	f.network.down(netstate.EvidenceCLIWords)
	f.network.onAwait = f.network.restore

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if got := f.network.classifications(); len(got) != 1 || got[0] != "getaddrinfo ENOTFOUND api.anthropic.com" {
		t.Fatalf("classifications = %q, want the shim's account once", got)
	}
}

// A CONFIRMED OUTAGE NEVER RETRIES ON ITS OWN: a run whose context ends
// before the restoration asked the vendor once.
func TestAConfirmedOutageIsNotRetriedBeforeItsRestoration(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(offlineVendorStart(), "getaddrinfo ENOTFOUND api.anthropic.com")}
	f.network.down(netstate.EvidenceCLIWords)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	f.network.onAwait = cancel

	// Act.
	err := f.fleet.Start(ctx, ws.ID)

	// Assert.
	if !errors.Is(err, context.Canceled) || len(f.client.requests) != 1 {
		t.Fatalf("Start = %v after %d calls, want the context's end after the one attempt", err, len(f.client.requests))
	}
}

func TestAConfirmedOutageIsRecordedTransientNamingItsEvidence(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(offlineVendorStart(), "getaddrinfo ENOTFOUND api.anthropic.com")}
	f.network.down(netstate.EvidenceCLIWords)
	f.network.onAwait = f.network.restore

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opBringUp,
		Message: "the network was unreachable, so the vendor could not start; it is retried once the network is restored"})
	if !ok || record.Context[dlog.TransientKey] != true || record.Context["evidence"] != string(netstate.EvidenceCLIWords) || record.Context["offline_attempts"] != uint32(1) {
		t.Fatalf("record = %+v (found %v), want a transient record naming the evidence and the first offline attempt", record, ok)
	}
}

// AN OUTAGE NETSTATE DOES NOT SEE has no restoration to await, so the shim's
// verdict keeps the offline backoff, said so in the record.
func TestAnOfflineFailureNetstateDoesNotConfirmIsRecordedOnTheBackoff(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(offlineVendorStart(), "offline")}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opBringUp,
		Message: "the shim said the network was unreachable, but the daemon sees no outage; the vendor start is retried on the offline backoff"})
	if !ok || record.Context["retry_in_ms"] != int64(200) || record.Context[dlog.TransientKey] != true {
		t.Fatalf("record = %+v (found %v), want a transient record naming the 200ms backoff", record, ok)
	}
}

// THE VENDOR'S OWN FAILURE KEEPS ITS BACKOFF: a reconnect says nothing about
// a vendor that answered.
func TestAReconnectLeavesTheVendorsOwnBackoffAlone(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(retryableVendorStart(), "silent")}
	f.networkChanged = make(chan struct{})
	close(f.networkChanged)

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("Start = %v, want the session up after the backoff", err)
	}
	for _, r := range f.log.logger.Records() {
		if r.Message == "the network changed while the vendor start waited to retry; it is retried now" {
			t.Fatalf("the vendor's own failure was retried at a reconnect: %+v", r)
		}
	}
	if len(f.retryWaits) != 1 {
		t.Fatalf("waits = %v, want the one backoff", f.retryWaits)
	}
}

// ---- a start the vendor rejected for the credential, and the sign-in that cures it ----

// rejectedFor is a vendor-start rejection carrying the API's typed refusal.
func rejectedFor(refused *conversationv1.ApiRequestFailed) *shimv1.StartSessionVendorStartFailed {
	return &shimv1.StartSessionVendorStartFailed{
		Retry: &shimv1.StartSessionVendorStartFailed_Rejected{Rejected: &shimv1.StartSessionVendorStartRejected{ApiFailure: refused}}}
}

// credentialRejected is the API's refusal of an expired OAuth session.
func credentialRejected() *conversationv1.ApiRequestFailed {
	return &conversationv1.ApiRequestFailed{
		Message: "Failed to authenticate: OAuth session expired and could not be refreshed",
		Kind:    &conversationv1.ApiRequestFailed_AuthenticationFailed{AuthenticationFailed: &conversationv1.ApiAuthenticationFailed{}},
	}
}

// permissionRefused is the API's refusal of a credential that lacks a scope,
// which no sign-in cures.
func permissionRefused() *conversationv1.ApiRequestFailed {
	return &conversationv1.ApiRequestFailed{
		Message: "forbidden",
		Kind:    &conversationv1.ApiRequestFailed_PermissionDenied{PermissionDenied: &conversationv1.ApiPermissionDenied{}},
	}
}

func TestARejectionTheSignInCuresIsRecordedOnItsFault(t *testing.T) {
	tests := []struct {
		name  string
		label *shimv1.StartSessionVendorStartFailed
		want  string
	}{
		{"a rejected credential", rejectedFor(credentialRejected()), "true"},
		{"a credential lacking permission", rejectedFor(permissionRefused()), ""},
		{"a rejection that was no API answer", rejectedVendorStart(), ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.response = vendorRefusal(tc.label, "the vendor refused")

			// Act.
			_ = f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if len(f.db.dbFaults) != 1 || f.db.dbFaults[0].Evidence[health.EvidenceSignInCures] != tc.want {
				t.Fatalf("faults = %+v, want one rejection whose sign_in_cures is %q", f.db.dbFaults, tc.want)
			}
		})
	}
}

func TestASignInRetriesAStartRejectedForTheCredential(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedFor(credentialRejected()), "the vendor refused")
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Act.
	retry := f.fleet.SignedIn(context.Background(), dlog.NewTestLogger(), ws.ID)

	// Assert.
	if !retry || len(f.db.dbFaults) != 1 {
		t.Fatalf("SignedIn = %v with faults %+v, want a retry and the rejection left for the started session to retire", retry, f.db.dbFaults)
	}
}

func TestASignInRetriesNoStartRejectedForAnotherCause(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedVendorStart(), "No conversation found")
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Act.
	retry := f.fleet.SignedIn(context.Background(), dlog.NewTestLogger(), ws.ID)

	// Assert.
	if retry || len(f.db.dbFaults) != 1 {
		t.Fatalf("SignedIn = %v with faults %+v, want no retry and the rejection standing", retry, f.db.dbFaults)
	}
}

func TestASignInWithNothingRejectedRetriesNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	retry := f.fleet.SignedIn(context.Background(), dlog.NewTestLogger(), ws.ID)

	// Assert.
	if retry {
		t.Fatal("SignedIn = true, want false with no rejection standing")
	}
}

func TestASignInUnderAStandingGateClosesTheRejectionAndRetriesNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = vendorRefusal(rejectedFor(credentialRejected()), "the vendor refused")
	_ = f.fleet.Start(context.Background(), ws.ID)
	f.fleet.raiseColdGate(ws.ID, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)

	// Act.
	retry := f.fleet.SignedIn(context.Background(), dlog.NewTestLogger(), ws.ID)

	// Assert.
	if retry || openKinds(f)[health.KindVendorStartRejected] != 0 {
		t.Fatalf("SignedIn = %v with open faults %v, want no retry and the rejection closed", retry, openKinds(f))
	}
}

func TestAStartedSessionForgetsTheRejectionsSignIn(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.responses = []*shimv1.StartSessionResponse{vendorRefusal(rejectedFor(credentialRejected()), "the vendor refused")}
	_ = f.fleet.Start(context.Background(), ws.ID)
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Act.
	retry := f.fleet.SignedIn(context.Background(), dlog.NewTestLogger(), ws.ID)

	// Assert.
	if retry {
		t.Fatal("SignedIn = true, want false once a session started")
	}
}

func TestAStartRejectedForTheCredentialOpensTheLogin(t *testing.T) {
	tests := []struct {
		name  string
		label *shimv1.StartSessionVendorStartFailed
		want  int
	}{
		{"a rejected credential", rejectedFor(credentialRejected()), 1},
		{"a credential lacking permission", rejectedFor(permissionRefused()), 0},
		{"a rejection that was no API answer", rejectedVendorStart(), 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.response = vendorRefusal(tc.label, "the vendor refused")

			// Act.
			_ = f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if len(f.signIns) != tc.want {
				t.Fatalf("login requests = %v, want %d", f.signIns, tc.want)
			}
		})
	}
}

// TestRestorationOf pins the one way the fleet asks netstate what a failure
// was: the verdict, with the restored latch taken only after the
// classification, and no latch at all for a failure that was not the
// network's.
func TestRestorationOf(t *testing.T) {
	tests := []struct {
		name        string
		down        bool
		wantNetwork bool
		wantLatch   bool
	}{
		{name: "a failure the network caused answers the restored latch", down: true, wantNetwork: true, wantLatch: true},
		{name: "a failure the network did not cause answers no latch", down: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			if tt.down {
				f.network.down(netstate.EvidenceCLIWords)
			}
			var classifiedAtAwait []int
			f.network.onAwait = func() { classifiedAtAwait = append(classifiedAtAwait, len(f.network.classifications())) }

			// Act.
			verdict, latch := f.fleet.restorationOf(context.Background(), "getaddrinfo ENOTFOUND")

			// Assert.
			if verdict.Network != tt.wantNetwork || (latch != nil) != tt.wantLatch {
				t.Fatalf("verdict = %+v, latch %v; want network %v, latch %v", verdict, latch != nil, tt.wantNetwork, tt.wantLatch)
			}
			wantAwaits := []int(nil)
			if tt.wantLatch {
				wantAwaits = []int{1}
			}
			if !slices.Equal(classifiedAtAwait, wantAwaits) {
				t.Fatalf("classifications as each latch was taken = %v, want %v", classifiedAtAwait, wantAwaits)
			}
		})
	}
}

// TestTheFleetAsksNetstateOnlyThroughRestorationOf pins the call sites to the
// one helper: a fleet site that classifies or takes the latch by hand could
// take the latch before the classification and miss the restoration.
func TestTheFleetAsksNetstateOnlyThroughRestorationOf(t *testing.T) {
	// Arrange.
	sites := regexp.MustCompile(`f\.deps\.Network\.(Classify|Restored)\(`)
	entries, err := os.ReadDir(".")
	if err != nil {
		t.Fatalf("read the package: %v", err)
	}

	// Act.
	var found []string
	for _, e := range entries {
		if !strings.HasSuffix(e.Name(), ".go") || strings.HasSuffix(e.Name(), "_test.go") {
			continue
		}
		src, err := os.ReadFile(e.Name())
		if err != nil {
			t.Fatalf("read %s: %v", e.Name(), err)
		}
		for _, m := range sites.FindAll(src, -1) {
			found = append(found, e.Name()+":"+string(m))
		}
	}

	// Assert.
	want := []string{"vendorstart.go:f.deps.Network.Classify(", "vendorstart.go:f.deps.Network.Restored("}
	if !slices.Equal(found, want) {
		t.Fatalf("fleet sites asking netstate = %q, want only restorationOf's %q", found, want)
	}
}
