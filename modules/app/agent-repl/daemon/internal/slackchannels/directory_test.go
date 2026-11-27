package slackchannels

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"testing"
	"time"

	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
)

// awaitBound bounds a test's wait for a read it started to be recorded. The
// fake read answers at once, so a healthy wait is well under a millisecond;
// the bound is generous only against a loaded CI host's scheduler.
const awaitBound = 5 * time.Second

// fakeReads answers each read from its queue in order, counting them, and
// holds a read until the test releases it when gate is set. When entered is
// set, each read sends on it once it has begun.
type fakeReads struct {
	mu      sync.Mutex
	answers []readAnswer
	calls   int
	gate    chan struct{}
	entered chan struct{}
}

type readAnswer struct {
	channels []*agentreplv1.SlackChannel
	err      error
}

func (f *fakeReads) read(ctx context.Context) ([]*agentreplv1.SlackChannel, error) {
	f.mu.Lock()
	f.calls++
	answer := f.answers[0]
	f.answers = f.answers[1:]
	gate, entered := f.gate, f.entered
	f.mu.Unlock()
	if entered != nil {
		entered <- struct{}{}
	}
	if gate != nil {
		<-gate
	}
	return answer.channels, answer.err
}

func (f *fakeReads) count() int {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.calls
}

// fakeClock is a settable clock.
type fakeClock struct {
	mu  sync.Mutex
	now time.Time
}

func (c *fakeClock) Now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.now
}

func (c *fakeClock) advance(d time.Duration) {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.now = c.now.Add(d)
}

func channel(id, name string) *agentreplv1.SlackChannel {
	return &agentreplv1.SlackChannel{Id: id, Name: name, Visibility: &agentreplv1.SlackChannel_PublicChannel{
		PublicChannel: &agentreplv1.SlackChannelPublic{},
	}}
}

// fakeRenewals is a settable count of completed GNS sign-ins.
type fakeRenewals struct {
	mu sync.Mutex
	n  uint64
}

func (r *fakeRenewals) count() uint64 {
	r.mu.Lock()
	defer r.mu.Unlock()
	return r.n
}

func (r *fakeRenewals) renew() {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.n++
}

type fixture struct {
	dir      *Directory
	reads    *fakeReads
	clock    *fakeClock
	renewals *fakeRenewals
	log      *dlog.TestLogger
}

func newFixture(t *testing.T, answers ...readAnswer) *fixture {
	t.Helper()
	f := &fixture{
		reads:    &fakeReads{answers: answers},
		clock:    &fakeClock{now: time.Date(2026, 11, 19, 9, 0, 0, 0, time.UTC)},
		renewals: &fakeRenewals{},
		log:      dlog.NewTestLogger(),
	}
	dir, err := New(Deps{Read: f.reads.read, Now: f.clock.Now, Life: context.Background(), Log: f.log, Renewals: f.renewals.count})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	f.dir = dir
	return f
}

// awaitReads waits until n reads have been recorded.
func (f *fixture) awaitReads(t *testing.T, n int) []dlog.Record {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), awaitBound)
	defer cancel()
	records, err := f.log.AwaitCount(ctx, dlog.RecordQuery{Operation: opRead}, n)
	if err != nil {
		t.Fatalf("awaiting %d reads: %v (records %v)", n, err, f.log.Records())
	}
	return records
}

func TestNewRefusesMissingDeps(t *testing.T) {
	full := Deps{
		Read:     func(context.Context) ([]*agentreplv1.SlackChannel, error) { return nil, nil },
		Now:      time.Now,
		Life:     context.Background(),
		Log:      dlog.NewTestLogger(),
		Renewals: func() uint64 { return 0 },
	}
	cases := []struct {
		name  string
		strip func(*Deps)
	}{
		{"reader", func(d *Deps) { d.Read = nil }},
		{"clock", func(d *Deps) { d.Now = nil }},
		{"lifetime", func(d *Deps) { d.Life = nil }},
		{"logger", func(d *Deps) { d.Log = nil }},
		{"renewal count", func(d *Deps) { d.Renewals = nil }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			deps := full
			tc.strip(&deps)

			// Act.
			_, err := New(deps)

			// Assert.
			if err == nil {
				t.Fatalf("New without a %s succeeded", tc.name)
			}
		})
	}
}

func TestFirstAskIsPendingAndStartsARead(t *testing.T) {
	// Arrange.
	f := newFixture(t, readAnswer{channels: []*agentreplv1.SlackChannel{channel("C1", "general")}})
	f.reads.gate = make(chan struct{})

	// Act.
	resp := f.dir.Response()

	// Assert.
	if resp.GetSuccess().GetPending() == nil {
		t.Fatalf("first answer = %v, want success.pending", resp.GetResult())
	}
	close(f.reads.gate)
	f.awaitReads(t, 1)
}

func TestAskAfterAReadAnswersTheChannels(t *testing.T) {
	// Arrange.
	want := []*agentreplv1.SlackChannel{channel("C1", "general"), channel("C2", "random")}
	f := newFixture(t, readAnswer{channels: want})
	f.dir.Response()
	records := f.awaitReads(t, 1)

	// Act.
	resp := f.dir.Response()

	// Assert.
	got := resp.GetSuccess().GetListed().GetChannels()
	if len(got) != len(want) || !proto.Equal(got[0], want[0]) || !proto.Equal(got[1], want[1]) {
		t.Fatalf("listed = %v, want %v", got, want)
	}
	if records[0].Level != "info" || records[0].Context["count"] != 2 {
		t.Fatalf("read record = %+v, want an info record counting 2 channels", records[0])
	}
	if f.reads.count() != 1 {
		t.Fatalf("reads = %d, want 1: a fresh list is not read again", f.reads.count())
	}
}

func TestOnlyOneReadRunsAtATime(t *testing.T) {
	// Arrange.
	f := newFixture(t, readAnswer{channels: []*agentreplv1.SlackChannel{channel("C1", "general")}})
	f.reads.gate = make(chan struct{})

	// Act.
	for range 5 {
		f.dir.Response()
	}
	close(f.reads.gate)
	f.awaitReads(t, 1)

	// Assert.
	if f.reads.count() != 1 {
		t.Fatalf("reads = %d, want 1 while one was in flight", f.reads.count())
	}
}

func TestAListMaxAgeOldIsReadAgain(t *testing.T) {
	// Arrange.
	f := newFixture(t,
		readAnswer{channels: []*agentreplv1.SlackChannel{channel("C1", "general")}},
		readAnswer{channels: []*agentreplv1.SlackChannel{channel("C1", "general"), channel("C3", "new")}})
	f.dir.Response()
	f.awaitReads(t, 1)
	f.clock.advance(MaxAge - time.Second)
	f.dir.Response()
	if f.reads.count() != 1 {
		t.Fatalf("reads = %d before MaxAge, want 1", f.reads.count())
	}
	f.clock.advance(time.Second)

	// Act.
	stale := f.dir.Response()
	f.awaitReads(t, 2)
	fresh := f.dir.Response()

	// Assert.
	if n := len(stale.GetSuccess().GetListed().GetChannels()); n != 1 {
		t.Fatalf("the ask that started the refresh answered %d channels, want the standing 1", n)
	}
	if n := len(fresh.GetSuccess().GetListed().GetChannels()); n != 2 {
		t.Fatalf("after the refresh %d channels, want 2", n)
	}
}

func TestAFailedFirstReadIsTheErrorArmAndLogged(t *testing.T) {
	// Arrange.
	f := newFixture(t, readAnswer{err: errors.New("gns exited 1: HTTP 401: Invalid or expired JWT")})
	f.dir.Response()
	records := f.awaitReads(t, 1)

	// Act.
	resp := f.dir.Response()

	// Assert.
	if got := resp.GetError().GetReadFailed().GetDetail(); got != "gns exited 1: HTTP 401: Invalid or expired JWT" {
		t.Fatalf("answer = %v, want error.read_failed naming the failure", resp.GetResult())
	}
	rec := records[0]
	if rec.Level != "error" || rec.Context["error"] != "gns exited 1: HTTP 401: Invalid or expired JWT" || rec.Context["had_list"] != false ||
		rec.Context["failures"] != 1 || rec.Context["retry_in"] != RetryFirst.String() {
		t.Fatalf("failure record = %+v, want an error record with the cause, had_list=false, failures=1 and retry_in=%s", rec, RetryFirst)
	}
	if f.reads.count() != 1 {
		t.Fatalf("reads = %d, want the ask right after a failure to wait out its back-off", f.reads.count())
	}
}

func TestRetryWaitDoublesPerFailureUpToMaxAge(t *testing.T) {
	cases := []struct {
		failures int
		want     time.Duration
	}{
		{1, RetryFirst},
		{2, 2 * RetryFirst},
		{3, 4 * RetryFirst},
		{6, 32 * RetryFirst},
		{7, MaxAge},
		{1000, MaxAge},
	}
	for _, tc := range cases {
		t.Run(fmt.Sprint(tc.failures), func(t *testing.T) {
			// Act.
			got := retryWait(tc.failures)

			// Assert.
			if got != tc.want {
				t.Fatalf("retryWait(%d) = %s, want %s", tc.failures, got, tc.want)
			}
		})
	}
}

// failFirstReads answers N failures, each with ERR, then one success.
func failFirstReads(n int, err error) []readAnswer {
	answers := make([]readAnswer, 0, n+1)
	for range n {
		answers = append(answers, readAnswer{err: err})
	}
	return append(answers, readAnswer{channels: []*agentreplv1.SlackChannel{channel("C1", "general")}})
}

func TestAFailingReadWithNoListBacksOff(t *testing.T) {
	// Arrange.
	f := newFixture(t, failFirstReads(3, errors.New("gns is down"))...)
	f.dir.Response()
	f.awaitReads(t, 1)

	for i, wait := range []time.Duration{RetryFirst, 2 * RetryFirst} {
		// Act: an ask a second short of the back-off starts nothing.
		f.clock.advance(wait - time.Second)
		f.dir.Response()

		// Assert.
		if got := f.reads.count(); got != i+1 {
			t.Fatalf("reads %s after failure %d = %d, want %d", wait-time.Second, i+1, got, i+1)
		}

		// Act: the ask once the back-off has run starts the next.
		f.clock.advance(time.Second)
		f.dir.Response()
		f.awaitReads(t, i+2)

		// Assert.
		if got := f.reads.count(); got != i+2 {
			t.Fatalf("reads %s after failure %d = %d, want %d", wait, i+1, got, i+2)
		}
	}
}

func TestARenewedSignInEndsTheBackOff(t *testing.T) {
	// Arrange.
	f := newFixture(t, failFirstReads(1, errors.New("credential is invalid or expired"))...)
	f.dir.Response()
	f.awaitReads(t, 1)
	f.dir.Response()
	if got := f.reads.count(); got != 1 {
		t.Fatalf("reads before the renewal = %d, want 1", got)
	}

	// Act.
	f.renewals.renew()
	f.dir.Response()
	records := f.awaitReads(t, 2)

	// Assert.
	if records[1].Level != "info" || records[1].Context["after_failures"] != 1 {
		t.Fatalf("read after the renewal = %+v, want an info record after 1 failure", records[1])
	}
}

func TestASignInRenewedDuringAFailingReadEndsItsBackOff(t *testing.T) {
	// Arrange.
	f := newFixture(t, failFirstReads(1, errors.New("credential is invalid or expired"))...)
	f.reads.gate = make(chan struct{})
	f.reads.entered = make(chan struct{}, 2)
	f.dir.Response()
	<-f.reads.entered

	// Act: the sign-in completes while the read that will fail runs.
	f.renewals.renew()
	f.reads.gate <- struct{}{}
	f.awaitReads(t, 1)
	close(f.reads.gate)
	f.dir.Response()
	f.awaitReads(t, 2)

	// Assert.
	if got := f.reads.count(); got != 2 {
		t.Fatalf("reads = %d, want the ask after the failure to read again with the renewed sign-in", got)
	}
}

func TestARepeatedFailureIsLoggedAtDebugAndAChangedOneAtError(t *testing.T) {
	// Arrange.
	f := newFixture(t,
		readAnswer{err: errors.New("credential is invalid or expired")},
		readAnswer{err: errors.New("credential is invalid or expired")},
		readAnswer{err: errors.New("gns ran past its 40s bound")})
	f.dir.Response()
	f.awaitReads(t, 1)

	// Act.
	f.clock.advance(retryWait(1))
	f.dir.Response()
	f.awaitReads(t, 2)
	f.clock.advance(retryWait(2))
	f.dir.Response()
	records := f.awaitReads(t, 3)

	// Assert.
	want := []struct {
		level    string
		failures int
	}{{"error", 1}, {"debug", 2}, {"error", 3}}
	for i, w := range want {
		if records[i].Level != w.level || records[i].Context["failures"] != w.failures {
			t.Fatalf("record %d = %+v, want %s with failures=%d", i, records[i], w.level, w.failures)
		}
	}
}

func TestASuccessAfterFailuresClearsTheFailureCount(t *testing.T) {
	// Arrange: two failures, a success, then a refresh that fails.
	answers := append(failFirstReads(2, errors.New("gns is down")), readAnswer{err: errors.New("gns is down")})
	f := newFixture(t, answers...)
	f.dir.Response()
	f.awaitReads(t, 1)
	f.clock.advance(retryWait(1))
	f.dir.Response()
	f.awaitReads(t, 2)
	f.clock.advance(retryWait(2))
	f.dir.Response()
	f.awaitReads(t, 3)

	// Act.
	f.clock.advance(MaxAge)
	f.dir.Response()
	records := f.awaitReads(t, 4)

	// Assert.
	if rec := records[2]; rec.Level != "info" || rec.Context["after_failures"] != 2 {
		t.Fatalf("success record = %+v, want an info record after 2 failures", rec)
	}
	if rec := records[3]; rec.Level != "error" || rec.Context["failures"] != 1 || rec.Context["retry_in"] != MaxAge.String() {
		t.Fatalf("refresh record = %+v, want an error record counting 1 failure, retrying in MaxAge", rec)
	}
}
