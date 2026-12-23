package gnsauth

import (
	"context"
	"errors"
	"strings"
	"sync"
	"testing"
	"time"

	"zettel/daemon/internal/clock/clocktest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/scriptrunner"
	"zettel/daemon/internal/unconfigured"
)

const (
	workEmail = "worker@example.com"
	signInURL = "https://gns.example/auth/device?user_code=ABCD-EFGH"
	startOut  = "Visit: " + signInURL + "\nCode: ABCD-EFGH\n"
	rejection = "Error: authentication failed for production: credential is invalid or expired (permanently rejected by the server). Run: gns auth login --env production"
	// awaitBound bounds a test's wait for a record. Everything the fakes
	// answer is instant, so a healthy wait is under a millisecond.
	awaitBound = 5 * time.Second
)

// errTimedOut is what a handler answers for a call past its bound: the fake
// answers it as the runner does, TimedOut with exit -1 and no error.
var errTimedOut = errors.New("timed out")

// fakeRunner answers each gns call from handler and records every call and
// the bound it was handed. A call whose args name a channel in blocking
// closes that channel and holds until the ctx it was run with is done before
// the handler answers it, as a real run held open until its cancellation.
type fakeRunner struct {
	mu       sync.Mutex
	calls    []string
	bounds   map[string]time.Duration
	handler  func(args string) (string, int, error)
	blocking map[string]chan struct{}
}

func (f *fakeRunner) RunLinesWith(ctx context.Context, dir string, argv []string, opts scriptrunner.Options, onLine func(string)) (scriptrunner.Run, error) {
	args := strings.Join(argv, " ")
	f.mu.Lock()
	f.calls = append(f.calls, args)
	if f.bounds == nil {
		f.bounds = map[string]time.Duration{}
	}
	f.bounds[args] = opts.Timeout
	handler := f.handler
	reached, blocks := f.blocking[args]
	delete(f.blocking, args)
	f.mu.Unlock()
	if blocks {
		close(reached)
		<-ctx.Done()
	}
	output, code, err := handler(args)
	if errors.Is(err, errTimedOut) {
		return scriptrunner.Run{Output: output, ExitCode: -1, TimedOut: true}, nil
	}
	return scriptrunner.Run{Output: output, ExitCode: code}, err
}

func (f *fakeRunner) bound(args string) time.Duration {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.bounds[args]
}

func (f *fakeRunner) count(args string) int {
	f.mu.Lock()
	defer f.mu.Unlock()
	n := 0
	for _, c := range f.calls {
		if c == args {
			n++
		}
	}
	return n
}

type openCall struct{ url, email string }

type fakeOpener struct {
	mu    sync.Mutex
	calls []openCall
	// gaps is the Gaps every open was handed, in order.
	gaps []unconfigured.Gaps
	err  error
}

func (f *fakeOpener) Open(ctx context.Context, log dlog.Logger, gaps unconfigured.Gaps, url, email string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.calls = append(f.calls, openCall{url, email})
	f.gaps = append(f.gaps, gaps)
	return f.err
}

func (f *fakeOpener) opened() []openCall {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]openCall(nil), f.calls...)
}

type fixture struct {
	r      *Renewer
	run    *fakeRunner
	open   *fakeOpener
	clock  *clocktest.Scripted
	log    *dlog.TestLogger
	email  string
	emailE error
}

// healthyRenewal answers a sign-in that completes after one pending poll.
func healthyRenewal() func(string) (string, int, error) {
	polls := 0
	return func(args string) (string, int, error) {
		switch args {
		case "gns whoami":
			return rejection, 1, nil
		case "gns auth login --env production --device":
			return startOut, 0, nil
		case "gns auth login --env production --device-poll":
			polls++
			if polls == 1 {
				return "authorization_pending", 1, nil
			}
			return "", 0, nil
		case "gns auth status":
			return "User: worker (" + workEmail + ")", 0, nil
		}
		return "", 0, errors.New("unexpected call " + args)
	}
}

func newFixture(t *testing.T, handler func(string) (string, int, error)) *fixture {
	t.Helper()
	return newFixtureWithLife(t, handler, context.Background())
}

// newFixtureWithLife is newFixture with life as the daemon's life context.
func newFixtureWithLife(t *testing.T, handler func(string) (string, int, error), life context.Context) *fixture {
	t.Helper()
	f := &fixture{
		run:   &fakeRunner{handler: handler},
		open:  &fakeOpener{},
		clock: clocktest.New(time.Date(2026, 11, 23, 12, 0, 0, 0, time.UTC)),
		log:   dlog.NewTestLogger(),
		email: workEmail,
	}
	r, err := New(Deps{
		Run: f.run, Dir: "/tmp", Open: f.open,
		WorkEmail: func(context.Context) (string, error) { return f.email, f.emailE },
		Clock:     f.clock, Life: life, Log: f.log, Env: "production",
	})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	f.r = r
	return f
}

// awaitOutcome waits for the n-th renewal outcome record (renewed or failed).
func (f *fixture) awaitOutcome(t *testing.T, n int) dlog.Record {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), awaitBound)
	defer cancel()
	records, err := f.log.AwaitCount(ctx, dlog.RecordQuery{Operation: opRenew, Match: func(r dlog.Record) bool {
		return r.Message == "the GNS credential is renewed" || r.Message == "the GNS sign-in did not complete" ||
			r.Message == msgInterrupted
	}}, n)
	if err != nil {
		t.Fatalf("awaiting outcome %d: %v (records %v)", n, err, f.log.Records())
	}
	return records[n-1]
}

func TestIsRejection(t *testing.T) {
	cases := []struct {
		name   string
		output string
		want   bool
	}{
		{"the gns-sockets log's rejection", rejection, true},
		{"the gateway's invalid jwt", "HTTP 401: Invalid or expired JWT", true},
		{"a missing login", "Error: not logged in", true},
		{"an unauthenticated status", "Not authenticated. Run: gns auth login", true},
		{"a name that does not resolve", `dial tcp: lookup gns.int.sgns.chess-platform.com: no such host`, false},
		{"a request that timed out", "context deadline exceeded", false},
		{"empty output", "", false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the case's output.

			// Act.
			got := IsRejection(tc.output)

			// Assert.
			if got != tc.want {
				t.Fatalf("IsRejection(%q) = %v, want %v", tc.output, got, tc.want)
			}
		})
	}
}

func TestSignInURL(t *testing.T) {
	// Arrange: the output of a real `gns auth login --device`.
	out := "🔐 GNS requires sign-in.\n\n   Visit: " + signInURL + "\n   Code:  ABCD-EFGH\n"

	// Act.
	got, err := SignInURL(out)

	// Assert.
	if err != nil || got != signInURL {
		t.Fatalf("SignInURL() = (%q, %v), want (%q, nil)", got, err, signInURL)
	}
}

func TestSignInURLRefusesOutputWithoutAPage(t *testing.T) {
	// Arrange: a start that printed no page.
	out := "Error: something else\n"

	// Act.
	_, err := SignInURL(out)

	// Assert.
	if err == nil {
		t.Fatal("SignInURL() = nil error, want a refusal for the missing page")
	}
}

func TestNewRefusesMissingDeps(t *testing.T) {
	full := Deps{
		Run: &fakeRunner{}, Open: &fakeOpener{},
		WorkEmail: func(context.Context) (string, error) { return "", nil },
		Clock:     clocktest.New(time.Now()), Life: context.Background(), Log: dlog.NewTestLogger(), Env: "production",
	}
	cases := []struct {
		name  string
		strip func(*Deps)
	}{
		{"runner", func(d *Deps) { d.Run = nil }},
		{"opener", func(d *Deps) { d.Open = nil }},
		{"work email source", func(d *Deps) { d.WorkEmail = nil }},
		{"clock", func(d *Deps) { d.Clock = nil }},
		{"lifetime", func(d *Deps) { d.Life = nil }},
		{"logger", func(d *Deps) { d.Log = nil }},
		{"environment", func(d *Deps) { d.Env = "" }},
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

func TestARefusedProbeRenewsInTheWorkAccountsProfile(t *testing.T) {
	// Arrange.
	f := newFixture(t, healthyRenewal())

	// Act.
	f.r.probe(context.Background())
	outcome := f.awaitOutcome(t, 1)

	// Assert.
	if outcome.Message != "the GNS credential is renewed" {
		t.Fatalf("outcome = %q, want the renewal to succeed (records %v)", outcome.Message, f.log.Records())
	}
	if got := f.open.opened(); len(got) != 1 || got[0] != (openCall{signInURL, workEmail}) {
		t.Fatalf("opened = %v, want the sign-in page once, in the work account's profile", got)
	}
	f.open.mu.Lock()
	gaps := append([]unconfigured.Gaps(nil), f.open.gaps...)
	f.open.mu.Unlock()
	if _, none := gaps[0].(unconfigured.NoWorkspace); !none {
		t.Fatalf("the renewal handed %T, want unconfigured.NoWorkspace: it serves no workspace", gaps[0])
	}
	if got := f.run.count("gns auth login --env production --device-poll"); got != 2 {
		t.Fatalf("polls = %d, want 2 (one pending, one done)", got)
	}
}

func TestAProbeThatIsNotARefusalStartsNoSignIn(t *testing.T) {
	cases := []struct {
		name    string
		handler func(string) (string, int, error)
		level   string
		branch  string
	}{
		{"an accepted credential", func(string) (string, int, error) { return "ok", 0, nil }, "debug", "accepted"},
		{"a name that does not resolve", func(string) (string, int, error) { return "lookup gns: no such host", 1, nil }, "warn", "not-a-rejection"},
		{"a gns that cannot run", func(string) (string, int, error) { return "", 0, errors.New("exec: gns: not found") }, "error", "unrunnable"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t, tc.handler)

			// Act.
			f.r.probe(context.Background())

			// Assert.
			rec, ok := dlog.FindRecord(f.log.Records(), dlog.RecordQuery{Operation: opProbe, Level: tc.level})
			if !ok || rec.Context["branch"] != tc.branch {
				t.Fatalf("probe record = (%v, %v), want a %s record on branch %q", rec, ok, tc.level, tc.branch)
			}
			if got := f.run.count("gns auth login --env production --device"); got != 0 {
				t.Fatalf("sign-ins started = %d, want 0", got)
			}
			if got := f.open.opened(); len(got) != 0 {
				t.Fatalf("pages opened = %v, want none", got)
			}
		})
	}
}

func TestAProbePastItsBoundStartsNoSignIn(t *testing.T) {
	// Arrange: a probe the runner answers as past its bound.
	f := newFixture(t, func(string) (string, int, error) { return "", 0, errTimedOut })

	// Act.
	f.r.probe(context.Background())

	// Assert: the probe's warning is the one record of the overrun.
	records := f.log.Records()
	if len(records) != 1 || records[0].Operation != opProbe || records[0].Level != "warn" || records[0].Context["branch"] != "bound" {
		t.Fatalf("records = %v, want only the probe's bound warning", records)
	}
	if got := f.run.count("gns auth login --env production --device"); got != 0 {
		t.Fatalf("sign-ins started = %d, want 0", got)
	}
}

func TestEveryGNSCallHandsTheRunnerItsBound(t *testing.T) {
	// Arrange.
	f := newFixture(t, healthyRenewal())

	// Act.
	f.r.probe(context.Background())
	f.awaitOutcome(t, 1)

	// Assert: each bound is the runner's timeout, never a context deadline the
	// runner would record as a script that could not be run.
	cases := []struct {
		args string
		want time.Duration
	}{
		{"gns whoami", ProbeBound},
		{"gns auth login --env production --device", StartBound},
		{"gns auth login --env production --device-poll", PollBound},
		{"gns auth status", StatusBound},
	}
	for _, tc := range cases {
		t.Run(tc.args, func(t *testing.T) {
			if got := f.run.bound(tc.args); got != tc.want {
				t.Fatalf("bound handed to the runner = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestAPollPastItsBoundIsOnePendingPoll(t *testing.T) {
	// Arrange: the first poll is held past its bound, the second completes.
	handler := healthyRenewal()
	held := false
	f := newFixture(t, func(args string) (string, int, error) {
		if args == "gns auth login --env production --device-poll" && !held {
			held = true
			return "", 0, errTimedOut
		}
		return handler(args)
	})

	// Act.
	f.r.probe(context.Background())
	outcome := f.awaitOutcome(t, 1)

	// Assert.
	if outcome.Message != "the GNS credential is renewed" {
		t.Fatalf("outcome = %v, want the credential renewed", outcome)
	}
	if got := f.run.count("gns auth login --env production --device-poll"); got != 3 {
		t.Fatalf("polls = %d, want 3 (held, pending, done)", got)
	}
}

func TestAPollIsBoundedByWhatIsLeftOfTheSignIn(t *testing.T) {
	// Arrange: every poll pends, and each moves the clock to a minute short
	// of the sign-in's bound, then past it.
	polls := 0
	var f *fixture
	f = newFixture(t, func(args string) (string, int, error) {
		switch args {
		case "gns whoami":
			return rejection, 1, nil
		case "gns auth login --env production --device":
			return startOut, 0, nil
		}
		polls++
		f.clock.Set(f.clock.Now().Add(SignInBound - time.Minute))
		return "authorization_pending", 1, nil
	})

	// Act.
	f.r.probe(context.Background())
	outcome := f.awaitOutcome(t, 1)

	// Assert.
	if outcome.Level != "error" || !strings.Contains(outcome.Context["error"].(string), "not completed within "+SignInBound.String()) {
		t.Fatalf("outcome = %v, want the sign-in's bound", outcome)
	}
	if polls != 2 {
		t.Fatalf("polls = %d, want 2", polls)
	}
	if got := f.run.bound("gns auth login --env production --device-poll"); got != time.Minute {
		t.Fatalf("last poll's bound = %v, want what was left of the sign-in", got)
	}
}

func TestARenewalThatCannotCompleteIsLoggedOnceAndOpensNoPersonalPage(t *testing.T) {
	cases := []struct {
		name      string
		email     string
		emailErr  error
		openErr   error
		handler   func(string) (string, int, error)
		wantOpens int
		wantError string
	}{
		{
			name: "no work account is signed in", email: "", handler: healthyRenewal(),
			wantOpens: 0, wantError: "no work account",
		},
		{
			name: "the work account cannot be read", email: workEmail, emailErr: errors.New("malformed .claude.json"), handler: healthyRenewal(),
			wantOpens: 0, wantError: "reading the work account",
		},
		{
			name: "no profile signs in as the work account", email: workEmail, openErr: errors.New("no Chrome profile is signed in as " + workEmail), handler: healthyRenewal(),
			wantOpens: 1, wantError: "no Chrome profile",
		},
		{
			name: "the sign-in cannot start", email: workEmail, wantOpens: 0, wantError: "starting the device-code sign-in",
			handler: func(args string) (string, int, error) {
				if args == "gns whoami" {
					return rejection, 1, nil
				}
				return "boom", 3, nil
			},
		},
		{
			name: "the start runs past its bound", email: workEmail, wantOpens: 0, wantError: "gns auth login ran past its " + StartBound.String() + " bound",
			handler: func(args string) (string, int, error) {
				if args == "gns whoami" {
					return rejection, 1, nil
				}
				return "", 0, errTimedOut
			},
		},
		{
			name: "the start prints no page", email: workEmail, wantOpens: 0, wantError: "printed no sign-in page",
			handler: func(args string) (string, int, error) {
				if args == "gns whoami" {
					return rejection, 1, nil
				}
				return "nothing here", 0, nil
			},
		},
		{
			name: "the sign-in is refused", email: workEmail, wantOpens: 1, wantError: "was refused (device-poll exit 2)",
			handler: func(args string) (string, int, error) {
				switch args {
				case "gns whoami":
					return rejection, 1, nil
				case "gns auth login --env production --device":
					return startOut, 0, nil
				}
				return "access_denied", 2, nil
			},
		},
		{
			name: "the poll is killed while the daemon still runs", email: workEmail, wantOpens: 1, wantError: "polling the sign-in: scriptrunner: run gns: context canceled",
			handler: func(args string) (string, int, error) {
				switch args {
				case "gns whoami":
					return rejection, 1, nil
				case "gns auth login --env production --device":
					return startOut, 0, nil
				}
				return "", -1, errors.New("scriptrunner: run gns: context canceled (signal: killed)")
			},
		},
		{
			name: "the environment reads as another account", email: workEmail, wantOpens: 1, wantError: "does not read as " + workEmail,
			handler: func(args string) (string, int, error) {
				switch args {
				case "gns whoami":
					return rejection, 1, nil
				case "gns auth login --env production --device":
					return startOut, 0, nil
				case "gns auth status":
					return "User: someone (other@example.com)", 0, nil
				}
				return "", 0, nil
			},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t, tc.handler)
			f.email, f.emailE, f.open.err = tc.email, tc.emailErr, tc.openErr

			// Act.
			f.r.probe(context.Background())
			outcome := f.awaitOutcome(t, 1)

			// Assert.
			if outcome.Level != "error" || !strings.Contains(outcome.Context["error"].(string), tc.wantError) {
				t.Fatalf("outcome = %v, want one error record naming %q", outcome, tc.wantError)
			}
			if got := f.open.opened(); len(got) != tc.wantOpens {
				t.Fatalf("pages opened = %v, want %d", got, tc.wantOpens)
			}
			for _, call := range f.open.opened() {
				if call.email != workEmail {
					t.Fatalf("a page was opened for %q, want only the work account", call.email)
				}
			}
			if got := f.run.count("gns auth login --env production"); got != 0 {
				t.Fatalf("the default browser sign-in ran %d times, want never", got)
			}
		})
	}
}

func TestTwoRefusalsStartOneSignIn(t *testing.T) {
	// Arrange: a sign-in held open until the test releases it.
	release := make(chan struct{})
	started := make(chan struct{}, 4)
	handler := healthyRenewal()
	f := newFixture(t, func(args string) (string, int, error) {
		if args == "gns auth login --env production --device" {
			started <- struct{}{}
			<-release
		}
		return handler(args)
	})

	// Act.
	f.r.Observe(rejection)
	<-started
	f.r.Observe(rejection)
	close(release)
	f.awaitOutcome(t, 1)

	// Assert.
	if got := f.run.count("gns auth login --env production --device"); got != 1 {
		t.Fatalf("sign-ins started = %d, want 1", got)
	}
}

func TestAFailedRenewalHoldsOffTheNextUntilItsCooldownEnds(t *testing.T) {
	// Arrange: a renewal that fails at the start.
	f := newFixture(t, func(args string) (string, int, error) { return "boom", 3, nil })
	f.r.Observe(rejection)
	f.awaitOutcome(t, 1)

	// Act and Assert: inside the cooldown a refusal starts nothing.
	f.clock.Set(f.clock.Now().Add(Cooldown - time.Second))
	f.r.Observe(rejection)
	if got := f.run.count("gns auth login --env production --device"); got != 1 {
		t.Fatalf("sign-ins started inside the cooldown = %d, want 1", got)
	}

	// Act and Assert: past the cooldown one starts.
	f.clock.Set(f.clock.Now().Add(2 * time.Second))
	f.r.Observe(rejection)
	f.awaitOutcome(t, 2)
	if got := f.run.count("gns auth login --env production --device"); got != 2 {
		t.Fatalf("sign-ins started past the cooldown = %d, want 2", got)
	}
}

// msgInterrupted is the record of a sign-in the daemon's exit interrupted.
const msgInterrupted = "the GNS sign-in was interrupted by the daemon's exit; the successor renews"

func TestADaemonExitDuringTheSignInIsRecordedAtInfoAndSetsNoCooldown(t *testing.T) {
	cases := []struct {
		name  string
		check func(t *testing.T, f *fixture, outcome dlog.Record)
	}{
		{"the outcome is the interruption at info", func(t *testing.T, f *fixture, outcome dlog.Record) {
			if outcome.Message != msgInterrupted || outcome.Level != dlog.LevelInfo {
				t.Fatalf("outcome = %q at %q, want %q at %q", outcome.Message, outcome.Level, msgInterrupted, dlog.LevelInfo)
			}
		}},
		{"exactly one interruption is recorded", func(t *testing.T, f *fixture, _ dlog.Record) {
			n := 0
			for _, r := range f.log.Records() {
				if r.Operation == opRenew && r.Message == msgInterrupted {
					n++
				}
			}
			if n != 1 {
				t.Fatalf("interruption records = %d, want 1 (records %v)", n, f.log.Records())
			}
		}},
		{"no error is recorded", func(t *testing.T, f *fixture, _ dlog.Record) {
			for _, r := range f.log.Records() {
				if r.Operation == opRenew && r.Level == dlog.LevelError {
					t.Fatalf("error record on %s: %+v", opRenew, r)
				}
			}
		}},
		{"its context carries the reason, env and error", func(t *testing.T, f *fixture, outcome dlog.Record) {
			if outcome.Context["reason"] == nil || outcome.Context["reason"] == "" {
				t.Fatalf("reason = %v, want a reason", outcome.Context["reason"])
			}
			if outcome.Context["env"] != "production" {
				t.Fatalf("env = %v, want production", outcome.Context["env"])
			}
			if err, _ := outcome.Context["error"].(string); !strings.Contains(err, "context canceled") {
				t.Fatalf("error = %v, want the interrupted poll's error", outcome.Context["error"])
			}
		}},
		{"no cooldown is set", func(t *testing.T, f *fixture, _ dlog.Record) {
			f.r.mu.Lock()
			defer f.r.mu.Unlock()
			if !f.r.notBefore.IsZero() {
				t.Fatalf("notBefore = %v, want none", f.r.notBefore)
			}
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: a device poll held open until its run is cancelled,
			// answering then as the runner does, under a life that can end.
			healthy := healthyRenewal()
			life, exit := context.WithCancel(context.Background())
			defer exit()
			f := newFixtureWithLife(t, func(args string) (string, int, error) {
				if args == "gns auth login --env production --device-poll" {
					return "", -1, errors.New("scriptrunner: run gns: context canceled (signal: killed)")
				}
				return healthy(args)
			}, life)
			polled := make(chan struct{})
			f.run.blocking = map[string]chan struct{}{"gns auth login --env production --device-poll": polled}

			// Act: the daemon exits while the sign-in is awaited.
			f.r.Observe(rejection)
			<-polled
			exit()
			outcome := f.awaitOutcome(t, 1)

			// Assert.
			tc.check(t, f, outcome)
		})
	}
}

func TestObserveIgnoresOutputThatIsNotARefusal(t *testing.T) {
	// Arrange.
	f := newFixture(t, healthyRenewal())

	// Act.
	got := f.r.Observe("lookup gns: no such host")

	// Assert.
	if got || f.run.count("gns auth login --env production --device") != 0 {
		t.Fatalf("Observe() = %v with %v calls, want false and no sign-in", got, f.run.calls)
	}
}

func TestWatchProbesAtOnceThenOnEveryBeat(t *testing.T) {
	// Arrange.
	f := newFixture(t, func(string) (string, int, error) { return "ok", 0, nil })
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- f.r.Watch(ctx) }()

	// Act: the first wait is none at all, the next is the probe's beat.
	if got := <-f.clock.Asked; got != 0 {
		t.Fatalf("first wait = %v, want none", got)
	}
	f.clock.Fire <- time.Time{}
	if got := <-f.clock.Asked; got != ProbeEvery {
		t.Fatalf("second wait = %v, want %v", got, ProbeEvery)
	}
	cancel()

	// Assert.
	if err := <-done; !errors.Is(err, context.Canceled) {
		t.Fatalf("Watch() = %v, want the context's end", err)
	}
	if got := f.run.count("gns whoami"); got != 1 {
		t.Fatalf("probes = %d, want 1", got)
	}
}

func TestRenewalsCountsOnlyCompletedRenewals(t *testing.T) {
	cases := []struct {
		name    string
		handler func(string) (string, int, error)
		want    uint64
	}{
		{"a completed renewal counts", healthyRenewal(), 1},
		{"a failed renewal does not", func(string) (string, int, error) { return "boom", 3, nil }, 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t, tc.handler)
			if got := f.r.Renewals(); got != 0 {
				t.Fatalf("Renewals() before any = %d, want 0", got)
			}

			// Act.
			f.r.Observe(rejection)
			f.awaitOutcome(t, 1)

			// Assert.
			if got := f.r.Renewals(); got != tc.want {
				t.Fatalf("Renewals() = %d, want %d", got, tc.want)
			}
		})
	}
}
