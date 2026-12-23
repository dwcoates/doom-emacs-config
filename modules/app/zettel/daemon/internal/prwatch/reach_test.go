package prwatch

import (
	"context"
	"errors"
	"fmt"
	"testing"
	"time"

	"zettel/daemon/internal/clock/clocktest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghclient"
	"zettel/daemon/internal/watcherstore"
)

// unreached is a call that got no answer from GitHub.
var unreached = &ghclient.Failure{Kind: ghclient.KindUnreachable, Method: "GET", Path: "repos/o/r/pulls/7", Message: "error connecting to api.github.com"}

// answeringGH answers every call with err, counting the calls.
type answeringGH struct {
	err   error
	calls int
}

func (g *answeringGH) Get(context.Context, string, string) (ghclient.Response, error) {
	g.calls++
	return ghclient.Response{Status: 200}, g.err
}

func (g *answeringGH) Post(context.Context, string, map[string]string) (ghclient.Response, error) {
	g.calls++
	return ghclient.Response{Status: 201}, g.err
}

func (g *answeringGH) GraphQL(context.Context, string, map[string]any) (ghclient.GraphQLResponse, error) {
	g.calls++
	return ghclient.GraphQLResponse{}, g.err
}

// reachRig is one reach over a scripted GitHub and clock.
type reachRig struct {
	gh    *answeringGH
	clock *clocktest.Scripted
	log   *dlog.TestLogger
	b     *reach
	c     reachClient
}

func newReachRig() *reachRig {
	r := &reachRig{gh: &answeringGH{}, clock: clocktest.New(t0), log: dlog.NewTestLogger()}
	r.b = &reach{clock: r.clock, log: r.log}
	r.c = reachClient{gh: r.gh, reach: r.b}
	return r
}

// get makes one GET through the reach.
func (r *reachRig) get() error {
	_, err := r.c.Get(context.Background(), "repos/o/r/pulls/7", "")
	return err
}

// after moves the clock D on.
func (r *reachRig) after(d time.Duration) { r.clock.Set(r.clock.Now().Add(d)) }

func TestACallThatDoesNotReachGitHubBeginsTheBackoff(t *testing.T) {
	// Arrange
	r := newReachRig()
	r.gh.err = unreached

	// Act
	first := r.get()
	second := r.get()

	// Assert
	var f *ghclient.Failure
	if r.gh.calls != 1 || !errors.As(second, &f) || f.Kind != ghclient.KindUnreachable || f.Status != 0 || f.Message != unreached.Message || !errors.Is(first, unreached) {
		t.Fatalf("calls = %d, second = %v; want one call, then the begun failure's cause without a call", r.gh.calls, second)
	}
	retryAt, waiting := r.b.waiting()
	if !waiting || !retryAt.Equal(t0.Add(backoffFirst)) {
		t.Fatalf("waiting = %v until %v, want waiting until %v", waiting, retryAt, t0.Add(backoffFirst))
	}
	rec, ok := dlog.FindRecord(r.log.Records(), dlog.RecordQuery{Level: "info", Operation: opReach,
		Message: "GitHub cannot be reached; the watcher backs off, its polls skipped until a probe reaches it"})
	if !ok || rec.Context["wait"] != backoffFirst.String() || rec.Context["cause"] != unreached.Message {
		t.Fatalf("record = %+v, %v; want the back-off's start naming its wait and cause", rec, ok)
	}
}

func TestAFailedProbeDoublesTheWaitUpToItsCap(t *testing.T) {
	// Arrange
	r := newReachRig()
	r.gh.err = unreached
	_ = r.get()

	// Act: probe each time the wait is over.
	var waits []time.Duration
	for range 6 {
		retryAt, _ := r.b.waiting()
		r.clock.Set(retryAt)
		before := r.clock.Now()
		_ = r.get()
		next, _ := r.b.waiting()
		waits = append(waits, next.Sub(before))
	}

	// Assert
	want := []time.Duration{10 * time.Second, 20 * time.Second, 40 * time.Second, time.Minute, time.Minute, time.Minute}
	if fmt.Sprint(waits) != fmt.Sprint(want) || r.gh.calls != 7 {
		t.Fatalf("waits = %v over %d calls, want %v over 7", waits, r.gh.calls, want)
	}
	if _, ok := dlog.FindRecord(r.log.Records(), dlog.RecordQuery{Level: "info", Operation: opReach,
		Message: "GitHub still cannot be reached; the watcher waits longer before it calls again"}); !ok {
		t.Fatalf("no record of a longer wait: %+v", r.log.Records())
	}
	if recs := dlog.FilterRecords(r.log.Records(), dlog.RecordQuery{Level: "debug", Operation: opReach,
		Message: "GitHub still cannot be reached; the watcher probes again after its longest wait"}); len(recs) != 2 {
		t.Fatalf("%d records of a probe at the longest wait, want 2: %+v", len(recs), r.log.Records())
	}
}

func TestOnlyOneProbeRunsAtOnce(t *testing.T) {
	// Arrange
	r := newReachRig()
	r.gh.err = unreached
	_ = r.get()
	r.after(backoffFirst)

	// Act
	probe := r.b.admit("GET", "repos/o/r/pulls/7")
	other := r.b.admit("GET", "repos/o/r/pulls/8")

	// Assert
	if probe != nil || other == nil || other.Path != "repos/o/r/pulls/8" {
		t.Fatalf("probe = %v, other = %v; want the probe admitted and the other refused for its own path", probe, other)
	}
}

func TestAnyAnswerFromGitHubEndsTheBackoff(t *testing.T) {
	tests := []struct {
		name   string
		answer error
	}{
		{name: "a success", answer: nil},
		{name: "a refusal", answer: &ghclient.Failure{Kind: ghclient.KindNotFound, Status: 404, Message: "Not Found"}},
		{name: "a server error", answer: &ghclient.Failure{Kind: ghclient.KindUnreachable, Status: 502, Message: "upstream"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newReachRig()
			r.gh.err = unreached
			_ = r.get()
			r.after(backoffFirst)
			r.gh.err = tt.answer

			// Act
			_ = r.get()
			_ = r.get()

			// Assert
			if _, waiting := r.b.waiting(); waiting || r.gh.calls != 3 {
				t.Fatalf("waiting = %v after %d calls, want no back-off and every call made", waiting, r.gh.calls)
			}
			rec, ok := dlog.FindRecord(r.log.Records(), dlog.RecordQuery{Level: "info", Operation: opReach, Message: "GitHub can be reached again; the watcher polls at its cadence"})
			if !ok || rec.Context["last_wait"] != backoffFirst.String() {
				t.Fatalf("record = %+v, %v; want the back-off's end naming its last wait", rec, ok)
			}
		})
	}
}

func TestAServerErrorBeginsNoBackoff(t *testing.T) {
	// Arrange
	r := newReachRig()
	r.gh.err = &ghclient.Failure{Kind: ghclient.KindUnreachable, Status: 502, Message: "upstream"}

	// Act
	_ = r.get()
	_ = r.get()

	// Assert
	if _, waiting := r.b.waiting(); waiting || r.gh.calls != 2 {
		t.Fatalf("waiting = %v after %d calls, want no back-off: a 5xx is GitHub's answer", waiting, r.gh.calls)
	}
}

func TestACallTheDaemonStoppedChangesNothingAndFreesTheProbe(t *testing.T) {
	// Arrange
	r := newReachRig()
	r.gh.err = unreached
	_ = r.get()
	r.after(backoffFirst)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	r.gh.err = context.Canceled

	// Act
	_, _ = r.c.Get(ctx, "repos/o/r/pulls/7", "")
	next := r.b.admit("GET", "repos/o/r/pulls/7")

	// Assert
	if retryAt, _ := r.b.waiting(); next != nil || !retryAt.Equal(t0.Add(backoffFirst)) {
		t.Fatalf("next = %v, retry at %v; want the next call to probe and the wait unchanged", next, retryAt)
	}
}

func TestACallAdmittedBeforeTheBackoffBeganDoesNotLengthenIt(t *testing.T) {
	// Arrange: two calls admitted while GitHub was reachable.
	r := newReachRig()
	if r.b.admit("GET", "a") != nil || r.b.admit("GET", "b") != nil {
		t.Fatal("a call was refused while GitHub was reachable")
	}

	// Act: both end without reaching GitHub.
	r.b.end(context.Background(), unreached)
	r.b.end(context.Background(), unreached)

	// Assert
	if retryAt, _ := r.b.waiting(); !retryAt.Equal(t0.Add(backoffFirst)) {
		t.Fatalf("retry at %v, want %v: the second failure is the back-off's own", retryAt, t0.Add(backoffFirst))
	}
}

func TestTheWatcherMakesNoCallWhileItBacksOff(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.subscribe(t, watcherstore.PullRequestEventComment)
	r.gh.set(pathPull(), &ghclient.Failure{Kind: ghclient.KindUnreachable, Message: "no route to host"})
	r.tick()
	calls, records := len(r.gh.calls), len(r.log.Records())

	// Act
	r.tick()

	// Assert
	if got := len(r.gh.calls) - calls; got != 0 {
		t.Fatalf("%d calls while backing off, want none", got)
	}
	skipped := dlog.FilterRecords(r.log.Records()[records:], dlog.RecordQuery{Level: "debug", Operation: opPoll,
		Message: "GitHub cannot be reached; the poll is skipped until the watcher's next probe"})
	if len(skipped) != 2 || skipped[0].Context["tier"] != "others" || skipped[1].Context["tier"] != "owned" {
		t.Fatalf("skipped polls = %+v, want one per tier", skipped)
	}
}

func TestTheWatcherReadsAgainOnceAProbeReachesGitHub(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.subscribe(t, watcherstore.PullRequestEventComment)
	r.gh.set(pathPull(), &ghclient.Failure{Kind: ghclient.KindUnreachable, Message: "no route to host"})
	r.tick()
	r.gh.set(pathPull(), pullJSON("open", false, false, "head1"))
	r.gh.set(pathComments(), mustJSON([]any{commentJSONOf(12, "bob", "back", t0, t0, nil)}))

	// Act
	r.pastBackoff()
	r.tick()

	// Assert
	if told := r.told(); len(told) != 1 || !contains(told[0], "@bob") {
		t.Fatalf("told = %q, want the comment read once GitHub was reached again", told)
	}
}

func TestEveryCallOfTheWatcherGoesThroughItsReach(t *testing.T) {
	calls := map[string]func(c reachClient) error{
		"get": func(c reachClient) error { _, err := c.Get(context.Background(), "repos/o/r/pulls/7", ""); return err },
		"post": func(c reachClient) error {
			_, err := c.Post(context.Background(), "repos/o/r/issues/7/comments", map[string]string{"body": "hi"})
			return err
		},
		"graphql": func(c reachClient) error {
			_, err := c.GraphQL(context.Background(), "query Q { viewer { login } }", nil)
			return err
		},
	}
	for name, call := range calls {
		t.Run(name, func(t *testing.T) {
			// Arrange
			r := newReachRig()
			r.gh.err = unreached

			// Act
			first := call(r.c)
			refused := call(r.c)
			r.after(backoffFirst)
			r.gh.err = nil
			probe := call(r.c)

			// Assert
			if !errors.Is(first, unreached) || !ghclient.NotReached(refused) || probe != nil || r.gh.calls != 2 {
				t.Fatalf("first = %v, refused = %v, probe = %v over %d calls; want the failure, a refusal without a call, then a probe that ends the back-off", first, refused, probe, r.gh.calls)
			}
			if _, waiting := r.b.waiting(); waiting {
				t.Fatal("the back-off stands after a probe GitHub answered")
			}
		})
	}
}
