package prwatch

import (
	"context"
	"errors"
	"net/http"
	"sync"
	"time"

	"zettel/daemon/internal/backoff"
	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghclient"
)

// opReach is the operation the watcher's back-off is recorded under.
const opReach = "daemon.prwatch.reach"

// THE WATCHER BACKS OFF WHILE GITHUB CANNOT BE REACHED (2026-11-27: with the
// host's network down, both tiers kept reading every followed pull request
// at their full cadence, about one `gh` call per pull request every 5.5s
// across about 50 of them). Every call the watcher makes goes through one
// reach, so the back-off is the watcher's whole, never one loop's:
//
//   - a call that does not reach GitHub (ghclient.NotReached) begins the
//     back-off, or lengthens it: the next call is made backoffFirst later,
//     each further failed probe doubling the wait up to backoffCap
//     (backoff.Doubling);
//   - until then, every call answers the failure that began it without
//     running `gh`, and each loop skips its poll (waiting), so the outage
//     costs neither calls nor per-pull-request records;
//   - once the wait is over, ONE call probes: while it runs every other is
//     refused, so reads made at once (ownedReadsAtOnce) never all probe;
//   - any call GitHub answers, whatever it answered, ends the back-off, and
//     both loops read at their cadence again.

// backoffFirst is the first wait after GitHub could not be reached: the
// owned tier's cadence, so a blip costs the owned tier no more than one
// poll.
const backoffFirst = DefaultOwnedEvery

// backoffCap is the longest wait between probes. GitHub merges a queued pull
// request as soon as 82s after queueing it (2026-11-19), so a probe at least
// once a minute sees the network back in time to draw its owner in the merge
// queue on the next owned poll.
const backoffCap = time.Minute

// reach is the watcher's state of reaching GitHub.
type reach struct {
	clock clock.Clock
	log   dlog.Logger
	mu    sync.Mutex
	// failure is the call that last failed to reach GitHub; nil while the
	// watcher is not backing off.
	failure *ghclient.Failure
	// failures is how many calls in a row failed to reach GitHub, wait the
	// wait they earned (backoff.Doubling), and retryAt when the next probe
	// may run.
	failures int
	wait     time.Duration
	retryAt  time.Time
	// probing is whether a probe is running.
	probing bool
}

// waiting reports whether the watcher is backing off and its next probe is
// not yet due: a loop skips its poll while it is.
func (b *reach) waiting() (time.Time, bool) {
	b.mu.Lock()
	defer b.mu.Unlock()
	return b.retryAt, b.failure != nil && b.clock.Now().Before(b.retryAt)
}

// admit answers whether a call to METHOD PATH may run now, or the failure it
// answers instead. A call it admits must be ended (end).
func (b *reach) admit(method, path string) *ghclient.Failure {
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.failure == nil {
		return nil
	}
	if !b.probing && !b.clock.Now().Before(b.retryAt) {
		b.probing = true
		return nil
	}
	// The refused call failed for the reason the back-off stands for, so it
	// answers that failure's cause as its own: a subscription's health names
	// the outage, never the back-off.
	return &ghclient.Failure{Kind: ghclient.KindUnreachable, Method: method, Path: path, Message: b.failure.Message}
}

// end records how an admitted call ended: ERR nil or any failure GitHub
// answered ends the back-off, and one that did not reach it begins or
// lengthens the back-off. A call the daemon stopped changes nothing.
func (b *reach) end(ctx context.Context, err error) {
	b.mu.Lock()
	defer b.mu.Unlock()
	probe := b.probing
	b.probing = false
	switch {
	case ctx.Err() != nil:
		return
	case ghclient.NotReached(err):
		if b.failure != nil && !probe {
			// A call admitted before the back-off began, ending after it:
			// the back-off already stands for its failure.
			return
		}
		var f *ghclient.Failure
		errors.As(err, &f)
		began, previous := b.failure == nil, b.wait
		b.failures++
		b.wait = backoff.Doubling(backoffFirst, backoffCap, b.failures)
		grew := !began && b.wait > previous
		b.failure, b.retryAt = f, b.clock.Now().Add(b.wait)
		fields := dlog.Context{"wait": b.wait.String(), "retry_at": b.retryAt, "cause": f.Message}
		switch {
		case began:
			b.log.Info(opReach, "GitHub cannot be reached; the watcher backs off, its polls skipped until a probe reaches it", fields)
		case grew:
			b.log.Info(opReach, "GitHub still cannot be reached; the watcher waits longer before it calls again", fields)
		default:
			b.log.Debug(opReach, "GitHub still cannot be reached; the watcher probes again after its longest wait", fields)
		}
	case b.failure != nil:
		b.log.Info(opReach, "GitHub can be reached again; the watcher polls at its cadence", dlog.Context{"last_wait": b.wait.String()})
		b.failure, b.failures, b.wait, b.retryAt = nil, 0, 0, time.Time{}
	}
}

// reachClient is the watcher's one way to GitHub: GH behind its reach.
type reachClient struct {
	gh    ghclient.Client
	reach *reach
}

func (c reachClient) Get(ctx context.Context, path, etag string) (ghclient.Response, error) {
	return through(ctx, c.reach, http.MethodGet, path, func() (ghclient.Response, error) { return c.gh.Get(ctx, path, etag) })
}

func (c reachClient) Post(ctx context.Context, path string, fields map[string]string) (ghclient.Response, error) {
	return through(ctx, c.reach, http.MethodPost, path, func() (ghclient.Response, error) { return c.gh.Post(ctx, path, fields) })
}

func (c reachClient) GraphQL(ctx context.Context, query string, variables map[string]any) (ghclient.GraphQLResponse, error) {
	return through(ctx, c.reach, http.MethodPost, "graphql", func() (ghclient.GraphQLResponse, error) { return c.gh.GraphQL(ctx, query, variables) })
}

// through makes CALL, a call to METHOD PATH, when R admits it, recording how
// it ended, or answers the failure R refuses it with.
func through[T any](ctx context.Context, r *reach, method, path string, call func() (T, error)) (T, error) {
	if f := r.admit(method, path); f != nil {
		var zero T
		return zero, f
	}
	answer, err := call()
	r.end(ctx, err)
	return answer, err
}
