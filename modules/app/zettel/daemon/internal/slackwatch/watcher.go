// Package slackwatch follows Slack threads for workspaces and fires the
// reaction initiator: the daemon's successor to the gns-sockets plugin.
//
// A SUBSCRIBED THREAD IS FOLLOWED BY ONE WORKER, for as long as its
// subscription stands, through the user's `gns` (gnsclient), by the source
// the subscription chose when it was made (watcherstore.SlackThreadSource): the
// channel's echo pipe, streamed in bounded windows, when GNS keeps one, and
// otherwise a poll of the thread every ThreadPollEvery. GNS keeps no echo
// pipe for a direct message, which its bot is no member of, and offers no
// other stream of one, so a direct message's thread is polled. Every message
// the worker reads is stored as pending with the cursor, in one transaction
// (watcherstore.RecordSlackThreadMessages). The workspace's own posts are dropped
// there, by their nonce.
//
// PENDING MESSAGES ARE TOLD AS ONE DIGEST once the thread has been quiet
// (DueAt): the short quiet period when any is urgent (Urgent), the long one
// otherwise, and never later than the cap from the oldest. The digest is a
// Slack-thread notice the daemon submits (digest.go).
//
// ONE WATCHER STREAMS AND TELLS: the Watcher service is one process, which a
// daemon restart or handover never stops; a restart of its own resumes every
// thread from the durable cursor.
package slackwatch

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"

	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/gnsclient"
	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/watcherhost"
	"zettel/daemon/internal/watcherstore"
)

// The operations this package records under.
const (
	opStream    = "watcher.slackwatch.stream"
	opNotice    = "watcher.slackwatch.notice"
	opVerb      = "watcher.slackwatch.verb"
	opReactions = "watcher.slackwatch.reactions"
)

// StreamWindow is how long one `gns pipe read --follow` runs before the
// worker ends it and starts the next from the durable cursor. It is a
// rotation, not a failure bound: it is what bounds how long a stream that
// hangs without a word goes unnoticed, and what lets the serving daemon hand
// a thread on. The gns-sockets plugin rotated its streams on the same 30s.
const StreamWindow = 30 * time.Second

// ThreadPollEvery is the gap between polls of a thread no echo pipe carries
// (watcherstore.SlackThreadSourceThreadPoll). It is a cadence, not a bound: how late
// a message in such a thread may be read. A third of LowQuiet keeps a
// message's added delay well inside the quiet period its digest waits out
// anyway. Measured 2026-11-24: `gns slack thread --all --oldest` of a direct
// message's thread answered in 1.0s, so a poll keeps one `gns` running about
// a fifteenth of the time; each poll runs under gnsclient.CallBound.
const ThreadPollEvery = 15 * time.Second

// ThreadPollCadence is ThreadPollEvery, slowed to two minutes on the phone
// hotspot (hotspotpace): a polled thread's message then waits at most that
// long, and no running agent turn waits on a poll.
var ThreadPollCadence = hotspotpace.Cadence{Normal: ThreadPollEvery, OnHotspot: 2 * time.Minute}

// FailureBackoff is how long a worker waits after a failed window before the
// next, so a `gns` that fails at once is not run in a tight loop: one window.
const FailureBackoff = StreamWindow

// Store is the part of the Watcher's state the watcher uses (watcherstore,
// slackthreads.go and slackreactions.go).
type Store interface {
	SubscribeSlackThread(ctx context.Context, sub watcherstore.SlackThreadSubscription) (watcherstore.SlackThreadMode, bool, error)
	SetSlackThreadMode(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey, mode watcherstore.SlackThreadMode, resetPosts bool) (watcherstore.SlackThreadMode, error)
	UnsubscribeSlackThread(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey) (bool, error)
	SlackThreadSubscriptions(ctx context.Context) ([]watcherstore.SlackThreadSubscription, error)
	WorkspaceSlackThreadSubscriptions(ctx context.Context, subscriber ids.WorkspaceID) ([]watcherstore.SlackThreadSubscription, error)
	ReserveSlackThreadPost(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey, nonce string, at time.Time) error
	RecordSlackThreadPost(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey, nonce, ts string, counted bool) (int, error)
	SlackThreadPostNonces(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey) ([]string, error)
	RecordSlackThreadMessages(ctx context.Context, r watcherstore.SlackThreadRead) ([]watcherstore.SlackThreadMessage, error)
	RecordSlackThreadStreamFailure(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey, at time.Time, detail string) (bool, error)
	SlackThreadPending(ctx context.Context, subscriber ids.WorkspaceID, thread watcherstore.SlackThreadKey) ([]watcherstore.SlackThreadMessage, error)
	RecordSlackThreadDigest(ctx context.Context, d watcherstore.SlackThreadDigest) error
	SlackReactionSettings(ctx context.Context) (watcherstore.SlackReactionSettings, error)
	MarkSlackReactionFired(ctx context.Context, t watcherstore.SlackReactionTrigger, at time.Time) (bool, error)
	RecordSlackReactionBaseline(ctx context.Context, standing []watcherstore.SlackReactionTrigger, at time.Time) error
	RecordSlackReactionSearch(ctx context.Context, at time.Time) error
}

// LinksPublisher republishes a workspace's links to every view of them (the
// daemon's ReportLinksChanged).
type LinksPublisher interface {
	RepublishLinks(ctx context.Context, ws ids.WorkspaceID) error
}

// Deps are the watcher's collaborators.
type Deps struct {
	Store Store
	GNS   gnsclient.Client
	// Host is the daemon's host service: every digest is submitted through
	// it, and a newer digest supersedes an untold one through it.
	Host watcherhost.Host
	// Briefs loads and splices a brief at use time.
	Briefs watcherhost.BriefLoader
	// NewNonce mints a post's nonce.
	NewNonce func() (string, error)
	// Intakes creates a fired reaction's intake workspace (reactions.go).
	Intakes IntakeCreator
	// Links republishes a workspace's links whenever one of its thread
	// subscriptions starts or ends, so the summary's menu draws a Slack
	// link's "subscribed" badge exactly while the subscription stands.
	Links LinksPublisher
	Clock clock.Clock
	// Pace slows the thread and reaction polls on the phone hotspot
	// (ThreadPollCadence, PollCadence).
	Pace *hotspotpace.Pace
	// Log is the global logger: a thread is no one workspace's.
	Log dlog.Logger
}

// Watcher follows every subscribed thread and runs the reaction initiator.
type Watcher struct {
	deps Deps

	mu sync.Mutex
	// life is Run's context, nil before Run; a worker started by a verb runs
	// under it.
	life context.Context
	// workers are the running workers, by subscription, each with its stop.
	workers map[subKey]context.CancelFunc
	// due is when each subscription's digest is owed.
	due map[subKey]time.Time
	// wake is pinged whenever due changes.
	wake chan struct{}
	// username is the GNS login once read, and loginErr the latest failure
	// to read it.
	username string
	loginErr error
	// polls is the reaction initiator's latest poll, for the status.
	polls PollState
}

// subKey names one subscription.
type subKey struct {
	ws     ids.WorkspaceID
	thread watcherstore.SlackThreadKey
}

func keyOf(sub watcherstore.SlackThreadSubscription) subKey {
	return subKey{ws: sub.Subscriber, thread: sub.Thread}
}

func (k subKey) fields() dlog.Context {
	return dlog.Context{"subscriber": string(k.ws), "thread": k.thread.String()}
}

// New builds the watcher, refusing a missing collaborator.
func New(deps Deps) (*Watcher, error) {
	if deps.Store == nil || deps.GNS == nil || deps.Host == nil || deps.Briefs == nil || deps.NewNonce == nil ||
		deps.Intakes == nil || deps.Links == nil || deps.Clock == nil || deps.Pace == nil || deps.Log == nil {
		return nil, errors.New("slackwatch: every collaborator is required")
	}
	return &Watcher{deps: deps,
		workers: map[subKey]context.CancelFunc{}, due: map[subKey]time.Time{}, wake: make(chan struct{}, 1)}, nil
}

// Run streams every subscribed thread, tells every digest when it is due,
// and polls the reaction initiator, until ctx ends.
func (w *Watcher) Run(ctx context.Context) {
	w.mu.Lock()
	w.life = ctx
	w.mu.Unlock()
	subs, err := w.deps.Store.SlackThreadSubscriptions(ctx)
	if err != nil && ctx.Err() == nil {
		w.deps.Log.Error(opStream, "could not read the Slack-thread subscriptions; none is streamed until one is taken", dlog.WithCause(nil, err))
	}
	for _, sub := range subs {
		w.startWorker(keyOf(sub))
		if sub.Pending > 0 {
			w.reschedule(ctx, keyOf(sub))
		}
	}
	var wg sync.WaitGroup
	wg.Add(1)
	// THE INITIATOR'S POLL LOOP STANDS for Run's life, and Run joins it.
	inflight.Standing(func() {
		defer wg.Done()
		w.runReactions(ctx)
	})
	for {
		wait, ok := w.untilNextDue()
		var timer <-chan time.Time
		if ok {
			timer = w.deps.Clock.After(wait)
		}
		select {
		case <-ctx.Done():
			w.stopWorkers()
			wg.Wait()
			w.deps.Log.Debug(opStream, "the Slack watcher stopped with its context", nil)
			return
		case <-w.wake:
		case <-timer:
		}
		w.FlushDue(ctx)
	}
}

// untilNextDue answers how long until the earliest owed digest, false when
// none is owed.
func (w *Watcher) untilNextDue() (time.Duration, bool) {
	w.mu.Lock()
	defer w.mu.Unlock()
	var next time.Time
	for _, at := range w.due {
		if next.IsZero() || at.Before(next) {
			next = at
		}
	}
	if next.IsZero() {
		return 0, false
	}
	return max(next.Sub(w.deps.Clock.Now()), 0), true
}

// ping wakes Run's loop without blocking.
func (w *Watcher) ping() {
	select {
	case w.wake <- struct{}{}:
	default:
	}
}

// startWorker starts the worker of KEY when Run has started and none runs.
func (w *Watcher) startWorker(key subKey) {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.life == nil || w.workers[key] != nil {
		return
	}
	ctx, cancel := context.WithCancel(w.life)
	w.workers[key] = cancel
	// A THREAD'S STREAM STANDS until its subscription ends or Run's does;
	// what each message it reads causes is counted where it is told.
	inflight.Standing(func() {
		w.work(ctx, key)
		w.mu.Lock()
		delete(w.workers, key)
		w.mu.Unlock()
		cancel()
	})
}

// stopWorker stops KEY's worker, if one runs.
func (w *Watcher) stopWorker(key subKey) {
	w.mu.Lock()
	defer w.mu.Unlock()
	if cancel := w.workers[key]; cancel != nil {
		cancel()
	}
	delete(w.due, key)
}

func (w *Watcher) stopWorkers() {
	w.mu.Lock()
	defer w.mu.Unlock()
	for _, cancel := range w.workers {
		cancel()
	}
}

// work streams KEY's thread window after window until its subscription ends
// or ctx does.
func (w *Watcher) work(ctx context.Context, key subKey) {
	for ctx.Err() == nil {
		sub, ok, err := w.lookup(ctx, key)
		switch {
		case ctx.Err() != nil:
			return
		case err != nil:
			w.deps.Log.Error(opStream, "could not read the subscription; the thread is read again after a window", dlog.WithCause(key.fields(), err))
			w.wait(ctx, FailureBackoff)
			continue
		case !ok:
			w.deps.Log.Debug(opStream, "the subscription ended; its worker stops", key.fields())
			return
		}
		if err := w.FollowOnce(ctx, sub); err != nil {
			w.recordStreamFailure(ctx, key, err)
			w.wait(ctx, FailureBackoff)
			continue
		}
		if sub.Source == watcherstore.SlackThreadSourceThreadPoll {
			_ = w.deps.Pace.Wait(ctx, w.deps.Clock, ThreadPollCadence)
		}
	}
}

// FollowOnce follows SUB's thread once by its source: one window of its
// channel's echo pipe, or one poll of the thread.
func (w *Watcher) FollowOnce(ctx context.Context, sub watcherstore.SlackThreadSubscription) error {
	switch sub.Source {
	case watcherstore.SlackThreadSourceEchoPipe:
		return w.StreamOnce(ctx, sub)
	case watcherstore.SlackThreadSourceThreadPoll:
		return w.PollOnce(ctx, sub)
	}
	// The store refuses to keep or read any other source.
	panic(fmt.Sprintf("slackwatch: the subscription of %s to %s follows by source %q", sub.Subscriber, sub.Thread, sub.Source))
}

// wait waits D or until ctx ends.
func (w *Watcher) wait(ctx context.Context, d time.Duration) {
	select {
	case <-ctx.Done():
	case <-w.deps.Clock.After(d):
	}
}

// lookup reads KEY's subscription, false when it no longer stands.
func (w *Watcher) lookup(ctx context.Context, key subKey) (watcherstore.SlackThreadSubscription, bool, error) {
	subs, err := w.deps.Store.WorkspaceSlackThreadSubscriptions(ctx, key.ws)
	if err != nil {
		return watcherstore.SlackThreadSubscription{}, false, err
	}
	for _, sub := range subs {
		if sub.Thread == key.thread {
			return sub, true, nil
		}
	}
	return watcherstore.SlackThreadSubscription{}, false, nil
}

// login answers the GNS username, reading it once and again after a failure.
func (w *Watcher) login(ctx context.Context) (string, error) {
	w.mu.Lock()
	username := w.username
	w.mu.Unlock()
	if username != "" {
		return username, nil
	}
	username, err := w.deps.GNS.Whoami(ctx)
	w.mu.Lock()
	defer w.mu.Unlock()
	w.username, w.loginErr = username, err
	return username, err
}

// StreamOnce streams SUB's thread for one window, storing every message it
// reads as it arrives, and the window's last cursor at its end. A failure is
// the window's: the messages it read before failing are stored.
func (w *Watcher) StreamOnce(ctx context.Context, sub watcherstore.SlackThreadSubscription) error {
	username, err := w.login(ctx)
	if err != nil {
		return fmt.Errorf("read the gns login: %w", err)
	}
	window, cancel := context.WithTimeout(ctx, StreamWindow)
	defer cancel()
	key := keyOf(sub)
	last, err := w.deps.GNS.Stream(window, gnsclient.PipeFor(username, sub.Thread.Channel), sub.Cursor, sub.Thread.ThreadTS, func(m gnsclient.PipeMessage) {
		w.ingest(ctx, key, []incoming{{TS: m.TS, Author: m.Author, Text: m.Text}}, m.Seq, "")
	})
	if ctx.Err() != nil {
		return nil
	}
	// The window's end advances the cursor past entries that carried no
	// message (an edit, a deletion), which the stream reads and skips.
	if last > sub.Cursor {
		w.ingest(ctx, key, nil, last, "")
	}
	return err
}

// PollOnce reads every message of SUB's thread later than its timestamp
// cursor, storing them with the latest one's timestamp as the cursor. A poll
// that reads nothing writes nothing, unless it ends a failing stretch.
func (w *Watcher) PollOnce(ctx context.Context, sub watcherstore.SlackThreadSubscription) error {
	msgs, err := w.deps.GNS.ThreadAfter(ctx, sub.Thread.Channel, sub.Thread.ThreadTS, sub.CursorTS)
	if ctx.Err() != nil {
		return nil
	}
	if err != nil {
		return err
	}
	if len(msgs) == 0 {
		if sub.FailingSince != nil {
			w.ingest(ctx, keyOf(sub), nil, 0, "")
		}
		return nil
	}
	reads := make([]incoming, len(msgs))
	for i, m := range msgs {
		reads[i] = incoming{TS: m.TS, Author: m.Author, Text: m.Text}
	}
	w.ingest(ctx, keyOf(sub), reads, 0, msgs[len(msgs)-1].TS)
	return nil
}

// incoming is one message a worker read, from either source.
type incoming struct {
	TS, Author, Text string
}

// ingest stores MSGS for KEY as pending with CURSOR (an echo pipe's) or
// CURSORTS (a poll's), and schedules the subscription's digest when any was
// new.
func (w *Watcher) ingest(ctx context.Context, key subKey, msgs []incoming, cursor int64, cursorTS string) {
	now := w.deps.Clock.Now()
	r := watcherstore.SlackThreadRead{Subscriber: key.ws, Thread: key.thread, Cursor: cursor, CursorTS: cursorTS, At: now}
	for _, m := range msgs {
		r.Messages = append(r.Messages, watcherstore.SlackThreadMessage{TS: m.TS, Author: m.Author, Text: m.Text, Urgent: Urgent(m.Text), ReceivedAt: now})
	}
	stored, err := w.deps.Store.RecordSlackThreadMessages(ctx, r)
	if err != nil {
		if ctx.Err() == nil {
			w.deps.Log.Error(opStream, "could not store the thread's messages; the thread is read again from the stored cursor",
				dlog.WithCause(dlog.Merge(key.fields(), dlog.Context{"read": len(msgs), "cursor": cursor, "cursor_ts": cursorTS}), err))
		}
		return
	}
	if len(stored) == 0 {
		return
	}
	w.deps.Log.Debug(opStream, "stored the thread's new messages for the next digest", dlog.Merge(key.fields(), dlog.Context{"stored": len(stored), "cursor": cursor}))
	w.reschedule(ctx, key)
}

// recordStreamFailure records a failed window of KEY. `gns`'s failure is
// recorded by gnsclient; this records the subscription's failing stretch.
func (w *Watcher) recordStreamFailure(ctx context.Context, key subKey, cause error) {
	began, err := w.deps.Store.RecordSlackThreadStreamFailure(ctx, key.ws, key.thread, w.deps.Clock.Now(), cause.Error())
	switch {
	case err != nil && ctx.Err() == nil:
		w.deps.Log.Error(opStream, "could not record the thread's failing stream", dlog.WithCause(key.fields(), err))
	case began:
		w.deps.Log.Info(opStream, "the thread's stream began failing; it is read again each window until it succeeds", dlog.WithCause(key.fields(), cause))
	}
}

// reschedule computes when KEY's digest is owed from its pending messages,
// and wakes Run.
func (w *Watcher) reschedule(ctx context.Context, key subKey) {
	pending, err := w.deps.Store.SlackThreadPending(ctx, key.ws, key.thread)
	if err != nil {
		if ctx.Err() == nil {
			w.deps.Log.Error(opNotice, "could not read the thread's pending messages; its digest is owed at once", dlog.WithCause(key.fields(), err))
			w.schedule(key, w.deps.Clock.Now())
		}
		return
	}
	if len(pending) == 0 {
		return
	}
	w.schedule(key, DueAt(pending))
}

func (w *Watcher) schedule(key subKey, at time.Time) {
	w.mu.Lock()
	w.due[key] = at
	w.mu.Unlock()
	w.ping()
}

// FlushDue tells every digest owed by now.
func (w *Watcher) FlushDue(ctx context.Context) {
	now := w.deps.Clock.Now()
	var owed []subKey
	w.mu.Lock()
	for key, at := range w.due {
		if !at.After(now) {
			owed = append(owed, key)
			delete(w.due, key)
		}
	}
	w.mu.Unlock()
	for _, key := range owed {
		if ctx.Err() != nil {
			return
		}
		if !w.deliver(ctx, key) {
			w.schedule(key, now.Add(LowQuiet))
		}
	}
}
