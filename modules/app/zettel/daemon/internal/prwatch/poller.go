package prwatch

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"
	"zettel/daemon/internal/standdown"

	"zettel/logging/logsite"
	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghclient"
	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/untoldnotice"
	"zettel/daemon/internal/watcherhost"
	"zettel/daemon/internal/watcherstore"
)

// The operations this package records under.
const (
	opPoll    = "watcher.prwatch.poll"
	opNotice  = "watcher.prwatch.notice"
	opComment = "watcher.prwatch.comment"
	opFollow  = "watcher.prwatch.follow"
	opLinked  = "watcher.prwatch.linked"
)

// THE WATCHER POLLS IN TWO TIERS (owner ruling, 2026-11-21), each on its
// own loop, so the slow tier never holds the fast one back:
//
//   - the OWNED tier is every pull request an open workspace owns (its
//     owned-link subscription, wsm/pullrequestowner.go), read every
//     DefaultOwnedEvery, each read beside the others' (ownedReadsAtOnce),
//     so its owner stands in the merge queue (deployments.go) within a few
//     seconds of GitHub queueing it: at one tier for every pull request, a
//     poll of seventeen took about 35s, and a pull request GitHub merged
//     82s after queueing it was never drawn (2026-11-19);
//   - the OTHER tier is every other followed pull request, every linked
//     one's state, every followed merge queue and every waited-on workflow
//     run, read every DefaultEvery, one after the other.
//
// THE OWNED LOOP ALONE DELIVERS what is owed, so no two deliveries ever run
// at once and no notice is submitted twice: the other loop wakes it (Wake)
// after each of its polls.

// DefaultEvery is the other tier's cadence between polls (owner ruling,
// 2026-10-30).
const DefaultEvery = 30 * time.Second

// DefaultOwnedEvery is the owned tier's cadence between polls (owner ruling,
// 2026-11-21).
const DefaultOwnedEvery = 5 * time.Second

// DefaultCadence and DefaultOwnedCadence are the two tiers' cadences, slowed
// on the phone hotspot (hotspotpace): every followed pull request, queue and
// run is a `gh` round trip to GitHub per poll, and no running agent turn
// waits on a poll, only the notices it delivers. The owned tier keeps a
// minute there, so a queued pull request's notices still arrive within one.
var (
	DefaultCadence      = hotspotpace.Cadence{Normal: DefaultEvery, OnHotspot: 5 * time.Minute}
	DefaultOwnedCadence = hotspotpace.Cadence{Normal: DefaultOwnedEvery, OnHotspot: time.Minute}
)

// ownedReadsAtOnce is how many owned pull requests one owned poll reads at
// once: each read is a few `gh` calls of about 0.4s each (measured
// 2026-11-21), so a poll lasts about one read however many are owned, while
// the `gh` processes it starts at once stay few.
const ownedReadsAtOnce = 8

// othersWarnAbove is how many pull requests one poll of the other tier may
// read before it is recorded at WARN (owner ruling, 2026-11-21): each is
// read every DefaultEvery, so more means a following nobody ends.
const othersWarnAbove = 50

// BriefNotice is the brief a notice is composed from.
const BriefNotice = "pull-request-notice"

// Store is the part of the Watcher's state the watcher uses (watcherstore).
type Store interface {
	ReconcileFollows(ctx context.Context, now time.Time, ownedTold string) (watcherstore.FollowsReconciled, error)
	LivePullRequestSubscriptions(ctx context.Context) ([]watcherstore.PullRequestSubscription, error)
	WorkspacePullRequestSubscriptions(ctx context.Context, subscriber ids.WorkspaceID) ([]watcherstore.PullRequestSubscription, error)
	SubscribePullRequest(ctx context.Context, sub watcherstore.PullRequestSubscription) (bool, error)
	AdvancePullRequestTold(ctx context.Context, a watcherstore.PullRequestAdvance) (bool, error)
	RecordPullRequestReadFailure(ctx context.Context, pr watcherstore.PullRequestKey, f watcherstore.PullRequestFailure) ([]ids.WorkspaceID, error)
	OwePullRequestNotice(ctx context.Context, subscriber ids.WorkspaceID, pr watcherstore.PullRequestKey, sentences []string) error
	OwedPullRequestNotices(ctx context.Context) ([]watcherstore.PullRequestOwed, error)
	RecordPullRequestNoticeSubmitted(ctx context.Context, subscriber ids.WorkspaceID, pr watcherstore.PullRequestKey, turn ids.TurnID, sentences []string, took int) error
	LiveGithubMergeQueueSubscriptions(ctx context.Context) ([]watcherstore.GithubMergeQueueSubscription, error)
	AdvanceGithubMergeQueueTold(ctx context.Context, a watcherstore.GithubMergeQueueAdvance) (bool, error)
	RecordGithubMergeQueueReadFailure(ctx context.Context, queue watcherstore.GithubMergeQueueKey, f watcherstore.PullRequestFailure) ([]ids.WorkspaceID, error)
	OweGithubMergeQueueNotice(ctx context.Context, subscriber ids.WorkspaceID, queue watcherstore.GithubMergeQueueKey, sentences []string) error
	OwedGithubMergeQueueNotices(ctx context.Context) ([]watcherstore.GithubMergeQueueOwed, error)
	RecordGithubMergeQueueNoticeSubmitted(ctx context.Context, subscriber ids.WorkspaceID, queue watcherstore.GithubMergeQueueKey, turn ids.TurnID, sentences []string, took int) error
	LinkedPullRequests(ctx context.Context) ([]watcherstore.PullRequestKey, error)
	RecordPullRequestState(ctx context.Context, pr watcherstore.PullRequestKey, state watcherstore.PullRequestState, title string, at time.Time) ([]ids.WorkspaceID, error)
	LiveGithubWorkflowRunSubscriptions(ctx context.Context) ([]watcherstore.GithubWorkflowRunSubscription, error)
	RecordGithubWorkflowRunRead(ctx context.Context, run watcherstore.GithubWorkflowRunKey, readAt time.Time) error
	OweGithubWorkflowRunCompletion(ctx context.Context, c watcherstore.GithubWorkflowRunCompletion) (bool, error)
	RecordGithubWorkflowRunReadFailure(ctx context.Context, run watcherstore.GithubWorkflowRunKey, f watcherstore.PullRequestFailure) ([]ids.WorkspaceID, error)
	OweGithubWorkflowRunNotice(ctx context.Context, subscriber ids.WorkspaceID, run watcherstore.GithubWorkflowRunKey, sentences []string) error
	OwedGithubWorkflowRunNotices(ctx context.Context) ([]watcherstore.GithubWorkflowRunOwed, error)
	RecordGithubWorkflowRunNoticeSubmitted(ctx context.Context, subscriber ids.WorkspaceID, run watcherstore.GithubWorkflowRunKey, turn ids.TurnID, sentences []string, took int) error
}

// Deps are the watcher's collaborators.
type Deps struct {
	Store Store
	GH    ghclient.Client
	// Host is the daemon's host service: every notice is submitted through
	// it, and a newer notice supersedes an untold one through it.
	Host watcherhost.Host
	// Briefs loads and splices a brief at use time.
	Briefs watcherhost.BriefLoader
	// GateChecks parses a lifecycle config's gate checks (the daemon's
	// ReadGateChecks); nil is the host's.
	GateChecks GateCheckReader
	Clock      clock.Clock
	// Cadence is the other tier's cadence, OwnedCadence the owned tier's,
	// each paced by Pace.
	Cadence, OwnedCadence hotspotpace.Cadence
	Pace                  *hotspotpace.Pace
	// Deployments is told, after every owned poll, each owned pull request standing
	// in a GitHub merge queue (deployments.go).
	Deployments DeploymentSink
	// Ended is told each workspace one of whose followed pull requests
	// merged or closed, and whether it merged (the daemon's
	// ReportPullRequestEnded).
	Ended func(ctx context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey, merged bool) error
	// Comments is told each comment a subscriber is owed that someone other
	// than the user wrote (comments.go), which raises its desktop banner.
	Comments CommentSink
	// LinksRedrawn is told each workspace a link of which names a pull
	// request whose recorded state changed, so its topbar menu draws the new
	// badge (the daemon's ReportLinksChanged). It is also told each
	// workspace a reconcile took or ended a derived follow of, whose links
	// draw the follow.
	LinksRedrawn func(ctx context.Context, ws ids.WorkspaceID) error
	// Log is the global logger: a pull request is no workspace's.
	Log dlog.Logger
}

// Watcher is the pull-request watcher.
type Watcher struct {
	deps Deps
	// gh is the watcher's one way to GitHub, deps.GH behind its reach
	// (reach.go): no read or write of the watcher's calls deps.GH itself.
	gh     ghclient.Client
	reach  *reach
	reader *reader
	// places is each owned pull request's GitHub merge queue place as its
	// latest successful read found it (deployments.go). Only the owned loop
	// touches it.
	places map[watcherstore.PullRequestKey]*placed
	// linkedResetsAt is when a rate limit a linked pull request's state read
	// ran into resets; no state read is made before it (pollLinked). Only
	// the other loop touches it.
	linkedResetsAt time.Time
	// wake asks the owned loop to deliver what is owed now (Wake); one
	// pending wake stands for any number asked.
	wake chan struct{}
}

// New builds the watcher, refusing a missing collaborator.
func New(deps Deps) (*Watcher, error) {
	switch {
	case deps.Store == nil, deps.GH == nil, deps.Host == nil, deps.Briefs == nil, deps.Clock == nil, deps.Deployments == nil, deps.Ended == nil, deps.Comments == nil, deps.LinksRedrawn == nil, deps.Log == nil:
		return nil, errors.New("prwatch: every collaborator is required")
	case deps.Pace == nil:
		return nil, fmt.Errorf("prwatch: a hotspot pace is required")
	case deps.Cadence.Validate() != nil:
		return nil, fmt.Errorf("prwatch: the cadence: %w", deps.Cadence.Validate())
	case deps.OwnedCadence.Validate() != nil:
		return nil, fmt.Errorf("prwatch: the owned cadence: %w", deps.OwnedCadence.Validate())
	}
	b := &reach{clock: deps.Clock, log: deps.Log}
	gh := reachClient{gh: deps.GH, reach: b}
	if deps.GateChecks == nil {
		deps.GateChecks = hostGateChecks{host: deps.Host}
	}
	return &Watcher{deps: deps, gh: gh, reach: b, reader: newReader(gh, deps.GateChecks), places: map[watcherstore.PullRequestKey]*placed{}, wake: make(chan struct{}, 1)}, nil
}

// Run polls and tells until ctx ends, each tier on its own loop: the other
// tier's on a goroutine of its own, once at once and then every Every; the
// owned tier's on the caller's, once at once and then every OwnedEvery. A
// Wake between owned ticks delivers what is owed at once, on the owned loop,
// so a delivery never runs beside another and no notice is submitted twice.
// Run returns once both loops have stopped.
func (w *Watcher) Run(ctx context.Context) {
	others := make(chan struct{})
	// inflight: joined: Run waits on others before it returns.
	go func() {
		defer close(others)
		_ = w.deps.Pace.Loop(ctx, w.deps.Clock, w.deps.Cadence, w.TickOthers)
	}()
	w.TickOwned(ctx)
	// THE OWNED WAIT IS ARMED AGAIN WHEN THE PACE CHANGES, so leaving the
	// hotspot never waits out its slower interval; a Wake leaves it be.
	arm := func() (<-chan time.Time, <-chan struct{}) {
		changed := w.deps.Pace.Changed()
		return w.deps.Clock.After(w.deps.Pace.Every(w.deps.OwnedCadence)), changed
	}
	next, paced := arm()
	for {
		select {
		case <-ctx.Done():
			<-others
			w.deps.Log.Debug(opPoll, "the pull-request watcher stopped with its context", nil)
			return
		case <-next:
			w.TickOwned(ctx)
			next, paced = arm()
		case <-paced:
			next, paced = arm()
		case <-w.wake:
			w.DeliverNow(ctx)
		}
	}
}

// DeliverNow submits every owed notice without polling: what a Wake runs.
func (w *Watcher) DeliverNow(ctx context.Context) {
	w.deliverOwed(ctx)
}

// TickOwned reconciles the derived follows from the daemon's tables, polls
// every owned pull request once, tells the merge queue where each stands in
// its GitHub merge queue, then submits every notice owed: the owned loop's
// tick.
func (w *Watcher) TickOwned(ctx context.Context) {
	w.Reconcile(ctx)
	if !w.backingOff("owned") {
		w.pollOwned(ctx, newQueueReads(w.gh))
	}
	w.deliverOwed(ctx)
}

// Reconcile derives the owned and followed-workspace follows from the
// daemon's tables now (watcherstore.ReconcileFollows), and redraws the links
// of every workspace whose follow it took or ended. A failure is recorded; the
// next owned tick reconciles again from the same tables.
func (w *Watcher) Reconcile(ctx context.Context) (watcherstore.FollowsReconciled, error) {
	changed, err := w.deps.Store.ReconcileFollows(ctx, w.deps.Clock.Now(), AnchorOnReadTold())
	if err != nil {
		if ctx.Err() == nil {
			w.deps.Log.Error(opFollow, "could not reconcile the derived follows; the next tick reconciles again", dlog.WithCause(nil, err))
		}
		return watcherstore.FollowsReconciled{}, err
	}
	redraw := map[ids.WorkspaceID]bool{}
	for _, c := range append(append(append([]watcherstore.FollowChange{}, changed.Owned...), changed.Ended...), changed.Followed...) {
		redraw[c.Subscriber] = true
	}
	for ws := range redraw {
		if err := w.deps.LinksRedrawn(ctx, ws); err != nil && ctx.Err() == nil {
			w.deps.Log.Error(opFollow, "could not redraw a workspace's links after its derived follows changed", dlog.WithCause(dlog.Context{"workspace": string(ws)}, err))
		}
	}
	return changed, nil
}

// TickOthers polls every followed pull request no open workspace owns, the
// state of every other linked one, and every followed merge queue and
// workflow run once, then wakes the owned loop to deliver what it owed: the
// other loop's tick. A queue both kinds need is
// read once (queueReads). A poll that read more than othersWarnAbove pull
// requests is recorded at WARN.
func (w *Watcher) TickOthers(ctx context.Context) {
	if w.backingOff("others") {
		return
	}
	queues := newQueueReads(w.gh)
	followed, read := w.pollOthers(ctx, queues)
	linked := w.pollLinked(ctx, followed)
	if n := read + linked; n > othersWarnAbove {
		w.deps.Log.Warn(opPoll, "one poll of the pull requests no open workspace owns read more of them than its limit; their followings may outlive their use",
			dlog.Context{"read": n, "followed": read, "linked": linked, "limit": othersWarnAbove, "every": w.deps.Pace.Every(w.deps.Cadence).String()})
	}
	w.pollQueues(ctx, queues)
	w.pollRuns(ctx)
	w.Wake()
}

// backingOff reports whether the watcher is backing off from GitHub with
// its next probe not yet due, recording that TIER's poll is skipped: no poll
// runs then, since every read it made would be refused (reach.go).
func (w *Watcher) backingOff(tier string) bool {
	retryAt, waiting := w.reach.waiting()
	if waiting {
		w.deps.Log.Debug(opPoll, "GitHub cannot be reached; the poll is skipped until the watcher's next probe", dlog.Context{"tier": tier, "retry_at": retryAt})
	}
	return waiting
}

// followedTier is the followed pull requests one tier reads: each one's
// subscriptions, in the order the store answered them.
type followedTier struct {
	byPR  map[watcherstore.PullRequestKey][]watcherstore.PullRequestSubscription
	order []watcherstore.PullRequestKey
}

// readTiers reads every live subscription and splits the pull requests they
// follow into the OWNED tier (an owned-link subscription names it) and the
// OTHER, answering false when the store could not be read.
func (w *Watcher) readTiers(ctx context.Context) (owned, others followedTier, ok bool) {
	subs, err := w.deps.Store.LivePullRequestSubscriptions(ctx)
	if standdown.CutShort(ctx, err) {
		// The Watcher is stopping: no fact about the store.
		w.deps.Log.Debug(opPoll, "the poll stopped with its context", nil)
		return owned, others, false
	}
	if err != nil {
		w.deps.Log.Error(opPoll, "could not read the pull-request subscriptions; nothing is polled this tick", dlog.WithCause(nil, err))
		return owned, others, false
	}
	byPR, order := grouped(subs, func(s watcherstore.PullRequestSubscription) watcherstore.PullRequestKey { return s.PullRequest }, itself[watcherstore.PullRequestSubscription])
	owned.byPR, others.byPR = byPR, byPR
	for _, pr := range order {
		if _, isOwned := ownerOf(byPR[pr]); isOwned {
			owned.order = append(owned.order, pr)
		} else {
			others.order = append(others.order, pr)
		}
	}
	return owned, others, true
}

// readable answers the pull requests of TIER to read now, leaving out each
// one waiting out a spent rate limit, and their merge queue facts.
func (w *Watcher) readable(ctx context.Context, tier followedTier) ([]watcherstore.PullRequestKey, queueFacts) {
	var read, queued []watcherstore.PullRequestKey
	for _, pr := range tier.order {
		if resets, waiting := w.rateLimitWait(tier.byPR[pr]); waiting {
			w.deps.Log.Debug(opPoll, "the rate limit is spent; the pull request is read once it resets", dlog.Context{"pull_request": pr.String(), "resets_at": resets})
			continue
		}
		read = append(read, pr)
		if wantsQueue(tier.byPR[pr]) {
			queued = append(queued, pr)
		}
	}
	return read, w.readQueueFacts(ctx, queued)
}

// pollOwned reads each owned pull request once, up to ownedReadsAtOnce of
// them at once, then advances every subscription to each, one pull request
// after the other on this loop, and tells the merge queue every owned pull
// request standing in a GitHub merge queue.
func (w *Watcher) pollOwned(ctx context.Context, queues *queueReads) {
	owned, _, ok := w.readTiers(ctx)
	if !ok {
		return
	}
	read, facts := w.readable(ctx, owned)
	type result struct {
		snap snapshot
		err  error
	}
	results := make([]result, len(read))
	slots := make(chan struct{}, ownedReadsAtOnce)
	var wg sync.WaitGroup
	for i, pr := range read {
		wg.Add(1)
		slots <- struct{}{}
		// inflight: joined: pollOwned waits on wg before it returns.
		go func() {
			defer wg.Done()
			defer func() { <-slots }()
			results[i].snap, results[i].err = w.readOne(ctx, pr, owned.byPR[pr], facts.ask(pr), queues)
		}()
	}
	wg.Wait()
	for i, pr := range read {
		if ctx.Err() != nil {
			return
		}
		if snap, ok := w.applyRead(ctx, pr, owned.byPR[pr], results[i].snap, results[i].err); ok {
			w.places[pr] = w.placeOf(pr, snap)
		}
	}
	w.tellDeployments(ctx, owned.order, owned.byPR)
}

// pollOthers reads each followed pull request no open workspace owns once,
// one after the other, and advances every subscription to it, answering
// every followed pull request of either tier, read or waiting out a rate
// limit (their states are the polls' to record, never pollLinked's), and how
// many it read.
func (w *Watcher) pollOthers(ctx context.Context, queues *queueReads) (map[watcherstore.PullRequestKey]bool, int) {
	followed := map[watcherstore.PullRequestKey]bool{}
	owned, others, ok := w.readTiers(ctx)
	if !ok {
		return followed, 0
	}
	for _, pr := range append(append([]watcherstore.PullRequestKey{}, owned.order...), others.order...) {
		followed[pr] = true
	}
	read, facts := w.readable(ctx, others)
	for _, pr := range read {
		if ctx.Err() != nil {
			return followed, len(read)
		}
		w.pollOne(ctx, pr, others.byPR[pr], facts.ask(pr), queues)
	}
	return followed, len(read)
}

// pollLinked reads the state of every linked pull request no subscription
// follows (watcherstore.LinkedPullRequests): a reference link, or an owned one whose
// subscription ended or was ended, so its menu row's badge says how it
// stands. FOLLOWED holds the pull requests the polls read. A read that
// fails leaves the recorded state as it stands; the next tick reads again,
// and a spent rate limit is waited out. It answers how many it read.
func (w *Watcher) pollLinked(ctx context.Context, followed map[watcherstore.PullRequestKey]bool) int {
	prs, err := w.deps.Store.LinkedPullRequests(ctx)
	if standdown.CutShort(ctx, err) {
		w.deps.Log.Debug(opLinked, "the linked pull requests' reads stopped with their context", nil)
		return 0
	}
	if err != nil {
		w.deps.Log.Error(opLinked, "could not read the linked pull requests; no state is read this tick", dlog.WithCause(nil, err))
		return 0
	}
	read := 0
	for _, pr := range prs {
		if followed[pr] {
			continue
		}
		if ctx.Err() != nil {
			return read
		}
		fields := dlog.Context{"pull_request": pr.String()}
		if now := w.deps.Clock.Now(); now.Before(w.linkedResetsAt) {
			w.deps.Log.Debug(opLinked, "the rate limit is spent; the linked pull requests' states are read once it resets", dlog.Merge(fields, dlog.Context{"resets_at": w.linkedResetsAt}))
			return read
		}
		read++
		state, title, err := w.reader.readState(ctx, pr)
		if err != nil {
			if ctx.Err() != nil {
				return read
			}
			f := failureOf(err, w.deps.Clock.Now())
			if f.Kind == watcherstore.PullRequestFailureRateLimited {
				w.linkedResetsAt = f.ResetsAt
			}
			// The leaf recorded a GitHub failure itself; this records what it
			// cost. GitHub not being reached is recorded once, by the leaf and
			// the watcher's reach, so each linked pull request's share of it
			// is DEBUG.
			level := dlog.LevelInfo
			if ghclient.NotReached(err) {
				level = dlog.LevelDebug
			}
			w.deps.Log.Log(level, opLinked, logsite.Msg("could not read the linked pull request's state; its badge stands until a later read"),
				dlog.Merge(fields, dlog.Context{"kind": string(f.Kind), "cause": err.Error()}))
			continue
		}
		w.recordState(ctx, pr, state, title)
	}
	return read
}

// recordState records PR's STATE and TITLE as a read just found them, and
// redraws the links of every workspace whose menu the change reaches.
func (w *Watcher) recordState(ctx context.Context, pr watcherstore.PullRequestKey, state watcherstore.PullRequestState, title string) {
	fields := dlog.Context{"pull_request": pr.String(), "state": string(state), "title": title}
	changed, err := w.deps.Store.RecordPullRequestState(ctx, pr, state, title, w.deps.Clock.Now())
	if err != nil {
		if ctx.Err() != nil {
			return
		}
		w.deps.Log.Error(opLinked, "could not record the pull request's state; its links' badges stand until a later read", dlog.WithCause(fields, err))
		return
	}
	if len(changed) == 0 {
		return
	}
	fields["workspaces"] = len(changed)
	w.deps.Log.Info(opLinked, "the pull request's state or title changed; every workspace linking it draws its links again", fields)
	for _, ws := range changed {
		if err := w.deps.LinksRedrawn(ctx, ws); err != nil {
			w.deps.Log.Error(opLinked, "could not draw a workspace's links again after its pull request's state changed",
				dlog.WithCause(dlog.Merge(fields, dlog.Context{"workspace": string(ws)}), err))
		}
	}
}

// rateLimitWait answers when a spent rate limit resets, and true while any
// of SUBS waits on one. A SPENT RATE LIMIT IS WAITED OUT: no read is made
// before GitHub resets it, since every one would be refused.
func (w *Watcher) rateLimitWait(subs []watcherstore.PullRequestSubscription) (time.Time, bool) {
	return w.rateLimitWaitOf(failingOf(subs, func(s watcherstore.PullRequestSubscription) *watcherstore.PullRequestFailure { return s.Failing }))
}

// rateLimitWaitOf is rateLimitWait over the failing stretches of any GitHub
// subscriptions.
func (w *Watcher) rateLimitWaitOf(failing []*watcherstore.PullRequestFailure) (time.Time, bool) {
	for _, f := range failing {
		if f != nil && f.Kind == watcherstore.PullRequestFailureRateLimited && w.deps.Clock.Now().Before(f.ResetsAt) {
			return f.ResetsAt, true
		}
	}
	return time.Time{}, false
}

// wantsQueue reports whether any of SUBS asks for the merge queue.
func wantsQueue(subs []watcherstore.PullRequestSubscription) bool {
	for _, sub := range subs {
		if sub.Events.Has(watcherstore.PullRequestEventMergeQueue) {
			return true
		}
	}
	return false
}

// pollOne reads PR, its merge queue facts when QUEUE is set, and advances
// SUBS, answering the read and whether it succeeded.
func (w *Watcher) pollOne(ctx context.Context, pr watcherstore.PullRequestKey, subs []watcherstore.PullRequestSubscription, queue *queueAsk, queues *queueReads) (snapshot, bool) {
	snap, err := w.readOne(ctx, pr, subs, queue, queues)
	return w.applyRead(ctx, pr, subs, snap, err)
}

// readOne reads PR as SUBS ask for it, and its merge queue facts when QUEUE
// is set. It only reads GitHub, so reads of several pull requests may run at
// once (pollOwned).
func (w *Watcher) readOne(ctx context.Context, pr watcherstore.PullRequestKey, subs []watcherstore.PullRequestSubscription, queue *queueAsk, queues *queueReads) (snapshot, error) {
	checks := false
	for _, sub := range subs {
		checks = checks || sub.Events.Has(watcherstore.PullRequestEventChecks)
	}
	return w.readSnapshot(ctx, pr, checks, queue, queues)
}

// applyRead advances SUBS to a read of PR that answered SNAP, or records
// its failure ERR, answering SNAP and whether the read succeeded.
func (w *Watcher) applyRead(ctx context.Context, pr watcherstore.PullRequestKey, subs []watcherstore.PullRequestSubscription, snap snapshot, err error) (snapshot, bool) {
	fields := dlog.Context{"pull_request": pr.String(), "subscribers": len(subs)}
	if err != nil {
		if ctx.Err() != nil {
			return snap, false
		}
		w.recordFailure(ctx, pr, err, fields)
		return snap, false
	}
	now := w.deps.Clock.Now()
	for _, sub := range subs {
		w.advance(ctx, sub, snap, now)
	}
	w.recordState(ctx, pr, stateOf(snap.PR), snap.PR.Title)
	return snap, true
}

// queueAsk is what a tick read of one pull request's merge queue facts
// found: the facts, or why they could not be read.
type queueAsk struct {
	facts remotePRQueue
	err   error
}

// queueFacts is one tick's reads of the merge queue facts of the pull
// requests that ask for them.
type queueFacts map[watcherstore.PullRequestKey]*queueAsk

// ask is PR's; nil when PR does not ask for the queue.
func (f queueFacts) ask(pr watcherstore.PullRequestKey) *queueAsk { return f[pr] }

// readQueueFacts reads the merge queue facts of PRS, one query per
// repository. A query that fails is every one of its pull requests' failure.
func (w *Watcher) readQueueFacts(ctx context.Context, prs []watcherstore.PullRequestKey) queueFacts {
	out := queueFacts{}
	byRepo, order := grouped(prs, func(pr watcherstore.PullRequestKey) repository { return repository{pr.Owner, pr.Repo} },
		func(pr watcherstore.PullRequestKey) uint32 { return pr.Number })
	for _, repo := range order {
		facts, failures, err := readPRQueues(ctx, w.gh, repo, byRepo[repo])
		for _, n := range byRepo[repo] {
			key := watcherstore.PullRequestKey{Owner: repo.Owner, Repo: repo.Repo, Number: n}
			switch {
			case err != nil:
				out[key] = &queueAsk{err: err}
			case failures[n] != nil:
				out[key] = &queueAsk{err: failures[n]}
			default:
				out[key] = &queueAsk{facts: facts[n]}
			}
		}
	}
	return out
}

// readSnapshot reads PR's lists, its head's checks when CHECKS, and, when
// QUEUE is set, its place in its merge queue, reading the queue through
// QUEUES and its merge group's checks.
func (w *Watcher) readSnapshot(ctx context.Context, pr watcherstore.PullRequestKey, checks bool, queue *queueAsk, queues *queueReads) (snapshot, error) {
	snap, err := w.reader.read(ctx, pr, checks)
	if err != nil || queue == nil {
		return snap, err
	}
	if queue.err != nil {
		return snap, queue.err
	}
	facts := queue.facts
	q := &prQueueSnapshot{Events: facts.Events, Entry: facts.Entry}
	if facts.Entry != nil {
		read, err := queues.get(ctx, watcherstore.GithubMergeQueueKey{Owner: pr.Owner, Repo: pr.Repo, Branch: facts.Base})
		if err != nil {
			return snap, err
		}
		if p, ok := positionOf(read, pr.Number); ok {
			q.Position = &p
		}
		if head := facts.Entry.GroupHead; head != "" {
			if q.GroupChecks, err = w.reader.readChecks(ctx, fmt.Sprintf("repos/%s/%s/commits/%s/check-runs", pr.Owner, pr.Repo, head)); err != nil {
				return snap, err
			}
			// The merge group tests the pull request's head on its base, so
			// the head's config names its gates.
			if q.Gates, err = w.reader.gateChecks(ctx, pr.Owner, pr.Repo, snap.PR.Head); err != nil {
				return snap, err
			}
		}
	}
	snap.Queue = q
	return snap, nil
}

// advance tells SUB what SNAP holds that it was not told.
func (w *Watcher) advance(ctx context.Context, sub watcherstore.PullRequestSubscription, snap snapshot, now time.Time) {
	fields := dlog.Context{"pull_request": sub.PullRequest.String(), "subscriber": string(sub.Subscriber)}
	prev, anchored, err := decodeTold(sub.Told)
	if err != nil {
		// The snapshot is the daemon's own encoding; one it cannot read is a
		// defect, and the subscription cannot be advanced past it.
		w.deps.Log.Error(opPoll, "the subscription's told snapshot is unreadable; it is not advanced", dlog.WithCause(fields, err))
		return
	}
	next, activity := diff(snap, prev, anchored)
	// A SUBSCRIPTION TAKEN WITHOUT A READ IS ANCHORED BY ITS FIRST ONE
	// (FollowFromFirstRead): what is already on the pull request counts as
	// told, exactly as Anchor's read counts it. Only its end is still said.
	if prev.AnchorOnRead {
		activity = nil
	}
	var told []*watcherv1.PullRequestActivity
	for _, a := range activity {
		if sub.Events.Overlaps(eventsOf(a)) {
			told = append(told, a)
		}
	}
	owed := sentencesOf(told)
	end := endOf(snap.PR)
	if end != nil {
		owed = append(owed, endedSentence)
	}
	// A RECOVERY IS NO ACTIVITY: reads that work again are never said, not
	// even as a preface to what the pull request did meanwhile. The advance
	// still runs, so the stored health clears.
	recovered := sub.Failing != nil
	to := encodeTold(next)
	if to == sub.Told && len(owed) == 0 && !recovered {
		return
	}
	applied, err := w.deps.Store.AdvancePullRequestTold(ctx, watcherstore.PullRequestAdvance{
		Subscriber: sub.Subscriber, PullRequest: sub.PullRequest, From: sub.Told, To: to,
		Owed: owed, Status: statusWords(statusProto(snap)), End: end, ReadAt: now})
	fields["owed"], fields["ends"] = len(owed), end != nil
	if err == nil && applied {
		w.bannerComments(ctx, sub.Subscriber, told, fields)
	}
	switch {
	case err != nil:
		w.deps.Log.Error(opPoll, "could not advance the subscription; the next poll reads again", dlog.WithCause(fields, err))
	case !applied:
		w.deps.Log.Info(opPoll, "the subscription moved since it was read; the next poll reads again", fields)
	case end != nil:
		w.deps.Log.Info(opPoll, "the pull request ended; its subscription ended after telling it", fields)
		// AN END CHANGES WHAT THE WORKSPACE'S ROW DRAWS, and a merge may be the
		// last of its owned pull requests, which tells the workspace so;
		// closing it is its own (owner ruling, 2026-11-16). Whatever the
		// subscription's origin: an owned
		// pull request its workspace follows again with narrowed events is
		// followed as `requested`, and the verb judges ownership from the
		// workspace's links.
		if err := w.deps.Ended(ctx, sub.Subscriber, sub.PullRequest, end.Merged); err != nil {
			w.deps.Log.Error(opPoll, "could not act on the end of the workspace's pull request", dlog.WithCause(fields, err))
		}
	case len(owed) > 0:
		w.deps.Log.Info(opPoll, "the pull request's activity is owed to its subscriber", fields)
	case recovered:
		w.deps.Log.Info(opPoll, "the pull request's reads work again and it did nothing meanwhile; its subscriber is told nothing", fields)
	}
}

// recordFailure records a failed read for every subscription to PR.
func (w *Watcher) recordFailure(ctx context.Context, pr watcherstore.PullRequestKey, err error, fields dlog.Context) {
	w.recordReadFailure(ctx, opPoll, "pull request", err, fields,
		func(f watcherstore.PullRequestFailure) ([]ids.WorkspaceID, error) {
			return w.deps.Store.RecordPullRequestReadFailure(ctx, pr, f)
		},
		func(subscriber ids.WorkspaceID, sentences []string) error {
			return w.deps.Store.OwePullRequestNotice(ctx, subscriber, pr, sentences)
		})
}

// recordReadFailure records a failed read of a SUBJECT (`pull request`,
// `merge queue`) through RECORD for every subscription to it.
//
// A READ THE DAEMON COULD NOT MAKE IS TOLD TO NO WORKSPACE (owner ruling,
// 2026-11-10). It is no change of the pull request or the queue, only of the
// daemon's own reach, so it is the daemon's record and the subscription's
// health, never a notice: telling it woke every subscriber on each outage
// with nothing to act on, and the noise had subscribers end their
// subscriptions (2026-11-05), which then missed a review that mattered.
//
// THE ONE EXCEPTION IS A REJECTED CREDENTIAL (owner ruling, 2026-11-13): it
// never heals by waiting, and only the user can renew it, so each
// subscription whose failure BEGINS with it is owed one brief sentence
// through OWE, for its workspace to surface to the user. A failure that
// stands is not told again.
func (w *Watcher) recordReadFailure(ctx context.Context, op, subject string, err error, fields dlog.Context,
	record func(watcherstore.PullRequestFailure) ([]ids.WorkspaceID, error),
	owe func(subscriber ids.WorkspaceID, sentences []string) error) {
	f := failureOf(err, w.deps.Clock.Now())
	began, rerr := record(f)
	if rerr != nil {
		w.deps.Log.With(fields).Error(op, "could not record the {subject}'s failed read", dlog.Context{"subject": subject, "read_error": err.Error(), "cause": rerr.Error()})
		return
	}
	if f.Kind == watcherstore.PullRequestFailureUnauthorized {
		for _, subscriber := range began {
			if oerr := owe(subscriber, []string{credentialRejectedSentence}); oerr != nil {
				w.deps.Log.Error(op, "could not owe a subscriber the notice that GitHub rejected the credentials", dlog.WithCause(dlog.Merge(fields, dlog.Context{"subscriber": string(subscriber)}), oerr))
			}
		}
		w.deps.Log.Info(op, "GitHub rejected the credentials; each subscription whose failure began is owed a notice to surface it", dlog.Merge(fields, dlog.Context{"kind": string(f.Kind), "began": len(began), "cause": err.Error()}))
		return
	}
	// The leaf recorded a GitHub failure itself; this records what it cost,
	// at INFO when a subscription's failure began and at DEBUG while every
	// one's stands, so an outage is recorded once per subscription rather
	// than once per poll.
	if len(began) == 0 {
		w.deps.Log.With(fields).Debug(op, "the {subject} still cannot be read; its subscriptions stay failing", dlog.Context{"subject": subject, "kind": string(f.Kind), "cause": err.Error()})
		return
	}
	w.deps.Log.With(fields).Info(op, "the {subject} could not be read; its subscriptions are failing, and no subscriber is told", dlog.Context{"subject": subject, "kind": string(f.Kind), "began": len(began), "cause": err.Error()})
}

// credentialRejectedSentence is the one sentence a subscriber is owed when
// GitHub rejects Zettel's credentials.
const credentialRejectedSentence = "GitHub rejected Zettel's credentials (401 Bad credentials), so this is no longer followed until the user renews the GitHub token; tell the user in one sentence."

// failureOf is a read's error as the store records it.
func failureOf(err error, now time.Time) watcherstore.PullRequestFailure {
	f := watcherstore.PullRequestFailure{Since: now, Kind: watcherstore.PullRequestFailureUnreachable, Detail: err.Error()}
	if errors.Is(err, ErrNoMergeQueue) {
		f.Kind, f.Detail = watcherstore.PullRequestFailureNotFound, ""
		return f
	}
	var gh *ghclient.Failure
	if errors.As(err, &gh) {
		f.Detail = gh.Message
		switch gh.Kind {
		case ghclient.KindUnauthorized:
			f.Kind, f.Detail = watcherstore.PullRequestFailureUnauthorized, ""
		case ghclient.KindNotFound:
			f.Kind, f.Detail = watcherstore.PullRequestFailureNotFound, ""
		case ghclient.KindRateLimited:
			f.Kind, f.Detail, f.ResetsAt = watcherstore.PullRequestFailureRateLimited, "", gh.ResetsAt
		case ghclient.KindRefused:
			f.Detail = fmt.Sprintf("GitHub refused the read (HTTP %d: %s)", gh.Status, gh.Message)
		}
	}
	return f
}

// deliverOwed submits every owed notice, each saying first what the
// subscriber's superseded notice said.
func (w *Watcher) deliverOwed(ctx context.Context) {
	if !deliverKind(ctx, w, "pull-request", w.deps.Store.OwedPullRequestNotices, pullRequestNotice) {
		return
	}
	if !deliverKind(ctx, w, "merge-queue", w.deps.Store.OwedGithubMergeQueueNotices, githubMergeQueueNotice) {
		return
	}
	deliverKind(ctx, w, "workflow-run", w.deps.Store.OwedGithubWorkflowRunNotices, githubWorkflowRunNotice)
}

// deliverKind submits every notice of one GitHub subscription kind LOAD
// answers, each as NOTICE spells it, answering false when they could not be
// read: the delivery then stops for the tick, and a later one tells them.
func deliverKind[T any](ctx context.Context, w *Watcher, noun string,
	load func(context.Context) ([]T, error), notice func(Store, T) owedNotice) bool {
	owed, err := load(ctx)
	if standdown.CutShort(ctx, err) {
		w.deps.Log.Debug(opNotice, "the delivery stopped with its context", nil)
		return false
	}
	if err != nil {
		w.deps.Log.Error(opNotice, "could not read the owed {noun} notices; none is told this tick", dlog.Context{"noun": noun, "cause": err.Error()})
		return false
	}
	for _, o := range owed {
		w.deliver(ctx, notice(w.deps.Store, o))
	}
	return true
}

// owedNotice is one notice owed to one subscriber, whatever GitHub subject
// it is about: what it was last submitted as, the sentences owed since, and
// how to compose it and record its submission.
type owedNotice struct {
	subscriber ids.WorkspaceID
	// turn and sentences are the last submitted notice; turn is empty when
	// its submission failed.
	turn      ids.TurnID
	sentences []string
	// pending is every sentence owed and not yet submitted, oldest first.
	pending []string
	// status is the subject as it last stood, in words.
	status string
	// label names the subject on the notice's first line.
	label string
	// noun names the notice's kind in records (`pull-request`), and subject
	// what it is about (`pull request`).
	noun, subject string
	// subjectKey is the subject as its records spell it, which the notice's
	// request id is derived from.
	subjectKey string
	// brief and kind are the notice's brief and the kind of follow it is
	// about, which selects its prompt origin in the daemon.
	brief string
	kind  *watcherv1.SubmitNoticeKind
	// fields identify the notice in every record.
	fields dlog.Context
	// record records that TURN said SENTENCES, taking the first TOOK pending
	// ones.
	record func(ctx context.Context, turn ids.TurnID, sentences []string, took int) error
}

// pullRequestNotice is O as the notice delivery submits it.
func pullRequestNotice(store Store, o watcherstore.PullRequestOwed) owedNotice {
	return owedNotice{subscriber: o.Subscriber, turn: o.Turn, sentences: o.Sentences, pending: o.Pending, status: o.Status,
		label: "pull request `" + o.PullRequest.String() + "`", noun: "pull-request", subject: "pull request", subjectKey: o.PullRequest.String(), brief: BriefNotice, kind: watcherhost.KindPullRequest,
		fields: dlog.Context{"subscriber": string(o.Subscriber), "pull_request": o.PullRequest.String()},
		record: func(ctx context.Context, turn ids.TurnID, sentences []string, took int) error {
			return store.RecordPullRequestNoticeSubmitted(ctx, o.Subscriber, o.PullRequest, turn, sentences, took)
		}}
}

// deliver submits N to its subscriber and records what was submitted.
func (w *Watcher) deliver(ctx context.Context, n owedNotice) {
	fields := dlog.Merge(n.fields, dlog.Context{"pending": len(n.pending), "noun": n.noun})
	prev := untoldnotice.Notice{Turn: n.turn, Sentences: n.sentences}
	carried := untoldnotice.Carried(ctx, watcherhost.Holds{Host: w.deps.Host}, w.deps.Log, opNotice, n.subscriber, prev, n.turn != "" || len(n.sentences) > 0, fields)
	sentences := append(append([]string{}, carried...), n.pending...)
	fields["sentences"] = len(sentences)
	turn, failure, err := w.submit(ctx, n, sentences)
	if errors.Is(err, watcherhost.ErrWorkspaceGone) {
		// THE SUBSCRIBER CLOSED: its close ended the subscription, and the
		// sweep deletes the owed notice with it.
		w.deps.Log.Info(opNotice, "the subscriber closed before its notice was told; the notice is dropped", dlog.WithCause(fields, err))
		return
	}
	if err != nil {
		w.deps.Log.Log(dlog.LevelError, opNotice, failure, dlog.WithCause(fields, err))
		// What the superseded notice said is kept to be said again; the
		// pending sentences stay pending for the next tick.
		if len(carried) > 0 {
			if rerr := n.record(ctx, "", carried, 0); rerr != nil {
				w.deps.Log.Error(opNotice, "could not keep the superseded notice's sentences; they are not said again", dlog.WithCause(fields, rerr))
			}
		}
		return
	}
	if err := n.record(ctx, turn, sentences, len(n.pending)); err != nil {
		w.deps.Log.Error(opNotice, "could not record the submitted notice; its sentences may be told again", dlog.WithCause(fields, err))
		return
	}
	w.deps.Log.With(fields).Info(opNotice, "told a subscriber about its {subject}", dlog.Context{"turn": string(turn), "subject": n.subject})
}

// submit composes and submits one notice, answering its turn, or the record a
// failure is written with and why.
//
// ITS REQUEST ID IS WHAT IT SAYS: the subscriber, the subject, the notice it
// supersedes and its sentences. A notice submitted again after a restart,
// before its submission was recorded, says the same and carries the same id,
// so the daemon answers the turn it already queued and tells it once.
func (w *Watcher) submit(ctx context.Context, n owedNotice, sentences []string) (ids.TurnID, logsite.Message, error) {
	turn, err := watcherhost.Composer{Briefs: w.deps.Briefs, Host: w.deps.Host}.Submit(ctx, watcherhost.Notice{
		Workspace: n.subscriber,
		Brief:     n.brief,
		Values: map[string]string{
			"label":    n.label,
			"activity": untoldnotice.Sentences(sentences),
			"status":   n.status,
		},
		Kind:    n.kind,
		Request: watcherhost.RequestID(n.noun+"-notice", string(n.subscriber), n.subjectKey, string(n.turn), watcherhost.Joined(sentences)),
	})
	switch watcherhost.StepOf(err) {
	case watcherhost.StepCompose:
		return "", logsite.Msg("could not compose a {noun} notice; the subscriber is told on a later tick"), err
	case watcherhost.StepSubmit:
		return "", logsite.Msg("could not submit a {noun} notice to its subscriber; it is told on a later tick"), err
	}
	return turn, logsite.Message{}, err
}
