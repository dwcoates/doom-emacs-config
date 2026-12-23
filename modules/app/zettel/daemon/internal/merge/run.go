package merge

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"
	"zettel/daemon/internal/lifecycleconfig"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
)

// This file is ONE MERGE, from admission to its method.
//
// A MERGE RUNS IN THE WORKSPACE THAT ASKED FOR IT. r.ws is the REQUESTER: its
// feed carries the bubble, its footer and roster row the status, and its own
// session every prompt the merge submits -- the configured before- and
// after-merge prompts, the conflict resolution and the test fixing. What is
// merged is r.subject, which the request's source resolved (subject.go).
//
// THE SHIM THAT RESOLVES A MERGE IS THE REQUESTER'S OWN (owner ruling,
// 2026-09-28, kept by the 2026-09-30 model). Every brief a run submits is
// addressed to r.ws and to nothing else: a run holds no other session address,
// so there is no second shim for anything to reach.
//
// WHAT A MERGE DOES IS ITS REPOSITORY'S DEPLOY CONFIG (deploy.go): its
// pre-deploy hooks, then -- when the config has a local merge -- the rebase
// onto the target's tip, the gate and the non-fast-forward merge commit
// (process.go), then its deploy hook and its post-deploy hooks.

// run is one merge in flight.
type run struct {
	// closed is the workspaces this run's landing closes, read once
	// (run.closings) so the stamp and the teardown close the same ones.
	closed *[]ids.WorkspaceID
	o      *orchestrator
	// ws is the REQUESTING workspace, which the merge runs in.
	ws ids.WorkspaceID
	// source is what the request asked to merge; subject is what it resolved
	// to at admission.
	source  wsm.MergeSource
	subject subject
	// job is the requester's creation job: its deploy hooks. A requester with
	// none (a registered checkout nothing created) supplies no hooks, and its
	// repository's config decides.
	job wsm.CreationJob
	// repo is the queue this merge was admitted from.
	repo wsm.RepoKey
	// repoName is the name of the repository the queue belongs to, the
	// repository label of the run's metrics (repositoryName).
	repoName string
	// lease is the occupancy lease held for the merge's whole duration.
	lease wsm.Lease
	// joined reports that the run is a member of its repository's chain
	// (chain.go), which its one release (releaseSlot) ends. speculative
	// reports that it stands BEHIND the head: it rebases onto the target's tip
	// and tests ahead of its turn, and never moves the target until the
	// pump promotes it. Both are guarded by the orchestrator's mutex.
	joined      bool
	speculative bool
	// leftLine reports that the run's queue entry is gone or going: its merge
	// is over, and only its teardown keeps it in its chain until releaseSlot.
	// It is set BEFORE the entry leaves the line, under the line lock
	// (leaveLine), so the chain's check against a queue it read (extendOnce)
	// leaves the run out on both sides whichever side of that write the read
	// fell. Guarded by o.mu.
	leftLine bool
	// conflictCommit is the commit the run's conflict attempts count on, and
	// conflictAttempts how many it has had in a row (process.go conflict).
	conflictCommit   string
	conflictAttempts int
	// background reports a waiting member's rebase (rebasewaiting.go): it
	// records no progress and settles back into its place in line. Its git
	// runs alone (a conflict it meets steps it aside for the resolving slot)
	// unless resolving: the rebase the resolving-conflicts slot's holder runs
	// for a waiting merge's conflict, whose session resolves it in place.
	background bool
	resolving  bool
	// chainBase is the commit the branch's OWN commits stand on: the tip its
	// last rebase replayed them onto, empty before its first. A rebase replays
	// exactly chainBase..branch, so a merge never carries the commits of a
	// merge ahead of it that did not land. tested is the speculative gate's
	// pass, valid only for the exact tree it passed. fixesUsed counts the
	// fixing attempts the merge made, ahead of its turn or at the head. All
	// three are the run goroutine's own and are recorded in its progress.
	chainBase string
	tested    *testedDoc
	fixesUsed int
	// failedHead is the head the last gate failed on, which the fixing
	// attempt after it is given to fix; empty before a failure and after a
	// pass. A head still there at the next gate committed nothing
	// (testAndFix).
	failedHead string
	// failedArchive is the archive of the gate that failed on failedHead,
	// whose events name the tests it failed (racesOnly); empty with it.
	failedArchive string
	// briefAhead is the workspace of the merge ahead that a speculative step's
	// brief names, the run goroutine's own.
	briefAhead ids.WorkspaceID
	// idling reports the run waits, between steps, for its chain to change:
	// a restart's stop at the next boundary takes it at once. Guarded by the
	// orchestrator's mutex.
	idling bool
	// ctx is the run's own context. An ABANDON cancels it with the cause, so
	// whatever step the run is in stops, and the run ends on the abandoned
	// terminal. cancel is its cancel.
	ctx    context.Context
	cancel context.CancelCauseFunc
	// finished is closed once the run is wholly over, its teardown done. An
	// abandon waits on it, so its caller's answer is the released state.
	finished chan struct{}
	// displaces reports that the USER asked for this merge, which alone lets
	// the admission displace the workspace's turn in flight.
	displaces bool
	// releaseOccupancy drops the shim client's occupancy guard, nil when the
	// workspace merges sessionless.
	releaseOccupancy func()
	// target is the repository's deploy config and where the merge lands in
	// it, read once per run (takeSession).
	target deployTarget
	// deploy is what the deploy stage decided about the runtime's rollout,
	// set by the stage (deployStage) or, unset, decided at the terminal
	// (run.landingDeploy) so the report and the rollout cannot disagree.
	deploy *LandingDeploy
	// rolloutRequested reports that the deploy hook asked for the rollout of
	// this deploy's landing (RollOutLanding). Guarded by mu.
	rolloutRequested bool
	// agenticMu orders the agentic tab's redraws: the run's own settle and an
	// ask's change of the waiting state never interleave, so a settled tab is
	// never drawn live again behind it.
	agenticMu sync.Mutex
	// agentic is the conflict-resolution or fixing round standing live, which
	// an open ask draws waiting on the user. Nil while no such round stands.
	agentic *agenticTab
	// agenticAt is the row the agentic round drawLive last stood is drawn in,
	// guarded by mu; nil before the first.
	agenticAt *agenticRow
	// rebasing, conflicts, testing and fixing are the bubble's one rebasing
	// tab, one resolving-conflicts tab, one tests tab and one fixing-tests tab
	// as last drawn (nested.go), recorded in the progress record. The run's
	// own goroutine mutates them; an ask's redraw reads them only while the
	// agentic round stands, under agenticMu, while the run waits on its turn.
	rebasing  rebaseView
	conflicts parentView
	testing   parentView
	fixing    parentView
	// startedMS is when the run was admitted: the queue tab's end, and the
	// head's clock from then on (frontend.v1.FeedMergeRuntime), which counts
	// only the time the merge has been worked on.
	startedMS int64
	// queuedMS is when the merge was queued: the queue tab's start.
	queuedMS int64
	// headSince is when the run last took its queue's head (takeHeadLocked),
	// zero while it does not hold it. Guarded by the orchestrator's mutex.
	headSince time.Time
	// endExit is how a run that reached its teardown leaves its queue's head
	// (headExitOf), set once by teardown. Guarded by the orchestrator's mutex.
	endExit string
	// displaced is the user turn this merge displaced, captured at admission
	// with the text it carried.
	displaced *Displaced
	// suspending reports that a SUSPENSION took this run away before its
	// terminal -- the daemon's exit, its workspace's transfer or restart, or
	// its queue's pause: from then on the run publishes nothing, records
	// nothing, starts no git, and leaves its lease, queue entry and progress
	// record to whoever resumes it where the record says it stood.
	// suspendedBy names that suspension. Both are set once, together, under
	// the orchestrator's mutex, and only through suspendLocked.
	suspending  bool
	suspendedBy suspension
	// abandonedBy is the cause an abandonment ended this run with (dequeue),
	// empty while none did. It is decided under the orchestrator's mutex
	// against suspending: the first of the two stands.
	abandonedBy AbandonCause
	// executing reports that the run left its queue and began its steps
	// (execute). Until then nothing a restart could lose is in flight: its
	// wait for the workspace to fall free is simply let go. Guarded by the
	// orchestrator's mutex, the same lock a restart's ask is read under.
	executing bool
	// stopAtBoundary is a restart's ask that this run stop at its next STEP
	// BOUNDARY (owner ruling, 2026-10-10): the step in flight -- a test run, a
	// repair turn, a rebase -- finishes, the next step's record is written,
	// and the run lets go there, to resume at exactly that step once the
	// restart finished. Guarded by the orchestrator's mutex.
	stopAtBoundary bool
	// atBoundary is closed once the run stopped at the boundary a restart
	// asked for.
	atBoundary chan struct{}
	// git is the run's gate in front of the daemon's git (gatedgit.go): the
	// drain stops it, and waits for the command in flight, before the exit.
	git *gatedGit
	// prog is the progress record as last written (progress.go); resume is the
	// record a resumed run was rebuilt from, consumed by the step it resumes.
	prog   progressDoc
	resume *progressDoc
	// stoppedTurn is the turn a hard stop of the queue interrupted, read off
	// the record this run resumed from: it outlives the record's consumption
	// (doneResuming), because the step reads its turn's end after it
	// (stoppedByQueue).
	stoppedTurn string
	// queueRound is the ledger round of the QUEUE tab, opened at admission and
	// closed when the run leaves the queue for its first step.
	queueRound tabRound

	mu sync.Mutex
	// rounds counts each tab kind's opened rounds, which is what makes a second
	// pass a second tab.
	rounds map[string]int
	// active is the round opened last: the tab currently live, and when it
	// began. Zero until the queue round opens at admission.
	active tabRound
	// testsRun is the latest tests round, and testsFailed says its gate
	// failed (openTestsRound). Guarded by mu.
	testsRun    tabRound
	testsFailed bool
	// openRounds are the tab rounds whose ledger interval is still open, keyed
	// by roundKey, so an abandon closes exactly those and nothing twice.
	openRounds map[string]tabRound
	// facts are this merge's standing facts, the footer's and the roster's.
	facts footer.MergeFacts
	// stepAt is when the current step began, which the merges waiting behind
	// this one date their "enqueued" line by.
	stepAt time.Time
	// deploying is the run's span on its deploying step, set when the step
	// is left (timeStep) and measured once at its teardown, or handed to its
	// deploy's check (deployingstage.go). Guarded by mu.
	deploying deployingSpan
	// tree is the current attempt's scratch tree, empty between attempts.
	tree string
	// attempts counts the scratch trees made, one per committing attempt.
	attempts int
	// machinery is the merge machinery the branch ALREADY changed when the
	// first repair began, nil until then. A repair that changes more of it is
	// refused (owner ruling, 2026-09-28): the merge must not change the gate
	// that is judging it.
	machinery map[string]bool
}

// agenticRow is the row an agentic round is drawn in, kept so a merge-tab
// interrupt names it: the round's own tab, a conflict resolution's subtab, or
// a fixing attempt's subtab.
type agenticRow struct {
	key   tabKey
	round tabRound
}

// liveAgentic answers the row the live agentic round is drawn in, and false
// when no agentic round stands live: the active round is not the one drawLive
// last stood.
func (r *run) liveAgentic() (tabKey, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.agenticAt == nil || r.agenticAt.round.key() != r.active.key() {
		return tabKey{}, false
	}
	return r.agenticAt.key, true
}

// agenticTab is a live conflict-resolution or fixing round: the round, and
// how its rows are published with the session waiting on the user or not.
type agenticTab struct {
	round   tabRound
	publish func(waiting bool)
}

// settleAgentic lets go of the live agentic tab before its settled row is
// drawn, so no ask redraws it after.
func (r *run) settleAgentic() {
	r.agenticMu.Lock()
	r.agentic = nil
	r.agenticMu.Unlock()
}

// setWaitingOnUser redraws the live agentic tab when the session's asks
// change: waiting on the user, or live again. Nothing stands live: nothing to
// draw.
func (r *run) setWaitingOnUser(waiting bool) {
	r.agenticMu.Lock()
	defer r.agenticMu.Unlock()
	if r.agentic == nil {
		return
	}
	r.o.log(context.Background(), r.ws).Info("daemon.merge.waiting_on_user", "the merge's agent asked or was answered; its tab is redrawn",
		dlog.Context{"workspace": string(r.ws), "tab": r.agentic.round.kind, "round": r.agentic.round.n, "waiting": waiting})
	r.redrawAgentic()
}

// redrawAgentic draws the live agentic tab at the asks standing NOW. Called
// with agenticMu held, so the draws are made in order and each reads the asks
// afresh: the last row drawn always says what the last ask edge left.
func (r *run) redrawAgentic() {
	r.agentic.publish(r.o.deps.Asks.Waiting(r.ws))
}

// tabRound is one opened round of one tab kind, carrying the instant its
// ledger interval began. openTab is the ONLY place one is minted, so every tab
// a run publishes ships the start its own interval recorded, and a round with
// no start cannot be represented.
type tabRound struct {
	kind    string
	n       int
	started time.Time
	// since is when a reopened round went on (openTestsRound), zero for one
	// never reopened.
	since time.Time
}

// key is the round's roundKey.
func (t tabRound) key() string { return roundKey(t.kind, t.n) }

// live is the round's live badge.
func (t tabRound) live() tabState { return tabState{startedMS: t.started.UnixMilli()} }

// settled is the round's settled badge: ended at endedMS, failed with the
// one-line account when failure is set, succeeded otherwise.
func (t tabRound) settled(endedMS int64, failure string) tabState {
	return tabState{startedMS: t.started.UnixMilli(), settled: true, endedMS: endedMS, failure: failure}
}

// activeTab reports the kind of the tab currently live, empty before the
// queue round opens.
func (r *run) activeTab() string {
	return r.activeRound().kind
}

// activeRound reports the round currently live -- its kind, its number and
// when it began -- read whole under one lock, so the queue snapshot's front
// entry never pairs one round's label with another's start. Zero before the
// queue round opens.
func (r *run) activeRound() tabRound {
	r.mu.Lock()
	defer r.mu.Unlock()
	return r.active
}

// openTab opens the next round of one tab kind and records the interval's
// start in the ledger. Tabs are append-only, so opening is always a NEW round
// rather than a reopened tab.
func (r *run) openTab(ctx context.Context, kind string) tabRound {
	started := r.o.deps.Now()
	r.mu.Lock()
	r.rounds[kind]++
	round := tabRound{kind: kind, n: r.rounds[kind], started: started}
	r.active = round
	r.openRounds[round.key()] = round
	if kind == TabTests {
		r.testsRun, r.testsFailed = round, false
	}
	r.mu.Unlock()
	r.recordOpened(ctx, round)
	return round
}

// openTestsRound opens the tests round a gate runs in. ONE RUN IS ALL THE
// TESTING OF ONE STAY IN THE TESTING STATE (owner ruling, 2026-12-22): a gate
// that starts over without a failure -- the target moved, a restart, the
// gate's admission taken back -- goes on in the latest tests round, reopened
// with the start it had, and only the first gate and a rerun after a failed
// one open a new round.
func (r *run) openTestsRound(ctx context.Context) tabRound {
	r.mu.Lock()
	round, failed := r.testsRun, r.testsFailed
	if round.n == 0 || failed {
		r.mu.Unlock()
		return r.openTab(ctx, TabTests)
	}
	round.since = r.o.deps.Now()
	r.testsRun, r.active = round, round
	r.openRounds[round.key()] = round
	r.mu.Unlock()
	r.recordOpened(ctx, round)
	return round
}

// recordOpened records a round just opened, or reopened, in the ledger.
func (r *run) recordOpened(ctx context.Context, round tabRound) {
	if r.exiting() {
		return
	}
	// THE WRITE RECORDS WHAT THE CHECK ABOVE DECIDED, so the run's own
	// cancellation cannot cut it: a cancel arriving between the check and the
	// write (the daemon's drain, an abandon) stops the run's work, and an
	// interval already begun is no work left to stop.
	if err := r.recordInterval(context.WithoutCancel(ctx), wsm.TabInterval{
		Round: round.n, Kind: round.kind, StartedAt: round.started,
	}); err != nil {
		r.tabRecordFailed(ctx, "daemon.merge.tab_open", logsite.Msg("could not record a tab interval"),
			logsite.Msg("could not record a tab interval: the run's context ended under the write"), round, err)
	}
	r.o.log(ctx, r.ws).Debug("daemon.merge.tab_open", "opened a merge tab",
		dlog.Context{"workspace": string(r.ws), "tab": round.kind, "round": round.n, "reopened": !round.since.IsZero()})
}

// openMergeLedger opens LEDGER, WS's merge ledger: the ONE door to
// DB.OpenMergeLedger, which a run's openLedger goes through.
func (o *orchestrator) openMergeLedger(ctx context.Context, ws ids.WorkspaceID, ledger ids.LeaseID) error {
	return o.deps.DB.OpenMergeLedger(ctx, ws, ledger)
}

// openLedger opens the run's merge ledger and continues its tab rounds from
// the rounds the ledger already holds. ONE LEDGER OUTLIVES MANY RUNS: a
// waiting merge's background rebases (rebasewaiting.go) and its run at the
// front all record under the one ledger identity its bubble is drawn from
// (mintLedger), and an interval is keyed by its round and kind. A run that
// numbered its rounds from one again overwrote the earlier runs' intervals of
// the same round (2026-11-09: a merge's rebase at the front replaced the
// rebase it had while waiting), so every round a run opens numbers past every
// round of its kind the ledger holds, and no interval is ever rewritten by
// another run's.
func (r *run) openLedger(ctx context.Context) error {
	if err := r.o.openMergeLedger(ctx, r.ws, r.lease.ID); err != nil {
		return fmt.Errorf("could not open the merge ledger: %w", err)
	}
	ledgers, err := r.o.deps.DB.MergeLedger(ctx, r.ws)
	if err != nil {
		return fmt.Errorf("could not read the merge ledger's rounds: %w", err)
	}
	r.mu.Lock()
	defer r.mu.Unlock()
	for _, ledger := range ledgers {
		if ledger.Lease != r.lease.ID {
			continue
		}
		for _, interval := range ledger.Intervals {
			r.rounds[interval.Kind] = max(r.rounds[interval.Kind], interval.Round)
		}
	}
	return nil
}

// closeTab records a tab interval's end and its outcome. The ledger holds the
// intervals and NOTHING of the content: step history is feed content the
// daemon synthesizes, never a WSM column.
func (r *run) closeTab(ctx context.Context, round tabRound, outcome string) {
	// A SUSPENDED RUN CLOSES NOTHING: the round is still the one the resume
	// continues in.
	if r.exiting() {
		return
	}
	ended := r.o.deps.Now()
	// A CLOSED ROUND IS NO LONGER LIVE, so no ask redraws it: an abandon
	// closes the live agentic round here without settling its row.
	r.agenticMu.Lock()
	if r.agentic != nil && r.agentic.round.key() == round.key() {
		r.agentic = nil
	}
	r.agenticMu.Unlock()
	// THE WRITE RECORDS WHAT THE CHECK ABOVE DECIDED, as openTab's does: the
	// round is already out of openRounds, so an end the run's cancellation
	// cut here would leave the ledger's interval open with nothing left to
	// close it.
	if err := r.recordInterval(context.WithoutCancel(ctx), wsm.TabInterval{
		Round: round.n, Kind: round.kind, StartedAt: round.started, EndedAt: &ended, Outcome: outcome,
	}); err != nil {
		r.tabRecordFailed(ctx, "daemon.merge.tab_close", logsite.Msg("could not record a tab interval's end; the round stays open"),
			logsite.Msg("could not record a tab interval's end; the round stays open: the run's context ended under the write"), round, err)
		return
	}
	// A REOPENED ROUND IS TIMED FOR THIS STRETCH ALONE: its earlier one was
	// observed when it closed.
	from := round.started
	if !round.since.IsZero() {
		from = round.since
	}
	r.o.deps.Meter.ObserveMergeRound(r.repoName, round.kind, outcome, ended.Sub(from))
	// A ROUND LEAVES openRounds ONLY ONCE ITS END IS RECORDED. It used to
	// leave before the write, so an abandon that cancelled the write left its
	// interval open in the ledger for good, since the abandon's own close
	// (closeOpenRounds) no longer saw the round.
	r.mu.Lock()
	delete(r.openRounds, round.key())
	r.mu.Unlock()
}

// recordInterval writes one tab interval to the run's ledger and, once it is
// written, republishes the run's repository queue to the roster, whose head
// draws the front merge's stages from the ledger (ledgerStages). It is the
// ONE writer of the ledger's intervals, so no stage change can reach the
// ledger without reaching the roster.
func (r *run) recordInterval(ctx context.Context, interval wsm.TabInterval) error {
	if err := r.o.deps.DB.RecordTabInterval(ctx, r.lease.ID, interval); err != nil {
		return err
	}
	r.o.publishRosterQueue(ctx, r.repo)
	return nil
}

// tabRecordFailed records a tab interval write that failed: at INFO when the
// run's context ended under it (the daemon's orderly exit suspending the run,
// or an abandon), which the store has already recorded as an abandoned write
// and the run's end settles, and at ERROR when anything else broke it.
func (r *run) tabRecordFailed(ctx context.Context, op string, failed, cut logsite.Message, round tabRound, err error) {
	fields := dlog.Context{"workspace": string(r.ws), "tab": round.kind, "round": round.n}
	recordFailed(r.o.log(ctx, r.ws), op, failed, cut, fields, err)
}

// recordFailed records a step that answered err, at the level its cause
// earns: a context ending under it is the step's caller going away (an
// abandon, the daemon's exit, a request that ended) and records at INFO as
// cut; anything else broke it and records at ERROR as failed. The error is
// stamped on a copy of fields.
func recordFailed(log dlog.Logger, op string, failed logsite.Message, cut logsite.Message, fields dlog.Context, err error) {
	stamped := make(dlog.Context, len(fields)+1)
	for k, v := range fields {
		stamped[k] = v
	}
	stamped["error"] = err.Error()
	ctxend.Log(err, log, dlog.LevelInfo, op, cut, failed, stamped)
}

// recordFailedUnder is recordFailed for a step run under CTX: only CTX's own
// ending under the error (cutUnder) records at INFO as cut, so a cancellation
// that reached the step from anywhere else records at ERROR as failed.
func recordFailedUnder(ctx context.Context, log dlog.Logger, op string, failed, cut logsite.Message, fields dlog.Context, err error) {
	stamped := withField(fields, "error", err.Error())
	if cutUnder(ctx, err) {
		log.Log(dlog.LevelInfo, op, cut, stamped)
		return
	}
	log.Log(dlog.LevelError, op, failed, stamped)
}

// address stands one tab row as where the merge's OWN turns draw: the prompt
// queue records it on each turn the merge submits (a merge origin), so that
// turn's rows land on the merge sub-feed, parented to that row, and NOWHERE
// ELSE (owner ruling, 2026-10-01). A configured prompt's turn draws in its
// tab, a conflict resolution's in its subtab of the resolving-conflicts tab,
// and a fixing attempt's in its subtab of the fixing-tests tab. A turn the user sends while the merge runs is not the
// merge's and draws on the main feed. The feed resolver is merge-agnostic and
// applies the address without knowing what a merge is.
func (r *run) address(key tabKey) {
	if r.exiting() {
		return
	}
	ref := tabRef(r.ws, r.lease.ID, key)
	r.o.deps.Feed.SetOutputAddress(r.ws, &wsm.OutputAddress{Feed: mergeFeed(r.lease.ID), Parent: &ref})
}

// withdrawOutput withdraws the standing output address: no turn opened from
// here on is the merge's.
func (r *run) withdrawOutput() {
	r.o.deps.Feed.SetOutputAddress(r.ws, nil)
}

// upsert publishes one top-level tab round's row, labelled for its round.
//
// A SUSPENDED RUN DRAWS NOTHING, as publish says.
func (r *run) upsert(round tabRound, tab *frontendv1.FeedMergeTab) {
	if r.exiting() {
		return
	}
	r.o.publishRoundTab(r.ws, r.lease.ID, round.kind, round.n, tab)
}

// publish publishes one labelled tab row under KEY.
//
// A SUSPENDED RUN DRAWS NOTHING. Whatever its step does on the way out -- a
// git the gate refused, a wait the exit cut -- is no outcome of the merge, so
// the bubble stays exactly as it stood at the run's last stopping point, and
// the resumed run carries on drawing it from there.
func (r *run) publish(key tabKey, tab *frontendv1.FeedMergeTab) {
	if r.exiting() {
		return
	}
	r.o.publishTab(r.ws, r.lease.ID, key, tab)
}

// head publishes the bubble's head row with the state arm in force. THE CLOCK
// RUNS FROM THE RUN'S ADMISSION: once a merge leaves the queue, its head shows
// only the time it has been worked on.
func (r *run) head(result any) {
	if r.exiting() {
		return
	}
	r.o.publishHead(r.ws, r.lease.ID, r.label(), r.startedMS, result, headRun)
}

// label is the bubble's head line: what is merged, and where to. A run that
// ends before it resolved its subject (an admission that failed) knows
// neither, so its line is the workspace's own id (unreadLine).
func (r *run) label() branchLine {
	r.mu.Lock()
	defer r.mu.Unlock()
	if r.subject.targetLabel() == "" {
		return unreadLine(r.ws)
	}
	return branchLineOf(r.subject.branch, r.subject.targetLabel())
}

// runAdmitted is one admitted merge, from its start to its end: the run, then
// the release of everything it held. It answers the error the run ended on.
//
// A RUN THE DAEMON'S EXIT SUSPENDED DID NOT FAIL: its step's error is the exit
// taking it away, which its suspension already recorded, so the pump is told
// nothing went wrong.
//
// A RUN ITS ABANDONMENT ENDED DID NOT FAIL EITHER: its step's error is the
// cancel the abandonment sent, and the abandoned terminal already recorded
// why and released the run. A cause that requeues leaves the entry waiting at
// its place, which the pump would otherwise read as a merge stranded at its
// admission and stop on (2026-12-14: a merge put back at its cold gate stopped
// its repository's pump at ERROR on "context canceled").
func (o *orchestrator) runAdmitted(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID) error {
	r, err := o.start(ctx, repo, ws)
	if r == nil {
		return err
	}
	if r.exiting() || r.endedAbandoned() {
		err = nil
	}
	close(r.finished)
	return err
}

// start admits one workspace's merge: it takes the lease and the occupancy,
// opens the ledger, captures the displaced turn when the user asked for the
// merge, resolves what is merged, and runs the method the target selects. It
// answers the run, nil when it failed before one existed.
func (o *orchestrator) start(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID) (*run, error) {
	const op = "daemon.merge.start"
	o.mu.Lock()
	doc, resuming := o.resumes[ws]
	delete(o.resumes, ws)
	o.mu.Unlock()
	if resuming {
		return o.startResumed(ctx, repo, ws, doc)
	}
	log := o.log(ctx, ws)
	entry, err := o.entryOf(ctx, repo, ws)
	if err == nil {
		// THE HEAD'S CLOCK RUNS FROM WHEN THE MERGE WAS QUEUED
		// (frontend.v1.FeedMergeRuntime), the same instant every drawing of
		// the head ships, so the clock never restarts between phases.
		_, err = enqueuedMS(entry)
	}
	if err != nil {
		o.releaseRepoLockIfIdle(ctx, repo)
		log.Error(op, "could not read what the merge lands", dlog.Context{"workspace": string(ws), "error": err.Error()})
		return nil, err
	}
	job, _, err := o.deps.DB.CreationJob(ctx, ws)
	if err != nil {
		o.releaseRepoLockIfIdle(ctx, repo)
		log.Error(op, "could not read the requester's creation job", dlog.Context{"workspace": string(ws), "error": err.Error()})
		return nil, err
	}
	// THE OCCUPANCY IS TAKEN UNDER THE LEDGER IDENTITY minted when the merge
	// was put in line, so the queued bubble and the running one are one bubble.
	// THE LEASE HOLDS what the user submits while the merge runs; a prompt
	// held under it keeps the requester open past the landing
	// (wsm.bindMergeHold, readKeepOpen). admitFront took it before it
	// admitted the merge, so an admitted head always has one.
	o.mu.Lock()
	lease, leased := o.headLeases[ws]
	delete(o.headLeases, ws)
	o.mu.Unlock()
	if !leased {
		panic(fmt.Sprintf("merge: the admitted head %s was started with no lease taken for it", ws))
	}
	// EVERY PROMPT ALREADY HELD NOW WAITS FOR THE MERGE: the restamp binds
	// each to it (wsm.bindMergeHold), so the requester stays open for them as
	// for a prompt submitted during the merge.
	o.deps.Queue.OnLeaseChanged(ws)
	runCtx, cancel := context.WithCancelCause(ctx)
	o.mu.Lock()
	displaces := o.displaces[ws]
	delete(o.displaces, ws)
	o.mu.Unlock()
	r := o.newRun(runCtx, cancel, repo, ws, entry.EnqueuedAt.UnixMilli())
	r.source, r.job, r.lease, r.displaces = entry.Source, job, lease, displaces
	r.startedMS = o.deps.Now().UnixMilli()
	return r, r.admit(runCtx)
}

// newRun builds one run of a workspace's merge, with nothing about it read
// yet but QUEUEDMS, when it was queued: the shape a fresh admission, a resume
// and a speculative start share. The queue instant is the constructor's to
// take, so no run publishes a merge counted from the epoch (checkQueuedAt): a
// waiting member's rebase once built its run without one.
func (o *orchestrator) newRun(ctx context.Context, cancel context.CancelCauseFunc, repo wsm.RepoKey, ws ids.WorkspaceID, queuedMS int64) *run {
	return o.buildRun(ctx, cancel, repo, ws, queuedMS)
}

// newBackgroundRun builds a waiting member's rebase (rebasewaiting.go): a
// run that never tests.
func (o *orchestrator) newBackgroundRun(ctx context.Context, cancel context.CancelCauseFunc, repo wsm.RepoKey, ws ids.WorkspaceID, queuedMS int64) *run {
	r := o.buildRun(ctx, cancel, repo, ws, queuedMS)
	r.background = true
	return r
}

// buildRun is the run newRun and newBackgroundRun share.
func (o *orchestrator) buildRun(ctx context.Context, cancel context.CancelCauseFunc, repo wsm.RepoKey, ws ids.WorkspaceID, queuedMS int64) *run {
	return &run{
		o: o, ws: ws, repo: repo, repoName: o.repositoryName(ctx, repo), queuedMS: queuedMS,
		ctx: ctx, cancel: cancel, finished: make(chan struct{}), atBoundary: make(chan struct{}),
		rounds:     map[string]int{},
		openRounds: map[string]tabRound{},
		git:        newGatedGit(o.deps.Git, o.deps.Now),
	}
}

// entryOf reads a queued merge's queue entry: what it lands, and when it was
// queued.
func (o *orchestrator) entryOf(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID) (wsm.MergeQueueEntry, error) {
	entries, err := o.deps.DB.MergeQueue(ctx, repo)
	if err != nil {
		return wsm.MergeQueueEntry{}, err
	}
	for _, entry := range entries {
		if entry.Workspace == ws {
			return entry, nil
		}
	}
	return wsm.MergeQueueEntry{}, fmt.Errorf("merge: no queue entry of %s stands in %s: %w", ws, repo, errNoQueueEntry)
}

// errNoQueueEntry is entryOf's answer for a workspace with no entry in the
// queue it named.
var errNoQueueEntry = errors.New("merge: no such queue entry")

// admit is start's body once the run exists: every failure from here ends the
// run through its one classification (end).
func (r *run) admit(ctx context.Context) error {
	const op = "daemon.merge.start"
	o, ws := r.o, r.ws
	log := o.log(ctx, ws)
	o.register(r)
	subject, err := o.resolveSubject(ctx, r)
	if err != nil {
		r.end(ctx, fmt.Errorf("could not resolve what the merge lands: %w", err))
		return err
	}
	r.mu.Lock()
	r.subject = subject
	r.mu.Unlock()
	if err := r.takeSession(ctx); err != nil {
		r.end(ctx, err)
		return err
	}
	// THE MERGE BEHIND A HEAD JOINS AS SOON AS THE HEAD KNOWS ITS DEPLOY
	// (race.go): it races the head from master's tip, so it waits on none of
	// the head's steps, but whether the queue races at all is the deploy
	// config the head just read (racesIn).
	o.extendChain(context.WithoutCancel(ctx), r.repo)
	if err := r.openLedger(ctx); err != nil {
		r.end(ctx, err)
		return err
	}
	// THE TURN IN FLIGHT IS DISPLACED ONLY FOR THE USER'S OWN ASK. An agent's
	// ask was put in line only once its turn ended, and nothing is marked for
	// resubmission.
	if r.displaces {
		if displaced, captured, err := o.deps.CaptureDisplaced(ctx, ws); err != nil {
			r.end(ctx, fmt.Errorf("could not capture the displaced turn: %w", err))
			return err
		} else if captured {
			r.displaced = &displaced
		}
	} else {
		log.Debug(op, "the merge was not asked for by the user; the turn in flight is waited for, never displaced",
			dlog.Context{"workspace": string(ws), "lease": string(r.lease.ID)})
	}
	// THE TEST SEAM, NIL IN PRODUCTION. See Deps.PauseAfterCapture.
	if o.deps.PauseAfterCapture != nil {
		o.deps.PauseAfterCapture(ctx, ws)
	}

	// THE QUEUE IS A TAB. The merge is the one being worked on now, so it is
	// no longer counted among the waiting. Its ledger interval opens here; its
	// row is redrawn by the queue republish below.
	r.queueRound = r.openTab(ctx, TabQueue)
	// THE MERGE HOLDS THE WORKSPACE BUT HAS NOT STARTED: purple, still
	// `merge_queued` on the roster, until the workspace falls free (owner
	// rulings, 2026-10-08 and 2026-10-13). The lease above already holds every prompt.
	r.setStep(ctx, footer.StepAwaitingFree, nil)
	// THE FIRST RECORD IS WRITTEN BEFORE ANY STEP ACTS: from here on a
	// restart resumes this merge rather than starting it again. It follows
	// the step's facts, so a resume draws the footer on the step it names.
	if err := r.checkpoint(ctx, TabQueue, nil); err != nil {
		r.end(ctx, err)
		return err
	}
	if err := o.republishQueue(ctx, r.repo); err != nil {
		r.end(ctx, fmt.Errorf("could not publish the queue: %w", err))
		return err
	}
	log.Info(op, "admitted a merge; it holds the workspace and starts once the workspace is free", dlog.Context{
		"workspace": string(ws), "repo": string(r.repo), "lease": string(r.lease.ID),
		"source": r.source.Kind.String(), "branch": subject.branch, "worktree": subject.dir, "target": subject.targetDir,
		"local_merge": r.target.localMerge() != nil, "to_main": r.target.toMain, "displaces": r.displaces,
	})
	if err := r.awaitWorkspacesFree(ctx); err != nil {
		r.end(ctx, err)
		return err
	}
	if err := r.place(ctx); err != nil {
		r.end(ctx, err)
		return err
	}
	return r.execute(ctx)
}

// place STARTS the merge once the workspace is free: its bubble, drawn pinned
// to the feed's bottom since the merge was queued (publishHead), is restated,
// and the queue republished so the queue tab settles at this start.
//
// THE BUBBLE STANDS LAST WHILE THE MERGE IS IN FLIGHT because it is PINNED
// (frontend.v1 FeedRowOrder.pinned), not because nothing is drawn after it: a
// turn or detached work the workspace still runs while the merge waits draws
// above the bubble, and the bubble settles where it stands when the merge
// resolves (owner ruling, 2026-10-10).
func (r *run) place(ctx context.Context) error {
	if r.exiting() {
		return nil
	}
	r.head(headMerging)
	if err := r.o.republishQueue(ctx, r.repo); err != nil {
		return fmt.Errorf("could not publish the queue: %w", err)
	}
	r.o.log(ctx, r.ws).Info("daemon.merge.start", "the workspace is free; the merge starts in the bubble pinned at the feed's bottom", dlog.Context{
		"workspace": string(r.ws), "lease": string(r.lease.ID),
	})
	return nil
}

// takeSession reads the target repository's deploy config and takes the
// session's occupancy guard: what a run holds of its workspace before its
// first step, whether admitted fresh or resumed.
//
// THE CONFIG IS READ ONCE PER RUN, here, so every stage of one deploy reads
// the same config; a resumed run reads it again, as a new deploy would.
func (r *run) takeSession(ctx context.Context) error {
	target, err := r.o.deployTargetFor(ctx, r.ws, r.subject.targetDir)
	if err != nil {
		return fmt.Errorf("could not read the repository's deploy config: %w", err)
	}
	r.mu.Lock()
	r.target = target
	r.mu.Unlock()
	release, ok, err := r.o.deps.Occupy(r.ws, holderMerge)
	if err != nil {
		return fmt.Errorf("could not take the session's occupancy: %w", err)
	}
	if ok {
		r.releaseOccupancy = release
	}
	return nil
}

// awaitWorkspacesFree holds a merge leaving its queue until every workspace it
// drives is free: the requester, and another workspace whose worktree it
// rebases in.
func (r *run) awaitWorkspacesFree(ctx context.Context) error {
	if err := r.awaitFree(ctx, r.ws); err != nil {
		return err
	}
	if r.subject.other != "" {
		return r.awaitFree(ctx, r.subject.other)
	}
	return nil
}

// awaitFree holds an admitted merge until one workspace is free: no turn in
// flight and no live detached work -- the requester, whose session the merge
// drives, and another workspace whose worktree it rebases in.
//
// THE MERGE WAITS; IT NEVER KILLS. Detached work ends only by its own per-task
// stop or a forced kill the user explicitly asked for, so the merge waits, on
// the same watcher-driven freeness the rollout's relaunch waits on, for as
// long as the work runs.
//
// A wait that ends without the workspace falling free is returned, never
// swallowed; the caller records it once, as an abort or a stop.
func (r *run) awaitFree(ctx context.Context, ws ids.WorkspaceID) error {
	const op = "daemon.merge.await_free"
	log := r.o.log(ctx, r.ws)
	fields := dlog.Context{"workspace": string(r.ws), "awaited": string(ws), "lease": string(r.lease.ID)}
	if r.o.deps.Freeness.Free(ws) {
		log.Debug(op, "the workspace is free; the merge proceeds", fields)
		return nil
	}
	// WHAT IT WAITS ON IS DRAWN: the footer reads the awaited workspace's turn
	// and live work from its own state, so the step names the workspace and
	// the footer keeps the rest current.
	var awaitedName string
	if ws != r.ws {
		name, err := r.o.workspaceName(ctx, op, ws)
		if err != nil {
			return err
		}
		awaitedName = name
	}
	r.setStep(ctx, footer.StepAwaitingFree, func(f *footer.MergeFacts) {
		if ws != r.ws {
			f.AwaitOther = ws
			f.AwaitOtherName = awaitedName
		}
	})
	fields["blockers"] = r.o.deps.Freeness.Blockers(ws)
	log.Info(op, "the merge waits for the workspace's turn and detached work to end; nothing is stopped to hurry it", fields)
	if err := r.o.deps.Freeness.AwaitFree(ctx, ws); err != nil {
		return fmt.Errorf("the workspace %s never fell free (waiting on %v): %w", ws, r.o.deps.Freeness.Blockers(ws), err)
	}
	log.Info(op, "the workspace fell free; the merge proceeds", fields)
	return nil
}

// roundKey addresses one tab round.
func roundKey(kind string, round int) string { return fmt.Sprintf("%s/%d", kind, round) }

// execute runs the method the source and the target select, and lands
// whatever end it reaches on the one terminal path.
func (r *run) execute(ctx context.Context) error {
	// THE STEPS BEGIN HERE, and a restart that asked before them is answered
	// here: the record already stands at the queue, which is the boundary.
	if r.beginSteps() {
		r.end(ctx, errMergeStopping)
		return errMergeStopping
	}
	// The run leaves the queue here: the wait is over and the first step
	// begins, so the queue interval ends. A run resumed past its queue left it
	// before the restart.
	if !r.resumingPast(TabQueue) {
		r.doneResumingAt(TabQueue)
		r.closeTab(ctx, r.queueRound, "succeeded")
	}
	outcome, err := r.method(ctx)
	if err != nil {
		r.end(ctx, err)
		return err
	}
	// THE TERMINAL IS NOT THE STEP'S TO CANCEL. An abandon arriving once the
	// run has concluded changes nothing: the landing or failure is recorded
	// whole.
	return r.finish(context.WithoutCancel(ctx), outcome)
}

// end is the ONE classification of a run that stopped short of its own
// conclusion, and every such stop comes through it: an ABANDON (the run's
// context carries the abandon cause), a git THIS daemon cancelled, and
// everything else -- a real failure, in the area "other". Each takes the one
// teardown, on a context the stop itself cannot cancel.
func (r *run) end(ctx context.Context, err error) {
	settle := context.WithoutCancel(ctx)
	// THE DAEMON'S EXIT ENDS NOTHING. A run the exit took away -- its gate
	// refused the next git, or its wait was cut -- is suspended for the next
	// boot to resume, whatever error its step returned on the way out.
	if r.exiting() {
		r.suspend(settle, err)
		return
	}
	if cause := r.abandonedFor(); cause != "" {
		r.abandonTerminal(settle, cause)
		return
	}
	if r.stopped(settle, err) {
		return
	}
	// A WORKSPACE PARKED AT ITS COLD GATE refuses the merge's prompt by the
	// gate's own name: that is the user's state to answer, never a fault of
	// the merge's (2026-11-17 16:22: pr-merged-notice-not-close-merge, cold
	// at 839,928 tokens, recorded as a merge fault at ERROR). The merge fails
	// at INFO, naming the gate, and is requeued once the gate is answered.
	var gated *promptqueue.ColdGateRefusal
	if errors.As(err, &gated) {
		r.coldGated(settle, gated)
		return
	}
	r.abort(settle, err.Error())
}

// coldGated ends a run whose workspace's session refused its prompt at the
// cold gate: a failed merge in the area "other", recorded at INFO, whose
// summary tells the user to answer the gate and requeue.
func (r *run) coldGated(ctx context.Context, gated *promptqueue.ColdGateRefusal) {
	r.enterTerminal(terminalOwedFailed)
	defer r.leaveTerminal()
	summary := "the workspace is parked at its cold gate (" + gated.Detail + "); answer the gate, then requeue the merge"
	r.o.log(ctx, r.ws).Info("daemon.merge.cold_gated", "a merge needed the workspace's session, which is parked at its cold gate; it fails for the user to answer the gate", dlog.Context{
		"workspace": string(r.ws), "lease": string(r.lease.ID), "detail": gated.Detail})
	r.teardown(ctx, outcome{failed: summary, area: footer.FailedOther}, func() {
		r.failedTerminal(ctx, summary, footer.FailedOther)
	})
}

// outcome is how a method ended.
type outcome struct {
	// landed is the commit the target now carries, empty when nothing landed
	// locally.
	landed string
	// target is the branch the landing moved, or the one that already carried
	// the source (alreadyOn); empty when nothing landed.
	target string
	// commits are what the merge brought in, for the self-reload's classifier.
	commits []gitclient.Commit
	// failed is the failure's one-line account, empty on success; area is
	// where it failed.
	failed string
	area   footer.MergeFailedArea
	// abandoned is the cause a RUNNING merge was taken out for, empty unless
	// it was.
	abandoned AbandonCause
	// alreadyOn names the target branch a source branch was ALREADY
	// contained in: the merge concludes as merged with nothing to land.
	alreadyOn string
	// version is the version tag the landing created, nil when the merge
	// carried no increment or its tag could not be made.
	version *landedVersion
}

// failedIn is the outcome of a merge that gave up in one area.
func failedIn(area footer.MergeFailedArea, summary string) outcome {
	return outcome{failed: summary, area: area}
}

// method runs the deploy's stages (deploy.go) in order.
//
// A RESUMED RUN SKIPS WHAT THE DEAD RUN FINISHED: a stage before the recorded
// one is not run again, and the outcome a landing recorded is carried into the
// stages that follow it.
//
// A ONE-AT-A-TIME STAGE IS ENTERED IN QUEUE ORDER when the config runs a
// leading run of stages concurrently: a deploy behind its chain's head waits
// at that stage's boundary for its turn (concurrent.go, awaitTurnFor).
func (r *run) method(ctx context.Context) (outcome, error) {
	if !r.resumingPast(TabPreDeploy) {
		if err := r.awaitTurnFor(ctx, lifecycleconfig.StagePreDeploy); err != nil {
			return outcome{}, err
		}
		if out, gaveUp, err := r.preDeploy(ctx); err != nil || gaveUp {
			return out, err
		}
	}
	var out outcome
	if r.target.localMerge() != nil {
		if r.resumingPast(TabCommitting) {
			var err error
			if out, err = r.recordedLanding(ctx); err != nil {
				return outcome{}, err
			}
		} else {
			var err error
			out, err = r.process(ctx)
			if err != nil || out.failed != "" {
				return out, err
			}
			// THE LANDING IS RECORDED THE MOMENT IT HAPPENS, so a run resumed
			// at any later step reports the same outcome an uninterrupted
			// one does.
			if err := r.checkpoint(ctx, TabCommitting, func(d *progressDoc) { d.Outcome = toOutcomeDoc(out) }); err != nil {
				return outcome{}, err
			}
		}
		// A LANDING MOVED THE TARGET THE MOMENT IT COMMITTED: every merge
		// still waiting in line rebases onto it now, never after the deploy
		// (rebasewaiting.go). A run resumed past its commit asks again, since
		// the exit cut whatever pass the dead run started.
		if out.landed != "" && out.alreadyOn == "" {
			r.o.rebaseWaiting(r.repo)
		}
	}
	if !r.resumingPast(TabDeploy) {
		if err := r.awaitTurnFor(ctx, lifecycleconfig.StageDeploy); err != nil {
			return outcome{}, err
		}
		var err error
		if out, err = r.deployStage(ctx, out); err != nil || out.failed != "" {
			return out, err
		}
	}
	if err := r.awaitTurnFor(ctx, lifecycleconfig.StagePostDeploy); err != nil {
		return outcome{}, err
	}
	return r.postDeploy(ctx, out)
}

// recordedLanding is the landing a resumed run carries past its committing
// step. A run resumed past that step has landed, so a record without its
// landing is an invariant violation: it fails hard and is logged, with no
// outcome invented in its place.
func (r *run) recordedLanding(ctx context.Context) (outcome, error) {
	if r.resume.Outcome == nil {
		err := fmt.Errorf("merge: the run resumed at %s past its landing, but its progress record holds no landing", r.resume.Step)
		r.o.log(ctx, r.ws).Error("daemon.merge.resume", "a merge resumed past its landing has no recorded landing; the merge fails rather than report an empty one", dlog.Context{
			"workspace": string(r.ws), "lease": string(r.lease.ID), "step": r.resume.Step, "merge_commit": r.resume.MergeCommit, "error": err.Error()})
		return outcome{}, err
	}
	return r.resume.Outcome.outcome()
}

// configuredPrompt runs prompt hook i of a stage in its own tab round, and
// answers the round and how its turn ended. TEXT is the configured prompt the
// tab draws; SUBMITTED is what the turn is sent (BriefHookPrompt around it). A round with no kind means the
// hook was finished before the restart this run resumes from, and nothing was
// run.
//
// A RESUME AT THIS PROMPT REATTACHES TO ITS TURN. The turn lives in the shim,
// which outlived the daemon: the round it drew in is drawn live again and the
// run waits for that same turn's end.
func (r *run) configuredPrompt(ctx context.Context, kind string, step footer.MergeStep, i int, text, submitted string,
	origin conversationv1.PromptOrigin, landed *outcomeDoc) (tabRound, wsm.TurnClose, error) {
	if res, ok := r.resumingAt(kind); ok {
		if i < res.PromptIndex {
			return tabRound{}, 0, nil
		}
		r.doneResuming()
		round := r.activeRound()
		r.drawPrompt(ctx, round, kind, step, text)
		close, err := r.reattachTurn(ctx, ids.TurnID(res.Turn), text, origin)
		return round, close, err
	}
	round := r.openTab(ctx, kind)
	r.drawPrompt(ctx, round, kind, step, text)
	turn := wsm.NewTurnID()
	if err := r.checkpoint(ctx, kind, func(d *progressDoc) {
		d.PromptIndex, d.Turn, d.Outcome = i, string(turn), landed
	}); err != nil {
		return round, wsm.CloseFailed, err
	}
	close, err := r.runConfiguredPrompt(ctx, turn, submitted, origin)
	return round, close, err
}

// runConfiguredPrompt starts a session if the workspace has none -- a
// configured prompt is what revives it -- then submits the prompt and waits
// for its turn to end. THE ACTION IS THE PROMPT, NOT A PROMPT'S NAME: the
// recorded text is submitted verbatim.
func (r *run) runConfiguredPrompt(ctx context.Context, turn ids.TurnID, prompt string, origin conversationv1.PromptOrigin) (wsm.TurnClose, error) {
	if err := r.ensureSession(ctx); err != nil {
		return wsm.CloseFailed, fmt.Errorf("merge: starting a session for a configured prompt: %w", err)
	}
	return r.submit(ctx, turn, prompt, origin)
}

// ensureSession starts the requester's session when it has none, under the
// lease: a merge's prompt or repair is what revives it.
func (r *run) ensureSession(ctx context.Context) error {
	return r.o.ensureSession(ctx, r.ws)
}

// ensureSession brings WS's session up when none is LIVE, so a merge prompt
// has a session to run in. A recorded session is not a live one: a merge
// workspace records its session when it is created and brings it up only
// when its merge first needs a turn, so the bring-up -- which answers at once
// for a live session -- is asked every time rather than gated on the record.
func (o *orchestrator) ensureSession(ctx context.Context, ws ids.WorkspaceID) error {
	return o.deps.StartSession(shimlife.WithStart(ctx, shimlife.StartMerge), ws)
}

// submit sends one prompt down the queue's ONE delivery path, to the
// REQUESTER's own session, and waits for its turn to end. The merge's prompts
// are ordinary submissions with a merge origin; nothing about them bypasses
// the queue.
//
// THE TURN IS MINTED BY THE CALLER, which records it in the merge's progress
// before submitting: a restart then reattaches to the same turn.
func (r *run) submit(ctx context.Context, turn ids.TurnID, text string, origin conversationv1.PromptOrigin) (wsm.TurnClose, error) {
	return r.o.submit(ctx, r.ws, turn, text, origin)
}

// submit sends one merge prompt to WS's session as TURN and waits for that
// turn to end.
func (o *orchestrator) submit(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID, text string, origin conversationv1.PromptOrigin) (wsm.TurnClose, error) {
	return o.submitThen(ctx, ws, turn, text, origin, nil)
}

// submitThen is submit, calling SUBMITTED (when not nil) once the queue took
// the prompt: the hand-off is whole by then, so a suspension that follows
// leaves the turn living on in the session.
func (o *orchestrator) submitThen(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID, text string, origin conversationv1.PromptOrigin, submitted func()) (wsm.TurnClose, error) {
	if err := o.handOff(ctx, ws, turn, text, origin); err != nil {
		return wsm.CloseFailed, err
	}
	if submitted != nil {
		submitted()
	}
	return o.deps.AwaitTurnEnd(ctx, ws, turn)
}

// handOff puts TEXT in WS's prompt queue as TURN. THE HAND-OFF IS WHOLE. A
// merge stopped mid-step (a race to land it lost, a pause, the daemon's
// exit) lets its turn live on in the session and reattaches to it on resume,
// so the delivery it began is never cut halfway: only the wait for the
// turn's end is the run's to cancel.
//
// EVERY MERGE TURN PASSES ITS WORKSPACE'S COLD GATE FIRST (passColdGate):
// this is the one place a merge turn reaches the prompt queue, so no merge
// turn meets a standing gate there. A refusal by the gate's name after it
// was passed breaks that invariant, and is an ERROR that fails the turn.
//
// A TEST REPAIR'S TURN IS HANDED TO OPUS, COMPACTED THERE (intoRemediationModel):
// this is the one place it reaches the prompt queue, so no test repair runs
// on the queue's Sonnet. Whoever awaits the turn's end switches the session
// back (backToEnqueueModel).
func (o *orchestrator) handOff(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID, text string, origin conversationv1.PromptOrigin) error {
	if origin == fixOrigin {
		if err := o.intoRemediationModel(ctx, ws); err != nil {
			return err
		}
	}
	if err := o.passColdGate(ctx, ws, turn, origin); err != nil {
		return err
	}
	disposition, err := o.deps.Queue.Submit(context.WithoutCancel(ctx), promptqueue.Submission{
		WS: ws, Turn: turn, Said: saidText(text), Origin: origin,
	})
	if errors.Is(err, promptqueue.ErrColdGate) && origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_DEPLOY_MEDIATION {
		o.log(ctx, ws).Error(opColdGate, "a merge turn was refused by its workspace's cold gate after the gate was passed; the invariant that no merge turn meets a standing gate is broken, and the turn fails", dlog.Context{
			"workspace": string(ws), "turn": string(turn), "origin": origin.String(), "error": err.Error()})
		return fmt.Errorf("merge: invariant violated: the merge turn %s was refused by the cold gate of %s after the gate was passed: %w", turn, ws, err)
	}
	if err != nil {
		return err
	}
	if disposition.RefusedArm != "" {
		return fmt.Errorf("merge: the queue refused a merge prompt: %s", disposition.RefusedArm)
	}
	return nil
}

// drawPrompt stands a configured prompt's round live, in its own tab.
func (r *run) drawPrompt(ctx context.Context, round tabRound, kind string, step footer.MergeStep, text string) {
	r.drawLive(ctx, round, step, promptLine(kind, text), nil, roundTabKey(kind, round.n), func(bool) {
		r.upsert(round, hookPromptTab(round.live()))
	})
}

// drawLive stands an AGENTIC step's round live: the merge's own turns are
// addressed to the row AT, the footer moves onto the step with its line (and
// apply's own facts), and publish draws the step's rows live. It is the one
// shape every agentic round -- a configured prompt, a conflict resolution, a
// fixing attempt -- opens with, fresh or resumed.
//
// A CONFLICT RESOLUTION OR FIXING ROUND IS KEPT so a change of the session's
// asks redraws it, and is drawn waiting on the user while one is open: the
// same steps, and the same asks, the footer's "waiting on user" reads.
func (r *run) drawLive(ctx context.Context, round tabRound, step footer.MergeStep,
	line *frontendv1.FooterStatusActivityMergeStep, apply func(*footer.MergeFacts), at tabKey, publish func(waiting bool)) {
	r.address(at)
	r.mu.Lock()
	r.agenticAt = &agenticRow{key: at, round: round}
	r.mu.Unlock()
	r.setStep(ctx, step, func(f *footer.MergeFacts) {
		if apply != nil {
			apply(f)
		}
		f.Line = line
	})
	if step != footer.StepConflictResolution && step != footer.StepFixing {
		publish(false)
		return
	}
	r.agenticMu.Lock()
	defer r.agenticMu.Unlock()
	r.agentic = &agenticTab{round: round, publish: publish}
	r.redrawAgentic()
}

// workspaceName is a workspace's name as drawn, read for the operation OP. A
// record that cannot be read is an error returned to the caller, never an id
// drawn in the name's place: the name is drawn in the bubble and written into
// a gate runner's RAM disk seat, where an id would silently pass for a name.
// A read cut by CTX ending (cutUnder) is the merge winding down with its
// daemon (a handover or deploy cancels it), so it is recorded at DEBUG; every
// other read failure is recorded at ERROR.
func (o *orchestrator) workspaceName(ctx context.Context, op string, ws ids.WorkspaceID) (string, error) {
	record, err := o.deps.DB.Workspace(ctx, ws)
	if err == nil {
		return record.Name, nil
	}
	fields := dlog.Context{"workspace": string(ws), "error": err.Error()}
	if cutUnder(ctx, err) {
		fields["cause"] = context.Cause(ctx).Error()
		o.deps.Log.Global().Debug(op, "the merge's context ended while reading a workspace's name; the merge winds down with its daemon", fields)
	} else {
		o.deps.Log.Global().Error(op, "could not read a workspace's name", fields)
	}
	return "", fmt.Errorf("merge: reading the name of workspace %s: %w", ws, err)
}
