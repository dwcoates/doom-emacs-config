package rollout

import (
	"sync"
	"time"
	"zettel/daemon/internal/changesignal"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/keyedmutex"
	"zettel/daemon/internal/rostermirror"
)

// The controller's operation names. Every logical branch records under one of
// them, per the logging contract.
const (
	opNew         = "daemon.rollout.new"
	opHandover    = "daemon.rollout.handover"
	opTransfer    = "daemon.rollout.transfer"
	opAdoption    = "daemon.rollout.adoption_window"
	opJoin        = "daemon.rollout.join"
	opAdoptHost   = "daemon.rollout.adopt_host"
	opAdoptWeb    = "daemon.rollout.adopt_web"
	opAdopt       = "daemon.rollout.adopt"
	opManifest    = "daemon.rollout.manifest"
	opReconcile   = "daemon.rollout.reconcile"
	opRelaunch    = "daemon.rollout.relaunch"
	opBounce      = "daemon.rollout.bounce"
	opStaleness   = "daemon.rollout.staleness"
	opReloadWebap = "daemon.rollout.reload_webapp"
)

// The rollout's default windows.
const (
	// DefaultExpectedOutage is the bounded outage the announcement states.
	DefaultExpectedOutage = 5 * time.Second
	// DefaultAdoptionWindow is how long the outgoing daemon gives an adoption.
	DefaultAdoptionWindow = 30 * time.Second
	// DefaultHoldoutWarnEvery is the cadence a handover waiting on busy
	// workspaces names them at, per the ruling: wait forever, name the holdout
	// every ten minutes.
	DefaultHoldoutWarnEvery = 10 * time.Minute
	// DefaultStandDownWindow is how long a gracefully killed shim has before
	// the force-kill.
	DefaultStandDownWindow = 30 * time.Second
)

// controller is the Controller implementation.
type controller struct {
	deps Deps
	log  dlog.Logger
	// serving answers every adoption waiting on its serving release.
	serving *servingWatch
	// order admits a handover's adoptions by rank (adoptorder.go).
	order *adoptionOrder

	// mu guards every field below it. It is released ONLY through unlock,
	// which is where a change of ServesIntake's or ServesQueue's answer is
	// signaled, so no mutation can change either without its waiters being
	// told.
	mu sync.Mutex
	// intake and queue are ServesIntake's and ServesQueue's answers as of
	// the last unlock, each with the channel its next change closes.
	intake answerLatch
	queue  answerLatch
	// standings is told at every unlock, since any critical section may
	// change a workspace's standing: what AwaitAdopted waits on.
	standings changesignal.Signal
	// onAdoptionWait is the test seam, nil in production: called each time
	// AwaitAdopted begins waiting on a standing change.
	onAdoptionWait func()
	// rendezvous is the per-workspace adopt ledger, armed either by this
	// daemon's own announcement (the outgoing side, so ExpectedParticipants can
	// answer) or by the intent manifest read at Join (the incoming side).
	rendezvous map[ids.WorkspaceID]*entry
	// owned is every workspace this joining daemon has finished adopting.
	owned map[ids.WorkspaceID]bool
	// mergesHanded is every workspace an adoption here has handed its
	// merges to the merge queue for (AdoptWorkspace returned): what
	// adoptionHandsMerges tells the takeover's queue review apart by.
	mergesHanded map[ids.WorkspaceID]bool
	// mergeHands serializes the hands of each workspace's merges
	// (handMerges), so two adoptions ending together take them once.
	mergeHands keyedmutex.Set[ids.WorkspaceID]
	// mirror is the joining window's subscription to the incumbent's roster
	// (startRosterMirror), nil outside one.
	mirror *rostermirror.Mirror
	// created is every workspace THIS daemon minted (Created). A workspace
	// is born owned by the daemon that created it: it can be in no
	// predecessor's manifest, so no adoption of it is ever coming.
	created map[ids.WorkspaceID]bool
	// joining is the set of workspaces the manifest named, so the daemon.addr
	// write happens exactly when the last one is owned.
	joining map[ids.WorkspaceID]bool
	// addrMu serializes every write of daemon.addr, and addrWritten records
	// that one succeeded (writeDaemonAddrOnce): the last adoption and the
	// takeover each write it, and only the first may.
	addrMu      sync.Mutex
	addrWritten bool
	// joiningMode reports that this daemon booted as a SUCCESSOR. It owns no
	// workspace until it adopts one, whatever the intent manifest says or has
	// not yet said.
	joiningMode bool
	// manifestSeen reports that the incumbent's intent manifest has actually
	// been READ. Until it has, this daemon does not know which workspaces are
	// being handed to it, so "not armed" says nothing: the manifest is written
	// AFTER the successor's address is announced, and a participant that dials
	// the announced address at once arrives ahead of it. Once it is read the
	// transfer set is known and a workspace it does not name genuinely has no
	// transfer announced.
	manifestSeen bool
	// transferred is every workspace this daemon handed to a successor, mapped
	// to the successor's address. It is what makes a per-workspace rpc refuse
	// with `transferring_away{address}` instead of serving a workspace this
	// daemon no longer owns.
	transferred map[ids.WorkspaceID]string
	// pendingDispositions are the bounce dispositions reconciled while the
	// state handle was still READ-ONLY. A joining successor reconciles the
	// outgoing daemon's manifest before it owns anything, and the accounting
	// is a WRITE: it is held here and written the moment the handle is
	// promoted, so the record is deferred rather than lost.
	pendingDispositions []pendingDisposition
	// dispositionUnlanded latches that a deferred disposition failed to be
	// written, so the manifest is kept for the next boot (flushDispositions).
	dispositionUnlanded bool
	// successor is the address of the daemon taking over, empty while no
	// handover is in flight.
	successor string
	// handover is THE ONE SUCCESSOR SLOT: non-nil while a handover is in
	// flight, so a second one is REFUSED rather than started beside it (see
	// ErrAlreadyRollingOut). It is claimed before the successor is spawned, the
	// spawned successor lives in it, and it is emptied only by a handover that
	// failed AND whose successor was confirmed gone (abandonHandover). A
	// successor that would not stop keeps the slot claimed, which is what makes
	// two successors unrepresentable: nothing spawns while the slot is held.
	handover *handoverSlot
	// staleChecks counts the staleness judgements ShimReported dispatched off
	// its caller's lock, so a caller (a test, the orderly exit) joins them
	// rather than guessing with a delay. None of them WAITS on a workspace:
	// the bounce registry does the waiting.
	staleChecks sync.WaitGroup
	// handoverDone joins the one goroutine that follows a handover to its end
	// (the transfers, the adoption windows, the exit).
	handoverDone sync.WaitGroup
	// reported is the last build each live shim reported, "" for a shim that
	// reported none.
	reported map[ids.WorkspaceID]string
	// bootOutgoing is the daemon a FRESH boot's reconciled manifest named:
	// the one daemon whose carries that boot takes up (TakeUpCarries). Empty
	// when the boot found no manifest.
	bootOutgoing ids.InstanceID
	// takenUp are the carries TakeUpCarries took up, keyed by workspace, for
	// FinishCarries to finish once the boot has released the holds.
	takenUp map[ids.WorkspaceID]Carry
	// forcedTakeover is the handover the successor joined was FORCED, so the
	// stale shims it adopts are bounced at once too.
	forcedTakeover bool
	// deployTakeover is the handover the successor joined was a DEPLOY's, so
	// this daemon says `updated` on the footer once it has taken over.
	deployTakeover bool
	// deployStartedAt and handoverStartedAt are when the deploy the
	// successor joined began and when its handover wrote the manifest, from
	// that manifest; the successor times both once it has taken over. Zero
	// when the manifest did not say (an older daemon wrote it).
	deployStartedAt, handoverStartedAt time.Time
	// deployQueued is how long the landing that asked for that deploy waited
	// for it to begin, from the manifest.
	deployQueued time.Duration
	// claimedAdoptions counts the adoptions past their serving claim that have
	// not yet made the workspace owned here, and claimedIdle closes when the
	// count falls to zero (adopt.go, awaitClaimedOwned). Guarded by mu.
	claimedAdoptions int
	claimedIdle      chan struct{}
	// stragglerAdoptions counts the adoptions becomeIncumbent started for
	// workspaces whose handover never finished, for the same reason.
	stragglerAdoptions sync.WaitGroup
	// bringUps counts the session starts bringUpSessionless runs off its
	// caller's goroutine, so a caller (a test) joins them rather than
	// guessing with a delay.
	bringUps sync.WaitGroup
	// tookOver closes once this daemon stops JOINING and becomes the only
	// daemon (becomeIncumbent). Made lazily under mu (tookOverSignal).
	tookOver chan struct{}
	// eldersGone closes once no daemon older than this one runs on its state
	// root: at the takeover when none did, or when the last of them ended
	// (afterElders). Nil until first asked for (eldersGoneSignalLocked).
	eldersGone chan struct{}
	// eldersRunning is true from a takeover that found older daemons still
	// running until the last of them ended: what this daemon has not adopted
	// is theirs meanwhile (IncumbentAddress).
	eldersRunning bool
	// takeoverOwned marks that a becomeIncumbent call has flipped joining
	// mode off and so OWNS the takeover: it alone closes tookOver, once its
	// takeover has run. Two boot-claim waiters (awaitIncumbentExit,
	// retryAdvertise) both reach becomeIncumbent, so a second caller must
	// neither close the signal early nor close it again. Guarded by mu.
	takeoverOwned bool
	// settled is the TAKEOVER-SETTLED LATCH: it closes once this daemon has
	// taken over (becomeIncumbent) AND every adoption and session bring-up
	// the takeover started has finished. A daemon that never joined has no
	// takeover, so it is born closed; Join replaces it with an open one.
	// A handover awaits it before it plans anything (awaitTakeoverSettled):
	// a takeover's bring-up still claiming a workspace the handover is
	// transferring left two daemons serving it (2026-10-02,
	// TestASuccessorThatFinishedJoiningAcceptsADeploy). Guarded by mu.
	settled chan struct{}
	// bouncedStamp is the reported shim build each workspace was LAST bounced
	// for. It is what makes the build-staleness bounce fire ONCE per observed
	// build: a relaunched shim that comes back reporting the same build as the
	// one just stood down cannot be fixed by bouncing it again, and without
	// this the bounce re-triggers on every report forever, spawning a shim
	// each round.
	bouncedStamp map[ids.WorkspaceID]string
	// staleInFlight marks the workspaces whose stale-build bounce is
	// registered or running, from its claim until its Done. A report judged
	// meanwhile is the shim being replaced, not a relaunched one.
	staleInFlight map[ids.WorkspaceID]bool
}

// entry is one workspace's rendezvous state.
type entry struct {
	// outgoing is the incumbent whose serving claim must be released before
	// this successor may adopt. The nil serving row is the durable handover
	// latch: unlike process timing, it says the incumbent has passed freeness,
	// quiesced intake and detached from the shim.
	outgoing ids.InstanceID
	// servedHere marks the OUTGOING daemon's own entry, armed at its
	// announcement (handover.go): this daemon still serves the workspace
	// until its transfer, so no participant's call joins it and no adoption
	// ever runs on it (rendezvousCall).
	servedHere bool
	// expected is who owed an adoption call at announcement.
	expected Participants
	// rank is where the workspace's adoption stands in the order, from the
	// manifest (rankOf).
	rank adoptionRank
	// hostCalled and webCalled record who has since called. The web slot is
	// satisfied by the FIRST AdoptWebWorkspace from any connection, because the
	// reloaded page — not a surviving stream — is the web participant.
	hostCalled bool
	webCalled  bool
	// adoptionClaimed records that a manifest read has taken responsibility for
	// adopting this headless workspace, so a later read does not adopt it a
	// second time.
	adoptionClaimed bool
	// retrying records that a failed adoption's retry (retryAdoption) owns
	// the workspace: it, and nothing else, claims it again, so a look that
	// claims every armed workspace (claimArmed) leaves it to the retry.
	retrying bool
	// adopted records that the workspace is owned, so a later call succeeds
	// immediately rather than re-adopting.
	adopted bool
	// adopting records that one caller is RUNNING the adoption. A caller that
	// arrives after the rendezvous was satisfied -- a reloaded page's own
	// AdoptWebWorkspace behind the one that completed it -- waits on done
	// rather than running a second adoption: two ran at once, both drained
	// the handover hold, and the second's release met "lease not found"
	// (e2e TestWebappLayerRestartHandover, 2026-09-24).
	adopting bool
	// called closes once every expected participant has called. Only the
	// Deps.AdoptAwaitsParticipants test seam waits on it.
	called chan struct{}
	// run is the current adoption run's completion. Every Adopt* call WAITS
	// on it: the participants call concurrently and "all calls succeed
	// together" is the rendezvous's whole meaning, so the caller that arrives
	// first is not told not_yet_adopted -- it waits for the one that completes
	// it.
	run *adoptionRun
}

// adoptionRun is ONE adoption run's completion and outcome, together.
//
// A RE-RUN REPLACES THE RUN, NEVER EDITS IT. A waiter holds the run it waited
// on, so the outcome it reads is that run's: when done and failed lived on the
// entry, a retry that began between a failed run's close and its waiter's read
// cleared failed under the waiter, which then reported the failed run as a
// success (merge gate, 2026-11-12,
// TestACallerBehindARerunAdoptionWaitsForTheRerunNotTheEarlierFailure).
type adoptionRun struct {
	// done closes when the run completes: at the workspace's ownership, or
	// at the run's failure (adopt).
	done chan struct{}
	// ended closes once the run has returned, its tail (the workspace's
	// merges, faults, carried replacements, staleness and daemon.addr) done
	// too. Nothing a participant waits on: a caller that must see the whole
	// adoption's effects joins it.
	ended chan struct{}
	// failed carries the run's failure to its waiters, so a caller that did
	// not run the adoption still learns why it did not happen. It is written
	// once, before done closes, and never again.
	failed error
}

// newAdoptionRun opens a run whose completion has not settled.
func newAdoptionRun() *adoptionRun {
	return &adoptionRun{done: make(chan struct{}), ended: make(chan struct{})}
}

// settled reports whether the run has completed.
func (r *adoptionRun) settled() bool {
	return rendezvousClosed(r.done)
}

// settle closes an entry's completion channel exactly once, with the outcome.
func (e *entry) settle(err error) {
	if e.run == nil || e.run.settled() {
		return
	}
	e.run.failed = err
	close(e.run.done)
}

// claim takes the entry's adoption claim and begins its run, as ONE step: a
// participant that finds the workspace claimed waits on this run's
// completion, never on an earlier failed run's, whose outcome the run clears.
func (e *entry) claim() {
	e.adoptionClaimed = true
	e.beginAdoption()
}

// beginAdoption latches the entry for ONE adoption run and, when an earlier
// run already settled it, re-arms its completion for this run.
//
// A RE-RUN IS A NEW COMPLETION. settle closes done once, so after a failed run
// every caller that waited on the entry -- including the ones queued behind a
// later re-run -- found done already closed and was answered that FIRST run's
// failure at once, not the outcome of the run in flight (2026-10-11: Emacs's
// adopt was answered not_yet_adopted in milliseconds, hundreds of times, while
// the re-run sat waiting for the incumbent's release).
func (e *entry) beginAdoption() {
	e.adopting = true
	if e.run != nil && e.run.settled() {
		e.run = newAdoptionRun()
	}
}

// markCalled closes called once every expected participant has called.
func (e *entry) markCalled() {
	if e.called == nil || !e.satisfied() {
		return
	}
	select {
	case <-e.called:
	default:
		close(e.called)
	}
}

// satisfied reports whether every expected participant has called.
func (e *entry) satisfied() bool {
	if e.expected.Host && !e.hostCalled {
		return false
	}
	if e.expected.Web && !e.webCalled {
		return false
	}
	return true
}

// ExpectedParticipants reports how many adoption calls a workspace's transfer
// owes. A headless workspace owes zero and transfers via WSM facts and the
// kernel lock alone.
func (c *controller) ExpectedParticipants(ws ids.WorkspaceID) int {
	c.mu.Lock()
	defer c.unlock()
	e, ok := c.rendezvous[ws]
	if !ok {
		return 0
	}
	return e.expected.Count()
}

// RendezvousArmed reports whether this daemon armed an adopt rendezvous for
// WS as the joining daemon (Controller.RendezvousArmed).
func (c *controller) RendezvousArmed(ws ids.WorkspaceID) bool {
	c.mu.Lock()
	defer c.unlock()
	e, ok := c.rendezvous[ws]
	return ok && !e.servedHere
}

// logTransition records one workspace-scoped rollout state change. The
// before/after pair makes the in-memory ledger reconstructible from a trace.
func (c *controller) logTransition(operation string, ws ids.WorkspaceID, state string, before, after any, extra dlog.Context) {
	fields := dlog.Merge(dlog.Context{
		"state":  state,
		"before": before,
		"after":  after,
	}, extra)
	c.log.With(dlog.Context{"workspace": string(ws)}).Debug(operation,
		"rollout state changed", fields)
}

// milliseconds renders an instant as the epoch milliseconds the contract's
// *_ms fields carry.
func milliseconds(at time.Time) int64 { return at.UnixNano() / int64(time.Millisecond) }
