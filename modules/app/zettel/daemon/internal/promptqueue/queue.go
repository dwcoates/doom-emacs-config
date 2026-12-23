package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"os"
	"sort"
	"sync"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/holdfold"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lockwatch"
	"zettel/daemon/internal/resolve/holds"
	"zettel/daemon/internal/wsm"
)

// The queue's operation names. Every logical branch records under one of them,
// per the logging contract.
const (
	opNew         = "daemon.promptqueue.new"
	opSubmit      = "daemon.promptqueue.submit"
	opDeliver     = "daemon.promptqueue.deliver"
	opHold        = "daemon.promptqueue.hold"
	opClassify    = "daemon.promptqueue.classify"
	opInterject   = "daemon.promptqueue.interject"
	opRelease     = "daemon.promptqueue.release"
	opDrop        = "daemon.promptqueue.drop"
	opWithdraw    = "daemon.promptqueue.withdraw_revival_turn"
	opRevivalTurn = "daemon.promptqueue.revival_turn"
	opSupersede   = "daemon.promptqueue.supersede"
	opAct         = "daemon.promptqueue.session_act"
	opTurnEnded   = "daemon.promptqueue.turn_ended"
	opTurnAdopted = "daemon.promptqueue.turn_adopted"
	opLeaseChange = "daemon.promptqueue.lease_changed"
	opRestore     = "daemon.promptqueue.restore_holds"
	opRevive      = "daemon.promptqueue.revive"
	opTray        = "daemon.promptqueue.tray"
	opCall        = "daemon.promptqueue.shim_call"
)

// wsState is the queue's in-memory memory of one workspace: the semantic head
// an interjection installed, the running turn's uninterruptibility, and the
// session acts waiting behind the queue.
//
// NONE OF IT IS DURABLE, deliberately. The head is a within-turn ordering fact
// that a restart resolves by re-reading the durable holds; the pending acts are
// a within-process ordering fact whose loss costs a re-issued model change, not
// a lost prompt.
type wsState struct {
	// drain serializes the two events that DELIVER a standing hold — a turn's
	// end and a lease change — for one workspace. Without it a handover's
	// quiesce (a lease change) runs concurrently with the turn end that freed
	// the workspace, and the held intake leaves in whichever order the two
	// races settle in rather than in arrival order.
	//
	// IT IS NEVER HELD ACROSS A CALL TO THE SHIM (call.go): a decision claims
	// its call (`call`), releases the lock, calls, and settles under it again.
	// It is taken and released only through lockDelivery and delivery.unlock.
	drain lockwatch.Mutex

	// call is the shim call a decision is making with the delivery lock
	// released, nil when none stands. Guarded by q.mu; set and cleared only
	// with the delivery lock held (delivery.outside).
	call *shimCall
	// redrive records that a decision found a call standing and deferred to
	// its settle (deferToCall). Guarded by q.mu; consumed by delivery.unlock.
	redrive bool
	// releaseOwed records that the session came up while a call stood: the
	// release is taken again once the call settles (redrive), so a hold the
	// call's own outcome stamps cannot miss the edge that releases it.
	// Guarded by q.mu.
	releaseOwed bool
	// parked are the submissions held behind a standing call with no turn to
	// be judged against; the call's settle delivers or judges them (redrive).
	// Guarded by q.mu.
	parked []Submission
	// deferredJoins are the joins a standing call deferred (joinLocked); the
	// call's settle takes each again against the turn it was judged to join
	// (redrive). Guarded by q.mu.
	deferredJoins []deferredJoin

	// reviving reports that a BACKGROUND revival goroutine is already running,
	// so a second submission joins it rather than spawning a second one.
	reviving bool

	// gatePass reports that a pass of the workspace's cold gate the queue
	// started for an agent's prompt runs (gatepass.go), so a second prompt
	// arriving at the gate joins it rather than starting another. Guarded by
	// q.mu; raised under drain, in the step that records the prompt waiting.
	gatePass bool
	// gatePassTurns are the agents' prompts that started or joined a pass of
	// the gate, each of which passes the gate at most once: a pass that
	// failed stands the gate again, and the prompt then waits for the user's
	// answer rather than starting another. Guarded by q.mu.
	gatePassTurns map[ids.TurnID]struct{}

	// bringUps counts the revivals actually in flight for this workspace,
	// from every caller -- the background one and the in-line one a hold's
	// delivery takes. A release that lands while one is running is answered
	// "the session is still coming up", never "there is no session".
	bringUps int

	// unattendedRevival reports that this queue already brought the session
	// back after a shim died on its own and no turn has ended since. A second
	// death in that state is a shim that cannot hold a session, and it is
	// left down for the next prompt rather than respawned in a loop. Guarded
	// by q.mu; reset by every turn end (OnTurnEnded).
	unattendedRevival bool

	// bounce is the workspace's standing bounce: registered while work is in
	// flight, DRAINING once decided (bounce.go). nil when none stands. Guarded
	// by q.mu; DECIDED only under drain.
	bounce *pendingBounce

	head         *ids.TurnID
	interrupting bool
	// sentNowNone records that the last replay found no "Send now" waiting
	// on the workspace (sentnow.go), so the next unlock reads no holds for
	// it. Zero (false) after a restart, so the durable marks are read once.
	// Guarded by q.mu; cleared by every mark.
	sentNowNone bool

	// joins are the prompts the queue sent to join the running turn after
	// its current tool call (join.go), oldest first, empty when none waits.
	// While one stands, the vendor has not yet folded it in nor run it, and no
	// prompt behind it is classified. Every one joins the same turn. Guarded
	// by q.mu; added under drain, each cleared by its own turn ending, folded
	// or run.
	joins []joiningPrompt
	// folded are the prompts the vendor folded into a running turn, by the
	// turn they joined, kept until that turn ends (join.go). Guarded by q.mu.
	folded map[ids.TurnID][]joiningPrompt

	// edit is the workspace's standing held-prompt edit, nil when none
	// stands. It is WRITTEN only while `drain` is held — the lock every
	// delivery of a standing hold is decided under — and under mu as well,
	// so a reader that decides nothing (the host view, the tray) takes mu
	// alone. See edit.go.
	edit *editClaim
	// watched reports that drain and verdicts are registered with the stall
	// watchdog. Guarded by q.mu.
	watched bool
	// verdicts serializes a classifier verdict's SETTLING (its record and, on
	// an interject, the interrupt) against an edit's commit replacing the
	// content it judged; epochs counts each turn's content replacements under
	// it. A verdict captured at one epoch settles only while that epoch still
	// stands, so a judge that was already in flight when the content changed
	// can never stamp — or interject — the new content with the old verdict.
	// Lock order: drain, then verdicts; nothing holding verdicts takes drain.
	verdicts lockwatch.Mutex
	epochs   map[ids.TurnID]uint64
	// cut is the context cut — /clear or /compact — that is the running
	// turn, nil when none is. It is THE QUEUE'S KNOWLEDGE THAT THE RUNNING
	// TURN IS A SESSION ACT: every path that could interrupt or overtake the
	// running turn (a verdict, an interjection, a release, the turn end's
	// pop) reads it. Guarded by q.mu; set by runContextCut, retired by the
	// turn's end or a refused start.
	cut *runningCut
	// stopping is the running turn whose kill the shim confirmed
	// (OnTurnStopping, stopping.go), "" when none is: no prompt is judged
	// against it, joins it, or interrupts it. Guarded by q.mu; cleared by the
	// turn-close door when that turn closes.
	stopping ids.TurnID
	// tried is the held prompt a try-now delivered (trynow.go), as it stood
	// on the hold, until its turn ends: a turn the vendor then fails with a
	// block puts it back on the hold in its place (reholdFailedTry). Guarded
	// by q.mu; set under drain, taken by that turn's end.
	tried *wsm.HeldPrompt
}

// runningCut is a context cut running as the session's turn.
type runningCut struct {
	// turn is the cut's own turn.
	turn ids.TurnID
	// command is /clear or /compact.
	command conversationv1.SessionCommand
}

// runningCut answers the context cut that is the workspace's running turn. It
// takes q.mu alone and waits on nothing else.
func (q *queue) runningCut(ws ids.WorkspaceID) (runningCut, bool) {
	q.mu.Lock()
	defer q.mu.Unlock()
	state, ok := q.states[ws]
	if !ok || state.cut == nil {
		return runningCut{}, false
	}
	return *state.cut, true
}

// queue is the one delivery path.
type queue struct {
	deps Deps

	// onSlotHandled, when set, is called once a restart slot the pool handed
	// a replacement in line has been taken or given back. It is how a test
	// observes the hand-off without timing it; production leaves it nil.
	onSlotHandled func()

	// onDrainWait, when set, is called each time an exclusive call starts
	// waiting out a draining bounce, with the delivery lock released. It is
	// how a test observes the wait without timing it; production leaves it
	// nil.
	onDrainWait func()

	// onCallWait, when set, is called each time an exclusive call starts
	// waiting out a standing shim call, with the delivery lock released. It
	// is how a test observes the wait without timing it; production leaves it
	// nil.
	onCallWait func()

	mu     lockwatch.Mutex
	states map[ids.WorkspaceID]*wsState

	// classifying tracks the in-flight classification goroutines. It is a
	// WaitGroup rather than a sleep so a test can join them.
	classifying sync.WaitGroup

	// reviving tracks the in-flight background revivals. It is a WaitGroup
	// rather than a sleep so a test can join them.
	reviving sync.WaitGroup
	// gatePasses counts the passes of a cold gate in flight (gatepass.go).
	gatePasses sync.WaitGroup

	// bouncing tracks the bounces running on their own goroutines, so Drain
	// joins them rather than closing the state client under one.
	bouncing sync.WaitGroup

	// departing tracks the departure decisions (OnDeparted) running on their
	// own goroutines, so Drain joins them too.
	departing sync.WaitGroup
	// releasing tracks the after-reconnect releases a vendor serving again
	// started (OnVendorServes), so Drain joins them too.
	releasing sync.WaitGroup
	// exiting is set by Drain, under mu, before it joins: a departure told
	// after it (the exit's own watcher closes run after the drain) decides
	// nothing, because the state client it would read is about to close and
	// every registered bounce ends with the process anyway.
	exiting bool
	// life is the queue's own lifetime, ended by Drain with bounce.ErrExiting.
	// EVERY GOROUTINE DRAIN JOINS RUNS UNDER IT: one that waits on an edge the
	// queue does not own (a session's facts arriving, a shim standing down, a
	// vendor start retrying on its backoff) stops when Drain ends it, so the
	// join is never held by work that would otherwise run for minutes.
	life    context.Context
	endLife context.CancelCauseFunc

	// editSeq mints each edit's identity; guarded by mu.
	editSeq uint64

	// actWaits are the callers waiting for their held acts to be applied
	// (actwait.go).
	actWaits actWaits
	// onActAwait, when set, is called each time a caller starts waiting for
	// its held act to be applied. It is how a test observes the wait without
	// timing it; production leaves it nil.
	onActAwait func()
	// actApplyBound, when non-zero, replaces actApplyBound as the bound on an
	// awaited act's wait. Only a test sets it, to make the bound fire.
	actApplyBound time.Duration
}

// newQueue validates the dependencies and builds the queue. Every collaborator
// the queue cannot invent is REQUIRED: a nil one is a wiring defect, and a
// queue that discovered it at the first submission would lose that prompt.
func newQueue(deps Deps) (*queue, error) {
	switch {
	case deps.Log == nil:
		return nil, fmt.Errorf("the prompt queue needs log surfaces")
	case deps.DB == nil:
		return nil, fmt.Errorf("the prompt queue needs a state client")
	case deps.Judge == nil:
		return nil, fmt.Errorf("the prompt queue needs a classifier")
	case deps.Feed == nil:
		return nil, fmt.Errorf("the prompt queue needs the feed resolver")
	case deps.TurnBanners == nil:
		return nil, fmt.Errorf("the prompt queue needs the turn banners")
	case deps.Commits == nil:
		return nil, fmt.Errorf("the prompt queue needs the branch commit recounter")
	case deps.CacheClocks == nil:
		return nil, fmt.Errorf("the prompt queue needs the keep-alive keeper's cache clocks")
	case deps.Footer == nil:
		return nil, fmt.Errorf("the prompt queue needs the footer resolver")
	case deps.Network == nil:
		return nil, fmt.Errorf("the prompt queue needs the network's state")
	case deps.Sidebar == nil:
		return nil, fmt.Errorf("the prompt queue needs the roster resolver")
	case deps.Submissions == nil:
		return nil, fmt.Errorf("the prompt queue needs the submissions' telemetry")
	case deps.Finishes == nil:
		return nil, fmt.Errorf("the prompt queue needs the standing finishes")
	case deps.Leases == nil:
		return nil, fmt.Errorf("the prompt queue needs the lease watcher")
	case deps.Merges == nil:
		return nil, fmt.Errorf("the prompt queue needs the merge requests' record")
	case deps.Edges == nil:
		return nil, fmt.Errorf("the prompt queue needs the turn edges' observer")
	case deps.Holds == nil:
		return nil, fmt.Errorf("the prompt queue needs the holds resolver")
	case deps.Client == nil:
		return nil, fmt.Errorf("the prompt queue needs a shim client resolver")
	case deps.Watcher == nil:
		return nil, fmt.Errorf("the prompt queue needs a session watcher resolver")
	case deps.SessionStarted == nil:
		return nil, fmt.Errorf("the prompt queue needs to know whether a workspace's session is started")
	case deps.SessionAbsent == nil:
		return nil, fmt.Errorf("the prompt queue needs to know whether a workspace's shim is known to hold no session")
	case deps.ResolveImage == nil:
		return nil, fmt.Errorf("the prompt queue needs an image resolver for the rows it mirrors")
	case deps.PublishHost == nil:
		return nil, fmt.Errorf("the prompt queue needs the host view's publisher for the edits it claims")
	case deps.StandingDown == nil:
		return nil, fmt.Errorf("the prompt queue needs to know whether the daemon is standing down")
	case deps.StandDowns == nil:
		return nil, fmt.Errorf("the prompt queue needs the count of each workspace's ordered stand-downs")
	case deps.BounceEnded == nil:
		return nil, fmt.Errorf("the prompt queue needs to tell the stand-downs a bounce ended")
	case deps.GatePass == nil:
		return nil, fmt.Errorf("the prompt queue needs the cold gate's pass for the agents' prompts waiting at it")
	}
	if deps.Now == nil {
		deps.Now = time.Now
	}
	if deps.Stat == nil {
		deps.Stat = os.Stat
	}
	if deps.StripSentinels == nil {
		deps.StripSentinels = func(s string) string { return s }
	}
	q := &queue{
		deps:   deps,
		states: make(map[ids.WorkspaceID]*wsState),
	}
	q.life, q.endLife = context.WithCancelCause(context.Background())
	// THE QUEUE'S OWN MUTEX IS DAEMON-WIDE: every workspace's Submit takes
	// it, so its stall is recorded in the run log. It lives as long as the
	// process, so it is never unwatched.
	if deps.Stalls != nil {
		deps.Stalls.Watch(&q.mu, stallQueueLock, "", deps.Log.Global())
	}
	deps.Log.Global().Debug(opNew, "the prompt queue is wired", nil)
	return q, nil
}

// The names the stall watchdog records the queue's locks under.
const (
	stallQueueLock    = "promptqueue.queue"
	stallDrainLock    = "promptqueue.drain"
	stallVerdictsLock = "promptqueue.verdicts"
)

// state returns a workspace's memory, minting it on first sight.
func (q *queue) state(ws ids.WorkspaceID) *wsState {
	q.mu.Lock()
	defer q.mu.Unlock()
	return q.stateLocked(ws)
}

// stateLocked is state with q.mu held.
func (q *queue) stateLocked(ws ids.WorkspaceID) *wsState {
	s, ok := q.states[ws]
	if !ok {
		s = &wsState{}
		q.states[ws] = s
	}
	return s
}

// watchLocks registers a workspace's delivery and verdict locks with the stall
// watchdog, once, with the workspace's own logger: a stall on them is the
// workspace's record. It runs where that logger is first resolved, because
// the memory is minted under q.mu where no logger can be (resolving one reads
// the state client). Every entry point resolves the logger before it takes
// drain; the one that does not, a departure's decision, acts only on a bounce
// RequestBounce registered, which did. The memory lives as long as the process, so the locks are never unwatched.
func (q *queue) watchLocks(ws ids.WorkspaceID, log dlog.Logger) {
	if q.deps.Stalls == nil {
		return
	}
	q.mu.Lock()
	s := q.stateLocked(ws)
	first := !s.watched
	s.watched = true
	q.mu.Unlock()
	if !first {
		return
	}
	q.deps.Stalls.Watch(&s.drain, stallDrainLock, ws, log)
	q.deps.Stalls.Watch(&s.verdicts, stallVerdictsLock, ws, log)
}

// logger resolves a workspace's durable logger. Failing to read the
// workspace is an invariant violation, never a reason to write globally. A
// workspace the registry no longer holds is an ordinary schedule, recorded at
// INFO and refused all the same: a submission can race the workspace's
// forget (a relaunch resubmitting the turn its dead shim displaced while the
// workspace is being forgotten).
func (q *queue) logger(ctx context.Context, ws ids.WorkspaceID) (dlog.Logger, error) {
	record, err := q.deps.DB.Workspace(ctx, ws)
	if errors.Is(err, wsm.ErrNotFound) {
		q.deps.Log.Global().Info(opSubmit, "the workspace is no longer registered; its submission is refused", dlog.Context{
			"workspace": string(ws), "cause": err.Error(),
		})
		return nil, fmt.Errorf("resolve workspace %q: %w", ws, err)
	}
	if err != nil {
		q.deps.Log.Global().Error(opSubmit, "could not resolve the workspace", dlog.Context{
			"workspace": string(ws), "cause": err.Error(),
		})
		return nil, fmt.Errorf("resolve workspace %q: %w", ws, err)
	}
	// RESOLVING A NAMED WORKSPACE'S SINK IS A TOTAL FUNCTION, and a prompt is
	// never lost over WHERE its narration is written. A directory that cannot
	// host a durable sink routes to the central sink carrying
	// `unroutable_workspace'; only the WORKSPACE READ above can refuse.
	log := q.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{"workspace": string(ws)})
	q.watchLocks(ws, log)
	return log, nil
}

// pushTray republishes a workspace's standing holds, whole. The queue is the
// tray's only author for prompts, so every state change ends here.
func (q *queue) pushTray(ctx context.Context, ws ids.WorkspaceID, log dlog.Logger) error {
	return q.publishTray(ctx, ws, nil, log)
}

// pushFold republishes a workspace's standing holds, whole, in the change
// FOLD made, so the section is published naming it. Every fold ends here, the
// user's (Fold) and the classifier's (coalesce) alike.
func (q *queue) pushFold(ctx context.Context, ws ids.WorkspaceID, fold holds.Fold, log dlog.Logger) error {
	return q.publishTray(ctx, ws, &fold, log)
}

// publishTray is pushTray and pushFold's one body: FOLD is nil for a change
// that folded nothing.
func (q *queue) publishTray(ctx context.Context, ws ids.WorkspaceID, fold *holds.Fold, log dlog.Logger) error {
	standing, err := q.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		log.Error(opTray, "could not read the standing holds", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("read the holds for %q: %w", ws, err)
	}
	// THE COLD GATE IS READ HERE, not stored on any prompt: what waits on the
	// session is drawn at the gate exactly while one stands (gatefate.go).
	atColdGate := q.standsAtColdGate(ws)
	if fold == nil {
		q.deps.Holds.SetHeldPrompts(ws, standing, atColdGate)
	} else {
		q.deps.Holds.FoldHeldPrompts(ws, standing, atColdGate, *fold)
	}
	log.Debug(opTray, "republished the hold tray", dlog.Context{"holds": len(standing)})
	// EVERY PROMPT NEWLY WAITING AT A GATE IS PUBLISHED HERE, so this is where
	// an agent's create prompt held at one passes it (gatepass.go).
	return q.passGateForCreatePrompts(ctx, ws, standing, log)
}

// standingSessionHold reports whether a hold is standing (not retired) under
// the hold that waits on the SESSION: a session coming up, or one parked at its
// cold gate. The session coming up is what releases it.
func standingSessionHold(h wsm.HeldPrompt) bool {
	return h.Tombstone == nil && h.Hold != nil && waitsOnSession(*h.Hold)
}

// waitsOnSession reports whether a hold kind waits on the session coming up.
func waitsOnSession(kind wsm.HoldKind) bool {
	return kind == wsm.HoldReconnect
}

// standsAtColdGate reports whether an unanswered cold gate stands on WS.
func (q *queue) standsAtColdGate(ws ids.WorkspaceID) bool {
	_, gate := q.coldGate(ws)
	return gate == GateStanding
}

// standingHold finds one workspace's standing hold by turn. A hold that has
// left the queue answers why (holdUnder): ErrAlreadyDelivered for one the
// session took, ErrNoSuchHold for a turn WS never held under or a hold
// otherwise retired, because the hold actions' error arms say no more.
func (q *queue) standingHold(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (wsm.HeldPrompt, error) {
	held, err := q.holdUnder(ctx, ws, turn)
	switch {
	case errors.Is(err, ErrNotHeld):
		return wsm.HeldPrompt{}, ErrNoSuchHold
	case err != nil:
		return wsm.HeldPrompt{}, err
	}
	return held, nil
}

// holdUnder resolves the hold TURN names in WS, retired or standing, telling
// apart a turn WS never held under (ErrNoSuchHold), a hold the session took
// (ErrAlreadyDelivered) and one otherwise retired (ErrNotHeld). It reads the
// one row by turn, so a retired hold is never mistaken for one never held.
// A retired hold's row is answered beside its error, so a caller can say how
// it was retired. It is the one resolver of a named hold: standingHold,
// heldForEdit and heldForFold all read through it.
func (q *queue) holdUnder(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (wsm.HeldPrompt, error) {
	held, found, err := q.deps.DB.HeldPromptByTurn(ctx, turn)
	switch {
	case err != nil:
		return wsm.HeldPrompt{}, fmt.Errorf("read hold %q on %q: %w", turn, ws, err)
	case !found || held.Workspace != ws:
		return wsm.HeldPrompt{}, ErrNoSuchHold
	case held.Tombstone != nil && held.Tombstone.Kind == tombstoneDelivered:
		return held, ErrAlreadyDelivered
	case held.Tombstone != nil:
		return held, ErrNotHeld
	}
	return held, nil
}

// underLife answers a context carrying CTX's values that ends when the queue's
// lifetime does, with its cause (bounce.ErrExiting), and never with CTX's own
// cancellation: the work Drain joins outlives the request that started it,
// never the daemon. stop releases it once that work is over.
func (q *queue) underLife(ctx context.Context) (context.Context, func()) {
	bounded, cancel := context.WithCancelCause(context.WithoutCancel(ctx))
	unhook := context.AfterFunc(q.life, func() { cancel(context.Cause(q.life)) })
	return bounded, func() {
		unhook()
		cancel(nil)
	}
}

// waitForClassifications joins every in-flight classification goroutine. It is
// unexported and exists for the package's own tests, which must observe a
// verdict without sleeping for it.
func (q *queue) waitForClassifications() { q.classifying.Wait() }

// Drain implements Queue: a BOUNDED join of the classification verdicts, the
// background revivals, the passes of a cold gate, and the bounces the
// registry is running. It reports whether they all left, so the caller
// decides what an overrun means rather than this package guessing — and it is
// bounded because an unbounded wait is a daemon that does not exit.
func (q *queue) Drain(bound time.Duration) bool {
	q.mu.Lock()
	q.exiting = true
	q.mu.Unlock()
	q.endLife(bounce.ErrExiting)
	left := make(chan struct{})
	// inflight: joined: the function that starts it waits for it.
	go func() {
		q.classifying.Wait()
		q.reviving.Wait()
		q.gatePasses.Wait()
		q.releasing.Wait()
		// A departure decision can START a bounce, so it is joined first.
		q.departing.Wait()
		q.bouncing.Wait()
		close(left)
	}()
	select {
	case <-left:
		return true
	case <-time.After(bound):
		return false
	}
}

// saidText renders a submission's text for the classifier and the durable turn
// record: holdfold.SaidText, the one reading the hold tray shares.
func saidText(said *conversationv1.UserSaid) string {
	return holdfold.SaidText(said)
}

// inQueueOrder sorts HELD in place into the order the prompts were queued,
// oldest first, keeping the order of two queued in the same instant, and
// answers it.
func inQueueOrder(held []wsm.HeldPrompt) []wsm.HeldPrompt {
	sort.SliceStable(held, func(i, j int) bool { return held[i].QueuedAt.Before(held[j].QueuedAt) })
	return held
}
