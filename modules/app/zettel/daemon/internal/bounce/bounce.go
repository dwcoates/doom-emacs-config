// Package bounce is the vocabulary of the per-workspace BOUNCE REGISTRY: the
// request a rollout makes to replace what serves a workspace, and the decision
// the workspace's prompt queue answers it with.
//
// THE PROMPT QUEUE OWNS THE DECISION (owner design, 2026-09-23). The queue is
// what dispatches a workspace's turns, so it is the one place where "the
// workspace is free" and "bounce it now" can be decided without a queued
// prompt starting a turn in between: both happen under the queue's own
// per-workspace delivery lock, and a workspace it decides to bounce moves to
// DRAINING, where nothing is dispatched until the bounce has finished.
//
// A workspace with nothing in flight — no turn, no detached work (background
// subagents, background shells, monitors) — is bounced AT ONCE, and so is one
// whose bounce ends none of that work (Gate). Any other with work in flight is
// REGISTERED, and the registry is checked on the daemon's own freeness edges
// (a turn's end, a detached item's end), never by polling.
// QUEUED PROMPTS NEVER BLOCK A BOUNCE: they stay queued and are delivered to
// whatever serves the workspace once the bounce is done.
//
// It is a leaf of its own so the queue, which decides, and the rollout, which
// asks, share one spelling without importing each other.
package bounce

import (
	"context"
	"errors"
	"fmt"

	"zettel/daemon/internal/ids"
)

// Func performs a bounce once the workspace is drained: it replaces what
// serves the workspace (a stale shim stood down and a fresh one resumed; a
// workspace transferred to a successor daemon). It runs on its own goroutine,
// OFF the queue's delivery lock, and nothing is dispatched to the workspace
// while it runs.
type Func func(ctx context.Context, ws ids.WorkspaceID) error

// Request asks the registry to bounce one workspace.
type Request struct {
	// Reason names why, for every record the bounce writes. REQUIRED.
	Reason string
	// Force bounces at once even with work in flight: a turn, and every
	// detached item that runs inside the shim's vendor child, end with it. A
	// forced deploy is the only thing that sets it, and a forced replacement
	// never carries the work (CarriesWork).
	Force bool
	// Run performs the bounce. REQUIRED.
	Run Func
	// KeepDraining leaves the workspace DRAINING after a successful Run: the
	// workspace no longer belongs to this daemon (a handover transfer), and its
	// queued intake is the successor's to deliver.
	KeepDraining bool
	// ReplacesShim marks a bounce whose Run replaces the workspace's SHIM
	// with a fresh one (a stale build, the restart verb, a log at its
	// ceiling), as opposed to moving the workspace elsewhere (a handover
	// transfer). It decides what the shim DEPARTING under a registered bounce
	// means: the work the bounce waited on has ended either way, but a
	// replacement is only wanted while the workspace is open and the shim
	// died on its own. One whose session this daemon ended itself, or whose
	// workspace is closed, is UNREGISTERED instead (ErrUnregistered): the
	// next bring-up, if any, spawns the installed build anyway, and a relaunch
	// would revive a workspace nobody asked to be running.
	ReplacesShim bool
	// WaitsBehindMerge marks an unforced shim REPLACEMENT that waits for a
	// merge holding the workspace's lease to release it (a stale build, a
	// stale skill set): the registry does not take it while a merge's lease
	// stands, so it never drains the workspace the merge is driving, and the
	// lease's release takes it (promptqueue OnLeaseChanged).
	//
	// A BOUNCE AND A MERGE NEVER WAIT ON EACH OTHER (2026-11-14 20:47 to
	// 05:4x, the doom queue stalled 8.5 hours). Taken at a turn's end and
	// only then deferred behind the merge's lease by its run, the bounce had
	// swallowed the turn end, and the drain's end delivered nothing under the
	// merge's holding lease: the merge's own held turn was never delivered,
	// the merge waited on it, and the bounce waited on the merge.
	WaitsBehindMerge bool
	// CarriesWork marks an unforced shim REPLACEMENT whose run can hand the
	// session's running work to the fresh shim, so the registry runs it over
	// work in flight instead of waiting for freeness (GateFreeness). A run
	// that finds it cannot answers ErrDeferred, and the registry then waits
	// for freeness as for any other replacement; one that found the session
	// momentarily busy answers ErrCarryBusy.
	CarriesWork bool
	// WaitFor is the gate the request waits on before it runs. The zero value
	// is GateFreeness. Only a MOVE (KeepDraining) may ask for
	// GateDispatchQuiet.
	WaitFor Gate
	// Done, when set, is told how the bounce ended. It is called once, after
	// the workspace has left draining (or, with KeepDraining, after Run), or
	// with ErrUnregistered when the registry dropped the bounce unrun. A run
	// that DEFERRED (ErrDeferred) is not an end: the registry keeps Done for
	// the rerun, and tells it that rerun's outcome.
	Done func(error)
}

// Gate is what a bounce waits on before the registry runs it.
//
// WHAT ENDS NOTHING WAITS ON NOTHING (owner rulings, 2026-09-27 and
// 2026-12-21). Moving a workspace to another daemon ends nothing: the shim
// keeps running, detached, and the daemon it moves to adopts it mid-turn. A
// shim replacement that CARRIES its session's work ends nothing either: the
// vendor child is held outside the shim, and the fresh shim attaches to it
// (Request.CarriesWork). Both wait only until no DELIVERY is in flight, which
// the registry's own per-workspace delivery lock already guarantees at the
// instant it decides. Every other shim replacement, and one whose work turned
// out not to be carriable, ends what runs in the vendor child, so it waits for
// the workspace to fall free.
//
// FREENESS IS A READING, AND THE SHIM'S REFUSAL OUTRANKS IT. The vendor can
// start a turn on its own between the registry's judgement and the stand-down
// (a concluding subagent's notification wakes the main agent), so an
// unforced replacement whose shim refuses the stand-down as live answers
// ErrDeferred and is re-registered behind that work: an unforced shim
// replacement never ends live work.
type Gate int

// The gates.
const (
	// GateFreeness waits for no turn in flight and no live detached work,
	// unless the request carries that work (Request.CarriesWork): the
	// shim-replacement gate, and the zero value.
	GateFreeness Gate = iota
	// GateDispatchQuiet waits only for the delivery lock: no StartTurn is
	// mid-flight when the bounce is decided, and none can start after it.
	// Turns and detached work run on through it.
	GateDispatchQuiet
)

// String names a gate for the records.
func (g Gate) String() string {
	switch g {
	case GateFreeness:
		return "freeness"
	case GateDispatchQuiet:
		return "dispatch_quiet"
	default:
		return "unknown"
	}
}

// ErrHandedAcross is what Done is told for a shim REPLACEMENT a dispatch-quiet
// move carried to the daemon it took the workspace to: the move ran without
// waiting for the replacement's freeness, and the replacement runs on that
// daemon after its adoption, at ITS freeness (or at once, when forced). It is
// an outcome, not a failure.
var ErrHandedAcross = errors.New("bounce: handed across; the daemon the workspace moved to runs the replacement after its adoption")

// ErrExiting is the cause the prompt queue's own lifetime ends with when the
// daemon exits (promptqueue Drain), and so what a bounce cut by that exit is
// told. The bounce ran under that lifetime and stopped where it stood, because
// the exit joins it on a bound; the next daemon's adoption judges the
// workspace's shim again. It is an outcome, not a failure.
var ErrExiting = errors.New("bounce: the daemon exited while the bounce ran; the next daemon judges the workspace's shim again at its adoption")

// Exiting reports whether CTX ended because the daemon exited (ErrExiting),
// so a step a bounce or a revival cut short records the exit's end rather than
// a failure.
func Exiting(ctx context.Context) bool {
	return errors.Is(context.Cause(ctx), ErrExiting)
}

// ErrDeferred is what a shim REPLACEMENT's Run answers when it gave the bounce
// back UNPERFORMED: its unforced stand-down was refused by the shim as `live`
// (or went unanswered and the shim did not leave), so work the registry's
// freeness gate could not see -- a turn the vendor started on its own the
// instant a subagent concluded -- is running in the shim it would replace.
//
// A replacement that could carry that work (Request.CarriesWork) answers it
// only when the work turned out not to be carriable.
//
// AN UNFORCED SHIM REPLACEMENT NEVER ENDS LIVE WORK. The shim's own refusal is
// atomic and authoritative about its liveness, where the registry's freeness
// is a reading that can be overtaken, so the refusal wins: nothing was
// stopped, the old shim keeps serving, and the registry re-registers the
// bounce behind the work in flight, taking it at the next freeness edge. It is
// an outcome, not a failure.
var ErrDeferred = errors.New("bounce: deferred; the shim refused to stand down over live work, so the replacement waits for its next freeness")

// ErrDeferredBehindLease is a deferral (it wraps ErrDeferred) whose run gave
// the bounce back because ANOTHER HOLDER's lease holds the workspace -- a
// merge driving the session between its turns -- not because the shim
// refused over live work.
//
// WHAT RE-JUDGES A DEFERRAL IS WHAT IT WAITS ON. A lease release can end this
// one, so a lease change during its run re-judges it. A shim's `live` refusal
// is ended only by the shim's work ending; a lease change says nothing about
// that work, and the replacement's own restart hold, released as its run
// gives the bounce back, is a lease change. Re-judging that refusal on it
// retook the bounce 2ms later, about five times a second for as long as the
// work ran (2026-10-14 15:24-15:36, cpu-orphaned-test-processes).
var ErrDeferredBehindLease = fmt.Errorf("bounce: deferred behind another holder's lease, so the replacement waits for its release: %w", ErrDeferred)

// ErrCarryBusy is a deferral (it wraps ErrDeferred) whose run could have
// carried the session's work but found something mid-exchange that no other
// shim could take over (a call in progress inside the shim). It passes, so the
// registry carries the work at the next edge of that work rather than waiting
// for all of it to end.
var ErrCarryBusy = fmt.Errorf("bounce: deferred; the session was mid-exchange, so its work is carried at its next edge: %w", ErrDeferred)

// Outcome is what a bounce's Done error MEANS. Every Done that reports a shim
// replacement's end classifies it here, so no caller reads a non-failure
// outcome (ErrUnregistered, ErrHandedAcross) as a failure by forgetting one.
type Outcome int

const (
	// OutcomeFinished: the bounce ran and succeeded.
	OutcomeFinished Outcome = iota
	// OutcomeUnregistered: the bounce was dropped unrun because what it would
	// replace departed and nothing is left to replace.
	OutcomeUnregistered
	// OutcomeHandedAcross: a move carried the bounce to the daemon the
	// workspace moved to, which runs it after its adoption.
	OutcomeHandedAcross
	// OutcomeFailed: the bounce failed.
	OutcomeFailed
	// OutcomeExited: the daemon exited while the bounce ran, and the bounce
	// stopped where it stood (ErrExiting).
	OutcomeExited
	// OutcomeDeferred: the run gave the bounce back unperformed, because what
	// it would replace refused to stand down over live work (ErrDeferred).
	// The registry re-registers it behind that work; it is never told to a
	// Done, which hears the rerun's outcome instead.
	OutcomeDeferred
)

// OutcomeOf classifies a Done error.
func OutcomeOf(err error) Outcome {
	switch {
	case err == nil:
		return OutcomeFinished
	case errors.Is(err, ErrUnregistered):
		return OutcomeUnregistered
	case errors.Is(err, ErrHandedAcross):
		return OutcomeHandedAcross
	case errors.Is(err, ErrDeferred):
		return OutcomeDeferred
	case errors.Is(err, ErrExiting):
		return OutcomeExited
	default:
		return OutcomeFailed
	}
}

// ErrMovedAway refuses a request against a workspace whose move has already
// SEALED what it carries to the next daemon: nothing asked of this daemon now
// can reach that daemon, so the caller asks the daemon the workspace moved to.
// The transport answers it as `transferring_away`.
var ErrMovedAway = errors.New("bounce: the workspace is moving to another daemon; ask the daemon it moved to")

// Handoff is what a workspace's prompt queue held ONLY IN MEMORY when a
// dispatch-quiet move sealed it: the part of the queue's state that is not a
// durable row and would otherwise die with this daemon while the work it
// orders is still running on the adopted shim. The move carries it to the
// daemon it takes the workspace to, which installs it before it dials the
// shim.
type Handoff struct {
	// Acts are session acts a daemon built before acts were durable held
	// entries queued in its memory, in submission order. This build writes
	// none -- its acts are holds, which every daemon reads from the store --
	// and holds any it adopts.
	Acts []HandoffAct `json:"acts,omitempty"`
	// Cut is the context cut (/clear, /compact) that IS the running turn, nil
	// when none is.
	Cut *HandoffCut `json:"cut,omitempty"`
	// Head is the held prompt an interjection moved to the SEMANTIC HEAD: its
	// interrupt was sent, and it is delivered first at the running turn's end.
	Head string `json:"head,omitempty"`
	// Interrupting reports the footer's waiting-interrupting status.
	Interrupting bool `json:"interrupting,omitempty"`
}

// HandoffAct is one queued session act.
type HandoffAct struct {
	Kind   string `json:"kind"`
	Value  string `json:"value,omitempty"`
	Turn   string `json:"turn,omitempty"`
	Origin int32  `json:"origin,omitempty"`
}

// HandoffCut is the running context cut: its turn and its command.
type HandoffCut struct {
	Turn    string `json:"turn"`
	Command int32  `json:"command"`
}

// Empty reports whether the handoff carries nothing.
func (h Handoff) Empty() bool {
	return len(h.Acts) == 0 && h.Cut == nil && h.Head == "" && !h.Interrupting
}

// ErrUnregistered is what Done is told for a registered bounce the registry
// DROPPED UNRUN: the shim it would have replaced departed, and nothing is
// left for it to replace (see Request.ReplacesShim). It is an outcome, not a
// failure.
var ErrUnregistered = errors.New("bounce: unregistered; the shim it would replace departed and nothing is left to replace")

// Decision is what the registry did with a request.
type Decision struct {
	// Now reports that the bounce was started at once.
	Now bool
	// Forced reports that it was started at once over work in flight.
	Forced bool
	// AlreadyPending reports that a bounce was already registered or running
	// for the workspace; the request joined it rather than starting a second.
	AlreadyPending bool
	// TurnInFlight and DetachedWork are what a REGISTERED bounce waits on (and,
	// for a forced one, what it ended).
	TurnInFlight bool
	DetachedWork int
}
