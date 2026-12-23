package workspace

import (
	"errors"
	"fmt"

	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/shimclient"
)

// The shim's own refusal arm names, spelled exactly as the shim.v1 failure
// oneofs spell them. They are constants because each one becomes a row in
// daemon/ERROR-ARMS.md and a verb's answer to the caller, and the three must
// not drift.
const (
	// ArmShimUnknownAgent is an agent the shim does not know: the addressed row
	// is stale.
	ArmShimUnknownAgent = "unknown_agent"
	// ArmShimNoOpenAsk is an answer to an ask the shim has already closed.
	ArmShimNoOpenAsk = "no_open_ask"
	// ArmShimAnswerMismatch is an answer whose shape the shim rejected.
	ArmShimAnswerMismatch = "answer_mismatch"
	// ArmShimNothingRunning is a stop with nothing to stop.
	ArmShimNothingRunning = "nothing_running"
	// ArmShimNoSession is a shim verb against a session that is not up.
	ArmShimNoSession = "no_session"
	// ArmShimNotDeliverable is the SDK limit landed in landing 3: a prompt
	// addressed to a subagent has NO SDK ROUTE. It is answered honestly rather
	// than swallowed — the control is not hidden this wave, so the caller is
	// told the route does not exist.
	ArmShimNotDeliverable = "not_deliverable"
	// ArmShimAgentBusy is the shim's UpdateAgentFailure.agent_busy (landing 7):
	// the addressed subagent's OWN turn is already open, so the prompt has no
	// place to land. The daemon never judges a subagent's turn itself; it
	// relays the shim's verdict.
	ArmShimAgentBusy = "agent_busy"
	// ArmShimUnknownWork is a detached shell the shim does not know.
	ArmShimUnknownWork = "unknown_work"
	// ArmShimAlreadyEnded is a detached shell that has already finished.
	ArmShimAlreadyEnded = "already_ended"
	// ArmShimTurnLive is a kill the shim refused because the turn is still
	// live. KillTurn no longer produces it (an unforced kill spares detached
	// work); KillSession still does.
	ArmShimTurnLive = "live"
	// ArmShimNotTheOpenTurn is a kill naming a turn that is not the open one.
	ArmShimNotTheOpenTurn = "not_the_open_turn"
	// ArmShimNoTurnOpen is a kill with no turn open.
	ArmShimNoTurnOpen = "no_turn_open"
	// ArmShimQueryRefusedToEnd is a session kill the vendor query would not
	// honor.
	ArmShimQueryRefusedToEnd = "query_refused_to_end"
	// ArmShimModelNotInCatalog is SetSessionModelFailure.model_not_in_catalog:
	// the shim's own catalog does not carry the model. The daemon's own
	// `SetModelError` spells the SAME condition `not_in_catalog`, so the rpc
	// handler RENAMES this arm onto that one rather than let the shim's
	// spelling answer as an unlanded arm.
	ArmShimModelNotInCatalog = "model_not_in_catalog"
	// ArmShimCold is SetSessionModelFailure.cold: the switch would discard a
	// warm cache above the threshold the daemon stated. `SetModelError` spells
	// it with the SAME name (landing 10), so it relays by name; the daemon's
	// own policy keeps it from arising (see sender.SetModel), and the
	// remediation menu (pay | clear | compact) is the cold gate row's.
	ArmShimCold = "cold"
	// ArmShimAskOpen is StartTurnFailure.ask_open: a prompt sent to join the
	// running turn while an ask blocks the vendor. The queue keeps it held for
	// the running turn's end (promptqueue.ErrAskOpen).
	ArmShimAskOpen = "ask_open"
	// ArmShimPromptRecorded is StartTurnFailure.prompt_recorded: the vendor's
	// transcript already records the turn's prompt, so the shim never pushes it
	// again (promptqueue.ErrPromptRecorded).
	ArmShimPromptRecorded = "prompt_recorded"
	// ArmShimNoTurnToJoin is StartTurnFailure.no_turn_to_join: a prompt sent
	// to join the running turn while no turn is open on the shim to join. The
	// queue keeps it held for the running turn's end
	// (promptqueue.ErrNoTurnToJoin).
	ArmShimNoTurnToJoin = "no_turn_to_join"
	// ArmShimUnspecified is a failure whose kind oneof is unset, which is
	// illegal on the wire and is surfaced rather than guessed at.
	ArmShimUnspecified = "unspecified"
	// ArmShimRefused is InterruptError.shim_refused: the shim would not perform
	// the kill and named no arm the contract carries — an unset kind oneof, or
	// a failure at the transport under it. It carries the shim's own words as
	// `detail`, and is the FALLTHROUGH, never a substitute for an arm the shim
	// did name.
	ArmShimRefused = "shim_refused"
)

// ShimRefusal is one shim verb's TYPED refusal, carried up to the verb that
// asked so the caller learns WHICH refusal it was rather than a sentence.
//
// It exists because the shim's failure oneofs are the only place that
// distinguishes "the row you clicked is stale" from "the SDK has no route for
// this at all", and collapsing both into one error string would have the verbs
// answer every shim refusal identically.
type ShimRefusal struct {
	// Verb is the shim verb that refused.
	Verb string
	// Arm is the failure oneof's arm name.
	Arm string
	// Detail is the shim's own sentence, kept as evidence.
	Detail string
}

// standingDowner is the slice of a shim client that says whether this daemon
// is standing it down (shimclient.Client.StandingDown).
type standingDowner interface {
	StandingDown() bool
}

// shimRefused is THE ONE READING of a shim verb's typed refusal: VERB refused
// with ARM and the shim's DETAIL, answered by CLIENT.
//
// A REFUSAL FROM A SHIM THIS DAEMON IS STANDING DOWN IS THE SHIM GOING, not
// the vendor's verdict: ending the session closes the vendor's query, and a
// call in flight is refused for it (2026-11-25 18:02:50, prod-mediator: a
// SetSessionEffort was answered vendor_refused "Query closed before response
// received" by the shim a skills_changed bounce was standing down). It is
// answered as shimclient.ErrStandDownOrdered, the same answer as a call the
// stand-down cut at the transport, with the refusal kept in the chain, so
// every caller that reads the arm (AsShimRefusal, ShimRefusal.Is) still
// reads it and every caller that reads the stand-down records it at INFO.
//
// KillSession's refusal never goes through here: the kill itself raises the
// latch, so its every refusal would read as the stand-down it is refusing.
func shimRefused(client standingDowner, verb, arm, detail string) error {
	refusal := &ShimRefusal{Verb: verb, Arm: arm, Detail: detail}
	if client.StandingDown() {
		return fmt.Errorf("%w: %w", shimclient.ErrStandDownOrdered, refusal)
	}
	return refusal
}

// refusedNoSession reports whether ERR is a shim's refusal because it holds
// no session, whatever verb was refused. THE ONE such check (shimarms_test.go
// holds every caller to it).
func refusedNoSession(err error) bool {
	var refusal *ShimRefusal
	return errors.As(err, &refusal) && refusal.Arm == ArmShimNoSession
}

// Is matches promptqueue.ErrShimHasNoSession for a StartTurn the shim refused
// because it holds no session: the queue holds that prompt under the
// reconnect hold rather than retiring it. It matches promptqueue.ErrAskOpen
// for a join the shim refused because an ask blocks the vendor: the queue
// keeps that prompt held for the running turn's end, and
// promptqueue.ErrNoTurnToJoin for a join the shim refused because no turn is
// open there to join, which the queue holds the same way. It matches
// promptqueue.ErrPromptRecorded for a start or a join whose prompt the vendor
// already recorded: the queue retires that entry as delivered.
func (r *ShimRefusal) Is(target error) bool {
	if r.Verb != "StartTurn" {
		return false
	}
	switch target {
	case promptqueue.ErrShimHasNoSession:
		return r.Arm == ArmShimNoSession
	case promptqueue.ErrAskOpen:
		return r.Arm == ArmShimAskOpen
	case promptqueue.ErrNoTurnToJoin:
		return r.Arm == ArmShimNoTurnToJoin
	case promptqueue.ErrPromptRecorded:
		return r.Arm == ArmShimPromptRecorded
	default:
		return false
	}
}

// KillRefusedLive reports that this refusal is a KillTurn the shim declined
// because the turn is still LIVE. The shim no longer produces it: an unforced
// kill interrupts the synchronous turn and leaves detached work running. So
// one arriving is a CONTRACT BREACH, and the prompt queue matches it
// structurally (via a package-local interface) to name the breach rather than
// bury it among ordinary refusals.
func (r *ShimRefusal) KillRefusedLive() bool {
	return r.Verb == "KillTurn" && r.Arm == ArmShimTurnLive
}

// KillFoundNoTurnOpen reports that this refusal is a KillTurn that found no
// turn open: the turn it named had already ended, or had closed leaving only
// detached work, which an unforced kill never stops. For an interjection that
// is an expected race, not a fault — the turn ended on its own — and the
// prompt queue matches it structurally to narrate it at info.
func (r *ShimRefusal) KillFoundNoTurnOpen() bool {
	return r.Verb == "KillTurn" && r.Arm == ArmShimNoTurnOpen
}

// KillRefusedNotTheOpenTurn reports that this refusal is a KillTurn naming a
// turn that is not the shim's open one. For an interjection whose turn has
// since ended and been followed by the next, that is an expected race, and the
// prompt queue matches it structurally to tell it from a real disagreement.
func (r *ShimRefusal) KillRefusedNotTheOpenTurn() bool {
	return r.Verb == "KillTurn" && r.Arm == ArmShimNotTheOpenTurn
}

// Error renders the verb, the arm and the shim's own words, because the
// evidence is the point.
func (r *ShimRefusal) Error() string {
	if r.Detail == "" {
		return fmt.Sprintf("shim %s refused: %s", r.Verb, r.Arm)
	}
	return fmt.Sprintf("shim %s refused: %s: %s", r.Verb, r.Arm, r.Detail)
}

// AsShimRefusal reports whether err is a typed shim refusal, which is how a
// verb decides between propagating a named arm and reporting a transport
// failure.
func AsShimRefusal(err error) (*ShimRefusal, bool) {
	var refusal *ShimRefusal
	if errors.As(err, &refusal) {
		return refusal, true
	}
	return nil, false
}

// Benign reports whether this refusal is a DOMAIN OUTCOME rather than a
// failure: the thing the caller asked to stop was already not running. Those
// answer as success — "nothing running" is an answer — so a verb never turns
// one into a refusal.
func (r *ShimRefusal) Benign() bool {
	switch r.Arm {
	case ArmShimNothingRunning, ArmShimAlreadyEnded, ArmShimNoTurnOpen:
		return true
	default:
		return false
	}
}

// GoneFromTheSweep reports whether this refusal means the swept item is no
// longer there to stop: the shim has forgotten the agent or the shell run
// entirely. It is DISTINCT from Benign, which is the answer a SINGLE addressed
// stop gives its caller — an addressed row the shim has forgotten is a stale
// row the caller clicked, and it is told so by name.
//
// A FAN-WIDE sweep never addresses a specific item, so it has no such row to
// report on: it walks the freeness read's snapshot, and an item the shim has
// already dropped between that read and the stop is exactly the state the
// caller asked for. Answering it with a per-agent arm the Interrupt contract
// does not carry (endpoint_interrupt.proto's InterruptError has no
// `unknown_agent`) would fail a stop that in fact succeeded.
func (r *ShimRefusal) GoneFromTheSweep() bool {
	switch r.Arm {
	case ArmShimUnknownAgent, ArmShimUnknownWork:
		return true
	default:
		return r.Benign()
	}
}

// updateAgentArm names an UpdateAgent failure's arm.
func updateAgentArm(failure *shimv1.UpdateAgentFailure) string {
	switch failure.GetKind().(type) {
	case *shimv1.UpdateAgentFailure_UnknownAgent:
		return ArmShimUnknownAgent
	case *shimv1.UpdateAgentFailure_NoOpenAsk:
		return ArmShimNoOpenAsk
	case *shimv1.UpdateAgentFailure_AnswerMismatch:
		return ArmShimAnswerMismatch
	case *shimv1.UpdateAgentFailure_NothingRunning:
		return ArmShimNothingRunning
	case *shimv1.UpdateAgentFailure_NoSession:
		return ArmShimNoSession
	case *shimv1.UpdateAgentFailure_NotDeliverable:
		return ArmShimNotDeliverable
	case *shimv1.UpdateAgentFailure_AgentBusy:
		return ArmShimAgentBusy
	default:
		return ArmShimUnspecified
	}
}

// stopBashArm names a StopBash failure's arm.
func stopBashArm(failure *shimv1.StopBashFailure) string {
	switch failure.GetKind().(type) {
	case *shimv1.StopBashFailure_UnknownWork:
		return ArmShimUnknownWork
	case *shimv1.StopBashFailure_AlreadyEnded:
		return ArmShimAlreadyEnded
	default:
		return ArmShimUnspecified
	}
}

// killTurnArm names a KillTurn failure's cause.
func killTurnArm(failure *shimv1.KillTurnFailure) string {
	switch failure.GetCause().(type) {
	case *shimv1.KillTurnFailure_Live:
		return ArmShimTurnLive
	case *shimv1.KillTurnFailure_NotTheOpenTurn:
		return ArmShimNotTheOpenTurn
	case *shimv1.KillTurnFailure_NoTurnOpen:
		return ArmShimNoTurnOpen
	case *shimv1.KillTurnFailure_NoSession:
		return ArmShimNoSession
	default:
		return ArmShimUnspecified
	}
}

// killSessionArm names a KillSession failure's cause.
func killSessionArm(failure *shimv1.KillSessionFailure) string {
	switch failure.GetCause().(type) {
	case *shimv1.KillSessionFailure_Live:
		return ArmShimTurnLive
	case *shimv1.KillSessionFailure_NoSession:
		return ArmShimNoSession
	case *shimv1.KillSessionFailure_QueryRefusedToEnd:
		return ArmShimQueryRefusedToEnd
	default:
		return ArmShimUnspecified
	}
}

// The RollBackSession failure arms (shim.v1 RollBackSessionFailure.cause).
const (
	ArmShimPromptNotRecorded  = "prompt_not_recorded"
	ArmShimUnseenPrompt       = "unseen_prompt"
	ArmShimVendorRefused      = "vendor_refused"
	ArmShimFilesNotRestorable = "files_not_restorable"
)

// rollBackSessionArm names a RollBackSession failure's cause, and the vendor's
// own words when the arm carries them (a refusal's message, the reason files
// cannot be restored): those words are what the user is shown.
func rollBackSessionArm(failure *shimv1.RollBackSessionFailure) (arm, vendor string) {
	switch cause := failure.GetCause().(type) {
	case *shimv1.RollBackSessionFailure_NoSession:
		return ArmShimNoSession, ""
	case *shimv1.RollBackSessionFailure_PromptNotRecorded:
		return ArmShimPromptNotRecorded, ""
	case *shimv1.RollBackSessionFailure_UnseenPrompt:
		return ArmShimUnseenPrompt, cause.UnseenPrompt.GetVendorPromptUuid()
	case *shimv1.RollBackSessionFailure_FilesNotRestorable:
		return ArmShimFilesNotRestorable, cause.FilesNotRestorable.GetVendorMessage()
	default:
		return ArmShimUnspecified, ""
	}
}
