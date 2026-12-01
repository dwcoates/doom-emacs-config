package footer

import (
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// THE TURN'S WAIT ON THE VENDOR.
//
// Once the shim has taken a turn, the step reads `waiting` rather than
// `thinking` while the turn waits on the vendor API (owner ruling,
// 2026-11-30): its current request has not been answered yet
// (conversation.v1.SessionResponseWait, the shim's level), or the vendor has
// been silent past the silence threshold (vendorsilence.go). Every status
// indicator draws the step grey, so a workspace turns red only once the
// vendor answers.

// responseWaitLevel is the shim's statement of whether the vendor has answered
// one turn's current request.
type responseWaitLevel struct {
	// turn is the turn the statement is about.
	turn ids.TurnID
	// awaiting reports a request the vendor has not answered yet.
	awaiting bool
}

// vendorWait is which wait, if any, the turn's step stands on.
type vendorWait int

const (
	// waitNone is a turn the vendor is answering.
	waitNone vendorWait = iota
	// waitAwaitingResponse is a request the vendor has not answered yet.
	waitAwaitingResponse
	// waitSilent is a vendor silent past the threshold.
	waitSilent
)

// vendorWait answers which wait the turn in flight stands on. The silence is
// named when both hold: it is the stronger claim that something is wrong.
func (r *resolver) vendorWait(s *wsState) vendorWait {
	switch {
	case r.vendorSilent(s):
		return waitSilent
	case s.awaitingResponse():
		return waitAwaitingResponse
	default:
		return waitNone
	}
}

// awaitingResponse reports whether the turn in flight's current request is
// unanswered. A shim that states the level answers it: a statement about this
// turn says which, and with none yet the turn's first request is still out,
// since the shim states the answer the moment its response starts. A shim that
// does not state it never says the vendor answered, so nothing is awaited.
func (s *wsState) awaitingResponse() bool {
	if !s.responseWaitStated || s.turn == nil {
		return false
	}
	if s.responseWait == nil || s.responseWait.turn != s.turn.ID {
		return true
	}
	return s.responseWait.awaiting
}

// waitingStep is the `waiting` step for WAIT, or nil for no wait.
// WITHINGRACE is the wait being younger than the vendor-wait grace
// (vendorwaitgrace.go): an unanswered request carries it, a silent vendor
// never does, since the silence threshold exceeds the grace.
func waitingStep(wait vendorWait, withinGrace bool) *frontendv1.FooterSubStatusWorkingWaiting {
	switch wait {
	case waitAwaitingResponse:
		return &frontendv1.FooterSubStatusWorkingWaiting{Reason: &frontendv1.FooterSubStatusWorkingWaiting_AwaitingResponse{
			AwaitingResponse: &frontendv1.FooterSubStatusWorkingWaitingAwaitingResponse{WithinGrace: withinGrace}}}
	case waitSilent:
		return &frontendv1.FooterSubStatusWorkingWaiting{Reason: &frontendv1.FooterSubStatusWorkingWaiting_Silent{
			Silent: &frontendv1.FooterSubStatusWorkingWaitingSilent{}}}
	default:
		return nil
	}
}

// takeResponseWait holds the shim's statement of whether the vendor has
// answered a turn's request. A statement with no state set breaks the
// contract (exactly one arm is set), and is recorded and not held.
func (r *resolver) takeResponseWait(ws ids.WorkspaceID, s *wsState, wait *conversationv1.SessionResponseWait) {
	turn := ids.TurnID(wait.GetTurn().GetValue())
	switch wait.GetState().(type) {
	case *conversationv1.SessionResponseWait_Awaiting:
		s.responseWait = &responseWaitLevel{turn: turn, awaiting: true}
		r.beginVendorWait(ws, s)
	case *conversationv1.SessionResponseWait_Answered:
		s.responseWait = &responseWaitLevel{turn: turn, awaiting: false}
	default:
		r.logOf(ws, s).Error("daemon.footer.response_wait_unread",
			"the shim stated a turn's wait on the vendor with no state; it is not held", dlog.Context{
				"turn_id":             string(turn),
				"invariant_violation": "conversation.v1.SessionResponseWait sets exactly one state arm",
			})
		return
	}
	r.logOf(ws, s).Debug("daemon.footer.response_wait", "the shim stated a turn's wait on the vendor", dlog.Context{
		"turn_id": string(turn), "awaiting": s.responseWait.awaiting,
		"turn_in_flight": s.turn != nil && s.turn.ID == turn,
	})
}
