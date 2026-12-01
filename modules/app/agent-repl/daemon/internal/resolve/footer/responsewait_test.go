package footer

import (
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/ids"
)

// waitStatingSession starts a session whose shim states whether the vendor has
// answered a turn's request (SESSION_CONTRACT_RESPONSE_WAIT_LEVEL).
func waitStatingSession(h *harness) {
	connected(h)
	h.r.OnSessionStarted(testWS, &conversationv1.SessionStarted{
		Contract: conversationv1.SessionContract_SESSION_CONTRACT_RESPONSE_WAIT_LEVEL,
	})
}

// ackedTurn stands TURN and has the shim take it.
func ackedTurn(h *harness, turn ids.TurnID) {
	h.r.SetTurn(testWS, &TurnStarted{ID: turn, At: instant, Act: ActPrompt})
	h.r.AckTurn(testWS)
}

// responseWait is the shim's statement of TURN's wait: awaiting, or answered.
func responseWait(turn ids.TurnID, awaiting bool) *conversationv1.SessionUpdate {
	wait := &conversationv1.SessionResponseWait{Turn: &conversationv1.TurnId{Value: string(turn)}}
	if awaiting {
		wait.State = &conversationv1.SessionResponseWait_Awaiting{Awaiting: &conversationv1.SessionResponseWaitAwaiting{}}
	} else {
		wait.State = &conversationv1.SessionResponseWait_Answered{Answered: &conversationv1.SessionResponseWaitAnswered{}}
	}
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ResponseWait{ResponseWait: wait}}
}

// waitReason names the published working step's wait reason, or the step
// itself when it is not `waiting`.
func waitReason(t *testing.T, h *harness) string {
	t.Helper()
	arm := working(t, h)
	waiting := arm.GetWaiting()
	if waiting == nil {
		return stepName(arm)
	}
	switch waiting.GetReason().(type) {
	case *frontendv1.FooterSubStatusWorkingWaiting_AwaitingResponse:
		return "waiting/awaiting_response"
	case *frontendv1.FooterSubStatusWorkingWaiting_Silent:
		return "waiting/silent"
	default:
		return "waiting/unset"
	}
}

func TestTheTurnsWaitOnTheVendorNamesTheStep(t *testing.T) {
	tests := []struct {
		name    string
		updates []*conversationv1.SessionUpdate
		want    string
	}{
		{name: "the shim took the turn and stated nothing yet", want: "waiting/awaiting_response"},
		{name: "the shim states the request awaits", updates: []*conversationv1.SessionUpdate{responseWait(testTurnID, true)}, want: "waiting/awaiting_response"},
		{name: "the vendor answered the request", updates: []*conversationv1.SessionUpdate{responseWait(testTurnID, true), responseWait(testTurnID, false)}, want: "thinking"},
		{name: "tool results went back and the next request awaits", updates: []*conversationv1.SessionUpdate{responseWait(testTurnID, false), responseWait(testTurnID, true)}, want: "waiting/awaiting_response"},
		{name: "a statement about another turn", updates: []*conversationv1.SessionUpdate{responseWait("turn-other", false)}, want: "waiting/awaiting_response"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			waitStatingSession(h)
			ackedTurn(h, testTurnID)

			// Act
			for _, update := range tt.updates {
				h.r.OnSessionUpdate(testWS, update)
			}

			// Assert
			if got := waitReason(t, h); got != tt.want {
				t.Fatalf("step = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestAnAnswerStatedBeforeTheTurnStandsIsReadOnceItDoes(t *testing.T) {
	// Arrange: the shim's statement outran the turn's own edge.
	h := newHarness(t)
	waitStatingSession(h)
	h.r.OnSessionUpdate(testWS, responseWait(testTurnID, false))

	// Act
	ackedTurn(h, testTurnID)

	// Assert
	if got := waitReason(t, h); got != "thinking" {
		t.Fatalf("step = %q, want thinking", got)
	}
}

func TestAShimThatDoesNotStateTheWaitDrawsTheModelThinking(t *testing.T) {
	// Arrange: a shim of an earlier contract revision.
	h := newHarness(t)
	connected(h)
	h.r.OnSessionStarted(testWS, &conversationv1.SessionStarted{
		Contract: conversationv1.SessionContract_SESSION_CONTRACT_VENDOR_ACTIVITY_LEVEL,
	})

	// Act
	ackedTurn(h, testTurnID)

	// Assert
	if got := waitReason(t, h); got != "thinking" {
		t.Fatalf("step = %q, want thinking", got)
	}
}

func TestTheSilenceOutranksTheUnansweredRequest(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)

	// Act
	h.clock.Advance(DefaultVendorSilence)

	// Assert
	if got := waitReason(t, h); got != "waiting/silent" {
		t.Fatalf("step = %q, want waiting/silent", got)
	}
}

func TestARunningToolCallOutranksTheUnansweredRequest(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)

	// Act
	h.r.OnActivity(testWS, mainAgent, itemFrame(t, "u-1", "read", "start"))

	// Assert
	if got := waitReason(t, h); got != "reading" {
		t.Fatalf("step = %q, want reading", got)
	}
}

func TestTheSubmittingStepStandsUntilTheShimTakesTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{ID: testTurnID, At: instant, Act: ActPrompt})

	// Assert
	if got := waitReason(t, h); got != "submitting" {
		t.Fatalf("step = %q, want submitting", got)
	}
}

func TestAWaitWithNoStateIsRecordedAndNotHeld(t *testing.T) {
	// Arrange
	h := newHarness(t)
	waitStatingSession(h)
	ackedTurn(h, testTurnID)
	h.r.OnSessionUpdate(testWS, responseWait(testTurnID, false))
	unset := &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ResponseWait{
		ResponseWait: &conversationv1.SessionResponseWait{Turn: &conversationv1.TurnId{Value: string(testTurnID)}}}}

	// Act
	h.r.OnSessionUpdate(testWS, unset)

	// Assert
	if got := waitReason(t, h); got != "thinking" {
		t.Fatalf("step = %q, want thinking: the unread statement must not replace the held one", got)
	}
	records := recordsOf(h.log.Records(), "daemon.footer.response_wait_unread")
	if len(records) != 1 || records[0].Level != "error" || records[0].Context["turn_id"] != string(testTurnID) {
		t.Fatalf("records = %+v, want one error naming the turn", records)
	}
}

func TestAMoveBetweenWaitReasonsIsToldToTheRoster(t *testing.T) {
	// Arrange
	var told int
	h := newHarness(t, WithStatusChanged(func(ids.WorkspaceID) { told++ }))
	waitStatingSession(h)
	ackedTurn(h, testTurnID)
	before := told

	// Act
	h.clock.Advance(DefaultVendorSilence)

	// Assert
	if told == before {
		t.Fatalf("the move from awaiting_response to silent was not told to the roster")
	}
}

func TestSubstatusKeyNamesAStepsOwnReading(t *testing.T) {
	tests := []struct {
		name   string
		status *frontendv1.FooterStatus
		want   string
	}{
		{name: "a step with a reading", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Waiting{Waiting: waitingStep(waitSilent, false)}}}}, want: "waiting/silent"},
		{name: "a step with no reading", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Thinking{Thinking: &frontendv1.FooterSubStatusWorkingThinking{}}}}}, want: "thinking"},
		{name: "a status with no step", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{}}}, want: "unset"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := substatusKey(tt.status)

			// Assert
			if got != tt.want {
				t.Fatalf("substatusKey = %q, want %q", got, tt.want)
			}
		})
	}
}
