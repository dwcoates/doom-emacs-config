package feed

import (
	"strings"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
)

// sendUserFileToolName heads the card, as the vendor names the tool.
const sendUserFileToolName = "SendUserFile"

// sendUserFileInput is the card's input line: the files the call named, in its
// order, as one muted path line.
func sendUserFileInput(request *conversationv1.AgentSendUserFileRequest) string {
	return strings.Join(request.GetFiles(), ", ")
}

// drawSendUserFile draws the agent sending the user files as the ORDINARY tool
// card: the tool's name as the head, the files as the input line, and what the
// delivery returned as plain text.
//
// BOTH SETTLED ARMS RESTATE THE REQUEST, so a replay that serves the settle
// alone draws the whole card from it.
func (r *resolver) drawSendUserFile(s *wsState, at placement, act *conversationv1.AgentActivity, send *conversationv1.AgentSendUserFile) (*frontendv1.FeedRow, error) {
	unitID := act.GetActivityId().GetValue()
	u := s.unit(unitID)

	switch state := send.GetResult().(type) {
	case *conversationv1.AgentSendUserFile_Start:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSendUserFile_Start", dlog.Context{"function": "drawSendUserFile", "branch": "case *conversationv1.AgentSendUserFile_Start"})
		u.startHeld = true
		u.startedAtMs = state.Start.GetStartedAt().GetAtMs()
		u.input = sendUserFileInput(state.Start.GetRequest())
		u.inputForm = inputFormPath
		if u.denied {
			return r.toolRow(s, at, unitID, sendUserFileToolName, deniedOutcome()), nil
		}
		return r.toolRow(s, at, unitID, sendUserFileToolName, runningOutcome(u)), nil
	case *conversationv1.AgentSendUserFile_Success:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSendUserFile_Success", dlog.Context{"function": "drawSendUserFile", "branch": "case *conversationv1.AgentSendUserFile_Success"})
		input, err := r.restatedOrHeld(s, act, u, "send_user_file", sendUserFileInput(state.Success.GetRequest()), u.input)
		if err != nil {
			return nil, err
		}
		u.input = input
		u.inputForm = inputFormPath
		return r.toolRow(s, at, unitID, sendUserFileToolName,
			r.settledOutcome(s, act, u, "send_user_file", true, textForm(state.Success.GetReturnedText()),
				state.Success.GetSettledAt())), nil
	case *conversationv1.AgentSendUserFile_Failure:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSendUserFile_Failure", dlog.Context{"function": "drawSendUserFile", "branch": "case *conversationv1.AgentSendUserFile_Failure"})
		input, err := r.restatedOrHeld(s, act, u, "send_user_file", sendUserFileInput(state.Failure.GetRequest()), u.input)
		if err != nil {
			return nil, err
		}
		u.input = input
		u.inputForm = inputFormPath
		return r.toolRow(s, at, unitID, sendUserFileToolName,
			r.settledOutcome(s, act, u, "send_user_file", false, r.failureForm(s, state.Failure.GetError()),
				state.Failure.GetError().GetSettledAt())), nil
	}
	return nil, errNotARow
}
