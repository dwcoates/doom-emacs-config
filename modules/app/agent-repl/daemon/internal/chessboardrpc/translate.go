package chessboardrpc

import (
	conversationv1 "agentrepl/proto/conversation/v1"
	"fmt"

	chessboardv1 "agentrepl/proto/chessboard/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
)

// BundleRoute is where the daemon serves the widget bundle, on its own origin.
const BundleRoute = "/chess-widget/"

// headingFor composes a board's heading.
func headingFor(s Session) *frontendv1.FeedChessBoardHeading {
	return &frontendv1.FeedChessBoardHeading{Text: "Chess board · CEE session " + s.ID}
}

// bubbleOf translates a service board state into the feed's bubble for the
// session: one arm to one arm. A state this daemon's schema revision does not
// name (a service newer than the daemon) is drawn unavailable and says so,
// since the service and the daemon deploy apart.
func bubbleOf(s Session, state *chessboardv1.BoardState) *frontendv1.FeedChessBoard {
	out := &frontendv1.FeedChessBoard{Heading: headingFor(s)}
	switch arm := state.GetState().(type) {
	case *chessboardv1.BoardState_Preparing:
		out.State = &frontendv1.FeedChessBoard_Preparing{Preparing: &frontendv1.FeedChessBoardPreparing{
			Step: &frontendv1.FeedChessBoardPreparingStep{Text: arm.Preparing.GetStepText()},
		}}
	case *chessboardv1.BoardState_Unavailable:
		out.State = unavailableArm(arm.Unavailable.GetReasonText())
	case *chessboardv1.BoardState_Ready:
		ready := arm.Ready
		out.State = &frontendv1.FeedChessBoard_Ready{Ready: &frontendv1.FeedChessBoardReady{
			Widget: &frontendv1.FeedChessBoardWidget{CeeWebWidget: ready.GetCeeWebWidget()},
			Bundle: &frontendv1.FeedChessBoardBundle{
				ScriptUrl:     bundleURL(ready.GetWidgetStamp(), ready.GetScriptFileName()),
				StylesheetUrl: bundleURL(ready.GetWidgetStamp(), ready.GetStylesheetFileName()),
			},
			SquareToken:   s.Token(),
			StartPosition: &frontendv1.FeedChessBoardStartPosition{GamePoint: ready.GetRootGamePoint()},
		}}
	default:
		out.State = unavailableArm("The chess board service sent a state this daemon cannot draw.")
	}
	return out
}

// bundleURL is the URL a widget bundle file is served at.
func bundleURL(stamp, name string) string { return BundleRoute + stamp + "/" + name }

// unavailableArm composes the feed's unavailable arm.
func unavailableArm(reason string) *frontendv1.FeedChessBoard_Unavailable {
	return &frontendv1.FeedChessBoard_Unavailable{Unavailable: &frontendv1.FeedChessBoardUnavailable{
		Reason: &frontendv1.FeedChessBoardUnavailableReason{Text: reason},
	}}
}

// unavailableState is the service-shaped unavailable state the daemon itself
// records for a board whose service it cannot reach.
func unavailableState(reason string) *chessboardv1.BoardState {
	return &chessboardv1.BoardState{State: &chessboardv1.BoardState_Unavailable{Unavailable: &chessboardv1.BoardStateUnavailable{ReasonText: reason}}}
}

// preparingState is the state a board shows before the service has answered.
func preparingState(step string) *chessboardv1.BoardState {
	return &chessboardv1.BoardState{State: &chessboardv1.BoardState_Preparing{Preparing: &chessboardv1.BoardStatePreparing{StepText: step}}}
}

// unreachableReason is what a board says while the service cannot be reached.
func unreachableReason(cause error) string {
	return fmt.Sprintf("The chess board service is unreachable: %v", cause)
}

// firstStep is the step a board shows before the service has answered its
// first ask.
const firstStep = "Getting the chess widget ready…"

// FailedRequest answers the bubble for an agent's board call that failed:
// unavailable, saying what the call said. named may name no session.
func FailedRequest(named *conversationv1.AgentChessBoardSession, said string) *frontendv1.FeedChessBoard {
	heading := "Chess board"
	if s, ok := SessionOf(named); ok {
		heading = headingFor(s).GetText()
	}
	reason := "The agent's board request failed."
	if said != "" {
		reason = "The agent's board request failed: " + said
	}
	return &frontendv1.FeedChessBoard{Heading: &frontendv1.FeedChessBoardHeading{Text: heading}, State: unavailableArm(reason)}
}
