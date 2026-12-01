package chessboardrpc

import (
	"testing"

	chessboardv1 "agentrepl/proto/chessboard/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
)

var testSession = Session{ID: "agent-a", GameID: "g-1"}

func TestBubbleOfTranslatesPreparingAndUnavailableOneToOne(t *testing.T) {
	// Arrange.
	preparing := &chessboardv1.BoardState{State: &chessboardv1.BoardState_Preparing{Preparing: &chessboardv1.BoardStatePreparing{StepText: "Building the chess widget…"}}}
	unavailable := &chessboardv1.BoardState{State: &chessboardv1.BoardState_Unavailable{Unavailable: &chessboardv1.BoardStateUnavailable{ReasonText: "no checkout"}}}

	// Act.
	gotPreparing := bubbleOf(testSession, preparing)
	gotUnavailable := bubbleOf(testSession, unavailable)

	// Assert.
	if gotPreparing.GetHeading().GetText() != "Chess board · CEE session agent-a" || gotPreparing.GetPreparing().GetStep().GetText() != "Building the chess widget…" {
		t.Fatalf("preparing bubble = %v, want the heading and the step", gotPreparing)
	}
	if gotUnavailable.GetUnavailable().GetReason().GetText() != "no checkout" {
		t.Fatalf("unavailable bubble = %v, want the reason", gotUnavailable)
	}
}

func TestBubbleOfTranslatesAReadyBoardWithItsBundleTokenAndStart(t *testing.T) {
	// Arrange.
	ready := &chessboardv1.BoardState{State: &chessboardv1.BoardState_Ready{Ready: &chessboardv1.BoardStateReady{
		CeeWebWidget: []byte{0x0a, 0x00}, WidgetStamp: "abc123", ScriptFileName: "w.js", StylesheetFileName: "w.css", RootGamePoint: 7,
	}}}

	// Act.
	got := bubbleOf(testSession, ready).GetReady()

	// Assert.
	if string(got.GetWidget().GetCeeWebWidget()) != string([]byte{0x0a, 0x00}) ||
		got.GetBundle().GetScriptUrl() != "/chess-widget/abc123/w.js" ||
		got.GetBundle().GetStylesheetUrl() != "/chess-widget/abc123/w.css" ||
		got.GetStartPosition().GetGamePoint() != 7 {
		t.Fatalf("ready = %v, want the widget, the stamped bundle URLs and the root", got)
	}
	if s, err := SessionFromToken(got.GetSquareToken()); err != nil || s != testSession {
		t.Fatalf("square token decodes to %v, %v; want the board's session", s, err)
	}
}

func TestBubbleOfDrawsAStateItDoesNotNameUnavailable(t *testing.T) {
	// Act.
	got := bubbleOf(testSession, &chessboardv1.BoardState{})

	// Assert.
	if got.GetUnavailable().GetReason().GetText() != "The chess board service sent a state this daemon cannot draw." {
		t.Fatalf("bubble = %v, want the unnamed-state line", got)
	}
}

func TestFailedRequestNamesTheSessionAndWhatTheCallSaid(t *testing.T) {
	// Act.
	view := FailedRequest(&conversationv1.AgentChessBoardSession{SessionId: "agent-a", GameId: "g-1"}, "invalid input")

	// Assert.
	if view.GetHeading().GetText() != "Chess board · CEE session agent-a" ||
		view.GetUnavailable().GetReason().GetText() != "The agent's board request failed: invalid input" {
		t.Fatalf("view = %v, want the session heading and the call's words", view)
	}
}

func TestFailedRequestWithNoSessionOrWordsStillSaysItFailed(t *testing.T) {
	// Act.
	view := FailedRequest(nil, "")

	// Assert.
	if view.GetHeading().GetText() != "Chess board" ||
		view.GetUnavailable().GetReason().GetText() != "The agent's board request failed." {
		t.Fatalf("view = %v, want the bare heading and the bare failure", view)
	}
}

var _ = frontendv1.FeedChessBoard{}
