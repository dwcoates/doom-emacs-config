package feed

import (
	"testing"

	"google.golang.org/protobuf/proto"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
)

// sendUserFileActivity wraps one file-delivery frame as unit-1's activity,
// stamped by a producer bound by the stands-alone contract.
func sendUserFileActivity(send *conversationv1.AgentSendUserFile) *conversationv1.AgentActivity {
	return bound(&conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: "unit-1"},
		Item:       &conversationv1.AgentActivity_SendUserFile{SendUserFile: send},
	})
}

// sendUserFileRequest is the request every frame below carries: two files and
// a caption.
func sendUserFileRequest() *conversationv1.AgentSendUserFileRequest {
	return &conversationv1.AgentSendUserFileRequest{
		Files:   []string{"/tmp/report.md", "/tmp/plot.png"},
		Caption: proto.String("The report and its plot"),
	}
}

// sendUserFileStart is the delivery announcing itself at 1000.
func sendUserFileStart() *conversationv1.AgentActivity {
	return sendUserFileActivity(&conversationv1.AgentSendUserFile{
		Result: &conversationv1.AgentSendUserFile_Start{Start: &conversationv1.AgentSendUserFileStart{
			Request:   sendUserFileRequest(),
			StartedAt: &conversationv1.AgentActivityStartedAt{AtMs: 1_000},
		}},
	})
}

// sendUserFileSuccess is the delivery returning at 2500, restating request as
// given and its start.
func sendUserFileSuccess(request *conversationv1.AgentSendUserFileRequest, returned *string) *conversationv1.AgentActivity {
	return sendUserFileActivity(&conversationv1.AgentSendUserFile{
		Result: &conversationv1.AgentSendUserFile_Success{Success: &conversationv1.AgentSendUserFileSuccess{
			Request:      request,
			ReturnedText: returned,
			SettledAt: &conversationv1.AgentActivitySettledAt{
				AtMs: 2_500, StartedAt: &conversationv1.AgentActivityStartedAt{AtMs: 1_000},
			},
		}},
	})
}

// sendUserFileFailure is the delivery failing at 2000 with the tool's account,
// restating request as given.
func sendUserFileFailure(request *conversationv1.AgentSendUserFileRequest) *conversationv1.AgentActivity {
	return sendUserFileActivity(&conversationv1.AgentSendUserFile{
		Result: &conversationv1.AgentSendUserFile_Failure{Failure: &conversationv1.AgentSendUserFileFailure{
			Request: request,
			Error: &conversationv1.AgentToolFailure{
				Content: &conversationv1.ToolResultContent{Blocks: []*conversationv1.ToolResultContentBlock{
					textResultBlock("Error: the file does not exist"),
				}},
				SettledAt: &conversationv1.AgentActivitySettledAt{
					AtMs: 2_000, StartedAt: &conversationv1.AgentActivityStartedAt{AtMs: 1_000},
				},
			},
		}},
	})
}

const sentFiles = "/tmp/report.md, /tmp/plot.png"

func TestAFileDeliveryDrawsTheOrdinaryToolCard(t *testing.T) {
	tests := []struct {
		name   string
		frames []*conversationv1.AgentActivity
		check  func(*testing.T, *frontendv1.FeedSimpleToolCall)
	}{
		{
			name:   "its start is a running card headed by the tool's name",
			frames: []*conversationv1.AgentActivity{sendUserFileStart()},
			check: func(t *testing.T, card *frontendv1.FeedSimpleToolCall) {
				if card.GetRunning() == nil || card.GetName().GetText() != "SendUserFile" {
					t.Fatalf("card = %+v, want a running SendUserFile card", card)
				}
			},
		},
		{
			name:   "its start draws the files as one path input line",
			frames: []*conversationv1.AgentActivity{sendUserFileStart()},
			check: func(t *testing.T, card *frontendv1.FeedSimpleToolCall) {
				if card.GetInput().GetText() != sentFiles || card.GetInput().GetPath() == nil {
					t.Fatalf("input = %+v, want the files as a path line", card.GetInput())
				}
			},
		},
		{
			name: "its success draws what the delivery returned as text",
			frames: []*conversationv1.AgentActivity{
				sendUserFileStart(), sendUserFileSuccess(sendUserFileRequest(), proto.String("2 files delivered to user.")),
			},
			check: func(t *testing.T, card *frontendv1.FeedSimpleToolCall) {
				returned := card.GetReturned()
				if returned.GetSucceeded() == nil || returned.GetText().GetText() != "2 files delivered to user." {
					t.Fatalf("returned = %+v, want succeeded with the vendor's sentence", returned)
				}
			},
		},
		{
			name:   "a success that returned no text draws no output",
			frames: []*conversationv1.AgentActivity{sendUserFileSuccess(sendUserFileRequest(), nil)},
			check: func(t *testing.T, card *frontendv1.FeedSimpleToolCall) {
				if card.GetReturned().GetNone() == nil {
					t.Fatalf("form = %T, want the none arm", card.GetReturned().GetForm())
				}
			},
		},
		{
			name:   "a replayed success alone draws the card from its restated request with its runtime",
			frames: []*conversationv1.AgentActivity{sendUserFileSuccess(sendUserFileRequest(), proto.String("2 files delivered to user."))},
			check: func(t *testing.T, card *frontendv1.FeedSimpleToolCall) {
				if card.GetInput().GetText() != sentFiles || card.GetClock().GetStopped() == nil {
					t.Fatalf("card = %+v, want the files line with a stopped clock", card)
				}
			},
		},
		{
			name:   "its failure draws the tool's account as failed with the restated files",
			frames: []*conversationv1.AgentActivity{sendUserFileFailure(sendUserFileRequest())},
			check: func(t *testing.T, card *frontendv1.FeedSimpleToolCall) {
				returned := card.GetReturned()
				if returned.GetFailed() == nil || returned.GetText().GetText() != "Error: the file does not exist" {
					t.Fatalf("returned = %+v, want failed with the tool's account", returned)
				}
				if card.GetInput().GetText() != sentFiles {
					t.Fatalf("input = %+v, want the restated files", card.GetInput())
				}
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			for _, frame := range tt.frames {
				h.send(frame)
			}

			// Assert.
			tt.check(t, h.card())
			if errs := h.anyErrors(); len(errs) != 0 {
				t.Fatalf("errors = %v, want none", errs)
			}
		})
	}
}

func TestAFileDeliverySettleThatRestatesNothing(t *testing.T) {
	tests := []struct {
		name  string
		frame func() *conversationv1.AgentActivity
	}{
		{name: "a bare success", frame: func() *conversationv1.AgentActivity { return sendUserFileSuccess(nil, nil) }},
		{name: "a bare failure", frame: func() *conversationv1.AgentActivity { return sendUserFileFailure(nil) }},
	}
	for _, tt := range tests {
		t.Run(tt.name+" with its start held is drawn from the start and logged as a defect", func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.send(sendUserFileStart())

			// Act.
			h.send(tt.frame())

			// Assert.
			if got := h.card().GetInput().GetText(); got != sentFiles {
				t.Fatalf("input = %q, want the held start's files", got)
			}
			if !h.hasRecordWith("error", "daemon.feed.settle_not_restated", "kind", "send_user_file") {
				t.Fatalf("records = %v, want an error naming the send_user_file settle", h.records())
			}
		})
		t.Run(tt.name+" with no start held draws nothing and is logged as undrawable", func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			h.send(tt.frame())

			// Assert.
			if rows := h.rows(rootFeed()); len(rows) != 0 {
				t.Fatalf("rows = %d, want none", len(rows))
			}
			if !h.hasRecord("error", "daemon.feed.activity_undrawable") {
				t.Fatalf("records = %v, want the undrawable settle logged as an error", h.records())
			}
		})
	}
}

func TestAFileDeliveryWithNoStateDrawsNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	h.send(sendUserFileActivity(&conversationv1.AgentSendUserFile{}))

	// Assert.
	if rows := h.rows(rootFeed()); len(rows) != 0 {
		t.Fatalf("rows = %d, want none", len(rows))
	}
}
