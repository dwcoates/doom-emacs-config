package server

import (
	"context"
	"strings"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/prompthandler"
)

// updateRequest is a submission asking for the update delivery with TEXT.
func updateRequest(text string) *agentreplv1.SubmitPromptRequest {
	req := submitRequest()
	req.Said = said(text)
	delivery := agentreplv1.SubmitPromptDelivery_SUBMIT_PROMPT_DELIVERY_UPDATE_RESPONSE
	req.Delivery = &delivery
	return req
}

// withUpdatable seeds row-1 as a revisable response whose labels 1 and 1.1
// target it, and whose branches draw as the words WORDS.
func withUpdatable(h *harness, words string) {
	withRevisable(h)
	h.Feed.targets = map[string]string{"1": "row-1", "1.1": "row-1"}
	h.Feed.branches = map[string]string{"row-1": words}
}

func TestAnUpdatePromptRevisesTheResponseItsEntriesAnswer(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	withUpdatable(h, "1 🔧 One\n└── 1.1 a")

	// Act.
	resp, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(updateRequest("1.1 - say more")))

	// Assert.
	if err != nil {
		t.Fatalf("SubmitPrompt: %v", err)
	}
	if got := resp.Msg.GetSuccess().GetResponseRevising().GetRow().GetValue(); got != "row-1" {
		t.Fatalf("SubmitPrompt answered %v, want response_revising naming row-1", resp.Msg)
	}
	asks := h.Revisions.asks
	if len(asks) != 1 || asks[0].Row.GetValue() != "row-1" || asks[0].Words != "1 🔧 One\n└── 1.1 a" || promptText(asks[0].Said) != "1.1 - say more" {
		t.Fatalf("revisions asked = %+v, want row-1's branches asked about with the prompt", asks)
	}
	if h.Prompts.submits != 0 {
		t.Fatalf("the prompt handler took %d submissions, want no turn", h.Prompts.submits)
	}
}

func TestAnUpdatePromptTakesAStandingHighlight(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	withUpdatable(h, "1 🔧 One")
	highlight(t, h, "row-1", "entropy")

	// Act.
	if _, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(updateRequest("1 - more"))); err != nil {
		t.Fatalf("SubmitPrompt: %v", err)
	}
	h.Prompts.outcome = prompthandler.Outcome{Turn: "turn-2"}
	next, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(submitRequest()))

	// Assert.
	if err != nil || next.Msg.GetSuccess().GetTurn().GetTurn().GetValue() != "turn-2" {
		t.Fatalf("the next prompt answered %v (%v), want an ordinary turn: the highlight should be taken", next.Msg, err)
	}
	if got := h.Revisions.asks; len(got) != 1 || got[0].Words != "1 🔧 One" {
		t.Fatalf("revisions asked = %+v, want one ask about the entries' branches, not the highlight", got)
	}
}

func TestAnUpdatePromptIsRefusedWhenItCannotNameOneResponse(t *testing.T) {
	cases := []struct {
		name    string
		text    string
		arrange func(h *harness)
		want    string
	}{
		{"no entry", "just words", func(h *harness) { withUpdatable(h, "w") }, "no entry"},
		{"an entry answering no response", "9.9 - what", func(h *harness) { withUpdatable(h, "w") }, "answers no branch"},
		{"entries of two responses", "1 - a\n\n1.1 - b", func(h *harness) {
			withUpdatable(h, "w")
			h.Feed.targets["1.1"] = "row-2"
		}, "more than one response"},
		{"a response that lost the branches", "1 - a", func(h *harness) {
			withUpdatable(h, "w")
			h.Feed.branches = nil
		}, "no longer holds"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			tc.arrange(h)

			// Act.
			resp, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(updateRequest(tc.text)))

			// Assert.
			got := resp.Msg.GetError().GetUpdateResponseRefused().GetDetail()
			if err != nil || !strings.Contains(got, tc.want) {
				t.Fatalf("SubmitPrompt = %v (%v), want update_response_refused mentioning %q", resp.Msg, err, tc.want)
			}
			if len(h.Revisions.asks) != 0 || h.Prompts.submits != 0 {
				t.Fatalf("a refused update revised %v or sent %d turns", h.Revisions.asks, h.Prompts.submits)
			}
		})
	}
}

func TestAnUpdatePromptIsRefusedWhileAPromptIsSelected(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	withUpdatable(h, "w")
	h.Feed.promptRows = map[string]bool{"p1": true}
	h.selectResponse(t, "p1")

	// Act.
	resp, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(updateRequest("1 - a")))

	// Assert.
	if got := resp.Msg.GetError().GetUpdateResponseRefused().GetDetail(); err != nil || !strings.Contains(got, "a prompt is selected") {
		t.Fatalf("SubmitPrompt = %v (%v), want a refusal because a prompt is selected", resp.Msg, err)
	}
}

func TestAnUpdatePromptSentByAnAgentOrToAFeedIsInvalid(t *testing.T) {
	cases := []struct {
		name  string
		shape func(req *agentreplv1.SubmitPromptRequest)
	}{
		{"agent sent", func(req *agentreplv1.SubmitPromptRequest) { req.SentBy = ref() }},
		{"a subagent feed", func(req *agentreplv1.SubmitPromptRequest) { req.Feed = feedIDFor(testWorkspaceID) }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			withUpdatable(h, "w")
			req := updateRequest("1 - a")
			tc.shape(req)

			// Act.
			_, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(req))

			// Assert.
			if connectCode(t, err) != connect.CodeInvalidArgument {
				t.Fatalf("SubmitPrompt = %v, want InvalidArgument", err)
			}
		})
	}
}
