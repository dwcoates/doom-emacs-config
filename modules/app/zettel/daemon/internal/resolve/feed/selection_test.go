package feed

import (
	"slices"
	"testing"
	"zettel/daemon/internal/prose"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
)

// completedWith is the success terminal that names its answering response unit —
// the frame that draws the green final-answer border on that row.
func completedWith(unit string) *conversationv1.AgentSuccess {
	return &conversationv1.AgentSuccess{
		Outcome: &conversationv1.AgentSuccess_Completed{Completed: &conversationv1.AgentCompleted{
			Answer: &conversationv1.AgentActivityId{Value: unit},
		}},
	}
}

// concludeAnswer draws one settled response and concludes its turn on it, so
// the row becomes a selectable final response.
func (h *harness) concludeAnswer(turn, unit, markdown string) {
	h.t.Helper()
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame(unit, &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: markdown},
		}, nil), nil, nil)
	id := ids.TurnID(turn)
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &id, completedWith(unit), nil, nil)
}

// TestFinalResponsesAreOrderedOldestFirst pins that concluded answers accrue in
// conclusion order, which is root-feed order, so the last element is the most
// recent.
func TestFinalResponsesAreOrderedOldestFirst(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	h.concludeAnswer("turn-1", "unit-1", "first answer")
	h.concludeAnswer("turn-2", "unit-2", "second answer")

	// Assert.
	got := h.resolver.FinalResponses(testWorkspace)
	if len(got) != 2 {
		t.Fatalf("final responses = %d, want 2", len(got))
	}
	first := got[0].GetValue()
	last := got[1].GetValue()
	if md, ok := selectableTextOf(h, testWorkspace, got[0]); !ok || md != "first answer" {
		t.Fatalf("markdown[%s] = (%q, %v), want (\"first answer\", true)", first, md, ok)
	}
	if md, ok := selectableTextOf(h, testWorkspace, got[1]); !ok || md != "second answer" {
		t.Fatalf("markdown[%s] = (%q, %v), want (\"second answer\", true)", last, md, ok)
	}
}

// TestFinalResponsesAreDedupedAcrossReplayedTerminals pins that a terminal
// replayed across planes appends its answer ONCE.
func TestFinalResponsesAreDedupedAcrossReplayedTerminals(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.concludeAnswer("turn-1", "unit-1", "the answer")

	// Act: the same terminal arrives again (the file plane after the stream).
	id := ids.TurnID("turn-1")
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &id, completedWith("unit-1"), nil, nil)

	// Assert.
	if got := h.resolver.FinalResponses(testWorkspace); len(got) != 1 {
		t.Fatalf("final responses = %d, want 1 after a replayed terminal", len(got))
	}
}

// TestFinalResponsesEmptyForAWorkspaceWithNoConclusions pins that a workspace
// with no concluded answers answers an empty set, never an error.
func TestFinalResponsesEmptyForAWorkspaceWithNoConclusions(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	got := h.resolver.FinalResponses(testWorkspace)

	// Assert.
	if len(got) != 0 {
		t.Fatalf("final responses = %d, want none", len(got))
	}
}

// TestSelectableMarkdownMissesAnUnselectableFeedid pins that a feedid naming no
// final-response row answers not-selectable, which is the submit path's cue to
// refuse rather than deliver an empty prefix.
func TestSelectableMarkdownMissesAnUnselectableFeedid(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.concludeAnswer("turn-1", "unit-1", "the answer")

	// Act.
	_, ok := selectableTextOf(h, testWorkspace, &frontendv1.FeedId{Value: "not-a-final"})

	// Assert.
	if ok {
		t.Fatalf("SelectableMarkdown reported selectable for a feedid that names no final response")
	}
}

// TestConcludingATurnStampsItsAnswerRowFinal pins the LIVE green: when a turn
// concludes on an answering response, that response ROW carries
// final_answer=true, so the client draws the green border from the row's data
// rather than from a live turn-ended event. The response is drawn before the
// terminal names it, so this proves the terminal re-stamps the already-drawn
// row.
func TestConcludingATurnStampsItsAnswerRowFinal(t *testing.T) {
	// Arrange, Act.
	h := newHarness(t)
	h.concludeAnswer("turn-1", "unit-1", "the answer")

	// Assert.
	rows := h.responseRows()
	if len(rows) != 1 {
		t.Fatalf("response rows = %d, want 1", len(rows))
	}
	if !rows[0].GetActivity().GetResponse().GetFinalAnswer() {
		t.Fatal("the concluded answer row was not stamped final_answer=true")
	}
}

// TestABackgroundedConclusionStampsNoAnswerRow pins that a turn concluding with
// NO answering response (backgrounded) leaves every response row unstamped —
// the flag names exactly the row the conclusion pointed at.
func TestABackgroundedConclusionStampsNoAnswerRow(t *testing.T) {
	// Arrange: an ordinary response, then a conclusion that names no answer.
	h := newHarness(t)
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "some prose"},
		}, nil), nil, nil)
	id := ids.TurnID("turn-1")

	// Act: conclude with backgrounded (no answer unit).
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &id, &conversationv1.AgentSuccess{
		Outcome: &conversationv1.AgentSuccess_Backgrounded{Backgrounded: &conversationv1.AgentBackgrounded{}},
	}, nil, nil)

	// Assert.
	rows := h.responseRows()
	if len(rows) != 1 {
		t.Fatalf("response rows = %d, want 1", len(rows))
	}
	if rows[0].GetActivity().GetResponse().GetFinalAnswer() {
		t.Fatal("a response was stamped final_answer with no conclusion naming it")
	}
}

// selectableTextOf answers SelectableText's markdown and ok, the pair most
// assertions compare.
func selectableTextOf(h *harness, ws ids.WorkspaceID, id *frontendv1.FeedId) (string, bool) {
	h.t.Helper()
	text, ok := h.resolver.SelectableText(ws, id)
	return text.Markdown, ok
}

// TestSelectableTextSaysWhetherTheRowIsAPrompt pins the speaker a reply quotes.
func TestSelectableTextSaysWhetherTheRowIsAPrompt(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "what is the capital?")
	h.concludeAnswer("turn-1", "unit-1", "Paris")

	// Act.
	prompt, _ := h.resolver.SelectableText(testWorkspace, &frontendv1.FeedId{Value: h.promptRowID("turn-1")})
	answer, _ := h.resolver.SelectableText(testWorkspace, &frontendv1.FeedId{Value: h.responseRowID("unit-1")})

	// Assert.
	if !prompt.Prompt || answer.Prompt {
		t.Fatalf("prompt.Prompt = %v, answer.Prompt = %v; want true, false", prompt.Prompt, answer.Prompt)
	}
}

// promptRowWith is a user-prompt row carrying TEXTS as text blocks.
func promptRowWith(texts ...string) *frontendv1.FeedRow {
	blocks := make([]*frontendv1.FeedUserPromptBlock, 0, len(texts))
	for _, text := range texts {
		blocks = append(blocks, &frontendv1.FeedUserPromptBlock{
			Block: &frontendv1.FeedUserPromptBlock_Text{Text: &frontendv1.FeedTextBlock{Prose: prose.ParseForTest(text)}},
		})
	}
	return &frontendv1.FeedRow{Row: &frontendv1.FeedRow_UserPrompt{UserPrompt: &frontendv1.FeedUserPrompt{
		Result: &frontendv1.FeedUserPrompt_Success{Success: &frontendv1.FeedUserPromptSuccess{
			Body: &frontendv1.FeedUserPromptBody{Blocks: blocks},
		}},
	}}}
}

// agentPromptRowWith is an agent-prompt row carrying TEXTS as text blocks.
func agentPromptRowWith(texts ...string) *frontendv1.FeedRow {
	blocks := make([]*frontendv1.FeedAgentPromptBlock, 0, len(texts))
	for _, text := range texts {
		blocks = append(blocks, &frontendv1.FeedAgentPromptBlock{
			Block: &frontendv1.FeedAgentPromptBlock_Text{Text: &frontendv1.FeedTextBlock{Prose: prose.ParseForTest(text)}},
		})
	}
	return &frontendv1.FeedRow{Row: &frontendv1.FeedRow_AgentPrompt{AgentPrompt: &frontendv1.FeedAgentPrompt{
		Body: &frontendv1.FeedAgentPromptBody{Blocks: blocks},
	}}}
}

// responseRowWith is a response row in RESPONSE's state.
func responseRowWith(response *frontendv1.FeedResponse) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{
		Unit: &frontendv1.FeedTurnActivity_Response{Response: response},
	}}}
}

// settled is a response's success arm carrying MARKDOWN.
func settled(markdown string) *frontendv1.FeedResponse_Success {
	return &frontendv1.FeedResponse_Success{Success: &frontendv1.FeedResponseSuccess{
		Prose: &frontendv1.FeedResponseProse{Prose: prose.ParseForTest(markdown)},
	}}
}

// TestSelectableMarkdownIsTheOneRule pins which rows can be selected and what
// each says: prompts and landed, non-notice response bubbles that are neither
// thinking nor interim, nothing else.
func TestSelectableMarkdownIsTheOneRule(t *testing.T) {
	tests := []struct {
		name       string
		row        *frontendv1.FeedRow
		wantOK     bool
		wantMarkup string
	}{
		{name: "a user prompt joins its text blocks", row: promptRowWith("first", "second"), wantOK: true, wantMarkup: "first\n\nsecond"},
		{name: "an agent prompt joins its text blocks", row: agentPromptRowWith("go look"), wantOK: true, wantMarkup: "go look"},
		{name: "an image-only prompt is selectable with no text", row: promptRowWith(), wantOK: true, wantMarkup: ""},
		{name: "a final response", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("the answer"), FinalAnswer: true}), wantOK: true, wantMarkup: "the answer"},
		{name: "a settled response that is its turn's latest row", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("meanwhile")}), wantOK: true, wantMarkup: "meanwhile"},
		{name: "an interim response is never selectable", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("meanwhile"), Interim: true}), wantOK: false},
		{name: "a final response flagged interim stays selectable", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("the answer"), Interim: true, FinalAnswer: true}), wantOK: true, wantMarkup: "the answer"},
		{name: "a thinking response is never selectable", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("pondering"), Thinking: true}), wantOK: false},
		{name: "a response still arriving", row: responseRowWith(&frontendv1.FeedResponse{Result: &frontendv1.FeedResponse_Update{Update: &frontendv1.FeedResponseUpdate{
			Prose: &frontendv1.FeedResponseProse{Prose: prose.ParseForTest("partial")},
		}}}), wantOK: false},
		{name: "a broken response", row: responseRowWith(&frontendv1.FeedResponse{Result: &frontendv1.FeedResponse_Error{Error: &frontendv1.FeedResponseError{
			Prose: &frontendv1.FeedResponseProse{Prose: prose.ParseForTest("cut")},
		}}}), wantOK: false},
		{name: "a vendor notice", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("interrupted"), Notice: &frontendv1.FeedResponseNotice{}}), wantOK: false},
		{name: "a tool call", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{
			Unit: &frontendv1.FeedTurnActivity_SimpleToolCall{SimpleToolCall: &frontendv1.FeedSimpleToolCall{}},
		}}}, wantOK: false},
		{name: "a separation divider", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Separation{Separation: &frontendv1.FeedSessionSeparation{}}}, wantOK: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got, ok := selectableMarkdown(tc.row)

			// Assert.
			if ok != tc.wantOK || got != tc.wantMarkup {
				t.Fatalf("selectableMarkdown = (%q, %v), want (%q, %v)", got, ok, tc.wantMarkup, tc.wantOK)
			}
		})
	}
}

// TestBubbleMarkdownAdmitsEveryLandedBubble pins the text rule a quote reads:
// every landed bubble, a thinking one included, and nothing still arriving.
func TestBubbleMarkdownAdmitsEveryLandedBubble(t *testing.T) {
	tests := []struct {
		name       string
		row        *frontendv1.FeedRow
		wantOK     bool
		wantMarkup string
	}{
		{name: "a prompt", row: promptRowWith("hi"), wantOK: true, wantMarkup: "hi"},
		{name: "a final response", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("the answer"), FinalAnswer: true}), wantOK: true, wantMarkup: "the answer"},
		{name: "a thinking response", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("pondering"), Thinking: true}), wantOK: true, wantMarkup: "pondering"},
		{name: "an interim response", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("meanwhile"), Interim: true}), wantOK: true, wantMarkup: "meanwhile"},
		{name: "a thinking response still arriving", row: responseRowWith(&frontendv1.FeedResponse{Thinking: true, Result: &frontendv1.FeedResponse_Update{Update: &frontendv1.FeedResponseUpdate{
			Prose: &frontendv1.FeedResponseProse{Prose: prose.ParseForTest("partial")},
		}}}), wantOK: false},
		{name: "a vendor notice", row: responseRowWith(&frontendv1.FeedResponse{Result: settled("interrupted"), Notice: &frontendv1.FeedResponseNotice{}}), wantOK: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got, ok := bubbleMarkdown(tc.row)

			// Assert.
			if ok != tc.wantOK || got != tc.wantMarkup {
				t.Fatalf("bubbleMarkdown = (%q, %v), want (%q, %v)", got, ok, tc.wantMarkup, tc.wantOK)
			}
		})
	}
}

// settledThinking draws a settled thinking bubble on the root feed under
// UNIT, reading TEXT.
func (h *harness) settledThinking(unit, text string) {
	h.t.Helper()
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		thinkingResultFrame(unit, &conversationv1.AgentThinkingSuccess{
			Reasoning: &conversationv1.AgentThinkingSuccess_Text{
				Text: &conversationv1.AgentThinkingText{Text: text},
			},
		}), nil, nil)
}

// TestASettledThinkingBubbleIsPublishedUnselectable pins the stamp on the real
// publication path: a thinking bubble is never offered for selection.
func TestASettledThinkingBubbleIsPublishedUnselectable(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")

	// Act.
	h.settledThinking("unit-t", "the whole reasoning")

	// Assert.
	if h.activityRow("unit-t").GetSelectable() != nil {
		t.Fatalf("a settled thinking bubble was published selectable")
	}
}

// TestSelectableTextMissesAThinkingBubble pins that the selection and the
// reply path refuse a thinking bubble.
func TestSelectableTextMissesAThinkingBubble(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.settledThinking("unit-t", "the whole reasoning")

	// Act.
	_, ok := selectableTextOf(h, testWorkspace, &frontendv1.FeedId{Value: h.responseRowID("unit-t")})

	// Assert.
	if ok {
		t.Fatalf("SelectableText answered a thinking bubble")
	}
}

// TestBubbleTextReadsAThinkingBubble pins that a quote of a thinking bubble
// reads its text, though the bubble cannot be selected.
func TestBubbleTextReadsAThinkingBubble(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.settledThinking("unit-t", "the whole reasoning")

	// Act.
	text, ok := h.resolver.BubbleText(testWorkspace, &frontendv1.FeedId{Value: h.responseRowID("unit-t")})

	// Assert.
	if !ok || text.Markdown != "the whole reasoning" || text.Prompt {
		t.Fatalf("BubbleText = (%+v, %v), want the reasoning as a response", text, ok)
	}
}

// TestAResponseProvedInterimIsRepublishedUnselectable pins the stamp on the
// real publication path: a response selectable as its turn's latest row loses
// the stamp on the republication that proves it interim.
func TestAResponseProvedInterimIsRepublishedUnselectable(t *testing.T) {
	tests := []struct {
		name  string
		after func(h *harness)
		want  bool
	}{
		{name: "the turn's latest response is selectable", after: func(h *harness) {}, want: true},
		{name: "a later tool call takes the stamp off", after: func(h *harness) { h.send(settledRead("read-1")) }, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.deliverPrompt("turn-1", "do the thing")
			h.send(responseSuccessActivity("prose-1", "a note"))

			// Act.
			tt.after(h)

			// Assert.
			if got := h.activityRow("prose-1").GetSelectable() != nil; got != tt.want {
				t.Fatalf("selectable = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestBubbleTextReadsAnInterimResponse pins that a quote of an interim
// response (a selection held from before it was proved interim) reads its
// text, though the response can no longer be selected.
func TestBubbleTextReadsAnInterimResponse(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.send(responseSuccessActivity("prose-1", "a note"))
	h.send(settledRead("read-1"))

	// Act.
	text, ok := h.resolver.BubbleText(testWorkspace, &frontendv1.FeedId{Value: h.responseRowID("prose-1")})

	// Assert.
	if !ok || text.Markdown != "a note" || text.Prompt {
		t.Fatalf("BubbleText = (%+v, %v), want the note as a response", text, ok)
	}
}

// TestBubbleTextReportsWhetherARowPredatesTheNewestCompaction pins
// RowText.BeforeCompaction: true for a bubble above the newest compaction
// divider, false for one below it, and false while no compaction stands.
func TestBubbleTextReportsWhetherARowPredatesTheNewestCompaction(t *testing.T) {
	tests := []struct {
		name  string
		setup func(h *harness)
		want  map[string]bool
	}{
		{
			name:  "no compaction stands",
			setup: func(h *harness) {},
			want:  map[string]bool{"prose-before": false},
		},
		{
			name: "a bubble above the compaction predates it and one below does not",
			setup: func(h *harness) {
				h.cutAt("entry-1", compactedCut("summary"))
				h.deliverPrompt("turn-2", "next")
				h.send(responseSuccessActivity("prose-after", "after"))
			},
			want: map[string]bool{"prose-before": true, "prose-after": false},
		},
		{
			name: "a second compaction moves the bound past the first one's later bubble",
			setup: func(h *harness) {
				h.cutAt("entry-1", compactedCut("summary"))
				h.deliverPrompt("turn-2", "next")
				h.send(responseSuccessActivity("prose-after", "after"))
				h.cutAt("entry-2", compactedCut("summary two"))
			},
			want: map[string]bool{"prose-before": true, "prose-after": true},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.deliverPrompt("turn-1", "do the thing")
			h.send(responseSuccessActivity("prose-before", "before"))
			tt.setup(h)

			// Act / Assert.
			for unit, want := range tt.want {
				text, ok := h.resolver.BubbleText(testWorkspace, &frontendv1.FeedId{Value: h.responseRowID(unit)})
				if !ok || text.BeforeCompaction != want {
					t.Fatalf("BubbleText(%s) = (%+v, %v), want BeforeCompaction %v", unit, text, ok, want)
				}
			}
		})
	}
}

// TestBubbleTextIgnoresAClearWhenReportingCompaction pins that only a
// compaction divider bounds BeforeCompaction, never a clear.
func TestBubbleTextIgnoresAClearWhenReportingCompaction(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.send(responseSuccessActivity("prose-1", "before"))
	h.cutAt("entry-1", &conversationv1.ContextCut{Cut: &conversationv1.ContextCut_Cleared{Cleared: &conversationv1.ContextCleared{}}})

	// Act.
	text, ok := h.resolver.BubbleText(testWorkspace, &frontendv1.FeedId{Value: h.responseRowID("prose-1")})

	// Assert.
	if !ok || text.BeforeCompaction {
		t.Fatalf("BubbleText = (%+v, %v), want BeforeCompaction false after only a clear", text, ok)
	}
}

// TestBubbleTextMissesAnUnknownRow pins the miss a quote falls back on.
func TestBubbleTextMissesAnUnknownRow(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, ok := h.resolver.BubbleText(testWorkspace, &frontendv1.FeedId{Value: "row-unknown"})

	// Assert.
	if ok {
		t.Fatalf("BubbleText answered a row that does not exist")
	}
}

// TestStampSelectableMarksOnlyRootRows pins that the stamp follows the one
// rule on the root feed and is cleared everywhere else.
func TestStampSelectableMarksOnlyRootRows(t *testing.T) {
	tests := []struct {
		name string
		feed feedid.Feed
		row  *frontendv1.FeedRow
		want bool
	}{
		{name: "a root prompt is stamped", feed: rootFeed(), row: promptRowWith("hi"), want: true},
		{name: "a sub-feed prompt is not", feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "sub"}}, row: promptRowWith("hi"), want: false},
		{name: "a root streaming response is not", feed: rootFeed(), row: responseRowWith(&frontendv1.FeedResponse{
			Result: &frontendv1.FeedResponse_Update{Update: &frontendv1.FeedResponseUpdate{}},
		}), want: false},
		{name: "a stale stamp on an unselectable row is cleared", feed: rootFeed(), row: func() *frontendv1.FeedRow {
			row := responseRowWith(&frontendv1.FeedResponse{Result: &frontendv1.FeedResponse_Error{Error: &frontendv1.FeedResponseError{}}})
			row.Selectable = &frontendv1.FeedRowSelectable{}
			return row
		}(), want: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			stampSelectable(tc.feed, tc.row)

			// Assert.
			if got := tc.row.GetSelectable() != nil; got != tc.want {
				t.Fatalf("selectable = %v, want %v", got, tc.want)
			}
		})
	}
}

// TestAPromptRowIsPublishedSelectable pins the stamp on the real publication
// path: a delivered prompt's root row carries FeedRow.selectable.
func TestAPromptRowIsPublishedSelectable(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	h.deliverPrompt("turn-1", "what is the capital?")

	// Assert.
	if h.promptRow("turn-1").GetSelectable() == nil {
		t.Fatalf("the prompt row was published without selectable")
	}
}

// TestAResponseBecomesSelectableWhenItSettles pins that a streaming bubble is
// not selectable and gains the stamp on the publication that settles it.
func TestAResponseBecomesSelectableWhenItSettles(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "partial"}, nil), nil, nil)
	streaming := h.activityRow("unit-1")
	if streaming.GetSelectable() != nil {
		t.Fatalf("a streaming response was published selectable")
	}

	// Act.
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "partial and done"},
		}, nil), nil, nil)

	// Assert.
	if h.activityRow("unit-1").GetSelectable() == nil {
		t.Fatalf("the settled response was published without selectable")
	}
}

// TestSelectableMarkdownReadsAPromptRow pins the lookup the selection and the
// reply path share, for a kind that is not a final response.
func TestSelectableMarkdownReadsAPromptRow(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "what is the capital?")

	// Act.
	md, ok := selectableTextOf(h, testWorkspace, &frontendv1.FeedId{Value: h.promptRowID("turn-1")})

	// Assert.
	if !ok || md != "what is the capital?" {
		t.Fatalf("SelectableMarkdown = (%q, %v), want the prompt's text", md, ok)
	}
}

// TestSelectableMarkdownMissesAStreamingResponse pins that a row the resolver
// published unselectable reads as not selectable.
func TestSelectableMarkdownMissesAStreamingResponse(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "partial"}, nil), nil, nil)

	// Act.
	_, ok := selectableTextOf(h, testWorkspace, &frontendv1.FeedId{Value: h.responseRowID("unit-1")})

	// Assert.
	if ok {
		t.Fatalf("a streaming response read as selectable")
	}
}

// TestTurnBoundaries pins the composer's turn-boundary walk: rollback prompts
// and final responses as one sequence in drawn root-feed order, each with its
// kind.
func TestTurnBoundaries(t *testing.T) {
	tests := []struct {
		name string
		draw func(h *harness)
		want func(h *harness) []TurnBoundary
	}{
		{
			name: "a workspace with no rows has no boundaries",
			draw: func(*harness) {},
			want: func(*harness) []TurnBoundary { return nil },
		},
		{
			name: "prompts and final responses interleave in feed order",
			draw: func(h *harness) {
				h.deliverPromptAt("t1", "question t1", 1_000)
				// The answers state no place, so each is keyed at the moment
				// the daemon draws it (order.go), within its own turn.
				h.nowMs = 1_050
				h.concludeAnswer("t1", "u-t1", "answer t1")
				h.deliverPromptAt("t2", "question t2", 1_100)
				h.nowMs = 1_150
				h.concludeAnswer("t2", "u-t2", "answer t2")
			},
			want: func(h *harness) []TurnBoundary {
				finals := h.resolver.FinalResponses(testWorkspace)
				return []TurnBoundary{
					{Row: promptRowID("t1"), Kind: TurnBoundaryPrompt},
					{Row: finals[0], Kind: TurnBoundaryResponse},
					{Row: promptRowID("t2"), Kind: TurnBoundaryPrompt},
					{Row: finals[1], Kind: TurnBoundaryResponse},
				}
			},
		},
		{
			name: "a turn with no final response yet contributes only its prompt",
			draw: func(h *harness) {
				h.deliverPromptAt("t1", "question t1", 1_000)
				// The answers state no place, so each is keyed at the moment
				// the daemon draws it (order.go), within its own turn.
				h.nowMs = 1_050
				h.concludeAnswer("t1", "u-t1", "answer t1")
				h.deliverPromptAt("t2", "question t2", 1_100)
			},
			want: func(h *harness) []TurnBoundary {
				finals := h.resolver.FinalResponses(testWorkspace)
				return []TurnBoundary{
					{Row: promptRowID("t1"), Kind: TurnBoundaryPrompt},
					{Row: finals[0], Kind: TurnBoundaryResponse},
					{Row: promptRowID("t2"), Kind: TurnBoundaryPrompt},
				}
			},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			tc.draw(h)
			want := tc.want(h)

			// Act.
			got := h.resolver.TurnBoundaries(testWorkspace)

			// Assert.
			if len(got) != len(want) {
				t.Fatalf("TurnBoundaries() = %v, want %v", got, want)
			}
			for i := range want {
				if got[i].Row.GetValue() != want[i].Row.GetValue() || got[i].Kind != want[i].Kind {
					t.Fatalf("TurnBoundaries()[%d] = (%s, %v), want (%s, %v)",
						i, got[i].Row.GetValue(), got[i].Kind, want[i].Row.GetValue(), want[i].Kind)
				}
			}
		})
	}
}

// TestTurnBoundariesForAnUnknownWorkspaceAreEmpty pins that a workspace the
// resolver never saw answers no boundaries, never an error.
func TestTurnBoundariesForAnUnknownWorkspaceAreEmpty(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	got := h.resolver.TurnBoundaries(ids.WorkspaceID("never-seen"))

	// Assert.
	if len(got) != 0 {
		t.Fatalf("TurnBoundaries() = %v, want none", got)
	}
}

// TestConcludingATurnTellsItsAnswerSettled pins Deps.AnswerSettled: a
// concluded answer is told with its settled markdown and settle instant, and
// only off the resolver's lock (Deps.Go), so the receiver may take its own.
func TestConcludingATurnTellsItsAnswerSettled(t *testing.T) {
	tests := []struct {
		name string
		run  bool
		want []settledAnswer
	}{
		{name: "nothing is told on the resolver's lock", run: false},
		{name: "the answer is told off the lock", run: true, want: []settledAnswer{
			{ws: testWorkspace, markdown: "run /merge-queue", settledAtMs: 1_700_000_000_000},
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			h.concludeAnswer("turn-1", "unit-1", "run /merge-queue")
			if tt.run {
				h.runSpawned()
			}

			// Assert.
			if !slices.Equal(h.settled, tt.want) {
				t.Fatalf("told %+v, want %+v", h.settled, tt.want)
			}
		})
	}
}

// TestAReplayedTerminalTellsTheSameSettleInstant pins that a terminal arriving
// again (the file plane after the stream, a boot's replay) tells the answer's
// own settle instant again, never the instant of the replay.
func TestAReplayedTerminalTellsTheSameSettleInstant(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.concludeAnswer("turn-1", "unit-1", "the answer")
	h.nowMs += 60_000

	// Act.
	id := ids.TurnID("turn-1")
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &id, completedWith("unit-1"), nil, nil)
	h.runSpawned()

	// Assert.
	if len(h.settled) != 2 || h.settled[0] != h.settled[1] {
		t.Fatalf("told %+v, want the same answer and instant twice", h.settled)
	}
}
