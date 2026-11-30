package server

import (
	"fmt"
	"slices"
	"strings"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/prose"
)

// A PROMPT THAT UPDATES A RESPONSE FROM ITS ENTRIES
// (agentrepl.v1.SUBMIT_PROMPT_DELIVERY_UPDATE_RESPONSE, `M-s-RET`). The
// person answers branches of a response by label (`3.1.2 - my answer`) and
// asks for the response itself to be updated, exactly as if they had
// highlighted those branches and sent the prompt: the branches the entries
// answer are the highlight, and the revision is the one a highlight asks for
// (submitRevision). No turn is minted, and a highlight standing from the page
// is taken by the prompt as it is by any other prompt.

// isUpdateResponse reports whether REQ asks for the update delivery.
func isUpdateResponse(req *agentreplv1.SubmitPromptRequest) bool {
	return req.Delivery != nil && *req.Delivery == agentreplv1.SubmitPromptDelivery_SUBMIT_PROMPT_DELIVERY_UPDATE_RESPONSE
}

// updateResponseRefusal is a refusal of an update of a response, answered
// under SubmitPromptError.update_response_refused so the composer says why and
// keeps the prompt rather than holding it as a failed send.
func (s *server) updateResponseRefusal(reason string) refusal {
	return submitRefusal(s.fill(refusal{Arm: "update_response_refused", Reason: reason}))
}

// entryLabels answers the labels the entries of SAID's text answer, in
// reading order.
func (s *server) entryLabels(subject resolved, said string) []string {
	var labels []string
	for _, block := range prose.ParsePrompt(subject.Log, said).GetBlocks() {
		for _, node := range block.GetEntries().GetNodes() {
			if node.GetAnswer() != nil && !slices.Contains(labels, node.GetLabel().GetText()) {
				labels = append(labels, node.GetLabel().GetText())
			}
		}
	}
	return labels
}

// submitUpdateResponse is SubmitPrompt's body for the update delivery: the
// response the prompt's entries answer is revised as a highlight of the
// branches they answer asks for, or the prompt is refused when its entries
// name no one response.
func (s *server) submitUpdateResponse(
	subject resolved,
	req *agentreplv1.SubmitPromptRequest,
	resp *agentreplv1.SubmitPromptResponse,
) (*connect.Response[agentreplv1.SubmitPromptResponse], error) {
	const rpc = "SubmitPrompt"
	refuse := func(reason string) (*connect.Response[agentreplv1.SubmitPromptResponse], error) {
		return answer(resp, s.refuse(subject.Log, rpc, resp, s.updateResponseRefusal(reason)))
	}
	var said strings.Builder
	for _, block := range req.GetSaid().GetContent().GetBlocks() {
		said.WriteString(block.GetText().GetText())
	}
	labels := s.entryLabels(subject, said.String())
	if len(labels) == 0 {
		return refuse("the prompt has no entry answering a branch of a response, so there is nothing to update")
	}
	ws := subject.Record.ID
	reply, answers := s.composerReply(ws)
	if !answers {
		return refuse("a prompt is selected, so the entries answer no response")
	}
	var row *frontendv1.FeedId
	for i, target := range s.deps.Feed.ComposerTargets(ws, reply, labels) {
		switch {
		case target == nil:
			return refuse(fmt.Sprintf("the entry %q answers no branch of any response", labels[i]))
		case row == nil:
			row = target
		case row.GetValue() != target.GetValue():
			return refuse(fmt.Sprintf("the entries answer branches of more than one response (%q and %q)", row.GetValue(), target.GetValue()))
		}
	}
	words, ok := s.deps.Feed.ResponseBranches(ws, row, labels)
	if !ok {
		return refuse(fmt.Sprintf("the response %q no longer holds the branches the entries answer", row.GetValue()))
	}
	// THE STANDING HIGHLIGHT, IF ANY, ENDS WITH THE PROMPT that took it.
	s.takeResponseHighlight(ws)
	return s.submitRevision(subject, req, resp, responseHighlight{row: row, words: words})
}
