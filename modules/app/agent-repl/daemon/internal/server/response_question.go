package server

import (
	"context"
	"fmt"
	"sync"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/publish"
	"agent-repld/internal/replyquote"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

const opResponseQuestion = "daemon.server.response_question"

// A QUESTION ABOUT A CARD of the feed (a final response's first, every card's
// since 2026-11-09). The daemon is the only holder of each workspace's question (endpoint_ask_about_response.proto): the webapp's
// question-mark control toggles it (AskAboutResponse), the root feed's watch
// draws it (frontend.v1.FeedResponseQuestion), Emacs edits its composer on
// each transition (HostWorkspaceResponseQuestion), and the prompt the user
// sends while it stands is taken by it: handed, quoting the card, to an
// ephemeral intake workspace created for it in the home repository, or to the
// workspace already addressing that card's questions (submitQuestion). A
// workspace that is the deploy mediator or holds its queue's bypass mode
// answers its own questions: the prompt goes to it directly
// (questionStaysHere).

// responseQuestions is every workspace's held question: the asked card's
// row, ABSENT for none.
type responseQuestions struct {
	mu   sync.Mutex
	held map[ids.WorkspaceID]*frontendv1.FeedId
}

// questionToggle is which transition a toggle made.
type questionToggle int

const (
	// questionAsked: none stood, and one about the row stands now.
	questionAsked questionToggle = iota
	// questionMoved: one about another row stood, and it moved to the row.
	questionMoved
	// questionWithdrawn: one about the row stood, and none stands now.
	questionWithdrawn
)

// toggle applies a click on ROW to WS's question: the asked row withdraws it,
// any other row asks about that one. Answers the transition made.
func (q *responseQuestions) toggle(ws ids.WorkspaceID, row *frontendv1.FeedId) questionToggle {
	q.mu.Lock()
	defer q.mu.Unlock()
	held, ok := q.held[ws]
	switch {
	case ok && held.GetValue() == row.GetValue():
		delete(q.held, ws)
		return questionWithdrawn
	case ok:
		q.held[ws] = row
		return questionMoved
	default:
		q.held[ws] = row
		return questionAsked
	}
}

// take answers WS's question and ends it, false when none stands.
func (q *responseQuestions) take(ws ids.WorkspaceID) (*frontendv1.FeedId, bool) {
	q.mu.Lock()
	defer q.mu.Unlock()
	held, ok := q.held[ws]
	delete(q.held, ws)
	return held, ok
}

// AskAboutResponse toggles the workspace's question about one card.
// See endpoint_ask_about_response.proto.
func (s *server) AskAboutResponse(
	ctx context.Context,
	req *connect.Request[agentreplv1.AskAboutResponseRequest],
) (*connect.Response[agentreplv1.AskAboutResponseResponse], error) {
	const rpc = "AskAboutResponse"
	if err := validateAskAboutResponseRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.AskAboutResponseResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	ws := subject.Record.ID
	row := req.Msg.GetRow()
	if _, ok := s.deps.Feed.CardText(ws, row); !ok {
		return answer(resp, s.refuse(subject.Log, rpc, resp, refusal{
			Arm:    "not_a_card",
			Reason: fmt.Sprintf("the row %q is no card on any of this workspace's feeds", row.GetValue()),
		}))
	}
	change := s.questions.toggle(ws, row)
	success := &agentreplv1.AskAboutResponseSuccess{}
	switch change {
	case questionAsked, questionMoved:
		success.State = &agentreplv1.AskAboutResponseSuccess_Asking{Asking: &agentreplv1.AskAboutResponseAsking{Row: row}}
		s.publishQuestion(ws, row)
	case questionWithdrawn:
		success.State = &agentreplv1.AskAboutResponseSuccess_Withdrawn{Withdrawn: &agentreplv1.AskAboutResponseWithdrawn{}}
		s.publishQuestion(ws, nil)
	}
	s.questionChanged(subject.Log, ws, hostQuestionChangeOf(change))
	subject.Log.Info(opResponseQuestion, "the question about a card was toggled", dlog.Context{
		"row": row.GetValue(), "change": hostQuestionChangeName(hostQuestionChangeOf(change)),
	})
	resp.Result = &agentreplv1.AskAboutResponseResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// validateAskAboutResponseRequest requires the workspace and the row.
func validateAskAboutResponseRequest(req *agentreplv1.AskAboutResponseRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	return validateFeedID("row", req.GetRow())
}

// hostQuestionChange is one HostWorkspaceResponseQuestion arm.
type hostQuestionChange int

const (
	hostQuestionAsked hostQuestionChange = iota
	hostQuestionMoved
	hostQuestionWithdrawn
	hostQuestionTaken
)

// hostQuestionChangeOf is the host arm a toggle's transition pushes.
func hostQuestionChangeOf(t questionToggle) hostQuestionChange {
	switch t {
	case questionAsked:
		return hostQuestionAsked
	case questionMoved:
		return hostQuestionMoved
	case questionWithdrawn:
		return hostQuestionWithdrawn
	}
	panic(fmt.Sprintf("hostQuestionChangeOf: questionToggle %d is no transition", t))
}

// hostQuestionChangeName is CHANGE's arm name, for the log.
func hostQuestionChangeName(change hostQuestionChange) string {
	return [...]string{"asked", "moved", "withdrawn", "taken"}[change]
}

// hostQuestionPush is CHANGE as the host watch's push.
func hostQuestionPush(change hostQuestionChange) *agentreplv1.HostWorkspaceResponseQuestion {
	push := &agentreplv1.HostWorkspaceResponseQuestion{}
	switch change {
	case hostQuestionAsked:
		push.Change = &agentreplv1.HostWorkspaceResponseQuestion_Asked{Asked: &agentreplv1.HostWorkspaceResponseQuestionAsked{}}
	case hostQuestionMoved:
		push.Change = &agentreplv1.HostWorkspaceResponseQuestion_Moved{Moved: &agentreplv1.HostWorkspaceResponseQuestionMoved{}}
	case hostQuestionWithdrawn:
		push.Change = &agentreplv1.HostWorkspaceResponseQuestion_Withdrawn{Withdrawn: &agentreplv1.HostWorkspaceResponseQuestionWithdrawn{}}
	case hostQuestionTaken:
		push.Change = &agentreplv1.HostWorkspaceResponseQuestion_Taken{Taken: &agentreplv1.HostWorkspaceResponseQuestionTaken{}}
	}
	return push
}

// questionChanged pushes CHANGE onto the workspace's host EVENT stream, never
// a topic: each arm asks Emacs for an edit of the composer made now, which a
// reconnect must not repeat.
func (s *server) questionChanged(log dlog.Logger, ws ids.WorkspaceID, change hostQuestionChange) {
	log.Debug(opResponseQuestion, "told the host how the question changed", dlog.Context{"change": hostQuestionChangeName(change)})
	s.hostEventStream(ws).Emit(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_ResponseQuestion{ResponseQuestion: hostQuestionPush(change)},
	})
}

// feedQuestion is the root feed's FeedResponseQuestion for ROW, none for nil.
func feedQuestion(row *frontendv1.FeedId) *frontendv1.FeedResponseQuestion {
	if row == nil {
		return &frontendv1.FeedResponseQuestion{State: &frontendv1.FeedResponseQuestion_None{None: &frontendv1.FeedResponseQuestionNone{}}}
	}
	return &frontendv1.FeedResponseQuestion{State: &frontendv1.FeedResponseQuestion_Asking{Asking: &frontendv1.FeedResponseQuestionAsking{Row: row}}}
}

// publishQuestion publishes WS's question, about ROW or none for nil, on its
// root feed's watch.
func (s *server) publishQuestion(ws ids.WorkspaceID, row *frontendv1.FeedId) {
	s.responseQuestionTopic(ws).Publish(feedQuestion(row))
}

// responseQuestionTopic answers a workspace's response-question topic,
// creating it on first use. It replays its latest value, so a root feed watch
// accepted while a question stands draws it at once.
func (s *server) responseQuestionTopic(ws ids.WorkspaceID) *publish.Topic[*frontendv1.FeedResponseQuestion] {
	return perWorkspace(s, s.responseQuestionTopics, ws)
}

// submitQuestion is SubmitPrompt's body for a user prompt sent while a
// question about ROW stood: the question has been taken, so it ends here
// whatever happens, and the prompt, quoting the card, is handed to the
// workspace already addressing the card's questions, or to an ephemeral intake
// workspace created for it in the home repository
// (workspace.Verbs.AskAboutCard). No turn is minted in this workspace.
func (s *server) submitQuestion(
	ctx context.Context,
	subject resolved,
	req *agentreplv1.SubmitPromptRequest,
	resp *agentreplv1.SubmitPromptResponse,
	row *frontendv1.FeedId,
) (*connect.Response[agentreplv1.SubmitPromptResponse], error) {
	const rpc = "SubmitPrompt"
	ws := subject.Record.ID
	s.publishQuestion(ws, nil)
	s.questionChanged(subject.Log, ws, hostQuestionTaken)
	card, ok := s.deps.Feed.CardText(ws, row)
	if !ok {
		// THE ASKED CARD IS GONE (a rollback took it): the prompt is
		// refused rather than asked unquoted, which would answer a question
		// about nothing the person can see.
		return answer(resp, s.refuse(subject.Log, rpc, resp, submitRefusal(s.fill(refusal{
			Arm:      "reference_response_unresolvable",
			Reason:   fmt.Sprintf("the asked row %q is no longer a card on any of this workspace's feeds", row.GetValue()),
			NotFound: true,
		}))))
	}
	question := questionPrompt(card, s.saidText(subject.Log, "said", req.GetSaid()))
	answer, err := s.deps.Verbs.AskAboutCard(ctx, wsm.IntakeCard{Asker: ws, Row: row.GetValue()}, question, s.cardQuestionSend(subject, req, question))
	if err != nil {
		return nil, fail(subject.Log, rpc, err)
	}
	recipient := answer.Recipient
	if answer.Refused != nil {
		// THE ADDRESSEE'S REFUSAL IS THE ASKER'S: the question was for it, so
		// the composer keeps the text exactly as that refusal says.
		resp.Result = &agentreplv1.SubmitPromptResponse_Error{Error: answer.Refused}
		return connect.NewResponse(resp), nil
	}
	subject.Log.Info(opResponseQuestion, "the prompt asks about a card; handed it to the workspace addressing the card", dlog.Context{
		"row": row.GetValue(), "card": card.Arm, "recipient": string(recipient.ID), "recipient_name": recipient.Name,
	})
	resp.Result = &agentreplv1.SubmitPromptResponse_Success{Success: &agentreplv1.SubmitPromptSuccess{
		Outcome: &agentreplv1.SubmitPromptSuccess_QuestionSent{QuestionSent: &agentreplv1.SubmitPromptQuestionSent{Row: row, Recipient: recipient.Name}},
	}}
	return connect.NewResponse(resp), nil
}

// questionStaysHere reports whether a question asked in SUBJECT is answered
// by SUBJECT itself, never by an intake workspace or any other: a standing
// mediator and the holder of its repository's queue bypass mode are standing
// workspaces that act on their own repository directly, so the question
// reaches the one the person is looking at.
func (s *server) questionStaysHere(ctx context.Context, subject resolved) (bool, error) {
	record, err := s.wholeRow(ctx, subject)
	if err != nil {
		subject.Log.Error(opResponseQuestion, "could not read the workspace's row to route its question", dlog.WithCause(dlog.Context{"workspace": string(subject.Record.ID)}, err))
		return false, fmt.Errorf("route a question of %s: %w", subject.Record.ID, err)
	}
	if record.LeadsMergeQueue() {
		return true, nil
	}
	standing, err := s.deps.DB.QueueBypass(ctx, subject.Record.ID)
	if err != nil {
		subject.Log.Error(opResponseQuestion, "could not read the workspace's queue bypass standing to route its question", dlog.WithCause(dlog.Context{"workspace": string(subject.Record.ID)}, err))
		return false, fmt.Errorf("route a question of %s: read its queue bypass standing: %w", subject.Record.ID, err)
	}
	return standing.Holds, nil
}

// directQuestionSaid ends SUBJECT's question about ROW and answers the prompt
// SubmitPrompt delivers to SUBJECT itself in place of the person's words: the
// same quoted question an intake workspace would have been handed
// (questionPrompt). A card gone since it was asked is refused as
// submitQuestion refuses it.
func (s *server) directQuestionSaid(subject resolved, req *agentreplv1.SubmitPromptRequest, row *frontendv1.FeedId) (*conversationv1.UserSaid, *refusal) {
	ws := subject.Record.ID
	s.publishQuestion(ws, nil)
	s.questionChanged(subject.Log, ws, hostQuestionTaken)
	card, ok := s.deps.Feed.CardText(ws, row)
	if !ok {
		r := submitRefusal(s.fill(refusal{
			Arm:      "reference_response_unresolvable",
			Reason:   fmt.Sprintf("the asked row %q is no longer a card on any of this workspace's feeds", row.GetValue()),
			NotFound: true,
		}))
		return nil, &r
	}
	subject.Log.Info(opResponseQuestion, "the prompt asks about a card of a workspace that answers its own questions; it is delivered to that workspace", dlog.Context{
		"row": row.GetValue(), "card": card.Arm,
	})
	return feed.SaidText(questionPrompt(card, s.saidText(subject.Log, "said", req.GetSaid()))), nil
}

// cardQuestionSend sends QUESTION, asked in REQ, to the workspace already
// addressing its card, as an agent-sent prompt from the asker SUBJECT,
// through SubmitPrompt itself, so the recipient meets exactly the refusals
// `workspace prompt` meets and both feeds draw the send. The person pressed
// `?`, so the send is the user's (as_user), and its key is derived from the
// asker's, so a resent submission is not delivered twice.
func (s *server) cardQuestionSend(subject resolved, req *agentreplv1.SubmitPromptRequest, question string) workspace.CardQuestionSend {
	return func(ctx context.Context, to wsm.Workspace) (*agentreplv1.SubmitPromptError, error) {
		resp, err := s.SubmitPrompt(ctx, connect.NewRequest(agentSentPrompt(to, subject.Record.Ref(), feed.SaidText(question), req.GetIdempotencyKey()+":card-question", true)))
		if err != nil {
			return nil, err
		}
		return resp.Msg.GetError(), nil
	}
}

// questionPrompt is the question handed to the intake workspace for a question about
// CARD, asked in WORDS: a response's and a prompt's markdown under their own
// preambles, and every other card's row as JSON under its kind's.
func questionPrompt(card feed.CardText, words string) string {
	switch card.Kind {
	case feed.CardResponse:
		return replyquote.QuestionText(card.Text, words)
	case feed.CardPrompt:
		return replyquote.PromptQuestionText(card.Text, words)
	case feed.CardRow:
		return replyquote.CardQuestionText(card.Arm, card.Text, words)
	}
	panic(fmt.Sprintf("questionPrompt: feed.CardKind %d is no card kind", card.Kind))
}
