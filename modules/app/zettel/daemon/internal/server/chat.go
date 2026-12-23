package server

import (
	"context"
	"errors"
	"fmt"
	"strings"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	learnv1 "zettel/proto/learn/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/chat"
	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/publish"
	"zettel/daemon/internal/replyquote"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

// THE CHAT VERBS: a learn chat thread's creation, its view and the gestures
// that move it. A thread is a workspace (wsm.WorkspaceKindThread), so each verb
// resolves it as any workspace is resolved, and refuses a workspace that is
// not a thread.

// Chat is the chat service, as the server drives it (chat.Service).
type Chat interface {
	// Topic is a thread's chat view topic.
	Topic(thread ids.WorkspaceID) *publish.Topic[*frontendv1.ChatView]
	// Open loads a thread and publishes its view.
	Open(ctx context.Context, thread ids.WorkspaceID) error
	// Ask decides where the thread's next question is asked from.
	Ask(ctx context.Context, thread ids.WorkspaceID) (*learnv1.NodeParent, error)
	// Asked is told a question asked from ASKED was submitted.
	Asked(ctx context.Context, thread ids.WorkspaceID, asked *learnv1.NodeParent) error
	// SwitchSibling shows a shown node's previous or next sibling.
	SwitchSibling(ctx context.Context, thread ids.WorkspaceID, shown chat.NodeID, way chat.Direction) error
	// Show moves the shown path through a node and reveals it.
	Show(ctx context.Context, thread ids.WorkspaceID, node chat.NodeID) error
	// Select holds a highlight, or clears it (nil).
	Select(ctx context.Context, thread ids.WorkspaceID, h *chat.Highlight) error
	// Sightings counts one sighting per named node.
	Sightings(ctx context.Context, thread ids.WorkspaceID, nodes []chat.NodeID) error
	// Search answers every thread whose chat says QUERY's words, best first.
	Search(ctx context.Context, query string) ([]*learnv1.SearchThreadsMatch, error)
}

// threadSubject resolves a chat verb's `thread` ref as subjectFor resolves a
// workspace's, and refuses a workspace that is not a thread with not_a_thread.
func (s *server) threadSubject(ctx context.Context, rpc string, ref *workspacev1.WorkspaceRef, resp proto.Message) (resolved, *connect.Error, bool) {
	subject, cerr, done := s.subjectForField(ctx, rpc, "thread", ref, resp)
	if done {
		return subject, cerr, true
	}
	if !subject.Record.IsThread() {
		return resolved{}, s.refuse(subject.Log, rpc, resp, s.fill(refusal{
			Arm: "not_a_thread", Reason: fmt.Sprintf("workspace %q is not a chat thread", subject.Record.ID),
		})), true
	}
	return subject, nil, false
}

// threadStart is a thread's first question's parent.
func threadStart() *learnv1.NodeParent {
	return &learnv1.NodeParent{Origin: &learnv1.NodeParent_ThreadStart{ThreadStart: &learnv1.NodeParentThreadStart{}}}
}

// CreateThread makes a new chat thread and submits its first question.
func (s *server) CreateThread(
	ctx context.Context,
	req *connect.Request[zettelv1.CreateThreadRequest],
) (*connect.Response[zettelv1.CreateThreadResponse], error) {
	const rpc = "CreateThread"
	text := req.Msg.GetQuestion().GetText()
	if strings.TrimSpace(text) == "" {
		return nil, invalid("question.text", "a thread starts from a question")
	}
	resp := &zettelv1.CreateThreadResponse{}
	record, err := s.deps.Verbs.CreateThread(ctx, text)
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	log := s.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{"workspace": string(record.ID)})
	// THE FIRST QUESTION GOES THE ONE SUBMISSION PATH, asked from the start of
	// the thread, under a key minted for this thread's creation so the
	// submission is claimed once.
	if _, err := s.deps.Prompts.SubmitThreadQuestion(ctx, record.ID, workspace.SaidText(text),
		"create-thread:"+string(record.ID), conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
		&wsm.ThreadAsk{Parent: threadStart()}); err != nil {
		return nil, fail(log, rpc, fmt.Errorf("submit the thread's first question: %w", err))
	}
	// THE NEW THREAD OPENS (owner ruling, 2026-10-24: "on Enter the new thread
	// opens in the webapp"): it is selected, and the roster's `current' moves
	// the editor onto it once its workspace is open there.
	if err := s.deps.Verbs.Select(ctx, record.ID, workspace.Switch{History: workspace.RecordSelection}); err != nil {
		return nil, fail(log, rpc, fmt.Errorf("the new thread %q was created but could not be selected: %w", record.ID, err))
	}
	log.Info(rpc, "created a thread, submitted its first question and selected it", dlog.Context{"thread": string(record.ID), "name": record.Name})
	resp.Result = &zettelv1.CreateThreadResponse_Success{Success: &zettelv1.CreateThreadSuccess{Thread: record.Ref()}}
	return connect.NewResponse(resp), nil
}

// RequestNewThread asks every connected Emacs to open its new-thread prompt:
// the sidebar's new-thread button, since the webapp takes no typed input.
func (s *server) RequestNewThread(
	ctx context.Context,
	req *connect.Request[zettelv1.RequestNewThreadRequest],
) (*connect.Response[zettelv1.RequestNewThreadResponse], error) {
	const rpc = "RequestNewThread"
	resp := &zettelv1.RequestNewThreadResponse{}
	push := &zettelv1.WatchDaemonResponse{Push: &zettelv1.WatchDaemonResponse_NewThreadRequested{
		NewThreadRequested: &zettelv1.DaemonNewThreadRequested{},
	}}
	if reached, cerr := s.relayEditorPrompt(rpc, resp, push, "new-thread prompt"); !reached {
		return answer(resp, cerr)
	}
	resp.Result = &zettelv1.RequestNewThreadResponse_Success{Success: &zettelv1.RequestNewThreadSuccess{}}
	return connect.NewResponse(resp), nil
}

// WatchChat serves one thread's chat view.
func (s *server) WatchChat(
	ctx context.Context,
	req *connect.Request[zettelv1.WatchChatRequest],
	out *connect.ServerStream[zettelv1.WatchChatResponse],
) error {
	return s.watchChat(ctx, req.Msg, out)
}

// watchChat is the body, written to whatever sink carries it.
func (s *server) watchChat(ctx context.Context, msg *zettelv1.WatchChatRequest, out streamSink[zettelv1.WatchChatResponse]) error {
	const rpc = "WatchChat"
	if err := validateWorkspaceRef("thread", msg.GetThread()); err != nil {
		return err
	}
	subject, r, err := s.resolveRef(ctx, rpc, msg.GetThread())
	if err != nil {
		return endStream(s.log, rpc, err)
	}
	if r != nil {
		return refuseStream(s.log, rpc, *r)
	}
	if !subject.Record.IsThread() {
		return refuseStream(subject.Log, rpc, s.fill(refusal{
			Arm: "not_a_thread", Reason: fmt.Sprintf("workspace %q is not a chat thread", subject.Record.ID),
		}))
	}
	// LOADED AND PUBLISHED BEFORE SUBSCRIBING, so the topic's latest value is
	// the opening push. The chat service logged a failure where it happened.
	if err := s.deps.Chat.Open(ctx, subject.Record.ID); err != nil {
		return connect.NewError(connect.CodeUnavailable, fmt.Errorf("open the thread's chat view: %w", err))
	}
	// AN ANSWER THE DAEMON NEVER RECORDED -- one that came while it was down,
	// or before it could reach learn -- is learned again from the newest
	// page's replay, which tells the chat service every concluded answer it
	// draws (feed.ChatSink.TurnAnswered, recorded idempotently by turn).
	inflight.Go(func() { s.replayThreadAnswers(ctx, subject) })
	return serveTopic(s, ctx, rpc, subject.Log, s.deps.Chat.Topic(subject.Record.ID), out,
		func(view *frontendv1.ChatView) *zettelv1.WatchChatResponse {
			return &zettelv1.WatchChatResponse{View: view}
		})
}

// SwitchChatSibling shows the sibling before or after a shown node.
func (s *server) SwitchChatSibling(
	ctx context.Context,
	req *connect.Request[zettelv1.SwitchChatSiblingRequest],
) (*connect.Response[zettelv1.SwitchChatSiblingResponse], error) {
	const rpc = "SwitchChatSibling"
	if strings.TrimSpace(req.Msg.GetShown().GetId()) == "" {
		return nil, invalid("shown.id", "the shown node is required")
	}
	var way chat.Direction
	switch req.Msg.GetDirection().GetWay().(type) {
	case *zettelv1.SwitchChatSiblingDirection_Previous:
		way = chat.Previous
	case *zettelv1.SwitchChatSiblingDirection_Next:
		way = chat.Next
	default:
		return nil, invalid("direction.way", "a direction is required")
	}
	resp := &zettelv1.SwitchChatSiblingResponse{}
	subject, cerr, done := s.threadSubject(ctx, rpc, req.Msg.GetThread(), resp)
	if done {
		return answer(resp, cerr)
	}
	if err := s.deps.Chat.SwitchSibling(ctx, subject.Record.ID, chat.NodeID(req.Msg.GetShown().GetId()), way); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &zettelv1.SwitchChatSiblingResponse_Success{Success: &zettelv1.SwitchChatSiblingSuccess{}}
	return connect.NewResponse(resp), nil
}

// ShowChatNode moves a thread's shown path through a node of its outline and
// reveals it.
func (s *server) ShowChatNode(
	ctx context.Context,
	req *connect.Request[zettelv1.ShowChatNodeRequest],
) (*connect.Response[zettelv1.ShowChatNodeResponse], error) {
	const rpc = "ShowChatNode"
	if strings.TrimSpace(req.Msg.GetNode().GetId()) == "" {
		return nil, invalid("node.id", "the node is required")
	}
	resp := &zettelv1.ShowChatNodeResponse{}
	subject, cerr, done := s.threadSubject(ctx, rpc, req.Msg.GetThread(), resp)
	if done {
		return answer(resp, cerr)
	}
	if err := s.deps.Chat.Show(ctx, subject.Record.ID, chat.NodeID(req.Msg.GetNode().GetId())); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &zettelv1.ShowChatNodeResponse_Success{Success: &zettelv1.ShowChatNodeSuccess{}}
	return connect.NewResponse(resp), nil
}

// ReportChatSightings counts one sighting per node that came fully on screen.
func (s *server) ReportChatSightings(
	ctx context.Context,
	req *connect.Request[zettelv1.ReportChatSightingsRequest],
) (*connect.Response[zettelv1.ReportChatSightingsResponse], error) {
	const rpc = "ReportChatSightings"
	if len(req.Msg.GetNodes()) == 0 {
		return nil, invalid("nodes", "at least one node is required")
	}
	nodes := make([]chat.NodeID, 0, len(req.Msg.GetNodes()))
	for i, n := range req.Msg.GetNodes() {
		if strings.TrimSpace(n.GetId()) == "" {
			return nil, invalid(fmt.Sprintf("nodes[%d].id", i), "a node id is required")
		}
		nodes = append(nodes, chat.NodeID(n.GetId()))
	}
	resp := &zettelv1.ReportChatSightingsResponse{}
	subject, cerr, done := s.threadSubject(ctx, rpc, req.Msg.GetThread(), resp)
	if done {
		return answer(resp, cerr)
	}
	if err := s.deps.Chat.Sightings(ctx, subject.Record.ID, nodes); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &zettelv1.ReportChatSightingsResponse_Success{Success: &zettelv1.ReportChatSightingsSuccess{}}
	return connect.NewResponse(resp), nil
}

// SelectChatText holds the words highlighted in an answer, or clears them.
func (s *server) SelectChatText(
	ctx context.Context,
	req *connect.Request[zettelv1.SelectChatTextRequest],
) (*connect.Response[zettelv1.SelectChatTextResponse], error) {
	const rpc = "SelectChatText"
	var highlight *chat.Highlight
	switch state := req.Msg.GetSelection().GetState().(type) {
	case *zettelv1.SelectChatTextSelection_Highlighted:
		if strings.TrimSpace(state.Highlighted.GetNode().GetId()) == "" {
			return nil, invalid("selection.highlighted.node.id", "the highlighted node is required")
		}
		if strings.TrimSpace(state.Highlighted.GetQuote().GetText()) == "" {
			return nil, invalid("selection.highlighted.quote.text", "the highlighted words are required")
		}
		highlight = &chat.Highlight{Node: chat.NodeID(state.Highlighted.GetNode().GetId()), Quote: state.Highlighted.GetQuote()}
	case *zettelv1.SelectChatTextSelection_Cleared:
	default:
		return nil, invalid("selection.state", "a selection is highlighted or cleared")
	}
	resp := &zettelv1.SelectChatTextResponse{}
	subject, cerr, done := s.threadSubject(ctx, rpc, req.Msg.GetThread(), resp)
	if done {
		return answer(resp, cerr)
	}
	if err := s.deps.Chat.Select(ctx, subject.Record.ID, highlight); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	if highlight != nil {
		s.chatTextHighlighted(subject.Log, subject.Record.ID)
	}
	resp.Result = &zettelv1.SelectChatTextResponse_Success{Success: &zettelv1.SelectChatTextSuccess{}}
	return connect.NewResponse(resp), nil
}

// chatTextHighlighted pushes chat_text_highlighted onto the thread's host
// stream: the reader selected words the next question is asked of, so Emacs
// puts the keyboard in the composer in insert state. It rides the host EVENT
// stream, never a topic, so a reconnect never focuses the composer again for
// a selection made long before (as finalResponseClicked).
func (s *server) chatTextHighlighted(log dlog.Logger, thread ids.WorkspaceID) {
	log.Info("SelectChatText", "words were highlighted; asked the host to focus the composer", nil)
	s.hostEventStream(thread).Emit(&zettelv1.WatchHostWorkspaceResponse{
		Push: &zettelv1.WatchHostWorkspaceResponse_ChatTextHighlighted{
			ChatTextHighlighted: &zettelv1.HostWorkspaceChatTextHighlighted{},
		},
	})
}

// submitThreadQuestion is SubmitPrompt's body for a chat thread: the question
// is asked from where the chat service says (the held highlight, else the end
// of the shown path), quoting the highlighted words for the model, and goes
// the prompt handler's thread path.
func (s *server) submitThreadQuestion(
	ctx context.Context,
	subject resolved,
	req *zettelv1.SubmitPromptRequest,
	resp *zettelv1.SubmitPromptResponse,
) (*connect.Response[zettelv1.SubmitPromptResponse], error) {
	const rpc = "SubmitPrompt"
	parent, err := s.deps.Chat.Ask(ctx, subject.Record.ID)
	if err != nil {
		if refused, ok := s.asRefusal(err); ok {
			refused.Op = opSubmit
			return answer(resp, s.refuse(subject.Log, rpc, resp, submitRefusal(refused)))
		}
		return nil, fail(subject.Log, rpc, err)
	}
	said := req.GetSaid()
	if words := parent.GetNode().GetQuote().GetText(); words != "" {
		said = replyquote.Highlighted(said, words)
	}
	outcome, err := s.deps.Prompts.SubmitThreadQuestion(ctx, subject.Record.ID, said,
		req.GetIdempotencyKey(), req.GetOrigin(), &wsm.ThreadAsk{Parent: parent})
	if err != nil {
		if refused, ok := s.asRefusal(err); ok {
			return answer(resp, s.refuse(subject.Log, rpc, resp, submitRefusal(modelActRefused(err, bubbleRefused(askRefused(refused))))))
		}
		return nil, fail(subject.Log, rpc, err)
	}
	cerr := s.encodeSubmitOutcome(subject.Log, resp, outcome)
	if cerr == nil && resp.GetError() == nil {
		// THE VIEW IS READ AGAIN for the question now in flight. The chat
		// service logged a failure where it happened; the question itself is
		// submitted either way, and the next edge reads the view again.
		if err := s.deps.Chat.Asked(ctx, subject.Record.ID, parent); err != nil && !errors.Is(err, context.Canceled) {
			subject.Log.Debug(rpc, "the thread's view was not read again after the submission", dlog.Context{"cause": err.Error()})
		}
	}
	return answer(resp, cerr)
}

// ShowSidebarApp shows one of the sidebar's apps by SELECTING that app's most
// recent workspace: which app the sidebar shows follows what is on screen, so
// the roster's `current` moves the editor exactly as a row click does.
func (s *server) ShowSidebarApp(
	ctx context.Context,
	req *connect.Request[zettelv1.ShowSidebarAppRequest],
) (*connect.Response[zettelv1.ShowSidebarAppResponse], error) {
	const rpc = "ShowSidebarApp"
	var threads bool
	switch req.Msg.GetApp().GetApp().(type) {
	case *frontendv1.SidebarApp_Workspaces:
	case *frontendv1.SidebarApp_Chat:
		threads = true
	default:
		return nil, invalid("app.app", "an app is required")
	}
	resp := &zettelv1.ShowSidebarAppResponse{}
	records, err := s.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		return nil, fail(s.log, rpc, fmt.Errorf("list the workspaces: %w", err))
	}
	target, ok := mostRecentOf(records, threads)
	if !ok {
		return answer(resp, s.refuse(s.log, rpc, resp, s.fill(refusal{
			Arm: "nothing_to_show", Reason: fmt.Sprintf("the app has no workspace to show (threads: %v)", threads), Info: true,
		})))
	}
	log := s.deps.Log.WorkspaceOrCentral(target.Dir).With(dlog.Context{"workspace": string(target.ID)})
	if err := s.deps.Verbs.Select(ctx, target.ID, workspace.Switch{History: workspace.RecordSelection}); err != nil {
		return answer(resp, s.answerRefusal(log, rpc, resp, err, nil))
	}
	s.deps.Banners.Forget("a sidebar app was shown")
	log.Info(rpc, "showed a sidebar app by selecting its most recent workspace", dlog.Context{"threads": threads})
	resp.Result = &zettelv1.ShowSidebarAppResponse_Success{Success: &zettelv1.ShowSidebarAppSuccess{RosterRevision: s.deps.Sidebar.Revision()}}
	return connect.NewResponse(resp), nil
}

// SearchChats answers the threads whose chats say the sidebar search's words,
// each as the roster's thread rows carry it.
func (s *server) SearchChats(
	ctx context.Context,
	req *connect.Request[zettelv1.SearchChatsRequest],
) (*connect.Response[zettelv1.SearchChatsResponse], error) {
	const rpc = "SearchChats"
	query := req.Msg.GetQuery()
	if strings.TrimSpace(query) == "" {
		return nil, invalid("query", "a search needs a word to search for")
	}
	resp := &zettelv1.SearchChatsResponse{}
	matches, err := s.deps.Chat.Search(ctx, query)
	if err != nil {
		s.log.Error(rpc, "learn could not search the chats", dlog.Context{"query": query, "cause": err.Error()})
		return answer(resp, s.refuse(s.log, rpc, resp, s.fill(refusal{
			Arm: "graph_failed", Reason: err.Error(), Info: true,
		})))
	}
	records, err := s.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		return nil, fail(s.log, rpc, fmt.Errorf("list the workspaces: %w", err))
	}
	threads := map[ids.WorkspaceID]wsm.Workspace{}
	for _, r := range records {
		if r.IsThread() {
			threads[r.ID] = r
		}
	}
	success := &zettelv1.SearchChatsSuccess{}
	for _, m := range matches {
		record, ok := threads[ids.WorkspaceID(m.GetThread().GetId())]
		if !ok {
			// A GRAPH NO REGISTERED THREAD OWNS is a forgotten thread's: its
			// graph outlived its record, and nothing on screen can open it.
			s.log.Debug(rpc, "a matching graph belongs to no registered thread; it is not answered", dlog.Context{"thread": m.GetThread().GetId()})
			continue
		}
		success.Matches = append(success.Matches, &zettelv1.SearchChatsMatch{Thread: record.Ref(), Snippet: m.GetSnippet()})
	}
	s.log.Debug(rpc, "searched the chats", dlog.Context{"query": query, "matches": len(success.Matches)})
	resp.Result = &zettelv1.SearchChatsResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// mostRecentOf is the open, shown workspace of one app (the threads, or the
// repository workspaces) the user last interacted with.
func mostRecentOf(records []wsm.Workspace, threads bool) (wsm.Workspace, bool) {
	var best wsm.Workspace
	found := false
	for _, r := range records {
		if r.IsThread() != threads || r.Finished || r.Backlogged {
			continue
		}
		if !found || r.LastInteractedAt().After(best.LastInteractedAt()) {
			best, found = r, true
		}
	}
	return best, found
}

// replayThreadAnswers reads a thread's newest feed page, so the chat service
// is told every answer it draws. No history source up is ordinary: the page is
// read when the session is.
func (s *server) replayThreadAnswers(ctx context.Context, subject resolved) {
	const op = "daemon.server.chat_replay"
	err := s.deps.Feed.ReadNewest(ctx, subject.Record.ID)
	switch {
	case err == nil:
		subject.Log.Debug(op, "the thread's newest page was read for its answers", nil)
	case errors.Is(err, feed.ErrNoHistorySource), ctxend.Is(err):
		subject.Log.Debug(op, "the thread's newest page was not read for its answers", dlog.Context{"cause": err.Error()})
	default:
		subject.Log.Error(op, "the thread's newest page could not be read for its answers", dlog.Context{"cause": err.Error()})
	}
}
