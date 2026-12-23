package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	watcherv1 "zettel/proto/watcher/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// THE DAEMON IS THE WATCHER'S PASSTHROUGH for these rpcs: it validates the
// request, resolves the caller's references, refuses what only it can judge,
// and passes the rest to the Watcher (fakeWatcher), whose own tests
// (watcherserver) hold what it answers.

// fakeRemotes answers every workspace's origin with url.
type fakeRemotes struct{ url string }

func (f *fakeRemotes) RemoteURL(context.Context, string, string) (string, bool, error) {
	if f.url == "" {
		return "", false, errors.New("fakeRemotes: no origin scripted")
	}
	return f.url, true, nil
}

func (v *fakeVerbs) RepublishLinks(_ context.Context, ws ids.WorkspaceID) error {
	v.republished = append(v.republished, ws)
	return v.republishErr
}

var (
	testPR    = wsm.PullRequestKey{Owner: "ChessCom", Repo: "explanation-engine", Number: 8047}
	testPRRef = &zettelv1.PullRequestRef{Owner: testPR.Owner, Repo: testPR.Repo, Number: testPR.Number}
	allEvents = []zettelv1.PullRequestNoticeEvent{zettelv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_COMMENT}
)

func subscribePR(text string) *connect.Request[zettelv1.SubscribePullRequestRequest] {
	return connect.NewRequest(&zettelv1.SubscribePullRequestRequest{Subscriber: ref(),
		PullRequest: &zettelv1.SubscribePullRequestRequest_Text{Text: text}, Events: allEvents})
}

// closeTestWorkspace marks the harness's workspace closed.
func closeTestWorkspace(h *harness) {
	ws := h.DB.workspaces[testWorkspaceID]
	ws.Finished = true
	h.DB.workspaces[testWorkspaceID] = ws
}

func TestSubscribePullRequestPassesTheResolvedRequestToTheWatcher(t *testing.T) {
	tests := []struct {
		name string
		req  *connect.Request[zettelv1.SubscribePullRequestRequest]
	}{
		{name: "a pull request named by its url", req: subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047")},
		{name: "a pull request named by its ref", req: connect.NewRequest(&zettelv1.SubscribePullRequestRequest{Subscriber: ref(),
			PullRequest: &zettelv1.SubscribePullRequestRequest_Ref{Ref: testPRRef}, Events: allEvents})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			ws := h.DB.workspaces[testWorkspaceID]
			ws.Life = 3
			h.DB.workspaces[testWorkspaceID] = ws
			want := &zettelv1.SubscribePullRequestResponse{Result: &zettelv1.SubscribePullRequestResponse_Success{Success: &zettelv1.SubscribePullRequestSuccess{}}}
			h.Watcher.script(&watcherv1.SubscribePullRequestRequest{}, want)

			// Act
			resp, err := h.Client.SubscribePullRequest(context.Background(), tt.req)

			// Assert
			if err != nil || !proto.Equal(resp.Msg, want) {
				t.Fatalf("SubscribePullRequest = %v, %v; want the Watcher's answer", resp, err)
			}
			passed := &watcherv1.SubscribePullRequestRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)}, SubscriberLife: &watcherv1.WorkspaceLife{Number: 3},
				PullRequest: &watcherv1.PullRequestRef{Owner: testPR.Owner, Repo: testPR.Repo, Number: testPR.Number},
				Events:      []watcherv1.PullRequestNoticeEvent{watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_COMMENT}}
			if got := h.Watcher.last(t); !proto.Equal(got, passed) {
				t.Fatalf("passed %v, want %v", got, passed)
			}
		})
	}
}

func TestSubscribePullRequestIsRefusedBeforeTheWatcher(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness) *connect.Request[zettelv1.SubscribePullRequestRequest]
		got     func(*zettelv1.SubscribePullRequestError) bool
	}{
		{name: "text that names no pull request", arrange: func(*harness) *connect.Request[zettelv1.SubscribePullRequestRequest] {
			return subscribePR("the PR")
		}, got: func(e *zettelv1.SubscribePullRequestError) bool { return e.GetUnparsable().GetText() == "the PR" }},
		{name: "a closed subscriber", arrange: func(h *harness) *connect.Request[zettelv1.SubscribePullRequestRequest] {
			closeTestWorkspace(h)
			return subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047")
		}, got: func(e *zettelv1.SubscribePullRequestError) bool { return e.GetSubscriberFinished() != nil }},
		{name: "an unknown subscriber", arrange: func(*harness) *connect.Request[zettelv1.SubscribePullRequestRequest] {
			return connect.NewRequest(&zettelv1.SubscribePullRequestRequest{Subscriber: &workspacev1.WorkspaceRef{Id: "ws-none"},
				PullRequest: &zettelv1.SubscribePullRequestRequest_Text{Text: "#1"}, Events: allEvents})
		}, got: func(e *zettelv1.SubscribePullRequestError) bool { return e.GetUnknownSubscriber() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			req := tt.arrange(h)

			// Act
			resp, err := h.Client.SubscribePullRequest(context.Background(), req)

			// Assert
			if err != nil || !tt.got(resp.Msg.GetError()) {
				t.Fatalf("SubscribePullRequest = %v, %v; want the refusal", resp, err)
			}
			if len(h.Watcher.asked) != 0 {
				t.Fatalf("passed %v, want nothing passed", h.Watcher.asked)
			}
		})
	}
}

func TestSubscribePullRequestValidation(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.SubscribePullRequestRequest
	}{
		{name: "no pull request", req: &zettelv1.SubscribePullRequestRequest{Subscriber: ref(), Events: allEvents}},
		{name: "no events", req: &zettelv1.SubscribePullRequestRequest{Subscriber: ref(), PullRequest: &zettelv1.SubscribePullRequestRequest_Text{Text: "#1"}}},
		{name: "an unspecified event", req: &zettelv1.SubscribePullRequestRequest{Subscriber: ref(), PullRequest: &zettelv1.SubscribePullRequestRequest_Text{Text: "#1"},
			Events: []zettelv1.PullRequestNoticeEvent{zettelv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_UNSPECIFIED}}},
		{name: "a ref missing its number", req: &zettelv1.SubscribePullRequestRequest{Subscriber: ref(),
			PullRequest: &zettelv1.SubscribePullRequestRequest_Ref{Ref: &zettelv1.PullRequestRef{Owner: "o", Repo: "r"}}, Events: allEvents}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.SubscribePullRequest(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
				t.Fatalf("SubscribePullRequest = %v, want invalid_argument and nothing passed", err)
			}
		})
	}
}

func TestAPullRequestFollowChangeRepublishesTheLinks(t *testing.T) {
	subscribed := func(success *zettelv1.SubscribePullRequestSuccess) *zettelv1.SubscribePullRequestResponse {
		return &zettelv1.SubscribePullRequestResponse{Result: &zettelv1.SubscribePullRequestResponse_Success{Success: success}}
	}
	unsubscribed := func(success *zettelv1.UnsubscribePullRequestSuccess) *zettelv1.UnsubscribePullRequestResponse {
		return &zettelv1.UnsubscribePullRequestResponse{Result: &zettelv1.UnsubscribePullRequestResponse_Success{Success: success}}
	}
	tests := []struct {
		name string
		act  func(h *harness) error
		want int
	}{
		{name: "a subscription taken", want: 1, act: func(h *harness) error {
			h.Watcher.script(&watcherv1.SubscribePullRequestRequest{}, subscribed(&zettelv1.SubscribePullRequestSuccess{
				Taken: &zettelv1.SubscribePullRequestSuccess_Subscribed{Subscribed: &zettelv1.SubscribePullRequestSuccessSubscribed{}}}))
			_, err := h.Client.SubscribePullRequest(context.Background(), subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047"))
			return err
		}},
		{name: "a subscription taken again", want: 1, act: func(h *harness) error {
			h.Watcher.script(&watcherv1.SubscribePullRequestRequest{}, subscribed(&zettelv1.SubscribePullRequestSuccess{
				Taken: &zettelv1.SubscribePullRequestSuccess_Resubscribed{Resubscribed: &zettelv1.SubscribePullRequestSuccessResubscribed{}}}))
			_, err := h.Client.SubscribePullRequest(context.Background(), subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047"))
			return err
		}},
		{name: "a subscribe the Watcher refused", act: func(h *harness) error {
			_, err := h.Client.SubscribePullRequest(context.Background(), subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047"))
			return err
		}},
		{name: "a subscription ended", want: 1, act: func(h *harness) error {
			h.Watcher.script(&watcherv1.UnsubscribePullRequestRequest{}, unsubscribed(&zettelv1.UnsubscribePullRequestSuccess{
				Ended: &zettelv1.UnsubscribePullRequestSuccess_Unsubscribed{Unsubscribed: &zettelv1.UnsubscribePullRequestSuccessUnsubscribed{}}}))
			_, err := h.Client.UnsubscribePullRequest(context.Background(), connect.NewRequest(&zettelv1.UnsubscribePullRequestRequest{Subscriber: ref(), PullRequest: testPRRef}))
			return err
		}},
		{name: "an unsubscribe that held none", act: func(h *harness) error {
			_, err := h.Client.UnsubscribePullRequest(context.Background(), connect.NewRequest(&zettelv1.UnsubscribePullRequestRequest{Subscriber: ref(), PullRequest: testPRRef}))
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			err := tt.act(h)

			// Assert
			if err != nil || len(h.Verbs.republished) != tt.want {
				t.Fatalf("err %v, republished %v; want %d republishes", err, h.Verbs.republished, tt.want)
			}
		})
	}
}

func TestPullRequestSubscriptionRpcsFailWhenTheLinksCannotBeRepublished(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness) error
	}{
		{name: "a subscribe", act: func(h *harness) error {
			h.Watcher.script(&watcherv1.SubscribePullRequestRequest{}, &zettelv1.SubscribePullRequestResponse{Result: &zettelv1.SubscribePullRequestResponse_Success{Success: &zettelv1.SubscribePullRequestSuccess{
				Taken: &zettelv1.SubscribePullRequestSuccess_Subscribed{Subscribed: &zettelv1.SubscribePullRequestSuccessSubscribed{}}}}})
			_, err := h.Client.SubscribePullRequest(context.Background(), subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047"))
			return err
		}},
		{name: "an unsubscribe", act: func(h *harness) error {
			h.Watcher.script(&watcherv1.UnsubscribePullRequestRequest{}, &zettelv1.UnsubscribePullRequestResponse{Result: &zettelv1.UnsubscribePullRequestResponse_Success{Success: &zettelv1.UnsubscribePullRequestSuccess{
				Ended: &zettelv1.UnsubscribePullRequestSuccess_Unsubscribed{Unsubscribed: &zettelv1.UnsubscribePullRequestSuccessUnsubscribed{}}}}})
			_, err := h.Client.UnsubscribePullRequest(context.Background(), connect.NewRequest(&zettelv1.UnsubscribePullRequestRequest{Subscriber: ref(), PullRequest: testPRRef}))
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Verbs.republishErr = errors.New("the links cannot be read")

			// Act
			err := tt.act(h)

			// Assert
			if connect.CodeOf(err) != connect.CodeInternal {
				t.Fatalf("err = %v, want an internal failure", err)
			}
		})
	}
}

func TestAWatcherThatDoesNotAnswerFailsThePullRequestRpcs(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness) error
	}{
		{name: "a subscribe", act: func(h *harness) error {
			_, err := h.Client.SubscribePullRequest(context.Background(), subscribePR("https://github.com/ChessCom/explanation-engine/pull/8047"))
			return err
		}},
		{name: "an unsubscribe", act: func(h *harness) error {
			_, err := h.Client.UnsubscribePullRequest(context.Background(), connect.NewRequest(&zettelv1.UnsubscribePullRequestRequest{Subscriber: ref(), PullRequest: testPRRef}))
			return err
		}},
		{name: "a list", act: func(h *harness) error {
			_, err := h.Client.ListPullRequestSubscriptions(context.Background(), connect.NewRequest(&zettelv1.ListPullRequestSubscriptionsRequest{Subscriber: ref()}))
			return err
		}},
		{name: "a comment", act: func(h *harness) error {
			_, err := h.Client.CommentOnPullRequest(context.Background(), connect.NewRequest(&zettelv1.CommentOnPullRequestRequest{Workspace: ref(), PullRequest: testPRRef,
				Placement: &zettelv1.CommentOnPullRequestRequest_Conversation{Conversation: &zettelv1.CommentOnPullRequestConversation{Markdown: "x"}}}))
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Watcher.err = connect.NewError(connect.CodeUnavailable, errors.New("the Watcher is down"))

			// Act
			err := tt.act(h)

			// Assert
			if connect.CodeOf(err) != connect.CodeUnavailable {
				t.Fatalf("err = %v, want the Watcher's unavailable passed through", err)
			}
		})
	}
}

func TestListAndCommentPassTheResolvedWorkspace(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness) error
		want proto.Message
	}{
		{name: "a list", act: func(h *harness) error {
			_, err := h.Client.ListPullRequestSubscriptions(context.Background(), connect.NewRequest(&zettelv1.ListPullRequestSubscriptionsRequest{Subscriber: ref()}))
			return err
		}, want: &watcherv1.ListPullRequestSubscriptionsRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)}}},
		{name: "a reply", act: func(h *harness) error {
			_, err := h.Client.CommentOnPullRequest(context.Background(), connect.NewRequest(&zettelv1.CommentOnPullRequestRequest{Workspace: ref(), PullRequest: testPRRef,
				Placement: &zettelv1.CommentOnPullRequestRequest_Reply{Reply: &zettelv1.CommentOnPullRequestReply{InReplyToCommentId: 9, Markdown: "x"}}}))
			return err
		}, want: &watcherv1.CommentOnPullRequestRequest{Workspace: &watcherv1.Workspace{Id: string(testWorkspaceID)},
			PullRequest: &watcherv1.PullRequestRef{Owner: testPR.Owner, Repo: testPR.Repo, Number: testPR.Number},
			Placement:   &watcherv1.CommentOnPullRequestRequest_Reply{Reply: &watcherv1.CommentOnPullRequestReply{InReplyToCommentId: 9, Markdown: "x"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			err := tt.act(h)

			// Assert
			if got := h.Watcher.last(t); err != nil || !proto.Equal(got, tt.want) {
				t.Fatalf("err %v, passed %v; want %v", err, got, tt.want)
			}
		})
	}
}

func TestCommentOnPullRequestValidation(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.CommentOnPullRequestRequest
	}{
		{name: "no placement", req: &zettelv1.CommentOnPullRequestRequest{Workspace: ref(), PullRequest: testPRRef}},
		{name: "a blank comment", req: &zettelv1.CommentOnPullRequestRequest{Workspace: ref(), PullRequest: testPRRef,
			Placement: &zettelv1.CommentOnPullRequestRequest_Conversation{Conversation: &zettelv1.CommentOnPullRequestConversation{Markdown: " "}}}},
		{name: "a reply naming no comment", req: &zettelv1.CommentOnPullRequestRequest{Workspace: ref(), PullRequest: testPRRef,
			Placement: &zettelv1.CommentOnPullRequestRequest_Reply{Reply: &zettelv1.CommentOnPullRequestReply{Markdown: "x"}}}},
		{name: "no pull request", req: &zettelv1.CommentOnPullRequestRequest{Workspace: ref(),
			Placement: &zettelv1.CommentOnPullRequestRequest_Conversation{Conversation: &zettelv1.CommentOnPullRequestConversation{Markdown: "x"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.CommentOnPullRequest(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
				t.Fatalf("CommentOnPullRequest = %v, want invalid_argument and nothing passed", err)
			}
		})
	}
}
