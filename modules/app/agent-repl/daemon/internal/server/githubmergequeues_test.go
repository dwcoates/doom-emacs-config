package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"
)

func subscribeNamedQueue(branch *string) *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest] {
	return connect.NewRequest(&agentreplv1.SubscribeGithubMergeQueueRequest{Subscriber: ref(), Branch: branch,
		Repository: &agentreplv1.SubscribeGithubMergeQueueRequest_Named{Named: &agentreplv1.GithubRepositoryRef{Owner: "ChessCom", Repo: "explanation-engine"}}})
}

func subscribeOwnQueue() *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest] {
	return connect.NewRequest(&agentreplv1.SubscribeGithubMergeQueueRequest{Subscriber: ref(),
		Repository: &agentreplv1.SubscribeGithubMergeQueueRequest_Subscribers{Subscribers: &agentreplv1.SubscribeGithubMergeQueueSubscribersRepository{}}})
}

func TestSubscribeGithubMergeQueuePassesTheResolvedRepository(t *testing.T) {
	tests := []struct {
		name   string
		req    *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest]
		origin string
		branch *string
	}{
		{name: "a named repository's default branch", req: subscribeNamedQueue(nil)},
		{name: "a named repository's branch", req: subscribeNamedQueue(strPtr("release")), branch: strPtr("release")},
		{name: "the subscriber's own repository", req: subscribeOwnQueue(), origin: "git@github.com:ChessCom/explanation-engine.git"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Remotes.url = tt.origin

			// Act
			_, err := h.Client.SubscribeGithubMergeQueue(context.Background(), tt.req)

			// Assert
			want := &watcherv1.SubscribeGithubMergeQueueRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)}, SubscriberLife: &watcherv1.WorkspaceLife{},
				Repository: &watcherv1.GithubRepositoryRef{Owner: "ChessCom", Repo: "explanation-engine"}, Branch: tt.branch}
			if got := h.Watcher.last(t); err != nil || !proto.Equal(got, want) {
				t.Fatalf("err %v, passed %v; want %v", err, got, want)
			}
		})
	}
}

func TestSubscribeGithubMergeQueueIsRefusedBeforeTheWatcher(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness) *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest]
		got     func(*agentreplv1.SubscribeGithubMergeQueueError) bool
	}{
		{name: "an origin that is not on github.com", arrange: func(h *harness) *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest] {
			h.Remotes.url = "git@gitlab.com:o/r.git"
			return subscribeOwnQueue()
		}, got: func(e *agentreplv1.SubscribeGithubMergeQueueError) bool {
			return e.GetNotOnGithub().GetOrigin() == "git@gitlab.com:o/r.git"
		}},
		{name: "a closed subscriber", arrange: func(h *harness) *connect.Request[agentreplv1.SubscribeGithubMergeQueueRequest] {
			closeTestWorkspace(h)
			return subscribeNamedQueue(nil)
		}, got: func(e *agentreplv1.SubscribeGithubMergeQueueError) bool { return e.GetSubscriberFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			req := tt.arrange(h)

			// Act
			resp, err := h.Client.SubscribeGithubMergeQueue(context.Background(), req)

			// Assert
			if err != nil || !tt.got(resp.Msg.GetError()) || len(h.Watcher.asked) != 0 {
				t.Fatalf("SubscribeGithubMergeQueue = %v, %v, passed %v; want the refusal and nothing passed", resp, err, h.Watcher.asked)
			}
		})
	}
}

func TestSubscribeGithubMergeQueueFailsWhenTheOriginCannotBeRead(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.SubscribeGithubMergeQueue(context.Background(), subscribeOwnQueue())

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal || len(h.Watcher.asked) != 0 {
		t.Fatalf("SubscribeGithubMergeQueue = %v; want an internal failure and nothing passed", err)
	}
}

func TestSubscribeGithubMergeQueueValidation(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.SubscribeGithubMergeQueueRequest
	}{
		{name: "no repository", req: &agentreplv1.SubscribeGithubMergeQueueRequest{Subscriber: ref()}},
		{name: "a repository missing its owner", req: &agentreplv1.SubscribeGithubMergeQueueRequest{Subscriber: ref(),
			Repository: &agentreplv1.SubscribeGithubMergeQueueRequest_Named{Named: &agentreplv1.GithubRepositoryRef{Repo: "r"}}}},
		{name: "an empty branch", req: subscribeNamedQueue(strPtr(" ")).Msg},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.SubscribeGithubMergeQueue(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
				t.Fatalf("SubscribeGithubMergeQueue = %v; want InvalidArgument and nothing passed", err)
			}
		})
	}
}

func TestUnsubscribeAndListGithubMergeQueuesPassTheResolvedWorkspace(t *testing.T) {
	queue := &agentreplv1.GithubMergeQueueRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: "o", Repo: "r"}, Branch: "main"}
	tests := []struct {
		name string
		act  func(h *harness) error
		want proto.Message
	}{
		{name: "an unsubscribe", act: func(h *harness) error {
			_, err := h.Client.UnsubscribeGithubMergeQueue(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeGithubMergeQueueRequest{Subscriber: ref(), MergeQueue: queue}))
			return err
		}, want: &watcherv1.UnsubscribeGithubMergeQueueRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)},
			MergeQueue: &watcherv1.GithubMergeQueueRef{Repository: &watcherv1.GithubRepositoryRef{Owner: "o", Repo: "r"}, Branch: "main"}}},
		{name: "a list", act: func(h *harness) error {
			_, err := h.Client.ListGithubMergeQueueSubscriptions(context.Background(), connect.NewRequest(&agentreplv1.ListGithubMergeQueueSubscriptionsRequest{Subscriber: ref()}))
			return err
		}, want: &watcherv1.ListGithubMergeQueueSubscriptionsRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)}}},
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

func TestUnsubscribeGithubMergeQueueValidation(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.UnsubscribeGithubMergeQueue(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeGithubMergeQueueRequest{
		Subscriber: ref(), MergeQueue: &agentreplv1.GithubMergeQueueRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: "o", Repo: "r"}}}))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
		t.Fatalf("UnsubscribeGithubMergeQueue = %v; want InvalidArgument for a queue naming no branch", err)
	}
}
