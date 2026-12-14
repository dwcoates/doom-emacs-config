package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/wsm"
)

var (
	testRun    = wsm.GithubWorkflowRunKey{Owner: "ChessCom", Repo: "explanation-engine", RunID: 43771255095}
	testRunURL = "https://github.com/ChessCom/explanation-engine/actions/runs/43771255095"
	testRunRef = &agentreplv1.GithubWorkflowRunRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: testRun.Owner, Repo: testRun.Repo}, RunId: testRun.RunID}
)

func subscribeRunURL(url string) *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest] {
	return connect.NewRequest(&agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(), Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_Url{Url: url}})
}

func TestSubscribeGithubWorkflowRunPassesTheResolvedRun(t *testing.T) {
	tests := []struct {
		name   string
		req    *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest]
		origin string
	}{
		{name: "a run named by its address", req: subscribeRunURL(testRunURL)},
		{name: "a run named exactly", req: connect.NewRequest(&agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(),
			Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_Named{Named: testRunRef}})},
		{name: "a run of the subscriber's own repository", req: connect.NewRequest(&agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(),
			Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_InSubscribersRepository{InSubscribersRepository: &agentreplv1.SubscribeGithubWorkflowRunInSubscribersRepository{RunId: testRun.RunID}}}),
			origin: "https://github.com/ChessCom/explanation-engine.git"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Remotes.url = tt.origin

			// Act
			_, err := h.Client.SubscribeGithubWorkflowRun(context.Background(), tt.req)

			// Assert
			want := &watcherv1.SubscribeGithubWorkflowRunRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)}, SubscriberLife: &watcherv1.WorkspaceLife{},
				Run: &watcherv1.GithubWorkflowRunRef{Repository: &watcherv1.GithubRepositoryRef{Owner: testRun.Owner, Repo: testRun.Repo}, RunId: testRun.RunID}}
			if got := h.Watcher.last(t); err != nil || !proto.Equal(got, want) {
				t.Fatalf("err %v, passed %v; want %v", err, got, want)
			}
		})
	}
}

func TestSubscribeGithubWorkflowRunIsRefusedBeforeTheWatcher(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness) *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest]
		got     func(*agentreplv1.SubscribeGithubWorkflowRunError) bool
	}{
		{name: "an address that names no run", arrange: func(*harness) *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest] {
			return subscribeRunURL("https://github.com/ChessCom/explanation-engine/pull/1")
		}, got: func(e *agentreplv1.SubscribeGithubWorkflowRunError) bool { return e.GetUnparsable() != nil }},
		{name: "an origin that is not on github.com", arrange: func(h *harness) *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest] {
			h.Remotes.url = "git@gitlab.com:o/r.git"
			return connect.NewRequest(&agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(),
				Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_InSubscribersRepository{InSubscribersRepository: &agentreplv1.SubscribeGithubWorkflowRunInSubscribersRepository{RunId: 1}}})
		}, got: func(e *agentreplv1.SubscribeGithubWorkflowRunError) bool {
			return e.GetNotOnGithub().GetOrigin() == "git@gitlab.com:o/r.git"
		}},
		{name: "a closed subscriber", arrange: func(h *harness) *connect.Request[agentreplv1.SubscribeGithubWorkflowRunRequest] {
			closeTestWorkspace(h)
			return subscribeRunURL(testRunURL)
		}, got: func(e *agentreplv1.SubscribeGithubWorkflowRunError) bool { return e.GetSubscriberFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			req := tt.arrange(h)

			// Act
			resp, err := h.Client.SubscribeGithubWorkflowRun(context.Background(), req)

			// Assert
			if err != nil || !tt.got(resp.Msg.GetError()) || len(h.Watcher.asked) != 0 {
				t.Fatalf("SubscribeGithubWorkflowRun = %v, %v, passed %v; want the refusal and nothing passed", resp, err, h.Watcher.asked)
			}
		})
	}
}

func TestSubscribeGithubWorkflowRunValidation(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.SubscribeGithubWorkflowRunRequest
	}{
		{name: "no run", req: &agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref()}},
		{name: "an empty address", req: &agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(), Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_Url{}}},
		{name: "a named run missing its id", req: &agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(),
			Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_Named{Named: &agentreplv1.GithubWorkflowRunRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: "o", Repo: "r"}}}}},
		{name: "an own-repository run missing its id", req: &agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: ref(),
			Run: &agentreplv1.SubscribeGithubWorkflowRunRequest_InSubscribersRepository{InSubscribersRepository: &agentreplv1.SubscribeGithubWorkflowRunInSubscribersRepository{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.SubscribeGithubWorkflowRun(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
				t.Fatalf("SubscribeGithubWorkflowRun = %v; want InvalidArgument and nothing passed", err)
			}
		})
	}
}

func TestUnsubscribeAndListGithubWorkflowRunsPassTheResolvedWorkspace(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness) error
		want proto.Message
	}{
		{name: "an unsubscribe", act: func(h *harness) error {
			_, err := h.Client.UnsubscribeGithubWorkflowRun(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeGithubWorkflowRunRequest{Subscriber: ref(), Run: testRunRef}))
			return err
		}, want: &watcherv1.UnsubscribeGithubWorkflowRunRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)},
			Run: &watcherv1.GithubWorkflowRunRef{Repository: &watcherv1.GithubRepositoryRef{Owner: testRun.Owner, Repo: testRun.Repo}, RunId: testRun.RunID}}},
		{name: "a list", act: func(h *harness) error {
			_, err := h.Client.ListGithubWorkflowRunSubscriptions(context.Background(), connect.NewRequest(&agentreplv1.ListGithubWorkflowRunSubscriptionsRequest{Subscriber: ref()}))
			return err
		}, want: &watcherv1.ListGithubWorkflowRunSubscriptionsRequest{Subscriber: &watcherv1.Workspace{Id: string(testWorkspaceID)}}},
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

func TestUnsubscribeGithubWorkflowRunValidation(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.UnsubscribeGithubWorkflowRun(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeGithubWorkflowRunRequest{
		Subscriber: ref(), Run: &agentreplv1.GithubWorkflowRunRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: "o", Repo: "r"}}}))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
		t.Fatalf("UnsubscribeGithubWorkflowRun = %v; want InvalidArgument for a run naming no id", err)
	}
}
