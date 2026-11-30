package watcherpass

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	watcherv1 "agentrepl/proto/watcher/v1"
	"agentrepl/proto/watcher/v1/watcherv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"
)

// fakeRPC is the Watcher's client: the calls a case makes answer from its
// fields, and any other panics on the embedded nil interface.
type fakeRPC struct {
	watcherv1connect.WatcherClient
	err        error
	list       *watcherv1.ListPullRequestSubscriptionsResponse
	slack      *watcherv1.SubscribeSlackThreadResponse
	slackAsked []*watcherv1.SubscribeSlackThreadRequest
	wakes      int
}

func (f *fakeRPC) ListPullRequestSubscriptions(_ context.Context, _ *connect.Request[watcherv1.ListPullRequestSubscriptionsRequest]) (*connect.Response[watcherv1.ListPullRequestSubscriptionsResponse], error) {
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.list), nil
}

func (f *fakeRPC) SubscribeSlackThread(_ context.Context, req *connect.Request[watcherv1.SubscribeSlackThreadRequest]) (*connect.Response[watcherv1.SubscribeSlackThreadResponse], error) {
	f.slackAsked = append(f.slackAsked, req.Msg)
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.slack), nil
}

func (f *fakeRPC) ReconcileFollows(context.Context, *connect.Request[watcherv1.ReconcileFollowsRequest]) (*connect.Response[watcherv1.ReconcileFollowsResponse], error) {
	f.wakes++
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(&watcherv1.ReconcileFollowsResponse{}), nil
}

// fakeRegistry answers the registry's directories, or err.
type fakeRegistry struct {
	workspaces []wsm.Workspace
	err        error
}

func (r *fakeRegistry) ListWorkspaces(context.Context) ([]wsm.Workspace, error) {
	return r.workspaces, r.err
}
func (r *fakeRegistry) ListRepositories(context.Context) ([]wsm.Repository, error) {
	return nil, r.err
}

func newClient(t *testing.T, rpc *fakeRPC, registry *fakeRegistry) (*Client, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	c, err := NewClient(rpc, registry, log)
	if err != nil {
		t.Fatal(err)
	}
	return c, log
}

// oneSubscription is a list answering one subscription of w1 to o/r#7.
func oneSubscription() *watcherv1.ListPullRequestSubscriptionsResponse {
	return &watcherv1.ListPullRequestSubscriptionsResponse{Result: &watcherv1.ListPullRequestSubscriptionsResponse_Success{Success: &watcherv1.ListPullRequestSubscriptionsSuccess{
		Subscriptions: []*watcherv1.ListPullRequestSubscriptionsEntry{{Subscription: &watcherv1.PullRequestSubscription{
			Subscriber: &watcherv1.Workspace{Id: "w1"}, PullRequest: &watcherv1.PullRequestRef{Owner: "o", Repo: "r", Number: 7}}}}}}}
}

func TestNewClientRefusesAMissingCollaborator(t *testing.T) {
	if _, err := NewClient(nil, &fakeRegistry{}, dlog.Nowhere()); err == nil {
		t.Fatal("NewClient accepted no Watcher client")
	}
}

func TestAPassedThroughAnswerIsTheMirrorWithItsDirsFilled(t *testing.T) {
	// Arrange
	c, _ := newClient(t, &fakeRPC{list: oneSubscription()}, &fakeRegistry{workspaces: []wsm.Workspace{{ID: "w1", Dir: "/w1"}}})

	// Act
	got, err := c.ListPullRequestSubscriptions(context.Background(), &watcherv1.ListPullRequestSubscriptionsRequest{})

	// Assert
	subs := got.GetSuccess().GetSubscriptions()
	if err != nil || len(subs) != 1 || subs[0].GetSubscription().GetSubscriber().GetDir() != "/w1" || subs[0].GetSubscription().GetPullRequest().GetNumber() != 7 {
		t.Fatalf("ListPullRequestSubscriptions = %v, %v; want the subscription with its subscriber's dir", got, err)
	}
}

func TestAWatcherThatDoesNotAnswerIsUnavailableAndRecorded(t *testing.T) {
	// Arrange
	c, log := newClient(t, &fakeRPC{err: connect.NewError(connect.CodeUnavailable, errors.New("dial unix: no such file"))}, &fakeRegistry{})

	// Act
	_, err := c.ListPullRequestSubscriptions(context.Background(), &watcherv1.ListPullRequestSubscriptionsRequest{})

	// Assert
	if connect.CodeOf(err) != connect.CodeUnavailable || !errors.Is(err, ErrUnavailable) {
		t.Fatalf("err = %v, want Unavailable naming ErrUnavailable", err)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opClient, Message: "the Watcher service did not answer a passed-through call"})
	if !ok || rec.Context["rpc"] != "ListPullRequestSubscriptions" || rec.Context["cause"] == "" {
		t.Fatalf("records = %+v, want the call recorded with its rpc and cause", log.Records())
	}
}

func TestAnAnswerWhoseDirsCannotBeReadFailsAndIsRecorded(t *testing.T) {
	// Arrange
	c, log := newClient(t, &fakeRPC{list: oneSubscription()}, &fakeRegistry{err: errors.New("disk gone")})

	// Act
	_, err := c.ListPullRequestSubscriptions(context.Background(), &watcherv1.ListPullRequestSubscriptionsRequest{})

	// Assert
	if err == nil {
		t.Fatal("an answer was given with no dirs")
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opClient, Message: "could not read the registry's directories for the Watcher's answer"})
	if !ok || rec.Context["rpc"] != "ListPullRequestSubscriptions" || rec.Context["cause"] != "disk gone" {
		t.Fatalf("records = %+v, want the failure recorded", log.Records())
	}
}

func TestPullRequestSubscriptionsAnswersEachByItsPullRequest(t *testing.T) {
	tests := []struct {
		name    string
		rpc     *fakeRPC
		wantErr bool
		want    int
	}{
		{name: "the Watcher's list", rpc: &fakeRPC{list: oneSubscription()}, want: 1},
		{name: "a refused list", rpc: &fakeRPC{list: &watcherv1.ListPullRequestSubscriptionsResponse{Result: &watcherv1.ListPullRequestSubscriptionsResponse_Error{
			Error: &watcherv1.ListPullRequestSubscriptionsError{}}}}, wantErr: true},
		{name: "a Watcher that does not answer", rpc: &fakeRPC{err: errors.New("down")}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			c, _ := newClient(t, tt.rpc, &fakeRegistry{})

			// Act
			got, err := c.PullRequestSubscriptions(context.Background(), "w1")

			// Assert
			if (err != nil) != tt.wantErr || len(got) != tt.want {
				t.Fatalf("PullRequestSubscriptions = %v, %v; want %d, an error %v", got, err, tt.want, tt.wantErr)
			}
			if tt.want == 1 && got[wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 7}] == nil {
				t.Fatalf("subscriptions = %v, want o/r#7's", got)
			}
		})
	}
}

func TestSubscribeSlackThreadAtCreationSubscribesAsTheCreation(t *testing.T) {
	tests := []struct {
		name    string
		answer  *watcherv1.SubscribeSlackThreadResponse
		wantErr bool
	}{
		{name: "a subscription taken", answer: &watcherv1.SubscribeSlackThreadResponse{Result: &watcherv1.SubscribeSlackThreadResponse_Success{Success: &watcherv1.SubscribeSlackThreadSuccess{}}}},
		{name: "a refused subscription fails the create", answer: &watcherv1.SubscribeSlackThreadResponse{Result: &watcherv1.SubscribeSlackThreadResponse_Error{
			Error: &watcherv1.SubscribeSlackThreadError{}}}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			rpc := &fakeRPC{slack: tt.answer}
			c, _ := newClient(t, rpc, &fakeRegistry{})

			// Act
			err := c.SubscribeSlackThreadAtCreation(context.Background(), wsm.Workspace{ID: "w1", Life: 2}, "https://acme.slack.com/archives/C1/p1", wsm.SlackThreadModeRespond)

			// Assert
			if (err != nil) != tt.wantErr || len(rpc.slackAsked) != 1 {
				t.Fatalf("SubscribeSlackThreadAtCreation = %v, asked %d; want an error %v", err, len(rpc.slackAsked), tt.wantErr)
			}
			asked := rpc.slackAsked[0]
			if asked.GetSubscriber().GetId() != "w1" || asked.GetSubscriberLife().GetNumber() != 2 || asked.GetOrigin().GetCreation() == nil || asked.GetMode().GetRespond() == nil {
				t.Fatalf("asked %v, want w1's creation subscription in respond at life 2", asked)
			}
		})
	}
}

func TestReconcileFollowsWakesTheWatcher(t *testing.T) {
	tests := []struct {
		name    string
		err     error
		wantErr bool
	}{
		{name: "an answered wake"},
		{name: "an unanswered wake", err: errors.New("down"), wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			rpc := &fakeRPC{err: tt.err}
			c, _ := newClient(t, rpc, &fakeRegistry{})

			// Act
			err := c.ReconcileFollows(context.Background())

			// Assert
			if (err != nil) != tt.wantErr || rpc.wakes != 1 {
				t.Fatalf("ReconcileFollows = %v, wakes %d; want one wake, an error %v", err, rpc.wakes, tt.wantErr)
			}
		})
	}
}

func TestSlackModeWatcherSpellsEveryMode(t *testing.T) {
	tests := []struct {
		mode wsm.SlackThreadMode
		arm  func(*watcherv1.SlackThreadMode) bool
	}{
		{mode: wsm.SlackThreadModeListen, arm: func(m *watcherv1.SlackThreadMode) bool { return m.GetListen() != nil }},
		{mode: wsm.SlackThreadModeRespond, arm: func(m *watcherv1.SlackThreadMode) bool { return m.GetRespond() != nil }},
		{mode: wsm.SlackThreadModeInteract, arm: func(m *watcherv1.SlackThreadMode) bool { return m.GetInteract() != nil }},
	}
	for _, tt := range tests {
		t.Run(string(tt.mode), func(t *testing.T) {
			if got := SlackModeWatcher(tt.mode); !tt.arm(got) {
				t.Fatalf("SlackModeWatcher(%q) = %v", tt.mode, got)
			}
		})
	}
}

func TestSlackModeWatcherPanicsOnAnUndeclaredMode(t *testing.T) {
	defer func() {
		if recover() == nil {
			t.Fatal("SlackModeWatcher spelled an undeclared mode")
		}
	}()
	SlackModeWatcher("shout")
}
