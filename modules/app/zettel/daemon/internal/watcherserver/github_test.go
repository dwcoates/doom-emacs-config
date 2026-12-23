package watcherserver

import (
	"context"
	"testing"

	"connectrpc.com/connect"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/ghclient"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/watcherstore"
)

var runKey = watcherstore.GithubWorkflowRunKey{Owner: "o", Repo: "r", RunID: 43}

func subscribeQueue(r *rig) *connect.Request[watcherv1.SubscribeGithubMergeQueueRequest] {
	return connect.NewRequest(&watcherv1.SubscribeGithubMergeQueueRequest{Subscriber: r.ref(), SubscriberLife: &watcherv1.WorkspaceLife{},
		Repository: &watcherv1.GithubRepositoryRef{Owner: "o", Repo: "r"}})
}

func subscribeRun(r *rig) *connect.Request[watcherv1.SubscribeGithubWorkflowRunRequest] {
	return connect.NewRequest(&watcherv1.SubscribeGithubWorkflowRunRequest{Subscriber: r.ref(), SubscriberLife: &watcherv1.WorkspaceLife{}, Run: prwatch.RunRefProto(runKey)})
}

func TestSubscribeGithubMergeQueueRecordsTheAnchoredSubscription(t *testing.T) {
	// Arrange
	r := newRig(t)

	// Act
	resp, err := r.s.SubscribeGithubMergeQueue(context.Background(), subscribeQueue(r))

	// Assert
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("SubscribeGithubMergeQueue = %v, %v; want success", resp, err)
	}
	subs, err := r.store.WorkspaceGithubMergeQueueSubscriptions(context.Background(), r.ws.ID)
	if err != nil || len(subs) != 1 || subs[0].Queue.Branch != "main" {
		t.Fatalf("stored %+v, %v; want the default branch's queue", subs, err)
	}
}

func TestSubscribeGithubMergeQueueAnswersItsRefusals(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, r *rig)
		arm     func(*watcherv1.SubscribeGithubMergeQueueError) bool
	}{
		{name: "a queue GitHub will not show", arrange: func(_ *testing.T, r *rig) {
			r.prs.queueErr = &ghclient.Failure{Kind: ghclient.KindUnreachable, Message: "down"}
		}, arm: func(e *watcherv1.SubscribeGithubMergeQueueError) bool { return e.GetUnreadable() != nil }},
		{name: "a closed subscriber", arrange: func(t *testing.T, r *rig) { r.close(t) },
			arm: func(e *watcherv1.SubscribeGithubMergeQueueError) bool { return e.GetSubscriberFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			tt.arrange(t, r)

			// Act
			resp, err := r.s.SubscribeGithubMergeQueue(context.Background(), subscribeQueue(r))

			// Assert
			if err != nil || !tt.arm(resp.Msg.GetError()) || !r.refused(opMergeQueues, "SubscribeGithubMergeQueue") {
				t.Fatalf("SubscribeGithubMergeQueue = %v, %v; want the refusal, recorded", resp, err)
			}
		})
	}
}

func TestUnsubscribeAndListGithubMergeQueues(t *testing.T) {
	// Arrange
	r := newRig(t)
	if _, err := r.s.SubscribeGithubMergeQueue(context.Background(), subscribeQueue(r)); err != nil {
		t.Fatal(err)
	}
	queue := &watcherv1.GithubMergeQueueRef{Repository: &watcherv1.GithubRepositoryRef{Owner: "o", Repo: "r"}, Branch: "main"}

	// Act
	listed, err1 := r.s.ListGithubMergeQueueSubscriptions(context.Background(), connect.NewRequest(&watcherv1.ListGithubMergeQueueSubscriptionsRequest{Subscriber: r.ref()}))
	ended, err2 := r.s.UnsubscribeGithubMergeQueue(context.Background(), connect.NewRequest(&watcherv1.UnsubscribeGithubMergeQueueRequest{Subscriber: r.ref(), MergeQueue: queue}))
	again, err3 := r.s.UnsubscribeGithubMergeQueue(context.Background(), connect.NewRequest(&watcherv1.UnsubscribeGithubMergeQueueRequest{Subscriber: r.ref(), MergeQueue: queue}))

	// Assert
	if err1 != nil || len(listed.Msg.GetSuccess().GetSubscriptions()) != 1 {
		t.Fatalf("listed %v, %v; want the one", listed, err1)
	}
	if err2 != nil || ended.Msg.GetSuccess().GetUnsubscribed() == nil || err3 != nil || again.Msg.GetSuccess().GetNotSubscribed() == nil {
		t.Fatalf("unsubscribes = %v (%v), %v (%v); want ended then none held", ended, err2, again, err3)
	}
}

func TestSubscribeGithubWorkflowRunToAnUnfinishedRunSubscribes(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.prs.run = prwatch.Run{Name: "release", Status: "in_progress", ReadAt: instant}

	// Act
	first, err1 := r.s.SubscribeGithubWorkflowRun(context.Background(), subscribeRun(r))
	again, err2 := r.s.SubscribeGithubWorkflowRun(context.Background(), subscribeRun(r))

	// Assert
	if err1 != nil || first.Msg.GetSuccess().GetSubscribed() == nil || err2 != nil || again.Msg.GetSuccess().GetAlreadySubscribed() == nil {
		t.Fatalf("subscribes = %v (%v), %v (%v); want subscribed then already subscribed", first, err1, again, err2)
	}
	if r.prs.wakes != 0 {
		t.Fatalf("woke %d, want no wake for an unfinished run", r.prs.wakes)
	}
}

func TestSubscribeGithubWorkflowRunToAFinishedRunOwesItsNoticeAtOnce(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.prs.run = prwatch.Run{Name: "release", Status: "completed", Conclusion: "success", ReadAt: instant}

	// Act
	resp, err := r.s.SubscribeGithubWorkflowRun(context.Background(), subscribeRun(r))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetAlreadyCompleted() == nil || r.prs.wakes != 1 {
		t.Fatalf("SubscribeGithubWorkflowRun = %v, %v, wakes %d; want already completed and one wake", resp, err, r.prs.wakes)
	}
	owed, err := r.store.OwedGithubWorkflowRunNotices(context.Background())
	if err != nil || len(owed) != 1 {
		t.Fatalf("owed %+v, %v; want the completion", owed, err)
	}
}

func TestSubscribeGithubWorkflowRunAnswersItsRefusals(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, r *rig)
		arm     func(*watcherv1.SubscribeGithubWorkflowRunError) bool
	}{
		{name: "a run GitHub will not show", arrange: func(_ *testing.T, r *rig) {
			r.prs.runErr = &ghclient.Failure{Kind: ghclient.KindNotFound, Status: 404}
		}, arm: func(e *watcherv1.SubscribeGithubWorkflowRunError) bool { return e.GetUnreadable() != nil }},
		{name: "a closed subscriber", arrange: func(t *testing.T, r *rig) {
			r.prs.run = prwatch.Run{Status: "queued", ReadAt: instant}
			r.close(t)
		}, arm: func(e *watcherv1.SubscribeGithubWorkflowRunError) bool { return e.GetSubscriberFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			tt.arrange(t, r)

			// Act
			resp, err := r.s.SubscribeGithubWorkflowRun(context.Background(), subscribeRun(r))

			// Assert
			if err != nil || !tt.arm(resp.Msg.GetError()) || !r.refused(opWorkflowRuns, "SubscribeGithubWorkflowRun") {
				t.Fatalf("SubscribeGithubWorkflowRun = %v, %v; want the refusal, recorded", resp, err)
			}
		})
	}
}

func TestUnsubscribeAndListGithubWorkflowRuns(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.prs.run = prwatch.Run{Status: "queued", ReadAt: instant}
	if _, err := r.s.SubscribeGithubWorkflowRun(context.Background(), subscribeRun(r)); err != nil {
		t.Fatal(err)
	}

	// Act
	listed, err1 := r.s.ListGithubWorkflowRunSubscriptions(context.Background(), connect.NewRequest(&watcherv1.ListGithubWorkflowRunSubscriptionsRequest{Subscriber: r.ref()}))
	ended, err2 := r.s.UnsubscribeGithubWorkflowRun(context.Background(), connect.NewRequest(&watcherv1.UnsubscribeGithubWorkflowRunRequest{Subscriber: r.ref(), Run: prwatch.RunRefProto(runKey)}))

	// Assert
	if err1 != nil || len(listed.Msg.GetSuccess().GetSubscriptions()) != 1 || err2 != nil || ended.Msg.GetSuccess().GetUnsubscribed() == nil {
		t.Fatalf("listed %v (%v), ended %v (%v)", listed, err1, ended, err2)
	}
}
