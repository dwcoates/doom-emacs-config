//go:build integration

package integration

import (
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/integration/harness"
)

// subscribeEvery subscribes WS's agent to every repository's merge queue.
func subscribeEvery(t *testing.T, d *harness.Daemon, ws *workspacev1.WorkspaceRef) *agentreplv1.SubscribeMergeQueueResponse {
	t.Helper()
	resp, err := d.Client().SubscribeMergeQueue(d.Ctx(), connect.NewRequest(&agentreplv1.SubscribeMergeQueueRequest{Subscriber: ws}))
	if err != nil {
		t.Fatalf("SubscribeMergeQueue = error %v", err)
	}
	return resp.Msg
}

// unsubscribeEvery ends WS's every-repository subscription.
func unsubscribeEvery(t *testing.T, d *harness.Daemon, ws *workspacev1.WorkspaceRef) *agentreplv1.UnsubscribeMergeQueueResponse {
	t.Helper()
	resp, err := d.Client().UnsubscribeMergeQueue(d.Ctx(), connect.NewRequest(&agentreplv1.UnsubscribeMergeQueueRequest{Subscriber: ws}))
	if err != nil {
		t.Fatalf("UnsubscribeMergeQueue = error %v", err)
	}
	return resp.Msg
}

// A SUBSCRIPTION IS DURABLE: a landing's own deploy restarts the daemon, so a
// subscription a restart dropped would end at the change it exists to report.
func TestAMergeQueueSubscriptionSurvivesADaemonRestart(t *testing.T) {
	t.Parallel()
	// Arrange: a subscription taken on one daemon, which then stops.
	d := newDaemon(t, harness.Opts{DurableState: true})
	repo := harness.NewRepo(t)
	ws := harness.Register(t, d, worktreeOf(t, repo, "subscriber"))
	if got := subscribeEvery(t, d, ws); got.GetSuccess() == nil {
		t.Fatalf("subscribe = %v, want success", got)
	}
	d.Stop()

	// Act: the next daemon on the same state ends it.
	nd := harness.StartDaemon(t, harness.Opts{StateDir: d.StateDir})
	first := unsubscribeEvery(t, nd, ws)
	second := unsubscribeEvery(t, nd, ws)

	// Assert: the subscription was still standing, and only once.
	if first.GetSuccess().GetUnsubscribed() == nil {
		t.Fatalf("unsubscribe after the restart = %v, want unsubscribed: the subscription survived", first)
	}
	if second.GetSuccess().GetNotSubscribed() == nil {
		t.Fatalf("second unsubscribe = %v, want not_subscribed", second)
	}
}

// A SUBSCRIPTION ENDS WITH ITS WORKSPACE'S FINISH, and a finished workspace
// cannot take one.
func TestFinishingAWorkspaceEndsItsMergeQueueSubscription(t *testing.T) {
	t.Parallel()
	// Arrange.
	d := canonicalView(t)
	repo := harness.NewRepo(t)
	ws := harness.Register(t, d, worktreeOf(t, repo, "subscriber"))
	if got := subscribeEvery(t, d, ws); got.GetSuccess() == nil {
		t.Fatalf("subscribe = %v, want success", got)
	}

	// Act.
	resp, err := d.Client().FinishWorkspace(d.Ctx(), connect.NewRequest(deliveredFinish(ws, false)))
	if err != nil || resp.Msg.GetSuccess().GetFinished() == nil {
		t.Fatalf("FinishWorkspace = (%v, %v), want finished", resp, err)
	}

	// Assert.
	if got := unsubscribeEvery(t, d, ws); got.GetSuccess().GetNotSubscribed() == nil {
		t.Fatalf("unsubscribe after the finish = %v, want not_subscribed: the finish ended it", got)
	}
	if got := subscribeEvery(t, d, ws); got.GetError().GetSubscriberFinished() == nil {
		t.Fatalf("subscribe while finished = %v, want subscriber_finished", got)
	}
}
