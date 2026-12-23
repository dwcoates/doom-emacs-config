package watcherserver

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/ghclient"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/watcherstore"
)

func subscribePR(r *rig) *connect.Request[watcherv1.SubscribePullRequestRequest] {
	return connect.NewRequest(&watcherv1.SubscribePullRequestRequest{Subscriber: r.ref(), SubscriberLife: &watcherv1.WorkspaceLife{},
		PullRequest: prwatch.RefProto(prKey), Events: []watcherv1.PullRequestNoticeEvent{watcherv1.PullRequestNoticeEvent_PULL_REQUEST_NOTICE_EVENT_COMMENT}})
}

func TestSubscribePullRequestRecordsTheAnchoredSubscription(t *testing.T) {
	// Arrange
	r := newRig(t)

	// Act
	first, err1 := r.s.SubscribePullRequest(context.Background(), subscribePR(r))
	again, err2 := r.s.SubscribePullRequest(context.Background(), subscribePR(r))

	// Assert
	if err1 != nil || first.Msg.GetSuccess().GetSubscribed().GetSubscription() == nil || first.Msg.GetSuccess().GetStatus().GetTitle() != "Fix it" {
		t.Fatalf("first = %v, %v; want subscribed with the anchored status", first, err1)
	}
	if err2 != nil || again.Msg.GetSuccess().GetResubscribed() == nil {
		t.Fatalf("again = %v, %v; want resubscribed", again, err2)
	}
	subs, err := r.store.WorkspacePullRequestSubscriptions(context.Background(), r.ws.ID)
	if err != nil || len(subs) != 1 || subs[0].Told != "anchored" {
		t.Fatalf("stored %+v, %v; want the anchored subscription", subs, err)
	}
}

func TestSubscribePullRequestAnswersItsRefusals(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, r *rig) *connect.Request[watcherv1.SubscribePullRequestRequest]
		arm     func(*watcherv1.SubscribePullRequestError) bool
	}{
		{name: "a pull request GitHub will not show", arrange: func(_ *testing.T, r *rig) *connect.Request[watcherv1.SubscribePullRequestRequest] {
			r.prs.anchorErr = &ghclient.Failure{Kind: ghclient.KindNotFound, Status: 404}
			return subscribePR(r)
		}, arm: func(e *watcherv1.SubscribePullRequestError) bool {
			return e.GetUnreadable().GetCause().GetNotFound() != nil
		}},
		{name: "a subscriber that closed meanwhile", arrange: func(t *testing.T, r *rig) *connect.Request[watcherv1.SubscribePullRequestRequest] {
			r.close(t)
			return subscribePR(r)
		}, arm: func(e *watcherv1.SubscribePullRequestError) bool { return e.GetSubscriberFinished() != nil }},
		{name: "a subscriber the registry does not hold", arrange: func(_ *testing.T, r *rig) *connect.Request[watcherv1.SubscribePullRequestRequest] {
			req := subscribePR(r)
			req.Msg.Subscriber = &watcherv1.Workspace{Id: "absent"}
			return req
		}, arm: func(e *watcherv1.SubscribePullRequestError) bool { return e.GetUnknownSubscriber() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			req := tt.arrange(t, r)

			// Act
			resp, err := r.s.SubscribePullRequest(context.Background(), req)

			// Assert
			if err != nil || !tt.arm(resp.Msg.GetError()) || !r.refused(opPullRequests, "SubscribePullRequest") {
				t.Fatalf("SubscribePullRequest = %v, %v; want the refusal, recorded", resp, err)
			}
		})
	}
}

func TestSubscribePullRequestToAnEndedPullRequestIsAnAnswer(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.prs.ended = &watcherstore.PullRequestEnd{Merged: true, MergeSHA: "abc"}

	// Act
	resp, err := r.s.SubscribePullRequest(context.Background(), subscribePR(r))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetAlreadyEnded() == nil {
		t.Fatalf("SubscribePullRequest = %v, %v; want already_ended", resp, err)
	}
	if subs, _ := r.store.WorkspacePullRequestSubscriptions(context.Background(), r.ws.ID); len(subs) != 0 {
		t.Fatalf("stored %+v, want nothing", subs)
	}
}

func TestSubscribePullRequestRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name  string
		amend func(*watcherv1.SubscribePullRequestRequest)
	}{
		{name: "no subscriber", amend: func(q *watcherv1.SubscribePullRequestRequest) { q.Subscriber = nil }},
		{name: "no life", amend: func(q *watcherv1.SubscribePullRequestRequest) { q.SubscriberLife = nil }},
		{name: "no pull request", amend: func(q *watcherv1.SubscribePullRequestRequest) { q.PullRequest = nil }},
		{name: "no events", amend: func(q *watcherv1.SubscribePullRequestRequest) { q.Events = nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			req := subscribePR(r)
			tt.amend(req.Msg)

			// Act
			_, err := r.s.SubscribePullRequest(context.Background(), req)

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("SubscribePullRequest = %v, want InvalidArgument", err)
			}
		})
	}
}

func TestUnsubscribeAndListPullRequestSubscriptions(t *testing.T) {
	// Arrange
	r := newRig(t)
	if _, err := r.s.SubscribePullRequest(context.Background(), subscribePR(r)); err != nil {
		t.Fatal(err)
	}
	list := func() int {
		resp, err := r.s.ListPullRequestSubscriptions(context.Background(), connect.NewRequest(&watcherv1.ListPullRequestSubscriptionsRequest{Subscriber: r.ref()}))
		if err != nil {
			t.Fatal(err)
		}
		return len(resp.Msg.GetSuccess().GetSubscriptions())
	}
	unsubscribe := func() *watcherv1.UnsubscribePullRequestSuccess {
		resp, err := r.s.UnsubscribePullRequest(context.Background(), connect.NewRequest(&watcherv1.UnsubscribePullRequestRequest{Subscriber: r.ref(), PullRequest: prwatch.RefProto(prKey)}))
		if err != nil {
			t.Fatal(err)
		}
		return resp.Msg.GetSuccess()
	}

	// Act, Assert
	if n := list(); n != 1 {
		t.Fatalf("listed %d, want the one", n)
	}
	if got := unsubscribe(); got.GetUnsubscribed() == nil {
		t.Fatalf("first unsubscribe = %v, want unsubscribed", got)
	}
	if got := unsubscribe(); got.GetNotSubscribed() == nil {
		t.Fatalf("second unsubscribe = %v, want not_subscribed", got)
	}
	if n := list(); n != 0 {
		t.Fatalf("listed %d, want none", n)
	}
}

func TestCommentOnPullRequestAnswersWhatWasPosted(t *testing.T) {
	tests := []struct {
		name    string
		postErr error
		check   func(*watcherv1.CommentOnPullRequestResponse) bool
	}{
		{name: "a posted comment", check: func(r *watcherv1.CommentOnPullRequestResponse) bool { return r.GetSuccess().GetCommentId() == 9 }},
		{name: "a reply naming no thread", postErr: prwatch.ErrUnknownThread, check: func(r *watcherv1.CommentOnPullRequestResponse) bool { return r.GetError().GetUnknownThread() != nil }},
		{name: "a comment GitHub refused", postErr: errors.New("boom"), check: func(r *watcherv1.CommentOnPullRequestResponse) bool { return r.GetError().GetNotPosted() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			r.prs.posted, r.prs.postErr = prwatch.Posted{ID: 9, URL: "u9"}, tt.postErr

			// Act
			resp, err := r.s.CommentOnPullRequest(context.Background(), connect.NewRequest(&watcherv1.CommentOnPullRequestRequest{Workspace: r.ref(), PullRequest: prwatch.RefProto(prKey),
				Placement: &watcherv1.CommentOnPullRequestRequest_Conversation{Conversation: &watcherv1.CommentOnPullRequestConversation{Markdown: "x"}}}))

			// Assert
			if err != nil || !tt.check(resp.Msg) {
				t.Fatalf("CommentOnPullRequest = %v, %v", resp, err)
			}
		})
	}
}

func TestReconcileFollowsAnswersWhatChanged(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.prs.reconciled = watcherstore.FollowsReconciled{Owned: []watcherstore.FollowChange{{}}, Ended: []watcherstore.FollowChange{{}, {}}}

	// Act
	resp, err := r.s.ReconcileFollows(context.Background(), connect.NewRequest(&watcherv1.ReconcileFollowsRequest{}))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetTaken() != 1 || resp.Msg.GetSuccess().GetEnded() != 2 {
		t.Fatalf("ReconcileFollows = %v, %v", resp, err)
	}
}

func TestAFailedReconcileFails(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.prs.reconErr = errors.New("disk gone")

	// Act
	_, err := r.s.ReconcileFollows(context.Background(), connect.NewRequest(&watcherv1.ReconcileFollowsRequest{}))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("ReconcileFollows = %v, want an internal failure", err)
	}
}
