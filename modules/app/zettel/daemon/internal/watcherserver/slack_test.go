package watcherserver

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/slackwatch"
	"zettel/daemon/internal/watcherstore"
)

const slackURL = "https://acme.slack.com/archives/C1/p1730000000123456"

func respond() *watcherv1.SlackThreadMode {
	return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Respond{Respond: &watcherv1.SlackThreadModeRespond{}}}
}

func subscribeSlack(r *rig) *connect.Request[watcherv1.SubscribeSlackThreadRequest] {
	return connect.NewRequest(&watcherv1.SubscribeSlackThreadRequest{Subscriber: r.ref(), SubscriberLife: &watcherv1.WorkspaceLife{Number: 2}, ThreadUrl: slackURL, Mode: respond(),
		Origin: &watcherv1.SlackThreadSubscriptionOrigin{Origin: &watcherv1.SlackThreadSubscriptionOrigin_Creation{Creation: &watcherv1.SlackThreadSubscriptionOriginCreation{}}}})
}

func TestSubscribeSlackThreadSubscribesTheNamedWorkspaceInItsLife(t *testing.T) {
	for _, held := range []bool{false, true} {
		t.Run(map[bool]string{false: "a fresh subscription", true: "a held one"}[held], func(t *testing.T) {
			// Arrange
			r := newRig(t)
			r.slack.held = held

			// Act
			resp, err := r.s.SubscribeSlackThread(context.Background(), subscribeSlack(r))

			// Assert
			success := resp.Msg.GetSuccess()
			if err != nil || (success.GetResubscribed() != nil) != held || (success.GetSubscribed() != nil) == held {
				t.Fatalf("SubscribeSlackThread = %v, %v; want held %v", resp, err, held)
			}
			if ws := r.slack.asked[0]; ws.ID != r.ws.ID || ws.Name != "follower" || ws.Life != 2 {
				t.Fatalf("subscribed %+v, want the follower by name at life 2", ws)
			}
		})
	}
}

func TestSubscribeSlackThreadAnswersItsRefusals(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(r *rig) *connect.Request[watcherv1.SubscribeSlackThreadRequest]
		arm     func(*watcherv1.SubscribeSlackThreadError) bool
	}{
		{name: "an unknown subscriber", arrange: func(r *rig) *connect.Request[watcherv1.SubscribeSlackThreadRequest] {
			req := subscribeSlack(r)
			req.Msg.Subscriber = &watcherv1.Workspace{Id: "absent"}
			return req
		}, arm: func(e *watcherv1.SubscribeSlackThreadError) bool { return e.GetUnknownSubscriber() != nil }},
		{name: "an unreachable Slack", arrange: func(r *rig) *connect.Request[watcherv1.SubscribeSlackThreadRequest] {
			r.slack.err = &slackwatch.Refusal{Kind: slackwatch.RefusedUnreachable, Detail: "gns down"}
			return subscribeSlack(r)
		}, arm: func(e *watcherv1.SubscribeSlackThreadError) bool { return e.GetUnreachable().GetDetail() == "gns down" }},
		{name: "a subscriber that closed meanwhile", arrange: func(r *rig) *connect.Request[watcherv1.SubscribeSlackThreadRequest] {
			r.slack.err = watcherstore.ErrSubscriberClosed
			return subscribeSlack(r)
		}, arm: func(e *watcherv1.SubscribeSlackThreadError) bool { return e.GetSubscriberFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			req := tt.arrange(r)

			// Act
			resp, err := r.s.SubscribeSlackThread(context.Background(), req)

			// Assert
			if err != nil || !tt.arm(resp.Msg.GetError()) || !r.refused(opSlack, "SubscribeSlackThread") {
				t.Fatalf("SubscribeSlackThread = %v, %v; want the refusal, recorded", resp, err)
			}
		})
	}
}

func TestSubscribeSlackThreadFailures(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "a refusal no subscribe answers", err: &slackwatch.Refusal{Kind: slackwatch.RefusedListenMode}},
		{name: "a store failure", err: errors.New("disk gone")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			r.slack.err = tt.err

			// Act
			_, err := r.s.SubscribeSlackThread(context.Background(), subscribeSlack(r))

			// Assert
			if connect.CodeOf(err) != connect.CodeInternal || !r.failed(opSlack, "SubscribeSlackThread") {
				t.Fatalf("SubscribeSlackThread = %v; want an internal failure, recorded", err)
			}
		})
	}
}

func TestSlackRequestsTheDaemonShouldHaveRefusedAreInvalid(t *testing.T) {
	tests := []struct {
		name string
		call func(r *rig) error
	}{
		{name: "a link naming no thread", call: func(r *rig) error {
			req := subscribeSlack(r)
			req.Msg.ThreadUrl = "https://example.com"
			_, err := r.s.SubscribeSlackThread(context.Background(), req)
			return err
		}},
		{name: "no origin", call: func(r *rig) error {
			req := subscribeSlack(r)
			req.Msg.Origin = nil
			_, err := r.s.SubscribeSlackThread(context.Background(), req)
			return err
		}},
		{name: "no mode", call: func(r *rig) error {
			_, err := r.s.SetSlackThreadMode(context.Background(), connect.NewRequest(&watcherv1.SetSlackThreadModeRequest{Subscriber: r.ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "a read of no messages", call: func(r *rig) error {
			_, err := r.s.ReadSlackThread(context.Background(), connect.NewRequest(&watcherv1.ReadSlackThreadRequest{Reader: r.ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "an empty post", call: func(r *rig) error {
			_, err := r.s.PostToSlackThread(context.Background(), connect.NewRequest(&watcherv1.PostToSlackThreadRequest{Poster: r.ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "no change", call: func(r *rig) error {
			_, err := r.s.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&watcherv1.UpdateSlackReactionSettingsRequest{}))
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)

			// Act
			err := tt.call(r)

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(r.slack.asked) != 0 {
				t.Fatalf("err = %v, asked %v; want InvalidArgument and nothing asked", err, r.slack.asked)
			}
		})
	}
}

func TestUnsubscribeSlackThreadAnswersWhatWasFound(t *testing.T) {
	for _, ended := range []bool{true, false} {
		t.Run(map[bool]string{true: "a subscription ended", false: "none held"}[ended], func(t *testing.T) {
			// Arrange
			r := newRig(t)
			r.slack.ended = ended

			// Act
			resp, err := r.s.UnsubscribeSlackThread(context.Background(), connect.NewRequest(&watcherv1.UnsubscribeSlackThreadRequest{Subscriber: r.ref(), ThreadUrl: slackURL}))

			// Assert
			if err != nil || (resp.Msg.GetSuccess().GetUnsubscribed() != nil) != ended || (resp.Msg.GetSuccess().GetNotSubscribed() != nil) == ended {
				t.Fatalf("UnsubscribeSlackThread = %v, %v; want ended %v", resp, err, ended)
			}
		})
	}
}

func TestSetSlackThreadModeOfAThreadNotSubscribedIsRefused(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.slack.err = &slackwatch.Refusal{Kind: slackwatch.RefusedNotSubscribed}

	// Act
	resp, err := r.s.SetSlackThreadMode(context.Background(), connect.NewRequest(&watcherv1.SetSlackThreadModeRequest{Subscriber: r.ref(), ThreadUrl: slackURL, Mode: respond()}))

	// Assert
	if err != nil || resp.Msg.GetError().GetNotSubscribed() == nil {
		t.Fatalf("SetSlackThreadMode = %v, %v; want not_subscribed", resp, err)
	}
}

func TestPostToSlackThreadAnswersEachRefusalAsItsArm(t *testing.T) {
	tests := []struct {
		name    string
		refusal *slackwatch.Refusal
		arm     func(*watcherv1.PostToSlackThreadError) bool
	}{
		{name: "not subscribed", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedNotSubscribed}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return e.GetNotSubscribed() != nil }},
		{name: "no emoji prefix", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedNoEmojiPrefix}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return e.GetNoEmojiPrefix() != nil }},
		{name: "a reserved emoji", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedReservedEmoji, Emoji: "eyes"}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return e.GetReservedEmoji().GetEmoji() == "eyes" }},
		{name: "listen mode", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedListenMode}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return e.GetListenMode() != nil }},
		{name: "the post limit", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedPostLimit, Posts: slackwatch.Posts{Made: 5, Limit: 5}}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return e.GetPostLimitReached() != nil }},
		{name: "a secret", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedSecret, Secrets: []string{"token"}}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return len(e.GetSecret().GetKinds()) == 1 }},
		{name: "an unreachable Slack", refusal: &slackwatch.Refusal{Kind: slackwatch.RefusedUnreachable, Detail: "down"}, arm: func(e *watcherv1.PostToSlackThreadError) bool { return e.GetUnreachable().GetDetail() == "down" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)
			r.slack.err = tt.refusal

			// Act
			resp, err := r.s.PostToSlackThread(context.Background(), connect.NewRequest(&watcherv1.PostToSlackThreadRequest{Poster: r.ref(), ThreadUrl: slackURL, Text: ":memo: hi"}))

			// Assert
			if err != nil || !tt.arm(resp.Msg.GetError()) {
				t.Fatalf("PostToSlackThread = %v, %v", resp, err)
			}
		})
	}
}

func TestPostToSlackThreadAnswersThePost(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.slack.ts = "2.2"

	// Act
	resp, err := r.s.PostToSlackThread(context.Background(), connect.NewRequest(&watcherv1.PostToSlackThreadRequest{Poster: r.ref(), ThreadUrl: slackURL, Text: ":memo: hi"}))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetTs() != "2.2" || resp.Msg.GetSuccess().GetPosts().GetMade() != 1 {
		t.Fatalf("PostToSlackThread = %v, %v", resp, err)
	}
}

func TestReadSlackThreadAnswersTheMessages(t *testing.T) {
	// Arrange
	r := newRig(t)
	r.slack.messages = []slackwatch.Message{{TS: "1.2", Author: "alice", Text: "hi"}}

	// Act
	resp, err := r.s.ReadSlackThread(context.Background(), connect.NewRequest(&watcherv1.ReadSlackThreadRequest{Reader: r.ref(), ThreadUrl: slackURL, Limit: 5}))

	// Assert
	if err != nil || len(resp.Msg.GetSuccess().GetMessages()) != 1 {
		t.Fatalf("ReadSlackThread = %v, %v", resp, err)
	}
}

func TestGetSlackStatusAnswersTheLogin(t *testing.T) {
	// Arrange
	r := newRig(t)

	// Act
	resp, err := r.s.GetSlackStatus(context.Background(), connect.NewRequest(&watcherv1.GetSlackStatusRequest{}))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetLogin() == nil {
		t.Fatalf("GetSlackStatus = %v, %v", resp, err)
	}
}

func TestUpdateSlackReactionSettings(t *testing.T) {
	tests := []struct {
		name  string
		req   *watcherv1.UpdateSlackReactionSettingsRequest
		check func(*watcherv1.UpdateSlackReactionSettingsResponse) bool
	}{
		{name: "a watch user", req: &watcherv1.UpdateSlackReactionSettingsRequest{Change: &watcherv1.UpdateSlackReactionSettingsRequest_WatchUser{WatchUser: &watcherv1.SlackReactionWatchUser{UserId: "U7HH4U1J4"}}},
			check: func(r *watcherv1.UpdateSlackReactionSettingsResponse) bool { return r.GetSuccess() != nil }},
		{name: "a repository the daemon forgot", req: &watcherv1.UpdateSlackReactionSettingsRequest{Change: &watcherv1.UpdateSlackReactionSettingsRequest_Repository{Repository: &watcherv1.Repository{Id: "gone"}}},
			check: func(r *watcherv1.UpdateSlackReactionSettingsResponse) bool {
				return r.GetError().GetUnknownRepository() != nil
			}},
		{name: "an unbind of no binding", req: &watcherv1.UpdateSlackReactionSettingsRequest{Change: &watcherv1.UpdateSlackReactionSettingsRequest_Unbind{Unbind: "eyes"}},
			check: func(r *watcherv1.UpdateSlackReactionSettingsResponse) bool {
				return r.GetError().GetNotBound().GetEmoji() == "eyes"
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newRig(t)

			// Act
			resp, err := r.s.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil || !tt.check(resp.Msg) {
				t.Fatalf("UpdateSlackReactionSettings = %v, %v", resp, err)
			}
		})
	}
}
