package server

import (
	"context"
	"strings"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/features"
	"agent-repld/internal/wsm"
)

const slackURL = "https://acme.slack.com/archives/C1/p1730000000123456"

func respond() *agentreplv1.SlackThreadMode {
	return &agentreplv1.SlackThreadMode{Mode: &agentreplv1.SlackThreadMode_Respond{Respond: &agentreplv1.SlackThreadModeRespond{}}}
}

// watcherRespond is respond() as the Watcher names it.
func watcherRespond() *watcherv1.SlackThreadMode {
	return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Respond{Respond: &watcherv1.SlackThreadModeRespond{}}}
}

// testWatcherWorkspace is the harness's workspace as the Watcher names it.
func testWatcherWorkspace() *watcherv1.Workspace {
	return &watcherv1.Workspace{Id: string(testWorkspaceID)}
}

func TestSlackRpcsPassTheResolvedRequestToTheWatcher(t *testing.T) {
	limit := uint32(5)
	tests := []struct {
		name string
		act  func(h *harness) error
		want proto.Message
	}{
		{name: "a subscribe", act: func(h *harness) error {
			_, err := h.Client.SubscribeSlackThread(context.Background(), connect.NewRequest(&agentreplv1.SubscribeSlackThreadRequest{Subscriber: ref(), ThreadUrl: slackURL, Mode: respond()}))
			return err
		}, want: &watcherv1.SubscribeSlackThreadRequest{Subscriber: testWatcherWorkspace(), SubscriberLife: &watcherv1.WorkspaceLife{}, ThreadUrl: slackURL, Mode: watcherRespond(),
			Origin: &watcherv1.SlackThreadSubscriptionOrigin{Origin: &watcherv1.SlackThreadSubscriptionOrigin_Requested{Requested: &watcherv1.SlackThreadSubscriptionOriginRequested{}}}}},
		{name: "an unsubscribe", act: func(h *harness) error {
			_, err := h.Client.UnsubscribeSlackThread(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeSlackThreadRequest{Subscriber: ref(), ThreadUrl: slackURL}))
			return err
		}, want: &watcherv1.UnsubscribeSlackThreadRequest{Subscriber: testWatcherWorkspace(), ThreadUrl: slackURL}},
		{name: "a mode change", act: func(h *harness) error {
			_, err := h.Client.SetSlackThreadMode(context.Background(), connect.NewRequest(&agentreplv1.SetSlackThreadModeRequest{Subscriber: ref(), ThreadUrl: slackURL, Mode: respond()}))
			return err
		}, want: &watcherv1.SetSlackThreadModeRequest{Subscriber: testWatcherWorkspace(), ThreadUrl: slackURL, Mode: watcherRespond()}},
		{name: "a list of one workspace's", act: func(h *harness) error {
			_, err := h.Client.ListSlackThreadSubscriptions(context.Background(), connect.NewRequest(&agentreplv1.ListSlackThreadSubscriptionsRequest{Subscriber: ref()}))
			return err
		}, want: &watcherv1.ListSlackThreadSubscriptionsRequest{Subscriber: testWatcherWorkspace()}},
		{name: "a list of every one", act: func(h *harness) error {
			_, err := h.Client.ListSlackThreadSubscriptions(context.Background(), connect.NewRequest(&agentreplv1.ListSlackThreadSubscriptionsRequest{}))
			return err
		}, want: &watcherv1.ListSlackThreadSubscriptionsRequest{}},
		{name: "a read with the default limit", act: func(h *harness) error {
			_, err := h.Client.ReadSlackThread(context.Background(), connect.NewRequest(&agentreplv1.ReadSlackThreadRequest{Reader: ref(), ThreadUrl: slackURL}))
			return err
		}, want: &watcherv1.ReadSlackThreadRequest{Reader: testWatcherWorkspace(), ThreadUrl: slackURL, Limit: defaultSlackReadLimit}},
		{name: "a read with its own limit", act: func(h *harness) error {
			_, err := h.Client.ReadSlackThread(context.Background(), connect.NewRequest(&agentreplv1.ReadSlackThreadRequest{Reader: ref(), ThreadUrl: slackURL, Limit: &limit}))
			return err
		}, want: &watcherv1.ReadSlackThreadRequest{Reader: testWatcherWorkspace(), ThreadUrl: slackURL, Limit: 5}},
		{name: "a post", act: func(h *harness) error {
			_, err := h.Client.PostToSlackThread(context.Background(), connect.NewRequest(&agentreplv1.PostToSlackThreadRequest{Poster: ref(), ThreadUrl: slackURL, Text: "hi"}))
			return err
		}, want: &watcherv1.PostToSlackThreadRequest{Poster: testWatcherWorkspace(), ThreadUrl: slackURL, Text: "hi"}},
		{name: "a status read", act: func(h *harness) error {
			_, err := h.Client.GetSlackStatus(context.Background(), connect.NewRequest(&agentreplv1.GetSlackStatusRequest{}))
			return err
		}, want: &watcherv1.GetSlackStatusRequest{}},
		{name: "a watch user change", act: func(h *harness) error {
			_, err := h.Client.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&agentreplv1.UpdateSlackReactionSettingsRequest{
				Change: &agentreplv1.UpdateSlackReactionSettingsRequest_WatchUser{WatchUser: &agentreplv1.SlackReactionWatchUser{UserId: "U7HH4U1J4"}}}))
			return err
		}, want: &watcherv1.UpdateSlackReactionSettingsRequest{Change: &watcherv1.UpdateSlackReactionSettingsRequest_WatchUser{WatchUser: &watcherv1.SlackReactionWatchUser{UserId: "U7HH4U1J4"}}}},
		{name: "an unbind", act: func(h *harness) error {
			_, err := h.Client.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&agentreplv1.UpdateSlackReactionSettingsRequest{
				Change: &agentreplv1.UpdateSlackReactionSettingsRequest_Unbind{Unbind: "agent-ack"}}))
			return err
		}, want: &watcherv1.UpdateSlackReactionSettingsRequest{Change: &watcherv1.UpdateSlackReactionSettingsRequest_Unbind{Unbind: "agent-ack"}}},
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

func TestSubscribeSlackThreadRefusesAClosedSubscriberBeforeTheWatcher(t *testing.T) {
	// Arrange
	h := newHarness(t)
	closeTestWorkspace(h)

	// Act
	resp, err := h.Client.SubscribeSlackThread(context.Background(), connect.NewRequest(&agentreplv1.SubscribeSlackThreadRequest{Subscriber: ref(), ThreadUrl: slackURL, Mode: respond()}))

	// Assert
	if err != nil || resp.Msg.GetError().GetSubscriberFinished() == nil || len(h.Watcher.asked) != 0 {
		t.Fatalf("SubscribeSlackThread = %v, %v, passed %v; want subscriber_finished and nothing passed", resp, err, h.Watcher.asked)
	}
}

func TestAWatcherThatDoesNotAnswerFailsTheSlackRpcs(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Watcher.err = connect.NewError(connect.CodeUnavailable, nil)

	// Act
	_, err := h.Client.GetSlackStatus(context.Background(), connect.NewRequest(&agentreplv1.GetSlackStatusRequest{}))

	// Assert
	if connect.CodeOf(err) != connect.CodeUnavailable {
		t.Fatalf("GetSlackStatus = %v, want the Watcher's unavailable passed through", err)
	}
}

func TestSlackRequestsAreValidated(t *testing.T) {
	tests := []struct {
		name string
		call func(h *harness) error
	}{
		{name: "a link that is no Slack link", call: func(h *harness) error {
			_, err := h.Client.SubscribeSlackThread(context.Background(), connect.NewRequest(&agentreplv1.SubscribeSlackThreadRequest{Subscriber: ref(), ThreadUrl: "https://example.com", Mode: respond()}))
			return err
		}},
		{name: "no mode", call: func(h *harness) error {
			_, err := h.Client.SetSlackThreadMode(context.Background(), connect.NewRequest(&agentreplv1.SetSlackThreadModeRequest{Subscriber: ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "an empty post", call: func(h *harness) error {
			_, err := h.Client.PostToSlackThread(context.Background(), connect.NewRequest(&agentreplv1.PostToSlackThreadRequest{Poster: ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "a read past its bound", call: func(h *harness) error {
			n := uint32(500)
			_, err := h.Client.ReadSlackThread(context.Background(), connect.NewRequest(&agentreplv1.ReadSlackThreadRequest{Reader: ref(), ThreadUrl: slackURL, Limit: &n}))
			return err
		}},
		{name: "a malformed watch user", call: func(h *harness) error {
			_, err := h.Client.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&agentreplv1.UpdateSlackReactionSettingsRequest{
				Change: &agentreplv1.UpdateSlackReactionSettingsRequest_WatchUser{WatchUser: &agentreplv1.SlackReactionWatchUser{UserId: "dodge"}}}))
			return err
		}},
		{name: "a binding with no thread arm", call: func(h *harness) error {
			_, err := h.Client.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&agentreplv1.UpdateSlackReactionSettingsRequest{
				Change: &agentreplv1.UpdateSlackReactionSettingsRequest_Bind{Bind: &agentreplv1.SlackReactionBinding{Emoji: "agent-ack", Action: &agentreplv1.SlackReactionAction{}}}}))
			return err
		}},
		{name: "no change", call: func(h *harness) error {
			_, err := h.Client.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&agentreplv1.UpdateSlackReactionSettingsRequest{}))
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			err := tt.call(h)

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Watcher.asked) != 0 {
				t.Fatalf("err = %v, passed %v; want InvalidArgument and nothing passed", err, h.Watcher.asked)
			}
		})
	}
}

// TestSlackSubscribeOf pins the mode a create subscribes in, including a
// create no Slack message started, which carries no origin at all.
func TestSlackSubscribeOf(t *testing.T) {
	for _, tc := range []struct {
		name   string
		origin *agentreplv1.CreateWorkspaceSlackOrigin
		want   wsm.SlackThreadMode
	}{
		{name: "no Slack origin", origin: nil, want: ""},
		{name: "an origin asking no subscription", origin: &agentreplv1.CreateWorkspaceSlackOrigin{ThreadUrl: slackURL}, want: ""},
		{name: "an origin subscribing in respond", origin: &agentreplv1.CreateWorkspaceSlackOrigin{ThreadUrl: slackURL, Subscribe: respond()}, want: wsm.SlackThreadModeRespond},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := slackSubscribeOf(tc.origin)

			// Assert
			if got != tc.want {
				t.Errorf("slackSubscribeOf = %q, want %q", got, tc.want)
			}
		})
	}
}

// TestSlackSubscribeOfPanicsOnAModelessSubscription pins that a subscription
// validation let through with no mode fails hard rather than subscribing in none.
func TestSlackSubscribeOfPanicsOnAModelessSubscription(t *testing.T) {
	// Arrange
	origin := &agentreplv1.CreateWorkspaceSlackOrigin{ThreadUrl: slackURL, Subscribe: &agentreplv1.SlackThreadMode{}}
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("slackSubscribeOf returned for a subscription naming no mode, want a panic")
		}
	}()

	// Act
	slackSubscribeOf(origin)
}

func TestEverySlackRpcIsRefusedWhileTheSlackFeaturesAreOff(t *testing.T) {
	tests := []struct {
		name     string
		act      func(h *harness) error
		reported string
	}{
		{name: "a subscribe", reported: "following the Slack thread " + slackURL, act: func(h *harness) error {
			_, err := h.Client.SubscribeSlackThread(context.Background(), connect.NewRequest(&agentreplv1.SubscribeSlackThreadRequest{Subscriber: ref(), ThreadUrl: slackURL, Mode: respond()}))
			return err
		}},
		{name: "an unsubscribe", act: func(h *harness) error {
			_, err := h.Client.UnsubscribeSlackThread(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeSlackThreadRequest{Subscriber: ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "a mode change", reported: "changing how the Slack thread " + slackURL + " is followed", act: func(h *harness) error {
			_, err := h.Client.SetSlackThreadMode(context.Background(), connect.NewRequest(&agentreplv1.SetSlackThreadModeRequest{Subscriber: ref(), ThreadUrl: slackURL, Mode: respond()}))
			return err
		}},
		{name: "a list", act: func(h *harness) error {
			_, err := h.Client.ListSlackThreadSubscriptions(context.Background(), connect.NewRequest(&agentreplv1.ListSlackThreadSubscriptionsRequest{}))
			return err
		}},
		{name: "a read", reported: "reading the Slack thread " + slackURL, act: func(h *harness) error {
			_, err := h.Client.ReadSlackThread(context.Background(), connect.NewRequest(&agentreplv1.ReadSlackThreadRequest{Reader: ref(), ThreadUrl: slackURL}))
			return err
		}},
		{name: "a post", reported: "posting to the Slack thread " + slackURL, act: func(h *harness) error {
			_, err := h.Client.PostToSlackThread(context.Background(), connect.NewRequest(&agentreplv1.PostToSlackThreadRequest{Poster: ref(), ThreadUrl: slackURL, Text: "hi"}))
			return err
		}},
		{name: "a status read", act: func(h *harness) error {
			_, err := h.Client.GetSlackStatus(context.Background(), connect.NewRequest(&agentreplv1.GetSlackStatusRequest{}))
			return err
		}},
		{name: "a reaction settings change", act: func(h *harness) error {
			_, err := h.Client.UpdateSlackReactionSettings(context.Background(), connect.NewRequest(&agentreplv1.UpdateSlackReactionSettingsRequest{
				Change: &agentreplv1.UpdateSlackReactionSettingsRequest_Unbind{Unbind: "agent-ack"}}))
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, func(d *Deps) { d.Features = features.Set{Chesscom: true} })

			// Act
			err := tt.act(h)

			// Assert
			if err == nil || !strings.Contains(err.Error(), features.EnvSlack) {
				t.Fatalf("err = %v, want the refusal naming %s", err, features.EnvSlack)
			}
			if len(h.Watcher.asked) != 0 {
				t.Fatalf("passed %v to the Watcher, want nothing", h.Watcher.asked)
			}
			got := h.Configuration.Of(testWorkspaceID)
			if tt.reported == "" {
				if len(got) != 0 {
					t.Fatalf("reported %v, want nothing for a verb that asks nothing of Slack", got)
				}
				return
			}
			if len(got) != 1 || got[0].GetSlackFeatures().GetRefused() != tt.reported {
				t.Fatalf("reported %v, want the Slack features naming %q", got, tt.reported)
			}
		})
	}
}
