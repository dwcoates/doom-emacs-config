package server

import (
	"context"
	"fmt"
	"regexp"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/features"
	"agent-repld/internal/ids"
	"agent-repld/internal/slacklink"
	"agent-repld/internal/watcherpass"
	"agent-repld/internal/watchkeys"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// The agent API's Slack follows: a workspace's subscription to a Slack
// thread, its mode, its posts, a read of a thread, the Slack status, and the
// reaction initiator's settings. Each is the Watcher's (watcherpass.Client):
// the daemon validates the request, resolves the caller's references, and
// answers the Watcher's answer.

// The read's bounds (agentrepl.v1.ReadSlackThreadRequest.limit).
const (
	defaultSlackReadLimit = 25
	maxSlackReadLimit     = 200
)

// armSlackOff is the refusal every Slack verb answers while the Slack
// features are off.
const armSlackOff = "slack_off"

// refuseSlackOff refuses RPC while the Slack features are off, answering true
// when it did, so no Slack verb reaches the Watcher, which builds no Slack
// watcher then. WS is the workspace the verb was made for, told through the
// Configuration Monitor that WHAT was refused; empty for a verb made for no
// workspace.
func (s *server) refuseSlackOff(log dlog.Logger, rpc string, resp proto.Message, ws ids.WorkspaceID, what string) (*connect.Error, bool) {
	if s.deps.Features.Slack {
		return nil, false
	}
	if ws != "" {
		s.deps.Configuration.Report(ws, &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackFeatures{
			SlackFeatures: &agentreplv1.UnconfiguredSlackFeatures{Refused: what},
		}})
	}
	return s.refuse(log, rpc, resp, refusal{Arm: armSlackOff, Reason: "the Slack features are off: " + features.EnvSlack + " is not on", Info: true}), true
}

// validateSlackThreadURL is a thread link's base function.
func validateSlackThreadURL(field, url string) *connect.Error {
	if _, err := slacklink.ParseThread(url); err != nil {
		return invalid(field, err.Error())
	}
	return nil
}

// slackModeOf reads a contract mode, false for one with no arm set.
func slackModeOf(m *agentreplv1.SlackThreadMode) (wsm.SlackThreadMode, bool) {
	switch m.GetMode().(type) {
	case *agentreplv1.SlackThreadMode_Listen:
		return watchkeys.SlackThreadModeListen, true
	case *agentreplv1.SlackThreadMode_Respond:
		return watchkeys.SlackThreadModeRespond, true
	case *agentreplv1.SlackThreadMode_Interact:
		return watchkeys.SlackThreadModeInteract, true
	}
	return "", false
}

// validateSlackThreadMode is a mode's base function.
func validateSlackThreadMode(field string, mode *agentreplv1.SlackThreadMode) *connect.Error {
	if _, ok := slackModeOf(mode); !ok {
		return invalid(field, "a mode is listen, respond or interact")
	}
	return nil
}

// SubscribeSlackThread subscribes one workspace's agent to a Slack thread.
func (s *server) SubscribeSlackThread(
	ctx context.Context,
	req *connect.Request[agentreplv1.SubscribeSlackThreadRequest],
) (*connect.Response[agentreplv1.SubscribeSlackThreadResponse], error) {
	const rpc = "SubscribeSlackThread"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadMode("mode", req.Msg.GetMode()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SubscribeSlackThreadResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	if refused, off := s.refuseSlackOff(subscriber.Log, rpc, resp, subscriber.Record.ID, "following the Slack thread "+req.Msg.GetThreadUrl()); off {
		return answer(resp, refused)
	}
	if subscriber.Record.Closed {
		return answer(resp, s.refuse(subscriber.Log, rpc, resp, refusal{Arm: "subscriber_finished", Reason: "a finished workspace runs no agent to tell", Info: true}))
	}
	out, err := s.deps.Watcher.SubscribeSlackThread(ctx, &watcherv1.SubscribeSlackThreadRequest{Subscriber: watcherWorkspace(subscriber.Record),
		SubscriberLife: watcherLife(subscriber.Record), ThreadUrl: req.Msg.GetThreadUrl(),
		Mode:   watcherpass.Translate(req.Msg.GetMode(), &watcherv1.SlackThreadMode{}),
		Origin: &watcherv1.SlackThreadSubscriptionOrigin{Origin: &watcherv1.SlackThreadSubscriptionOrigin_Requested{Requested: &watcherv1.SlackThreadSubscriptionOriginRequested{}}}})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// UnsubscribeSlackThread ends one workspace's subscription to a Slack thread.
// Holding none is an answer, not a refusal.
func (s *server) UnsubscribeSlackThread(
	ctx context.Context,
	req *connect.Request[agentreplv1.UnsubscribeSlackThreadRequest],
) (*connect.Response[agentreplv1.UnsubscribeSlackThreadResponse], error) {
	const rpc = "UnsubscribeSlackThread"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UnsubscribeSlackThreadResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	if refused, off := s.refuseSlackOff(subscriber.Log, rpc, resp, "", ""); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.UnsubscribeSlackThread(ctx, &watcherv1.UnsubscribeSlackThreadRequest{Subscriber: watcherWorkspace(subscriber.Record), ThreadUrl: req.Msg.GetThreadUrl()})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// SetSlackThreadMode changes what a subscribed workspace may do in its
// thread.
func (s *server) SetSlackThreadMode(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetSlackThreadModeRequest],
) (*connect.Response[agentreplv1.SetSlackThreadModeResponse], error) {
	const rpc = "SetSlackThreadMode"
	if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadMode("mode", req.Msg.GetMode()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetSlackThreadModeResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	if refused, off := s.refuseSlackOff(subscriber.Log, rpc, resp, subscriber.Record.ID, "changing how the Slack thread "+req.Msg.GetThreadUrl()+" is followed"); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.SetSlackThreadMode(ctx, &watcherv1.SetSlackThreadModeRequest{Subscriber: watcherWorkspace(subscriber.Record),
		ThreadUrl: req.Msg.GetThreadUrl(), Mode: watcherpass.Translate(req.Msg.GetMode(), &watcherv1.SlackThreadMode{})})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// ListSlackThreadSubscriptions answers the threads one workspace, or every
// workspace, follows.
func (s *server) ListSlackThreadSubscriptions(
	ctx context.Context,
	req *connect.Request[agentreplv1.ListSlackThreadSubscriptionsRequest],
) (*connect.Response[agentreplv1.ListSlackThreadSubscriptionsResponse], error) {
	const rpc = "ListSlackThreadSubscriptions"
	resp := &agentreplv1.ListSlackThreadSubscriptionsResponse{}
	pass := &watcherv1.ListSlackThreadSubscriptionsRequest{}
	if req.Msg.Subscriber != nil {
		if err := validateWorkspaceRef("subscriber", req.Msg.GetSubscriber()); err != nil {
			return nil, err
		}
		subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
		if done {
			return answer(resp, refused)
		}
		pass.Subscriber = watcherWorkspace(subscriber.Record)
	}
	if refused, off := s.refuseSlackOff(s.log, rpc, resp, "", ""); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.ListSlackThreadSubscriptions(ctx, pass)
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// ReadSlackThread answers a thread's newest messages, read at once.
func (s *server) ReadSlackThread(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReadSlackThreadRequest],
) (*connect.Response[agentreplv1.ReadSlackThreadResponse], error) {
	const rpc = "ReadSlackThread"
	if err := validateWorkspaceRef("reader", req.Msg.GetReader()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	limit := uint32(defaultSlackReadLimit)
	if req.Msg.Limit != nil {
		if req.Msg.GetLimit() < 1 || req.Msg.GetLimit() > maxSlackReadLimit {
			return nil, invalid("limit", fmt.Sprintf("a read is of 1 to %d messages", maxSlackReadLimit))
		}
		limit = req.Msg.GetLimit()
	}
	resp := &agentreplv1.ReadSlackThreadResponse{}
	reader, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetReader(), map[string]string{workspace.ArmUnknownWorkspace: "unknown_reader"})
	if done {
		return answer(resp, refused)
	}
	if refused, off := s.refuseSlackOff(reader.Log, rpc, resp, reader.Record.ID, "reading the Slack thread "+req.Msg.GetThreadUrl()); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.ReadSlackThread(ctx, &watcherv1.ReadSlackThreadRequest{Reader: watcherWorkspace(reader.Record), ThreadUrl: req.Msg.GetThreadUrl(), Limit: limit})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// PostToSlackThread posts a reply into a subscribed thread for a workspace.
func (s *server) PostToSlackThread(
	ctx context.Context,
	req *connect.Request[agentreplv1.PostToSlackThreadRequest],
) (*connect.Response[agentreplv1.PostToSlackThreadResponse], error) {
	const rpc = "PostToSlackThread"
	if err := validateWorkspaceRef("poster", req.Msg.GetPoster()); err != nil {
		return nil, err
	}
	if err := validateSlackThreadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	if req.Msg.GetText() == "" {
		return nil, invalid("text", "a post says something")
	}
	resp := &agentreplv1.PostToSlackThreadResponse{}
	poster, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetPoster(), map[string]string{workspace.ArmUnknownWorkspace: "unknown_poster"})
	if done {
		return answer(resp, refused)
	}
	if refused, off := s.refuseSlackOff(poster.Log, rpc, resp, poster.Record.ID, "posting to the Slack thread "+req.Msg.GetThreadUrl()); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.PostToSlackThread(ctx, &watcherv1.PostToSlackThreadRequest{Poster: watcherWorkspace(poster.Record), ThreadUrl: req.Msg.GetThreadUrl(),
		Text: req.Msg.GetText(), Force: req.Msg.GetForce()})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// GetSlackStatus answers how the Slack follows stand.
func (s *server) GetSlackStatus(
	ctx context.Context,
	_ *connect.Request[agentreplv1.GetSlackStatusRequest],
) (*connect.Response[agentreplv1.GetSlackStatusResponse], error) {
	const rpc = "GetSlackStatus"
	resp := &agentreplv1.GetSlackStatusResponse{}
	if refused, off := s.refuseSlackOff(s.log, rpc, resp, "", ""); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.GetSlackStatus(ctx, &watcherv1.GetSlackStatusRequest{})
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}

// slackEmoji is a binding's emoji name: Slack's shortcode alphabet.
var slackEmoji = regexp.MustCompile(`^[a-z0-9_+'-]+$`)

// slackUserID is a Slack member id.
var slackUserID = regexp.MustCompile(`^[UW][A-Z0-9]+$`)

// validateUpdateSlackReactionSettingsRequest is its request's base function.
func validateUpdateSlackReactionSettingsRequest(req *agentreplv1.UpdateSlackReactionSettingsRequest) *connect.Error {
	switch change := req.GetChange().(type) {
	case *agentreplv1.UpdateSlackReactionSettingsRequest_WatchUser:
		if !slackUserID.MatchString(change.WatchUser.GetUserId()) {
			return invalid("watch_user.user_id", "a Slack member id is U or W, then capitals and digits")
		}
	case *agentreplv1.UpdateSlackReactionSettingsRequest_Repository:
		if change.Repository.GetId() == "" && change.Repository.GetDir() == "" {
			return invalid("repository", "a repository ref names an id or a directory")
		}
	case *agentreplv1.UpdateSlackReactionSettingsRequest_Bind:
		if !slackEmoji.MatchString(change.Bind.GetEmoji()) {
			return invalid("bind.emoji", "an emoji name is lowercase letters, digits, -, _ and +, without colons")
		}
		switch arm := change.Bind.GetAction().GetThread().(type) {
		case *agentreplv1.SlackReactionAction_Announced:
		case *agentreplv1.SlackReactionAction_Subscribed:
			if _, ok := slackModeOf(arm.Subscribed.GetMode()); !ok {
				return invalid("bind.action", "an action names its thread arm, and a subscribed one its mode")
			}
		default:
			return invalid("bind.action", "an action names its thread arm, and a subscribed one its mode")
		}
	case *agentreplv1.UpdateSlackReactionSettingsRequest_Unbind:
		if !slackEmoji.MatchString(change.Unbind) {
			return invalid("unbind", "an emoji name is lowercase letters, digits, -, _ and +, without colons")
		}
	default:
		return invalid("change", "an update names one change")
	}
	return nil
}

// UpdateSlackReactionSettings changes one of the reaction initiator's
// settings.
func (s *server) UpdateSlackReactionSettings(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateSlackReactionSettingsRequest],
) (*connect.Response[agentreplv1.UpdateSlackReactionSettingsResponse], error) {
	const rpc = "UpdateSlackReactionSettings"
	if err := validateUpdateSlackReactionSettingsRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UpdateSlackReactionSettingsResponse{}
	pass := &watcherv1.UpdateSlackReactionSettingsRequest{}
	switch change := req.Msg.GetChange().(type) {
	case *agentreplv1.UpdateSlackReactionSettingsRequest_WatchUser:
		pass.Change = &watcherv1.UpdateSlackReactionSettingsRequest_WatchUser{WatchUser: watcherpass.Translate(change.WatchUser, &watcherv1.SlackReactionWatchUser{})}
	case *agentreplv1.UpdateSlackReactionSettingsRequest_Repository:
		repository, cerr, done := s.resolveRepository(ctx, rpc, resp, change.Repository)
		if done {
			return answer(resp, cerr)
		}
		pass.Change = &watcherv1.UpdateSlackReactionSettingsRequest_Repository{Repository: &watcherv1.Repository{Id: string(repository.ID)}}
	case *agentreplv1.UpdateSlackReactionSettingsRequest_Bind:
		pass.Change = &watcherv1.UpdateSlackReactionSettingsRequest_Bind{Bind: watcherpass.Translate(change.Bind, &watcherv1.SlackReactionBinding{})}
	case *agentreplv1.UpdateSlackReactionSettingsRequest_Unbind:
		pass.Change = &watcherv1.UpdateSlackReactionSettingsRequest_Unbind{Unbind: change.Unbind}
	}
	if refused, off := s.refuseSlackOff(s.log, rpc, resp, "", ""); off {
		return answer(resp, refused)
	}
	out, err := s.deps.Watcher.UpdateSlackReactionSettings(ctx, pass)
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(out), nil
}
