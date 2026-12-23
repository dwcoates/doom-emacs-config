package watcherserver

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/slacklink"
	"zettel/daemon/internal/slackwatch"
	"zettel/daemon/internal/watcherstore"
)

// slackWorkspace reads the workspace a Slack verb acts for from the daemon's
// registry: its name names its posts. False with no error is a workspace the
// registry does not hold.
func (s *Server) slackWorkspace(ctx context.Context, field string, ref *watcherv1.Workspace, life watcherstore.Life) (slackwatch.Workspace, bool, error) {
	id, err := workspaceOf(field, ref)
	if err != nil {
		return slackwatch.Workspace{}, false, err
	}
	record, err := s.deps.Store.Workspace(ctx, id)
	if errors.Is(err, watcherstore.ErrNotFound) {
		return slackwatch.Workspace{}, false, nil
	}
	if err != nil {
		return slackwatch.Workspace{}, false, connect.NewError(connect.CodeInternal, err)
	}
	return slackwatch.Workspace{ID: id, Name: record.Name, Life: life}, true, nil
}

// threadURL refuses a link that names no Slack message: the daemon validates
// every link before it calls.
func threadURL(field, url string) error {
	if _, err := slacklink.ParseThread(url); err != nil {
		return invalid(field, err.Error())
	}
	return nil
}

// SubscribeSlackThread follows one Slack thread for a workspace.
func (s *Server) SubscribeSlackThread(ctx context.Context, req *connect.Request[watcherv1.SubscribeSlackThreadRequest]) (*connect.Response[watcherv1.SubscribeSlackThreadResponse], error) {
	const rpc = "SubscribeSlackThread"
	if err := threadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	mode, ok := slackwatch.ModeOf(req.Msg.GetMode())
	if !ok {
		return nil, invalid("mode", "a mode is listen, respond or interact")
	}
	origin := watcherstore.SlackThreadOriginRequested
	switch req.Msg.GetOrigin().GetOrigin().(type) {
	case *watcherv1.SlackThreadSubscriptionOrigin_Creation:
		origin = watcherstore.SlackThreadOriginCreation
	case *watcherv1.SlackThreadSubscriptionOrigin_Requested:
	default:
		return nil, invalid("origin", "a subscription names why it is taken")
	}
	life, err := lifeOf("subscriber_life", req.Msg.GetSubscriberLife())
	if err != nil {
		return nil, err
	}
	resp := &watcherv1.SubscribeSlackThreadResponse{}
	fields := dlog.Context{"subscriber": req.Msg.GetSubscriber().GetId(), "thread_url": req.Msg.GetThreadUrl()}
	refuse := func(cause *watcherv1.SubscribeSlackThreadError, reason string) (*connect.Response[watcherv1.SubscribeSlackThreadResponse], error) {
		s.refused(opSlack, rpc, reason, fields)
		resp.Result = &watcherv1.SubscribeSlackThreadResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	unknown := func() (*connect.Response[watcherv1.SubscribeSlackThreadResponse], error) {
		return refuse(&watcherv1.SubscribeSlackThreadError{Cause: &watcherv1.SubscribeSlackThreadError_UnknownSubscriber{UnknownSubscriber: &watcherv1.SubscribeSlackThreadUnknownSubscriber{}}},
			"the workspace is not in the daemon's registry")
	}
	ws, found, err := s.slackWorkspace(ctx, "subscriber", req.Msg.GetSubscriber(), life)
	if err != nil {
		return nil, err
	}
	if !found {
		return unknown()
	}
	sub, held, err := s.deps.Slack.Subscribe(ctx, ws, req.Msg.GetThreadUrl(), mode, origin)
	if r := slackwatch.RefusalOf(err); r != nil {
		if r.Kind != slackwatch.RefusedUnreachable {
			return nil, s.fail(opSlack, rpc, fmt.Errorf("a subscribe was refused as %v, which no subscribe answers", r))
		}
		return refuse(&watcherv1.SubscribeSlackThreadError{Cause: &watcherv1.SubscribeSlackThreadError_Unreachable{Unreachable: &watcherv1.SubscribeSlackThreadUnreachable{Detail: r.Detail}}}, r.Error())
	}
	if closed, gone := subscriberGone(err); gone {
		if closed {
			return refuse(&watcherv1.SubscribeSlackThreadError{Cause: &watcherv1.SubscribeSlackThreadError_SubscriberFinished{SubscriberFinished: &watcherv1.SubscribeSlackThreadSubscriberFinished{}}},
				"the workspace closed while the subscription was taken")
		}
		return unknown()
	}
	if err != nil {
		return nil, s.fail(opSlack, rpc, fmt.Errorf("subscribe %s to %s: %w", ws.ID, req.Msg.GetThreadUrl(), err))
	}
	stored := slackwatch.SubscriptionProto(sub)
	success := &watcherv1.SubscribeSlackThreadSuccess{Taken: &watcherv1.SubscribeSlackThreadSuccess_Subscribed{Subscribed: &watcherv1.SubscribeSlackThreadSuccessSubscribed{Subscription: stored}}}
	if held {
		success.Taken = &watcherv1.SubscribeSlackThreadSuccess_Resubscribed{Resubscribed: &watcherv1.SubscribeSlackThreadSuccessResubscribed{Subscription: stored}}
	}
	resp.Result = &watcherv1.SubscribeSlackThreadResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// UnsubscribeSlackThread ends one workspace's follow of a Slack thread.
// Holding none is an answer, not a refusal.
func (s *Server) UnsubscribeSlackThread(ctx context.Context, req *connect.Request[watcherv1.UnsubscribeSlackThreadRequest]) (*connect.Response[watcherv1.UnsubscribeSlackThreadResponse], error) {
	const rpc = "UnsubscribeSlackThread"
	if err := threadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	resp := &watcherv1.UnsubscribeSlackThreadResponse{}
	ws, found, err := s.slackWorkspace(ctx, "subscriber", req.Msg.GetSubscriber(), 0)
	if err != nil {
		return nil, err
	}
	if !found {
		s.refused(opSlack, rpc, "the workspace is not in the daemon's registry", dlog.Context{"subscriber": req.Msg.GetSubscriber().GetId()})
		resp.Result = &watcherv1.UnsubscribeSlackThreadResponse_Error{Error: &watcherv1.UnsubscribeSlackThreadError{Cause: &watcherv1.UnsubscribeSlackThreadError_UnknownSubscriber{UnknownSubscriber: &watcherv1.UnsubscribeSlackThreadUnknownSubscriber{}}}}
		return connect.NewResponse(resp), nil
	}
	ended, announced, err := s.deps.Slack.Unsubscribe(ctx, ws, req.Msg.GetThreadUrl())
	if err != nil {
		return nil, s.fail(opSlack, rpc, fmt.Errorf("end the subscription of %s to %s: %w", ws.ID, req.Msg.GetThreadUrl(), err))
	}
	success := &watcherv1.UnsubscribeSlackThreadSuccess{Ended: &watcherv1.UnsubscribeSlackThreadSuccess_NotSubscribed{NotSubscribed: &watcherv1.UnsubscribeSlackThreadSuccessNotSubscribed{}}}
	if ended {
		success.Ended = &watcherv1.UnsubscribeSlackThreadSuccess_Unsubscribed{Unsubscribed: &watcherv1.UnsubscribeSlackThreadSuccessUnsubscribed{Announced: announced}}
	}
	resp.Result = &watcherv1.UnsubscribeSlackThreadResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// SetSlackThreadMode changes what a subscribed workspace may do in its
// thread.
func (s *Server) SetSlackThreadMode(ctx context.Context, req *connect.Request[watcherv1.SetSlackThreadModeRequest]) (*connect.Response[watcherv1.SetSlackThreadModeResponse], error) {
	const rpc = "SetSlackThreadMode"
	if err := threadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	mode, ok := slackwatch.ModeOf(req.Msg.GetMode())
	if !ok {
		return nil, invalid("mode", "a mode is listen, respond or interact")
	}
	resp := &watcherv1.SetSlackThreadModeResponse{}
	fields := dlog.Context{"subscriber": req.Msg.GetSubscriber().GetId(), "thread_url": req.Msg.GetThreadUrl()}
	refuse := func(cause *watcherv1.SetSlackThreadModeError, reason string) (*connect.Response[watcherv1.SetSlackThreadModeResponse], error) {
		s.refused(opSlack, rpc, reason, fields)
		resp.Result = &watcherv1.SetSlackThreadModeResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	ws, found, err := s.slackWorkspace(ctx, "subscriber", req.Msg.GetSubscriber(), 0)
	if err != nil {
		return nil, err
	}
	if !found {
		return refuse(&watcherv1.SetSlackThreadModeError{Cause: &watcherv1.SetSlackThreadModeError_UnknownSubscriber{UnknownSubscriber: &watcherv1.SetSlackThreadModeUnknownSubscriber{}}}, "the workspace is not in the daemon's registry")
	}
	sub, err := s.deps.Slack.SetMode(ctx, ws, req.Msg.GetThreadUrl(), mode)
	if r := slackwatch.RefusalOf(err); r != nil {
		if r.Kind != slackwatch.RefusedNotSubscribed {
			return nil, s.fail(opSlack, rpc, fmt.Errorf("a mode change was refused as %v, which no mode change answers", r))
		}
		return refuse(&watcherv1.SetSlackThreadModeError{Cause: &watcherv1.SetSlackThreadModeError_NotSubscribed{NotSubscribed: &watcherv1.SetSlackThreadModeNotSubscribed{}}}, r.Error())
	}
	if err != nil {
		return nil, s.fail(opSlack, rpc, fmt.Errorf("set the mode of %s's subscription to %s: %w", ws.ID, req.Msg.GetThreadUrl(), err))
	}
	resp.Result = &watcherv1.SetSlackThreadModeResponse_Success{Success: &watcherv1.SetSlackThreadModeSuccess{Subscription: slackwatch.SubscriptionProto(sub)}}
	return connect.NewResponse(resp), nil
}

// ListSlackThreadSubscriptions answers the threads one workspace, or every
// workspace, follows.
func (s *Server) ListSlackThreadSubscriptions(ctx context.Context, req *connect.Request[watcherv1.ListSlackThreadSubscriptionsRequest]) (*connect.Response[watcherv1.ListSlackThreadSubscriptionsResponse], error) {
	const rpc = "ListSlackThreadSubscriptions"
	var (
		subs []watcherstore.SlackThreadSubscription
		err  error
	)
	if req.Msg.Subscriber != nil {
		id, verr := workspaceOf("subscriber", req.Msg.GetSubscriber())
		if verr != nil {
			return nil, verr
		}
		subs, err = s.deps.Store.WorkspaceSlackThreadSubscriptions(ctx, id)
	} else {
		subs, err = s.deps.Store.SlackThreadSubscriptions(ctx)
	}
	if err != nil {
		return nil, s.fail(opSlack, rpc, err)
	}
	success := &watcherv1.ListSlackThreadSubscriptionsSuccess{}
	for _, sub := range subs {
		success.Subscriptions = append(success.Subscriptions, slackwatch.SubscriptionProto(sub))
	}
	return connect.NewResponse(&watcherv1.ListSlackThreadSubscriptionsResponse{Result: &watcherv1.ListSlackThreadSubscriptionsResponse_Success{Success: success}}), nil
}

// ReadSlackThread answers a thread's newest messages, read at once.
func (s *Server) ReadSlackThread(ctx context.Context, req *connect.Request[watcherv1.ReadSlackThreadRequest]) (*connect.Response[watcherv1.ReadSlackThreadResponse], error) {
	const rpc = "ReadSlackThread"
	if err := threadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	if req.Msg.GetLimit() == 0 {
		return nil, invalid("limit", "a read names how many messages, which the daemon bounds")
	}
	reader, err := workspaceOf("reader", req.Msg.GetReader())
	if err != nil {
		return nil, err
	}
	resp := &watcherv1.ReadSlackThreadResponse{}
	key, msgs, err := s.deps.Slack.Read(ctx, reader, req.Msg.GetThreadUrl(), int(req.Msg.GetLimit()))
	if r := slackwatch.RefusalOf(err); r != nil {
		if r.Kind != slackwatch.RefusedUnreachable {
			return nil, s.fail(opSlack, rpc, fmt.Errorf("a read was refused as %v, which no read answers", r))
		}
		s.refused(opSlack, rpc, r.Error(), dlog.Context{"reader": string(reader)})
		resp.Result = &watcherv1.ReadSlackThreadResponse_Error{Error: &watcherv1.ReadSlackThreadError{Cause: &watcherv1.ReadSlackThreadError_Unreachable{Unreachable: &watcherv1.ReadSlackThreadUnreachable{Detail: r.Detail}}}}
		return connect.NewResponse(resp), nil
	}
	if err != nil {
		return nil, s.fail(opSlack, rpc, fmt.Errorf("read %s for %s: %w", req.Msg.GetThreadUrl(), reader, err))
	}
	success := &watcherv1.ReadSlackThreadSuccess{Thread: slackwatch.ThreadProto(key, req.Msg.GetThreadUrl())}
	for _, m := range msgs {
		success.Messages = append(success.Messages, slackwatch.MessageProto(m))
	}
	resp.Result = &watcherv1.ReadSlackThreadResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// postRefusal is a post's refusal as PostToSlackThread's error arm.
func postRefusal(r *slackwatch.Refusal) *watcherv1.PostToSlackThreadError {
	switch r.Kind {
	case slackwatch.RefusedNotSubscribed:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_NotSubscribed{NotSubscribed: &watcherv1.PostToSlackThreadNotSubscribed{}}}
	case slackwatch.RefusedNoEmojiPrefix:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_NoEmojiPrefix{NoEmojiPrefix: &watcherv1.PostToSlackThreadNoEmojiPrefix{}}}
	case slackwatch.RefusedReservedEmoji:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_ReservedEmoji{ReservedEmoji: &watcherv1.PostToSlackThreadReservedEmoji{Emoji: r.Emoji}}}
	case slackwatch.RefusedListenMode:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_ListenMode{ListenMode: &watcherv1.PostToSlackThreadListenMode{}}}
	case slackwatch.RefusedPostLimit:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_PostLimitReached{PostLimitReached: &watcherv1.PostToSlackThreadPostLimitReached{Posts: slackwatch.PostsProto(r.Posts)}}}
	case slackwatch.RefusedSecret:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_Secret{Secret: &watcherv1.PostToSlackThreadSecret{Kinds: r.Secrets}}}
	case slackwatch.RefusedUnreachable:
		return &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_Unreachable{Unreachable: &watcherv1.PostToSlackThreadUnreachable{Detail: r.Detail}}}
	}
	// Every refusal a post makes is one of the above.
	panic(fmt.Sprintf("watcherserver: a post refused as kind %d", int(r.Kind)))
}

// PostToSlackThread posts a reply into a subscribed thread for a workspace.
func (s *Server) PostToSlackThread(ctx context.Context, req *connect.Request[watcherv1.PostToSlackThreadRequest]) (*connect.Response[watcherv1.PostToSlackThreadResponse], error) {
	const rpc = "PostToSlackThread"
	if err := threadURL("thread_url", req.Msg.GetThreadUrl()); err != nil {
		return nil, err
	}
	if req.Msg.GetText() == "" {
		return nil, invalid("text", "a post says something")
	}
	resp := &watcherv1.PostToSlackThreadResponse{}
	fields := dlog.Context{"poster": req.Msg.GetPoster().GetId(), "thread_url": req.Msg.GetThreadUrl()}
	poster, found, err := s.slackWorkspace(ctx, "poster", req.Msg.GetPoster(), 0)
	if err != nil {
		return nil, err
	}
	if !found {
		s.refused(opSlack, rpc, "the workspace is not in the daemon's registry", fields)
		resp.Result = &watcherv1.PostToSlackThreadResponse_Error{Error: &watcherv1.PostToSlackThreadError{Cause: &watcherv1.PostToSlackThreadError_UnknownPoster{UnknownPoster: &watcherv1.PostToSlackThreadUnknownPoster{}}}}
		return connect.NewResponse(resp), nil
	}
	ts, posts, err := s.deps.Slack.Post(ctx, poster, req.Msg.GetThreadUrl(), req.Msg.GetText(), req.Msg.GetForce())
	if r := slackwatch.RefusalOf(err); r != nil {
		s.refused(opSlack, rpc, r.Error(), fields)
		resp.Result = &watcherv1.PostToSlackThreadResponse_Error{Error: postRefusal(r)}
		return connect.NewResponse(resp), nil
	}
	if err != nil {
		return nil, s.fail(opSlack, rpc, fmt.Errorf("post into %s for %s: %w", req.Msg.GetThreadUrl(), poster.ID, err))
	}
	resp.Result = &watcherv1.PostToSlackThreadResponse_Success{Success: &watcherv1.PostToSlackThreadSuccess{Ts: ts, Posts: slackwatch.PostsProto(posts)}}
	return connect.NewResponse(resp), nil
}

// GetSlackStatus answers how the Watcher's Slack follows stand.
func (s *Server) GetSlackStatus(ctx context.Context, _ *connect.Request[watcherv1.GetSlackStatusRequest]) (*connect.Response[watcherv1.GetSlackStatusResponse], error) {
	const rpc = "GetSlackStatus"
	login, subs, settings, polls, err := s.deps.Slack.Status(ctx)
	if err != nil {
		return nil, s.fail(opSlack, rpc, err)
	}
	success := &watcherv1.GetSlackStatusSuccess{Login: slackwatch.LoginProto(login), ReactionSettings: slackwatch.SettingsProto(settings), ReactionPolls: slackwatch.PollsProto(polls)}
	for _, sub := range subs {
		success.Subscriptions = append(success.Subscriptions, slackwatch.SubscriptionProto(sub))
	}
	return connect.NewResponse(&watcherv1.GetSlackStatusResponse{Result: &watcherv1.GetSlackStatusResponse_Success{Success: success}}), nil
}

// UpdateSlackReactionSettings changes one of the reaction initiator's
// settings.
func (s *Server) UpdateSlackReactionSettings(ctx context.Context, req *connect.Request[watcherv1.UpdateSlackReactionSettingsRequest]) (*connect.Response[watcherv1.UpdateSlackReactionSettingsResponse], error) {
	const rpc = "UpdateSlackReactionSettings"
	resp := &watcherv1.UpdateSlackReactionSettingsResponse{}
	refuse := func(cause *watcherv1.UpdateSlackReactionSettingsError, reason string) (*connect.Response[watcherv1.UpdateSlackReactionSettingsResponse], error) {
		s.refused(opSlack, rpc, reason, nil)
		resp.Result = &watcherv1.UpdateSlackReactionSettingsResponse_Error{Error: cause}
		return connect.NewResponse(resp), nil
	}
	var (
		settings watcherstore.SlackReactionSettings
		err      error
	)
	switch change := req.Msg.GetChange().(type) {
	case *watcherv1.UpdateSlackReactionSettingsRequest_WatchUser:
		settings, err = s.deps.Store.SetSlackReactionWatchUser(ctx, change.WatchUser.GetUserId())
	case *watcherv1.UpdateSlackReactionSettingsRequest_Repository:
		settings, err = s.deps.Store.SetSlackReactionRepository(ctx, change.Repository.GetId())
		if errors.Is(err, watcherstore.ErrNotFound) {
			return refuse(&watcherv1.UpdateSlackReactionSettingsError{Cause: &watcherv1.UpdateSlackReactionSettingsError_UnknownRepository{UnknownRepository: &watcherv1.UpdateSlackReactionSettingsUnknownRepository{}}},
				"the repository was forgotten while it was set")
		}
	case *watcherv1.UpdateSlackReactionSettingsRequest_Bind:
		binding, ok := slackwatch.BindingOf(change.Bind)
		if !ok {
			return nil, invalid("bind.action", "an action names its thread arm, and a subscribed one its mode")
		}
		settings, err = s.deps.Store.BindSlackReaction(ctx, binding)
	case *watcherv1.UpdateSlackReactionSettingsRequest_Unbind:
		settings, err = s.deps.Store.UnbindSlackReaction(ctx, change.Unbind)
		if errors.Is(err, watcherstore.ErrNotFound) {
			return refuse(&watcherv1.UpdateSlackReactionSettingsError{Cause: &watcherv1.UpdateSlackReactionSettingsError_NotBound{NotBound: &watcherv1.UpdateSlackReactionSettingsNotBound{Emoji: change.Unbind}}},
				fmt.Sprintf("the emoji %q has no binding", change.Unbind))
		}
	default:
		return nil, invalid("change", "an update names one change")
	}
	if err != nil {
		return nil, s.fail(opSlack, rpc, err)
	}
	s.deps.Log.Info(opSlack, "changed a Slack reaction setting", dlog.Context{"missing": settings.Missing(), "bindings": len(settings.Bindings)})
	resp.Result = &watcherv1.UpdateSlackReactionSettingsResponse_Success{Success: &watcherv1.UpdateSlackReactionSettingsSuccess{Settings: slackwatch.SettingsProto(settings)}}
	return connect.NewResponse(resp), nil
}
