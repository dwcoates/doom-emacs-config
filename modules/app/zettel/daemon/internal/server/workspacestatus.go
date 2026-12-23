package server

import (
	"context"
	"errors"
	"fmt"
	"time"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/workspacesubs"
	"zettel/daemon/internal/wsm"
)

// The agent API's workspace reads and follows: a workspace's status, and one
// workspace's subscription to another's edges.

// followedRenames spells an unknown followed workspace as SubscribeWorkspace's
// own arm.
var followedRenames = map[string]string{workspace.ArmUnknownWorkspace: "unknown_followed"}

// GetWorkspaceStatus answers one workspace's status, open or closed.
func (s *server) GetWorkspaceStatus(
	ctx context.Context,
	req *connect.Request[zettelv1.GetWorkspaceStatusRequest],
) (*connect.Response[zettelv1.GetWorkspaceStatusResponse], error) {
	const rpc = "GetWorkspaceStatus"
	resp := &zettelv1.GetWorkspaceStatusResponse{}
	if err := validateWorkspaceRef("workspace", req.Msg.GetWorkspace()); err != nil {
		return nil, err
	}
	subject, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetWorkspace(), nil)
	if done {
		return answer(resp, refused)
	}
	status, err := s.deps.Verbs.Status(ctx, subject.Record.ID)
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &zettelv1.GetWorkspaceStatusResponse_Success{Success: &zettelv1.GetWorkspaceStatusSuccess{Status: status}}
	return connect.NewResponse(resp), nil
}

// SubscribeWorkspace subscribes one workspace's agent to another's edges and
// answers the followed workspace's status as the subscription stands taken.
func (s *server) SubscribeWorkspace(
	ctx context.Context,
	req *connect.Request[zettelv1.SubscribeWorkspaceRequest],
) (*connect.Response[zettelv1.SubscribeWorkspaceResponse], error) {
	const rpc = "SubscribeWorkspace"
	if err := validateSubscribeWorkspaceRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.SubscribeWorkspaceResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	followed, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetFollowed(), followedRenames)
	if done {
		return answer(resp, refused)
	}
	log := subscriber.Log
	if subscriber.Record.ID == followed.Record.ID {
		return answer(resp, s.refuse(log, rpc, resp, s.fill(refusal{Arm: "follows_itself", Reason: "a workspace does not subscribe to itself"})))
	}
	events := workspacesubs.EventsOf(req.Msg.GetEvents())
	replaced, err := s.deps.DB.SubscribeWorkspace(ctx, wsm.WorkspaceSubscription{
		Subscriber: subscriber.Record.ID, Followed: followed.Record.ID, Events: events, SubscribedAt: time.Now(),
	})
	switch {
	case errors.Is(err, wsm.ErrSubscriberClosed):
		return answer(resp, s.refuse(log, rpc, resp, s.fill(refusal{Arm: "subscriber_finished", Reason: "a finished workspace runs no agent to tell", Info: true})))
	case errors.Is(err, wsm.ErrUnknownFollowed), errors.Is(err, wsm.ErrNotFound):
		// The two were resolved above; one forgotten since is an answer.
		arm := "unknown_followed"
		if errors.Is(err, wsm.ErrNotFound) {
			arm = "unknown_subscriber"
		}
		return answer(resp, s.refuse(log, rpc, resp, s.fill(refusal{Arm: arm, Reason: err.Error(), NotFound: true})))
	case err != nil:
		return nil, fail(log, rpc, fmt.Errorf("record the subscription of %s to %s: %w", subscriber.Record.ID, followed.Record.ID, err))
	}
	// THE SUBSCRIPTION MAY HAVE TAKEN THE FOLLOWED WORKSPACE'S PULL REQUESTS
	// as the subscriber's reference links (wsm.SubscribeWorkspace), which its
	// topbar and row draw.
	if err := s.deps.Verbs.RepublishLinks(ctx, subscriber.Record.ID); err != nil {
		return nil, fail(log, rpc, err)
	}
	status, err := s.deps.Verbs.Status(ctx, followed.Record.ID)
	if err != nil {
		return answer(resp, s.answerRefusal(log, rpc, resp, err, followedRenames))
	}
	log.Info("daemon.server.subscribe_workspace", "subscribed the workspace's agent to another workspace's edges", dlog.Context{
		"subscriber": string(subscriber.Record.ID), "followed": string(followed.Record.ID), "events": events.String(), "replaced": replaced})
	taken := &zettelv1.SubscribeWorkspaceSuccessTaken{Taken: &zettelv1.SubscribeWorkspaceSuccessTaken_Subscribed{Subscribed: &zettelv1.SubscribeWorkspaceSuccessTakenSubscribed{}}}
	if replaced {
		taken.Taken = &zettelv1.SubscribeWorkspaceSuccessTaken_Resubscribed{Resubscribed: &zettelv1.SubscribeWorkspaceSuccessTakenResubscribed{}}
	}
	resp.Result = &zettelv1.SubscribeWorkspaceResponse_Success{Success: &zettelv1.SubscribeWorkspaceSuccess{Taken: taken, Status: status}}
	return connect.NewResponse(resp), nil
}

// UnsubscribeWorkspace ends one workspace's subscription to another. Holding
// none is an answer, not a refusal.
func (s *server) UnsubscribeWorkspace(
	ctx context.Context,
	req *connect.Request[zettelv1.UnsubscribeWorkspaceRequest],
) (*connect.Response[zettelv1.UnsubscribeWorkspaceResponse], error) {
	const rpc = "UnsubscribeWorkspace"
	if err := validateUnsubscribeWorkspaceRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.UnsubscribeWorkspaceResponse{}
	subscriber, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, req.Msg.GetSubscriber(), subscriberRenames)
	if done {
		return answer(resp, refused)
	}
	followed := wsm.WorkspaceID(req.Msg.GetFollowed().GetId())
	ended, err := s.deps.DB.UnsubscribeWorkspace(ctx, subscriber.Record.ID, followed)
	if err != nil {
		return nil, fail(subscriber.Log, rpc, fmt.Errorf("end the subscription of %s to %s: %w", subscriber.Record.ID, followed, err))
	}
	success := &zettelv1.UnsubscribeWorkspaceSuccess{Ended: &zettelv1.UnsubscribeWorkspaceSuccess_Unsubscribed{Unsubscribed: &zettelv1.UnsubscribeWorkspaceSuccessUnsubscribed{}}}
	if !ended {
		success.Ended = &zettelv1.UnsubscribeWorkspaceSuccess_NotSubscribed{NotSubscribed: &zettelv1.UnsubscribeWorkspaceSuccessNotSubscribed{}}
	}
	subscriber.Log.Info("daemon.server.unsubscribe_workspace", "ended a workspace subscription", dlog.Context{
		"subscriber": string(subscriber.Record.ID), "followed": string(followed), "ended": ended})
	resp.Result = &zettelv1.UnsubscribeWorkspaceResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}
