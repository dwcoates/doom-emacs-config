package server

import (
	"context"
	"errors"
	"fmt"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/popuprelay"
)

// PopupRelay carries the sidebar's popups to the shown workspace's page and
// the page's gestures back to the sidebar (internal/popuprelay).
type PopupRelay interface {
	WatchPopups(ws ids.WorkspaceID) (<-chan *agentreplv1.SidebarPopupToPage, func())
	WatchReplies(sidebar string) (<-chan *agentreplv1.SidebarPopupToSidebar, func())
	Relay(ws ids.WorkspaceID, change *agentreplv1.SidebarPopupToPage) int
	Reply(sidebar string, gesture *agentreplv1.SidebarPopupToSidebar) bool
}

var _ PopupRelay = (*popuprelay.Hub)(nil)

// RelaySidebarPopup hands the sidebar's popup change to the page streams of
// the workspace it names (endpoint_relay_sidebar_popup.proto). No page of the
// workspace subscribed here is the `no_page` answer: nothing draws the popup.
func (s *server) RelaySidebarPopup(
	_ context.Context,
	req *connect.Request[agentreplv1.RelaySidebarPopupRequest],
) (*connect.Response[agentreplv1.RelaySidebarPopupResponse], error) {
	const rpc = "RelaySidebarPopup"
	ws := ids.WorkspaceID(req.Msg.GetWorkspace().GetId())
	if ws == "" {
		return nil, connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: workspace.id is required", rpc))
	}
	if err := validatePopupChange(req.Msg.GetChange()); err != nil {
		return nil, connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: %w", rpc, err))
	}
	success := &agentreplv1.RelaySidebarPopupSuccess{}
	if reached := s.deps.PopupRelay.Relay(ws, req.Msg.GetChange()); reached > 0 {
		success.Outcome = &agentreplv1.RelaySidebarPopupSuccess_Delivered{Delivered: &agentreplv1.RelaySidebarPopupDelivered{Pages: uint32(reached)}}
	} else {
		s.log.Debug(rpc, "no page of the workspace is subscribed to the sidebar's popups here, so nothing draws the change",
			dlog.Context{"workspace": string(ws)})
		success.Outcome = &agentreplv1.RelaySidebarPopupSuccess_NoPage{NoPage: &agentreplv1.RelaySidebarPopupNoPage{}}
	}
	return connect.NewResponse(&agentreplv1.RelaySidebarPopupResponse{
		Result: &agentreplv1.RelaySidebarPopupResponse_Success{Success: success},
	}), nil
}

// ReplyToSidebarPopup hands a gesture on a page's popup copy to the sidebar
// that drew it (endpoint_reply_to_sidebar_popup.proto). A sidebar not
// subscribed here is the `no_sidebar` answer: the page drops its copy.
func (s *server) ReplyToSidebarPopup(
	_ context.Context,
	req *connect.Request[agentreplv1.ReplyToSidebarPopupRequest],
) (*connect.Response[agentreplv1.ReplyToSidebarPopupResponse], error) {
	const rpc = "ReplyToSidebarPopup"
	sidebar := req.Msg.GetSidebar().GetPage()
	if sidebar == "" {
		return nil, connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: sidebar.page is required", rpc))
	}
	if req.Msg.GetGesture().GetGesture() == nil {
		return nil, connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: gesture is required", rpc))
	}
	success := &agentreplv1.ReplyToSidebarPopupSuccess{}
	if s.deps.PopupRelay.Reply(sidebar, req.Msg.GetGesture()) {
		success.Outcome = &agentreplv1.ReplyToSidebarPopupSuccess_Delivered{Delivered: &agentreplv1.ReplyToSidebarPopupDelivered{}}
	} else {
		s.log.Debug(rpc, "the sidebar named holds no reply subscription here, so the gesture reaches nothing",
			dlog.Context{"sidebar": sidebar})
		success.Outcome = &agentreplv1.ReplyToSidebarPopupSuccess_NoSidebar{NoSidebar: &agentreplv1.ReplyToSidebarPopupNoSidebar{}}
	}
	return connect.NewResponse(&agentreplv1.ReplyToSidebarPopupResponse{
		Result: &agentreplv1.ReplyToSidebarPopupResponse_Success{Success: success},
	}), nil
}

// validatePopupChange refuses a change that states nothing, or a show that
// names no sidebar to answer or no popup.
func validatePopupChange(change *agentreplv1.SidebarPopupToPage) error {
	switch c := change.GetChange().(type) {
	case nil:
		return errors.New("change is required")
	case *agentreplv1.SidebarPopupToPage_Show:
		if c.Show.GetSidebar().GetPage() == "" {
			return errors.New("change.show.sidebar.page is required")
		}
		if c.Show.GetKey() == "" {
			return errors.New("change.show.key is required")
		}
	case *agentreplv1.SidebarPopupToPage_Hide:
		if c.Hide.GetKey() == "" {
			return errors.New("change.hide.key is required")
		}
	}
	return nil
}

// WatchSidebarPopups serves a workspace page's popup stream
// (endpoint_watch_sidebar_popups.proto); a page opens it on its WatchPage.
func (s *server) WatchSidebarPopups(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchSidebarPopupsRequest],
	out *connect.ServerStream[agentreplv1.WatchSidebarPopupsResponse],
) error {
	return serveThenEnd(s, "WatchSidebarPopups", out, sidebarPopupsEnding(), func() error { return s.watchSidebarPopups(ctx, req.Msg, out) })
}

// WatchSidebarPopupReplies serves the sidebar's reply stream
// (endpoint_watch_sidebar_popup_replies.proto); the sidebar opens it on its
// WatchPage.
func (s *server) WatchSidebarPopupReplies(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchSidebarPopupRepliesRequest],
	out *connect.ServerStream[agentreplv1.WatchSidebarPopupRepliesResponse],
) error {
	return serveThenEnd(s, "WatchSidebarPopupReplies", out, sidebarPopupRepliesEnding(), func() error { return s.watchSidebarPopupReplies(ctx, req.Msg, out) })
}

// watchSidebarPopups serves a page's popup subscription: every change the
// sidebar relays to the page's workspace, until the page lets go.
func (s *server) watchSidebarPopups(ctx context.Context, msg *agentreplv1.WatchSidebarPopupsRequest, out streamSink[agentreplv1.WatchSidebarPopupsResponse]) error {
	const rpc = "WatchSidebarPopups"
	ws := ids.WorkspaceID(msg.GetWorkspace().GetId())
	if ws == "" {
		return connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: workspace.id is required", rpc))
	}
	queue, release := s.deps.PopupRelay.WatchPopups(ws)
	defer release()
	s.acceptStream(ctx, rpc)
	return drainRelay(ctx, queue, out, func(c *agentreplv1.SidebarPopupToPage) *agentreplv1.WatchSidebarPopupsResponse {
		return &agentreplv1.WatchSidebarPopupsResponse{Frame: &agentreplv1.WatchSidebarPopupsResponse_Change{Change: c}}
	})
}

// watchSidebarPopupReplies serves the sidebar's reply stream: every gesture a
// page hands back for the sidebar its request names.
func (s *server) watchSidebarPopupReplies(ctx context.Context, msg *agentreplv1.WatchSidebarPopupRepliesRequest, out streamSink[agentreplv1.WatchSidebarPopupRepliesResponse]) error {
	const rpc = "WatchSidebarPopupReplies"
	sidebar := msg.GetSidebar().GetPage()
	if sidebar == "" {
		return connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("%s: sidebar.page is required", rpc))
	}
	queue, release := s.deps.PopupRelay.WatchReplies(sidebar)
	defer release()
	s.acceptStream(ctx, rpc)
	return drainRelay(ctx, queue, out, func(g *agentreplv1.SidebarPopupToSidebar) *agentreplv1.WatchSidebarPopupRepliesResponse {
		return &agentreplv1.WatchSidebarPopupRepliesResponse{Frame: &agentreplv1.WatchSidebarPopupRepliesResponse_Gesture{Gesture: g}}
	})
}

// drainRelay writes every push QUEUE takes to OUT, wrapped, until CTX ends.
// A sink that can no longer write is the page gone: the subscription ends.
func drainRelay[T any, R any](ctx context.Context, queue <-chan *T, out streamSink[R], wrap func(*T) *R) error {
	for {
		select {
		case <-ctx.Done():
			return nil
		case push := <-queue:
			if err := out.Send(wrap(push)); err != nil {
				return nil
			}
		}
	}
}

// sidebarPopupsEnding is the last frame of a page's popup subscription in a
// planned exit.
func sidebarPopupsEnding() *agentreplv1.WatchSidebarPopupsResponse {
	return &agentreplv1.WatchSidebarPopupsResponse{Frame: &agentreplv1.WatchSidebarPopupsResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}}}
}

// sidebarPopupRepliesEnding is the last frame of the sidebar's reply
// subscription in a planned exit.
func sidebarPopupRepliesEnding() *agentreplv1.WatchSidebarPopupRepliesResponse {
	return &agentreplv1.WatchSidebarPopupRepliesResponse{Frame: &agentreplv1.WatchSidebarPopupRepliesResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}}}
}
