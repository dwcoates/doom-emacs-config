package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

func popupShow(sidebar, key string) *agentreplv1.SidebarPopupToPage {
	return &agentreplv1.SidebarPopupToPage{Change: &agentreplv1.SidebarPopupToPage_Show{Show: &agentreplv1.SidebarPopupShow{
		Sidebar: &agentreplv1.SidebarPopupSidebar{Page: sidebar}, Key: key, Revision: 1, Markup: "<div class=\"detail\"></div>",
		RowLine: &agentreplv1.SidebarPopupRowLine{Top: 10, Bottom: 30},
	}}}
}

func popupPointerEntered(key string) *agentreplv1.SidebarPopupToSidebar {
	return &agentreplv1.SidebarPopupToSidebar{Gesture: &agentreplv1.SidebarPopupToSidebar_Pointer{Pointer: &agentreplv1.SidebarPopupPointer{
		Key: key, Crossing: &agentreplv1.SidebarPopupPointer_Entered{Entered: &agentreplv1.SidebarPopupPointerEntered{}},
	}}}
}

// TestRelaySidebarPopupReachesTheWorkspacesPage pins the sidebar-to-page
// direction end to end: a show relayed for a workspace arrives on that
// workspace's page stream, in the sidebar_popups arm, addressed to the page's
// subscription.
func TestRelaySidebarPopupReachesTheWorkspacesPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := attachPageStream(t, h, ctx, "page-1")
	subscribePage(t, ctx, h, &agentreplv1.SubscribePageRequest{
		Page: "page-1", Subscription: "popups-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarPopups{SidebarPopups: &agentreplv1.WatchSidebarPopupsRequest{Workspace: ref()}},
	})

	// Act.
	resp, err := h.Client.RelaySidebarPopup(ctx, connect.NewRequest(&agentreplv1.RelaySidebarPopupRequest{
		Workspace: ref(), Change: popupShow("sidebar-1", "row:a"),
	}))

	// Assert.
	if err != nil {
		t.Fatalf("RelaySidebarPopup: %v", err)
	}
	if got := resp.Msg.GetSuccess().GetDelivered().GetPages(); got != 1 {
		t.Fatalf("delivered to %d pages, want 1 (%v)", got, resp.Msg)
	}
	if !stream.Receive() {
		t.Fatalf("the page's stream ended before the popup: %v", stream.Err())
	}
	push := stream.Msg().GetPush()
	if push.GetSubscription() != "popups-1" {
		t.Fatalf("the push was addressed to %q, want popups-1", push.GetSubscription())
	}
	show := push.GetSidebarPopups().GetChange().GetShow()
	if show.GetKey() != "row:a" || show.GetSidebar().GetPage() != "sidebar-1" || show.GetRowLine().GetBottom() != 30 {
		t.Fatalf("the page drew %v, not the relayed show", show)
	}
}

// TestRelaySidebarPopupAnswersNoPage pins the domain answer for a workspace
// with no page subscribed here: nothing draws it, and that is no error.
func TestRelaySidebarPopupAnswersNoPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	resp, err := h.Client.RelaySidebarPopup(context.Background(), connect.NewRequest(&agentreplv1.RelaySidebarPopupRequest{
		Workspace: ref(), Change: popupShow("sidebar-1", "row:a"),
	}))

	// Assert.
	if err != nil {
		t.Fatalf("RelaySidebarPopup: %v", err)
	}
	if resp.Msg.GetSuccess().GetNoPage() == nil {
		t.Fatalf("answered %v, want no_page", resp.Msg)
	}
}

// TestRelaySidebarPopupRefusesAMalformedRequest pins each validation as
// Connect InvalidArgument, never an arm.
func TestRelaySidebarPopupRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.RelaySidebarPopupRequest
	}{
		{name: "no workspace", req: &agentreplv1.RelaySidebarPopupRequest{Change: popupShow("sidebar-1", "row:a")}},
		{name: "no change", req: &agentreplv1.RelaySidebarPopupRequest{Workspace: ref()}},
		{name: "a show naming no sidebar", req: &agentreplv1.RelaySidebarPopupRequest{Workspace: ref(), Change: popupShow("", "row:a")}},
		{name: "a show naming no popup", req: &agentreplv1.RelaySidebarPopupRequest{Workspace: ref(), Change: popupShow("sidebar-1", "")}},
		{name: "a hide naming no popup", req: &agentreplv1.RelaySidebarPopupRequest{Workspace: ref(), Change: &agentreplv1.SidebarPopupToPage{
			Change: &agentreplv1.SidebarPopupToPage_Hide{Hide: &agentreplv1.SidebarPopupHide{}},
		}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.RelaySidebarPopup(context.Background(), connect.NewRequest(tt.req))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("err = %v, want InvalidArgument", err)
			}
		})
	}
}

// TestReplyToSidebarPopupReachesTheSidebar pins the page-to-sidebar direction
// end to end: a gesture echoing the sidebar's page id arrives on that
// sidebar's reply subscription.
func TestReplyToSidebarPopupReachesTheSidebar(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := attachPageStream(t, h, ctx, "sidebar-1")
	subscribePage(t, ctx, h, &agentreplv1.SubscribePageRequest{
		Page: "sidebar-1", Subscription: "replies-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarPopupReplies{SidebarPopupReplies: &agentreplv1.WatchSidebarPopupRepliesRequest{}},
	})

	// Act.
	resp, err := h.Client.ReplyToSidebarPopup(ctx, connect.NewRequest(&agentreplv1.ReplyToSidebarPopupRequest{
		Sidebar: &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"}, Gesture: popupPointerEntered("row:a"),
	}))

	// Assert.
	if err != nil {
		t.Fatalf("ReplyToSidebarPopup: %v", err)
	}
	if resp.Msg.GetSuccess().GetDelivered() == nil {
		t.Fatalf("answered %v, want delivered", resp.Msg)
	}
	if !stream.Receive() {
		t.Fatalf("the sidebar's stream ended before the gesture: %v", stream.Err())
	}
	pointer := stream.Msg().GetPush().GetSidebarPopupReplies().GetGesture().GetPointer()
	if pointer.GetKey() != "row:a" || pointer.GetEntered() == nil {
		t.Fatalf("the sidebar read %v, not the pointer's entry", pointer)
	}
}

// TestReplyToSidebarPopupAnswersNoSidebar pins the answer for a sidebar not
// subscribed here.
func TestReplyToSidebarPopupAnswersNoSidebar(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	resp, err := h.Client.ReplyToSidebarPopup(context.Background(), connect.NewRequest(&agentreplv1.ReplyToSidebarPopupRequest{
		Sidebar: &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"}, Gesture: popupPointerEntered("row:a"),
	}))

	// Assert.
	if err != nil {
		t.Fatalf("ReplyToSidebarPopup: %v", err)
	}
	if resp.Msg.GetSuccess().GetNoSidebar() == nil {
		t.Fatalf("answered %v, want no_sidebar", resp.Msg)
	}
}

// TestReplyToSidebarPopupRefusesAMalformedRequest pins each validation as
// Connect InvalidArgument.
func TestReplyToSidebarPopupRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.ReplyToSidebarPopupRequest
	}{
		{name: "no sidebar", req: &agentreplv1.ReplyToSidebarPopupRequest{Gesture: popupPointerEntered("row:a")}},
		{name: "no gesture", req: &agentreplv1.ReplyToSidebarPopupRequest{Sidebar: &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.ReplyToSidebarPopup(context.Background(), connect.NewRequest(tt.req))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("err = %v, want InvalidArgument", err)
			}
		})
	}
}

// TestASidebarPopupSubscriptionNamingNoWorkspaceIsRefused pins the page
// subscription's own validation.
func TestASidebarPopupSubscriptionNamingNoWorkspaceIsRefused(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	attachPageStream(t, h, ctx, "page-1")

	// Act.
	_, err := h.Client.SubscribePage(ctx, connect.NewRequest(&agentreplv1.SubscribePageRequest{
		Page: "page-1", Subscription: "popups-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarPopups{SidebarPopups: &agentreplv1.WatchSidebarPopupsRequest{}},
	}))

	// Assert.
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("err = %v, want InvalidArgument", err)
	}
}
