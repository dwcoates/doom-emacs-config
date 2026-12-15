package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/popuprelay"
)

func popupShow(sidebar, key string) *agentreplv1.SidebarPopupToPage {
	return &agentreplv1.SidebarPopupToPage{Sidebar: &agentreplv1.SidebarPopupSidebar{Page: sidebar}, Change: &agentreplv1.SidebarPopupToPage_Show{Show: &agentreplv1.SidebarPopupShow{
		Key: key, Revision: 1, Markup: "<div class=\"detail\"></div>",
		RowLine: &agentreplv1.SidebarPopupRowLine{Top: 10, Bottom: 30},
	}}}
}

func popupPointerEntered(key string) *agentreplv1.SidebarPopupToSidebar {
	return &agentreplv1.SidebarPopupToSidebar{Gesture: &agentreplv1.SidebarPopupToSidebar_Pointer{Pointer: &agentreplv1.SidebarPopupPointer{
		Key: key, Crossing: &agentreplv1.SidebarPopupPointer_Entered{Entered: &agentreplv1.SidebarPopupPointerEntered{}},
	}}}
}

// TestRelaySidebarPopupReachesTheShownPage pins the sidebar-to-page direction
// end to end: a show relayed arrives on the shown page's stream, in the
// sidebar_popups arm, addressed to the page's subscription.
func TestRelaySidebarPopupReachesTheShownPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := attachPageStream(t, h, ctx, "page-1")
	subscribePage(t, ctx, h, &agentreplv1.SubscribePageRequest{
		Page: "page-1", Subscription: "popups-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarPopups{SidebarPopups: &agentreplv1.WatchSidebarPopupsRequest{}},
	})

	// Act.
	resp, err := h.Client.RelaySidebarPopup(ctx, connect.NewRequest(&agentreplv1.RelaySidebarPopupRequest{
		Change: popupShow("sidebar-1", "row:a"),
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
	change := push.GetSidebarPopups().GetChange()
	if change.GetShow().GetKey() != "row:a" || change.GetSidebar().GetPage() != "sidebar-1" || change.GetShow().GetRowLine().GetBottom() != 30 {
		t.Fatalf("the page drew %v, not the relayed show", change)
	}
}

// TestRelaySidebarPopupAnswersNoPage pins the domain answer when no shown page
// is subscribed here: nothing draws it now, and that is no error.
func TestRelaySidebarPopupAnswersNoPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	resp, err := h.Client.RelaySidebarPopup(context.Background(), connect.NewRequest(&agentreplv1.RelaySidebarPopupRequest{
		Change: popupShow("sidebar-1", "row:a"),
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
		{name: "no change", req: &agentreplv1.RelaySidebarPopupRequest{}},
		{name: "a change naming no sidebar", req: &agentreplv1.RelaySidebarPopupRequest{Change: popupShow("", "row:a")}},
		{name: "a show naming no popup", req: &agentreplv1.RelaySidebarPopupRequest{Change: popupShow("sidebar-1", "")}},
		{name: "a hide naming no popup", req: &agentreplv1.RelaySidebarPopupRequest{Change: &agentreplv1.SidebarPopupToPage{
			Sidebar: &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"},
			Change:  &agentreplv1.SidebarPopupToPage_Hide{Hide: &agentreplv1.SidebarPopupHide{}},
		}}},
		{name: "a change of no arm", req: &agentreplv1.RelaySidebarPopupRequest{Change: &agentreplv1.SidebarPopupToPage{
			Sidebar: &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"},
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
		Request: &agentreplv1.SubscribePageRequest_SidebarPopupReplies{SidebarPopupReplies: &agentreplv1.WatchSidebarPopupRepliesRequest{
			Sidebar: &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"},
		}},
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

// TestAPageThatSubscribesDrawsTheStandingPopup pins the switch: a popup
// shown while no page was subscribed reaches the page that subscribes after.
func TestAPageThatSubscribesDrawsTheStandingPopup(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	if _, err := h.Client.RelaySidebarPopup(ctx, connect.NewRequest(&agentreplv1.RelaySidebarPopupRequest{Change: popupShow("sidebar-1", "row:a")})); err != nil {
		t.Fatalf("RelaySidebarPopup: %v", err)
	}
	stream := attachPageStream(t, h, ctx, "page-1")

	// Act.
	subscribePage(t, ctx, h, &agentreplv1.SubscribePageRequest{
		Page: "page-1", Subscription: "popups-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarPopups{SidebarPopups: &agentreplv1.WatchSidebarPopupsRequest{}},
	})

	// Assert.
	if !stream.Receive() {
		t.Fatalf("the page's stream ended before the standing popup: %v", stream.Err())
	}
	if got := stream.Msg().GetPush().GetSidebarPopups().GetChange().GetShow().GetKey(); got != "row:a" {
		t.Fatalf("the page drew %q, want the standing row:a", got)
	}
}

// TestASidebarPopupRepliesSubscriptionNamingNoSidebarIsRefused pins the reply
// stream's own validation.
func TestASidebarPopupRepliesSubscriptionNamingNoSidebarIsRefused(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	attachPageStream(t, h, ctx, "sidebar-1")

	// Act.
	_, err := h.Client.SubscribePage(ctx, connect.NewRequest(&agentreplv1.SubscribePageRequest{
		Page: "sidebar-1", Subscription: "replies-1",
		Request: &agentreplv1.SubscribePageRequest_SidebarPopupReplies{SidebarPopupReplies: &agentreplv1.WatchSidebarPopupRepliesRequest{}},
	}))

	// Assert.
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("err = %v, want InvalidArgument", err)
	}
}

// subscribedRelay is the real hub, signalling each page subscription it takes,
// so a test relays only once a stream is subscribed.
type subscribedRelay struct {
	*popuprelay.Hub
	subscribed chan struct{}
}

func (r subscribedRelay) WatchPopups() (<-chan *agentreplv1.SidebarPopupToPage, func()) {
	queue, release := r.Hub.WatchPopups()
	r.subscribed <- struct{}{}
	return queue, release
}

func (r subscribedRelay) WatchReplies(sidebar string) (<-chan *agentreplv1.SidebarPopupToSidebar, func()) {
	queue, release := r.Hub.WatchReplies(sidebar)
	r.subscribed <- struct{}{}
	return queue, release
}

// TestTheDedicatedSidebarPopupsStreamCarriesARelayedChange pins the dedicated
// rpc the page arm stands for: it serves the same body.
func TestTheDedicatedSidebarPopupsStreamCarriesARelayedChange(t *testing.T) {
	// Arrange.
	relay := subscribedRelay{Hub: popuprelay.New(dlog.NewTestLogger()), subscribed: make(chan struct{}, 1)}
	h := newHarness(t, func(d *Deps) { d.PopupRelay = relay })
	ctx, cancel := context.WithTimeout(context.Background(), openBound)
	defer cancel()
	stream, err := h.Client.WatchSidebarPopups(ctx, connect.NewRequest(&agentreplv1.WatchSidebarPopupsRequest{}))
	if err != nil {
		t.Fatalf("WatchSidebarPopups: %v", err)
	}
	select {
	case <-relay.subscribed:
	case <-ctx.Done():
		t.Fatalf("the stream never subscribed within %s", openBound)
	}

	// Act.
	resp, err := h.Client.RelaySidebarPopup(ctx, connect.NewRequest(&agentreplv1.RelaySidebarPopupRequest{Change: popupShow("sidebar-1", "row:a")}))

	// Assert.
	if err != nil || resp.Msg.GetSuccess().GetDelivered().GetPages() != 1 {
		t.Fatalf("RelaySidebarPopup = (%v, %v), want delivered to 1 page", resp, err)
	}
	if !stream.Receive() {
		t.Fatalf("the stream ended before the change: %v", stream.Err())
	}
	if got := stream.Msg().GetChange().GetShow().GetKey(); got != "row:a" {
		t.Fatalf("the stream carried %q, want row:a", got)
	}
}

// TestTheDedicatedSidebarPopupRepliesStreamCarriesAGesture pins the dedicated
// rpc the sidebar's arm stands for: it serves the same body, keyed by the
// sidebar its request names.
func TestTheDedicatedSidebarPopupRepliesStreamCarriesAGesture(t *testing.T) {
	// Arrange.
	relay := subscribedRelay{Hub: popuprelay.New(dlog.NewTestLogger()), subscribed: make(chan struct{}, 1)}
	h := newHarness(t, func(d *Deps) { d.PopupRelay = relay })
	ctx, cancel := context.WithTimeout(context.Background(), openBound)
	defer cancel()
	sidebar := &agentreplv1.SidebarPopupSidebar{Page: "sidebar-1"}
	stream, err := h.Client.WatchSidebarPopupReplies(ctx, connect.NewRequest(&agentreplv1.WatchSidebarPopupRepliesRequest{Sidebar: sidebar}))
	if err != nil {
		t.Fatalf("WatchSidebarPopupReplies: %v", err)
	}
	select {
	case <-relay.subscribed:
	case <-ctx.Done():
		t.Fatalf("the stream never subscribed within %s", openBound)
	}

	// Act.
	resp, err := h.Client.ReplyToSidebarPopup(ctx, connect.NewRequest(&agentreplv1.ReplyToSidebarPopupRequest{Sidebar: sidebar, Gesture: popupPointerEntered("row:a")}))

	// Assert.
	if err != nil || resp.Msg.GetSuccess().GetDelivered() == nil {
		t.Fatalf("ReplyToSidebarPopup = (%v, %v), want delivered", resp, err)
	}
	if !stream.Receive() {
		t.Fatalf("the stream ended before the gesture: %v", stream.Err())
	}
	if got := stream.Msg().GetGesture().GetPointer().GetKey(); got != "row:a" {
		t.Fatalf("the stream carried %q, want row:a", got)
	}
}
