// Package popuprelay carries the sidebar's popups to the shown workspace's
// page, and what the reader does on the page's copy back to the sidebar
// (agentrepl.v1 sidebar_popup_relay.proto).
//
// WHY IT EXISTS (2026-12-14). A row's detail panel and verb menu open over the
// feed, beside the sidebar. The sidebar is a web view of its own and cannot
// draw past its window, so the document beside it draws a copy. Once each
// workspace page became a web view of its own, at its own origin, no
// BroadcastChannel reached from the sidebar to the page, and Emacs is not in
// the path (owner ruling, 2026-12-14): the sidebar hands each change here
// (RelaySidebarPopup), the page's `sidebar_popups` subscription draws it, and
// the page's gestures come back the same way to the sidebar's
// `sidebar_popup_replies` subscription.
//
// A SUBSCRIPTION IS A QUEUE. Each subscription owns a bounded queue its page
// stream drains, so a relay never blocks on a page's writer: a page that
// cannot take its push is a wedged page, recorded at ERROR and not counted as
// reached, and the relay goes on to every other page.
//
// THE RELAY IS LOCAL. The sidebar and every page attach their page streams to
// the newest daemon, so both ends of every relay are subscribed here.
package popuprelay

import (
	"sync"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

const op = "daemon.popuprelay"

// QueueDepth is how many pushes one subscription holds before its page has
// taken them. A popup changes at most a few times a second (a hover, a
// redraw on a verb's answer), and the page's writer takes each in
// microseconds, so a full queue is a page that stopped draining.
const QueueDepth = 32

// pageSub is one page's popup subscription.
type pageSub struct {
	queue chan *agentreplv1.SidebarPopupToPage
}

// replySub is one sidebar's reply subscription.
type replySub struct {
	queue chan *agentreplv1.SidebarPopupToSidebar
}

// Hub routes popup changes to pages by workspace and gestures to sidebars by
// their page id.
type Hub struct {
	log dlog.Logger

	mu sync.Mutex
	// pages is every page subscription, by the workspace whose page it is.
	pages map[ids.WorkspaceID]map[*pageSub]struct{}
	// sidebars is the reply subscription of each sidebar document, by its
	// page id. A sidebar holds one: a newer subscription of the same page
	// replaces the older.
	sidebars map[string]*replySub
}

// New answers an empty hub that records through LOG, which is required.
func New(log dlog.Logger) *Hub {
	if log == nil {
		panic("popuprelay: a hub records every dropped push; a logger is required")
	}
	return &Hub{log: log, pages: map[ids.WorkspaceID]map[*pageSub]struct{}{}, sidebars: map[string]*replySub{}}
}

// WatchPopups subscribes a page of WS to the popups the sidebar shows over
// it, and answers the queue its stream drains and the release that ends the
// subscription. The release is idempotent.
func (h *Hub) WatchPopups(ws ids.WorkspaceID) (<-chan *agentreplv1.SidebarPopupToPage, func()) {
	if ws == "" {
		panic("popuprelay: a page subscribes to the popups of its own workspace, and named none")
	}
	sub := &pageSub{queue: make(chan *agentreplv1.SidebarPopupToPage, QueueDepth)}
	h.mu.Lock()
	defer h.mu.Unlock()
	if h.pages[ws] == nil {
		h.pages[ws] = map[*pageSub]struct{}{}
	}
	h.pages[ws][sub] = struct{}{}
	var once sync.Once
	return sub.queue, func() {
		once.Do(func() {
			h.mu.Lock()
			defer h.mu.Unlock()
			delete(h.pages[ws], sub)
			if len(h.pages[ws]) == 0 {
				delete(h.pages, ws)
			}
		})
	}
}

// WatchReplies subscribes the sidebar document whose page id is SIDEBAR to
// the gestures on the pages' copies of its popups, and answers the queue its
// stream drains and the release. A second subscription of the same sidebar
// replaces the first, whose release then leaves the second alone.
func (h *Hub) WatchReplies(sidebar string) (<-chan *agentreplv1.SidebarPopupToSidebar, func()) {
	if sidebar == "" {
		panic("popuprelay: a sidebar subscribes to its replies under its own page id, and named none")
	}
	sub := &replySub{queue: make(chan *agentreplv1.SidebarPopupToSidebar, QueueDepth)}
	h.mu.Lock()
	defer h.mu.Unlock()
	h.sidebars[sidebar] = sub
	var once sync.Once
	return sub.queue, func() {
		once.Do(func() {
			h.mu.Lock()
			defer h.mu.Unlock()
			if h.sidebars[sidebar] == sub {
				delete(h.sidebars, sidebar)
			}
		})
	}
}

// Relay queues CHANGE on every page subscription of WS, and answers how many
// took it. A subscription whose queue is full is recorded at ERROR and not
// counted.
func (h *Hub) Relay(ws ids.WorkspaceID, change *agentreplv1.SidebarPopupToPage) int {
	h.mu.Lock()
	defer h.mu.Unlock()
	reached := 0
	for sub := range h.pages[ws] {
		select {
		case sub.queue <- change:
			reached++
		default:
			h.log.Error(op, "a page's popup queue is full, so the sidebar's change did not reach it: the page stopped taking its pushes",
				dlog.Context{"workspace": string(ws), "queue_depth": QueueDepth, "change": changeName(change)})
		}
	}
	return reached
}

// Reply queues GESTURE on the reply subscription of the sidebar SIDEBAR, and
// answers whether it took it: false when no such sidebar is subscribed here,
// or when its queue is full, which is recorded at ERROR.
func (h *Hub) Reply(sidebar string, gesture *agentreplv1.SidebarPopupToSidebar) bool {
	h.mu.Lock()
	defer h.mu.Unlock()
	sub, ok := h.sidebars[sidebar]
	if !ok {
		return false
	}
	select {
	case sub.queue <- gesture:
		return true
	default:
		h.log.Error(op, "the sidebar's reply queue is full, so a gesture on a page's popup copy did not reach it: the sidebar stopped taking its pushes",
			dlog.Context{"sidebar": sidebar, "queue_depth": QueueDepth, "gesture": gestureName(gesture)})
		return false
	}
}

// changeName names CHANGE's arm, for a record.
func changeName(change *agentreplv1.SidebarPopupToPage) string {
	switch change.GetChange().(type) {
	case *agentreplv1.SidebarPopupToPage_Show:
		return "show"
	case *agentreplv1.SidebarPopupToPage_Hide:
		return "hide"
	case *agentreplv1.SidebarPopupToPage_DismissKey:
		return "dismiss_key"
	default:
		return "unset"
	}
}

// gestureName names GESTURE's arm, for a record.
func gestureName(gesture *agentreplv1.SidebarPopupToSidebar) string {
	switch gesture.GetGesture().(type) {
	case *agentreplv1.SidebarPopupToSidebar_Pointer:
		return "pointer"
	case *agentreplv1.SidebarPopupToSidebar_Click:
		return "click"
	case *agentreplv1.SidebarPopupToSidebar_Input:
		return "input"
	case *agentreplv1.SidebarPopupToSidebar_Dismiss:
		return "dismiss"
	default:
		return "unset"
	}
}
