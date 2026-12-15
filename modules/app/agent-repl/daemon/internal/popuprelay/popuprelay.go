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
// (RelaySidebarPopup), the shown page's `sidebar_popups` subscription draws
// it, and the page's gestures come back the same way to the sidebar's
// `sidebar_popup_replies` subscription.
//
// THE SHOWN PAGE IS THE SUBSCRIBED ONE. A page holds its popup subscription
// exactly while Emacs shows it, so a change names no target.
//
// EACH SIDEBAR'S STANDING POPUP IS KEPT HERE: its last show not yet hidden.
// A page that subscribes is handed every standing popup at once, under the
// hub's one lock, before any later change can reach it. So a popup open
// across a switch is drawn by the page switched to, whichever of the switch
// and the popup's changes arrives first: there is no order in which the new
// page misses it.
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
	"fmt"
	"maps"
	"slices"
	"sync"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
)

const op = "daemon.popuprelay"

// QueueDepth is how many pushes one subscription holds before its page has
// taken them. A popup changes at most a few times a second (a hover, a
// redraw on a verb's answer), and the page's writer takes each in
// microseconds, so a full queue is a page that stopped draining. A page's
// first pushes are the standing popups, one per sidebar.
const QueueDepth = 32

// pageSub is one shown page's popup subscription.
type pageSub struct {
	queue chan *agentreplv1.SidebarPopupToPage
}

// replySub is one sidebar's reply subscription.
type replySub struct {
	queue chan *agentreplv1.SidebarPopupToSidebar
}

// Hub routes popup changes to the shown pages and gestures to sidebars by
// their token.
type Hub struct {
	log dlog.Logger

	mu sync.Mutex
	// pages is every shown page's subscription.
	pages map[*pageSub]struct{}
	// standing is each sidebar's last show not yet hidden, by its token.
	standing map[string]*agentreplv1.SidebarPopupToPage
	// sidebars is the reply subscription of each sidebar, by its token. A
	// sidebar holds one: a newer subscription under the same token replaces
	// the older.
	sidebars map[string]*replySub
}

// New answers an empty hub that records through LOG, which is required.
func New(log dlog.Logger) *Hub {
	if log == nil {
		panic("popuprelay: a hub records every dropped push; a logger is required")
	}
	return &Hub{
		log:      log,
		pages:    map[*pageSub]struct{}{},
		standing: map[string]*agentreplv1.SidebarPopupToPage{},
		sidebars: map[string]*replySub{},
	}
}

// WatchPopups subscribes a shown page to the sidebar's popups, and answers the
// queue its stream drains, already holding every standing popup, and the
// release that ends the subscription. The release is idempotent.
func (h *Hub) WatchPopups() (<-chan *agentreplv1.SidebarPopupToPage, func()) {
	sub := &pageSub{queue: make(chan *agentreplv1.SidebarPopupToPage, QueueDepth)}
	h.mu.Lock()
	defer h.mu.Unlock()
	for _, sidebar := range slices.Sorted(maps.Keys(h.standing)) {
		h.queueLocked(sub, h.standing[sidebar])
	}
	h.pages[sub] = struct{}{}
	var once sync.Once
	return sub.queue, func() {
		once.Do(func() {
			h.mu.Lock()
			defer h.mu.Unlock()
			delete(h.pages, sub)
		})
	}
}

// WatchReplies subscribes the sidebar whose token is SIDEBAR to the gestures
// on the pages' copies of its popups, and answers the queue its stream drains
// and the release. A second subscription under the same token replaces the
// first, whose release then leaves the second alone.
func (h *Hub) WatchReplies(sidebar string) (<-chan *agentreplv1.SidebarPopupToSidebar, func()) {
	if sidebar == "" {
		panic("popuprelay: a sidebar subscribes to its replies under its own token, and named none")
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

// Relay keeps CHANGE as its sidebar's standing popup (a show) or drops the
// standing one (a hide of its key), queues it on every shown page's
// subscription, and answers how many took it. A subscription whose queue is
// full is recorded at ERROR and not counted.
func (h *Hub) Relay(change *agentreplv1.SidebarPopupToPage) int {
	sidebar := change.GetSidebar().GetPage()
	if sidebar == "" {
		panic("popuprelay: a relayed change names its sidebar, and this one named none")
	}
	h.mu.Lock()
	defer h.mu.Unlock()
	switch c := change.GetChange().(type) {
	case *agentreplv1.SidebarPopupToPage_Show:
		h.standing[sidebar] = change
	case *agentreplv1.SidebarPopupToPage_Hide:
		if standing, ok := h.standing[sidebar]; ok && standing.GetShow().GetKey() == c.Hide.GetKey() {
			delete(h.standing, sidebar)
		}
	case *agentreplv1.SidebarPopupToPage_DismissKey:
		// A key press is no standing state.
	default:
		panic(fmt.Sprintf("popuprelay: a relayed change of arm %T, which this hub does not name", c))
	}
	reached := 0
	for sub := range h.pages {
		if h.queueLocked(sub, change) {
			reached++
		}
	}
	return reached
}

// queueLocked queues CHANGE on SUB, recording a full queue at ERROR. The
// caller holds h.mu.
func (h *Hub) queueLocked(sub *pageSub, change *agentreplv1.SidebarPopupToPage) bool {
	select {
	case sub.queue <- change:
		return true
	default:
		h.log.Error(op, "a page's popup queue is full, so the sidebar's change did not reach it: the page stopped taking its pushes",
			dlog.Context{"sidebar": change.GetSidebar().GetPage(), "queue_depth": QueueDepth, "change": changeName(change)})
		return false
	}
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
