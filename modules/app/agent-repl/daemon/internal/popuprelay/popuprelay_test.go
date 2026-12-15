package popuprelay

import (
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
)

func sidebarOf(page string) *agentreplv1.SidebarPopupSidebar {
	return &agentreplv1.SidebarPopupSidebar{Page: page}
}

func show(sidebar, key string) *agentreplv1.SidebarPopupToPage {
	return &agentreplv1.SidebarPopupToPage{Sidebar: sidebarOf(sidebar), Change: &agentreplv1.SidebarPopupToPage_Show{Show: &agentreplv1.SidebarPopupShow{Key: key}}}
}

func hide(sidebar, key string) *agentreplv1.SidebarPopupToPage {
	return &agentreplv1.SidebarPopupToPage{Sidebar: sidebarOf(sidebar), Change: &agentreplv1.SidebarPopupToPage_Hide{Hide: &agentreplv1.SidebarPopupHide{Key: key}}}
}

func dismissKey(sidebar string) *agentreplv1.SidebarPopupToPage {
	return &agentreplv1.SidebarPopupToPage{Sidebar: sidebarOf(sidebar), Change: &agentreplv1.SidebarPopupToPage_DismissKey{DismissKey: &agentreplv1.SidebarPopupDismissKey{}}}
}

func click(key string) *agentreplv1.SidebarPopupToSidebar {
	return &agentreplv1.SidebarPopupToSidebar{Gesture: &agentreplv1.SidebarPopupToSidebar_Click{Click: &agentreplv1.SidebarPopupClick{Key: key}}}
}

// drained answers every change QUEUE holds now, by arm and key.
func drained(queue <-chan *agentreplv1.SidebarPopupToPage) []string {
	var out []string
	for {
		select {
		case c := <-queue:
			out = append(out, changeName(c)+":"+c.GetShow().GetKey()+c.GetHide().GetKey())
		default:
			return out
		}
	}
}

func TestRelay(t *testing.T) {
	t.Run("reaches every shown page's subscription", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		a, _ := h.WatchPopups()
		b, _ := h.WatchPopups()
		// Act
		reached := h.Relay(show("sb", "row"))
		// Assert
		if reached != 2 || len(drained(a)) != 1 || len(drained(b)) != 1 {
			t.Fatalf("reached = %d, want both pages to take the show", reached)
		}
	})
	t.Run("reaches nothing when no page is shown", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		// Act / Assert
		if reached := h.Relay(show("sb", "row")); reached != 0 {
			t.Fatalf("reached = %d, want 0", reached)
		}
	})
	t.Run("a released page no longer takes changes", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		_, release := h.WatchPopups()
		release()
		release() // idempotent
		// Act / Assert
		if reached := h.Relay(show("sb", "row")); reached != 0 {
			t.Fatalf("reached = %d, want 0", reached)
		}
	})
	t.Run("a full page queue is recorded at ERROR and not counted", func(t *testing.T) {
		// Arrange
		log := dlog.NewTestLogger()
		h := New(log)
		h.WatchPopups()
		for range QueueDepth {
			h.Relay(dismissKey("sb"))
		}
		// Act
		reached := h.Relay(show("sb", "row"))
		// Assert
		if reached != 0 {
			t.Fatalf("reached = %d, want 0", reached)
		}
		r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op})
		if !ok || r.Context["sidebar"] != "sb" || r.Context["change"] != "show" || r.Context["queue_depth"] != QueueDepth {
			t.Fatalf("record = %+v, found %v", r, ok)
		}
	})
	t.Run("a change naming no sidebar panics", func(t *testing.T) {
		defer func() {
			if recover() == nil {
				t.Fatal("no panic")
			}
		}()
		New(dlog.NewTestLogger()).Relay(&agentreplv1.SidebarPopupToPage{Change: &agentreplv1.SidebarPopupToPage_DismissKey{DismissKey: &agentreplv1.SidebarPopupDismissKey{}}})
	})
}

func TestAPageThatSubscribesIsHandedTheStandingPopups(t *testing.T) {
	tests := []struct {
		name    string
		changes []*agentreplv1.SidebarPopupToPage
		want    []string
	}{
		{name: "a show stands", changes: []*agentreplv1.SidebarPopupToPage{show("sb", "row")}, want: []string{"show:row"}},
		{name: "a later show replaces the earlier", changes: []*agentreplv1.SidebarPopupToPage{show("sb", "a"), show("sb", "b")}, want: []string{"show:b"}},
		{name: "a hide of the standing key drops it", changes: []*agentreplv1.SidebarPopupToPage{show("sb", "row"), hide("sb", "row")}},
		{name: "a hide of another key leaves it", changes: []*agentreplv1.SidebarPopupToPage{show("sb", "row"), hide("sb", "other")}, want: []string{"show:row"}},
		{name: "a dismiss key is no standing state", changes: []*agentreplv1.SidebarPopupToPage{dismissKey("sb")}},
		{name: "each sidebar's popup stands on its own", changes: []*agentreplv1.SidebarPopupToPage{show("sb-2", "b"), show("sb-1", "a")}, want: []string{"show:a", "show:b"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := New(dlog.NewTestLogger())
			for _, c := range tt.changes {
				h.Relay(c)
			}
			// Act
			queue, _ := h.WatchPopups()
			// Assert
			got := drained(queue)
			if len(got) != len(tt.want) {
				t.Fatalf("handed %v, want %v", got, tt.want)
			}
			for i := range got {
				if got[i] != tt.want[i] {
					t.Fatalf("handed %v, want %v", got, tt.want)
				}
			}
		})
	}
}

func TestReply(t *testing.T) {
	t.Run("reaches the named sidebar", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		q, _ := h.WatchReplies("sidebar-1")
		// Act
		ok := h.Reply("sidebar-1", click("row"))
		// Assert
		if !ok || (<-q).GetClick().GetKey() != "row" {
			t.Fatal("the gesture did not reach the sidebar")
		}
	})
	t.Run("answers false for a sidebar not subscribed here", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		h.WatchReplies("sidebar-1")
		// Act / Assert
		if h.Reply("sidebar-2", click("row")) {
			t.Fatal("a gesture reached a sidebar that never subscribed")
		}
	})
	t.Run("a newer subscription replaces the older, whose release leaves it alone", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		older, releaseOlder := h.WatchReplies("sidebar-1")
		newer, _ := h.WatchReplies("sidebar-1")
		releaseOlder()
		// Act
		ok := h.Reply("sidebar-1", click("row"))
		// Assert
		if !ok || len(newer) != 1 || len(older) != 0 {
			t.Fatalf("ok=%v newer=%d older=%d, want the newer alone to take it", ok, len(newer), len(older))
		}
	})
	t.Run("a full sidebar queue is recorded at ERROR and answers false", func(t *testing.T) {
		// Arrange
		log := dlog.NewTestLogger()
		h := New(log)
		h.WatchReplies("sidebar-1")
		for range QueueDepth {
			h.Reply("sidebar-1", click("row"))
		}
		// Act
		ok := h.Reply("sidebar-1", click("row"))
		// Assert
		if ok {
			t.Fatal("a full queue took the gesture")
		}
		r, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op})
		if !found || r.Context["sidebar"] != "sidebar-1" || r.Context["gesture"] != "click" {
			t.Fatalf("record = %v found=%v", r, found)
		}
	})
	t.Run("a sidebar subscribing with no token panics", func(t *testing.T) {
		defer func() {
			if recover() == nil {
				t.Fatal("no panic")
			}
		}()
		New(dlog.NewTestLogger()).WatchReplies("")
	})
}
