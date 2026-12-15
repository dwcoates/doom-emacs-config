package popuprelay

import (
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
)

func show(key string) *agentreplv1.SidebarPopupToPage {
	return &agentreplv1.SidebarPopupToPage{Change: &agentreplv1.SidebarPopupToPage_Show{Show: &agentreplv1.SidebarPopupShow{Key: key}}}
}

func click(key string) *agentreplv1.SidebarPopupToSidebar {
	return &agentreplv1.SidebarPopupToSidebar{Gesture: &agentreplv1.SidebarPopupToSidebar_Click{Click: &agentreplv1.SidebarPopupClick{Key: key}}}
}

func TestRelay(t *testing.T) {
	t.Run("reaches every page subscribed for the workspace and no other", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		a1, _ := h.WatchPopups("a")
		a2, _ := h.WatchPopups("a")
		b, _ := h.WatchPopups("b")
		// Act
		reached := h.Relay("a", show("row"))
		// Assert
		if reached != 2 {
			t.Fatalf("reached = %d, want 2", reached)
		}
		for _, q := range []<-chan *agentreplv1.SidebarPopupToPage{a1, a2} {
			if got := (<-q).GetShow().GetKey(); got != "row" {
				t.Fatalf("queued key %q, want row", got)
			}
		}
		if len(b) != 0 {
			t.Fatal("workspace b's page took a change addressed to a")
		}
	})
	t.Run("reaches nothing when no page of the workspace is subscribed", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		// Act / Assert
		if reached := h.Relay("a", show("row")); reached != 0 {
			t.Fatalf("reached = %d, want 0", reached)
		}
	})
	t.Run("a released page no longer takes changes", func(t *testing.T) {
		// Arrange
		h := New(dlog.NewTestLogger())
		_, release := h.WatchPopups("a")
		release()
		release() // idempotent
		// Act / Assert
		if reached := h.Relay("a", show("row")); reached != 0 {
			t.Fatalf("reached = %d, want 0", reached)
		}
	})
	t.Run("a full page queue is recorded at ERROR and not counted", func(t *testing.T) {
		// Arrange
		log := dlog.NewTestLogger()
		h := New(log)
		h.WatchPopups("a")
		for range QueueDepth {
			h.Relay("a", show("row"))
		}
		// Act
		reached := h.Relay("a", show("row"))
		// Assert
		if reached != 0 {
			t.Fatalf("reached = %d, want 0", reached)
		}
		r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op})
		if !ok {
			t.Fatal("no ERROR record for the full queue")
		}
		if r.Context["workspace"] != "a" || r.Context["change"] != "show" || r.Context["queue_depth"] != QueueDepth {
			t.Fatalf("record context = %v", r.Context)
		}
	})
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
}

func TestSubscribingWithNoAddressPanics(t *testing.T) {
	for name, subscribe := range map[string]func(*Hub){
		"a page with no workspace":  func(h *Hub) { h.WatchPopups("") },
		"a sidebar with no page id": func(h *Hub) { h.WatchReplies("") },
	} {
		t.Run(name, func(t *testing.T) {
			defer func() {
				if recover() == nil {
					t.Fatal("no panic")
				}
			}()
			subscribe(New(dlog.NewTestLogger()))
		})
	}
}
