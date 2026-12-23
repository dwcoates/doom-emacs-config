package wsm

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
)

func announced(t *testing.T, s *store, ws WorkspaceID, vendor string) bool {
	t.Helper()
	got, err := s.FreshConversationAnnounced(context.Background(), ws, vendor)
	if err != nil {
		t.Fatalf("FreshConversationAnnounced: %v", err)
	}
	return got
}

func TestFreshConversationAnnounced(t *testing.T) {
	tests := []struct {
		name     string
		announce []string
		ask      string
		want     bool
	}{
		{name: "an announced conversation is announced", announce: []string{"v1"}, ask: "v1", want: true},
		{name: "a conversation never announced is not", ask: "v1", want: false},
		{name: "a later announcement replaces the earlier one", announce: []string{"v1", "v2"}, ask: "v1", want: false},
		{name: "the later announcement stands", announce: []string{"v1", "v2"}, ask: "v2", want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			for _, v := range tt.announce {
				if err := s.AnnounceFreshConversation(context.Background(), ws.ID, v); err != nil {
					t.Fatalf("AnnounceFreshConversation(%q): %v", v, err)
				}
			}

			// Act
			got := announced(t, s, ws.ID, tt.ask)

			// Assert
			if got != tt.want {
				t.Fatalf("announced = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestARecordedTurnRetiresTheFreshAnnouncement(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.AnnounceFreshConversation(context.Background(), ws.ID, "v1"); err != nil {
		t.Fatalf("AnnounceFreshConversation: %v", err)
	}

	// Act
	if err := s.PutTurn(context.Background(), Turn{ID: NewTurnID(), Workspace: ws.ID, Text: "hi", Origin: "emacs", StartedAt: instant}); err != nil {
		t.Fatalf("PutTurn: %v", err)
	}

	// Assert
	if announced(t, s, ws.ID, "v1") {
		t.Fatal("the announcement stands after a turn was recorded, want it retired")
	}
}

func TestAnnouncingAFreshConversationForAnUnknownWorkspaceIsNotFound(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.AnnounceFreshConversation(context.Background(), "no-such-workspace", "v1")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("AnnounceFreshConversation = %v, want ErrNotFound", err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM fresh_conversations`); n != 0 {
		t.Fatalf("%d announcements stand after a refused one, want none", n)
	}
}

func TestAnAnnouncementNamingNoConversationIsRefusedAndLogged(t *testing.T) {
	// Arrange
	s, rec := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.AnnounceFreshConversation(context.Background(), ws.ID, "")

	// Assert
	if !errors.Is(err, errEmptyFreshConversation) {
		t.Fatalf("AnnounceFreshConversation = %v, want errEmptyFreshConversation", err)
	}
	logged, ok := dlog.FindRecord(rec.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.announce_fresh_conversation"})
	if !ok || logged.Context["workspace"] != string(ws.ID) {
		t.Fatalf("no error record naming the workspace: %+v", rec.Records())
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM fresh_conversations`); n != 0 {
		t.Fatalf("%d announcements stand after a refused one, want none", n)
	}
}
