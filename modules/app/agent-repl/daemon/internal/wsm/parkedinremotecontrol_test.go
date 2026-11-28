package wsm

import (
	"context"
	"testing"
)

// forgePark writes a park straight onto WS's session row, as an earlier build
// did, past the one entry that now refuses it for a workspace in remote control.
func forgePark(t *testing.T, s *store, ws Workspace) {
	t.Helper()
	putLiveSession(t, s, ws)
	if _, err := s.db().Exec(`UPDATE sessions SET terminal_kind = 'parked', terminal_detail = 'idle', terminal_at = 1 WHERE workspace_id = ?`, ws.ID); err != nil {
		t.Fatalf("forge a park: %v", err)
	}
}

func parkedKind(t *testing.T, s *store, ws Workspace) string {
	t.Helper()
	got, _, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.Terminal == nil {
		return ""
	}
	return got.Terminal.Kind
}

func TestTheLayout226RepairRetiresAParkOnlyWhereRemoteControlIsOn(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(*testing.T, *store) Workspace
		mode    *bool
		want    string
	}{
		{name: "a main worktree on by default is retired", arrange: testWorkspace, want: ""},
		{name: "a main worktree recorded off keeps its park", arrange: testWorkspace, mode: boolPtr(false), want: TerminalParked},
		{name: "a linked worktree with no mode recorded keeps its park", arrange: testLinkedWorktree, want: TerminalParked},
		{name: "a linked worktree recorded on is retired", arrange: testLinkedWorktree, mode: boolPtr(true), want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := tt.arrange(t, s)
			forgePark(t, s, ws)
			if tt.mode != nil {
				if _, err := s.db().Exec(`INSERT INTO workspace_remote_control (workspace_id, enabled) VALUES (?, ?)`, ws.ID, *tt.mode); err != nil {
					t.Fatalf("record the mode: %v", err)
				}
			}

			// Act
			if _, err := s.db().Exec(retireParksInRemoteControlDDL); err != nil {
				t.Fatalf("the layout-226 step: %v", err)
			}

			// Assert
			if got := parkedKind(t, s, ws); got != tt.want {
				t.Fatalf("terminal kind = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestTheLayout226RepairLeavesEveryOtherTerminalAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	putLiveSession(t, s, ws)
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "killed", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	if _, err := s.db().Exec(retireParksInRemoteControlDDL); err != nil {
		t.Fatalf("the layout-226 step: %v", err)
	}

	// Assert
	if got := parkedKind(t, s, ws); got != "killed" {
		t.Fatalf("terminal kind = %q, want the kill left standing", got)
	}
}

func boolPtr(b bool) *bool { return &b }
