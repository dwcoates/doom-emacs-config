package wsm

import (
	"context"
	"slices"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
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

func TestTheLayout227RepairRetiresAParkOnlyWhereRemoteControlIsOn(t *testing.T) {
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
				recordMode(t, s, ws, *tt.mode)
			}

			// Act
			if _, err := s.db().Exec(retireParksInRemoteControlDDL); err != nil {
				t.Fatalf("the layout-227 step: %v", err)
			}

			// Assert
			if got := parkedKind(t, s, ws); got != tt.want {
				t.Fatalf("terminal kind = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestTheLayout227RepairLeavesEveryOtherTerminalAlone(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	putLiveSession(t, s, ws)
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "killed", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	if _, err := s.db().Exec(retireParksInRemoteControlDDL); err != nil {
		t.Fatalf("the layout-227 step: %v", err)
	}

	// Assert
	if got := parkedKind(t, s, ws); got != "killed" {
		t.Fatalf("terminal kind = %q, want the kill left standing", got)
	}
}

func boolPtr(b bool) *bool { return &b }

// recordMode records WS's remote-control mode straight onto its row.
func recordMode(t *testing.T, s *store, ws Workspace, on bool) {
	t.Helper()
	if _, err := s.db().Exec(`INSERT INTO workspace_remote_control (workspace_id, enabled) VALUES (?, ?)`, ws.ID, on); err != nil {
		t.Fatalf("record the mode: %v", err)
	}
}

// retireRecords answers the retire records LOG captured.
func retireRecords(log *dlog.TestLogger) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: opRetireParkInRemoteControl, Level: dlog.LevelInfo})
}

func TestRetireParksInRemoteControlRetiresAParkOnlyWhereRemoteControlIsOn(t *testing.T) {
	tests := []struct {
		name        string
		arrange     func(*testing.T, *store) Workspace
		mode        *bool
		wantKind    string
		wantRetired bool
	}{
		{name: "a main worktree on by default is retired", arrange: testWorkspace, wantKind: "", wantRetired: true},
		{name: "a main worktree recorded off keeps its park", arrange: testWorkspace, mode: boolPtr(false), wantKind: TerminalParked},
		{name: "a linked worktree with no mode recorded keeps its park", arrange: testLinkedWorktree, wantKind: TerminalParked},
		{name: "a linked worktree recorded on is retired", arrange: testLinkedWorktree, mode: boolPtr(true), wantKind: "", wantRetired: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ws := tt.arrange(t, s)
			forgePark(t, s, ws)
			if tt.mode != nil {
				recordMode(t, s, ws, *tt.mode)
			}

			// Act
			retired, err := s.RetireParksInRemoteControl(context.Background())

			// Assert
			if err != nil {
				t.Fatalf("RetireParksInRemoteControl: %v", err)
			}
			want := []WorkspaceID{}
			if tt.wantRetired {
				want = []WorkspaceID{ws.ID}
			}
			if retired == nil || !slices.Equal(retired, want) {
				t.Fatalf("retired = %#v, want %#v", retired, want)
			}
			if got := parkedKind(t, s, ws); got != tt.wantKind {
				t.Fatalf("terminal kind = %q, want %q", got, tt.wantKind)
			}
			if got := len(retireRecords(log)); got != len(want) {
				t.Fatalf("retire records = %d, want one per workspace retired (%d)", got, len(want))
			}
		})
	}
}

func TestRetireParkInRemoteControlRetiresOnlyAParkInRemoteControl(t *testing.T) {
	tests := []struct {
		name        string
		mode        bool
		terminal    func(*testing.T, *store, Workspace)
		wantRetired bool
		wantKind    string
	}{
		{name: "a park with remote control on is retired", mode: true, terminal: forgePark, wantRetired: true, wantKind: ""},
		{name: "a park with remote control off is kept", mode: false, terminal: forgePark, wantKind: TerminalParked},
		{name: "a live session in remote control has nothing to retire", mode: true, terminal: putLiveSession, wantKind: ""},
		{name: "a killed terminal in remote control is left alone", mode: true, terminal: func(t *testing.T, s *store, ws Workspace) {
			t.Helper()
			putLiveSession(t, s, ws)
			if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "killed", At: instant}); err != nil {
				t.Fatalf("SetSessionTerminal: %v", err)
			}
		}, wantKind: "killed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ws := testWorkspace(t, s)
			tt.terminal(t, s, ws)
			recordMode(t, s, ws, tt.mode)

			// Act
			retired, err := s.RetireParkInRemoteControl(context.Background(), ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("RetireParkInRemoteControl: %v", err)
			}
			if retired != tt.wantRetired {
				t.Fatalf("retired = %v, want %v", retired, tt.wantRetired)
			}
			if got := parkedKind(t, s, ws); got != tt.wantKind {
				t.Fatalf("terminal kind = %q, want %q", got, tt.wantKind)
			}
			wantRecords := 0
			if tt.wantRetired {
				wantRecords = 1
			}
			if got := retireRecords(log); len(got) != wantRecords || (wantRecords == 1 && (got[0].Message != "retired the park an earlier build recorded for a workspace in remote control; a workspace in remote control never parks" || got[0].Context["workspace"] != string(ws.ID))) {
				t.Fatalf("retire records = %+v, want %d naming the workspace", got, wantRecords)
			}
		})
	}
}

func TestEveryParkRetireIsBuiltFromTheOneRemoteControlPredicate(t *testing.T) {
	tests := []struct {
		name string
		sql  string
	}{
		{name: "the layout-227 repair", sql: retireParksInRemoteControlDDL},
		{name: "the takeover's selection", sql: selectParksInRemoteControlSQL},
		{name: "a start's retire of one workspace", sql: retireParkInRemoteControlSQL},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			want := parkedInRemoteControlWhere

			// Act
			shared := strings.Contains(tt.sql, want) && strings.Contains(want, inRemoteControlPredicate)

			// Assert
			if !shared {
				t.Fatalf("%s does not use the shared predicate:\n%s", tt.name, tt.sql)
			}
		})
	}
}

func TestStandingAnswersLiveRemoteOnceAForgedParkIsRetired(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	forgePark(t, s, ws)
	if _, err := s.Standing(context.Background(), ws.ID); err == nil {
		t.Fatal("Standing read a forged park in remote control without the broken invariant")
	}

	// Act
	if _, err := s.RetireParkInRemoteControl(context.Background(), ws.ID); err != nil {
		t.Fatalf("RetireParkInRemoteControl: %v", err)
	}

	// Assert
	got, err := s.Standing(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Standing: %v", err)
	}
	if _, ok := got.(StandingLiveRemote); !ok {
		t.Fatalf("standing = %v, want live_remote", got)
	}
}
