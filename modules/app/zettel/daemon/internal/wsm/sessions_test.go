package wsm

import (
	"context"
	"errors"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
)

func TestPutSessionRoundTripsTheSpawnIdentity(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	session := Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	}

	// Act
	if err := s.PutSession(context.Background(), session); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	got, found, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if !found {
		t.Fatalf("found = false for a recorded session")
	}
	if got.VendorSessionID != "vendor-1" || got.ConfigDir != "/root/.claude" || got.Model != "opus" || got.PermissionMode != "default" {
		t.Fatalf("session = %+v, want %+v", got, session)
	}
	if got.Terminal != nil {
		t.Fatalf("terminal = %+v on a live session, want nil", got.Terminal)
	}
}

func TestSessionReportsAbsence(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	_, found, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if found {
		t.Fatalf("found = true with no session recorded")
	}
}

func TestSetSessionTerminalPersistsTheCause(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	terminal := SessionTerminal{Kind: "shim_died", Detail: "exit status 1", At: instant}

	// Act
	if err := s.SetSessionTerminal(context.Background(), ws.ID, terminal); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Assert
	got, _, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.Terminal == nil || got.Terminal.Kind != "shim_died" || got.Terminal.Detail != "exit status 1" || !got.Terminal.At.Equal(instant) {
		t.Fatalf("terminal = %+v, want %+v", got.Terminal, terminal)
	}
}

func TestSetSessionTerminalRefusesAnUnknownSession(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "killed", At: instant})

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetSessionTerminal = %v, want ErrNotFound", err)
	}
}

func TestPutSessionRefusesResurrectionOfADeletedSession(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "deleted", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-2", VendorSessionID: "second", StartedAt: instant})

	// Assert
	if !errors.Is(err, ErrSessionDeleted) {
		t.Fatalf("PutSession = %v, want ErrSessionDeleted", err)
	}
	if !loggedOperation(log, "daemon.wsm.put_session", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestSetSessionTerminalRefusesReterminatingADeletedSession(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "deleted", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "killed", At: instant})

	// Assert
	if !errors.Is(err, ErrSessionDeleted) {
		t.Fatalf("SetSessionTerminal = %v, want ErrSessionDeleted", err)
	}
}

func TestClearSessionTerminalRetiresTheCause(t *testing.T) {
	// Arrange: a killed session whose shim is live again.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "killed", Detail: "KillWorkspace", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	if err := s.ClearSessionTerminal(context.Background(), ws.ID); err != nil {
		t.Fatalf("ClearSessionTerminal: %v", err)
	}

	// Assert
	got, found, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if !found {
		t.Fatalf("found = false after retiring a terminal, want the session kept")
	}
	if got.Terminal != nil {
		t.Fatalf("terminal = %+v after the retirement, want nil", got.Terminal)
	}
}

func TestClearSessionTerminalAcceptsAWorkspaceWithNoSession(t *testing.T) {
	// Arrange: nothing was ever recorded, so no terminal stands.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.ClearSessionTerminal(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("ClearSessionTerminal = %v, want the absent record accepted", err)
	}
}

func TestClearSessionTerminalRefusesToResurrectADeletedSession(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "deleted", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	err := s.ClearSessionTerminal(context.Background(), ws.ID)

	// Assert
	if !errors.Is(err, ErrSessionDeleted) {
		t.Fatalf("ClearSessionTerminal = %v, want ErrSessionDeleted", err)
	}
}

func TestClearSessionTerminalKeepsADeletedSessionsCause(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "deleted", Detail: "forget", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	_ = s.ClearSessionTerminal(context.Background(), ws.ID)

	// Assert
	got, _, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.Terminal == nil || got.Terminal.Kind != "deleted" {
		t.Fatalf("terminal = %+v after a refused retirement, want the deletion kept", got.Terminal)
	}
}

func TestSessionFailsWholeOnAHalfWrittenTerminal(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	corrupt(t, s, `UPDATE sessions SET terminal_at = 1 WHERE workspace_id = ?`, ws.ID)

	// Act
	_, found, err := s.Session(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Table != "sessions" || refusal.Field != "terminal" {
		t.Fatalf("Session = %v, want a *DecodeError naming sessions.terminal", err)
	}
	if found {
		t.Fatalf("found = true alongside the refusal")
	}
	if !loggedOperation(log, "daemon.wsm.session", "error") {
		t.Fatalf("the decode failure was not logged at error: %v", log.Records())
	}
}

func TestSetShimPIDRoundTripsTheManifestPid(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	pid := 4242

	// Act
	if err := s.SetShimPID(context.Background(), ws.ID, &pid); err != nil {
		t.Fatalf("SetShimPID: %v", err)
	}
	got, _, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.ShimPID == nil || *got.ShimPID != pid {
		t.Fatalf("shim pid = %v, want %d", got.ShimPID, pid)
	}
}

func TestSetShimPIDClearsThePidAtStandDown(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	pid := 4242
	if err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
		ShimPID: &pid,
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}

	// Act
	if err := s.SetShimPID(context.Background(), ws.ID, nil); err != nil {
		t.Fatalf("SetShimPID: %v", err)
	}
	got, _, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.ShimPID != nil {
		t.Fatalf("shim pid = %d, want nil after a stand-down", *got.ShimPID)
	}
}

func TestSetShimPIDRefusesANonPositivePid(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	zero := 0

	// Act
	err := s.SetShimPID(context.Background(), ws.ID, &zero)

	// Assert
	if err == nil {
		t.Fatalf("SetShimPID accepted a non-positive pid")
	}
}

func TestSessionRefusesACorruptShimPid(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	corrupt(t, s, `UPDATE sessions SET shim_pid = -1 WHERE workspace_id = ?`, ws.ID)

	// Act
	_, _, err := s.Session(context.Background(), ws.ID)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) {
		t.Fatalf("Session error = %v, want a DecodeError for a corrupt shim pid", err)
	}
}

func TestPutSessionRefusesARowWithNoHostIdentity(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	})

	// Assert
	if !errors.Is(err, ErrSessionIdentityMissing) {
		t.Fatalf("PutSession = %v, want ErrSessionIdentityMissing", err)
	}
}

func TestPutSessionWritesNothingWhenItRefusesAnIdentitylessRow(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	_ = s.PutSession(context.Background(), Session{
		Workspace: ws.ID, StartedAt: instant,
	})

	// Assert
	_, found, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if found {
		t.Fatalf("a refused identityless session was persisted anyway")
	}
}

func TestPutSessionRoundTripsTheSelectedAccountRoot(t *testing.T) {
	// Arrange — a workspace whose user CHOSE a root that is not the one the
	// session last came up under.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	session := Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1",
		ConfigDir: "/root/.claude", SelectedConfigDir: "/root/.claude-chesscom",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	}

	// Act
	if err := s.PutSession(context.Background(), session); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	got, _, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.SelectedConfigDir != "/root/.claude-chesscom" {
		t.Fatalf("selected config dir = %q, want %q", got.SelectedConfigDir, "/root/.claude-chesscom")
	}
	if got.ConfigDir != "/root/.claude" {
		t.Fatalf("config dir = %q, want the root the session came up under", got.ConfigDir)
	}
}

func TestPutSessionRecordsNoSelectedRootWhenNobodyChoseOne(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	session := Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant,
	}

	// Act
	if err := s.PutSession(context.Background(), session); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	got, _, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.SelectedConfigDir != "" {
		t.Fatalf("selected config dir = %q with no choice recorded, want empty", got.SelectedConfigDir)
	}
}

func TestSetVendorSessionIDRecordsTheIdInForceAndAnswersTheOneItReplaced(t *testing.T) {
	// Arrange
	db, _ := testStore(t)
	ws := vendorSession(t, db, "vendor-start")

	// Act
	previous, err := db.SetVendorSessionID(context.Background(), ws, "vendor-rotated")

	// Assert
	if err != nil || previous != "vendor-start" {
		t.Fatalf("SetVendorSessionID = (%q, %v), want the start's id answered", previous, err)
	}
	session, _, err := db.Session(context.Background(), ws)
	if err != nil || session.VendorSessionID != "vendor-rotated" {
		t.Fatalf("Session = (%+v, %v), want the rotated id recorded", session, err)
	}
}

func TestSetVendorSessionIDRefusesAnEmptyId(t *testing.T) {
	// Arrange
	db, log := testStore(t)
	ws := vendorSession(t, db, "vendor-start")

	// Act
	_, err := db.SetVendorSessionID(context.Background(), ws, "")

	// Assert
	if err == nil {
		t.Fatal("an empty vendor session id was recorded")
	}
	if session, _, _ := db.Session(context.Background(), ws); session.VendorSessionID != "vendor-start" {
		t.Fatalf("vendor session = %q, want the record untouched", session.VendorSessionID)
	}
	if _, ok := recordFor(log, "daemon.wsm.set_vendor_session_id", "error", "refused an empty vendor session id"); !ok {
		t.Fatalf("records = %+v, want the refusal at ERROR", log.Records())
	}
}

func TestSetVendorSessionIDRefusesAWorkspaceWithNoSession(t *testing.T) {
	// Arrange
	db, _ := testStore(t)

	// Act
	_, err := db.SetVendorSessionID(context.Background(), "no-such-workspace", "vendor-1")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetVendorSessionID = %v, want ErrNotFound", err)
	}
}

func TestSetSessionModelRecordsTheChosenModelAndKeepsTheRestOfTheRow(t *testing.T) {
	// Arrange
	db, _ := testStore(t)
	ws := vendorSession(t, db, "vendor-start")

	// Act
	err := db.SetSessionModel(context.Background(), ws, "haiku")

	// Assert
	if err != nil {
		t.Fatalf("SetSessionModel: %v", err)
	}
	session, _, err := db.Session(context.Background(), ws)
	if err != nil || session.Model != "haiku" || session.VendorSessionID != "vendor-start" {
		t.Fatalf("Session = (%+v, %v), want model haiku on the same vendor session", session, err)
	}
}

func TestSetSessionModelRefusesAnEmptyModel(t *testing.T) {
	// Arrange
	db, log := testStore(t)
	ws := vendorSession(t, db, "vendor-start")
	if err := db.SetSessionModel(context.Background(), ws, "opus"); err != nil {
		t.Fatalf("SetSessionModel: %v", err)
	}

	// Act
	err := db.SetSessionModel(context.Background(), ws, "")

	// Assert
	if err == nil {
		t.Fatal("an empty session model was recorded")
	}
	if session, _, _ := db.Session(context.Background(), ws); session.Model != "opus" {
		t.Fatalf("model = %q, want the record untouched", session.Model)
	}
	if _, ok := recordFor(log, "daemon.wsm.set_session_model", "error", "refused an empty session model"); !ok {
		t.Fatalf("records = %+v, want the refusal at ERROR", log.Records())
	}
}

func TestSetSessionModelRefusesAWorkspaceWithNoSession(t *testing.T) {
	// Arrange
	db, _ := testStore(t)

	// Act
	err := db.SetSessionModel(context.Background(), "no-such-workspace", "opus")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("SetSessionModel = %v, want ErrNotFound", err)
	}
}

// vendorSession registers a workspace whose session record names vendor.
func vendorSession(t *testing.T, s *store, vendor string) WorkspaceID {
	t.Helper()
	ws := testWorkspace(t, s)
	if err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: vendor, StartedAt: time.Unix(1, 0),
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	return ws.ID
}

func TestSessions(t *testing.T) {
	tests := []struct {
		name  string
		names []string
	}{
		{name: "no sessions", names: nil},
		{name: "one session", names: []string{"alpha"}},
		{name: "every session, each as its single read answers it", names: []string{"alpha", "beta", "gamma"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			var want []Session
			for _, name := range tc.names {
				ws := testWorkspaceNamed(t, s, name)
				if err := s.PutSession(context.Background(), Session{
					Workspace: ws.ID, HostSessionID: "host-" + name, VendorSessionID: "vendor-" + name,
					ConfigDir: "/root/.claude", StartedAt: instant,
				}); err != nil {
					t.Fatalf("PutSession: %v", err)
				}
				one, _, err := s.Session(context.Background(), ws.ID)
				if err != nil {
					t.Fatalf("Session: %v", err)
				}
				want = append(want, one)
			}
			slices.SortFunc(want, func(a, b Session) int { return strings.Compare(string(a.Workspace), string(b.Workspace)) })

			// Act
			got, err := s.Sessions(context.Background())

			// Assert
			if err != nil {
				t.Fatalf("Sessions: %v", err)
			}
			if !reflect.DeepEqual(got, want) {
				t.Fatalf("Sessions = %+v, want %+v", got, want)
			}
		})
	}
}

func TestSessionsSurfacesAFailedRead(t *testing.T) {
	// Arrange: a closed handle refuses every read.
	s, log := testStore(t)
	if err := s.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Act
	got, err := s.Sessions(context.Background())

	// Assert
	if err == nil {
		t.Fatalf("Sessions = nil error on a closed store, want the read's failure")
	}
	if got != nil {
		t.Fatalf("Sessions = %+v beside a failure, want none", got)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.sessions", Message: "refused the read"}); !ok {
		t.Fatalf("no ERROR daemon.wsm.sessions record; records = %+v", log.Records())
	}
}

// sessionsStub answers Sessions alone; every other DB method is the nil
// embedded interface, so a helper that reached past Sessions would panic.
type sessionsStub struct {
	DB
	sessions []Session
	err      error
	reads    int
}

func (s *sessionsStub) Sessions(context.Context) ([]Session, error) {
	s.reads++
	return s.sessions, s.err
}

func TestSessionsByWorkspace(t *testing.T) {
	tests := []struct {
		name     string
		sessions []Session
		want     map[WorkspaceID]Session
	}{
		{name: "no sessions", sessions: nil, want: map[WorkspaceID]Session{}},
		{
			name:     "each session under its own workspace",
			sessions: []Session{{Workspace: "a", VendorSessionID: "va"}, {Workspace: "b", VendorSessionID: "vb"}},
			want:     map[WorkspaceID]Session{"a": {Workspace: "a", VendorSessionID: "va"}, "b": {Workspace: "b", VendorSessionID: "vb"}},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			db := &sessionsStub{sessions: tc.sessions}

			// Act
			got, err := SessionsByWorkspace(context.Background(), db)

			// Assert
			if err != nil {
				t.Fatalf("SessionsByWorkspace: %v", err)
			}
			if !reflect.DeepEqual(got, tc.want) {
				t.Fatalf("SessionsByWorkspace = %+v, want %+v", got, tc.want)
			}
			if db.reads != 1 {
				t.Fatalf("bulk reads = %d, want exactly one", db.reads)
			}
		})
	}
}

func TestSessionsByWorkspaceSurfacesAFailedRead(t *testing.T) {
	// Arrange
	cause := errors.New("disk gone")
	db := &sessionsStub{err: cause}

	// Act
	got, err := SessionsByWorkspace(context.Background(), db)

	// Assert
	if err != cause {
		t.Fatalf("SessionsByWorkspace err = %v, want the read's own %v", err, cause)
	}
	if got != nil {
		t.Fatalf("SessionsByWorkspace = %+v beside a failure, want nil", got)
	}
}

func TestSessionsFailsWholeOnAHalfWrittenTerminal(t *testing.T) {
	// Arrange: one good row beside one corrupt row.
	s, log := testStore(t)
	good := testWorkspace(t, s)
	bad := testWorkspaceNamed(t, s, "second")
	for _, ws := range []Workspace{good, bad} {
		if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant}); err != nil {
			t.Fatalf("PutSession: %v", err)
		}
	}
	corrupt(t, s, `UPDATE sessions SET terminal_at = 1 WHERE workspace_id = ?`, bad.ID)

	// Act
	got, err := s.Sessions(context.Background())

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Table != "sessions" || refusal.Field != "terminal" || refusal.Row != string(bad.ID) {
		t.Fatalf("Sessions = %v, want a *DecodeError naming sessions.terminal on %s", err, bad.ID)
	}
	if got != nil {
		t.Fatalf("Sessions = %+v alongside the refusal, want nothing", got)
	}
	if !loggedOperation(log, "daemon.wsm.sessions", "error") {
		t.Fatalf("the decode failure was not logged at error: %v", log.Records())
	}
}

// TestSessionAndSessionsDecodeTheSameRow pins the shared column list
// (sessionSelectColumns): a row carrying every field, terminal and shim pid
// included, reads back identically through the single-record read and the
// bulk one, so neither read can select a column set the other does not.
func TestSessionAndSessionsDecodeTheSameRow(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	pid := 4242
	if err := s.PutSession(context.Background(), Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		SelectedConfigDir: "/root/.claude-alt", Model: "opus", PermissionMode: "default",
		StartedAt: instant, ShimPID: &pid,
		Terminal: &SessionTerminal{Kind: "killed", Detail: "KillWorkspace", At: instant.Add(time.Hour)},
	}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}

	// Act
	one, _, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	all, err := s.Sessions(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("Sessions: %v", err)
	}
	if len(all) != 1 {
		t.Fatalf("Sessions = %+v, want the one record", all)
	}
	if !reflect.DeepEqual(one, all[0]) {
		t.Fatalf("Session = %+v, Sessions[0] = %+v, want the same decoded row", one, all[0])
	}
}

func TestOwedField(t *testing.T) {
	cases := []struct {
		name string
		owed *OwedStartWork
		want string
	}{
		{name: "nothing owed", want: "none"},
		{name: "a compaction", owed: &OwedStartWork{Compact: true}, want: "compact"},
		{name: "a summary names its conversation", owed: &OwedStartWork{SummaryOf: "vendor-queue"}, want: "summary_of:vendor-queue"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := OwedField(tc.owed)

			// Assert
			if got != tc.want {
				t.Fatalf("OwedField(%+v) = %q, want %q", tc.owed, got, tc.want)
			}
		})
	}
}

func TestPutSessionRoundTripsTheKeepaliveRestore(t *testing.T) {
	tests := []struct {
		name     string
		restored *time.Time
	}{
		{name: "a keep-alive's restore", restored: &instant},
		{name: "a bring-up for work", restored: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			session := Session{
				Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
				Model: "opus", PermissionMode: "default", StartedAt: instant,
				KeepaliveRestoredAt: tt.restored,
			}

			// Act
			if err := s.PutSession(context.Background(), session); err != nil {
				t.Fatalf("PutSession: %v", err)
			}
			got, _, err := s.Session(context.Background(), ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("Session: %v", err)
			}
			if (got.KeepaliveRestoredAt == nil) != (tt.restored == nil) || (tt.restored != nil && !got.KeepaliveRestoredAt.Equal(*tt.restored)) {
				t.Fatalf("keep-alive restore = %v, want %v", got.KeepaliveRestoredAt, tt.restored)
			}
		})
	}
}

func TestPutSessionRoundTripsTheWorkBringUp(t *testing.T) {
	tests := []struct {
		name string
		work *time.Time
	}{
		{name: "a bring-up for work", work: &instant},
		{name: "a bring-up for no work", work: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			session := Session{
				Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
				Model: "opus", PermissionMode: "default", StartedAt: instant,
				WorkBroughtUpAt: tt.work,
			}

			// Act
			if err := s.PutSession(context.Background(), session); err != nil {
				t.Fatalf("PutSession: %v", err)
			}
			got, _, err := s.Session(context.Background(), ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("Session: %v", err)
			}
			if (got.WorkBroughtUpAt == nil) != (tt.work == nil) || (tt.work != nil && !got.WorkBroughtUpAt.Equal(*tt.work)) {
				t.Fatalf("work bring-up = %v, want %v", got.WorkBroughtUpAt, tt.work)
			}
		})
	}
}

func TestSessionInitializing(t *testing.T) {
	up := instant
	before, after := up.Add(-time.Minute), up.Add(time.Minute)
	tests := []struct {
		name  string
		s     Session
		ended *time.Time
		want  bool
	}{
		{name: "brought up for work with no turn closed since is initializing", s: Session{WorkBroughtUpAt: &up}, ended: &before, want: true},
		{name: "brought up for work on a workspace with no turn ever closed is initializing", s: Session{WorkBroughtUpAt: &up}, want: true},
		{name: "a turn closed since the bring-up ends it", s: Session{WorkBroughtUpAt: &up}, ended: &after, want: false},
		{name: "a bring-up for no work is not initializing", s: Session{}, want: false},
		{name: "a parked session is not initializing", s: Session{WorkBroughtUpAt: &up, Terminal: &SessionTerminal{Kind: TerminalParked}}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			if got := tt.s.Initializing(tt.ended); got != tt.want {
				t.Fatalf("Initializing = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestSessionBringUpHold(t *testing.T) {
	up := instant
	after := up.Add(time.Minute)
	tests := []struct {
		name  string
		s     Session
		ended *time.Time
		now   time.Time
		want  ShimHold
	}{
		{name: "initializing holds while it stands", s: Session{WorkBroughtUpAt: &up}, now: up.Add(time.Hour), want: ShimHold{Indefinite: true}},
		{name: "a user-asked start holds for the idle hold", s: Session{UserBroughtUpAt: &up}, now: up.Add(time.Minute), want: ShimHold{Until: up.Add(ShimIdleHold)}},
		{name: "a user-asked start past the idle hold holds nothing", s: Session{UserBroughtUpAt: &up}, now: up.Add(ShimIdleHold), want: ShimHold{}},
		{name: "a turn closed since a user-asked start ends its hold", s: Session{UserBroughtUpAt: &up}, ended: &after, now: after, want: ShimHold{}},
		{name: "a parked session holds nothing", s: Session{UserBroughtUpAt: &up, Terminal: &SessionTerminal{Kind: TerminalParked}}, now: up, want: ShimHold{}},
		{name: "a bring-up for neither holds nothing", s: Session{}, now: up, want: ShimHold{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			if got := tt.s.BringUpHold(tt.ended, tt.now); got != tt.want {
				t.Fatalf("BringUpHold = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestPutSessionRoundTripsTheUserBringUp(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	session := Session{
		Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1", ConfigDir: "/root/.claude",
		Model: "opus", PermissionMode: "default", StartedAt: instant, UserBroughtUpAt: &instant,
	}

	// Act
	if err := s.PutSession(context.Background(), session); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
	got, _, err := s.Session(context.Background(), ws.ID)

	// Assert
	if err != nil || got.UserBroughtUpAt == nil || !got.UserBroughtUpAt.Equal(instant) {
		t.Fatalf("Session = (%+v, %v), want the user bring-up at %v", got.UserBroughtUpAt, err, instant)
	}
}

// A PARK IS RECORDED ONLY THROUGH ParkSession, which accepts only a workspace
// whose remote control is off (owner ruling, 2026-11-27).

func putLiveSession(t *testing.T, s *store, ws Workspace) {
	t.Helper()
	if err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "v", StartedAt: instant}); err != nil {
		t.Fatalf("PutSession: %v", err)
	}
}

func TestParkSessionRecordsThePark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorktree(t, s)
	putLiveSession(t, s, ws)

	// Act
	err := s.ParkSession(context.Background(), ws.ID, "idle past the cutoff", instant)

	// Assert
	if err != nil {
		t.Fatalf("ParkSession: %v", err)
	}
	got, _, err := s.Session(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Session: %v", err)
	}
	if got.Terminal == nil || got.Terminal.Kind != TerminalParked || got.Terminal.Detail != "idle past the cutoff" || !got.Terminal.At.Equal(instant) {
		t.Fatalf("terminal = %+v, want the park with its detail and instant", got.Terminal)
	}
}

func TestParkSessionRefusesAWorkspaceInRemoteControlAndWritesNothing(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s) // a main worktree: remote control on by default
	putLiveSession(t, s, ws)

	// Act
	err := s.ParkSession(context.Background(), ws.ID, "idle past the cutoff", instant)

	// Assert
	if !errors.Is(err, ErrRemoteControlOn) {
		t.Fatalf("ParkSession = %v, want ErrRemoteControlOn", err)
	}
	got, _, _ := s.Session(context.Background(), ws.ID)
	if got.Terminal != nil {
		t.Fatalf("terminal = %+v, want none written beside the refusal", got.Terminal)
	}
	// The refusal is the store answering, at DEBUG: the caller states what it meant.
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "debug", Operation: "daemon.wsm.park_session", Message: "the workspace's remote control is on; the park was refused"}); !ok {
		t.Fatalf("records = %+v, want the refusal at DEBUG", log.Records())
	}
	if rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error"}); ok {
		t.Fatalf("ERROR record %+v, want none for an expected refusal", rec)
	}
}

func TestParkSessionRefusesAnUnknownSession(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorktree(t, s)

	// Act
	err := s.ParkSession(context.Background(), ws.ID, "idle", instant)

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("ParkSession = %v, want ErrNotFound", err)
	}
}

func TestParkSessionRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.ParkSession(context.Background(), "no-such-workspace", "idle", instant)

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("ParkSession = %v, want ErrNotFound", err)
	}
}

func TestParkSessionRefusesAParkOverADeletedSession(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorktree(t, s)
	putLiveSession(t, s, ws)
	if err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: "deleted", At: instant}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}

	// Act
	err := s.ParkSession(context.Background(), ws.ID, "idle", instant)

	// Assert
	if !errors.Is(err, ErrSessionDeleted) {
		t.Fatalf("ParkSession = %v, want ErrSessionDeleted", err)
	}
}

func TestSetSessionTerminalRefusesAParkAndLogsIt(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testLinkedWorktree(t, s)
	putLiveSession(t, s, ws)

	// Act
	err := s.SetSessionTerminal(context.Background(), ws.ID, SessionTerminal{Kind: TerminalParked, At: instant})

	// Assert
	if !errors.Is(err, ErrParkOutsideParkSession) {
		t.Fatalf("SetSessionTerminal = %v, want ErrParkOutsideParkSession", err)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.set_session_terminal",
		Message: "refused a park recorded outside ParkSession"}); !ok {
		t.Fatalf("records = %+v, want the refusal at error", log.Records())
	}
	got, _, _ := s.Session(context.Background(), ws.ID)
	if got.Terminal != nil {
		t.Fatalf("terminal = %+v, want none written", got.Terminal)
	}
}

func TestBindSessionOverAParkedSessionKeepsThePark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorktree(t, s)
	putLiveSession(t, s, ws)
	if err := s.ParkSession(context.Background(), ws.ID, "rebind", instant); err != nil {
		t.Fatalf("ParkSession: %v", err)
	}
	parked, _, _ := s.Session(context.Background(), ws.ID)
	parked.VendorSessionID = "chosen"

	// Act
	err := s.BindSession(context.Background(), parked, nil)

	// Assert
	if err != nil {
		t.Fatalf("BindSession = %v, want a carried park to bind", err)
	}
	got, _, _ := s.Session(context.Background(), ws.ID)
	if got.VendorSessionID != "chosen" || !got.Parked() {
		t.Fatalf("session = %+v, want the chosen conversation and the park kept", got)
	}
}

func TestBindSessionRefusesAParkDifferentFromTheStoredOne(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorktree(t, s)
	putLiveSession(t, s, ws)
	live, _, _ := s.Session(context.Background(), ws.ID)
	live.Terminal = &SessionTerminal{Kind: TerminalParked, At: instant}

	// Act
	err := s.BindSession(context.Background(), live, nil)

	// Assert
	if !errors.Is(err, ErrParkOutsideParkSession) {
		t.Fatalf("BindSession = %v, want ErrParkOutsideParkSession", err)
	}
	got, _, _ := s.Session(context.Background(), ws.ID)
	if got.Parked() {
		t.Fatalf("session = %+v, want no park written", got)
	}
}

func TestPutSessionRefusesAParkedRecord(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorktree(t, s)

	// Act
	err := s.PutSession(context.Background(), Session{Workspace: ws.ID, HostSessionID: "host-1", StartedAt: instant,
		Terminal: &SessionTerminal{Kind: TerminalParked, At: instant}})

	// Assert
	if !errors.Is(err, ErrParkOutsideParkSession) {
		t.Fatalf("PutSession = %v, want ErrParkOutsideParkSession", err)
	}
}
