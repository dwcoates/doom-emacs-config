package wsm

import (
	"context"
	"errors"
	"path/filepath"
	"testing"
	"time"
	"zettel/daemon/internal/sqlrows"
)

// sessionAt is a fixed instant the session tests record against.
var sessionAt = time.Date(2026, 10, 6, 9, 30, 0, 0, time.UTC)

func TestZettelSessionIsAbsentBeforeAnyBegan(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, found, err := s.ZettelSession(context.Background())

	// Assert
	if err != nil || found {
		t.Fatalf("ZettelSession = (found %v, %v), want (false, nil)", found, err)
	}
}

func TestAPutSessionReadsBackWhole(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	want := ZettelSession{StartedAt: sessionAt, Began: SessionBeganLogin}

	// Act
	if err := s.PutZettelSession(context.Background(), want); err != nil {
		t.Fatalf("PutZettelSession: %v", err)
	}
	got, found, err := s.ZettelSession(context.Background())

	// Assert
	if err != nil || !found || got != want {
		t.Fatalf("ZettelSession = (%+v, %v, %v), want (%+v, true, nil)", got, found, err, want)
	}
}

func TestANewSessionReplacesTheOldOneWhole(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	old := ZettelSession{StartedAt: sessionAt, Began: SessionBeganLogin}
	if err := s.PutZettelSession(context.Background(), old); err != nil {
		t.Fatalf("PutZettelSession: %v", err)
	}
	want := ZettelSession{StartedAt: sessionAt.Add(time.Hour), Began: SessionBeganEditorStart}

	// Act
	if err := s.PutZettelSession(context.Background(), want); err != nil {
		t.Fatalf("PutZettelSession: %v", err)
	}
	got, _, err := s.ZettelSession(context.Background())

	// Assert
	if err != nil || got != want {
		t.Fatalf("ZettelSession = (%+v, %v), want %+v", got, err, want)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM zettel_session`); n != 1 {
		t.Fatalf("session rows = %d, want the one singleton", n)
	}
}

func TestPutZettelSessionRefusesASessionTheTableCannotHold(t *testing.T) {
	tests := []struct {
		name    string
		session ZettelSession
	}{
		{name: "no start instant", session: ZettelSession{Began: SessionBeganLogin}},
		{name: "an unknown cause", session: ZettelSession{StartedAt: sessionAt, Began: "reboot"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)

			// Act
			err := s.PutZettelSession(context.Background(), tt.session)

			// Assert
			if err == nil {
				t.Fatal("PutZettelSession = nil, want a refusal")
			}
			if !loggedOperation(log, "daemon.wsm.put_zettel_session", "error") {
				t.Fatalf("the refusal was not recorded at ERROR: %v", log.Records())
			}
			if _, found, _ := s.ZettelSession(context.Background()); found {
				t.Fatal("a refused session was written")
			}
		})
	}
}

func TestPutZettelSessionRefusesAReadOnlyHandle(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	s.current.Store(&handleState{db: s.db(), readOnly: true})

	// Act
	err := s.PutZettelSession(context.Background(), ZettelSession{StartedAt: sessionAt, Began: SessionBeganLogin})

	// Assert
	if !errors.Is(err, ErrReadOnly) {
		t.Fatalf("PutZettelSession = %v, want ErrReadOnly", err)
	}
}

func TestAStoredSessionWithAnUnknownCauseIsADecodeError(t *testing.T) {
	// Arrange: the CHECK is dropped by rebuilding the table, so the decoder's
	// own refusal is what is exercised.
	s, _ := testStore(t)
	corrupt(t, s, `DROP TABLE zettel_session`)
	corrupt(t, s, `CREATE TABLE zettel_session (id INTEGER PRIMARY KEY, started_at INTEGER, began TEXT)`)
	corrupt(t, s, `INSERT INTO zettel_session VALUES (1, ?, 'reboot')`, sqlrows.Nanos(sessionAt))

	// Act
	_, _, err := s.ZettelSession(context.Background())

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Table != "zettel_session" {
		t.Fatalf("ZettelSession = %v, want a DecodeError on zettel_session", err)
	}
}

func TestTheMigrationAddsTheZettelSessionTable(t *testing.T) {
	// Arrange
	path := fixtureAt(t, 20)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-20 database: %v", err)
	}
	defer handle.Close()

	// Assert
	s := handle.(*store)
	if got := scalar[int](t, s, `SELECT count(*) FROM sqlite_master WHERE type = 'table' AND name = 'zettel_session'`); got != 1 {
		t.Fatalf("zettel_session tables after the migration = %d, want 1", got)
	}
}

func TestZettelSessionLogContextNamesEveryFact(t *testing.T) {
	// Arrange
	s := ZettelSession{StartedAt: sessionAt, Began: SessionBeganLogin}

	// Act
	got := s.LogContext()

	// Assert
	if len(got) != 2 || got["started_at"] != "2026-10-06T09:30:00Z" || got["began"] != "login" {
		t.Fatalf("LogContext = %v, want exactly the start and the cause named", got)
	}
}

func TestTheMigrationDropsTheSessionsTrafficColumns(t *testing.T) {
	// Arrange: a layout-25 file, whose session table still counts traffic.
	path := fixtureAt(t, 25)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-25 database: %v", err)
	}
	if err := handle.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Assert
	if got := tableColumns(t, path, "zettel_session"); got != "id,started_at,began" {
		t.Fatalf("zettel_session columns after the migration = %q, want id,started_at,began", got)
	}
}

func TestTheMigrationKeepsTheStandingSession(t *testing.T) {
	// Arrange: a layout-25 file holding a session with traffic counted.
	path := fixtureAt(t, 25)
	execRaw(t, path, `INSERT INTO zettel_session (id, started_at, began, bytes_received, bytes_sent) VALUES (1, ?, 'login', 900, 90)`, sqlrows.Nanos(sessionAt))

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-25 database: %v", err)
	}
	defer handle.Close()
	got, found, err := handle.(*store).ZettelSession(context.Background())

	// Assert
	want := ZettelSession{StartedAt: sessionAt, Began: SessionBeganLogin}
	if err != nil || !found || got != want {
		t.Fatalf("ZettelSession = (%+v, %v, %v), want (%+v, true, nil)", got, found, err, want)
	}
}

func TestAMigratedSessionTableMatchesAFreshOne(t *testing.T) {
	// Arrange: one file migrated from before the table existed, one created
	// at this build's layout.
	migrated := fixtureAt(t, 20)
	handle, err := Open(context.Background(), migrated, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-20 database: %v", err)
	}
	if err := handle.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}
	fresh := filepath.Join(t.TempDir(), "fresh.db")
	handle, err = Open(context.Background(), fresh, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open a fresh database: %v", err)
	}
	if err := handle.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Act
	got, want := tableColumns(t, migrated, "zettel_session"), tableColumns(t, fresh, "zettel_session")

	// Assert
	if got != want {
		t.Fatalf("migrated zettel_session columns = %q, a fresh file's = %q; the two routes drifted", got, want)
	}
}
