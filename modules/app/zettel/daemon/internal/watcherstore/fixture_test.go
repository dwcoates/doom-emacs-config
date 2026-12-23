package watcherstore

import (
	"context"
	"database/sql"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/tempdirs"
	"zettel/daemon/internal/watcherstore/watcherstoretest"
	"zettel/daemon/internal/wsm"
)

// THE DAEMON'S SIDE OF EVERY CASE IS THE REAL STATE STORE
// (watcherstoretest): the attach reads the daemon's own schema.

// daemonTemplate is a fresh daemon file built from the shared template.
func copyFile(t *testing.T, from, to string) { watcherstoretest.CopyFile(t, from, to) }

// testGuard admits the workspaces a case registers under DIR.
func testGuard(t *testing.T, dir string) tempdirs.Guard { return watcherstoretest.Guard(t, dir) }

// rig is one case's two stores: the Watcher's, under test, and the daemon's,
// which registers, links, closes and reopens the workspaces the Watcher reads
// through its attach.
type rig struct {
	*Store
	daemon wsm.DB
	dir    string
}

// testStore opens a fresh Watcher store over a fresh daemon store, and the
// Watcher store's test logger.
func testStore(t *testing.T) (*rig, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	s, daemon, dir := watcherstoretest.Open(t, log, Open)
	return &rig{Store: s, daemon: daemon, dir: dir}, log
}

// testWorkspace registers a workspace in the daemon's store.
func testWorkspace(t *testing.T, s *rig) wsm.Workspace {
	t.Helper()
	return testWorkspaceNamed(t, s, "sample")
}

// testWorkspaceNamed registers a workspace named NAME beside any other.
func testWorkspaceNamed(t *testing.T, s *rig, name string) wsm.Workspace {
	t.Helper()
	return watcherstoretest.Workspace(t, s.daemon, name)
}

// closeWorkspace closes WS in the daemon's store, as a user's close does.
func closeWorkspace(t *testing.T, s *rig, ws WorkspaceID) {
	t.Helper()
	if err := s.daemon.MarkFinished(context.Background(), ws, wsm.Finish{At: instant, By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
}

// reopenWorkspace reopens WS in the daemon's store, starting its next life.
func reopenWorkspace(t *testing.T, s *rig, ws WorkspaceID) {
	t.Helper()
	if err := s.daemon.Reopen(context.Background(), ws, "test-instance"); err != nil {
		t.Fatalf("Reopen: %v", err)
	}
}

// lifeOf reads WS's current life from the daemon's store.
func lifeOf(t *testing.T, s *rig, ws WorkspaceID) Life {
	t.Helper()
	record, err := s.daemon.Workspace(context.Background(), ws)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	return Life(record.Life)
}

// corrupt writes a row with raw SQL into the Watcher's file, for a test whose
// subject is a row the store itself never writes.
func corrupt(t *testing.T, s *rig, query string, args ...any) {
	t.Helper()
	if _, err := s.db.ExecContext(context.Background(), query, args...); err != nil {
		t.Fatalf("corrupt %q: %v", query, err)
	}
}

// scalar reads one value back with raw SQL from the Watcher's file.
func scalar[T any](t *testing.T, s *rig, query string, args ...any) T {
	t.Helper()
	var out T
	if err := s.db.QueryRowContext(context.Background(), query, args...).Scan(&out); err != nil {
		t.Fatalf("scalar %q: %v", query, err)
	}
	return out
}

// instant is every case's fixed time.
var instant = time.Date(2026, 8, 29, 12, 0, 0, 0, time.UTC)

// hasRecord reports whether LOG holds a record at LEVEL under OP saying
// MESSAGE.
func hasRecord(log *dlog.TestLogger, level, op, message string) bool {
	_, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: level, Operation: op, Message: message})
	return ok
}

// rawDB is the Watcher's file's connection, for a raw read.
func rawDB(s *rig) *sql.DB { return s.db }
