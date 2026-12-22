package wsm

import (
	"context"
	"database/sql"
	"path/filepath"
	"slices"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
)

// testStore opens a fresh IN-MEMORY store (OpenInMemory), with a capturing
// logger, and closes it at the end of the test. A test whose subject is the
// FILE (reopening it, a second handle on it, migrating it, its read-only mode)
// uses fileStore instead.
func testStore(t *testing.T) (*store, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	handle, err := OpenInMemory(context.Background(), WithLogger(log))
	if err != nil {
		t.Fatalf("OpenInMemory: %v", err)
	}
	t.Cleanup(func() { handle.Close() })
	s, ok := handle.(*store)
	if !ok {
		t.Fatalf("Open returned %T, want *store", handle)
	}
	return s, log
}

// fileStore opens a fresh store on a real FILE in the test's own temp dir, for
// a test whose subject is the file itself. Its writes skip SQLite's forced
// flushes (WithUnsyncedWrites): the file is thrown away with the test.
func fileStore(t *testing.T) (*store, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	handle, err := Open(context.Background(), filepath.Join(t.TempDir(), "wsm.db"), WithLogger(log), WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	t.Cleanup(func() { handle.Close() })
	s, ok := handle.(*store)
	if !ok {
		t.Fatalf("Open returned %T, want *store", handle)
	}
	return s, log
}

// testWorkspace registers one workspace in a fresh temp dir, the arrangement
// almost every table's test needs before it can write a dependent row.
func testWorkspace(t *testing.T, s *store) Workspace {
	t.Helper()
	return testWorkspaceNamed(t, s, "sample")
}

// testWorkspaceNamed registers a SECOND workspace beside the first, for the
// tables whose subject is that one workspace's rows are not another's.
func testWorkspaceNamed(t *testing.T, s *store, name string) Workspace {
	t.Helper()
	dir := t.TempDir()
	ws, created, err := s.RegisterWorkspace(context.Background(), dir, RegisterFacts{
		Name: name, Branch: "feature", ParentBranch: "master", RepoDir: dir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if !created {
		t.Fatalf("RegisterWorkspace reported an existing record for a fresh store")
	}
	return ws
}

// testLinkedWorkspace registers a workspace on a LINKED worktree of a
// repository whose main worktree it registers first: the shape of every
// created workspace, which is never its repository's main workspace
// (IsMainWorktree). testWorkspace's workspace IS a main workspace, so a test
// that marks a one-shot uses this one.
func testLinkedWorkspace(t *testing.T, s *store) Workspace {
	t.Helper()
	return testLinkedWorkspaceNamed(t, s, "sample")
}

// testLinkedWorkspaceNamed is testLinkedWorkspace named NAME, in a repository
// of its own: the workspace to close or backlog, since a repository's lead
// (testWorkspace's) is never closed or backlogged (leadstaysopen.go).
func testLinkedWorkspaceNamed(t *testing.T, s *store, name string) Workspace {
	t.Helper()
	main := testWorkspaceNamed(t, s, "main of "+name)
	ws, created, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{
		Name: name, Branch: "feature", ParentBranch: "master", RepoDir: main.Dir,
	})
	if err != nil {
		t.Fatalf("RegisterWorkspace: %v", err)
	}
	if !created {
		t.Fatalf("RegisterWorkspace reported an existing record for a fresh linked worktree")
	}
	return ws
}

// corrupt runs one raw statement against the store, so a test can write the
// exact malformed row a decoder must refuse.
func corrupt(t *testing.T, s *store, query string, args ...any) {
	t.Helper()
	if _, err := s.db().ExecContext(context.Background(), query, args...); err != nil {
		t.Fatalf("corrupt %q: %v", query, err)
	}
}

// scalar reads one value back with raw SQL, so a test can assert what the row
// actually holds rather than what a getter reports.
func scalar[T any](t *testing.T, s *store, query string, args ...any) T {
	t.Helper()
	var out T
	if err := s.db().QueryRowContext(context.Background(), query, args...).Scan(&out); err != nil {
		t.Fatalf("scalar %q: %v", query, err)
	}
	return out
}

// said builds a submission carrying one text block, the minimum a held prompt
// must round-trip.
func said(text string) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{
		Content: &conversationv1.UserContent{
			Blocks: []*conversationv1.UserContentBlock{{
				Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
			}},
		},
	}
}

// firstText returns the first text block of a submission, for asserting a
// round trip without comparing whole proto messages.
func firstText(s *conversationv1.UserSaid) string {
	if s == nil || s.GetContent() == nil || len(s.GetContent().GetBlocks()) == 0 {
		return ""
	}
	return s.GetContent().GetBlocks()[0].GetText().GetText()
}

// instant is a fixed, non-zero instant: tests assert stored times exactly, so
// none of them reads the wall clock.
var instant = time.Date(2026, 8, 29, 12, 0, 0, 0, time.UTC)

// nullable reports whether a column is NULL for one row.
func isNull(t *testing.T, s *store, query string, args ...any) bool {
	t.Helper()
	var out sql.NullString
	if err := s.db().QueryRowContext(context.Background(), query, args...).Scan(&out); err != nil {
		t.Fatalf("isNull %q: %v", query, err)
	}
	return !out.Valid
}

// withoutMainWorktrees drops every repository's main-worktree row from ALL,
// and every space lead's: registering a repository files its merge queue and
// one-shots leads beside the main worktree, making a subsection files its
// lead, and the registry's one listing carries them all (listWorkspaces).
// Every repository a fixture registers holds its main worktree
// (registerMain), and a test whose subject is the rows it arranged, or their
// places, spells those rows alone.
func withoutMainWorktrees(t *testing.T, s *store, all []Workspace) []Workspace {
	t.Helper()
	repos, err := s.ListRepositories(context.Background())
	if err != nil {
		t.Fatalf("ListRepositories: %v", err)
	}
	mains := map[string]bool{}
	for _, repo := range repos {
		mains[repo.Dir] = true
	}
	return slices.DeleteFunc(slices.Clone(all), func(ws Workspace) bool { return mains[ws.Dir] || ws.Leads != LeadsNothing })
}

// isMainWorktree reports whether the workspace ID is its repository's main
// worktree.
func isMainWorktree(t *testing.T, s *store, id WorkspaceID) bool {
	t.Helper()
	var dir, repoDir string
	if err := s.db().QueryRowContext(context.Background(), `SELECT workspaces.dir, repositories.dir FROM workspaces JOIN repositories ON repositories.id = workspaces.repo_id WHERE workspaces.id = ?`, id).Scan(&dir, &repoDir); err != nil {
		t.Fatalf("read %s's main-worktree standing: %v", id, err)
	}
	return IsMainWorktree(dir, repoDir)
}

// hasRecord reports whether LOG holds a record at LEVEL under OP saying
// MESSAGE.
func hasRecord(log *dlog.TestLogger, level, op, message string) bool {
	_, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: level, Operation: op, Message: message})
	return ok
}

// mustForget forgets workspace ID through the store's own verb: the space
// tree refuses a raw delete that would orphan a member.
func mustForget(t *testing.T, s *store, id WorkspaceID) {
	t.Helper()
	if _, err := s.Forget(context.Background(), id); err != nil {
		t.Fatalf("Forget %s: %v", id, err)
	}
}
