// Package watcherstoretest opens a Watcher store over a real daemon store
// for a test: the attach reads the daemon's own schema, so a test cannot pass
// over a table the daemon does not have.
//
// THE DAEMON'S SCHEMA IS BUILT ONCE PER TEST BINARY (every migration's
// schema is the expensive part), and every case opens its own copy of the
// template file (zettel-tests, pitfall 23).
package watcherstoretest

import (
	"context"
	"io"
	"os"
	"path/filepath"
	"sync"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/stateroot"
	"zettel/daemon/internal/tempdirs"
	"zettel/daemon/internal/wsm"
)

var (
	templateOnce sync.Once
	templatePath string
	templateErr  error
)

// template builds the template daemon file once per test binary.
func template(t testing.TB) string {
	t.Helper()
	templateOnce.Do(func() {
		dir, err := os.MkdirTemp("", "watcherstore-daemon-template-")
		if err != nil {
			templateErr = err
			return
		}
		templatePath = filepath.Join(dir, "wsm.db")
		db, err := wsm.Open(context.Background(), templatePath, wsm.WithLogger(dlog.Nowhere()))
		if err != nil {
			templateErr = err
			return
		}
		templateErr = db.Close()
	})
	if templateErr != nil {
		t.Fatalf("watcherstoretest: build the daemon template: %v", templateErr)
	}
	return templatePath
}

// CopyFile copies FROM to TO.
func CopyFile(t testing.TB, from, to string) {
	t.Helper()
	in, err := os.Open(from)
	if err != nil {
		t.Fatal(err)
	}
	defer in.Close()
	out, err := os.Create(to)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := io.Copy(out, in); err != nil {
		t.Fatal(err)
	}
	if err := out.Close(); err != nil {
		t.Fatal(err)
	}
}

// Guard admits the workspaces a case registers under its own temporary
// directory DIR, which the daemon's store refuses otherwise.
func Guard(t testing.TB, dir string) tempdirs.Guard {
	t.Helper()
	guard, err := tempdirs.New(os.TempDir(), filepath.Dir(dir))
	if err != nil {
		t.Fatalf("watcherstoretest: build the temporary-directory guard: %v", err)
	}
	return guard
}

// Daemon opens a fresh daemon store in DIR from the template, attaching the
// Watcher's file beside it, and answers its path.
func Daemon(t testing.TB, dir string) (wsm.DB, string) {
	t.Helper()
	path := filepath.Join(dir, "wsm.db")
	CopyFile(t, template(t), path)
	daemon, err := wsm.Open(context.Background(), path, wsm.WithLogger(dlog.Nowhere()),
		wsm.WithWatcherFile(filepath.Join(dir, stateroot.WatcherDBName)), wsm.WithTemporaryGuard(Guard(t, dir)))
	if err != nil {
		t.Fatalf("watcherstoretest: open the daemon store: %v", err)
	}
	t.Cleanup(func() { daemon.Close() })
	return daemon, path
}

// Opener opens a Watcher store at PATH over the daemon's at DAEMONPATH
// (watcherstore.Open), handed in so this package imports no store of its own
// and the store's own tests can use it.
type Opener[S io.Closer] func(ctx context.Context, path, daemonPath string, log dlog.Logger) (S, error)

// Open opens a fresh Watcher store with OPEN over a fresh daemon store in a
// temporary directory, logging to LOG, and answers the directory.
func Open[S io.Closer](t testing.TB, log dlog.Logger, open Opener[S]) (S, wsm.DB, string) {
	t.Helper()
	dir := t.TempDir()
	daemon, daemonPath := Daemon(t, dir)
	s, err := open(context.Background(), filepath.Join(dir, stateroot.WatcherDBName), daemonPath, log)
	if err != nil {
		t.Fatalf("watcherstoretest: open the Watcher store: %v", err)
	}
	t.Cleanup(func() { s.Close() })
	return s, daemon, dir
}

// Workspace registers a workspace named NAME in DAEMON, on a LINKED worktree
// under the test's temporary directory of a repository whose main checkout is
// registered first and stays open. A repository's lead is never backlogged or
// closed, so a test that closes its workspace needs one that is not the lead.
func Workspace(t testing.TB, daemon wsm.DB, name string) wsm.Workspace {
	t.Helper()
	repoDir := t.TempDir()
	if _, _, err := daemon.RegisterWorkspace(context.Background(), repoDir, wsm.RegisterFacts{Name: "main-of-" + name, Branch: "master", ParentBranch: "master", RepoDir: repoDir}); err != nil {
		t.Fatalf("watcherstoretest: RegisterWorkspace(main): %v", err)
	}
	dir := t.TempDir()
	ws, _, err := daemon.RegisterWorkspace(context.Background(), dir, wsm.RegisterFacts{Name: name, Branch: "feature", ParentBranch: "master", RepoDir: repoDir})
	if err != nil {
		t.Fatalf("watcherstoretest: RegisterWorkspace: %v", err)
	}
	return ws
}
