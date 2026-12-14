package wsrecord

import (
	"context"
	"database/sql"
	"errors"
	"path/filepath"
	"strconv"
	"testing"
	"time"
)

// seedDDL is the slice of the daemon's schema the reader reads: the named
// columns only. wsmcompat_test.go holds the reader to the real schema.
const seedDDL = `
CREATE TABLE repositories (id TEXT PRIMARY KEY, dir TEXT NOT NULL, name TEXT NOT NULL, default_branch TEXT NOT NULL);
CREATE TABLE workspaces (
  id TEXT PRIMARY KEY, repo_id TEXT NOT NULL, dir TEXT NOT NULL, name TEXT NOT NULL,
  branch TEXT NOT NULL, parent_branch TEXT NOT NULL, closed INTEGER NOT NULL,
  created_at INTEGER NOT NULL, last_activity_at INTEGER, last_selected_at INTEGER,
  merged_at INTEGER, closure_at INTEGER, closure_by TEXT, leads TEXT NOT NULL DEFAULT '');`

// seeded is a database file holding rows, written through a connection of
// the test's own.
func seeded(t *testing.T, rows ...string) Reader {
	t.Helper()
	path := filepath.Join(t.TempDir(), "wsm.db")
	db, err := sql.Open("sqlite", "file:"+path)
	if err != nil {
		t.Fatal(err)
	}
	defer func() { _ = db.Close() }()
	for _, stmt := range append([]string{seedDDL}, rows...) {
		if _, err := db.Exec(stmt); err != nil {
			t.Fatalf("seed %q: %v", stmt, err)
		}
	}
	return Reader{Path: path}
}

func nanos(t time.Time) int64 { return t.UnixNano() }

var (
	created  = time.Date(2026, 11, 1, 9, 0, 0, 0, time.UTC)
	selected = created.Add(time.Hour)
	merged   = created.Add(2 * time.Hour)
	closedAt = created.Add(3 * time.Hour)
)

func TestListWorkspacesDecodesEveryNamedColumn(t *testing.T) {
	// Arrange
	r := seeded(t, `INSERT INTO workspaces VALUES ('aa', 'r1', '/w/a', 'a', 'feat', 'master', 1, `+itoa(nanos(created))+`, NULL, `+itoa(nanos(selected))+`, `+itoa(nanos(merged))+`, `+itoa(nanos(closedAt))+`, 'merge', '')`)

	// Act
	got, err := r.ListWorkspaces(context.Background())

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if len(got) != 1 {
		t.Fatalf("read %d workspaces, want 1", len(got))
	}
	ws := got[0]
	if ws.ID != "aa" || ws.Repo != "r1" || ws.Dir != "/w/a" || ws.Name != "a" || ws.Branch != "feat" || ws.ParentBranch != "master" || !ws.Closed {
		t.Errorf("read %+v", ws)
	}
	if !ws.CreatedAt.Equal(created) || ws.LastActivityAt != nil || !ws.LastSelectedAt.Equal(selected) || !ws.MergedAt.Equal(merged) {
		t.Errorf("read instants %v %v %v %v", ws.CreatedAt, ws.LastActivityAt, ws.LastSelectedAt, ws.MergedAt)
	}
	if ws.Closure == nil || !ws.Closure.At.Equal(closedAt) || ws.Closure.By != CloseByMerge {
		t.Errorf("read closure %+v", ws.Closure)
	}
}

func TestListWorkspacesReadsAnOpenWorkspaceWithNoClosure(t *testing.T) {
	r := seeded(t, `INSERT INTO workspaces VALUES ('aa', 'r1', '/w/a', 'a', 'feat', 'master', 0, 1, NULL, NULL, NULL, NULL, NULL, '')`)

	got, err := r.ListWorkspaces(context.Background())

	if err != nil || len(got) != 1 || got[0].Closure != nil || got[0].Closed {
		t.Fatalf("read %+v, %v", got, err)
	}
}

func TestListWorkspacesReadsEverySpaceLead(t *testing.T) {
	for _, leads := range []string{"repository", "subsection", "one_shots", "merge_queue"} {
		t.Run(leads, func(t *testing.T) {
			// Arrange
			r := seeded(t, `INSERT INTO workspaces VALUES ('ld', 'r1', '/w/space-ld', 'Space', 'space-ld', 'master', 0, 1, NULL, NULL, NULL, NULL, NULL, '`+leads+`')`)

			// Act
			got, err := r.ListWorkspaces(context.Background())

			// Assert
			if err != nil || len(got) != 1 || got[0].ID != "ld" || got[0].Dir != "/w/space-ld" || got[0].Closed {
				t.Fatalf("read %+v, %v; want the open lead", got, err)
			}
		})
	}
}

func TestListWorkspacesRefusesACorruptCloseRecord(t *testing.T) {
	for _, tc := range []struct {
		name, row, field string
	}{
		{"an instant without a cause", `('aa', 'r', '/w', 'a', 'b', 'm', 1, 1, NULL, NULL, NULL, 5, NULL, '')`, "closure_by"},
		{"a cause without an instant", `('aa', 'r', '/w', 'a', 'b', 'm', 1, 1, NULL, NULL, NULL, NULL, 'user', '')`, "closure_by"},
		{"an open workspace carrying one", `('aa', 'r', '/w', 'a', 'b', 'm', 0, 1, NULL, NULL, NULL, 5, 'user', '')`, "closure_at"},
		{"an unknown cause", `('aa', 'r', '/w', 'a', 'b', 'm', 1, 1, NULL, NULL, NULL, 5, 'gremlin', '')`, "closure_by"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			r := seeded(t, `INSERT INTO workspaces VALUES `+tc.row)

			got, err := r.ListWorkspaces(context.Background())

			var corrupt *CorruptRow
			if !errors.As(err, &corrupt) || corrupt.Field != tc.field || corrupt.Row != "aa" {
				t.Fatalf("read %+v, %v; want a corrupt %s", got, err, tc.field)
			}
		})
	}
}

func TestListRepositoriesReadsEveryRepository(t *testing.T) {
	r := seeded(t, `INSERT INTO repositories VALUES ('r2', '/b', 'b', 'main'), ('r1', '/a', 'a', 'master')`)

	got, err := r.ListRepositories(context.Background())

	if err != nil {
		t.Fatal(err)
	}
	want := []Repository{{ID: "r1", Dir: "/a", Name: "a", DefaultBranch: "master"}, {ID: "r2", Dir: "/b", Name: "b", DefaultBranch: "main"}}
	if len(got) != 2 || got[0] != want[0] || got[1] != want[1] {
		t.Fatalf("read %+v, want %+v", got, want)
	}
}

func TestAMissingDatabaseIsErrNoDatabase(t *testing.T) {
	r := Reader{Path: filepath.Join(t.TempDir(), "wsm.db")}

	for name, read := range map[string]func() error{
		"workspaces":   func() error { _, err := r.ListWorkspaces(context.Background()); return err },
		"repositories": func() error { _, err := r.ListRepositories(context.Background()); return err },
	} {
		t.Run(name, func(t *testing.T) {
			if err := read(); !errors.Is(err, ErrNoDatabase) {
				t.Fatalf("read answered %v, want ErrNoDatabase", err)
			}
		})
	}
}

func TestTheReaderNeverWrites(t *testing.T) {
	r := seeded(t)
	db, err := r.open()
	if err != nil {
		t.Fatal(err)
	}
	defer func() { _ = db.Close() }()

	_, err = db.Exec(`INSERT INTO repositories VALUES ('r', '/r', 'r', 'm')`)

	if err == nil {
		t.Fatal("a write through the reader's connection succeeded")
	}
}

func TestLastTouchedIsTheNewestStamp(t *testing.T) {
	activity := created.Add(4 * time.Hour)
	for _, tc := range []struct {
		name   string
		ws     Workspace
		signal string
		at     time.Time
	}{
		{"creation alone", Workspace{CreatedAt: created}, "workspace_created", created},
		{"a selection", Workspace{CreatedAt: created, LastSelectedAt: &selected}, "workspace_selected", selected},
		{"a merge after a selection", Workspace{CreatedAt: created, LastSelectedAt: &selected, MergedAt: &merged}, "workspace_merged", merged},
		{"a close", Workspace{CreatedAt: created, MergedAt: &merged, Closure: &Closure{At: closedAt}}, "workspace_closed", closedAt},
		{"activity after the close", Workspace{CreatedAt: created, LastActivityAt: &activity, Closure: &Closure{At: closedAt}}, "workspace_activity", activity},
	} {
		t.Run(tc.name, func(t *testing.T) {
			got := tc.ws.LastTouched()

			if got.Signal != tc.signal || !got.At.Equal(tc.at) {
				t.Fatalf("LastTouched = %+v, want %s at %v", got, tc.signal, tc.at)
			}
		})
	}
}

func itoa(n int64) string { return strconv.FormatInt(n, 10) }

func TestADatabaseWithNoSchemaYetIsErrNoDatabase(t *testing.T) {
	// Arrange: a database file the daemon has opened but not yet migrated.
	path := filepath.Join(t.TempDir(), "wsm.db")
	db, err := sql.Open("sqlite", "file:"+path)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := db.Exec(`CREATE TABLE repositories (id TEXT)`); err != nil {
		t.Fatal(err)
	}
	_ = db.Close()
	r := Reader{Path: path}

	// Act
	_, err = r.ListWorkspaces(context.Background())

	// Assert
	if !errors.Is(err, ErrNoDatabase) {
		t.Fatalf("ListWorkspaces = %v, want ErrNoDatabase", err)
	}
}
