package wsrecord

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"net/url"
	"time"

	"zettel/daemon/internal/ids"

	_ "modernc.org/sqlite"
)

// busyMillis is how long a read waits for the daemon's writer, the
// busy_timeout the daemon's own state database opens with (wsm's
// writingPragmas). A WAL reader waits only on a checkpoint that must reset the
// log, so this bound is the daemon's own and is rarely reached.
const busyMillis = 5000

// ErrNoDatabase is a state root whose daemon has written no records yet: no
// database file, or one whose schema the daemon is still creating (a fresh
// install, a daemon whose state is in memory). There is no record to judge
// by, so nothing is swept. It is an expected condition, never an error.
var ErrNoDatabase = errors.New("wsrecord: the daemon's database does not exist")

// The named columns read, and only these. Each matches the wsm column of the
// same name (wsm/schema.go, wsm/workspaces.go's workspaceColumns).
//
// EVERY ROW IS READ, A SPACE'S LEAD INCLUDED. A lead is a normal workspace
// with a worktree of its own (wsm's spaces.go), cut at its default branch and
// often never committed on, so a sweep that did not know it would judge that
// worktree an ownerless one whose changes had landed: the reaper removed the
// worktrees and branches of open subsection and one-shots leads, leaving
// each open with its directory gone.
const (
	workspaceSelect  = `SELECT id, repo_id, dir, name, branch, parent_branch, closed, created_at, last_activity_at, last_selected_at, merged_at, closure_at, closure_by FROM workspaces ORDER BY created_at, id`
	repositorySelect = `SELECT id, dir, name, default_branch FROM repositories ORDER BY id`
)

// Reader reads the daemon's database at Path through a read-only connection
// of its own. Each read opens the file and closes it, so the service holds no
// handle on the daemon's database between sweeps.
type Reader struct {
	Path string
}

// open answers a read-only handle on the existing database.
func (r Reader) open() (*sql.DB, error) {
	if r.Path == "" {
		panic("wsrecord: a Reader needs the database's path")
	}
	dsn := (&url.URL{Scheme: "file", Path: r.Path}).String() +
		fmt.Sprintf("?mode=ro&_pragma=busy_timeout(%d)&_pragma=query_only(1)", busyMillis)
	db, err := sql.Open("sqlite", dsn)
	if err != nil {
		return nil, fmt.Errorf("wsrecord: open the daemon's database %s: %w", r.Path, err)
	}
	return db, nil
}

// read runs fn over a read-only handle, closing it after.
func (r Reader) read(ctx context.Context, fn func(*sql.DB) error) error {
	db, err := r.open()
	if err != nil {
		return err
	}
	defer func() { _ = db.Close() }()
	if err := db.PingContext(ctx); err != nil {
		if isMissing(err) {
			return fmt.Errorf("%w: %s", ErrNoDatabase, r.Path)
		}
		return fmt.Errorf("wsrecord: open the daemon's database %s: %w", r.Path, err)
	}
	var tables int
	if err := db.QueryRowContext(ctx, `SELECT count(*) FROM sqlite_master WHERE type = 'table' AND name IN ('workspaces', 'repositories')`).Scan(&tables); err != nil {
		return fmt.Errorf("wsrecord: read the daemon's schema in %s: %w", r.Path, err)
	}
	if tables != 2 {
		return fmt.Errorf("%w: %s holds no workspace records yet", ErrNoDatabase, r.Path)
	}
	return fn(db)
}

// isMissing reports whether opening a read-only database failed because the
// file is not there (SQLite's CANTOPEN on a read-only open).
func isMissing(err error) bool {
	var coded interface{ Code() int }
	const sqliteCantOpen = 14
	return errors.As(err, &coded) && coded.Code()&0xff == sqliteCantOpen
}

// ListWorkspaces reads every workspace record, all-or-nothing: a corrupt row
// fails the whole read rather than dropping out of it.
func (r Reader) ListWorkspaces(ctx context.Context) ([]Workspace, error) {
	var out []Workspace
	err := r.read(ctx, func(db *sql.DB) error {
		rows, err := db.QueryContext(ctx, workspaceSelect)
		if err != nil {
			return fmt.Errorf("wsrecord: read the workspaces: %w", err)
		}
		defer func() { _ = rows.Close() }()
		for rows.Next() {
			ws, err := scanWorkspace(rows)
			if err != nil {
				return err
			}
			out = append(out, ws)
		}
		if err := rows.Err(); err != nil {
			return fmt.Errorf("wsrecord: read the workspaces: %w", err)
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// ListRepositories reads every repository record, all-or-nothing.
func (r Reader) ListRepositories(ctx context.Context) ([]Repository, error) {
	var out []Repository
	err := r.read(ctx, func(db *sql.DB) error {
		rows, err := db.QueryContext(ctx, repositorySelect)
		if err != nil {
			return fmt.Errorf("wsrecord: read the repositories: %w", err)
		}
		defer func() { _ = rows.Close() }()
		for rows.Next() {
			var repo Repository
			if err := rows.Scan(&repo.ID, &repo.Dir, &repo.Name, &repo.DefaultBranch); err != nil {
				return fmt.Errorf("wsrecord: read a repository: %w", err)
			}
			out = append(out, repo)
		}
		if err := rows.Err(); err != nil {
			return fmt.Errorf("wsrecord: read the repositories: %w", err)
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// CorruptRow is a stored value no daemon writes.
type CorruptRow struct {
	Row   string
	Field string
	Err   error
}

func (e *CorruptRow) Error() string {
	return fmt.Sprintf("wsrecord: workspace %s: field %s: %v", e.Row, e.Field, e.Err)
}

func (e *CorruptRow) Unwrap() error { return e.Err }

// scanWorkspace decodes one row of workspaceSelect.
func scanWorkspace(row interface{ Scan(...any) error }) (Workspace, error) {
	var (
		ws                         Workspace
		id, repo                   string
		created                    int64
		activity, selected, merged sql.NullInt64
		closedAt                   sql.NullInt64
		closedBy                   sql.NullString
	)
	if err := row.Scan(&id, &repo, &ws.Dir, &ws.Name, &ws.Branch, &ws.ParentBranch, &ws.Closed, &created, &activity, &selected, &merged, &closedAt, &closedBy); err != nil {
		return Workspace{}, fmt.Errorf("wsrecord: read a workspace: %w", err)
	}
	ws.ID, ws.Repo, ws.CreatedAt = ids.WorkspaceID(id), ids.RepoID(repo), fromNanos(created)
	ws.LastActivityAt, ws.LastSelectedAt, ws.MergedAt = optional(activity), optional(selected), optional(merged)
	closure, err := decodeClosure(ws, closedAt, closedBy)
	if err != nil {
		return Workspace{}, err
	}
	ws.Closure = closure
	return ws, nil
}

// decodeClosure rebuilds a row's close record exactly as wsm decodes it: the
// instant and the cause are written together and only on a closed row, so a
// row with one and not the other, or an open row with either, is corrupt.
func decodeClosure(ws Workspace, at sql.NullInt64, by sql.NullString) (*Closure, error) {
	if at.Valid != by.Valid {
		return nil, &CorruptRow{Row: string(ws.ID), Field: "closure_by", Err: errors.New("a close records its instant and its cause together")}
	}
	if !at.Valid {
		return nil, nil
	}
	if !ws.Closed {
		return nil, &CorruptRow{Row: string(ws.ID), Field: "closure_at", Err: errors.New("only a closed workspace carries a close record")}
	}
	cause := CloseCause(by.String)
	if !cause.valid() {
		return nil, &CorruptRow{Row: string(ws.ID), Field: "closure_by", Err: fmt.Errorf("unknown close cause %q", by.String)}
	}
	return &Closure{At: fromNanos(at.Int64), By: cause}, nil
}

// fromNanos is a stored instant, the store's nanoseconds since the epoch.
func fromNanos(n int64) time.Time { return time.Unix(0, n).UTC() }

// optional is a nullable stored instant.
func optional(n sql.NullInt64) *time.Time {
	if !n.Valid {
		return nil
	}
	t := fromNanos(n.Int64)
	return &t
}
