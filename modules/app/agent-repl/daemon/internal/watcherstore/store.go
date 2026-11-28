// Package watcherstore is the Watcher service's own durable state: every
// subscription it follows (GitHub pull requests, merge queues and workflow
// runs, Slack threads), what each was told, the notices each is owed, the
// state of every linked pull request, and the Slack reaction initiator's
// settings and ledger.
//
// ITS FILE IS ITS OWN (services/AGENTS.md, "An auxiliary service is isolated
// from the daemon"): `watcher.db`, beside the daemon's state file, written
// only by this package through one connection. The daemon reads it only
// through a read-only attach of its own (wsm).
//
// THE DAEMON'S FILE IS READ, NEVER WRITTEN. The connection attaches the
// daemon's state file read-only as `daemon`, and reads only the tables it
// names: `workspaces` (whether a subscriber is open, and at which life),
// `workspace_links` (every linked pull request), `pull_request_owners` and
// `workspace_subscriptions` (the derived follows, follows.go), and
// `repositories` (the reaction initiator's repository).
//
// A SUBSCRIPTION IS LIVE WHILE ITS SUBSCRIBER IS OPEN AT ITS LIFE. Every
// subscription row records the life its subscriber was open at when it was
// taken; the daemon raises a workspace's life when it reopens it. Every read
// goes through the `live_*` views (schema.go), so a close ends every
// subscription at the instant the daemon's transaction commits, without a
// write to this file, and a reopened workspace holds none. The dead rows are
// deleted by SweepDead.
package watcherstore

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"net/url"
	"os"
	"path/filepath"
	"time"

	_ "modernc.org/sqlite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// WorkspaceID is the daemon-minted workspace identity.
type WorkspaceID = ids.WorkspaceID

// TurnID is the daemon-minted turn identity.
type TurnID = ids.TurnID

// Life is which life of a workspace a row belongs to (watcher.v1.WorkspaceLife).
type Life uint64

// The refusals every caller tells apart.
var (
	// ErrNotFound is a write or read about a record that is not there.
	ErrNotFound = errors.New("watcherstore: not found")
	// ErrSubscriberClosed is a subscription refused because its subscriber is
	// not open at the life the request was resolved in.
	ErrSubscriberClosed = errors.New("watcherstore: a closed workspace cannot subscribe")
	// ErrSubscriptionEnded is a write to a subscription whose pull request has
	// already ended.
	ErrSubscriptionEnded = errors.New("watcherstore: the pull request's subscription has ended")
)

// Store is the Watcher's state.
type Store struct {
	db   *sql.DB
	path string
	log  dlog.Logger
	now  func() time.Time
}

// pragmas are the writing connection's: WAL so the daemon's attach reads a
// consistent snapshot while this connection writes, a busy timeout so a
// momentarily locked file waits, and immediate transactions so every write
// takes its lock up front.
const pragmas = "_pragma=busy_timeout(5000)&_pragma=journal_mode(WAL)&_txlock=immediate"

// Open opens the Watcher's file at PATH, building it whole when it is absent
// (create.go), and attaches the daemon's state file DAEMONPATH read-only. A
// file built fresh imports the daemon's former watcher rows (import.go).
func Open(ctx context.Context, path, daemonPath string, log dlog.Logger) (*Store, error) {
	if path == "" || daemonPath == "" {
		return nil, fmt.Errorf("watcherstore: open names its file %q and the daemon's %q", path, daemonPath)
	}
	if _, err := os.Stat(daemonPath); err != nil {
		return nil, fmt.Errorf("watcherstore: the daemon's state file: %w", err)
	}
	fresh := false
	if _, err := os.Stat(path); errors.Is(err, os.ErrNotExist) {
		if err := create(ctx, path, daemonPath, log); err != nil {
			return nil, err
		}
		fresh = true
	} else if err != nil {
		return nil, fmt.Errorf("watcherstore: stat %s: %w", path, err)
	}
	s, err := openFile(ctx, path, daemonPath, log)
	if err != nil {
		return nil, err
	}
	if err := s.checkLayout(ctx); err != nil {
		s.Close()
		return nil, err
	}
	log.Info("watcher.store.open", "opened the Watcher's state", dlog.Context{"path": path, "daemon_path": daemonPath, "fresh": fresh})
	return s, nil
}

// openFile opens the connection on an existing file, attaches the daemon's,
// and declares the live views.
func openFile(ctx context.Context, path, daemonPath string, log dlog.Logger) (*Store, error) {
	dsn := (&url.URL{Scheme: "file", Path: path}).String() + "?" + pragmas
	db, err := sql.Open("sqlite", dsn)
	if err != nil {
		return nil, fmt.Errorf("watcherstore: open %s: %w", path, err)
	}
	// ONE CONNECTION: one writer, and the attach and the temporary views are
	// the connection's own, so every statement sees them.
	db.SetMaxOpenConns(1)
	if err := db.PingContext(ctx); err != nil {
		db.Close()
		return nil, fmt.Errorf("watcherstore: open %s: %w", path, err)
	}
	daemonURI := (&url.URL{Scheme: "file", Path: daemonPath}).String() + "?mode=ro"
	if _, err := db.ExecContext(ctx, `ATTACH DATABASE ? AS daemon`, daemonURI); err != nil {
		db.Close()
		return nil, fmt.Errorf("watcherstore: attach the daemon's state %s read-only: %w", daemonPath, err)
	}
	if _, err := db.ExecContext(ctx, liveViewsDDL); err != nil {
		db.Close()
		return nil, fmt.Errorf("watcherstore: declare the live views: %w", err)
	}
	return &Store{db: db, path: path, log: log, now: time.Now}, nil
}

// Close closes the connection.
func (s *Store) Close() error { return s.db.Close() }

// Path is the Watcher's file.
func (s *Store) Path() string { return s.path }

// write runs FN in one transaction, recording a failure under OP once.
func (s *Store) write(ctx context.Context, op string, fields dlog.Context, fn func(context.Context, *sql.Tx) error) error {
	tx, err := s.db.BeginTx(ctx, nil)
	if err != nil {
		err = fmt.Errorf("watcherstore: begin transaction: %w", err)
		s.logFailure(ctx, op, fields, err)
		return err
	}
	if err := fn(ctx, tx); err != nil {
		if rerr := tx.Rollback(); rerr != nil && !errors.Is(rerr, sql.ErrTxDone) {
			s.log.Error(op, "could not roll the transaction back", withError(fields, rerr))
		}
		switch {
		case errors.Is(err, ErrNotFound), errors.Is(err, ErrSubscriberClosed), errors.Is(err, ErrSubscriptionEnded):
			s.log.Debug(op, "the write was refused", withError(fields, err))
		default:
			s.logFailure(ctx, op, fields, err)
		}
		return err
	}
	if err := tx.Commit(); err != nil {
		err = fmt.Errorf("watcherstore: commit: %w", err)
		s.logFailure(ctx, op, fields, err)
		return err
	}
	return nil
}

// read runs FN, recording a failure under OP once.
func (s *Store) read(ctx context.Context, op string, fields dlog.Context, fn func(context.Context) error) error {
	if err := fn(ctx); err != nil {
		if errors.Is(err, ErrNotFound) {
			s.log.Debug(op, "the read found no such record", withError(fields, err))
			return err
		}
		s.logFailure(ctx, op, fields, err)
		return err
	}
	return nil
}

// logFailure records a failed read or write: at INFO when its caller's
// context ended (an orderly shutdown), at ERROR otherwise.
func (s *Store) logFailure(ctx context.Context, op string, fields dlog.Context, err error) {
	if ctx.Err() != nil {
		s.log.Info(op, "the store call ended with its caller's context", withError(fields, err))
		return
	}
	s.log.Error(op, "the store call failed, and a write in it was rolled back", withError(fields, err))
}

// q is the store's handle, for a read.
func (s *Store) q(context.Context) *sql.DB { return s.db }

// rowQuerier is what a single-row read runs on: a transaction or the handle.
type rowQuerier interface {
	QueryRowContext(ctx context.Context, query string, args ...any) *sql.Row
}

// querier is what a many-row read runs on: a transaction or the handle.
type querier interface {
	QueryContext(ctx context.Context, query string, args ...any) (*sql.Rows, error)
}

// listRows runs QUERY through Q and decodes every row with SCAN,
// all-or-nothing: one row that does not decode fails the whole read.
func listRows[T any](ctx context.Context, q querier, query string, scan func(interface{ Scan(...any) error }) (T, error), args ...any) ([]T, error) {
	rows, err := q.QueryContext(ctx, query, args...)
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var out []T
	for rows.Next() {
		row, err := scan(rows)
		if err != nil {
			return nil, err
		}
		out = append(out, row)
	}
	return out, rows.Err()
}

// touchedRow reports whether RES changed exactly one row or more.
func touchedRow(res sql.Result) (bool, error) {
	n, err := res.RowsAffected()
	return n > 0, err
}

// withError copies fields and stamps the error.
func withError(fields dlog.Context, err error) dlog.Context {
	out := make(dlog.Context, len(fields)+1)
	for k, v := range fields {
		out[k] = v
	}
	out["error"] = err.Error()
	return out
}

// nanos renders an instant as the integer this store keeps time in.
func nanos(t time.Time) int64 { return t.UTC().UnixNano() }

// fromNanos rebuilds an instant from the stored integer.
func fromNanos(n int64) time.Time { return time.Unix(0, n).UTC() }

// requireOpenSubscriber answers ErrNotFound for a workspace the daemon's
// registry does not hold and ErrSubscriberClosed for one that is not open at
// LIFE: closed, or reopened into a later life since the request was resolved.
func requireOpenSubscriber(ctx context.Context, tx *sql.Tx, ws WorkspaceID, life Life) error {
	var (
		closed  bool
		current int64
	)
	err := tx.QueryRowContext(ctx, `SELECT closed, life FROM daemon.workspaces WHERE id = ?`, ws).Scan(&closed, &current)
	if errors.Is(err, sql.ErrNoRows) {
		return fmt.Errorf("watcherstore: workspace %s: %w", ws, ErrNotFound)
	}
	if err != nil {
		return err
	}
	if closed || Life(current) != life {
		return ErrSubscriberClosed
	}
	return nil
}

// stateDir is where the file lives, for the temporary build (create.go).
func stateDir(path string) string { return filepath.Dir(path) }

// dropDeadInTx deletes SUBSCRIBER's rows of TABLE that WHERE (over ARGS)
// selects and that belong to a life other than LIFE, the subscriber's current
// one: a row of a life that ended still holds its key until SweepDead deletes
// it, so a write taking that key in the current life clears it first.
func dropDeadInTx(ctx context.Context, tx *sql.Tx, table string, subscriber WorkspaceID, life Life, where string, args ...any) error {
	_, err := tx.ExecContext(ctx, `DELETE FROM main.`+table+` WHERE subscriber = ? AND subscriber_life != ? AND `+where,
		append([]any{subscriber, life}, args...)...)
	return err
}

// currentLifeInTx answers SUBSCRIBER's life as the daemon's registry holds it
// now, the life a row written for a live subscription of it belongs to.
func currentLifeInTx(ctx context.Context, tx *sql.Tx, subscriber WorkspaceID) (Life, error) {
	var life int64
	err := tx.QueryRowContext(ctx, `SELECT life FROM daemon.workspaces WHERE id = ?`, subscriber).Scan(&life)
	if errors.Is(err, sql.ErrNoRows) {
		return 0, fmt.Errorf("watcherstore: workspace %s: %w", subscriber, ErrNotFound)
	}
	return Life(life), err
}
