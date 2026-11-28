// Package newsdigeststore is the news digest service's own durable state: a
// SQLite file the service alone writes. It holds the cadence (when the last
// run ended), the baseline and the sources' snapshots the next run diffs
// against, the digest that stands, the newest digest kept for a redisplay, and
// the items of every digest of the retained week.
//
// The service never writes the daemon's database. A file this one is empty of
// state is filled once, at the service's first start, from the daemon's own
// copy of the same tables, which it reads through a read-only connection
// (ImportFromDaemon); the daemon's tables are left as they are.
//
// The stored overlays are encoded newsdigest.v1.DigestOverlay, which decodes
// the frontend.v1.NewsDigestOverlay the daemon stored before the service
// existed: the two spellings share their field numbers.
package newsdigeststore

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"os"
	"time"

	_ "modernc.org/sqlite"

	"agent-repld/internal/dlog"
)

// pragmas are the pragmas of every connection on the file: WAL for durable
// reads, busy_timeout so a momentarily locked file waits instead of failing,
// and immediate transactions so a writer takes its lock up front.
const pragmas = "_pragma=busy_timeout(5000)&_pragma=journal_mode(WAL)&_txlock=immediate"

// schemaVersion is the layout this code writes. The layout is add-only.
const schemaVersion = 1

// ddl is the layout. news_digest is a SINGLETON (CHECK (id = 1) makes "one
// digest state" structural). news_digest_sources holds each watched source's
// snapshot as of the last recorded reading, in the meaning the newsdigest
// package gives it. news_digest_items holds the encoded
// newsdigest.v1.DigestItem of every item of every retained run, with its
// regression-risk mark (NULL when unmarked).
const ddl = `
CREATE TABLE IF NOT EXISTS news_digest (
  id               INTEGER PRIMARY KEY CHECK (id = 1),
  last_run_end     INTEGER NOT NULL,
  baseline         INTEGER,
  latest_digest_id TEXT,
  standing         BLOB,
  latest_overlay   BLOB,
  latest_made_at   INTEGER,
  history_since    INTEGER
);

CREATE TABLE IF NOT EXISTS news_digest_sources (
  source_key TEXT PRIMARY KEY,
  snapshot   TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS news_digest_items (
  run_end  INTEGER NOT NULL,
  position INTEGER NOT NULL,
  item     BLOB NOT NULL,
  risk     TEXT,
  PRIMARY KEY (run_end, position)
);
`

// Operations the store's records carry.
const (
	opOpen   = "daemon.newsdigeststore.open"
	opRecord = "daemon.newsdigeststore.record_run"
	opImport = "daemon.newsdigeststore.import"
)

// State is the news digest's whole durable state.
type State struct {
	// LastRunEnd is when the last run ended; zero when no run ever has.
	LastRunEnd time.Time
	// Baseline is the end of the last run whose reading was recorded; zero
	// when none was.
	Baseline time.Time
	// LatestID is the newest digest ever minted; empty when none was.
	LatestID string
	// Standing is the encoded overlay of the digest that stands; nil when
	// none stands.
	Standing []byte
	// LatestOverlay is the encoded overlay of the newest digest minted, kept
	// whether or not it stands; nil when none was kept.
	LatestOverlay []byte
	// LatestMadeAt is when the newest digest was minted (its run's end); zero
	// when unknown.
	LatestMadeAt time.Time
	// HistorySince is the start of the span the item history covers: what the
	// first run that kept items covered. Zero when no run has kept items.
	HistorySince time.Time
	// Snapshots are the sources' recorded snapshots, by source key.
	Snapshots map[string]string
}

// Run is one finished run, recorded whole.
type Run struct {
	// EndedAt is when the run ended: the cadence's new origin. Required.
	EndedAt time.Time
	// Recorded is whether the run's reading is kept: its EndedAt becomes the
	// baseline and Snapshots replace the named sources'. A run whose model
	// failed, or that read no source, keeps nothing but its end, so the next
	// run reads the same material again.
	Recorded bool
	// Snapshots are the sources read this run, by source key. Only a Recorded
	// run may carry them.
	Snapshots map[string]string
	// Digest is the digest the run made, which now stands; nil when it made
	// none (any digest already standing is left standing).
	Digest *Minted
	// History is the digest's items, kept for the weekly section, and the
	// pruning of older ones. Only a run that made a digest carries it.
	History *History
}

// History is what one digest-making run keeps of its items.
type History struct {
	// CoversFrom is the start of the span the run's digest covers. The first
	// run that keeps items makes it the history's start. Required.
	CoversFrom time.Time
	// Items are the digest's items, in its order. Never empty.
	Items []KeptItem
	// KeepSince prunes every kept item of a run that ended before it.
	// Required, and never after the run's end.
	KeepSince time.Time
}

// KeptItem is one item of a digest, as kept.
type KeptItem struct {
	// Item is the encoded newsdigest.v1.DigestItem. Required.
	Item []byte
	// Risk is the one-line reason the item could regress agent-repl; empty
	// when the model did not mark it.
	Risk string
}

// Risk is one kept item that was marked as a regression risk.
type Risk struct {
	// RunEnd is when the run that kept it ended.
	RunEnd time.Time
	// Item is the encoded newsdigest.v1.DigestItem.
	Item []byte
	// Reason is why it could regress agent-repl. Never empty.
	Reason string
}

// Minted is a digest a run made.
type Minted struct {
	// ID is the digest's opaque identity. Required.
	ID string
	// Overlay is the encoded newsdigest.v1.DigestOverlay. Required.
	Overlay []byte
}

// DecodeError is a stored row that breaks the invariants the store writes.
type DecodeError struct {
	Table, Row, Field string
	Err               error
}

func (e *DecodeError) Error() string {
	return fmt.Sprintf("newsdigeststore: %s row %s field %s: %v", e.Table, e.Row, e.Field, e.Err)
}

func (e *DecodeError) Unwrap() error { return e.Err }

// Store is the service's SQLite file.
type Store struct {
	db  *sql.DB
	log dlog.Logger
}

// Open opens the file at path, creating it and its layout when absent. A file
// from a layout newer than this code is refused rather than written.
func Open(ctx context.Context, path string, log dlog.Logger) (*Store, error) {
	db, err := sql.Open("sqlite", path+"?"+pragmas)
	if err != nil {
		log.Error(opOpen, "the news digest state file could not be opened", dlog.Context{"path": path, "cause": err.Error()})
		return nil, fmt.Errorf("newsdigeststore: open %s: %w", path, err)
	}
	// One connection: the service is the file's only writer, and a single
	// connection makes its transactions strictly serial.
	db.SetMaxOpenConns(1)
	s := &Store{db: db, log: log}
	if err := s.prepare(ctx); err != nil {
		_ = db.Close()
		log.Error(opOpen, "the news digest state file could not be prepared", dlog.Context{"path": path, "cause": err.Error()})
		return nil, err
	}
	return s, nil
}

// prepare creates the layout and stamps its version.
func (s *Store) prepare(ctx context.Context) error {
	var version int
	if err := s.db.QueryRowContext(ctx, `PRAGMA user_version`).Scan(&version); err != nil {
		return fmt.Errorf("newsdigeststore: read the layout version: %w", err)
	}
	if version > schemaVersion {
		return fmt.Errorf("newsdigeststore: the file's layout %d is newer than this build's %d", version, schemaVersion)
	}
	if _, err := s.db.ExecContext(ctx, ddl); err != nil {
		return fmt.Errorf("newsdigeststore: create the layout: %w", err)
	}
	if version < schemaVersion {
		if _, err := s.db.ExecContext(ctx, fmt.Sprintf(`PRAGMA user_version = %d`, schemaVersion)); err != nil {
			return fmt.Errorf("newsdigeststore: stamp the layout version: %w", err)
		}
	}
	return nil
}

// Close closes the file.
func (s *Store) Close() error { return s.db.Close() }

func nanos(t time.Time) int64     { return t.UTC().UnixNano() }
func fromNanos(n int64) time.Time { return time.Unix(0, n).UTC() }

// State loads the durable state. A file on which no run was ever recorded
// answers the zero state, which is the "never run" fact rather than a missing
// one.
func (s *Store) State(ctx context.Context) (State, error) {
	return readState(ctx, s.db)
}

// querier is what readState reads through: the service's own connection, or the
// read-only one over the daemon's file.
type querier interface {
	QueryRowContext(ctx context.Context, query string, args ...any) *sql.Row
	QueryContext(ctx context.Context, query string, args ...any) (*sql.Rows, error)
}

func readState(ctx context.Context, q querier) (State, error) {
	var (
		lastRunEnd int64
		baseline   sql.NullInt64
		latest     sql.NullString
		standing   []byte
		overlay    []byte
		madeAt     sql.NullInt64
		since      sql.NullInt64
	)
	loaded := State{Snapshots: map[string]string{}}
	err := q.QueryRowContext(ctx,
		`SELECT last_run_end, baseline, latest_digest_id, standing, latest_overlay, latest_made_at, history_since FROM news_digest WHERE id = 1`).
		Scan(&lastRunEnd, &baseline, &latest, &standing, &overlay, &madeAt, &since)
	switch {
	case errors.Is(err, sql.ErrNoRows):
	case err != nil:
		return State{}, err
	default:
		loaded.LastRunEnd = fromNanos(lastRunEnd)
		if baseline.Valid {
			loaded.Baseline = fromNanos(baseline.Int64)
		}
		loaded.LatestID = latest.String
		if standing != nil && !latest.Valid {
			return State{}, &DecodeError{Table: "news_digest", Row: "1", Field: "standing",
				Err: errors.New("a standing digest carries the id it was minted with")}
		}
		loaded.Standing = standing
		loaded.LatestOverlay = overlay
		if madeAt.Valid {
			loaded.LatestMadeAt = fromNanos(madeAt.Int64)
		}
		if since.Valid {
			loaded.HistorySince = fromNanos(since.Int64)
		}
	}
	rows, err := q.QueryContext(ctx, `SELECT source_key, snapshot FROM news_digest_sources ORDER BY source_key`)
	if err != nil {
		return State{}, err
	}
	defer rows.Close()
	for rows.Next() {
		var key, snapshot string
		if err := rows.Scan(&key, &snapshot); err != nil {
			return State{}, err
		}
		loaded.Snapshots[key] = snapshot
	}
	if err := rows.Err(); err != nil {
		return State{}, err
	}
	return loaded, nil
}

// tx runs fn in one transaction.
func (s *Store) tx(ctx context.Context, fn func(*sql.Tx) error) error {
	tx, err := s.db.BeginTx(ctx, nil)
	if err != nil {
		return err
	}
	if err := fn(tx); err != nil {
		_ = tx.Rollback()
		return err
	}
	return tx.Commit()
}

// RecordRun records one finished run in one transaction: its end, and when it
// is Recorded its baseline and snapshots, and its digest when it made one. A
// malformed run is a bug in the caller and is refused loudly.
func (s *Store) RecordRun(ctx context.Context, run Run) error {
	fields := dlog.Context{"ended_at": run.EndedAt.UTC().Format(time.RFC3339Nano), "recorded": run.Recorded,
		"sources": len(run.Snapshots), "digest": run.Digest != nil, "kept_items": keptItems(run.History)}
	if err := validateRun(run); err != nil {
		fields["cause"] = err.Error()
		s.log.Error(opRecord, "refused a malformed news digest run", fields)
		return err
	}
	err := s.tx(ctx, func(tx *sql.Tx) error {
		if _, err := tx.ExecContext(ctx,
			`INSERT INTO news_digest (id, last_run_end) VALUES (1, ?)
			 ON CONFLICT(id) DO UPDATE SET last_run_end = excluded.last_run_end`, nanos(run.EndedAt)); err != nil {
			return err
		}
		if run.Recorded {
			if _, err := tx.ExecContext(ctx, `UPDATE news_digest SET baseline = ? WHERE id = 1`, nanos(run.EndedAt)); err != nil {
				return err
			}
		}
		for key, snapshot := range run.Snapshots {
			if _, err := tx.ExecContext(ctx,
				`INSERT INTO news_digest_sources (source_key, snapshot) VALUES (?, ?)
				 ON CONFLICT(source_key) DO UPDATE SET snapshot = excluded.snapshot`, key, snapshot); err != nil {
				return err
			}
		}
		if run.Digest != nil {
			if _, err := tx.ExecContext(ctx,
				`UPDATE news_digest SET latest_digest_id = ?, standing = ?, latest_overlay = ?, latest_made_at = ? WHERE id = 1`,
				run.Digest.ID, run.Digest.Overlay, run.Digest.Overlay, nanos(run.EndedAt)); err != nil {
				return err
			}
		}
		if run.History != nil {
			return keepHistory(ctx, tx, run.EndedAt, *run.History)
		}
		return nil
	})
	if err != nil {
		fields["cause"] = err.Error()
		s.log.Error(opRecord, "the news digest run could not be recorded", fields)
	}
	return err
}

// keepHistory keeps one run's items, starts the history's span when it is the
// first run to keep any, and prunes the items of runs that ended before
// KeepSince.
func keepHistory(ctx context.Context, tx *sql.Tx, ended time.Time, h History) error {
	for i, it := range h.Items {
		var risk sql.NullString
		if it.Risk != "" {
			risk = sql.NullString{String: it.Risk, Valid: true}
		}
		if _, err := tx.ExecContext(ctx,
			`INSERT INTO news_digest_items (run_end, position, item, risk) VALUES (?, ?, ?, ?)`,
			nanos(ended), i, it.Item, risk); err != nil {
			return err
		}
	}
	if _, err := tx.ExecContext(ctx,
		`UPDATE news_digest SET history_since = COALESCE(history_since, ?) WHERE id = 1`, nanos(h.CoversFrom)); err != nil {
		return err
	}
	_, err := tx.ExecContext(ctx, `DELETE FROM news_digest_items WHERE run_end < ?`, nanos(h.KeepSince))
	return err
}

func keptItems(h *History) int {
	if h == nil {
		return 0
	}
	return len(h.Items)
}

// RisksSince loads every kept item marked as a regression risk whose run ended
// at or after since, oldest run first and in each run's order.
func (s *Store) RisksSince(ctx context.Context, since time.Time) ([]Risk, error) {
	rows, err := s.db.QueryContext(ctx,
		`SELECT run_end, position, item, risk FROM news_digest_items
		 WHERE run_end >= ? AND risk IS NOT NULL ORDER BY run_end, position`, nanos(since))
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var out []Risk
	for rows.Next() {
		var (
			runEnd, position int64
			item             []byte
			risk             string
		)
		if err := rows.Scan(&runEnd, &position, &item, &risk); err != nil {
			return nil, err
		}
		if risk == "" {
			return nil, &DecodeError{Table: "news_digest_items", Row: fmt.Sprintf("%d/%d", runEnd, position), Field: "risk",
				Err: errors.New("a marked item carries its reason")}
		}
		out = append(out, Risk{RunEnd: fromNanos(runEnd), Item: item, Reason: risk})
	}
	return out, rows.Err()
}

// validateRun refuses a run the store cannot record faithfully.
func validateRun(run Run) error {
	switch {
	case run.EndedAt.IsZero():
		return errors.New("newsdigeststore: a news digest run states when it ended")
	case !run.Recorded && len(run.Snapshots) > 0:
		return errors.New("newsdigeststore: only a recorded news digest run carries snapshots")
	case !run.Recorded && run.Digest != nil:
		return errors.New("newsdigeststore: only a recorded news digest run makes a digest")
	case run.Digest != nil && run.Digest.ID == "":
		return errors.New("newsdigeststore: a news digest carries its id")
	case run.Digest != nil && len(run.Digest.Overlay) == 0:
		return errors.New("newsdigeststore: a news digest carries its overlay")
	case run.History != nil && run.Digest == nil:
		return errors.New("newsdigeststore: only a run that made a digest keeps its items")
	}
	if h := run.History; h != nil {
		switch {
		case h.CoversFrom.IsZero() || h.CoversFrom.After(run.EndedAt):
			return errors.New("newsdigeststore: kept news digest items state the span they cover, ending by the run's end")
		case h.KeepSince.IsZero() || h.KeepSince.After(run.EndedAt):
			return errors.New("newsdigeststore: kept news digest items state what is pruned, never past the run's end")
		case len(h.Items) == 0:
			return errors.New("newsdigeststore: a run that keeps a digest's items keeps at least one")
		}
		for _, it := range h.Items {
			if len(it.Item) == 0 {
				return errors.New("newsdigeststore: a kept news digest item carries its encoding")
			}
		}
	}
	for key := range run.Snapshots {
		if key == "" {
			return errors.New("newsdigeststore: a news digest snapshot names its source")
		}
	}
	return nil
}

// Dismiss takes the standing digest down when id names the newest digest
// minted, answering true; dismissing it again is still true. An id naming any
// other digest, or none, answers false and changes nothing.
func (s *Store) Dismiss(ctx context.Context, id string) (bool, error) {
	if id == "" {
		err := errors.New("newsdigeststore: a dismiss names the digest it dismisses")
		s.log.Error(opRecord, "refused a dismiss naming no digest", dlog.Context{"cause": err.Error()})
		return false, err
	}
	return s.update(ctx, `UPDATE news_digest SET standing = NULL WHERE id = 1 AND latest_digest_id = ?`, id)
}

// Restand stands the newest digest minted again from the overlay kept beside
// it, answering true when id names that digest and it was down. An id naming
// any other digest, a digest already standing, or one with no overlay kept
// answers false and changes nothing.
func (s *Store) Restand(ctx context.Context, id string) (bool, error) {
	if id == "" {
		err := errors.New("newsdigeststore: a restand names the digest it stands again")
		s.log.Error(opRecord, "refused a restand naming no digest", dlog.Context{"cause": err.Error()})
		return false, err
	}
	return s.update(ctx,
		`UPDATE news_digest SET standing = latest_overlay
		 WHERE id = 1 AND latest_digest_id = ? AND standing IS NULL AND latest_overlay IS NOT NULL`, id)
}

// update runs one UPDATE and answers whether it changed a row.
func (s *Store) update(ctx context.Context, query string, args ...any) (bool, error) {
	var matched bool
	err := s.tx(ctx, func(tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, query, args...)
		if err != nil {
			return err
		}
		n, err := res.RowsAffected()
		matched = n == 1
		return err
	})
	return matched, err
}

// ImportFromDaemon fills this file, once, from the daemon's database at
// daemonPath, which it reads through a read-only connection and never writes.
// It copies the state the daemon kept before the service existed (the cadence,
// the baseline, the snapshots, the digest that stands and the retained items),
// so the first start of the service keeps the day's cadence and the week's
// history instead of making a digest of its own at once.
//
// It imports only into a file holding no state, and only once: a file the
// service already recorded a run in is never overwritten by what the daemon
// holds. A daemon database that does not exist, or that holds no digest state,
// is nothing to import.
func (s *Store) ImportFromDaemon(ctx context.Context, daemonPath string) (bool, error) {
	fields := dlog.Context{"daemon_db": daemonPath}
	own, err := s.State(ctx)
	if err != nil {
		s.log.Error(opImport, "the service's own state could not be read before the import", withCause(fields, err))
		return false, err
	}
	if !own.LastRunEnd.IsZero() {
		s.log.Debug(opImport, "the service already holds state; the daemon's copy is not imported", fields)
		return false, nil
	}
	if _, err := os.Stat(daemonPath); errors.Is(err, os.ErrNotExist) {
		s.log.Debug(opImport, "the daemon has no database; nothing to import", fields)
		return false, nil
	} else if err != nil {
		s.log.Error(opImport, "the daemon's database could not be inspected", withCause(fields, err))
		return false, err
	}
	src, err := sql.Open("sqlite", "file:"+daemonPath+"?mode=ro&_pragma=busy_timeout(5000)")
	if err != nil {
		s.log.Error(opImport, "the daemon's database could not be opened read-only", withCause(fields, err))
		return false, err
	}
	defer src.Close()
	state, items, err := readDaemon(ctx, src)
	if err != nil {
		s.log.Error(opImport, "the daemon's news digest state could not be read", withCause(fields, err))
		return false, err
	}
	if state.LastRunEnd.IsZero() {
		s.log.Debug(opImport, "the daemon holds no news digest state; nothing to import", fields)
		return false, nil
	}
	err = s.tx(ctx, func(tx *sql.Tx) error { return writeImported(ctx, tx, state, items) })
	if err != nil {
		s.log.Error(opImport, "the daemon's news digest state could not be imported", withCause(fields, err))
		return false, err
	}
	fields["last_run_end"] = state.LastRunEnd.Format(time.RFC3339)
	fields["digest"] = state.LatestID
	fields["sources"] = len(state.Snapshots)
	fields["items"] = len(items)
	s.log.Info(opImport, "imported the news digest state the daemon kept before the service existed", fields)
	return true, nil
}

func withCause(fields dlog.Context, err error) dlog.Context {
	out := dlog.Context{}
	for k, v := range fields {
		out[k] = v
	}
	out["cause"] = err.Error()
	return out
}

type importedItem struct {
	runEnd, position int64
	item             []byte
	risk             sql.NullString
}

// readDaemon reads the daemon's copy of the digest tables.
func readDaemon(ctx context.Context, db *sql.DB) (State, []importedItem, error) {
	state, err := readState(ctx, db)
	if err != nil {
		return State{}, nil, err
	}
	rows, err := db.QueryContext(ctx, `SELECT run_end, position, item, risk FROM news_digest_items ORDER BY run_end, position`)
	if err != nil {
		return State{}, nil, err
	}
	defer rows.Close()
	var items []importedItem
	for rows.Next() {
		var it importedItem
		if err := rows.Scan(&it.runEnd, &it.position, &it.item, &it.risk); err != nil {
			return State{}, nil, err
		}
		items = append(items, it)
	}
	return state, items, rows.Err()
}

func writeImported(ctx context.Context, tx *sql.Tx, st State, items []importedItem) error {
	nullTime := func(t time.Time) any {
		if t.IsZero() {
			return nil
		}
		return nanos(t)
	}
	var latest any
	if st.LatestID != "" {
		latest = st.LatestID
	}
	if _, err := tx.ExecContext(ctx,
		`INSERT INTO news_digest (id, last_run_end, baseline, latest_digest_id, standing, latest_overlay, latest_made_at, history_since)
		 VALUES (1, ?, ?, ?, ?, ?, ?, ?)`,
		nanos(st.LastRunEnd), nullTime(st.Baseline), latest, st.Standing, st.LatestOverlay, nullTime(st.LatestMadeAt), nullTime(st.HistorySince)); err != nil {
		return err
	}
	for key, snapshot := range st.Snapshots {
		if _, err := tx.ExecContext(ctx, `INSERT INTO news_digest_sources (source_key, snapshot) VALUES (?, ?)`, key, snapshot); err != nil {
			return err
		}
	}
	for _, it := range items {
		if _, err := tx.ExecContext(ctx, `INSERT INTO news_digest_items (run_end, position, item, risk) VALUES (?, ?, ?, ?)`,
			it.runEnd, it.position, it.item, it.risk); err != nil {
			return err
		}
	}
	return nil
}
