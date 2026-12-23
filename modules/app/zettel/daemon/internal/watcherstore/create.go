package watcherstore

import (
	"context"
	"database/sql"
	"fmt"
	"net/url"
	"os"
	"path/filepath"
	"strconv"

	"zettel/daemon/internal/dlog"
)

// create builds a fresh file at PATH, whole: at a temporary path beside it,
// with its schema, its layout stamp and the rows imported from the daemon's
// former watcher tables, then renamed into place. The daemon's attach of
// PATH therefore never finds a file without its tables, and a build that dies
// halfway leaves no file at PATH, so the next start builds it again from the
// start.
func create(ctx context.Context, path, daemonPath string, log dlog.Logger) error {
	building := filepath.Join(stateDir(path), "."+filepath.Base(path)+".building-"+strconv.Itoa(os.Getpid()))
	for _, suffix := range []string{"", "-wal", "-shm", "-journal"} {
		if err := os.Remove(building + suffix); err != nil && !os.IsNotExist(err) {
			return fmt.Errorf("watcherstore: clear the half-built %s: %w", building+suffix, err)
		}
	}
	// A JOURNAL, NOT WAL, while building: the rename moves one file, so the
	// whole build must be in it when the connection closes.
	dsn := (&url.URL{Scheme: "file", Path: building}).String() + "?_pragma=busy_timeout(5000)&_txlock=immediate"
	db, err := sql.Open("sqlite", dsn)
	if err != nil {
		return fmt.Errorf("watcherstore: open %s: %w", building, err)
	}
	db.SetMaxOpenConns(1)
	imported, err := build(ctx, db, daemonPath)
	if cerr := db.Close(); err == nil && cerr != nil {
		err = fmt.Errorf("watcherstore: close %s: %w", building, cerr)
	}
	if err != nil {
		os.Remove(building)
		return err
	}
	if err := os.Rename(building, path); err != nil {
		os.Remove(building)
		return fmt.Errorf("watcherstore: move the built file into place at %s: %w", path, err)
	}
	log.Info("watcher.store.create", "built the Watcher's state file and imported the daemon's former watcher rows", dlog.Merge(dlog.Context{"path": path, "layout": LayoutVersion}, imported))
	return nil
}

// build gives DB its schema and layout stamp, and imports the daemon's rows,
// in one transaction, answering how many rows of each table it imported.
func build(ctx context.Context, db *sql.DB, daemonPath string) (dlog.Context, error) {
	daemonURI := (&url.URL{Scheme: "file", Path: daemonPath}).String() + "?mode=ro"
	if _, err := db.ExecContext(ctx, `ATTACH DATABASE ? AS daemon`, daemonURI); err != nil {
		return nil, fmt.Errorf("watcherstore: attach the daemon's state %s read-only: %w", daemonPath, err)
	}
	tx, err := db.BeginTx(ctx, nil)
	if err != nil {
		return nil, fmt.Errorf("watcherstore: begin the build: %w", err)
	}
	defer tx.Rollback()
	if _, err := tx.ExecContext(ctx, schemaDDL); err != nil {
		return nil, fmt.Errorf("watcherstore: create the schema: %w", err)
	}
	if _, err := tx.ExecContext(ctx, `INSERT INTO main.layout (version) VALUES (?)`, LayoutVersion); err != nil {
		return nil, fmt.Errorf("watcherstore: stamp the layout: %w", err)
	}
	imported, err := importDaemonRows(ctx, tx)
	if err != nil {
		return nil, err
	}
	if err := tx.Commit(); err != nil {
		return nil, fmt.Errorf("watcherstore: commit the build: %w", err)
	}
	return imported, nil
}
