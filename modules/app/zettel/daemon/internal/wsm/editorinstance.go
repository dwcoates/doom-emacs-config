package wsm

import (
	"context"
	"database/sql"
	"errors"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// NoteEditorInstance records the Emacs process identity a WatchDaemon carried
// and answers whether it is NEW: different from the last one recorded, or the
// first ever. The compare and the write are one transaction, so two streams of
// one new Emacs racing each other see it new exactly once.
func (s *store) NoteEditorInstance(ctx context.Context, instance string, at time.Time) (bool, error) {
	const op = "daemon.wsm.note_editor_instance"
	fields := dlog.Context{"instance": instance}
	if instance == "" {
		err := errors.New("wsm: an editor instance is never empty")
		s.log.Error(op, "refused an empty editor instance", withError(fields, err))
		return false, err
	}
	var isNew bool
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var last string
		err := tx.QueryRowContext(ctx, `SELECT value FROM editor_instance WHERE id = 1`).Scan(&last)
		switch {
		case errors.Is(err, sql.ErrNoRows):
		case err != nil:
			return err
		}
		isNew = last != instance
		_, err = tx.ExecContext(ctx,
			`INSERT INTO editor_instance (id, value, seen_at) VALUES (1, ?, ?)
			 ON CONFLICT(id) DO UPDATE SET value = excluded.value, seen_at = excluded.seen_at`, instance, sqlrows.Nanos(at))
		return err
	})
	return isNew, err
}
