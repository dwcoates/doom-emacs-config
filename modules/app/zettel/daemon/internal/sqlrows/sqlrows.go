// Package sqlrows is the SQLite stores' shared reads: the daemon's (wsm) and
// the Watcher's (watcherstore) list rows, judge a write and keep time the one
// way. It is a leaf that names no proto, so the Watcher's closure may link it.
package sqlrows

import (
	"context"
	"database/sql"
	"time"
)

// Querier is what a many-row read runs on: a transaction or the handle.
type Querier interface {
	QueryContext(ctx context.Context, query string, args ...any) (*sql.Rows, error)
}

// ListRows runs QUERY through Q and decodes every row with SCAN,
// all-or-nothing: one row that does not decode fails the whole read.
func ListRows[T any](ctx context.Context, q Querier, query string, scan func(interface{ Scan(...any) error }) (T, error), args ...any) ([]T, error) {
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

// TouchedRow answers whether RES's statement changed a row: THE ONE READ of
// whether a write found what it named.
func TouchedRow(res sql.Result) (bool, error) {
	n, err := res.RowsAffected()
	return n > 0, err
}

// Nanos renders an instant as the integer the stores keep time in.
func Nanos(t time.Time) int64 { return t.UTC().UnixNano() }

// FromNanos rebuilds an instant from the stored integer.
func FromNanos(n int64) time.Time { return time.Unix(0, n).UTC() }
