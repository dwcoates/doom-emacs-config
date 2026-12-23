package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"math"

	"zettel/daemon/internal/dlog"
)

// DefaultFeedTextScale is the feed text zoom multiplier when no preference has
// ever been set. An ABSENT feed_text_scale row means exactly this — "nobody has
// zoomed yet", a legitimate value rather than a missing one — so FeedTextScale
// answers it without an error. The daemon's clamp range is defined in the
// server package (which owns the step and the bounds); this is only the
// persistence default.
const DefaultFeedTextScale = 1.0

// PutFeedTextScale persists the feed text zoom, replacing any current value
// (putTextScale).
func (s *store) PutFeedTextScale(ctx context.Context, scale float64) error {
	return s.putTextScale(ctx, feedTextScaleTable, scale)
}

// FeedTextScale loads the persisted feed text zoom, or DefaultFeedTextScale
// when none is set (textScale).
func (s *store) FeedTextScale(ctx context.Context) (float64, error) {
	return s.textScale(ctx, feedTextScaleTable)
}

// textScaleTable is one surface's zoom singleton: its table, and the scale an
// absent row reads as.
type textScaleTable struct {
	// name is the table's ("feed_text_scale").
	name string
	// putOp and readOp are the operations its write and read are logged under.
	putOp, readOp string
	// fallback is the scale nobody has zoomed yet.
	fallback float64
}

// feedTextScaleTable is the feed's zoom (feedTextScaleDDL).
var feedTextScaleTable = textScaleTable{
	name:     "feed_text_scale",
	putOp:    "daemon.wsm.put_feed_text_scale",
	readOp:   "daemon.wsm.feed_text_scale",
	fallback: DefaultFeedTextScale,
}

// putTextScale persists TABLE's zoom, replacing any current value. At most one
// preference exists, which the single-row primary key makes structural. A
// non-finite or non-positive scale is a bug in the caller (the daemon clamps
// to a positive range before writing), so it is refused loudly rather than
// persisted.
func (s *store) putTextScale(ctx context.Context, table textScaleTable, scale float64) error {
	op := table.putOp
	fields := dlog.Context{"scale": scale, "table": table.name}
	if math.IsNaN(scale) || math.IsInf(scale, 0) || scale <= 0 {
		err := fmt.Errorf("wsm: invalid %s scale %v", table.name, scale)
		s.log.Error(op, "refused a non-finite or non-positive scale for {table}",
			dlog.Context{"scale": scale, "table": table.name, "error": err.Error()})
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		_, err := tx.ExecContext(ctx,
			`INSERT INTO `+table.name+` (id, scale) VALUES (1, ?)
			 ON CONFLICT(id) DO UPDATE SET scale = excluded.scale`,
			scale)
		return err
	})
}

// textScale loads TABLE's persisted zoom, or its fallback when none is set. An
// absent row is the "never zoomed" case and is NOT an error; a stored
// non-finite or non-positive value, on the other hand, is a corrupt record
// and is surfaced as a DecodeError.
func (s *store) textScale(ctx context.Context, table textScaleTable) (float64, error) {
	scale := table.fallback
	err := s.read(ctx, table.readOp, dlog.Context{"table": table.name}, func(ctx context.Context) error {
		var stored float64
		err := s.q(ctx).QueryRowContext(ctx, `SELECT scale FROM `+table.name+` WHERE id = 1`).Scan(&stored)
		if errors.Is(err, sql.ErrNoRows) {
			scale = table.fallback
			return nil
		}
		if err != nil {
			return err
		}
		if math.IsNaN(stored) || math.IsInf(stored, 0) || stored <= 0 {
			return &DecodeError{Table: table.name, Row: "1", Field: "scale", Err: fmt.Errorf("a stored scale is finite and positive")}
		}
		scale = stored
		return nil
	})
	return scale, err
}
