package wsm

import (
	"context"
	"database/sql"
	"fmt"

	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
)

// LAYOUT 229 RE-ENCODES EVERY STORED ROW WHOSE ORDER KEY DISAGREES WITH ITS
// COLUMN. A stored durable row's encoded frontend.v1.FeedRowOrder.key always
// equals its order_key column: the column is the key the row was drawn at, and
// the resolver is its authority. Layout 228's first build re-keyed every
// stored child bubble by its column alone, so each bubble's row still carried
// the key of its clump, and a new daemon restoring it judged the row restated
// at another key: 449 daemon.feed.order_changed records at ERROR at one boot
// (2026-11-29), and the same again at every boot after. This step writes the
// column's key into every row that disagrees (rekeyDurableRow), the column
// unchanged. A row that does not decode fails the step, as it fails 228.
//
// IT IS ADDITIVE: the previous build reads a re-encoded row as any other, and
// the key it carries is the one that build already draws the row at.

// encodeDurableRowsOrderKeys is layout 229's row repair.
func encodeDurableRowsOrderKeys(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	type disagreeing struct {
		ws, id, key string
		raw         []byte
	}
	var found []disagreeing
	rows, err := tx.QueryContext(ctx, `SELECT workspace_id, row_id, order_key, row FROM durable_feed_rows`)
	if err != nil {
		return err
	}
	scanned := func() error {
		defer rows.Close()
		for rows.Next() {
			var ws, id, key string
			var raw []byte
			if err := rows.Scan(&ws, &id, &key, &raw); err != nil {
				return err
			}
			_, changed, err := keyFeedRow(raw, key)
			if err != nil {
				return fmt.Errorf("durable feed row %s/%s: %w", ws, id, err)
			}
			if changed {
				found = append(found, disagreeing{ws: ws, id: id, key: key, raw: raw})
			}
		}
		return rows.Err()
	}
	if err := scanned(); err != nil {
		return err
	}
	for _, r := range found {
		if err := rekeyDurableRow(ctx, tx, r.ws, r.id, r.raw, r.key); err != nil {
			return err
		}
	}
	log.Log(dlog.LevelInfo, "daemon.wsm.open", logsite.Msg("re-encoded every stored row whose order key disagreed with its column"), dlog.Context{"rows": len(found)})
	return nil
}
