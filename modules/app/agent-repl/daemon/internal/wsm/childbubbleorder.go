package wsm

import (
	"cmp"
	"context"
	"database/sql"
	"fmt"
	"slices"

	"agentrepl/logging/logsite"
	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedorder"
)

// LAYOUT 228 RE-KEYS EVERY STORED CHILD BUBBLE AT ITS CHILD'S CREATION. A
// child's bubble (frontend.v1.FeedChild, feedid.KindChild) was keyed when a
// daemon first drew it, after its parent feed's newest row, so the deploy that
// first drew bubbles keyed every child that predated it at that deploy's
// instant: in every parent feed the old children stood in one clump, right
// after the newest compaction's divider (2026-11-27, 46 bubbles in
// test-suite-duration-metrics, one write across 43 workspaces). The feed now
// keys a bubble at its child's creation (children.Feed); this step moves every
// bubble already stored to the key that draw would have minted, read off the
// bubble itself (FeedChildRuntime.started_at_ms, its child's CreatedAt), so
// the clumps heal once. Each moved bubble's encoded row is re-keyed with its
// column (rekeyDurableRow): the first build of this step moved the column
// alone, and layout 229 repairs the rows it left.
//
// IT IS ADDITIVE: the previous build reads a re-keyed row as any other. A
// bubble the previous build already drew keeps its old key in that build's
// memory until its workspace's transfer lands, and its writes of that bubble
// are refused meanwhile (writeDurableFeedRow): the record holds the new key.

// rekeyChildBubbles is layout 228's row repair: each stored child bubble takes
// the next follower of its child's creation moment in its parent's root feed,
// after any row already keyed on that moment, children of one moment in the
// order of their rows, its encoded row re-keyed with its column
// (rekeyDurableRow). A bubble whose row or creation cannot be read fails the
// step.
func rekeyChildBubbles(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	type bubble struct {
		ws, id    string
		createdMs int64
		raw       []byte
	}
	var bubbles []bubble
	// taken is each workspace's highest follow count on each base.
	taken := map[string]map[string]uint32{}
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
			row := &frontendv1.FeedRow{}
			if err := proto.Unmarshal(raw, row); err != nil {
				return fmt.Errorf("durable feed row %s/%s: %w", ws, id, err)
			}
			if row.GetChild() != nil {
				createdMs, err := childCreatedMs(row)
				if err != nil {
					return fmt.Errorf("durable feed row %s/%s: %w", ws, id, err)
				}
				bubbles = append(bubbles, bubble{ws: ws, id: id, createdMs: createdMs, raw: raw})
				continue
			}
			base, n, follower, err := feedorder.SplitFollower(key)
			if err != nil {
				return fmt.Errorf("durable feed row %s/%s: %w", ws, id, err)
			}
			if follower {
				if taken[ws] == nil {
					taken[ws] = map[string]uint32{}
				}
				taken[ws][base] = max(taken[ws][base], n)
			}
		}
		return rows.Err()
	}
	if err := scanned(); err != nil {
		return err
	}
	slices.SortFunc(bubbles, func(a, b bubble) int {
		return cmp.Or(cmp.Compare(a.ws, b.ws), cmp.Compare(a.createdMs, b.createdMs), cmp.Compare(a.id, b.id))
	})
	for _, b := range bubbles {
		if taken[b.ws] == nil {
			taken[b.ws] = map[string]uint32{}
		}
		base := feedorder.EntryBase(feedorder.ClassOwn, b.createdMs, 0)
		n := taken[b.ws][base] + 1
		taken[b.ws][base] = n
		if err := rekeyDurableRow(ctx, tx, b.ws, b.id, b.raw, feedorder.Follower(base, n)); err != nil {
			return err
		}
	}
	log.Log(dlog.LevelInfo, "daemon.wsm.open", logsite.Msg("re-keyed every stored child bubble at its child's creation"), dlog.Context{"rows": len(bubbles)})
	return nil
}

// childCreatedMs is the creation of the child whose stored bubble is ROW: the
// start its head's runtime states.
func childCreatedMs(row *frontendv1.FeedRow) (int64, error) {
	createdMs := row.GetChild().GetHead().GetRuntime().GetStartedAtMs()
	if createdMs <= 0 {
		return 0, fmt.Errorf("a child bubble states no creation (started_at_ms %d)", createdMs)
	}
	return createdMs, nil
}
