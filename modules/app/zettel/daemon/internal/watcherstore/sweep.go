package watcherstore

import (
	"context"
	"database/sql"

	"zettel/daemon/internal/dlog"
)

// SweepDead deletes every row whose subscriber is no longer open at the row's
// life (store.go), with the pending messages and post nonces of every Slack
// subscription it deletes, and answers how many rows it deleted. A dead row is
// already invisible to every read; the sweep only reclaims it.
func (s *Store) SweepDead(ctx context.Context) (int64, error) {
	const op = "watcher.store.sweep_dead"
	var swept int64
	err := s.write(ctx, op, nil, func(ctx context.Context, tx *sql.Tx) error {
		var err error
		swept, err = sweepDeadInTx(ctx, tx)
		return err
	})
	if err != nil {
		return 0, err
	}
	if swept > 0 {
		s.log.Info(op, "deleted the rows of subscribers that closed or reopened", dlog.Context{"rows": swept})
	}
	return swept, nil
}

// sweepDeadInTx is SweepDead's body, inside the caller's transaction.
func sweepDeadInTx(ctx context.Context, tx *sql.Tx) (int64, error) {
	var swept int64
	for _, v := range liveViews {
		res, err := tx.ExecContext(ctx, `DELETE FROM main.`+v.table+` AS t WHERE NOT `+liveOf("t"))
		if err != nil {
			return 0, err
		}
		n, err := res.RowsAffected()
		if err != nil {
			return 0, err
		}
		swept += n
	}
	for _, table := range []string{"slack_thread_pending", "slack_thread_posts"} {
		res, err := tx.ExecContext(ctx, `DELETE FROM main.`+table+` AS r WHERE NOT EXISTS (SELECT 1 FROM main.slack_thread_subscriptions AS s
			WHERE s.subscriber = r.subscriber AND s.channel = r.channel AND s.thread_ts = r.thread_ts)`)
		if err != nil {
			return 0, err
		}
		n, err := res.RowsAffected()
		if err != nil {
			return 0, err
		}
		swept += n
	}
	return swept, nil
}
