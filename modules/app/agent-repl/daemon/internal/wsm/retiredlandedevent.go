package wsm

import (
	"context"
	"database/sql"

	"agent-repld/internal/dlog"
)

// This file is layout 238's row repair: the landed workspace event is retired
// (agentrepl.v1.WorkspaceNoticeEvent reserves it), because no notice says a
// branch landed, only that its change deployed. A stored subscription whose
// events held the landed bit holds the deployed bit instead.

// retiredLandedBit is the retired landed event's durable bit position.
const retiredLandedBit = 1 << uint(workspaceEventRetiredLanded)

// retireLandedSubscriptions is layout 238's row repair.
func retireLandedSubscriptions(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	res, err := tx.ExecContext(ctx,
		`UPDATE workspace_subscriptions SET events = (events & ~?) | ? WHERE events & ? <> 0`,
		retiredLandedBit, 1<<uint(WorkspaceEventDeployed), retiredLandedBit)
	if err != nil {
		return err
	}
	rewritten, err := res.RowsAffected()
	if err != nil {
		return err
	}
	log.Info("daemon.wsm.open", "rewrote every workspace subscription that named the retired landed event to name deployed", dlog.Context{"rewritten": rewritten})
	return nil
}
