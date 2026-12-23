package wsm

import (
	"context"
	"database/sql"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// closeRequestDDL is the layout-215 addition: the workspace's STANDING CLOSE
// REQUEST, now its standing finish request (FinishRequest), when it was
// registered and who asked (a FinishCause). DURABLE because the daemon carries the close
// out on an edge that may come after a restart or a handover: a request the
// restart forgot would leave the workspace open for good. Every close clears
// it (MarkFinished), so a request never outlives its workspace's close.
//
// IT IS ADDITIVE: every self-close mark (close_when_turn_ends) becomes an
// agent's request, and triggers keep the old column equal to the request
// while a predecessor that still writes the mark serves beside this build. A
// pair already equal fires nothing (each trigger's WHEN), so the two
// directions never chase each other. Layout 216 retires the mark.
const closeRequestDDL = `
ALTER TABLE workspaces ADD COLUMN close_requested_at INTEGER;
ALTER TABLE workspaces ADD COLUMN close_requested_by TEXT;
UPDATE workspaces SET close_requested_at = close_when_turn_ends, close_requested_by = 'agent' WHERE close_when_turn_ends IS NOT NULL;
CREATE TRIGGER workspaces_self_close_writes_close_request AFTER UPDATE OF close_when_turn_ends ON workspaces
WHEN NEW.close_when_turn_ends IS NOT NEW.close_requested_at
BEGIN
  UPDATE workspaces SET close_requested_at = NEW.close_when_turn_ends,
    close_requested_by = CASE WHEN NEW.close_when_turn_ends IS NULL THEN NULL ELSE coalesce(NEW.close_requested_by, 'agent') END
  WHERE id = NEW.id;
END;
CREATE TRIGGER workspaces_close_request_writes_self_close AFTER UPDATE OF close_requested_at ON workspaces
WHEN NEW.close_requested_at IS NOT NEW.close_when_turn_ends
BEGIN
  UPDATE workspaces SET close_when_turn_ends = NEW.close_requested_at WHERE id = NEW.id;
END;
`

// retiredSelfCloseDDL is the layout-216 contract: the self-close mark and its
// mirroring triggers (closeRequestDDL). No build past layout 215 reads or
// writes the mark, and the contract runs only once no predecessor shares the
// file.
const retiredSelfCloseDDL = `
DROP TRIGGER workspaces_self_close_writes_close_request;
DROP TRIGGER workspaces_close_request_writes_self_close;
ALTER TABLE workspaces DROP COLUMN close_when_turn_ends;
`

// FinishRequest is a workspace's STANDING FINISH REQUEST: the daemon finishes
// the workspace as By, with Outcome, once nothing blocks the finish, unless it
// is withdrawn first. The columns keep the names an earlier build gave them
// (close_requested_at, close_requested_by), which the build serving beside
// this one during a handover still reads.
type FinishRequest struct {
	// At is when the request was registered.
	At time.Time
	// By is who asked, and the cause the finish it carries out records: the
	// user or an agent.
	By FinishCause
	// Outcome is how the work ended, recorded by the finish it carries out:
	// delivered or abandoned. A landing never stands as a request; it waits
	// in its merge queue.
	Outcome FinishOutcome
	// Children is the family rule the finish it carries out applies
	// (ChildrenPolicy): what it waits on, and whether it de-parents the
	// workspace's open children when it is carried out.
	Children ChildrenPolicy
}

// finishDeparentDDL is the layout-263 addition: whether a standing finish
// request de-parents the workspace's open children (ChildrenDeparent). It is
// stored as the INSTANT of the request it belongs to, and holds only while it
// equals close_requested_at, so a value one request left behind can never be
// read as another's: a request the previous build registers over it, or
// withdraws, leaves the two unequal, and the request reads as ChildrenHold,
// the finish that build makes.
//
// IT IS ADDITIVE: one nullable column the previous build never names.
const finishDeparentDDL = `
ALTER TABLE workspaces ADD COLUMN finish_requested_deparent_at INTEGER;
`

// finishRequestOf reads a row's request columns, nil while none stands. A
// stored cause outside the declared set, or a stored outcome a request cannot
// carry, is a corrupt row. A request with no stored outcome was registered by
// a build that recorded none, and reads as delivered (finishOutcomeDDL). A
// request de-parents only when DEPARENTAT is its own instant
// (finishDeparentDDL).
func finishRequestOf(at sql.NullInt64, by, outcome sql.NullString, deparentAt sql.NullInt64) (*FinishRequest, error) {
	if !at.Valid {
		return nil, nil
	}
	cause := FinishCause(by.String)
	if !cause.IsGesture() {
		return nil, fmt.Errorf("wsm: a standing finish request names the cause %q, which is not a user's or an agent's", by.String)
	}
	kind := OutcomeDelivered
	if outcome.Valid {
		kind = FinishOutcome(outcome.String)
		if !kind.Requestable() {
			return nil, fmt.Errorf("wsm: a standing finish request names the outcome %q, which a request cannot carry", outcome.String)
		}
	}
	children := ChildrenHold
	if deparentAt.Valid && deparentAt.Int64 == at.Int64 {
		children = ChildrenDeparent
	}
	return &FinishRequest{At: sqlrows.FromNanos(at.Int64), By: cause, Outcome: kind, Children: children}, nil
}

// RequestFinish registers REQUEST as the workspace's standing finish request,
// replacing one that stood. Only a user's or an agent's ask may stand, and only
// a delivered or abandoned one: anything else is a caller's defect and is
// refused before anything is written, and recorded at error.
func (s *store) RequestFinish(ctx context.Context, id WorkspaceID, request FinishRequest) error {
	const op = "daemon.wsm.request_finish"
	fields := dlog.Context{"workspace": string(id), "at": request.At, "by": string(request.By), "outcome": request.Outcome.String(), "children": request.Children.String()}
	if !request.By.IsGesture() {
		err := fmt.Errorf("wsm: a finish request by %q cannot stand; only a user's or an agent's can", request.By)
		s.log.Error(op, "refused a standing finish request no user or agent asked for", withError(fields, err))
		return err
	}
	if !request.Outcome.Requestable() {
		err := fmt.Errorf("wsm: a finish request recording %s cannot stand; only a delivered or abandoned one can", request.Outcome)
		s.log.Error(op, "refused a standing finish request that is neither delivered nor abandoned", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		// A REPOSITORY'S LEAD IS NEVER ASKED TO FINISH (family.go).
		if err := refuseRepositoryLead(ctx, tx, id); err != nil {
			return err
		}
		var deparentAt any
		if request.Children == ChildrenDeparent {
			deparentAt = sqlrows.Nanos(request.At)
		}
		return updateWorkspaceColumns(ctx, tx, id,
			workspaceColumn{name: "close_requested_at", value: sqlrows.Nanos(request.At)},
			workspaceColumn{name: "close_requested_by", value: string(request.By)},
			workspaceColumn{name: "finish_requested_outcome", value: string(request.Outcome)},
			workspaceColumn{name: "finish_requested_deparent_at", value: deparentAt})
	})
}

// WithdrawFinishRequest clears the workspace's standing finish request and
// answers whether one stood. THE CHECK AND THE CLEAR ARE ONE STATEMENT, so two
// withdrawals racing never both report one.
func (s *store) WithdrawFinishRequest(ctx context.Context, id WorkspaceID) (bool, error) {
	const op = "daemon.wsm.withdraw_finish_request"
	var withdrawn bool
	err := s.write(ctx, op, dlog.Context{"workspace": string(id)}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET close_requested_at = NULL, close_requested_by = NULL, finish_requested_outcome = NULL, finish_requested_deparent_at = NULL WHERE id = ? AND close_requested_at IS NOT NULL`, id)
		if err != nil {
			return err
		}
		withdrawn, err = sqlrows.TouchedRow(res)
		return err
	})
	return withdrawn, err
}

// FinishRequests answers every open workspace whose finish request stands, in
// no particular order.
func (s *store) FinishRequests(ctx context.Context) ([]WorkspaceID, error) {
	rows, err := s.q(ctx).QueryContext(ctx, `SELECT id FROM workspaces WHERE close_requested_at IS NOT NULL AND closed = 0`)
	if err != nil {
		return nil, fmt.Errorf("wsm: read the standing finish requests: %w", err)
	}
	defer rows.Close()
	var out []WorkspaceID
	for rows.Next() {
		var id WorkspaceID
		if err := rows.Scan(&id); err != nil {
			return nil, fmt.Errorf("wsm: read a standing finish request: %w", err)
		}
		out = append(out, id)
	}
	if err := rows.Err(); err != nil {
		return nil, fmt.Errorf("wsm: read the standing finish requests: %w", err)
	}
	return out, nil
}
