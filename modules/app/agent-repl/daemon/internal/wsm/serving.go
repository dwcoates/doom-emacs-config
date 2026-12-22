package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"slices"
	"strings"

	"agent-repld/internal/dlog"
	"agentrepl/logging/logsite"
)

// errEmptyInstance is the refusal of a serving write that names no daemon
// instance.
var errEmptyInstance = errors.New("wsm: empty daemon instance id")

// requireInstance refuses a serving write naming no daemon instance, recording
// the refusal at ERROR under op as refused says it.
func (s *store) requireInstance(op string, fields dlog.Context, daemon InstanceID, refused logsite.Message) error {
	if daemon != "" {
		return nil
	}
	s.log.Log(dlog.LevelError, op, refused, withError(fields, errEmptyInstance))
	return errEmptyInstance
}

// ClaimServing records this daemon instance as the workspace's serving owner —
// the handover's per-workspace transfer. The claim is unconditional by design:
// the kernel lock is the arbitration, this row is who serves it now.
func (s *store) ClaimServing(ctx context.Context, id WorkspaceID, daemon InstanceID) error {
	const op = "daemon.wsm.claim_serving"
	fields := dlog.Context{"workspace": string(id), "instance": string(daemon)}
	if err := s.requireInstance(op, fields, daemon, logsite.Msg("refused a serving claim with no instance")); err != nil {
		return err
	}
	var previous sql.NullString
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := scanWorkspaceRow(ctx, tx, id, "serving_instance", &previous); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx, `UPDATE workspaces SET serving_instance = ? WHERE id = ?`, string(daemon), id)
		return err
	})
	if err != nil {
		return err
	}
	// A CLAIM THAT TAKES THE ROW FROM ANOTHER INSTANCE IS RECORDED AT INFO.
	// Silent, it hid the 2026-10-31 split: an incumbent's registrations
	// re-took workspaces its successor had adopted, and no log said who held
	// the row when the take-back ran.
	if previous.Valid && previous.String != "" && InstanceID(previous.String) != daemon {
		s.log.Info(op, "took the workspace's serving ownership from another instance",
			dlog.Merge(fields, dlog.Context{"previous_instance": previous.String}))
	}
	return nil
}

// ClaimUnownedServing records daemon as the workspace's serving owner ONLY
// when no instance serves it or daemon already does, in one immediate
// transaction. It answers whether the claim stands and, when it does not,
// which instance holds the workspace.
//
// IT IS THE ARBITRATION BETWEEN AN INCUMBENT AND ITS SUCCESSOR over a
// workspace the incumbent released. The successor's adoption and the
// incumbent's reclaim of an adoption whose window expired both race for the
// same released row, and only the side this answers true may go on to dial
// the shim. ClaimServing is unconditional and cannot arbitrate that race,
// which is why neither side uses it there.
//
// A LOST CLAIM IS AN ANSWER, NOT A FAILURE: it is recorded at DEBUG and
// returned as false with the holder, never as an error.
func (s *store) ClaimUnownedServing(ctx context.Context, id WorkspaceID, daemon InstanceID) (bool, InstanceID, error) {
	const op = "daemon.wsm.claim_unowned_serving"
	fields := dlog.Context{"workspace": string(id), "instance": string(daemon)}
	if err := s.requireInstance(op, fields, daemon, logsite.Msg("refused a serving claim with no instance")); err != nil {
		return false, "", err
	}
	var (
		claimed bool
		holder  InstanceID
	)
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var instance sql.NullString
		err := scanWorkspaceRow(ctx, tx, id, "serving_instance", &instance)
		if err != nil {
			return err
		}
		if instance.Valid && instance.String != "" && InstanceID(instance.String) != daemon {
			holder = InstanceID(instance.String)
			return nil
		}
		if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET serving_instance = ? WHERE id = ?`, string(daemon), id); err != nil {
			return err
		}
		claimed = true
		return nil
	})
	if err != nil {
		return false, "", err
	}
	if !claimed {
		s.log.Debug(op, "another instance already serves the workspace; the claim did not stand",
			dlog.Context{"workspace": string(id), "instance": string(daemon), "holder": string(holder)})
	}
	return claimed, holder, nil
}

// Serving reports which daemon instance serves a workspace, nil when none does.
func (s *store) Serving(ctx context.Context, id WorkspaceID) (*InstanceID, error) {
	fields := dlog.Context{"workspace": string(id)}
	owners, err := s.servingOf(ctx, "daemon.wsm.serving", fields, []WorkspaceID{id})
	if err != nil {
		return nil, err
	}
	owner, held := owners[id]
	if !held {
		err := fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
		s.log.Debug("daemon.wsm.serving", "the read found no such record", withError(fields, err))
		return nil, err
	}
	return owner, nil
}

// ServingOf reports which daemon instance serves each of IDS, nil for one no
// daemon serves, in ONE read of the state database's one connection: what a
// watch over many workspaces asks on every commit, where a read per workspace
// queued every other operation of the daemon behind it (2026-11-17).
// A workspace the record does not hold is absent from the answer: each
// caller judges its own, so one gone workspace refuses no other's read.
func (s *store) ServingOf(ctx context.Context, ids []WorkspaceID) (map[WorkspaceID]*InstanceID, error) {
	return s.servingOf(ctx, "daemon.wsm.serving_of", dlog.Context{"workspaces": len(ids)}, ids)
}

// servingOf is Serving and ServingOf's one read: the rows the record holds of
// IDS.
func (s *store) servingOf(ctx context.Context, op string, fields dlog.Context, ids []WorkspaceID) (map[WorkspaceID]*InstanceID, error) {
	out := make(map[WorkspaceID]*InstanceID, len(ids))
	if len(ids) == 0 {
		return out, nil
	}
	err := s.read(ctx, op, fields, func(ctx context.Context) error {
		args := make([]any, len(ids))
		for i, id := range ids {
			args[i] = id
		}
		rows, err := s.q(ctx).QueryContext(ctx,
			`SELECT id, serving_instance FROM workspaces WHERE id IN (?`+strings.Repeat(",?", len(ids)-1)+`)`, args...)
		if err != nil {
			return err
		}
		defer rows.Close()
		for rows.Next() {
			var id WorkspaceID
			var instance sql.NullString
			if err := rows.Scan(&id, &instance); err != nil {
				return err
			}
			out[id] = nil
			if instance.Valid && instance.String != "" {
				owner := InstanceID(instance.String)
				out[id] = &owner
			}
		}
		return rows.Err()
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// ReleaseServing gives up serving ownership, REFUSING when this instance does
// not hold it: a bystander can never give away another daemon's workspace.
func (s *store) ReleaseServing(ctx context.Context, id WorkspaceID, daemon InstanceID) error {
	fields := dlog.Context{"workspace": string(id), "instance": string(daemon)}
	return s.write(ctx, "daemon.wsm.release_serving", fields, func(ctx context.Context, tx *sql.Tx) error {
		var instance sql.NullString
		err := scanWorkspaceRow(ctx, tx, id, "serving_instance", &instance)
		if err != nil {
			return err
		}
		holder := InstanceID("")
		if instance.Valid {
			holder = InstanceID(instance.String)
		}
		if holder != daemon {
			return &ServingError{Workspace: id, Holder: holder, Claimant: daemon}
		}
		_, err = tx.ExecContext(ctx, `UPDATE workspaces SET serving_instance = NULL WHERE id = ?`, id)
		return err
	})
}

// ServingRelease is one serving row ReleaseOthersServing cleared: the
// workspace, and the instance its row named.
type ServingRelease struct {
	Workspace WorkspaceID
	Instance  InstanceID
}

// ReleaseOthersServing clears every serving row naming an instance other
// than daemon, in one transaction, and answers the rows it cleared.
//
// IT IS FOR THE ONE DAEMON ON THE HOST: a daemon that boots holding the boot
// claim and joins no handover runs alone, so every other instance a row names
// is gone and serves nothing. A row left naming one made the next handover's
// successor refuse the workspace's page calls (2026-12-22, fb8cff6ef3444e8b:
// its row named a9ed572f9cb44eb9, which had died with the host).
func (s *store) ReleaseOthersServing(ctx context.Context, daemon InstanceID) ([]ServingRelease, error) {
	const op = "daemon.wsm.release_others_serving"
	fields := dlog.Context{"instance": string(daemon)}
	if err := s.requireInstance(op, fields, daemon, logsite.Msg("refused a release of the other instances' serving rows with no instance")); err != nil {
		return nil, err
	}
	var released []ServingRelease
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var err error
		if released, err = servedByOthers(ctx, tx, daemon); err != nil {
			return err
		}
		_, err = tx.ExecContext(ctx,
			`UPDATE workspaces SET serving_instance = NULL WHERE serving_instance IS NOT NULL AND serving_instance != '' AND serving_instance != ?`, string(daemon))
		return err
	})
	if err != nil {
		return nil, err
	}
	return released, nil
}

// ReleasedServingContext is the log context of a release of other instances'
// serving rows: how many rows, their workspaces, and the distinct instances
// they named. The cold boot's release and the takeover's record it alike.
func ReleasedServingContext(released []ServingRelease) dlog.Context {
	workspaces := make([]string, 0, len(released))
	instances := make([]string, 0, len(released))
	for _, r := range released {
		workspaces = append(workspaces, string(r.Workspace))
		if !slices.Contains(instances, string(r.Instance)) {
			instances = append(instances, string(r.Instance))
		}
	}
	return dlog.Context{"released": len(released), "workspaces": workspaces, "gone_instances": instances}
}

// ServedByOthers lists every serving row naming an instance other than
// daemon, in workspace order: what ReleaseOthersServing would clear.
func (s *store) ServedByOthers(ctx context.Context, daemon InstanceID) ([]ServingRelease, error) {
	var out []ServingRelease
	err := s.read(ctx, "daemon.wsm.served_by_others", dlog.Context{"instance": string(daemon)}, func(ctx context.Context) error {
		var err error
		out, err = servedByOthers(ctx, s.q(ctx), daemon)
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// servedByOthers is ServedByOthers and ReleaseOthersServing's one read of
// the rows naming an instance other than daemon.
func servedByOthers(ctx context.Context, q interface {
	QueryContext(ctx context.Context, query string, args ...any) (*sql.Rows, error)
}, daemon InstanceID) ([]ServingRelease, error) {
	rows, err := q.QueryContext(ctx,
		`SELECT id, serving_instance FROM workspaces WHERE serving_instance IS NOT NULL AND serving_instance != '' AND serving_instance != ? ORDER BY id`, string(daemon))
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var out []ServingRelease
	for rows.Next() {
		var r ServingRelease
		if err := rows.Scan(&r.Workspace, &r.Instance); err != nil {
			return nil, err
		}
		out = append(out, r)
	}
	return out, rows.Err()
}
