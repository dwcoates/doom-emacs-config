package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// THE LEADS THAT CHECK THEIR REPOSITORY (stage 4 of the spaces plan,
// docs/PLAN-sidebar-spaces-and-leads.md, rulings B6, B15 and B16). A
// repository's checks are run by two of its leads:
//
//   - the merge queue's lead checks each deploy and holds the queue until it
//     decides (repoconfig.v1.LifecycleConfig.deploy_checks). The deploy
//     checks make it when the repository has none (RecordMergeQueueLead);
//   - the repository's own lead, the workspace on its main checkout, checks
//     each span between landings (production_checks). It is registered with
//     its repository, so the checks never make one.
//
// WHICH WORKSPACE LEADS WHICH SPACE IS ONE STORED FACT, workspaces.leads, and
// whether a lead was briefed in its checks yet is a column of the same row,
// workspaces.lead_briefed, set with the kind and cleared when another lead
// replaces it. The deploy_mediators and production_mediators tables they
// replace are still WRITTEN for the merge queue's lead (deploy_mediators),
// so the previous build reads the lead this build records while the two
// serve side by side; nothing of this build reads them but the retirement
// of each production mediator (RecordedProductionMediators).

// leadsConsolidatedDDL is the layout-245 addition:
//
//   - workspaces.lead_briefed: whether a lead was briefed in its checks yet,
//     carried over from deploy_mediators for each merge queue lead;
//   - workspaces.auto_compaction_off: whether the workspace's session never
//     compacts itself (leadcompaction.go);
//   - the merge queue's lead stored in workspaces.leads, from
//     deploy_mediators. That table is keyed by the repository's git common
//     directory, which nothing maps to a repository's id, so the step reads
//     the repository off the recorded workspace's own row, never off the key.
//     A recorded deploy mediator that already leads another space is left as
//     it is: it is corrupt state no build writes, and the next check makes a
//     lead of its own.
//
// IT IS ADDITIVE: two defaulted columns the previous build never names, and a
// kind the previous build already reads off deploy_mediators. The previous
// build's production mediator keeps its table until its retirement.
const leadsConsolidatedDDL = `
ALTER TABLE workspaces ADD COLUMN lead_briefed INTEGER NOT NULL DEFAULT 0;
ALTER TABLE workspaces ADD COLUMN auto_compaction_off INTEGER NOT NULL DEFAULT 0;
` + mergeQueueLeadsFromMediatorsDDL

// mergeQueueLeadsFromMediatorsDDL stores each recorded deploy mediator as its
// repository's merge queue lead (leadsConsolidatedDDL).
const mergeQueueLeadsFromMediatorsDDL = `
UPDATE workspaces SET leads = 'merge_queue',
  lead_briefed = (SELECT d.briefed FROM deploy_mediators AS d WHERE d.workspace_id = workspaces.id)
 WHERE leads = '' AND id IN (SELECT workspace_id FROM deploy_mediators);
`

// MergeQueueLeadName is the workspace name, branch and worktree directory a
// merge queue lead is made under (owner ruling, 2026-11-25: named plainly),
// which no other workspace may take.
const MergeQueueLeadName = "deploy-mediator"

// retiredProductionMediatorName is the name each production mediator was made
// under. It stays reserved while one still stands, until its retirement.
const retiredProductionMediatorName = "prod-mediator"

// ReservedLeadNames are the workspace names, branches and directories only the
// daemon's checks make workspaces under.
var ReservedLeadNames = []string{MergeQueueLeadName, retiredProductionMediatorName}

// Lead is a repository's lead of one kind of space, as its checks find it.
type Lead struct {
	Workspace WorkspaceID
	// Briefed is whether the lead was briefed in its checks yet: its first
	// brief states its checks in full, every later one only the new check.
	Briefed bool
}

// ErrNoCheckingLead is a kind of space whose lead runs no checks: only the
// merge queue's lead and the repository's lead do. Asking for another kind
// is a defect.
var ErrNoCheckingLead = errors.New("wsm: only the merge queue's and the repository's leads run checks")

// checkingKind refuses a kind whose lead runs no checks.
func checkingKind(kind SpaceKind) error {
	if kind != SpaceMergeQueue && kind != SpaceRepository {
		return fmt.Errorf("%w, not a %q space's", ErrNoCheckingLead, kind)
	}
	return nil
}

// LeadOf answers REPO's lead of KIND (the merge queue or the repository), and
// whether it has one. A lead is keyed by its repository's id, the key of the
// stored kind (workspaces_one_lead_per_space); a merge queue key is a git
// common directory, which only its caller can map to a repository.
func (s *store) LeadOf(ctx context.Context, kind SpaceKind, repo RepoID) (Lead, bool, error) {
	const op = "daemon.wsm.lead_of"
	fields := dlog.Context{"repository": string(repo), "kind": string(kind)}
	if err := checkingKind(kind); err != nil {
		s.log.Error(op, "refused a lead of a kind of space that runs no checks", withError(fields, err))
		return Lead{}, false, err
	}
	var (
		out   Lead
		found bool
	)
	err := s.read(ctx, op, fields, func(ctx context.Context) error {
		err := s.q(ctx).QueryRowContext(ctx, `SELECT id, lead_briefed FROM workspaces WHERE repo_id = ? AND leads = ?`, repo, string(kind)).Scan(&out.Workspace, &out.Briefed)
		if errors.Is(err, sql.ErrNoRows) {
			return nil
		}
		if err != nil {
			return err
		}
		found = true
		return nil
	})
	return out, found, err
}

// LeadRepoOf answers the repository whose lead of KIND workspace WS is, and
// whether it is one.
func (s *store) LeadRepoOf(ctx context.Context, kind SpaceKind, ws WorkspaceID) (RepoID, bool, error) {
	const op = "daemon.wsm.lead_repo_of"
	fields := dlog.Context{"workspace": string(ws), "kind": string(kind)}
	if err := checkingKind(kind); err != nil {
		s.log.Error(op, "refused a lead of a kind of space that runs no checks", withError(fields, err))
		return "", false, err
	}
	var (
		repo  RepoID
		found bool
	)
	err := s.read(ctx, op, fields, func(ctx context.Context) error {
		err := s.q(ctx).QueryRowContext(ctx, `SELECT repo_id FROM workspaces WHERE id = ? AND leads = ?`, string(ws), string(kind)).Scan(&repo)
		if errors.Is(err, sql.ErrNoRows) {
			return nil
		}
		if err != nil {
			return err
		}
		found = true
		return nil
	})
	return repo, found, err
}

// ErrLeadsAnotherSpace refuses making a workspace the merge queue's lead when
// it already leads another space: a workspace leads at most one space.
var ErrLeadsAnotherSpace = errors.New("wsm: the workspace already leads another space")

// RecordMergeQueueLead makes WS its repository's merge queue lead, unbriefed,
// in one write: the lead it replaces leads nothing from then on, and the
// previous build's deploy_mediators row for queue KEY names WS too. The
// repository is WS's own. A workspace that leads another space is refused, and
// an unknown one is ErrNotFound, writing nothing.
func (s *store) RecordMergeQueueLead(ctx context.Context, key RepoKey, ws WorkspaceID) error {
	const op = "daemon.wsm.record_merge_queue_lead"
	fields := dlog.Context{"repo": string(key), "workspace": string(ws)}
	key, err := s.normalizedRepoKey(op, key, fields)
	if err != nil {
		return err
	}
	if key == "" || ws == "" {
		err := errors.New("wsm: a merge queue lead names its queue and its workspace")
		s.log.Error(op, "refused a merge queue lead that names no queue or workspace", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var (
			repo  RepoID
			leads string
		)
		if err := scanWorkspaceRow(ctx, tx, ws, "repo_id, leads", &repo, &leads); err != nil {
			return err
		}
		switch SpaceKind(leads) {
		case SpaceMergeQueue, LeadsNothing:
		default:
			return fmt.Errorf("wsm: workspace %s leads its %s space: %w", ws, leads, ErrLeadsAnotherSpace)
		}
		if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET leads = '', lead_briefed = 0 WHERE repo_id = ? AND leads = 'merge_queue' AND id <> ?`, repo, string(ws)); err != nil {
			return err
		}
		if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET leads = 'merge_queue', lead_briefed = 0 WHERE id = ?`, string(ws)); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx,
			`INSERT INTO deploy_mediators (repo_key, workspace_id, briefed) VALUES (?, ?, 0)
			 ON CONFLICT(repo_key) DO UPDATE SET workspace_id = excluded.workspace_id, briefed = 0`,
			string(key), string(ws))
		return err
	})
}

// MarkLeadBriefed records that REPO's lead of KIND was briefed in its checks,
// and the previous build's deploy_mediators row of a merge queue lead too. A
// repository with no such lead is refused: only a lead its checks found is
// briefed.
func (s *store) MarkLeadBriefed(ctx context.Context, kind SpaceKind, repo RepoID) error {
	const op = "daemon.wsm.mark_lead_briefed"
	fields := dlog.Context{"repository": string(repo), "kind": string(kind)}
	if err := checkingKind(kind); err != nil {
		s.log.Error(op, "refused a lead of a kind of space that runs no checks", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET lead_briefed = 1 WHERE leads = ? AND repo_id = ?`, string(kind), repo)
		if err != nil {
			return err
		}
		if n, err := res.RowsAffected(); err != nil {
			return err
		} else if n != 1 {
			return fmt.Errorf("wsm: repository %s has no %s lead to mark briefed", repo, kind)
		}
		if kind != SpaceMergeQueue {
			return nil
		}
		_, err = tx.ExecContext(ctx, `UPDATE deploy_mediators SET briefed = 1
			WHERE workspace_id = (SELECT id FROM workspaces WHERE leads = 'merge_queue' AND repo_id = ?)`, repo)
		return err
	})
}

// RecordedProductionMediator is a production mediator an earlier build
// recorded (production_mediators). The repository's lead took over its checks
// (ruling B16), so each one is retired once (RetireProductionMediator).
type RecordedProductionMediator struct {
	Repo      RepoKey
	Workspace WorkspaceID
}

// RecordedProductionMediators answers every production mediator still
// recorded, by repository.
func (s *store) RecordedProductionMediators(ctx context.Context) ([]RecordedProductionMediator, error) {
	const op = "daemon.wsm.recorded_production_mediators"
	var out []RecordedProductionMediator
	err := s.read(ctx, op, nil, func(ctx context.Context) error {
		rows, err := s.q(ctx).QueryContext(ctx, `SELECT repo_key, workspace_id FROM production_mediators ORDER BY repo_key`)
		if err != nil {
			return err
		}
		defer rows.Close()
		for rows.Next() {
			var m RecordedProductionMediator
			if err := rows.Scan(&m.Repo, &m.Workspace); err != nil {
				return err
			}
			out = append(out, m)
		}
		return rows.Err()
	})
	return out, err
}

// RetireProductionMediator retires production mediator WS in one write,
// answering its repository's lead, which took over its checks (ruling B16):
// each of its children becomes the lead's child, keeping whether its parent
// follows it, since the lead dispatches what the mediator did, and its
// production_mediators row goes. Closing the workspace is its caller's,
// through the close every workspace takes. A mediator no longer recorded
// answers the lead with nothing written, so a retirement cut short is carried
// out again whole. A mediator gone from the registry is ErrNotFound, and a
// repository with no lead ErrNoRepositoryLead.
func (s *store) RetireProductionMediator(ctx context.Context, ws WorkspaceID) (WorkspaceID, error) {
	const op = "daemon.wsm.retire_production_mediator"
	fields := dlog.Context{"workspace": string(ws)}
	var lead WorkspaceID
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		// THE REPOSITORY IS THE MEDIATOR'S OWN: the queue key is a git common
		// directory, which nothing maps to a repository's id.
		var repoID RepoID
		if err := scanWorkspaceRow(ctx, tx, ws, "repo_id", &repoID); err != nil {
			return err
		}
		var err error
		if lead, err = repositoryLead(ctx, tx, repoID); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `DELETE FROM production_mediators WHERE workspace_id = ?`, string(ws))
		if err != nil {
			return err
		}
		if touched, err := sqlrows.TouchedRow(res); err != nil || !touched {
			return err
		}
		if lead == ws {
			return nil
		}
		_, err = tx.ExecContext(ctx, `UPDATE workspaces SET parent_id = ? WHERE parent_id = ?`, string(lead), string(ws))
		return err
	})
	return lead, err
}
