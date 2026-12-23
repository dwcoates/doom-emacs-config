package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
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
// replaces it. The deploy_mediators and production_mediators tables it
// replaced are dropped by layout 247 (retiredMediatorTablesDDL).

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

// retiredProductionMediatorName is the name each production mediator was
// made under, before the repository's lead took its checks (2026-12). It
// stays reserved: a retired mediator's branch and worktree directory may
// still stand, and a workspace made under its name would collide with them.
const retiredProductionMediatorName = "prod-mediator"

// ReservedLeadNames are the workspace names, branches and directories only the
// daemon's checks make workspaces under.
var ReservedLeadNames = []string{MergeQueueLeadName, retiredProductionMediatorName}

// leadsStragglersDDL is the layout-246 addition: what the build before it,
// which wrote both shapes, left only in the mediator tables while it served
// beside its successor.
//
//   - A deploy mediator recorded there in place of the stored merge queue
//     lead replaces it, as layout 245 stores each one.
//   - A production mediator still recorded, whose retirement never ran, has
//     its children of its own repository filed under the repository's lead,
//     keeping whether its parent follows them; the mediator itself stands as
//     an ordinary workspace once its table goes.
//
// IT IS ADDITIVE: it rewrites rows the previous build reads in the same
// shapes.
const leadsStragglersDDL = `
UPDATE workspaces SET leads = '', lead_briefed = 0
 WHERE leads = 'merge_queue' AND id NOT IN (SELECT workspace_id FROM deploy_mediators)
   AND repo_id IN (SELECT w.repo_id FROM workspaces AS w JOIN deploy_mediators AS d ON d.workspace_id = w.id);
` + mergeQueueLeadsFromMediatorsDDL + `
UPDATE workspaces SET parent_id = (SELECT l.id FROM workspaces AS l WHERE l.leads = 'repository' AND l.repo_id = workspaces.repo_id)
 WHERE parent_id IN (SELECT p.workspace_id FROM production_mediators AS p JOIN workspaces AS m ON m.id = p.workspace_id
   WHERE m.repo_id = workspaces.repo_id AND m.leads = '');
`

// retiredMediatorTablesDDL is the layout-247 contract: the mediator tables
// the stored kind replaced, which no build from layout 246 on reads.
const retiredMediatorTablesDDL = `
DROP TABLE deploy_mediators;
DROP TABLE production_mediators;
`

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
// in one write: the lead it replaces leads nothing from then on. The
// repository is WS's own; KEY names the queue for the record. A workspace that
// leads another space is refused, and an unknown one is ErrNotFound, writing
// nothing.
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
		// THE QUEUE'S MEMBERS MOVE WITH ITS LEAD: every merge standing on the
		// queue sits in the new lead's space (queuemembers.go).
		_, err := tx.ExecContext(ctx, `UPDATE workspaces SET parent_id = ? WHERE repo_id = ? AND queue_joined AND id <> ?`, string(ws), repo, string(ws))
		return err
	})
}

// MarkLeadBriefed records that REPO's lead of KIND was briefed in its checks.
// A repository with no such lead is refused: only a lead its checks found is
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
		return nil
	})
}
