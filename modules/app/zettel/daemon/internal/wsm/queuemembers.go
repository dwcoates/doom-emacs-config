package wsm

import (
	"context"
	"database/sql"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// A MERGE STANDING ON ITS QUEUE IS A MEMBER OF THE MERGE QUEUE'S SPACE (stage
// 6 of the spaces plan, docs/PLAN-sidebar-spaces-and-leads.md, rulings A12,
// B18 and B29): the merge queue lead's child, drawn in the queue and nowhere
// else. Joining moves the workspace under the lead, quietly (the lead is not
// told of it, B30), and keeps the parent it had and whether that parent was
// told of it; leaving restores both.
//
//   - A workspace JOINS when its merge is put in line: its merge_queue row
//     leaves the REQUESTED state. A merge only requested, its asking turn
//     still running, is in no line.
//   - It STAYS a member while its merge stands on the queue: in line, off it
//     (off_queue_merges; an evicted merge stays drawn in the queue, A16), or
//     landed and still deploying (deploying_merges, written before the
//     landing's queue row goes, and kept until its deploy's check ends).
//   - It LEAVES when its merge stands nowhere: its deploy's check ended, it
//     was discarded, or its workspace closed.
//
// THE DATABASE HOLDS IT, in triggers on the two tables a merge stands in, so
// every write that moves a merge moves its workspace with it in the same
// statement, whichever build writes: a merge the previous build queues or
// discards during a handover joins or leaves the space as one of this
// build's does.
//
//   - workspaces.queue_joined: whether the workspace was moved under its
//     merge queue's lead when it joined, which only the leave reverses. A
//     workspace the lead created is its child already and is never moved, so
//     it never joins this way, and a lead never joins.
//   - workspaces.queue_parent_id: the parent the workspace had when it
//     joined (B29). Its footer lists the workspace, a landing tells it, and
//     it may not close while the workspace stands on the queue. NULL only
//     once that parent's row is deleted, and the leave then files the
//     workspace in its repository's own space.
//   - workspaces.queue_parent_follows: whether that parent was told of the
//     workspace (B35), restored with it.

// mergeQueueLeadOfW is the merge queue lead of the repository of the row
// aliased `workspaces`.
const mergeQueueLeadOfW = `(SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'merge_queue')`

// joinMergeQueueSpaceSQL moves the workspaces its WHERE clause selects (the
// caller appends `AND <condition>`) under their merge queue's lead, keeping
// their parent: THE ONE STATEMENT of a join, which the trigger and the step
// that files the merges already standing both run.
const joinMergeQueueSpaceSQL = `UPDATE workspaces SET queue_joined = 1, queue_parent_id = parent_id, queue_parent_follows = parent_follows,
    parent_id = ` + mergeQueueLeadOfW + `, parent_follows = 0
  WHERE leads = '' AND NOT queue_joined
    AND ` + mergeQueueLeadOfW + ` IS NOT NULL AND parent_id IS NOT ` + mergeQueueLeadOfW

// leaveMergeQueueSpaceSQL returns the workspaces its WHERE clause selects
// (the caller appends `AND <condition>`) to the parent each had when it
// joined, or to its repository's own space when that parent's row is gone:
// THE ONE STATEMENT of a leave.
const leaveMergeQueueSpaceSQL = `UPDATE workspaces SET
    parent_id = COALESCE(queue_parent_id, (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'repository')),
    parent_follows = CASE WHEN queue_parent_id IS NULL THEN 0 ELSE queue_parent_follows END,
    queue_joined = 0, queue_parent_id = NULL, queue_parent_follows = 0
  WHERE queue_joined`

// writeFamilyEdge writes workspace ID's family edge inside TX: its parent
// PARENT (NULL for none) and whether that parent follows it. A workspace in
// the merge queue's space keeps its stored parent there, the lead, and its
// family edge moves in queue_parent_id instead, so a retarget or a filing
// of a queued workspace takes effect when it leaves the queue. THE ONE WRITE
// of a parent edge outside the join and the leave; any other write of a
// queued workspace's parent is refused (workspaces_queued_stays_in_its_space).
func writeFamilyEdge(ctx context.Context, tx *sql.Tx, id WorkspaceID, parent sql.NullString, follows bool) error {
	res, err := tx.ExecContext(ctx, `UPDATE workspaces SET
		parent_id = CASE WHEN queue_joined THEN parent_id ELSE ? END,
		parent_follows = CASE WHEN queue_joined THEN parent_follows ELSE ? END,
		queue_parent_id = CASE WHEN queue_joined THEN ? ELSE NULL END,
		queue_parent_follows = CASE WHEN queue_joined THEN ? ELSE 0 END
		WHERE id = ?`, parent, follows, parent, follows, id)
	if err != nil {
		return err
	}
	return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
}

// standsNowhereEntry and standsNowhereDeploying are whether the merge of
// the workspace a deleted row named stands nowhere on its queue: in no line,
// off it in no record, and deploying in no record. One is spelled over a
// queue or off-queue row's OLD.workspace_id, the other over a deploying row's
// OLD.workspace; TestStandsNowhereIsOneConditionOverEitherRow holds them to
// one text.
const (
	standsNowhereEntry = `NOT EXISTS (SELECT 1 FROM merge_queue WHERE workspace_id = OLD.workspace_id)
 AND NOT EXISTS (SELECT 1 FROM off_queue_merges WHERE workspace_id = OLD.workspace_id)
 AND NOT EXISTS (SELECT 1 FROM deploying_merges WHERE workspace = OLD.workspace_id)`
	standsNowhereDeploying = `NOT EXISTS (SELECT 1 FROM merge_queue WHERE workspace_id = OLD.workspace)
 AND NOT EXISTS (SELECT 1 FROM off_queue_merges WHERE workspace_id = OLD.workspace)
 AND NOT EXISTS (SELECT 1 FROM deploying_merges WHERE workspace = OLD.workspace)`
)

// mergeQueueRequestedState is MergeRequested as merge_queue.state stores it,
// spelled out for the triggers' text (a constant expression cannot format
// it); TestMergeQueueRequestedStateIsStored pins the two together.
const mergeQueueRequestedState = "2"

// mergeQueueMembersDDL is the layout-255 addition: the columns and the
// triggers of a merge queue space's membership. IT IS ADDITIVE: defaulted
// columns the previous build never names, and triggers that move a parent
// the previous build reads as it reads any parent.
const mergeQueueMembersDDL = `
ALTER TABLE workspaces ADD COLUMN queue_joined INTEGER NOT NULL DEFAULT 0;
ALTER TABLE workspaces ADD COLUMN queue_parent_id TEXT REFERENCES workspaces(id) ON DELETE SET NULL;
ALTER TABLE workspaces ADD COLUMN queue_parent_follows INTEGER NOT NULL DEFAULT 0;
CREATE TRIGGER workspaces_queued_stays_in_its_space BEFORE UPDATE OF parent_id ON workspaces
WHEN OLD.queue_joined AND NEW.queue_joined
 AND NEW.parent_id IS NOT (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = NEW.repo_id AND lead.leads = 'merge_queue')
BEGIN
  SELECT RAISE(ABORT, 'wsm: a workspace whose merge stands on its queue sits in the merge queue''s space until it leaves the queue');
END;
CREATE TRIGGER merge_queue_member_joins AFTER UPDATE OF state ON merge_queue
WHEN OLD.state = ` + mergeQueueRequestedState + ` AND NEW.state <> ` + mergeQueueRequestedState + `
BEGIN
  ` + joinMergeQueueSpaceSQL + ` AND id = NEW.workspace_id;
END;
CREATE TRIGGER merge_queue_member_leaves_the_line AFTER DELETE ON merge_queue
WHEN ` + standsNowhereEntry + `
BEGIN
  ` + leaveMergeQueueSpaceSQL + ` AND id = OLD.workspace_id;
END;
CREATE TRIGGER merge_queue_member_leaves_off_the_queue AFTER DELETE ON off_queue_merges
WHEN ` + standsNowhereEntry + `
BEGIN
  ` + leaveMergeQueueSpaceSQL + ` AND id = OLD.workspace_id;
END;
CREATE TRIGGER merge_queue_member_leaves_deploying AFTER DELETE ON deploying_merges
WHEN ` + standsNowhereDeploying + `
BEGIN
  ` + leaveMergeQueueSpaceSQL + ` AND id = OLD.workspace;
END;
CREATE TRIGGER merge_queue_member_replaced_deploying AFTER UPDATE OF workspace ON deploying_merges
WHEN OLD.workspace <> NEW.workspace AND ` + standsNowhereDeploying + `
BEGIN
  ` + leaveMergeQueueSpaceSQL + ` AND id = OLD.workspace;
END;
`

// fileMergeQueueMembers is layout 255's rewrite: every repository is given
// its merge queue lead, made as a subsection's lead is (owing its worktree,
// its repository lead's quiet child), when it has none, so a join always has
// a lead to move under (ruling B20: a space's lead is inherent); then every
// merge already standing on a queue joins its space.
//
// IT IS ADDITIVE: rows the previous build reads in shapes it already reads.
func fileMergeQueueMembers(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	made, err := makeMissingMergeQueueLeads(ctx, tx, time.Now())
	if err != nil {
		return err
	}
	res, err := tx.ExecContext(ctx, joinMergeQueueSpaceSQL+`
    AND (EXISTS (SELECT 1 FROM merge_queue AS q WHERE q.workspace_id = workspaces.id AND q.state <> ?)
      OR EXISTS (SELECT 1 FROM off_queue_merges AS o WHERE o.workspace_id = workspaces.id)
      OR EXISTS (SELECT 1 FROM deploying_merges AS d WHERE d.workspace = workspaces.id))`, int(MergeRequested))
	if err != nil {
		return fmt.Errorf("wsm: file the merges standing on a queue into its space: %w", err)
	}
	joined, err := res.RowsAffected()
	if err != nil {
		return err
	}
	log.Info("daemon.wsm.open", "gave every repository its merge queue lead and filed the merges standing on each queue into its space", dlog.Context{
		"leads_made": made, "members_filed": joined,
	})
	return nil
}

// makeMissingMergeQueueLeads writes, inside TX, the merge queue lead of every
// repository with a lead of its own space and no merge queue lead, open or
// closed, and answers how many it wrote.
func makeMissingMergeQueueLeads(ctx context.Context, tx *sql.Tx, at time.Time) (int, error) {
	repos, err := sqlrows.ListRows(ctx, tx, `SELECT r.id FROM repositories AS r
		WHERE EXISTS (SELECT 1 FROM workspaces AS w WHERE w.repo_id = r.id AND w.leads = 'repository')
		  AND NOT EXISTS (SELECT 1 FROM workspaces AS w WHERE w.repo_id = r.id AND w.leads = 'merge_queue')
		ORDER BY r.id`,
		func(row interface{ Scan(...any) error }) (RepoID, error) {
			var id RepoID
			return id, row.Scan(&id)
		})
	if err != nil {
		return 0, fmt.Errorf("wsm: read the repositories with no merge queue lead: %w", err)
	}
	for _, repo := range repos {
		if _, err := insertLead(ctx, tx, repo, SpaceMergeQueue, MergeQueueLeadName, nil, at); err != nil {
			return 0, fmt.Errorf("wsm: make repository %s's merge queue lead: %w", repo, err)
		}
	}
	return len(repos), nil
}
