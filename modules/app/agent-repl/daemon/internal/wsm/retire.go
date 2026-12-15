package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"agent-repld/internal/dlog"
)

// RetireRepository deletes a repository's record and every workspace record
// registered under it, in ONE transaction: either all of them go or none do.
//
// It is the boot's answer to a repository whose directory is gone
// (internal/boot retireGoneRepositories): nothing can be restored or worked in
// there, yet the row drew in the sidebar and every worktree reap logged it.
// The workspaces go the way Forget takes one -- their creation jobs by hand,
// every dependent row by the schema's cascade -- and the repository goes
// through deleteRepositoryRows, the same removal Forget's last-workspace tail
// uses.
//
// IT REFUSES rather than discards. An OPEN workspace is one a user can still
// act on, and a held prompt, a lease or a merge-queue entry is undelivered
// intent or unfinished work; each answers ErrRepositoryInUse, naming what was
// found, and writes nothing.
func (s *store) RetireRepository(ctx context.Context, id RepoID) (RetireReport, error) {
	return s.deleteRepository(ctx, "daemon.wsm.retire_repository", id, append([]inUseCheck{
		{"open workspaces", `SELECT count(*) FROM workspaces WHERE repo_id = ? AND closed = 0 AND leads NOT IN ('repository', 'subsection', 'one_shots', 'merge_queue')`, false},
		{"undelivered held prompts", `SELECT count(*) FROM held_prompts JOIN workspaces ON workspaces.id = held_prompts.workspace_id
		   WHERE workspaces.repo_id = ? AND held_prompts.tombstone_kind IS NULL`, false},
	}, mergeWorkChecks...))
}

// ForgetRepository deletes a repository's record and every workspace record
// registered under it, in ONE transaction, exactly as RetireRepository does,
// but for a repository the USER asked to forget (the ForgetRepository verb):
// its workspaces may be open and may hold undelivered prompts, because
// forgetting the repository is the user discarding them.
//
// IT STILL REFUSES MERGE WORK (ErrRepositoryInUse): a lease or a merge-queue
// entry is a merge some driver is running or will run against these rows,
// and deleting them under it would leave that driver stepping a workspace
// that is gone. The caller evicts the merge first.
func (s *store) ForgetRepository(ctx context.Context, id RepoID) (RetireReport, error) {
	return s.deleteRepository(ctx, "daemon.wsm.forget_repository", id, mergeWorkChecks)
}

// inUseCheck is one refusal of a repository deletion: QUERY counts the rows
// that keep the repository, asked with the repository's id, and its dir as
// well when withDir is set.
type inUseCheck struct {
	what    string
	query   string
	withDir bool
}

// mergeWorkChecks are the refusals both deletions share: a merge running
// (a lease) or waiting (a queue entry) against the repository.
var mergeWorkChecks = []inUseCheck{
	{"leases", `SELECT count(*) FROM leases JOIN workspaces ON workspaces.id = leases.workspace_id WHERE workspaces.repo_id = ?`, false},
	{"merge-queue entries", `SELECT count(*) FROM merge_queue WHERE workspace_id IN (SELECT id FROM workspaces WHERE repo_id = ?)
	   OR repo_key = ?`, true},
}

// deleteRepository is the ONE body of both repository deletions: it refuses
// with ErrRepositoryInUse on the first of CHECKS that counts a row, writing
// nothing, and otherwise deletes the repository and every workspace under it
// -- their creation jobs by hand, every dependent row by the schema's
// cascade, the repository through deleteRepositoryRows -- in one
// transaction.
func (s *store) deleteRepository(ctx context.Context, op string, id RepoID, checks []inUseCheck) (RetireReport, error) {
	var out RetireReport
	err := s.write(ctx, op, dlog.Context{"repo": string(id)}, func(ctx context.Context, tx *sql.Tx) error {
		out = RetireReport{}
		var repoDir string
		err := tx.QueryRowContext(ctx, `SELECT dir FROM repositories WHERE id = ?`, id).Scan(&repoDir)
		switch {
		case errors.Is(err, sql.ErrNoRows):
			return fmt.Errorf("wsm: repository %s: %w", id, ErrNotFound)
		case err != nil:
			return err
		}
		for _, check := range checks {
			args := []any{id}
			if check.withDir {
				args = append(args, repoDir)
			}
			var n int
			if err := tx.QueryRowContext(ctx, check.query, args...).Scan(&n); err != nil {
				return err
			}
			if n > 0 {
				return fmt.Errorf("wsm: repository %s has %d %s: %w", id, n, check.what, ErrRepositoryInUse)
			}
		}
		rows, err := tx.QueryContext(ctx, `SELECT id, leads IN ('subsection', 'one_shots') FROM workspaces WHERE repo_id = ? ORDER BY id`, id)
		if err != nil {
			return err
		}
		var workspaces, spaceLeads []WorkspaceID
		for rows.Next() {
			var ws WorkspaceID
			var leadsSpace bool
			if err := rows.Scan(&ws, &leadsSpace); err != nil {
				rows.Close()
				return err
			}
			workspaces = append(workspaces, ws)
			if leadsSpace {
				spaceLeads = append(spaceLeads, ws)
			}
		}
		if err := rows.Close(); err != nil {
			return err
		}
		if err := rows.Err(); err != nil {
			return err
		}
		if _, err := tx.ExecContext(ctx, `DELETE FROM creation_jobs WHERE workspace_id IN (SELECT id FROM workspaces WHERE repo_id = ?)`, id); err != nil {
			return err
		}
		if err := deleteWorkspacesOf(ctx, tx, id); err != nil {
			return err
		}
		if err := deleteRepositoryRows(ctx, tx, id, repoDir); err != nil {
			return err
		}
		out.RepositoryDir = repoDir
		out.Workspaces = workspaces
		out.SpaceLeads = spaceLeads
		return nil
	})
	if err != nil {
		return RetireReport{}, err
	}
	return out, nil
}
