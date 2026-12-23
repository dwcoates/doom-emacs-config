package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// A REBASE A MERGE'S OWN CONFLICT REPAIR WORKED ON IS THE QUEUE'S DURABLE
// FACT (2026-11-20: sidebar-roster-streams' merge livelocked). A merge that
// steps aside from the head to resolve its rebase's conflicts leaves that
// rebase standing in its worktree for its repair turn; once the turn ended,
// the merge returns to the line and continues the rebase when it heads the
// queue. Its progress record says so only while its merge lease stands, and
// a requeue drops both: the merge then started afresh, read the standing
// rebase as a cut run's leftover, aborted the resolution, and met the same
// conflict on the same tip again, forever.
//
// So the fact is written on the queue entry itself, the moment the repairing
// turn is handed over (RecordResolvedRebase): the tip the rebase replays
// onto, the branch's head before it, and the repairing turn. It is the
// merge's own state from then on, whatever cuts the run that prompted it --
// a step aside, a requeue, a handover or the daemon's exit (2026-11-20:
// gh-workflow-run-subscribe's waiting merge had its resolving rebase cut by a
// handover while its turn resolved it, returned to the line carrying
// nothing, and the next landing aborted the resolution as a cut run's
// leftover). The entry outlives every requeue, so whichever run takes the
// merge up next reads the fact rather than guessing from the worktree, and
// the fact goes with the entry. ClearResolvedRebase retires it once the
// rebase it names has finished, or no longer stands.

// mergeQueueResolvedRebaseDDL is the layout-179 addition: the rebase a
// merge's own conflict repair worked on (ResolvedRebase). IT IS ADDITIVE: the
// previous build's INSERT and UPDATE name none of the columns, so a row it
// writes takes NULL -- an entry with no resolved rebase, which is all that
// build knew.
const mergeQueueResolvedRebaseDDL = `
ALTER TABLE merge_queue ADD COLUMN resolved_tip TEXT;
ALTER TABLE merge_queue ADD COLUMN resolved_branch_head TEXT;
ALTER TABLE merge_queue ADD COLUMN resolved_turn TEXT;
`

// mergeQueueAlreadyLandedDDL is the layout-262 addition: the repairing
// turn's declaration that the target already carries the branch's work
// (ResolvedRebase.AlreadyLanded). IT IS ADDITIVE: the previous build names
// none of it, so a row it writes takes NULL -- no declaration, which is all
// that build knew.
const mergeQueueAlreadyLandedDDL = `
ALTER TABLE merge_queue ADD COLUMN resolved_already_landed TEXT;
`

// ResolvedRebase is the rebase a merge's own conflict repair worked on, left
// standing in its worktree for the merge to continue: Tip is the target's tip
// it replays onto, BranchHead the branch's head before it, and Turn the
// repairing turn that worked on it.
//
// AlreadyLanded is that turn's declaration, empty when it made none, that the
// target already carries all of the branch's work under other commits, saying
// why (DeclareAlreadyLanded): its resolution drops the branch's commits on
// purpose, so a rebase that keeps none of them concludes with nothing to land
// rather than failing as work lost (2026-12-14: purge-unregistered-worktree's
// one commit duplicated a fix already on master, its resolution dropped it,
// and its merge failed at ERROR).
type ResolvedRebase struct {
	Tip           string
	BranchHead    string
	Turn          TurnID
	AlreadyLanded string
}

// validate refuses a resolved rebase missing any of its facts.
func (r ResolvedRebase) validate() error {
	if r.Tip == "" || r.BranchHead == "" || r.Turn == "" {
		return fmt.Errorf("wsm: a resolved rebase names its tip, its branch head and its turn (tip %q, branch head %q, turn %q)", r.Tip, r.BranchHead, r.Turn)
	}
	return nil
}

// resolvedRebaseColumns are the three columns as one write binds them: NULL
// for no resolved rebase.
func resolvedRebaseColumns(r *ResolvedRebase) (tip, head, turn sql.NullString) {
	if r == nil {
		return
	}
	return sql.NullString{String: r.Tip, Valid: true}, sql.NullString{String: r.BranchHead, Valid: true}, sql.NullString{String: string(r.Turn), Valid: true}
}

// decodeResolvedRebase answers the resolved rebase ROW's columns name, nil
// when none is set; a row setting only some of the three, or a declaration
// with no resolved rebase, is a DecodeError.
func decodeResolvedRebase(row string, tip, head, turn, alreadyLanded sql.NullString) (*ResolvedRebase, error) {
	if !tip.Valid && !head.Valid && !turn.Valid {
		if alreadyLanded.Valid {
			return nil, &DecodeError{Table: "merge_queue", Row: row, Field: "resolved_already_landed",
				Err: fmt.Errorf("declares the branch already landed (%q) on no resolved rebase", alreadyLanded.String)}
		}
		return nil, nil
	}
	r := ResolvedRebase{Tip: tip.String, BranchHead: head.String, Turn: TurnID(turn.String), AlreadyLanded: alreadyLanded.String}
	if err := r.validate(); err != nil {
		return nil, &DecodeError{Table: "merge_queue", Row: row, Field: "resolved_tip", Err: err}
	}
	return &r, nil
}

// errResolvedRebaseRefused refuses a resolved rebase recorded on a merge
// that is resolving no conflicts of its own rebase.
var errResolvedRebaseRefused = errors.New("wsm: only a merge resolving its own rebase's conflicts records a resolved rebase")

// ResolvesConflicts reports whether an entry in STATE, stepped aside for
// ASIDE, may be resolving its own rebase's conflicts: the merge at work
// (resolving in place, before any step aside), or one stepped aside for its
// conflicts, from the head or from its waiting place. A merge waiting in
// line runs a git-only rebase, which prompts nothing.
func ResolvesConflicts(state MergeQueueState, aside MergeAside) bool {
	switch {
	case state == MergeAdmitted && aside == MergeAsideNone:
		return true
	case state == MergeRemediating:
		return aside == MergeAsideConflicts || aside == MergeAsideWaitingConflicts
	}
	return false
}

// RecordResolvedRebase records RESOLVED on ID's entry in REPO's queue,
// replacing any it carried, with no declaration that the branch already
// landed: each repairing turn makes its own. A malformed resolved rebase and an entry
// resolving no conflicts (errResolvedRebaseRefused) are refusals recorded at
// ERROR; a workspace with no entry is ErrNotFound. None of them writes
// anything.
func (s *store) RecordResolvedRebase(ctx context.Context, repo RepoKey, id WorkspaceID, resolved ResolvedRebase) error {
	const op = "daemon.wsm.record_resolved_rebase"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo), "workspace": string(id)})
	if err != nil {
		return err
	}
	fields := dlog.Context{"repo": string(key), "workspace": string(id), "resolved_tip": resolved.Tip,
		"resolved_branch_head": resolved.BranchHead, "resolved_turn": string(resolved.Turn)}
	if err := resolved.validate(); err != nil {
		s.log.Error(op, "refused a malformed resolved rebase", withError(fields, err))
		return err
	}
	tip, head, turn := resolvedRebaseColumns(&resolved)
	return s.writeQueue(ctx, op, fields, key, func(ctx context.Context, tx *sql.Tx) error {
		_, state, err := entryPlace(ctx, tx, key, id)
		if err != nil {
			return err
		}
		var aside int64
		if err := tx.QueryRowContext(ctx, `SELECT aside FROM merge_queue WHERE repo_key = ? AND workspace_id = ?`, key, id).Scan(&aside); err != nil {
			return err
		}
		if !ResolvesConflicts(state, MergeAside(aside)) {
			return fmt.Errorf("%w: workspace %s in repo %q is %s, stepped aside for %s", errResolvedRebaseRefused, id, key, state, MergeAside(aside))
		}
		_, err = tx.ExecContext(ctx, `UPDATE merge_queue SET resolved_tip = ?, resolved_branch_head = ?, resolved_turn = ?, resolved_already_landed = NULL
WHERE repo_key = ? AND workspace_id = ?`, tip, head, turn, key, id)
		return err
	})
}

// ClearResolvedRebase retires the resolved rebase ID's entry in REPO's queue
// carries, answering whether it carried one. A workspace with no entry is
// ErrNotFound.
func (s *store) ClearResolvedRebase(ctx context.Context, repo RepoKey, id WorkspaceID) (bool, error) {
	const op = "daemon.wsm.clear_resolved_rebase"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo), "workspace": string(id)})
	if err != nil {
		return false, err
	}
	fields := dlog.Context{"repo": string(key), "workspace": string(id)}
	cleared := false
	err = s.writeQueue(ctx, op, fields, key, func(ctx context.Context, tx *sql.Tx) error {
		if _, _, err := entryPlace(ctx, tx, key, id); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `UPDATE merge_queue SET resolved_tip = NULL, resolved_branch_head = NULL, resolved_turn = NULL, resolved_already_landed = NULL
WHERE repo_key = ? AND workspace_id = ? AND resolved_tip IS NOT NULL`, key, id)
		if err != nil {
			return err
		}
		cleared, err = sqlrows.TouchedRow(res)
		return err
	})
	return cleared, err
}

// errNoResolvedRebase refuses a declaration that the branch already landed on
// an entry carrying no resolved rebase: only a conflict repair declares it.
var errNoResolvedRebase = errors.New("wsm: only a merge whose own conflict repair works on its rebase declares its branch already landed")

// DeclareAlreadyLanded records on ID's entry in REPO's queue the repairing
// turn's declaration that the target already carries all of the branch's
// work, saying REASON (ResolvedRebase.AlreadyLanded), replacing any it
// carried. An empty reason and an entry carrying no resolved rebase
// (errNoResolvedRebase) are refusals recorded at ERROR; a workspace with no
// entry is ErrNotFound. None of them writes anything.
func (s *store) DeclareAlreadyLanded(ctx context.Context, repo RepoKey, id WorkspaceID, reason string) error {
	const op = "daemon.wsm.declare_already_landed"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo), "workspace": string(id)})
	if err != nil {
		return err
	}
	fields := dlog.Context{"repo": string(key), "workspace": string(id), "reason": reason}
	if reason == "" {
		err := errors.New("wsm: a declaration that the branch already landed says why")
		s.log.Error(op, "refused a declaration that the branch already landed with no reason", withError(fields, err))
		return err
	}
	return s.writeQueue(ctx, op, fields, key, func(ctx context.Context, tx *sql.Tx) error {
		if _, _, err := entryPlace(ctx, tx, key, id); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `UPDATE merge_queue SET resolved_already_landed = ?
WHERE repo_key = ? AND workspace_id = ? AND resolved_turn IS NOT NULL`, reason, key, id)
		if err != nil {
			return err
		}
		touched, err := sqlrows.TouchedRow(res)
		if err != nil {
			return err
		}
		if !touched {
			return fmt.Errorf("%w: workspace %s in repo %q", errNoResolvedRebase, id, key)
		}
		return nil
	})
}
