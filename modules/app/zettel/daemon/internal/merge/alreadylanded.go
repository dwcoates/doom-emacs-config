package merge

import (
	"context"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
)

// conflictRepairOrigin is the origin of the turn the queue gives a merge's own
// agent to resolve its rebase's conflicts.
var conflictRepairOrigin = AsideForConflicts.origin().String()

// AlreadyLanded implements Orchestrator: WS's own agent declares, from the
// conflict resolution the queue gave it, that the target already carries all
// of its branch's work under other commits, saying REASON. The declaration is
// recorded on the rebase the resolution works on (wsm.DeclareAlreadyLanded),
// so it outlives a restart, a step aside and a requeue, and the rebase that
// then drops every commit of the branch concludes the merge as already on the
// target, with nothing to land (keptCommits), rather than failing it as work
// lost (2026-12-14: purge-unregistered-worktree's one commit duplicated a fix
// already on master; its resolution dropped it and its merge failed at
// ERROR). A workspace running no conflict resolution of its merge is refused
// (ArmNoRepairTurn).
func (o *orchestrator) AlreadyLanded(ctx context.Context, ws ids.WorkspaceID, reason string) error {
	const op = "daemon.merge.already_landed"
	log := o.log(ctx, ws)
	fields := dlog.Context{"workspace": string(ws), "reason": reason}
	running, open, err := o.runsTurnOf(ctx, ws, []string{conflictRepairOrigin})
	if err != nil {
		log.Error(op, "could not read whether the workspace runs a conflict resolution; the declaration that its branch already landed is not recorded", withField(fields, "error", err.Error()))
		return err
	}
	if !running {
		log.Info(op, "refused a declaration that the branch already landed from a workspace running no conflict resolution of its merge", withField(fields, "open_turns", open))
		return refuse(ArmNoRepairTurn, ws, "no conflict resolution of this workspace's merge is running")
	}
	repo, err := o.queueOf(ctx, ws)
	if err != nil {
		log.Error(op, "could not find the queue of the merge whose conflict resolution declared its branch already landed", withField(fields, "error", err.Error()))
		return err
	}
	fields["repo"] = string(repo)
	if err := o.deps.DB.DeclareAlreadyLanded(ctx, repo, ws, reason); err != nil {
		log.Error(op, "could not record the conflict resolution's declaration that the branch already landed", withField(fields, "error", err.Error()))
		return err
	}
	log.Info(op, "the merge's conflict resolution declared the branch's work already on the target; a rebase that drops every commit concludes with nothing to land", fields)
	return nil
}
