package workspace

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"strings"
	"sync"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/logging/logsite"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// Finish ends a workspace whose work was DELIVERED or ABANDONED, as BY asked:
// the one way a workspace ends besides a landing, which finishes it once its
// merge lands (owner ruling, 2026-12-14). It REQUIRES QUIET — no turn in
// flight, no live work, no queued merge. A standing cold gate, a parked
// session and an undelivered held prompt do NOT block (blockedClose).
//
// A refusal MANIFESTS IN THE FOOTER as well as in the answer, so the user sees
// why the workspace would not finish where they are looking.
//
// A WORKSPACE WITH OPEN CHILDREN IS NOT FINISHED: the finish is refused with
// the children named (wsm.HasOpenChildrenError, has_open_children).
//
// WHAT A FINISH LEAVES: the session is ended and the linked worktree removed;
// the branch, the transcripts and the record stay, so a reopen checks the
// branch out again and resumes the conversation. The daemon purges the
// workspace three days later (purge.go).
//
// IT ANSWERS ONCE THE FINISH IS RECORDED AND PUBLISHED, so the workspace
// leaves every view at once; the worktree is removed in the background
// (leaveTreeBehind).
func (v *verbs) Finish(ctx context.Context, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) error {
	return v.finish(ctx, ws, by, outcome, children, finishInterrupting)
}

// FinishForced is the user closing WS over its unfinished work
// (zettel.v1.FinishWorkspaceDelivered.force): none of the quietness
// blockers but a held lease refuses it, and the worktree goes with whatever it
// holds. See clearForForcedFinish. The family rule still applies under
// wsm.ChildrenHold.
func (v *verbs) FinishForced(ctx context.Context, ws ids.WorkspaceID, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) error {
	return v.finish(ctx, ws, wsm.FinishByUser, outcome, children, finishForced)
}

// finishQuietly is Finish with no turn interrupted: a turn in flight refuses
// it, as every other quietness blocker does. A standing finish request is
// carried out this way (ReconsiderFinishRequest), so a turn that started since
// the request was judged is never cut short by it.
func (v *verbs) finishQuietly(ctx context.Context, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) error {
	return v.finish(ctx, ws, by, outcome, children, finishUninterrupted)
}

// finishMode is how a finish treats what stands in its way.
type finishMode int

const (
	// finishUninterrupted refuses on every blocker, a running turn among them.
	finishUninterrupted finishMode = iota
	// finishInterrupting interrupts a running turn that is all that blocks.
	finishInterrupting
	// finishForced is the user's confirmed close over unfinished work.
	finishForced
)

// finish is Finish, treating what blocks it as MODE says.
// CHILDREN is the family rule it applies (wsm.ChildrenPolicy): under
// wsm.ChildrenDeparent the workspace's open children are de-parented in the
// finish's own write (wsm.FinishDeparentingChildren).
func (v *verbs) finish(ctx context.Context, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy, mode finishMode) error {
	if !outcome.Requestable() {
		panic(fmt.Sprintf("workspace: finish of %q as %s: only a delivered or abandoned work is finished here; a landing finishes with its merge", ws, outcome))
	}
	record, log, err := v.owned(ctx, "FinishWorkspace", ws)
	if err != nil {
		return err
	}
	if err := refuseRepositoryLead(log, opFinish, record); err != nil {
		return err
	}

	// A FORCED FINISH CLEARS THE MERGES IN ITS WAY BEFORE IT TAKES THE LEASE,
	// which a running merge holds.
	if mode == finishForced {
		if err := v.clearForForcedFinish(ctx, log, record, children); err != nil {
			return err
		}
	}

	// THE FINISH OCCUPIES THE WORKSPACE FIRST (occupyForFinish): its lease is
	// the one take that decides between it and a shim relaunch, a stand-down
	// or a merge of the same workspace, each of which takes a lease of its
	// own. Judged without it, a finish and a stale-build bounce were both
	// taken on one turn end, and the bounce started a replacement shim in
	// the worktree the finish was removing (2026-12-14 22:27:28,
	// landed-record-gone-compaction). The lease is released however the
	// finish ends, and the queue is told, so a bounce held behind it is
	// judged again: against a finished workspace, which drops it. It is
	// released AS SOON AS THE RECORD IS WRITTEN, before the finish's tail
	// submits to the workspace (the merge queue's finished-without-landing
	// notice), which the lease would refuse.
	release, err := v.occupyForFinish(ctx, log, record)
	if err != nil {
		return err
	}
	defer release()

	// THE WAITING NOTICES GO WITH THE LEASE TAKEN: a prompt delivered on
	// arrival that waits for the session (a merge-queue notice reviving a
	// shim) would otherwise be delivered when the finish gives its lease
	// back, into a workspace already finished, starting a turn its kill
	// then ends (2026-12-15 22:56:49). Nothing will serve them, so they end
	// here, under the queue's delivery lock, where no drive runs beside it.
	if dropped, err := v.deps.Queue.DropArrivalWaits(ctx, ws); err != nil {
		log.Error(opFinish, "could not drop the workspace's waiting prompts for the finish; nothing was changed", dlog.Context{"dropped": dropped, "cause": err.Error()})
		return fmt.Errorf("finish %q: drop its waiting prompts: %w", ws, err)
	}

	// A RUNNING TURN IS INTERRUPTED AHEAD OF THE FINISH (owner ruling,
	// 2026-11-24), so the finish is never refused for it alone.
	switch mode {
	case finishUninterrupted:
		err = v.refuseFinish(ctx, log, record, by, children, false)
	case finishInterrupting:
		var interrupted bool
		if interrupted, err = v.interruptAheadOfFinish(ctx, log, record, by, children); err == nil {
			err = v.refuseFinish(ctx, log, record, by, children, interrupted)
		}
	case finishForced:
		// Nothing but the family rule, read by clearForForcedFinish, is left
		// to refuse; live detached work ends with the session below.
		_, err = v.interruptBeforeLeaving(ctx, log, record.ID, opFinish, "finish")
	}
	if err != nil {
		return err
	}
	// A DELIVERED FINISH REMOVES ONLY A CLEAN TREE: uncommitted or untracked
	// content is refused BEFORE the session is ended, so a refused finish
	// changes nothing. An ABANDONED finish removes the tree with whatever it
	// holds: abandoning is the intent to throw it away, and its committed work
	// survives on the branch.
	// A FORCED FINISH removes the tree with whatever it holds, the user having
	// confirmed it.
	if mode != finishForced {
		if err := v.refuseUncommitted(ctx, log, record, outcome); err != nil {
			return err
		}
	}
	tree, err := v.linkedTreeOf(ctx, log, opFinish, record,
		logsite.Msg("could not tell whether the worktree is present; nothing was changed"),
		logsite.Msg("could not resolve the repository to remove the worktree from; nothing was changed"))
	if err != nil {
		return fmt.Errorf("finish %q: %w", ws, err)
	}
	if _, err := v.endSession(ctx, log, ws, "FinishWorkspace"); err != nil {
		return fmt.Errorf("finish %q: %w", ws, err)
	}
	// THE DIRECTORY GATE IS TAKEN BEFORE THE RECORD, and given back once the
	// tree is gone (leaveTreeBehind), so no reopen of the finished workspace
	// falls between the two.
	releaseDir := v.dirGates.Lock(ws)
	if err := v.markFinished(ctx, ws, wsm.Finish{At: v.now(), By: by, Outcome: outcome}, children); err != nil {
		releaseDir()
		// A PARENT WITH OPEN CHILDREN STAYS OPEN (wsm/family.go): the refusal
		// is the answer, mapped onto has_open_children. refuseFinish read the
		// rule ahead of the write; the write's own transaction is the
		// guarantee, for a child opened in between.
		if refusedByFamily(log, opFinish, err) {
			return err
		}
		log.Error(opFinish, "could not record the finish; the session is ended, and the workspace stays open with its worktree", dlog.Context{"outcome": outcome.String(), "children": children.String(), "cause": err.Error()})
		return fmt.Errorf("finish %q: %w", ws, err)
	}
	release()
	v.recordFinished(ctx, log, record, outcome)
	v.leaveTreeBehind(ctx, log, record, outcome, mode == finishForced || outcome == wsm.OutcomeAbandoned, tree, releaseDir)
	return nil
}

// markFinished writes WS's FINISH under CHILDREN: the store's plain finish
// for wsm.ChildrenHold, and for wsm.ChildrenDeparent the finish that
// de-parents the workspace's open children in the same transaction.
func (v *verbs) markFinished(ctx context.Context, ws ids.WorkspaceID, finish wsm.Finish, children wsm.ChildrenPolicy) error {
	if children == wsm.ChildrenHold {
		return v.deps.DB.MarkFinished(ctx, ws, finish)
	}
	_, err := v.deps.DB.FinishDeparentingChildren(ctx, ws, finish)
	return err
}

// occupyForFinish takes RECORD's occupancy lease for the finish
// (wsm.HolderFinish, refusing new prompts: a finishing workspace closes, so
// a prompt that arrived under it would be orphaned), and answers the release
// that gives it back and tells the queue of the change. A lease another
// occupant holds refuses the finish as blocked, in the footer and in the
// answer, with the occupant named (leaseHeldDetail): the finish waits for
// its release, which judges a standing finish again. A take that fails
// otherwise is recorded at ERROR and fails the finish.
func (v *verbs) occupyForFinish(ctx context.Context, log dlog.Logger, record wsm.Workspace) (func(), error) {
	ws := record.ID
	lease, err := v.deps.DB.AcquireLease(ctx, ws, wsm.HolderFinish, wsm.PolicyRefuse)
	var held *wsm.LeaseHeldError
	switch {
	case err == nil:
	case errors.As(err, &held):
		blocked, err := v.blockedClose(ctx, ws, false)
		if err != nil {
			return nil, fmt.Errorf("finish %q: %w", ws, err)
		}
		if blocked == nil || blocked.LeaseHolder == "" {
			// THE LEASE IS THE ARBITER, so the refusal states it even when
			// the quiet check read the lease as gone or as a finish's own
			// (another finish of the workspace is under way).
			blocked = &footer.FinishBlocked{Reason: "lease_held", LeaseHolder: held.Holder.String(), Detail: leaseHeldDetail(held.Holder)}
		}
		return nil, v.refuseBlockedFinish(log, ws, blocked)
	default:
		log.Error(opFinish, "could not take the workspace's lease for the finish; nothing was changed", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("finish %q: take the lease: %w", ws, err)
	}
	var once sync.Once
	return func() {
		once.Do(func() { v.releaseFinishLease(ctx, log, ws, lease) })
	}, nil
}

// releaseFinishLease gives the finish's LEASE back and tells the queue of
// the change, so a bounce held behind it is judged again.
func (v *verbs) releaseFinishLease(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, lease wsm.Lease) {
	detached := context.WithoutCancel(ctx)
	if err := v.deps.DB.ReleaseLease(detached, lease.ID); err != nil {
		// THE LEASE DIES WITH THIS PROCESS (no lease outlives its owner), so
		// a release that failed leaks nothing past the daemon; until then
		// the workspace reads occupied, which this record explains.
		log.Error(opFinish, "could not release the finish's lease; the workspace reads occupied until this daemon exits", dlog.Context{"lease": string(lease.ID), "cause": err.Error()})
		return
	}
	v.deps.Queue.OnLeaseChanged(ws)
}

// recordFinished is every finish's tail once the record is written: the
// footer's finish-blocked state is retired, the finish is recorded, and the
// roster is republished.
func (v *verbs) recordFinished(ctx context.Context, log dlog.Logger, record wsm.Workspace, outcome wsm.FinishOutcome) {
	v.deps.Footer.SetFinishing(record.ID, nil)

	log.Info(opFinish, "finished the workspace", dlog.Context{"dir": record.Dir, "outcome": outcome.String()})
	v.deps.Merge.OnWorkspaceFinished(ctx, record.ID)
	v.republishRegistry(ctx, log, opFinish)
}

// leaveTreeBehind is the SLOW HALF of a finish, run in the background once the
// finish is recorded and published (owner request, 2026-12-21): TREE, when the
// workspace had one, is removed, and the workspace's log sinks are evicted.
// Removing a worktree took about 0.9s of a 1.1s finish, and nothing the user
// sees waits for it: the row is finished already.
//
// RELEASE GIVES BACK THE WORKSPACE'S DIRECTORY GATE (dirGates), which the
// finish took BEFORE it recorded itself. So a reopen asked meanwhile waits for
// the removal and then restores the tree from its branch, and never finds a
// tree that is being removed.
//
// A REMOVAL THAT FAILS, or that a daemon's exit cuts short, leaves the
// workspace finished with its tree on disk, recorded at ERROR; the workspace's
// purge removes it (removeLeftTree).
func (v *verbs) leaveTreeBehind(ctx context.Context, log dlog.Logger, record wsm.Workspace, outcome wsm.FinishOutcome, discard bool, tree *linkedTree, release func()) {
	// The request that asked for the finish is answered, and ends its context.
	ctx = context.WithoutCancel(ctx)
	v.treeRemovals.Add(1)
	inflight.Go(func() {
		defer v.treeRemovals.Done()
		defer release()
		v.removeFinishedTree(ctx, log, record, outcome, discard, tree)
		// THE SINKS ARE EVICTED LAST: this logger writes through the
		// workspace's own durable sink, which the eviction releases. A
		// failed eviction is a LEAK, so it warns.
		if err := v.deps.Log.Evict(record.Dir); err != nil {
			log.Warn(opFinish, "could not evict the workspace log sinks", dlog.Context{
				"dir": record.Dir, "cause": err.Error(),
			})
		}
	})
}

// removeFinishedTree removes TREE, a finished workspace's linked worktree,
// keeping its branch. DISCARD (an abandoned finish, or a forced one) removes
// the tree with whatever it holds; otherwise only a clean tree goes, so content
// written since the finish judged it clean is refused by git and kept.
func (v *verbs) removeFinishedTree(ctx context.Context, log dlog.Logger, record wsm.Workspace, outcome wsm.FinishOutcome, discard bool, tree *linkedTree) {
	if tree == nil {
		log.Debug(opFinish, "no worktree to remove", dlog.Context{"dir": record.Dir, "kind": string(record.Kind)})
		return
	}
	remove := v.deps.Git.RemoveCleanWorktree
	if discard {
		remove = v.deps.Git.RemoveWorktree
	}
	fields := dlog.Context{"dir": tree.dir, "branch": tree.branch, "outcome": outcome.String()}
	if err := v.removeLinkedTree(ctx, *tree, remove); err != nil {
		log.Error(opFinish, "could not remove the finished workspace's worktree; it stays on disk until the workspace is purged", dlog.WithCause(fields, err))
		return
	}
	log.Info(opFinish, "removed the worktree; its branch is kept", fields)
}

// refuseUncommitted refuses a DELIVERED finish of RECORD whose worktree holds
// uncommitted or untracked changes (`uncommitted_changes`), which the finish
// would remove; nil for any other finish, a clean tree, or no tree. It is
// asked before anything is changed.
func (v *verbs) refuseUncommitted(ctx context.Context, log dlog.Logger, record wsm.Workspace, outcome wsm.FinishOutcome) error {
	if outcome != wsm.OutcomeDelivered || record.Kind != wsm.WorkspaceKindRepository {
		return nil
	}
	present, err := dirPresent(record.Dir)
	if err != nil {
		log.Error(opFinish, "could not tell whether the worktree is present; nothing was changed", dlog.Context{"dir": record.Dir, "cause": err.Error()})
		return fmt.Errorf("finish %q: stat the worktree: %w", record.ID, err)
	}
	if !present {
		return nil
	}
	clean, err := v.deps.Git.IsClean(ctx, record.Dir)
	if err != nil {
		log.Error(opFinish, "could not tell whether the worktree is clean; nothing was changed", dlog.Context{"dir": record.Dir, "cause": err.Error()})
		return fmt.Errorf("finish %q: read the worktree's status: %w", record.ID, err)
	}
	if clean {
		return nil
	}
	return refuseWith(log, "FinishWorkspace", ArmUncommittedChanges,
		fmt.Sprintf("the worktree %s holds uncommitted or untracked changes, which a delivered finish would remove; commit them, or finish the workspace as abandoned", record.Dir),
		false, map[string]any{"dir": record.Dir, "detail": "the worktree holds uncommitted or untracked changes"})
}

// dirPresent reports whether DIR exists. An absent directory is an answer,
// never an error.
func dirPresent(dir string) (bool, error) {
	_, err := os.Stat(dir)
	switch {
	case err == nil:
		return true, nil
	case errors.Is(err, fs.ErrNotExist):
		return false, nil
	}
	return false, err
}

// refuseFinish judges EVERY RULE a finish of RECORD by BY applies
// (finishWaits), answering the refusal Finish would answer, a read that failed
// (recorded at ERROR), or nil when the finish may go ahead. OWNTURN discounts
// the turn in flight (blockedClose). The quietness blockers answer first and
// stand in the footer; the family rule answers has_open_children.
//
// IT IS THE ONE JUDGMENT Finish, FinishSelf and FinishStanding make, so a
// finish is never accepted to stand, or to happen at a turn's end, on a
// reading the finish itself would not share.
func (v *verbs) refuseFinish(ctx context.Context, log dlog.Logger, record wsm.Workspace, by wsm.FinishCause, children wsm.ChildrenPolicy, ownTurn bool) error {
	waits, err := v.finishWaits(ctx, log, record, by, children, ownTurn)
	switch {
	case err != nil:
		return err
	case waits.Blocked != nil:
		return v.refuseBlockedFinish(log, record.ID, waits.Blocked)
	case waits.Family != nil:
		refusedByFamily(log, opFinish, waits.Family)
		return waits.Family
	}
	return nil
}

// isFinishRefusal reports whether ERR, from Finish, is a refusal (the
// finish's own `blocked` arm, its `uncommitted_changes` arm, or a family rule)
// rather than a failure.
func isFinishRefusal(err error) bool {
	_, refused := AsRefusal(err)
	return refused || wsm.IsFamilyRefusal(err)
}

// refuseBlockedFinish stands BLOCKED in the footer and answers the finish's
// `blocked` refusal.
func (v *verbs) refuseBlockedFinish(log dlog.Logger, ws ids.WorkspaceID, blocked *footer.FinishBlocked) error {
	v.deps.Footer.SetFinishing(ws, blocked)
	// `blocked` IS A LANDED FinishWorkspaceError ARM, so this refusal is an
	// ordinary answer the client reads, not a warning.
	log.Info(opFinish, "refused a finish that is not quiet", dlog.Context{
		"reason": blocked.Reason, "detail": blocked.Detail,
	})
	// THE EVIDENCE RIDES THE ARM (landing 7): a caller with no footer reads
	// why, and `summary` is the SAME composed sentence the footer's activity
	// line draws -- one composer, never two.
	return &Refusal{
		Rpc:    "FinishWorkspace",
		Arm:    "blocked",
		Reason: blocked.Detail,
		Fields: messageFields(finishBlockedProto(blocked)),
	}
}

// interruptAheadOfFinish interrupts RECORD's running turn ahead of a finish
// by BY, only when that turn is all that stands in the finish's way,
// answering whether a turn was interrupted.
//
// A FINISH SOMETHING ELSE BLOCKS LEAVES THE TURN ALONE. The interrupt is there
// so the finish can go ahead (interruptBeforeLeaving); a finish that waits on
// a merge or live work cannot, so the workspace stays open and
// the turn is not left running unseen, and an interrupt would only cut it
// short. The turn so spared may be the merge's own: a close asked while a
// landing's enqueue compaction ran aborted that compaction, and the merge went
// in line on the context it was meant to leave behind (2026-12-05,
// quiet-subscription-landing-2).
func (v *verbs) interruptAheadOfFinish(ctx context.Context, log dlog.Logger, record wsm.Workspace, by wsm.FinishCause, children wsm.ChildrenPolicy) (bool, error) {
	waits, err := v.finishWaits(ctx, log, record, by, children, true)
	if err != nil {
		return false, err
	}
	if !waits.None() {
		v.spareTurn(log, record.ID, waits)
		return false, nil
	}
	return v.interruptBeforeLeaving(ctx, log, record.ID, opFinish, "finish")
}

// spareTurn records that WS's running turn, if it has one, is left running
// because the finish waits on WAITS besides it.
func (v *verbs) spareTurn(log dlog.Logger, ws ids.WorkspaceID, waits FinishWaits) {
	if running, live := v.deps.Freeness(ws); live && running.Turn != nil {
		log.Info(opFinish, "left the running turn alone: the finish waits on more than the turn, so an interrupt would only cut it short", dlog.Context{
			"turn_id": string(*running.Turn), "waits_on": waitsOn(waits)})
	}
}

// interruptBeforeLeaving interrupts WS's running turn ahead of a finish or a
// backlog (owner ruling, 2026-11-24: the workspace's page unloads and its
// shim parks, so a turn left running would run on unseen). It answers whether
// a turn was interrupted; a workspace with none is left as it is. The
// interrupt is confirmed, so live detached agents stop with the turn. OP and
// WHAT name the verb for the record.
func (v *verbs) interruptBeforeLeaving(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, op, what string) (bool, error) {
	running, live := v.deps.Freeness(ws)
	if !live || running.Turn == nil {
		return false, nil
	}
	outcome, err := v.Interrupt(ctx, ws, InterruptTarget{Turn: true}, true)
	if err != nil {
		log.Error(op, "could not interrupt the running turn ahead of the verb; nothing was changed", dlog.Context{
			"verb": what, "turn_id": string(*running.Turn), "cause": err.Error()})
		return false, fmt.Errorf("%s %q: interrupt the running turn: %w", what, ws, err)
	}
	if outcome.NothingRunning {
		// THE TURN ENDED ON ITS OWN between the freeness read and the kill.
		// It is still the verb's to step past: its terminal may not have
		// reached the freeness read yet.
		log.Info(op, "the running turn had already ended when the verb's interrupt landed", dlog.Context{"verb": what, "turn_id": string(*running.Turn)})
		return true, nil
	}
	log.Info(op, "interrupted the running turn ahead of the verb", dlog.Context{"verb": what, "turn_id": string(*running.Turn)})
	return true, nil
}

// FinishSelf is a workspace's agent finishing its own workspace as OUTCOME
// (delivered or abandoned), and it always STANDS: the asking turn is never a
// blocker, so a workspace with nothing blocking it and no turn running
// finishes now (answering false and nil). Otherwise the finish is registered
// as the workspace's standing finish request (standFinish), carried out once
// nothing blocks it: it answers true when the asking turn is all it waits on
// (finishes_when_turn_ends), and what else it waits on otherwise (stands).
func (v *verbs) FinishSelf(ctx context.Context, ws ids.WorkspaceID, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) (bool, *FinishWaits, error) {
	record, log, err := v.owned(ctx, "FinishWorkspace", ws)
	if err != nil {
		return false, nil, err
	}
	if err := refuseRepositoryLead(log, opFinish, record); err != nil {
		return false, nil, err
	}
	if err := v.refuseUncommitted(ctx, log, record, outcome); err != nil {
		return false, nil, err
	}
	waits, err := v.finishWaits(ctx, log, record, wsm.FinishByAgent, children, true)
	if err != nil {
		return false, nil, err
	}
	if waits.None() && !v.turnRunning(ws) {
		return false, nil, v.Finish(ctx, ws, wsm.FinishByAgent, outcome, children)
	}
	if err := v.standFinish(ctx, log, ws, wsm.FinishByAgent, outcome, children, waits); err != nil {
		return false, nil, err
	}
	if waits.None() {
		log.Info(opFinish, "the workspace asked to finish itself; it finishes when its asking turn ends", dlog.Context{"outcome": outcome.String()})
		return true, nil, nil
	}
	return false, &waits, nil
}

// turnRunning reports whether a turn runs in WS now.
func (v *verbs) turnRunning(ws ids.WorkspaceID) bool {
	running, live := v.deps.Freeness(ws)
	return live && running.Turn != nil
}

// BriefOwnedPullRequestsMerged is the notice a workspace gets when the last
// pull request it owns merges.
const BriefOwnedPullRequestsMerged = "workspace-pull-requests-merged"

// TellOwnedPullRequestsMerged tells WS, once, that every pull request it owns
// has merged, and that finishing it is its own to do once its work is done
// (owner ruling, 2026-11-16: a workspace is never ended for its merged pull
// requests; an end then interrupted torch-human-performance mid-work, its
// session still running turns). A workspace that owns none, owns one not yet
// merged, is already finished, is its repository's main workspace or is a
// merge workspace is told nothing. The notice is the merge's: the poller calls this once,
// at the subscription's end, when the pull request that ended it merged.
func (v *verbs) TellOwnedPullRequestsMerged(ctx context.Context, ws ids.WorkspaceID) error {
	record, log, err := v.owned(ctx, "TellOwnedPullRequestsMerged", ws)
	if err != nil {
		return err
	}
	if record.Finished {
		return nil
	}
	if record.LeadsRepository() {
		return nil
	}
	links, err := v.deps.DB.WorkspaceLinks(ctx, ws)
	if err != nil {
		log.Error(opFinish, "could not read the workspace's links; it is not told its pull requests merged", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("tell %q its pull requests merged: read the links: %w", ws, err)
	}
	if _, merged := wsm.OwnedPullRequestsMerged(links); !merged {
		log.Info(opFinish, "an owned pull request merged, and others the workspace owns have not; it is told nothing more", nil)
		return nil
	}
	var urls []string
	for _, link := range links {
		if link.Owned && link.PullRequest != nil {
			urls = append(urls, link.URL)
		}
	}
	notice, err := v.composeBrief(ctx, log, opFinish, BriefOwnedPullRequestsMerged, map[string]string{
		"pull_requests": strings.Join(urls, ", "),
	})
	if err != nil {
		return err
	}
	turn, _, err := v.queueDeferredBrief(ctx, log, opFinish, ws, notice, conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE,
		"the workspace's", "the notice that its pull requests merged")
	if err != nil {
		return err
	}
	log.Info(opFinish, "every pull request the workspace owns has merged; it is told so, and finishing it is its own", dlog.Context{"turn": string(turn)})
	return nil
}
