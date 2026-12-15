package workspace

import (
	"context"
	"errors"
	"fmt"
	"sort"
	"sync"
	"time"

	"agentrepl/logging/logsite"

	"agent-repld/internal/ctxend"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

const opPurge = "daemon.workspace.purge"

// PurgeAge is how long a finished workspace stands before the daemon purges it
// (owner ruling, 2026-12-14: three days; finished workspaces must not pile up
// on disk). It is a schedule, not a bound on any operation.
const PurgeAge = 3 * 24 * time.Hour

// purgeDueAt answers when RECORD is due to be purged, and whether it ever is:
// only a finished workspace that is not its repository's lead is. A finish
// whose instant was never recorded, and a purge that stopped part way, are
// due at once.
func purgeDueAt(record wsm.Workspace) (time.Time, bool) {
	if !record.Finished || record.LeadsRepository() {
		return time.Time{}, false
	}
	if record.PurgeOwedAt != nil || record.Finish == nil {
		return time.Time{}, true
	}
	return record.Finish.At.Add(PurgeAge), true
}

// purge deletes everything a finished workspace RECORD still holds except its
// branch: its session (when one is still held), a worktree still on disk, a
// zettel chat thread's graph and directory, every vendor transcript filed
// under its directory, and its registry record. It is the daemon's own act,
// three days after the finish (Purger), and the last step of an undone
// creation (UndoCreation).
//
// THE PURGE IS OWED BEFORE ANYTHING IS DELETED (wsm.DB.OwePurge), so one that
// stops part way is finished by the next boot (FinishOwedPurges) or the next
// pass, and its missing worktree is never restored meanwhile.
//
// A WORKSPACE OTHERS STILL NAME AS THEIR PARENT IS NOT PURGED: the registry's
// parent link is ON DELETE SET NULL, so the purge would flatten their lineage.
// It answers errHasChildren, and the purge waits for the children's own.
func (v *verbs) purge(ctx context.Context, log dlog.Logger, record wsm.Workspace) error {
	ws := record.ID
	if !record.Finished {
		panic(fmt.Sprintf("workspace: purge of %q, which is open; only a finished workspace is purged", ws))
	}
	children, err := v.childrenOf(ctx, ws)
	if err != nil {
		log.Error(opPurge, "could not read the workspaces for the child check; nothing was purged", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("purge %q: %w", ws, err)
	}
	if len(children) > 0 {
		return errHasChildren
	}
	// NO START RUNS ACROSS THE PURGE (startfence.go): no start begins from
	// here, the one under way is ended, and the purge goes on once it has
	// returned, so whatever it spawned is held, and ended below. Once the row
	// is gone no verb can name this workspace's shim again.
	release, err := v.deps.Sessions.FenceStarts(ctx, ws)
	if err != nil {
		log.Error(opPurge, "the workspace's start under way did not end; nothing was purged", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("purge %q: %w", ws, err)
	}
	defer release()
	if err := v.deps.DB.OwePurge(ctx, ws, v.now()); err != nil {
		// A WORKSPACE REOPENED since the pass read it is no longer finished:
		// an answer, never a failure, and nothing is purged.
		if errors.Is(err, wsm.ErrNotFinished) {
			log.Info(opPurge, "the workspace was reopened before its purge; nothing was purged", nil)
			return errReopened
		}
		log.Error(opPurge, "could not record the purge as owed; nothing was deleted", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("purge %q: record it owed: %w", ws, err)
	}
	if v.deps.Sessions.Held(ws) {
		if _, err := v.endSession(ctx, log, ws, "purge"); err != nil {
			return fmt.Errorf("purge %q: %w", ws, err)
		}
	}
	switch record.Kind {
	case wsm.WorkspaceKindRepository:
		if err := v.removeLeftTree(ctx, log, record); err != nil {
			return err
		}
	case wsm.WorkspaceKindThread:
		if err := v.destroyThread(ctx, log, opPurge, record); err != nil {
			return err
		}
	default:
		panic(fmt.Sprintf("workspace: purge of %q, whose kind %q this build does not know", ws, record.Kind))
	}
	if err := v.deps.Accounts.DeleteProject(ctx, record.Dir); err != nil {
		return fmt.Errorf("purge %q: delete its transcripts: %w", ws, err)
	}
	report, err := v.deps.DB.Forget(ctx, ws)
	if err != nil {
		log.Error(opPurge, "could not forget the workspace's record; its transcripts are deleted, and the purge stays owed", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("purge %q: forget: %w", ws, err)
	}
	log.Info(opPurge, "purged the finished workspace; its branch is kept", dlog.Context{
		"dir": record.Dir, "branch": record.Branch, "repository_forgotten": report.RepositoryDir,
	})
	v.republishRegistry(ctx, log, opPurge)
	return nil
}

// childrenOf answers the workspaces that name ws as the parent they were
// spawned from. It reads the registry rather than the branch lineage, because
// the nesting is a recorded fact and not one derived from git.
func (v *verbs) childrenOf(ctx context.Context, ws ids.WorkspaceID) ([]ids.WorkspaceID, error) {
	workspaces, err := v.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		return nil, fmt.Errorf("list the workspaces: %w", err)
	}
	var out []ids.WorkspaceID
	for _, candidate := range workspaces {
		if candidate.Parent != nil && *candidate.Parent == ws {
			out = append(out, candidate.ID)
		}
	}
	return out, nil
}

// errReopened is purge's answer for a workspace reopened since the pass read
// it: an expected race, never a failure.
var errReopened = errors.New("workspace: reopened before its purge")

// errHasChildren is purge's answer for a workspace other workspaces still
// name as their parent: an expected wait, never a failure.
var errHasChildren = errors.New("workspace: other workspaces still name it as their parent")

// removeLeftTree removes the worktree a finished repository workspace RECORD
// still has on disk: one finished before finishing removed worktrees, or one
// whose purge stopped part way. A tree already gone is nothing to remove. The
// removal is forced: the workspace is finished, so whatever its tree still
// holds was left behind with it.
func (v *verbs) removeLeftTree(ctx context.Context, log dlog.Logger, record wsm.Workspace) error {
	present, err := dirPresent(record.Dir)
	if err != nil {
		log.Error(opPurge, "could not tell whether the worktree is present; nothing more was purged", dlog.Context{"dir": record.Dir, "cause": err.Error()})
		return fmt.Errorf("purge %q: stat the worktree: %w", record.ID, err)
	}
	if !present {
		return nil
	}
	repo, err := v.repoDirOf(ctx, record)
	if err != nil {
		log.Error(opPurge, "could not resolve the repository to remove the worktree from; nothing more was purged", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("purge %q: %w", record.ID, err)
	}
	if err := v.deps.Git.RemoveWorktree(ctx, repo, record.Dir); err != nil {
		log.Error(opPurge, "could not remove the worktree left behind; nothing more was purged", dlog.Context{"repo": repo, "dir": record.Dir, "cause": err.Error()})
		return fmt.Errorf("purge %q: remove the worktree: %w", record.ID, err)
	}
	log.Info(opPurge, "removed the worktree the finished workspace had left on disk", dlog.Context{"dir": record.Dir})
	return nil
}

// PurgePass is what one pass of PurgeDue did and what it leaves.
type PurgePass struct {
	// Purged are the workspaces purged, in the order they were.
	Purged []ids.WorkspaceID
	// Next is when the next finished workspace this pass left is due, zero
	// when none is.
	Next time.Time
}

// PurgeDue purges every finished workspace that is due at NOW (purgeDueAt),
// oldest first, so a child finished before its parent is purged ahead of it.
// SKIP holds the workspaces a pass is not to try (the Purger's record of the
// purges that failed); a workspace waiting on its children is not tried again
// in this pass. Neither is counted toward Next, so a wait or a failure never
// makes the Purger spin. A failed purge is recorded at ERROR by purge and
// answered beside the others; the pass goes on.
func (v *verbs) PurgeDue(ctx context.Context, now time.Time, skip func(ids.WorkspaceID) bool) (PurgePass, []PurgeFailure, error) {
	log := v.deps.Log.Global()
	all, err := v.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		ctxend.Log(err, log, dlog.LevelInfo, opPurge,
			logsite.Msg("the pass that purges the finished workspaces ended with its call before it read them; the next pass reads them"),
			logsite.Msg("could not list the workspaces to purge the finished ones"),
			dlog.Context{"cause": err.Error()})
		return PurgePass{}, nil, fmt.Errorf("purge the finished workspaces: list the workspaces: %w", err)
	}
	type due struct {
		record wsm.Workspace
		at     time.Time
	}
	var ready []due
	var pass PurgePass
	for _, record := range all {
		at, purgeable := purgeDueAt(record)
		if !purgeable || skip(record.ID) {
			continue
		}
		if at.After(now) {
			if pass.Next.IsZero() || at.Before(pass.Next) {
				pass.Next = at
			}
			continue
		}
		ready = append(ready, due{record: record, at: at})
	}
	sort.SliceStable(ready, func(i, j int) bool { return ready[i].at.Before(ready[j].at) })
	var failures []PurgeFailure
	for _, d := range ready {
		wsLog := v.deps.Log.WorkspaceOrCentral(d.record.Dir).With(dlog.Context{dlog.KeyWorkspaceID: string(d.record.ID)})
		err := v.purge(ctx, wsLog, d.record)
		switch {
		case err == nil:
			pass.Purged = append(pass.Purged, d.record.ID)
		case errors.Is(err, errReopened):
		case errors.Is(err, errHasChildren):
			wsLog.Debug(opPurge, "the finished workspace is due, and waits for the workspaces that name it as their parent to be purged first", nil)
		default:
			failures = append(failures, PurgeFailure{Workspace: d.record.ID, Err: err})
		}
	}
	return pass, failures, nil
}

// PurgeFailure is one purge a pass could not finish.
type PurgeFailure struct {
	Workspace ids.WorkspaceID
	Err       error
}

// FinishOwedPurges finishes every purge that stopped part way (wsm
// Workspace.PurgeOwedAt): the boot runs it before it reads the registry, so a
// purge that failed after setting the tree aside is finished on its own. A
// purge that fails again is recorded at ERROR and stays owed for the next
// boot; only a registry that cannot be read is returned.
func (v *verbs) FinishOwedPurges(ctx context.Context) error {
	log := v.deps.Log.Global()
	workspaces, err := v.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		log.Error(opPurge, "could not list the workspaces to finish the owed purges", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("finish the owed purges: list the workspaces: %w", err)
	}
	for _, record := range workspaces {
		if record.PurgeOwedAt == nil {
			continue
		}
		wsLog := v.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{
			dlog.KeyWorkspaceID: string(record.ID), "purge_owed_at": record.PurgeOwedAt.UTC(),
		})
		if err := v.purge(ctx, wsLog, record); err != nil {
			wsLog.Error(opPurge, "an owed purge could not be finished; it stays owed for the next boot", dlog.Context{
				"dir": record.Dir, "branch": record.Branch, "cause": err.Error(),
			})
			continue
		}
		wsLog.Info(opPurge, "finished a purge that had stopped part way", dlog.Context{"dir": record.Dir, "branch": record.Branch})
	}
	return nil
}

// UndoCreation takes back a workspace the daemon created and must not keep (a
// production dispatch refused after its child was made): it is finished as
// abandoned by the daemon, its worktree AND BRANCH are destroyed, since
// nothing of its work ever existed apart from the creation, and it is purged
// at once.
func (v *verbs) UndoCreation(ctx context.Context, ws ids.WorkspaceID) error {
	record, log, err := v.owned(ctx, "UndoCreation", ws)
	if err != nil {
		return err
	}
	return v.undoCreation(ctx, log, record)
}

// undoCreation is UndoCreation's body, for a caller that holds RECORD.
func (v *verbs) undoCreation(ctx context.Context, log dlog.Logger, record wsm.Workspace) error {
	ws := record.ID
	if _, err := v.endSession(ctx, log, ws, "UndoCreation"); err != nil {
		return fmt.Errorf("undo the creation of %q: %w", ws, err)
	}
	if err := v.deps.DB.MarkFinished(ctx, ws, wsm.Finish{At: v.now(), By: wsm.FinishByDaemon, Outcome: wsm.OutcomeAbandoned}); err != nil {
		log.Error(opPurge, "could not record the undone creation finished; nothing was destroyed", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("undo the creation of %q: %w", ws, err)
	}
	if err := v.destroyStorage(ctx, log, opPurge, record); err != nil {
		return fmt.Errorf("undo the creation of %q: %w", ws, err)
	}
	record.Finished = true
	return v.purge(ctx, log, record)
}

// Purger purges each finished workspace once it is due (PurgeAge after its
// finish). NOTHING POLLS: it sleeps until the next finished workspace is due,
// and a finish (wsedges) wakes it to take the new one into account. A purge
// that failed is recorded at ERROR once and not tried again until the next
// daemon, so a failure never repeats on every pass.
//
// IT PURGES ONLY ONCE THE STATE HANDLE WRITES. A handover's successor runs
// its background loops from the moment it serves in joining mode, while its
// state handle is still read-only (wsm.DB.Promoted), and a purge begins by
// writing the owed mark (OwePurge). On 2026-12-14 the first pass ran in that
// window: every mark was refused (`wsm: handle is read-only`), and three due
// purges were recorded as failures for the daemon's life. The first pass
// waits on the promotion latch, so no purge is ever asked of a read-only
// handle.
//
// It implements wsedges.Observer; only Finished wakes it.
type Purger struct {
	pass     func(ctx context.Context, now time.Time, skip func(ids.WorkspaceID) bool) (PurgePass, []PurgeFailure, error)
	promoted <-chan struct{}
	now      func() time.Time
	log      dlog.Logger
	wake     chan struct{}

	mu     sync.Mutex
	failed map[ids.WorkspaceID]bool
}

// NewPurger builds the purger over PASS, the verbs' PurgeDue, read against
// NOW. PROMOTED is the state handle's promotion latch (wsm.DB.Promoted):
// closed from the start for a handle that writes, and by the handover's
// promotion for a joining successor's; no pass runs before it closes.
func NewPurger(pass func(ctx context.Context, now time.Time, skip func(ids.WorkspaceID) bool) (PurgePass, []PurgeFailure, error), promoted <-chan struct{}, now func() time.Time, log dlog.Logger) *Purger {
	return &Purger{pass: pass, promoted: promoted, now: now, log: log, wake: make(chan struct{}, 1), failed: map[ids.WorkspaceID]bool{}}
}

// Wake has the purger read the registry again at once.
func (p *Purger) Wake() {
	select {
	case p.wake <- struct{}{}:
	default:
	}
}

// skip reports whether WS's purge failed earlier in this daemon's life.
func (p *Purger) skip(ws ids.WorkspaceID) bool {
	p.mu.Lock()
	defer p.mu.Unlock()
	return p.failed[ws]
}

// Run purges what is due, then sleeps until the next finished workspace is
// due or a finish wakes it, until ctx ends. Nothing is purged before the
// state handle writes: the first pass waits on the promotion latch.
func (p *Purger) Run(ctx context.Context) {
	select {
	case <-p.promoted:
	default:
		p.log.Info(opPurge, "the purger waits for this daemon's state handle to write; a joining successor purges nothing", nil)
		select {
		case <-ctx.Done():
			return
		case <-p.promoted:
		}
	}
	for {
		next := p.once(ctx)
		var timer <-chan time.Time
		if !next.IsZero() {
			t := time.NewTimer(next.Sub(p.now()))
			defer t.Stop()
			timer = t.C
		}
		select {
		case <-ctx.Done():
			return
		case <-p.wake:
		case <-timer:
		}
	}
}

// once runs one pass, recording every failure once, and answers when the next
// finished workspace is due (zero when none is).
func (p *Purger) once(ctx context.Context) time.Time {
	pass, failures, err := p.pass(ctx, p.now(), p.skip)
	if ctx.Err() != nil {
		// THE DAEMON IS STOPPING: what the pass left owed or due is the next
		// daemon's, and a cut-short purge is no failure to record.
		return time.Time{}
	}
	if err != nil {
		// The pass recorded its own failure; the next finish wakes it again.
		return time.Time{}
	}
	p.mu.Lock()
	for _, f := range failures {
		p.failed[f.Workspace] = true
	}
	p.mu.Unlock()
	for _, f := range failures {
		p.log.Error(opPurge, "a finished workspace could not be purged; it is not tried again until the next daemon", dlog.WithCause(dlog.Context{"workspace": string(f.Workspace)}, f.Err))
	}
	if len(pass.Purged) > 0 {
		p.log.Info(opPurge, "purged the finished workspaces that were due", dlog.Context{"purged": len(pass.Purged)})
	}
	return pass.Next
}

// Finished implements wsedges.Observer: a new finish may be due sooner than
// anything the purger sleeps toward, so it reads the registry again.
func (p *Purger) Finished(wsm.Workspace, wsm.FinishOutcome) { p.Wake() }

// TurnStarted implements wsedges.Observer.
func (p *Purger) TurnStarted(ids.WorkspaceID) {}

// TurnEnded implements wsedges.Observer.
func (p *Purger) TurnEnded(ids.WorkspaceID) {}

// TurnEndedUnobserved implements wsedges.Observer.
func (p *Purger) TurnEndedUnobserved(ids.WorkspaceID) {}

// NeedsInput implements wsedges.Observer.
func (p *Purger) NeedsInput(ids.WorkspaceID) {}

// Landed implements wsedges.Observer.
func (p *Purger) Landed(ids.WorkspaceID) {}

// PullRequestOwned implements wsedges.Observer.
func (p *Purger) PullRequestOwned(ids.WorkspaceID, wsm.PullRequestKey) {}

// Evicted implements wsedges.Observer.
func (p *Purger) Evicted(ids.WorkspaceID, string) {}

// ColdGated implements wsedges.Observer.
func (p *Purger) ColdGated(ids.WorkspaceID) {}

// Retargeted implements wsedges.Observer.
func (p *Purger) Retargeted(wsm.ParentChange) {}
