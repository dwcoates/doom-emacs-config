package workspace

import (
	"context"
	"errors"
	"fmt"
	"os"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// Teardown is the SLOW HALF of a kill: the session's death. It runs after the
// fast half (BeginKill) has refused nothing, so a caller can answer its client
// between the two and run this detached.
type Teardown func(ctx context.Context) error

// Kill is the big red button for a SESSION: FORCED session death. It never
// blocks on what is running, and it ENDS ONLY THE SESSION (owner ruling,
// 2026-12-14: finishing is the only way a workspace ends): the workspace stays
// open, and its worktree, branch and every durable record survive. The
// terminal it writes is REHYDRATABLE, so the next prompt resumes the
// conversation.
//
// The order matters: the session is asked to die forcefully FIRST, so the shim
// writes its own terminals, and only then is the process stopped. Everything
// still without a terminal is closed in ONE transaction.
func (v *verbs) Kill(ctx context.Context, ws ids.WorkspaceID) error {
	teardown, err := v.BeginKill(ctx, ws)
	if err != nil {
		return err
	}
	return teardown(ctx)
}

// BeginKill is Kill's fast half. It answers every refusal a kill can have (the
// workspace is not this daemon's to kill); the Teardown it answers kills the
// session and republishes the roster.
func (v *verbs) BeginKill(ctx context.Context, ws ids.WorkspaceID) (Teardown, error) {
	_, log, err := v.owned(ctx, "KillWorkspace", ws)
	if err != nil {
		return nil, err
	}
	return func(ctx context.Context) error {
		report, err := v.endSession(ctx, log, ws, "KillWorkspace")
		if err != nil {
			return fmt.Errorf("kill %q: %w", ws, err)
		}
		// The session is gone, and with it, often, the request that asked for
		// the kill: the roster is republished whatever became of that request
		// (endSession).
		ctx = context.WithoutCancel(ctx)
		log.Info(opKill, "killed the workspace's session; the workspace stays open", dlog.Context{"orphans_closed": len(report.Turns)})
		v.republishRegistry(ctx, log, opKill)
		return nil
	}, nil
}

// endSession ends WS's session at once, its turn cut: the shim's session is
// killed, the process stopped, the cut turns closed and the session's
// terminal recorded, naming DETAIL (the verb that ended it). It finishes
// nothing: a kill leaves the workspace open, and a finish records itself after
// it.
func (v *verbs) endSession(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, detail string) (wsm.OrphanReport, error) {
	killUnanswered := logsite.Msg("the forced KillSession did not answer")
	if shim, live := v.deps.Shim(ws); live {
		// THE LATCH IS ARMED BEFORE THE ASK, and therefore before the
		// unconditional process stop the ask's failure leads to: the stop is a
		// teardown this daemon ordered, and every side that later sees the
		// departure has to read it as one. See Shim.StandDown.
		ordered := shim.StandDown()
		if err := shim.KillSession(ctx, true); err != nil {
			// A shim that will not answer is not a reason to leave the
			// workspace alive: the process stop below is unconditional, and the
			// refusal is evidence. It is INFO when this daemon ordered the
			// stand-down -- the escalation is the mechanism working -- and WARN
			// only for a kill outside one, which is a DETACHED client, whose
			// process belongs to the successor daemon.
			evidence := dlog.Context{"cause": err.Error()}
			if ordered {
				log.Log(dlog.LevelInfo, opKill, killUnanswered, evidence)
			} else {
				log.Log(dlog.LevelWarn, opKill, killUnanswered, evidence)
			}
		} else {
			log.Debug(opKill, "the session was killed forcefully", nil)
		}
	} else {
		log.Debug(opKill, "no live session to kill", nil)
	}

	if err := v.deps.Sessions.Stop(shimlife.WithStandDown(ctx, shimlife.StandDownKill), ws, true); err != nil {
		log.Error(opKill, "could not stop the shim process", dlog.Context{"cause": err.Error()})
		return wsm.OrphanReport{}, fmt.Errorf("kill %q: stop the shim: %w", ws, err)
	}

	// THE BOOKKEEPING OUTLIVES ITS CALLER: a kill is often asked by the very
	// session it just ended (a deploy check's stand-by or stop, a decision
	// that ends its chain), and ending that session cancels the request's
	// context. On the request's context the orphaned turns were never
	// closed (2026-11-16, four times: "wsm: begin transaction: context
	// canceled"), so the steps after the stop run on one the session's end
	// cannot cancel. The store bounds each of them itself.
	ctx = context.WithoutCancel(ctx)
	at := v.now()
	report, err := v.deps.Queue.CloseOrphans(ctx, ws, at, wsm.LeaveCut)
	if err != nil {
		log.Error(opKill, "could not close the orphaned turns", dlog.Context{"cause": err.Error()})
		return wsm.OrphanReport{}, fmt.Errorf("kill %q: close orphans: %w", ws, err)
	}
	if err := v.deps.DB.SetSessionTerminal(ctx, ws, wsm.SessionTerminal{
		Kind:   "killed",
		Detail: detail,
		At:     at,
	}); err != nil {
		// A registered workspace may have no session: a freshly-opened one
		// whose bring-up never ran has no session row, so there is no terminal
		// to record. Killing it must not require one -- that specific absence
		// is benign, and the rest of the teardown below still runs so the
		// workspace is actually gone. Every OTHER terminal-recording failure --
		// a real error for a session that DOES exist -- still fails the kill.
		if errors.Is(err, wsm.ErrNotFound) {
			log.Debug(opKill, "no session to record a terminal for", dlog.Context{"cause": err.Error()})
		} else {
			log.Error(opKill, "could not record the session terminal", dlog.Context{"cause": err.Error()})
			return wsm.OrphanReport{}, fmt.Errorf("kill %q: record the terminal: %w", ws, err)
		}
	}
	return report, nil
}

// destroyStorage destroys what a workspace keeps, as its kind keeps it: a git
// workspace's worktree AND BRANCH, a learn chat thread's graph and directory.
// It is never a way a workspace ends: it serves the undo of a creation
// (UndoCreation) and an intake workspace's retirement, each after the
// workspace is finished. A failure is recorded at ERROR under OP and returned,
// and the record is kept, so a retry picks up where this one stopped.
func (v *verbs) destroyStorage(ctx context.Context, log dlog.Logger, op string, record wsm.Workspace) error {
	switch record.Kind {
	case wsm.WorkspaceKindRepository:
		repo, err := v.repoDirOf(ctx, record)
		if err != nil {
			log.Error(op, "could not resolve the repository to destroy the worktree from", dlog.Context{"cause": err.Error()})
			return fmt.Errorf("destroy %q: %w", record.ID, err)
		}
		if err := v.deps.Git.Nuke(ctx, repo, record.Dir, record.Branch); err != nil {
			log.Error(op, "could not destroy the worktree and branch", dlog.Context{
				"repo": repo, "dir": record.Dir, "branch": record.Branch, "cause": err.Error(),
			})
			return fmt.Errorf("destroy %q: %w", record.ID, err)
		}
		return nil
	case wsm.WorkspaceKindThread:
		return v.destroyThread(ctx, log, op, record)
	default:
		panic(fmt.Sprintf("workspace: destroy of %q, whose kind %q this build does not know", record.ID, record.Kind))
	}
}

// destroyThread deletes a learn chat thread's graph and directory. THE GRAPH
// GOES FIRST: it is the thread's only copy of its conversation's shape, and a
// directory without its graph is the state a retry can finish from, never the
// reverse.
func (v *verbs) destroyThread(ctx context.Context, log dlog.Logger, op string, record wsm.Workspace) error {
	if err := v.deps.Threads.Delete(ctx, record.ID); err != nil {
		log.Error(op, "could not delete the thread's graph", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("destroy the thread %q: delete its graph: %w", record.ID, err)
	}
	if err := os.RemoveAll(record.Dir); err != nil {
		log.Error(op, "could not delete the thread's directory", dlog.Context{"dir": record.Dir, "cause": err.Error()})
		return fmt.Errorf("destroy the thread %q: delete %s: %w", record.ID, record.Dir, err)
	}
	return nil
}

// repoDirOf answers the repository directory a workspace belongs to, from the
// registry rather than from the worktree's own path.
func (v *verbs) repoDirOf(ctx context.Context, record wsm.Workspace) (string, error) {
	repositories, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		return "", fmt.Errorf("list the repositories: %w", err)
	}
	if repo, found := wsm.RepositoryWithID(repositories, record.Repo); found {
		return repo.Dir, nil
	}
	return "", fmt.Errorf("repository %q is not registered", record.Repo)
}
