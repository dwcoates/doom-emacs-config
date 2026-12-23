package workspace

import (
	"context"
	"fmt"
	"sync/atomic"

	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/shimclient"
)

// A RUNNING SESSION MOVES FROM ONE SHIM TO THE NEXT (rollout, the carry). The
// vendor child runs outside both shims, so the fleet keeps everything it holds
// about the session -- its watcher, its host identity, its started state -- and
// changes only the client. An ordinary relaunch goes through Install and Resume
// instead, because there the old session ended.

// opTakeOver is this surface's operation name.
const opTakeOver = "daemon.workspace.take_over"

// CarryHeldBack answers why the workspace's running session may not move to a
// shim prelaunched now, empty when it may. A session whose next start routes to
// another account root must be started again under that root: its vendor child
// holds the old one for its whole life.
func (f *Fleet) CarryHeldBack(ctx context.Context, ws ids.WorkspaceID) (string, error) {
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return "", fmt.Errorf("workspace: judge whether %q's session may move: %w", ws, err)
	}
	session, _, err := f.deps.DB.Session(ctx, ws)
	if err != nil {
		return "", fmt.Errorf("workspace: judge whether %q's session may move: read the session record: %w", ws, err)
	}
	if next := spawnRootFor(f.deps.Accounts, record.Dir, session); next != session.ConfigDir {
		return "the session's next start routes to another account root", nil
	}
	return "", nil
}

// HoldVerbs has every verb that asks for the workspace's shim (Shim) wait until
// release is called, so none reaches a shim that is letting its session go and
// is refused by it. The relaunch holds it from the detach until the session is
// served again or known lost, and each step in between is bounded. release may
// be called more than once.
func (f *Fleet) HoldVerbs(ws ids.WorkspaceID) (release func()) {
	settled := make(chan struct{})
	f.mu.Lock()
	f.moving[ws] = settled
	f.mu.Unlock()
	return func() {
		f.mu.Lock()
		defer f.mu.Unlock()
		if f.moving[ws] != settled {
			return
		}
		delete(f.moving, ws)
		close(settled)
	}
}

// awaitVerbs waits out a hold HoldVerbs put on the workspace.
func (f *Fleet) awaitVerbs(ws ids.WorkspaceID) {
	for {
		f.mu.RLock()
		settled, held := f.moving[ws]
		f.mu.RUnlock()
		if !held {
			return
		}
		f.deps.Log.Global().Debug(opTakeOver, "a verb waits for the workspace's session to settle on its next shim", dlog.Context{"workspace": string(ws)})
		<-settled
	}
}

// LetGo tells the session's watcher its shim let the session go
// (sessionwatcher.Watcher.LetGo). The caller then hangs up on that shim.
func (f *Fleet) LetGo(ws ids.WorkspaceID) {
	if watcher, ok := f.sessionWatcher(ws); ok {
		watcher.LetGo()
	}
}

// Lost tells the session's watcher that no shim took the let-go session up, for
// REASON (sessionwatcher.Watcher.Lost).
func (f *Fleet) Lost(ws ids.WorkspaceID, reason string) {
	if watcher, ok := f.sessionWatcher(ws); ok {
		watcher.Lost(reason)
	}
}

// TakeUp has C take the running session over that DETACHED names, and makes C
// the workspace's shim in place of the one that let go. The watcher stays, with
// the turn, the live work and every wait standing on it. An error leaves the
// fleet as it was, and C is the caller's to end; rollout.ErrTakenAway says that
// a stop took the session meanwhile and C is ended.
func (f *Fleet) TakeUp(ctx context.Context, ws ids.WorkspaceID, c shimclient.Client, detached *shimv1.DetachedSession) error {
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return fmt.Errorf("workspace: take up %q's session: %w", ws, err)
	}
	log := f.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{"workspace": string(ws)})
	profile, err := f.sessionProfile(ctx, log, ws)
	if err != nil {
		return fmt.Errorf("workspace: take up %q's session: %w", ws, err)
	}
	f.mu.RLock()
	letGo := f.sessions[ws]
	f.mu.RUnlock()

	callCtx, endCall := context.WithTimeout(ctx, f.startBound)
	answer, err := c.StartSession(callCtx, &shimv1.StartSessionRequest{
		Source:        &shimv1.StartSessionRequest_Attach{Attach: &shimv1.StartSessionAttach{Detached: detached}},
		WorkspaceName: source{}.withRecord(record).WorkspaceName,
		Profile:       profile,
	})
	endCall()
	if err != nil {
		return fmt.Errorf("workspace: take up %q's session (bound %s): %w", ws, f.startBound, err)
	}
	if failure := answer.GetFailure(); failure != nil {
		return fmt.Errorf("workspace: take up %q's session: the shim refused: %s", ws, failure.GetDetail())
	}

	f.mu.Lock()
	current := f.sessions[ws]
	if letGo == nil || current != letGo {
		f.mu.Unlock()
		if err := c.Kill(ctx, shimclient.KillAttribution{
			Actor: "workspace.take_over", Reason: "the workspace's session was stopped while it moved to this shim", Force: true,
		}); err != nil {
			log.Error(opTakeOver, "the session was stopped while it moved to a new shim, and that shim could not be stopped", dlog.Context{"shim_pid": c.PID(), "cause": err.Error()})
			return fmt.Errorf("workspace: take up %q's session: stop the new shim: %w: %w", ws, rollout.ErrTakenAway, err)
		}
		log.Info(opTakeOver, "the session was stopped while it moved to a new shim; that shim is stopped too", dlog.Context{"shim_pid": c.PID()})
		return fmt.Errorf("workspace: take up %q's session: %w", ws, rollout.ErrTakenAway)
	}
	f.noteReapLocked(ws, letGo.client)
	f.sessions[ws] = &live{client: c, watcher: letGo.watcher, configDir: letGo.configDir, hostSessionID: letGo.hostSessionID, sessionStarted: true}
	if watched := f.watching[ws]; watched != nil {
		watched.Store(&c)
	}
	f.movedLocked()
	f.mu.Unlock()
	f.logTransition(ws, "shim_pid", letGo.client.PID(), c.PID(), dlog.Context{"cause": "the running session moved to a new shim"})

	if letGo.watcher != nil {
		// ONLY A STOP CLOSES THE WATCHER, and it owns the workspace's end.
		if err := letGo.watcher.TakeUp(c); err != nil {
			log.Info(opTakeOver, "the session's watcher closed as the session moved; the stop that closed it ends the session", dlog.Context{"shim_pid": c.PID(), "cause": err.Error()})
		}
	}
	f.publishHost(ws)
	log.Info(opTakeOver, "the running session is served by the new shim", dlog.Context{
		"shim_pid": c.PID(), "shim_pid_before": letGo.client.PID(), "vendor_session_id": answer.GetSuccess().GetSession().GetVendorSessionId(),
	})
	return nil
}

// watchedShim is the shim a workspace's watcher watches now, which its sinks
// name a departure or a session statement by. TakeUp moves it with the watcher.
type watchedShim = atomic.Pointer[shimclient.Client]
