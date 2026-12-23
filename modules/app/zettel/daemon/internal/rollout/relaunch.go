package rollout

import (
	"context"
	"errors"
	"fmt"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/hotreload"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// FaultRelaunchFailed is the fault kind a relaunch that could not resume
// records. Its remediation is as-it-comes-up, per the ruling.
//
// It is health.KindResumeFailed itself, not a second spelling of it. A relaunch
// whose resume failed IS a resume that failed, and the surfaces render it
// through `SessionFault.resume_failed'; a private spelling reached no arm at
// all and put a HostFault with an unset oneof on the wire.
const FaultRelaunchFailed = health.KindResumeFailed

// BounceShim implements Controller: the ONE shim bounce, for every reason —
// a stale build, the operator's restart verb, a shim log at its hard ceiling.
//
// WHEN IS THE BOUNCE REGISTRY'S DECISION, never this package's: the prompt
// queue owns dispatch, so it decides "free" and "bounce now" as one step and
// drains the workspace while the engine below runs. What this package owns is
// the engine itself (shimBounce).
func (c *controller) BounceShim(ctx context.Context, ws ids.WorkspaceID, reason RelaunchReason, force bool, endWork func(context.Context), done func(error)) (bounce.Decision, error) {
	fields := dlog.Context{"workspace": string(ws), "reason": string(reason), "force": force}
	decision, err := c.deps.Bounces.RequestBounce(ctx, ws, c.timeShimBounce(ws, reason, bounce.Request{
		Reason:       string(reason),
		Force:        force,
		Run:          c.shimBounce(reason, force, endWork),
		ReplacesShim: true,
		// The registry holds it behind a merge's lease (bounce.Request); the
		// run's own lease check below stays for a lease taken while it ran.
		WaitsBehindMerge: reason.waitsBehindAMerge() && !force,
		CarriesWork:      reason.carriesWork() && !force,
		Done: func(err error) {
			switch bounce.OutcomeOf(err) {
			case bounce.OutcomeUnregistered:
				// AN OUTCOME, NOT A FAILURE: the shim this bounce would have
				// replaced departed, and nothing is left to replace -- this
				// daemon ended the session itself, or the workspace is closed,
				// or a newer shim already runs the installed build.
				c.log.Info(opBounce, "the shim bounce was unregistered: the shim it would replace is gone and nothing is left to replace", fields)
			case bounce.OutcomeHandedAcross:
				// AN OUTCOME, NOT A FAILURE: a dispatch-quiet move carried the
				// replacement to the daemon the workspace moved to, which runs
				// it after its adoption. MEASURED, deploy 2026-09-29T17:15:28:
				// recorded here at ERROR for every busy workspace a deploy
				// handed over.
				c.log.Info(opBounce, "the shim bounce was handed across: the daemon the workspace moved to runs the replacement after its adoption", fields)
			case bounce.OutcomeExited:
				// AN OUTCOME, NOT A FAILURE: the daemon exited while the bounce
				// ran, and it stopped where it stood so the exit's join is not
				// held. The next daemon's adoption judges the shim again.
				c.log.Info(opBounce, "the shim bounce ended with this daemon's exit; the next daemon judges the shim again", dlog.WithCause(fields, err))
			case bounce.OutcomeDeferred:
				// THE REGISTRY KEEPS A DEFERRED BOUNCE'S Done FOR THE RERUN and
				// tells it only that rerun's outcome, so this is the registry
				// breaking its own contract: said loudly, never taken as an end.
				c.log.Error(opBounce, "the bounce registry told a deferral to the shim bounce's completion; it owes only the rerun's outcome", dlog.WithCause(fields, err))
			case bounce.OutcomeFailed:
				c.log.Error(opBounce, "the shim bounce failed; the workspace is served as it was", dlog.WithCause(fields, err))
			case bounce.OutcomeFinished:
				c.log.Info(opBounce, "the shim bounce finished; the workspace runs the installed build", fields)
			}
			if done != nil {
				done(err)
			}
		},
	}))
	if err != nil {
		c.log.Error(opBounce, "the bounce registry refused the shim bounce", dlog.WithCause(fields, err))
		return bounce.Decision{}, fmt.Errorf("rollout: bounce the shim of %q: %w", ws, err)
	}
	switch {
	case decision.Now && decision.Forced:
		c.log.Info(opBounce, "bouncing the shim now over its work in flight (forced)", dlog.Merge(fields, dlog.Context{
			"turn_in_flight": decision.TurnInFlight, "detached_work": decision.DetachedWork,
		}))
	case decision.Now && (decision.TurnInFlight || decision.DetachedWork > 0):
		c.log.Info(opBounce, "bouncing the shim now; the fresh shim takes over the work in flight", dlog.Merge(fields, dlog.Context{
			"turn_in_flight": decision.TurnInFlight, "detached_work": decision.DetachedWork,
		}))
	case decision.Now:
		c.log.Info(opBounce, "bouncing the shim now; nothing was in flight", fields)
	default:
		c.log.Info(opBounce, "registered the shim bounce behind the workspace's work in flight", dlog.Merge(fields, dlog.Context{
			"turn_in_flight": decision.TurnInFlight, "detached_work": decision.DetachedWork,
			"already_registered": decision.AlreadyPending,
		}))
	}
	return decision, nil
}

// shimBounce is the bounce engine, run by the registry once it has DRAINED the
// workspace. Every step is load-bearing:
//
//  1. PRELAUNCH the new shim, INERT BY CONSTRUCTION — no session started, so no
//     vendor process, no store writes, no keep-alives. A prelaunch that fails
//     leaves the old shim untouched and serving.
//  2. TAKE THE RESTART-PENDING HOLD, which is what the tray and the composer's
//     `restarting` arm draw.
//  3. STAND THE OLD SHIM DOWN — gracefully, or FORCED (which ends its turn and
//     every detached item in its vendor child) — force-killing only when a
//     stand-down the shim ACCEPTED (or a forced one) outlives the window, and
//     saying so loudly. AN UNFORCED REPLACEMENT NEVER ENDS LIVE WORK. A shim
//     that refuses the graceful stand-down as `live` has its session, turn and
//     detached work included, taken over by the prelaunched shim when the
//     reason allows it (carrywork.go), and the bounce is done. One whose work
//     cannot be taken over, or that never answers and does not leave, keeps
//     serving untouched; the prelaunch is retired, the hold released, and the
//     run answers bounce.ErrDeferred, on which the registry re-registers the
//     bounce behind that work.
//  4. THE REAP IS THE GATE: the old process is confirmed GONE before anything
//     else, which is the guarantee that at most one vendor binary ever touches
//     the session's transcript.
//  5. GREEDY REATTACH: StartSession(resume) at once, the cold gate only on a
//     genuinely lapsed TTL.
//  6. RELEASE THE HOLD. The registry's finish then delivers what was queued.
//
// It deliberately does NOT use Hibernate: hibernation is the IDLE SWEEP's
// directive and compacts the transcript, which is exactly wrong for a bounce
// that means to resume the same context moments later.
func (c *controller) shimBounce(reason RelaunchReason, force bool, endWork func(context.Context)) bounce.Func {
	return func(ctx context.Context, ws ids.WorkspaceID) error {
		fields := dlog.Context{"workspace": string(ws), "reason": string(reason), "force": force}

		old, hasOld := c.deps.Shims.Client(ws)
		// A MERGE IN FLIGHT DEFERS AN UNFORCED STALE-BUILD BOUNCE. The merge
		// holds the workspace's lease for its whole run and drives the
		// session between its turns, so the bounce cannot take its hold;
		// before this it failed at ERROR and was never retried (2026-10-12
		// 21:43, keyboard-scroll-prompt-nav stayed on the old build). The run
		// gives the bounce back unperformed, before any prelaunch, and the
		// registry reruns it when the merge releases the lease
		// (promptqueue OnLeaseChanged).
		if reason.waitsBehindAMerge() && !force {
			if held, merging, err := c.deps.DB.Lease(ctx, ws); err != nil {
				c.log.Error(opRelaunch, "could not read the workspace's lease before the unforced bounce", dlog.WithCause(fields, err))
				return fmt.Errorf("rollout: relaunch %q: read the lease: %w", ws, err)
			} else if merging && held.Holder == wsm.HolderMerge {
				c.log.Info(opRelaunch, "a merge holds the workspace; the unforced bounce waits for the merge to release it", dlog.Merge(fields, dlog.Context{"lease": string(held.ID)}))
				return fmt.Errorf("rollout: relaunch %q: a merge holds the workspace: %w", ws, bounce.ErrDeferredBehindLease)
			}
		}
		// THE CUT WORK ENDS INSIDE THE DRAIN (BounceShim's endWork). The
		// registry dispatches nothing while this runs, so a prompt deferred
		// behind the cut turn, released by that turn's end, waits for the
		// fresh shim instead of being started on this one in the instant
		// before its stand-down (integration
		// TestADeferredPromptSurvivesAWorkspaceRestartAndRunsAsItsOwnTurn,
		// 2026-11-11: the deferred prompt's StartTurn reached the old shim
		// 13ms after its KillTurn, and was lost with it).
		if endWork != nil {
			endWork(ctx)
		}
		var lease *wsm.Lease
		// mergeHeld records that the workspace's MERGE lease already holds its
		// prompts for this restart (relaunchOnce), so no pass asks again.
		mergeHeld := false
		// THE HOLD'S LIFETIME IS THIS BOUNCE'S SCOPE: it is released on every
		// way out of here, success and each failure alike, and on a context the
		// caller's cancellation cannot reach -- a stand-down that ended with its
		// context used to release through that same cancelled context, the
		// write was refused, and the restart hold outlived the bounce.
		defer func() {
			if lease != nil {
				c.release(context.WithoutCancel(ctx), ws, lease.ID, fields)
			}
		}()
		for {
			fresh, resumed, err := c.relaunchOnce(ctx, ws, reason, force, old, hasOld, &lease, &mergeHeld, fields)
			if errors.Is(err, ErrResumeRestarted) {
				// A RESTART ENDED THE RESUME'S VENDOR-START RUN. The restart
				// wants this workspace relaunched at once, so the shim this
				// bounce just installed is stood down FORCED and relaunched
				// over, with a fresh run; the restart's own request joined this
				// bounce and hears its outcome.
				c.log.Info(opRelaunch, "a restart ended the resume's vendor-start run; relaunching over the installed shim", fields)
				old, hasOld, force = fresh, true, true
				fields["force"] = true
				continue
			}
			if errors.Is(err, errMovedUnserved) {
				return nil
			}
			if err != nil {
				return err
			}
			return c.settleRelaunch(ctx, ws, fresh, resumed, fields)
		}
	}
}

// relaunchOnce is one pass of the bounce engine: prelaunch, the
// restart-pending hold (taken once per bounce, into *lease), the stand-down
// and reap of `old`, the install and the resume. It answers the installed
// shim and the resume's outcome.
func (c *controller) relaunchOnce(ctx context.Context, ws ids.WorkspaceID, reason RelaunchReason, force bool, old shimclient.Client, hasOld bool, lease **wsm.Lease, mergeHeld *bool, fields dlog.Context) (shimclient.Client, Resumed, error) {
	// NO OTHER START REACHES THE WORKSPACE FROM THE PRELAUNCH TO THE RESUME.
	// Once the old shim is down and the replacement is installed, the fleet
	// holds a shim with no session, and any start -- an announcement reviving
	// the recorded conversation, a prompt's revival -- would start the session
	// on it. The resume then found the conversation taken and the bounce
	// failed `conversation_owned` (2026-10-25, emacs-window-focus-bar: Emacs
	// re-registered it at the handover's link-up between the install and the
	// resume). Held here, a start waits and then finds the resumed session.
	release := c.deps.Shims.HoldStarts(ws)
	defer release()

	// A CLOSED WORKSPACE'S SESSION IS NEVER BROUGHT BACK, and the close can
	// land while the bounce waits: a merge workspace's stale-build bounce,
	// registered behind its merge, fired as the merge's work ended, and the
	// merge then closed the workspace and removed its worktree under the
	// replacement it resumed (2026-10-25, settings-page-land: the vendor died
	// on a path that no longer existed, and the daemon tried to relaunch it,
	// prelaunching node in a directory that was gone).
	// Read under the start gate, the close a start would also refuse is seen
	// here, before anything is spawned, and the bounce is dropped with the old
	// shim untouched.
	record, err := c.deps.DB.Workspace(ctx, ws)
	if err != nil {
		c.log.Error(opRelaunch, "could not read whether the workspace is closed before its shim is replaced", dlog.WithCause(fields, err))
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: read the workspace: %w", ws, err)
	}
	if record.Finished {
		c.log.Info(opRelaunch, "the workspace closed before its shim was replaced; a closed workspace's session is never brought back, so the bounce is dropped", fields)
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: the workspace is closed: %w", ws, bounce.ErrUnregistered)
	}

	// THE PRELAUNCH COEXISTS WITH THE LIVE SHIM. An inert shim holds NEITHER
	// kernel lock -- by ruling the shim takes both inside StartSession, not
	// at startup -- so a second process for one workspace comes up beside
	// the first, costing nothing until the swap.
	//
	// A MOVE PRELAUNCHES AFTER ITS STAND-DOWN (movesFirst): a shim is spawned
	// in the workspace's directory, which the move is about to change.
	var fresh shimclient.Client
	if !reason.movesFirst() {
		if fresh, err = c.prelaunch(ctx, ws, reason, fields); err != nil {
			return nil, Resumed{}, err
		}
	}

	if *lease == nil && !*mergeHeld {
		taken, err := c.deps.DB.AcquireLease(ctx, ws, wsm.HolderRestart, wsm.PolicyHold)
		if mergeHoldsTheWorkspace(reason, err) {
			// A RESTART OVER A MERGE'S LEASE (owner ruling, 2026-10-08). The
			// restart verb suspended the merge before asking for this bounce
			// (merge.SuspendForRestart), so the merge drives nothing while the
			// shim is replaced, and its lease -- a HOLD policy, like the
			// restart's own -- already holds every prompt the user sends. The
			// restart takes no second hold; the merge resumes after it. Before
			// this the relaunch failed here (2026-10-08 18:55:03, workspace
			// `doom`) and the restart did nothing.
			*mergeHeld = true
			fields["held_by"] = "merge"
			c.log.Info(opRelaunch, "the workspace's suspended merge already holds its prompts; the restart takes no hold of its own", dlog.WithCause(fields, err))
		} else if holder, deferred := deferredBehindLease(reason, force, err); deferred {
			// THE TAKE IS THE ARBITER. A merge admitted after the lease was
			// read above took the workspace first (2026-11-18 13:46:37,
			// puzzle-review-workers-push-branches: the read found no lease,
			// the merge's admission took it, and this take failed at ERROR).
			// So did an idle park's hibernate, which takes its lease before it
			// reads Bouncing (2026-11-25 14:27:28, plain-lead-names-3: a
			// skills_changed bounce lost its take to the fleet's hibernate and
			// failed at ERROR, and the park then hibernated the old shim).
			// The bounce is given back unperformed, as the read above gives
			// it back, and the holder's release reruns it.
			fields["held_by"] = holder.String()
			c.log.Info(opRelaunch, "another holder took the workspace before the restart hold; the bounce waits for that holder to release it", dlog.WithCause(fields, err))
			c.retirePrelaunch(ctx, fresh, reason, fields)
			return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: a %s holds the workspace: %w", ws, holder, bounce.ErrDeferredBehindLease)
		} else if errors.Is(err, wsm.ErrNotFound) {
			// THE WORKSPACE WAS FORGOTTEN DURING ITS BOUNCE: nothing is left to
			// replace, so the bounce ends unregistered, an outcome and never a
			// failure (bounce.OutcomeOf), and the prelaunch is retired.
			c.log.Info(opRelaunch, "the workspace was forgotten before the restart hold; nothing is left to relaunch", dlog.WithCause(fields, err))
			c.retirePrelaunch(ctx, fresh, reason, fields)
			return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: the workspace is gone: %w", ws, bounce.ErrUnregistered)
		} else if errors.Is(err, wsm.ErrFinished) {
			// THE WORKSPACE FINISHED DURING ITS BOUNCE, after the record was
			// read open above: the store refuses every hold on a finished
			// workspace, so this is the take that decides it. Nothing is left
			// to relaunch, as for one forgotten, and the prelaunch is retired
			// (2026-12-14 22:27:28, landed-record-gone-compaction: without
			// this the replacement shim started in the removed worktree).
			c.log.Info(opRelaunch, "the workspace finished before the restart hold; a closed workspace's session is never brought back, so the bounce is dropped", dlog.WithCause(fields, err))
			c.retirePrelaunch(ctx, fresh, reason, fields)
			return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: the workspace is closed: %w", ws, bounce.ErrUnregistered)
		} else if err != nil {
			c.log.Error(opRelaunch, "could not take the restart-pending hold", dlog.WithCause(fields, err))
			c.retirePrelaunch(ctx, fresh, reason, fields)
			return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: take the restart hold: %w", ws, err)
		} else {
			*lease = &taken
			fields["lease"] = string(taken.ID)
			c.deps.LeaseChanged(ws)
			c.publishHost(ws)
			c.log.Debug(opRelaunch, "took the restart-pending hold; the tray draws it now", fields)
		}
	}

	if hasOld {
		// THE STAND-DOWN IS THE POINT OF NO RETURN, so a replacement that
		// is already dead stops the bounce here, with the old shim still
		// serving.
		if fresh != nil {
			if err := c.replacementAlive(fresh, ws, "before the old shim was stood down; the old shim keeps serving", fields); err != nil {
				return nil, Resumed{}, err
			}
		}
		// A PLANNED REPLACEMENT CHANGES NO STATUS (2026-11-23): from the
		// stand-down until this relaunch ends, the old shim's dead link is
		// this daemon's own step, never a fault. Lowered however the
		// relaunch ends, so a failed one draws what its failure recorded.
		c.deps.Replacing(ws, true)
		defer c.deps.Replacing(ws, false)
		stoodDown := c.deps.Clock.Now()
		err := c.standDown(ctx, old, ws, reason, force, fields)
		// WORK THE SHIM REFUSED TO END IS CARRIED to the fresh shim when the
		// reason allows it, and waited for only when it cannot be.
		var live *StandDownLiveError
		if errors.As(err, &live) && fresh != nil && reason.carriesWork() {
			var outcome carried
			outcome, err = c.carryWork(ctx, ws, reason, old, fresh, live, fields)
			if err == nil && outcome == takenUp {
				c.forgetReported(ws)
				return fresh, Resumed{}, nil
			}
			if outcome == lost {
				// THE FRESH SHIM WENT WITH THE SESSION it could not take up, so
				// the ordinary resume below gets another. An error here ends
				// the bounce with nothing to put back.
				if err == nil {
					fresh, err = c.prelaunch(ctx, ws, reason, fields)
				}
				if err != nil {
					return nil, Resumed{}, err
				}
			}
		}
		if err != nil {
			c.retirePrelaunch(ctx, fresh, reason, fields)
			if bounce.OutcomeOf(err) == bounce.OutcomeDeferred {
				c.log.Info(opRelaunch, "the bounce is deferred: the old shim keeps serving untouched, and the registry takes the bounce again at the workspace's next freeness", fields)
			}
			return nil, Resumed{}, err
		}
		if live == nil {
			c.shimStep(ws, reason, restarttiming.ShimStandDown, stoodDown)
		}
	} else {
		c.log.Debug(opRelaunch, "the workspace had no running shim to stand down", fields)
	}
	// THE OLD SHIM'S REPORTED BUILD LEAVES WITH IT. The reap gate has
	// passed, so whatever build is on record was the stood-down shim's;
	// the replacement's own report is the one judged, whenever it arrives.
	c.forgetReported(ws)

	if reason.movesFirst() {
		// NOTHING SERVES THE WORKSPACE NOW, and its starts are held, so its
		// branch and directory move under nothing (workspace.ApplyOwedMove).
		if err := c.deps.Moves.ApplyOwedMove(ctx, ws); err != nil {
			c.log.Error(opRelaunch, "the rename's move failed after the shim stood down; it stays owed, and the next boot finishes it", dlog.WithCause(fields, err))
			return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: move: %w", ws, err)
		}
		if !hasOld {
			// A WORKSPACE NO SHIM SERVED IS NOT BROUGHT UP BY ITS MOVE: its
			// next start brings it up in the directory it moved to.
			c.log.Info(opRelaunch, "moved the workspace no shim served; its next start brings it up where it moved", fields)
			return nil, Resumed{}, errMovedUnserved
		}
		if fresh, err = c.prelaunch(ctx, ws, reason, fields); err != nil {
			return nil, Resumed{}, err
		}
	}

	// A REPLACEMENT THAT DIED DURING THE STAND-DOWN IS REPLACED, never
	// installed: the old shim is gone, so the workspace is otherwise left
	// linked to nothing. One more prelaunch, and a refusal of that one is
	// the bounce's failure; the workspace then has no live client, which
	// sends its next prompt down the revival path.
	if err := c.replacementAlive(fresh, ws, "while the old shim stood down; prelaunching another", fields); err != nil {
		fresh, err = c.deps.Shims.Prelaunch(ctx, ws)
		if err != nil {
			c.log.Error(opRelaunch, "the second prelaunch failed; the workspace has no shim until it is revived", dlog.WithCause(fields, err))
			return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: prelaunch after the replacement died: %w", ws, err)
		}
	}

	// THE REAP HAS PASSED, so both of the old shim's kernel locks are free
	// and the prelaunched one takes them at its StartSession.
	installed := c.deps.Clock.Now()
	if err := c.deps.Shims.Install(ctx, ws, fresh); errors.Is(err, wsm.ErrNotFound) {
		// THE WORKSPACE WAS FORGOTTEN AFTER THE RESTART HOLD, before the
		// install could claim it (2026-11-21, e2e
		// TestFaults/QueryEofEndsTheTurnAsQueryDied: the test's teardown
		// forgot the workspace under its query_died bounce). It ends the
		// bounce unregistered, as a forget before the hold does.
		c.log.Info(opRelaunch, "the workspace was forgotten before the new shim was installed; nothing is left to relaunch", dlog.WithCause(fields, err))
		c.retirePrelaunch(ctx, fresh, reason, fields)
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: install the new shim: the workspace is gone: %w", ws, bounce.ErrUnregistered)
	} else if err != nil {
		c.log.Error(opRelaunch, "could not install the prelaunched shim", dlog.WithCause(fields, err))
		c.retirePrelaunch(ctx, fresh, reason, fields)
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: install the new shim: %w", ws, err)
	}

	resumed, err := c.deps.Shims.Resume(ctx, ws, fresh)
	if errors.Is(err, ErrResumeRestarted) {
		return fresh, Resumed{}, err
	}
	if errors.Is(err, shimclient.ErrStandDownOrdered) {
		// THIS DAEMON STOOD THE NEW SHIM DOWN UNDER THE RESUME: a kill or a
		// close of the workspace raced the bounce (2026-11-20, integration
		// TestQueryDiedDrawsTheTurnsTerminal on the canonical daemon), and the
		// path that ordered it owns the workspace's outcome. Nothing is left
		// to replace, so the bounce ends unregistered, never a failure.
		c.log.Info(opRelaunch, "this daemon stood the new shim down under its resume; nothing is left to relaunch", dlog.WithCause(fields, err))
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: resume: the shim was stood down: %w", ws, bounce.ErrUnregistered)
	}
	if err != nil && bounce.Exiting(ctx) {
		// THE DAEMON EXITED UNDER THE RESUME: its vendor start stopped with
		// the bounce's lifetime, and the workspace carries no error of its
		// own. The next daemon's adoption judges its shim again.
		c.log.Info(opRelaunch, "the daemon exited while the resume ran; the next daemon judges the workspace's shim again", dlog.WithCause(fields, err))
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: resume: %w (after %w)", ws, context.Cause(ctx), err)
	}
	if err != nil {
		c.recordRelaunchFault(ctx, ws, err, fields)
		return nil, Resumed{}, fmt.Errorf("rollout: relaunch %q: resume: %w", ws, err)
	}
	c.shimStep(ws, reason, restarttiming.ShimResume, installed)
	return fresh, resumed, nil
}

// errMovedUnserved ends a move whose workspace no shim served: it moved, and
// nothing is relaunched, which is the bounce finished.
var errMovedUnserved = errors.New("rollout: the moved workspace had no shim to relaunch")

// prelaunch brings up the inert replacement shim of WS (ShimFleet.Prelaunch)
// in the directory the workspace has now, timing the step.
func (c *controller) prelaunch(ctx context.Context, ws ids.WorkspaceID, reason RelaunchReason, fields dlog.Context) (shimclient.Client, error) {
	began := c.deps.Clock.Now()
	fresh, err := c.deps.Shims.Prelaunch(ctx, ws)
	if err != nil {
		c.log.Error(opRelaunch, "the inert prelaunch failed; the old shim is untouched", dlog.WithCause(fields, err))
		return nil, fmt.Errorf("rollout: relaunch %q: prelaunch: %w", ws, err)
	}
	c.shimStep(ws, reason, restarttiming.ShimPrelaunch, began)
	c.log.Debug(opRelaunch, "prelaunched an inert shim beside the running one", fields)
	return fresh, nil
}

// settleRelaunch finishes a bounce whose resume answered: the cold gate when
// the resume answered cold, the new shim's pid, and the recovery edges.
//
// It records what already happened, so it runs to its end though the daemon is
// leaving: the next daemon adopts the shim by the pid written here.
func (c *controller) settleRelaunch(ctx context.Context, ws ids.WorkspaceID, fresh shimclient.Client, resumed Resumed, fields dlog.Context) error {
	ctx = context.WithoutCancel(ctx)
	if resumed.Cold != nil {
		// THE ORDINARY COLD GATE. A fast swap stays warm because the context
		// cache is server-side, so this fires only on a genuinely lapsed TTL.
		c.log.Info(opRelaunch, "the resume answered cold; raising the ordinary cold gate", fields)
		if err := c.deps.ColdGate(ctx, ws, resumed.Cold); err != nil {
			c.log.Error(opRelaunch, "could not raise the cold gate", dlog.WithCause(fields, err))
			return fmt.Errorf("rollout: relaunch %q: cold gate: %w", ws, err)
		}
	}

	if pid := fresh.PID(); pid > 0 {
		if err := c.deps.DB.SetShimPID(ctx, ws, &pid); err != nil {
			c.log.Warn(opRelaunch, "could not record the new shim's pid", dlog.WithCause(fields, err))
		}
	}

	// THE INSTALLED REPLACEMENT IS A HEALTHY ATTACH, and a warm resume a
	// started session: both are recovery edges (health/lifetime.go). A
	// cold answer started nothing yet; the gate's re-open is its start.
	workspace := ws
	scope := health.EdgeScope{Workspace: &workspace}
	health.CloseOnEdge(ctx, c.deps.DB, c.log.With(fields), health.EdgeHealthyAttach, scope, c.deps.Clock.Now())
	if resumed.Cold == nil {
		health.CloseOnEdge(ctx, c.deps.DB, c.log.With(fields), health.EdgeSessionStarted, scope, c.deps.Clock.Now())
	}

	c.log.Info(opRelaunch, "relaunched the workspace's shim", fields)
	return nil
}

// replacementAlive answers an error when the prelaunched replacement has
// already exited, recording it at ERROR with `when`.
func (c *controller) replacementAlive(fresh shimclient.Client, ws ids.WorkspaceID, when string, fields dlog.Context) error {
	info, dead := fresh.Reaped()
	if !dead {
		return nil
	}
	c.log.With(fields).Error(opRelaunch, "the prelaunched replacement shim died {when}", dlog.Context{
		"when": when, "pid": info.PID, "exit_code": info.Code, "signal": info.Signal,
	})
	return fmt.Errorf("rollout: relaunch %q: the prelaunched replacement (pid %d) exited with code %d", ws, info.PID, info.Code)
}

// retirePrelaunch stops an inert prelaunched shim a failed or deferred bounce
// will never install, so it does not leave an orphan process holding a socket.
// It holds no session and no lock, so the kill costs nothing.
func (c *controller) retirePrelaunch(ctx context.Context, fresh shimclient.Client, reason RelaunchReason, fields dlog.Context) {
	if fresh == nil {
		// A MOVE PRELAUNCHES NOTHING BEFORE ITS STAND-DOWN (movesFirst), so
		// a move that stops before then has no prelaunch to retire.
		return
	}
	if err := fresh.Kill(ctx, shimclient.KillAttribution{
		Actor:  "rollout.relaunch",
		Reason: fmt.Sprintf("a %s bounce failed or was deferred before the prelaunched shim was installed", reason),
		Force:  true,
	}); err != nil {
		c.log.Error(opRelaunch, "could not stop the prelaunched shim the failed bounce leaves behind", dlog.WithCause(fields, err))
		return
	}
	c.log.Info(opRelaunch, "stopped the prelaunched shim the failed or deferred bounce will not install", fields)
}

// publishHost republishes the workspace's host view when a surface is wired.
// The restart-pending hold IS the composer's `restarting` arm.
func (c *controller) publishHost(ws ids.WorkspaceID) {
	if c.deps.PublishHost == nil {
		return
	}
	c.deps.PublishHost(ws)
}

// ErrStandDownLive is the run's answer when the shim REFUSED an unforced
// stand-down as `live`: the registry judged the workspace free, but the vendor
// started a turn on its own (a concluding subagent's notification wakes the
// main agent) between that judgement and the stand-down. The shim's refusal is
// atomic and authoritative about its own liveness, so it wins: nothing is
// forced, and the bounce is deferred (bounce.ErrDeferred).
//
// Regression, 2026-10-01 (footer-activity-updates): the refusal was waited out
// for the 30s window and the shim force-killed, ending the running turn and a
// detached subagent resumed inside the window.
var ErrStandDownLive = fmt.Errorf("rollout: the shim refused the unforced stand-down because work is live in it: %w", bounce.ErrDeferred)

// StandDownLiveError is the run's answer to a `live` refusal, carrying the
// shim's own statement of what is live in it (shim.v1.KillSessionFailure.live).
// It wraps ErrStandDownLive, so it is a deferral (bounce.ErrDeferred) like the
// sentinel alone. The bounce registry hands the statement to the workspace's
// watcher, which holds the workspace busy on it until the shim states a change
// (sessionwatcher.Watcher.OnStandDownRefusedLive): the refusal contradicts the
// daemon's own reading, and a reading the shim just contradicted re-took the
// bounce at every later edge (2026-12-01, cee-triage-skill).
type StandDownLiveError struct {
	// Workspace is the workspace whose shim refused.
	Workspace ids.WorkspaceID
	// Live is the shim's statement, as the refusal carried it.
	Live *conversationv1.SessionLive
	// Busy reports that the session could have moved to the fresh shim but for
	// something mid-exchange, so asking again at its next edge can move it
	// (bounce.ErrCarryBusy).
	Busy bool
}

// busy answers the same refusal, marked Busy.
func (e *StandDownLiveError) busy() *StandDownLiveError {
	return &StandDownLiveError{Workspace: e.Workspace, Live: e.Live, Busy: true}
}

// Error implements error.
func (e *StandDownLiveError) Error() string {
	return fmt.Sprintf("rollout: relaunch %q: stand down: %v", e.Workspace, ErrStandDownLive)
}

// Unwrap answers ErrStandDownLive, which wraps bounce.ErrDeferred, and
// bounce.ErrCarryBusy beside it for a busy session.
func (e *StandDownLiveError) Unwrap() []error {
	if e.Busy {
		return []error{ErrStandDownLive, bounce.ErrCarryBusy}
	}
	return []error{ErrStandDownLive}
}

// RefusedLive answers the shim's statement of what is live in it.
func (e *StandDownLiveError) RefusedLive() *conversationv1.SessionLive { return e.Live }

// ErrStandDownUnanswered is the run's answer when an unforced stand-down call
// FAILED and the shim did not leave inside the stand-down window. A shim that
// never answered never vouched that nothing is live in it, so it is not forced
// either: the bounce is deferred (bounce.ErrDeferred), at ERROR.
var ErrStandDownUnanswered = fmt.Errorf("rollout: the shim did not answer the unforced stand-down and did not leave: %w", bounce.ErrDeferred)

// standDown ends the old shim and PASSES THE REAP GATE. A FORCED stand-down
// asks the shim to end everything live at once; an unforced one asks it to end
// a session with nothing live (the registry decided that it is free).
//
// AN UNFORCED STAND-DOWN NEVER ENDS LIVE WORK. The shim's `live` refusal is
// answered at once with ErrStandDownLive (no window, no kill); a call that
// failed waits the window for the shim to leave -- the evidence that it did
// take the stand-down and only its answer was lost -- and answers
// ErrStandDownUnanswered if it did not, never killing it. A stand-down the shim
// ACCEPTED (or a forced one, or another refusal) whose process outlives the
// window is a hung shim, not live work: it is force-killed and logged LOUDLY,
// and the stream-only residue of the window is lost, which is accepted rather
// than an invariant.
func (c *controller) standDown(ctx context.Context, old shimclient.Client, ws ids.WorkspaceID, reason RelaunchReason, force bool, fields dlog.Context) error {
	exited := old.Exited()

	// THE CALL IS BOUNDED. A shim whose vendor is unreachable can hold the
	// stand-down rpc forever, and an unbounded call never reaches the window
	// or the SIGKILL behind it -- the restart that exists for a stuck
	// workspace would then be stuck itself. The bound contains the shim's own
	// teardown worst case (drain.DefaultStandBound).
	callCtx, endCall := context.WithTimeout(ctx, c.deps.StandDownCallBound)
	answer, err := old.KillSession(callCtx, &shimv1.KillSessionRequest{Force: force})
	endCall()
	switch {
	case err != nil && !force:
		return c.awaitUnansweredStandDown(ctx, exited, ws, err, fields)
	case answer.GetFailure().GetLive() != nil && !force:
		live := answer.GetFailure().GetLive()
		// THE REFUSAL NAMES ITS WORK, so a refusal the daemon's ledger reads
		// as free shows which item the two disagree on.
		named := make([]string, 0, len(live.GetLiveWork()))
		for _, work := range live.GetLiveWork() {
			named = append(named, work.GetValue())
		}
		c.log.Info(opRelaunch, "the shim refused the unforced stand-down: work is live in it. The replacement is never forced over it; it is deferred behind that work",
			dlog.Merge(fields, dlog.Context{
				"refusal":        "live",
				"turn_in_flight": live.GetTurnInFlight() != nil,
				"turn_id":        live.GetTurnInFlight().GetValue(),
				"live_work":      len(live.GetLiveWork()),
				"live_work_ids":  named,
				"detail":         answer.GetFailure().GetDetail(),
			}))
		return &StandDownLiveError{Workspace: ws, Live: live}
	case err != nil:
		// A FORCED STAND-DOWN THE SHIM DID NOT ANSWER inside a bound that
		// contains its own teardown is a hung shim: unless it has already
		// left, it is killed now rather than after the window.
		select {
		case info := <-exited:
			left := dlog.Merge(dlog.WithCause(fields, err), dlog.Context{"pid": info.PID, "exit_code": info.Code, "signal": info.Signal})
			// A STAND-DOWN THIS DAEMON HAD ALREADY ORDERED (a keep-alive
			// cycle's drain.CycleDown racing the restart) is no failure:
			// the shim left as it was told, by the other order.
			if errors.Is(err, shimclient.ErrStandDownOrdered) {
				c.log.Info(opRelaunch, "the forced stand-down lost a race with a stand-down this daemon had already ordered, and the shim left; the gate is passed", left)
				return nil
			}
			c.log.Warn(opRelaunch, "the forced stand-down call failed, but the shim left; the gate is passed", left)
			return nil
		default:
		}
		c.log.Warn(opRelaunch, "the forced stand-down call failed; killing the shim now",
			dlog.Merge(dlog.WithCause(fields, err), dlog.Context{"call_bound": c.deps.StandDownCallBound.String()}))
		return c.killAndReap(ctx, old, exited, ws, reason, "the forced stand-down went unanswered", fields)
	case answer.GetFailure().GetNoSession() != nil:
		// A SHIM HOLDING NO SESSION HAS NOTHING TO END: its vendor never
		// started (a refused or retried start, a restart of a stuck bring-up),
		// so no transcript or turn is at stake. It does not leave on its own
		// after this refusal, so waiting the window out would only delay the
		// restart; it is stopped at once.
		c.log.Info(opRelaunch, "the old shim holds no session; stopping it at once", fields)
		return c.killAndReap(ctx, old, exited, ws, reason, "the old shim held no session to stand down", fields)
	case answer.GetFailure() != nil:
		c.log.Warn(opRelaunch, "the shim refused the stand-down; waiting out the window before forcing",
			dlog.Merge(fields, dlog.Context{"refusal": killRefusal(answer.GetFailure())}))
	default:
		c.log.Debug(opRelaunch, "the shim accepted the stand-down", fields)
	}

	select {
	case info := <-exited:
		c.log.Debug(opRelaunch, "the old shim is reaped; the gate is passed",
			dlog.Merge(fields, dlog.Context{"pid": info.PID, "exit_code": info.Code, "signal": info.Signal}))
		return nil
	case <-c.deps.Clock.After(c.deps.StandDownWindow):
	case <-ctx.Done():
		return c.endedWithContext(ctx, ws, "stand down", logsite.Msg("the stand-down ended with its context"), fields)
	}

	c.log.Error(opRelaunch, "the old shim did not exit inside the stand-down window; force-killing it. "+
		"The stream-only residue of the window is lost",
		dlog.Merge(fields, dlog.Context{"stand_down_window": c.deps.StandDownWindow.String()}))
	if err := c.killAndReap(ctx, old, exited, ws, reason, "the stand-down window expired", fields); err != nil {
		return err
	}
	c.log.Warn(opRelaunch, "the force-killed shim is reaped; the gate is passed", fields)
	return nil
}

// killAndReap force-kills the old shim and waits for the reap gate: the
// kernel's exit event, so at most one vendor binary ever touches the
// session's transcript.
func (c *controller) killAndReap(ctx context.Context, old shimclient.Client, exited <-chan shimclient.ExitInfo, ws ids.WorkspaceID, reason RelaunchReason, why string, fields dlog.Context) error {
	if err := old.Kill(ctx, shimclient.KillAttribution{
		Actor:  "rollout.relaunch",
		Reason: fmt.Sprintf("%s during a %s relaunch", why, reason),
		Force:  true,
	}); err != nil {
		c.log.Error(opRelaunch, "the force-kill failed", dlog.WithCause(fields, err))
		return fmt.Errorf("rollout: relaunch %q: force-kill the old shim: %w", ws, err)
	}
	select {
	case info := <-exited:
		c.log.Debug(opRelaunch, "the killed shim is reaped; the gate is passed",
			dlog.Merge(fields, dlog.Context{"pid": info.PID, "exit_code": info.Code, "signal": info.Signal}))
		return nil
	case <-ctx.Done():
		return c.endedWithContext(ctx, ws, "reap the old shim", logsite.Msg("the reap ended with its context"), fields)
	}
}

// awaitUnansweredStandDown decides an UNFORCED stand-down whose call failed.
// The shim may have taken it and lost only the answer (it exits after
// answering), so the window is waited out for its exit, which passes the reap
// gate. A shim still running at the window's end never vouched that nothing
// is live in it, so it is left serving untouched and the bounce is deferred,
// at ERROR: the shim did not answer.
func (c *controller) awaitUnansweredStandDown(ctx context.Context, exited <-chan shimclient.ExitInfo, ws ids.WorkspaceID, callErr error, fields dlog.Context) error {
	c.log.Debug(opRelaunch, "the unforced stand-down call failed; waiting out the window for the shim to leave, and never forcing it",
		dlog.WithCause(fields, callErr))
	select {
	case info := <-exited:
		exit := dlog.Merge(dlog.WithCause(fields, callErr), dlog.Context{"pid": info.PID, "exit_code": info.Code, "signal": info.Signal})
		// A CALL THAT FAILED ONLY UNDER THE STAND-DOWN THIS DAEMON ORDERED
		// (shimclient.ErrStandDownOrdered) is the shim doing what it was
		// told: it took the stand-down and left before its answer arrived.
		if errors.Is(callErr, shimclient.ErrStandDownOrdered) {
			c.log.Info(opRelaunch, "the shim took the unforced stand-down and left before its answer arrived; the gate is passed", exit)
			return nil
		}
		// ANY OTHER FAILED CALL IS A FAULT; the shim's exit is the evidence
		// that it took the stand-down, and the gate is passed.
		c.log.Warn(opRelaunch, "the unforced stand-down call failed, but the shim left inside the window; the gate is passed", exit)
		return nil
	case <-c.deps.Clock.After(c.deps.StandDownWindow):
	case <-ctx.Done():
		return c.endedWithContext(ctx, ws, "stand down", logsite.Msg("the stand-down ended with its context"), fields)
	}
	c.log.Error(opRelaunch, "the shim did not answer the unforced stand-down and did not leave inside the window; it is left serving untouched and the replacement is deferred, never forced",
		dlog.Merge(dlog.WithCause(fields, callErr), dlog.Context{"stand_down_window": c.deps.StandDownWindow.String()}))
	return fmt.Errorf("rollout: relaunch %q: stand down: %w: %w", ws, ErrStandDownUnanswered, callErr)
}

// killRefusal names the shim's stand-down refusal arm for a record.
func killRefusal(failure *shimv1.KillSessionFailure) string {
	switch {
	case failure.GetLive() != nil:
		return "live"
	case failure.GetNoSession() != nil:
		return "no_session"
	case failure.GetQueryRefusedToEnd() != nil:
		return "query_refused_to_end"
	default:
		return "unspecified"
	}
}

// deferredBehindLease reports whether a restart hold the take refused, ERR,
// gives the bounce back behind the lease that refused it, and that lease's
// holder. A merge's lease defers a bounce of REASON that waits behind a merge
// and was not forced. A hibernate's lease defers every bounce, forced or not,
// as the prompt queue holds every bounce behind one before it is taken
// (promptqueue heldBehindHibernationLocked): the park is brief, and its
// release takes the bounce on the session it left.
func deferredBehindLease(reason RelaunchReason, force bool, err error) (wsm.LeaseHolder, bool) {
	var held *wsm.LeaseHeldError
	if !errors.As(err, &held) {
		return 0, false
	}
	switch held.Holder {
	case wsm.HolderMerge:
		return held.Holder, reason.waitsBehindAMerge() && !force
	case wsm.HolderHibernate, wsm.HolderFinish:
		// A stand-down's lease releases on the session it leaves; a finish's
		// releases once its record is written (then the rerun finds the
		// workspace closed and drops the bounce) or once it is refused.
		return held.Holder, true
	default:
		return held.Holder, false
	}
}

// mergeHoldsTheWorkspace reports whether a restart-pending hold was refused
// because the workspace's MERGE holds its lease, which only a RestartWorkspace
// may take as standing in for its own hold: the verb suspended the merge
// first. Any other bounce over a merge's lease still fails on it.
func mergeHoldsTheWorkspace(reason RelaunchReason, err error) bool {
	var held *wsm.LeaseHeldError
	return reason == ReasonRestartVerb && errors.As(err, &held) && held.Holder == wsm.HolderMerge
}

// release drops the restart-pending hold and TELLS THE QUEUE, which is what
// un-stamps the held intake: the release alone changes a row the queue is not
// watching, so a bounce without this leaves the intake held forever.
//
// A HOLD THE WORKSPACE'S KILL ALREADY ENDED is the state the release asks for:
// a kill or a forget under the bounce closes the workspace and drops every
// lease it holds (2026-11-23, the daemon integration suite: a workspace
// killed under its query_died bounce). It is recorded at INFO; a hold missing
// from a workspace that is still open stays an ERROR, as any other failure.
func (c *controller) release(ctx context.Context, ws ids.WorkspaceID, lease ids.LeaseID, fields dlog.Context) {
	if err := c.deps.DB.ReleaseLease(ctx, lease); err != nil {
		if errors.Is(err, wsm.ErrNotFound) && c.closedUnder(ctx, ws, fields) {
			c.log.Info(opRelaunch, "the workspace was closed under the relaunch; its close already released the restart-pending hold", dlog.WithCause(fields, err))
			c.deps.LeaseChanged(ws)
			return
		}
		c.log.Error(opRelaunch, "could not release the restart-pending hold", dlog.WithCause(fields, err))
		return
	}
	c.deps.LeaseChanged(ws)
	c.publishHost(ws)
	c.log.Debug(opRelaunch, "released the restart-pending hold", fields)
}

// closedUnder reports whether WS was closed or forgotten while its relaunch
// ran. A read that fails is recorded and answers false, so the missing hold is
// recorded at ERROR.
func (c *controller) closedUnder(ctx context.Context, ws ids.WorkspaceID, fields dlog.Context) bool {
	record, err := c.deps.DB.Workspace(ctx, ws)
	if errors.Is(err, wsm.ErrNotFound) {
		return true
	}
	if err != nil {
		c.log.Error(opRelaunch, "could not read whether the workspace was closed under its relaunch", dlog.WithCause(fields, err))
		return false
	}
	return record.Finished
}

// endedWithContext records a wait of the relaunch that ended with its context,
// and answers the step's error wrapping the context's cause. An end the
// daemon's exit caused (bounce.ErrExiting) is no fault and is recorded at INFO,
// so the bounce reads as exited (bounce.OutcomeExited); any other end is
// recorded at ERROR.
func (c *controller) endedWithContext(ctx context.Context, ws ids.WorkspaceID, step string, message logsite.Message, fields dlog.Context) error {
	level := dlog.LevelError
	if bounce.Exiting(ctx) {
		level = dlog.LevelInfo
	}
	c.log.Log(level, opRelaunch, message, dlog.WithCause(fields, context.Cause(ctx)))
	return fmt.Errorf("rollout: relaunch %q: %s: %w", ws, step, context.Cause(ctx))
}

// recordRelaunchFault records a resume that failed hard as the WORKSPACE'S OWN
// error. It is remediated as it comes up: there is no retry machinery.
func (c *controller) recordRelaunchFault(ctx context.Context, ws ids.WorkspaceID, cause error, fields dlog.Context) {
	c.log.Error(opRelaunch, "the resume failed; the workspace carries its own error", dlog.WithCause(fields, cause))
	workspace := ws
	if _, err := c.deps.DB.OpenFault(ctx, wsm.Fault{
		Workspace: &workspace,
		Kind:      FaultRelaunchFailed,
		Detail:    "the relaunched shim could not resume the session",
		Evidence:  map[string]string{"cause": cause.Error()},
		OpenedAt:  c.deps.Clock.Now(),
	}); err != nil {
		c.log.Error(opRelaunch, "could not record the failed relaunch", dlog.WithCause(fields, err))
	}
}

// ShimReported implements Controller. The judgement runs OFF the caller's
// goroutine — the caller is a stream router holding its own lock, and the
// registry reads that same router under the queue's — and is joinable through
// staleChecks.
func (c *controller) ShimReported(ws ids.WorkspaceID, build string) {
	c.mu.Lock()
	before, known := c.reported[ws]
	c.reported[ws] = build
	c.unlock()
	if known && before == build {
		return
	}
	c.logTransition(opStaleness, ws, "reported_shim_build", before, build, nil)
	if build == "" {
		// A SHIM THAT REPORTS NO BUILD CANNOT BE PROVEN CURRENT. The field is
		// required on every diagnostics frame, so this is a shim from before
		// the contract said so — exactly the shim a deploy must not leave
		// alone. It is said out loud, and judged stale below.
		c.log.Error(opStaleness, "the shim reported no build; it cannot be proven current, so it is judged stale",
			dlog.Context{"workspace": string(ws)})
	}
	c.judgeStaleAsync(ws, judgedForShimReport)
}

// judgeStaleAsync runs the staleness judgement off the caller's goroutine,
// joinable through staleChecks.
func (c *controller) judgeStaleAsync(ws ids.WorkspaceID, why staleTrigger) {
	c.staleChecks.Add(1)
	inflight.Go(func() {
		defer c.staleChecks.Done()
		ctx := c.lifetime(context.Background())
		if _, err := c.checkStale(ctx, ws, c.takeoverForce(ws), why); err != nil {
			c.log.Error(opStaleness, "the reported shim build could not be judged", dlog.WithCause(dlog.Context{"workspace": string(ws), "judged_for": string(why)}, err))
		}
	})
}

// forgetReported drops a workspace's reported shim build once the shim that
// reported it is gone, so the next report is judged as the new shim's.
func (c *controller) forgetReported(ws ids.WorkspaceID) {
	c.mu.Lock()
	before, known := c.reported[ws]
	delete(c.reported, ws)
	c.unlock()
	if known {
		c.logTransition(opStaleness, ws, "reported_shim_build", before, "", dlog.Context{"cause": "the reporting shim was stood down"})
	}
}

// takeoverForce reports whether a stale shim in this workspace is bounced at
// once because the handover that brought it here was forced.
func (c *controller) takeoverForce(ws ids.WorkspaceID) bool {
	c.mu.Lock()
	defer c.unlock()
	return c.forcedTakeover && c.joining[ws]
}

// CheckStaleness implements Controller.
func (c *controller) CheckStaleness(ctx context.Context, ws ids.WorkspaceID, force bool) (StaleCheck, error) {
	return c.checkStale(ctx, ws, force, judgedForRequest)
}

// checkStale judges a workspace's last reported shim build against the
// installed bundle and bounces a stale shim through the registry.
//
// ONLY A WORKSPACE THIS DAEMON SERVES IS BOUNCED. A joining successor learns a
// shim's build the moment it attaches — before its adoption has finished — and
// a bounce started then would race the adoption for the shim; the adoption's
// own end re-runs this check.
func (c *controller) checkStale(ctx context.Context, ws ids.WorkspaceID, force bool, why staleTrigger) (StaleCheck, error) {
	fields := dlog.Context{"workspace": string(ws), "force": force, "judged_for": string(why)}
	if standing := c.Standing(ws); standing != StandingOwned {
		c.log.Debug(opStaleness, "the workspace is not this daemon's to bounce yet; its adoption re-checks it",
			dlog.Merge(fields, dlog.Context{"standing": standing.String()}))
		return StaleCheck{}, nil
	}
	if _, live := c.deps.Shims.Client(ws); !live {
		c.log.Debug(opStaleness, "the workspace has no live shim; its next spawn runs the installed build", fields)
		return StaleCheck{}, nil
	}
	c.mu.Lock()
	reported, known := c.reported[ws]
	c.unlock()
	if !known {
		c.log.Debug(opStaleness, "the live shim has not reported its build yet; its report is judged when it arrives", fields)
		return StaleCheck{}, nil
	}
	installed, err := c.deps.ShimBuild()
	if err != nil {
		c.log.Error(opStaleness, "could not read the installed shim build; nothing is bounced on a guess", dlog.WithCause(fields, err))
		return StaleCheck{}, fmt.Errorf("rollout: judge the shim build of %q: %w", ws, err)
	}
	check := StaleCheck{Reported: reported, Installed: installed}
	fields["reported_build"] = reported
	fields["installed_build"] = installed
	if reported != "" && reported == installed {
		c.log.Debug(opStaleness, "the shim runs the installed build", fields)
		c.deps.HotReload.ShimJudged(ctx, ws, hotreload.ShimCurrent)
		return check, nil
	}
	check.Stale = true
	switch c.claimStaleBounce(ws, reported) {
	case staleBounceInFlight:
		// THE REPORT IS FROM THE SHIM BEING REPLACED. A takeover re-judges
		// every adopted shim, and the bounce its adoption started may still be
		// standing that very shim down; the relaunched shim reports its own
		// build once installed, and that report is the one judged.
		check.Skipped = SkippedBounceInFlight
		c.log.Debug(opStaleness, "the workspace's stale-build bounce is registered or running; the relaunched shim is judged when it reports", fields)
		return check, nil
	case staleBounceAlreadyRan:
		// THE BOUNCE FIRES ONCE PER OBSERVED BUILD. A shim that comes back
		// still reporting the build it was bounced for cannot be fixed by
		// bouncing it again, and re-bouncing spawns a process per report
		// forever. The disagreement is stated loudly, and the session is
		// served on the build it has.
		check.Skipped = SkippedAlreadyBounced
		c.log.Error(opStaleness, "the shim still reports the build it was already bounced for; not bouncing it again", fields)
		c.deps.HotReload.ShimJudged(ctx, ws, hotreload.ShimStillStale)
		return check, nil
	}
	c.log.Info(opStaleness, "the shim runs an older build than the installed one; bouncing it", fields)
	// THE BOUNCE'S SETTLE IS PART OF THIS JUDGEMENT, and staleChecks counts
	// it from here until it has settled. The settle re-judges on a fresh
	// counted goroutine; counted only from THERE, the count could fall to zero
	// between this judgement's end and the re-judge's Add, and a join already
	// waiting would race the Add (the WaitGroup contract; -race reported it on
	// three tests).
	c.staleChecks.Add(1)
	decision, err := c.BounceShim(ctx, ws, ReasonBuildStale, force, nil, func(err error) {
		defer c.staleChecks.Done()
		c.settleStaleBounce(ws, err)
	})
	if err != nil {
		// A refused request never calls its Done, so the count is ended here.
		c.settleStaleBounce(ws, err)
		c.staleChecks.Done()
		return check, err
	}
	check.Bounce = decision
	c.deps.HotReload.ShimJudged(ctx, ws, shimOutcome(decision))
	return check, nil
}

// shimOutcome is what the bounce registry's DECISION for a stale shim means
// for the hot reload: replaced now, or behind its turn or its detached work.
func shimOutcome(decision bounce.Decision) hotreload.ShimOutcome {
	switch {
	case decision.Now:
		return hotreload.ShimReplacing
	case decision.TurnInFlight:
		return hotreload.ShimWaitsForTurn
	case decision.DetachedWork > 0:
		return hotreload.ShimWaitsForWork
	default:
		return hotreload.ShimQueued
	}
}

// staleTrigger names what asked for a staleness judgement; each judgement's
// records carry it as judged_for, so a reader tells a shim report's
// judgement from a sweep's, which otherwise read alike.
type staleTrigger string

const (
	judgedForShimReport    staleTrigger = "shim_report"
	judgedForBounceSettled staleTrigger = "bounce_settled"
	judgedForRequest       staleTrigger = "request"
	judgedForAdoption      staleTrigger = "adoption"
	judgedForSweep         staleTrigger = "sweep"
	judgedForOrphan        staleTrigger = "orphan_adoption"
)

// The StaleCheck.Skipped reasons.
const (
	SkippedAlreadyBounced = "already_bounced_for_this_build"
	SkippedBounceInFlight = "stale_bounce_in_flight"
)

// staleClaim is what claimStaleBounce answers.
type staleClaim int

const (
	staleBounceClaimed staleClaim = iota
	staleBounceInFlight
	staleBounceAlreadyRan
)

// claimStaleBounce records that this workspace is being bounced for `reported`
// and answers whether it may be. A bounce still registered or running answers
// staleBounceInFlight; a build already bounced for answers
// staleBounceAlreadyRan, which is what makes the build-staleness bounce fire
// once per build rather than once per report. Both are decided under ONE lock
// with the claim, so two concurrent reports cannot both claim.
func (c *controller) claimStaleBounce(ws ids.WorkspaceID, reported string) staleClaim {
	c.mu.Lock()
	if c.staleInFlight[ws] {
		c.unlock()
		return staleBounceInFlight
	}
	previous, seen := c.bouncedStamp[ws]
	if seen && previous == reported {
		c.unlock()
		c.logTransition(opStaleness, ws, "bounced_build_stamp", previous, previous,
			dlog.Context{"changed": false})
		return staleBounceAlreadyRan
	}
	c.bouncedStamp[ws] = reported
	c.staleInFlight[ws] = true
	c.unlock()
	c.logTransition(opStaleness, ws, "bounced_build_stamp", previous, reported,
		dlog.Context{"changed": true})
	return staleBounceClaimed
}

// settleStaleBounce ends a claimed stale-build bounce, however it ended: from
// here a report is the relaunched shim's own and is judged.
//
// A BOUNCE THAT FINISHED RE-JUDGES AT ONCE. The relaunched shim reports its
// build while the bounce is still resuming it, so that report met the
// in-flight skip and, being unchanged, is not reported again; judging here is
// what makes a relaunched shim still on the old build the ERROR it is. A
// failed or unregistered bounce is not re-judged: its own record says why.
func (c *controller) settleStaleBounce(ws ids.WorkspaceID, err error) {
	c.mu.Lock()
	delete(c.staleInFlight, ws)
	// A BOUNCE THAT FAILED REPLACED NOTHING, so the build it was claimed for
	// was never bounced: the stamp goes, and the next judgement of that
	// build bounces it again instead of calling it already bounced.
	if err != nil {
		delete(c.bouncedStamp, ws)
	}
	c.unlock()
	if err != nil {
		c.deps.HotReload.ShimReplaceFailed(ws, err)
	}
	if err == nil {
		c.judgeStaleAsync(ws, judgedForBounceSettled)
	}
}

// ReloadWebapp pushes the EMPTY reload_webapp arm: Emacs reloads this
// workspace's xwidget against the SAME daemon, and the reloaded page's default
// first-page load is the whole of the recovery. No address rides it, because
// the daemon is not changing — and a deploy that hands the daemon over never
// sends it at all, since the handover's fresh attach pulls the new assets as
// a side effect.
func (c *controller) ReloadWebapp(_ context.Context, ws ids.WorkspaceID) error {
	c.deps.Pusher.PushReloadWebapp(ws)
	c.log.Info(opReloadWebap, "pushed the webapp reload", dlog.Context{"workspace": string(ws)})
	return nil
}
