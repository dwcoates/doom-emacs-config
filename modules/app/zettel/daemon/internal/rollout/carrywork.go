package rollout

import (
	"context"
	"errors"
	"fmt"
	"time"

	"connectrpc.com/connect"

	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/shimclient"
)

// A STALE SHIM IS REPLACED OVER ITS SESSION'S RUNNING WORK (owner ruling,
// 2026-12-21). The vendor child runs outside the shim, so the old shim lets the
// session go with everything in it running, and the fresh shim takes it over:
//
//  1. the fresh shim says which shape of session state it reads
//     (DescribeCarry), and the old one is asked to let go for it
//     (DetachSession). Every refusal is answered here, with the old shim
//     serving on as if never asked;
//  2. the watcher is told (LetGo), the old shim is hung up on, and its exit is
//     awaited: it releases the session's locks as it leaves;
//  3. the fresh shim takes the session up (TakeUp).
//
// AFTER THE OLD SHIM LET GO THERE IS NO WAY BACK, only forward: a session no
// shim took up is resumed the ordinary way on another shim, its running work
// lost and recovered as a dead shim's is. The steps from there run to their end
// though the daemon is leaving, each under its own bound, because the session
// is nobody's until they do.

// detachCallBound bounds the DetachSession call. The shim answers within ten
// seconds of looking for an instant it can let go at (DETACH_BUSY_BOUND_MS,
// agent-shim/claude/shim/src/engine/detach.ts) and one second for the cut
// (CUT_BOUND_MS, src/sdk/held-child.ts), so its slowest answer takes 11s; 25s
// is a little over twice that. Measured 2026-12-21, a detach with nothing in
// its way answers in milliseconds.
const detachCallBound = 25 * time.Second

// ErrTakenAway is ShimFleet.TakeUp's answer when the workspace's session was
// stopped while it moved: nothing is left to serve.
var ErrTakenAway = errors.New("rollout: the session was stopped while it moved to a new shim")

// carried is how carryWork left the session.
type carried int

const (
	// stillServed: the old shim serves the session as before.
	stillServed carried = iota
	// takenUp: the fresh shim serves the session.
	takenUp
	// lost: the session's work ended and nothing serves it; it is resumed.
	lost
)

// carryWork moves ws's running session from old, which refused to stand down
// over it, to fresh. LIVE is that refusal, which a session that stays is
// answered with, marked by whether asking again can help. A lost session leaves
// fresh ended; an error beside it says nothing may be resumed in its place.
func (c *controller) carryWork(ctx context.Context, ws ids.WorkspaceID, reason RelaunchReason, old, fresh shimclient.Client, live *StandDownLiveError, fields dlog.Context) (carried, error) {
	began := c.deps.Clock.Now()
	shape, ok := c.carryShape(ctx, ws, fresh, fields)
	if !ok {
		return stillServed, live
	}

	// FROM HERE A VERB WAITS for whichever shim serves the session next.
	release := c.deps.Shims.HoldVerbs(ws)
	defer release()
	detached, err := c.detach(ctx, old, shape, live, fields)
	if err != nil {
		return stillServed, err
	}
	settling := context.WithoutCancel(ctx)

	// THE WATCHER HEARS IT BEFORE THE SHIM IS HUNG UP ON, so the shim's exit
	// is not read as the session's end.
	c.deps.Shims.LetGo(ws)
	old.HangUp()
	if err := c.awaitLeft(settling, old, ws, reason, fields); err != nil {
		c.loseCarry(settling, ws, reason, fresh, "the old shim could not be ended after it let the session go", fields)
		return lost, err
	}
	c.shimStep(ws, reason, restarttiming.ShimDetach, began)
	if detached == nil {
		c.loseCarry(settling, ws, reason, fresh, "the old shim never said that it let the session go", fields)
		return lost, nil
	}

	attaching := c.deps.Clock.Now()
	if err := c.deps.Shims.TakeUp(settling, ws, fresh, detached); errors.Is(err, ErrTakenAway) {
		c.log.Info(opRelaunch, "the workspace's session was stopped while it moved; nothing is left to relaunch", dlog.WithCause(fields, err))
		return lost, fmt.Errorf("rollout: relaunch %q: take the session up: %w: %w", ws, err, bounce.ErrUnregistered)
	} else if err != nil {
		c.log.Error(opRelaunch, "the fresh shim could not take the running session up; its work ended, and it is resumed on another shim", dlog.WithCause(fields, err))
		c.loseCarry(settling, ws, reason, fresh, "the fresh shim could not take the session up", fields)
		return lost, nil
	}
	c.shimStep(ws, reason, restarttiming.ShimAttach, attaching)
	c.shimStep(ws, reason, restarttiming.ShimCarry, began)
	c.log.Info(opRelaunch, "the fresh shim took the running session over; nothing in it ended", dlog.Merge(fields, dlog.Context{
		"carry_ms": c.deps.Clock.Now().Sub(began).Milliseconds(), "attach_ms": c.deps.Clock.Now().Sub(attaching).Milliseconds(),
	}))
	return takenUp, nil
}

// carryShape asks fresh which shape of session state it reads, and answers
// false when the session cannot move to it: a hold on the workspace's side, or
// a shim that carries nothing.
func (c *controller) carryShape(ctx context.Context, ws ids.WorkspaceID, fresh shimclient.Client, fields dlog.Context) (*shimv1.CarryShape, bool) {
	why, err := c.deps.Shims.CarryHeldBack(ctx, ws)
	if err != nil {
		c.log.Error(opRelaunch, "could not judge whether the running session may move; the replacement waits for its work to end", dlog.WithCause(fields, err))
		return nil, false
	}
	if why != "" {
		c.log.Info(opRelaunch, "the running session may not move to the fresh shim; the replacement waits for its work to end", dlog.Merge(fields, dlog.Context{"why": why}))
		return nil, false
	}
	// A CONSTANT OF THE BUILD, answered under the stand-down call's bound.
	callCtx, endCall := context.WithTimeout(ctx, c.deps.StandDownCallBound)
	defer endCall()
	answer, err := fresh.DescribeCarry(callCtx, &shimv1.DescribeCarryRequest{})
	switch {
	case err != nil:
		c.log.Error(opRelaunch, "the fresh shim did not say what session state it reads; the replacement waits for the session's work to end", dlog.WithCause(fields, err))
		return nil, false
	case answer.GetSuccess() == nil:
		c.log.Info(opRelaunch, "the fresh shim cannot take a running session over; the replacement waits for its work to end", dlog.Merge(fields, dlog.Context{"detail": answer.GetFailure().GetDetail()}))
		return nil, false
	}
	return answer.GetSuccess().GetShape(), true
}

// detach asks old to let the session go for a successor that reads SHAPE. A
// refusal is answered as LIVE, busy when asking again can help. A call that
// failed answers neither: the shim may have let the session go with its answer
// lost, so it is treated as gone.
func (c *controller) detach(ctx context.Context, old shimclient.Client, shape *shimv1.CarryShape, live *StandDownLiveError, fields dlog.Context) (*shimv1.DetachedSession, error) {
	callCtx, endCall := context.WithTimeout(ctx, detachCallBound)
	defer endCall()
	answer, err := old.DetachSession(callCtx, &shimv1.DetachSessionRequest{Successor: shape})
	if connect.CodeOf(err) == connect.CodeUnimplemented {
		// A SHIM FROM BEFORE THE CARRY, met once per workspace by the deploy
		// that brings it.
		c.log.Info(opRelaunch, "the shim's build cannot let its session go; the replacement waits for the session's work to end", fields)
		return nil, live
	}
	if err != nil {
		c.log.Error(opRelaunch, "the shim did not answer whether it let its session go; the session is resumed on the fresh shim, its running work lost",
			dlog.Merge(dlog.WithCause(fields, err), dlog.Context{"call_bound": detachCallBound.String()}))
		return nil, nil
	}
	if detached := answer.GetSuccess().GetDetached(); detached != nil {
		return detached, nil
	}
	refusal := answer.GetFailure()
	refused := dlog.Merge(fields, dlog.Context{"refusal": detachRefusal(refusal), "detail": refusal.GetDetail()})
	switch {
	case refusal.GetBusy() != nil:
		c.log.Info(opRelaunch, "the session is in the middle of something no other shim could take over; it is asked again at its work's next edge", refused)
		return nil, live.busy()
	case refusal.GetShapeDiffers() != nil:
		c.log.Info(opRelaunch, "the two builds keep the session's state differently; the replacement waits for the session's work to end", dlog.Merge(refused, dlog.Context{
			"own_shape": refusal.GetShapeDiffers().GetOwn().GetValue(), "successor_shape": shape.GetValue(),
		}))
	case refusal.GetNoSession() != nil:
		// THE SESSION ENDED SINCE the shim refused to stand down over it, so
		// the next ask finds the workspace free.
		c.log.Info(opRelaunch, "the session ended before the shim was asked to let it go; the bounce is asked again at the workspace's next edge", refused)
	default:
		c.log.Error(opRelaunch, "the shim could not let its session go and serves on; the replacement waits for the session's work to end", refused)
	}
	return nil, live
}

// detachRefusal names the shim's refusal arm for a record.
func detachRefusal(failure *shimv1.DetachSessionFailure) string {
	switch {
	case failure.GetNoSession() != nil:
		return "no_session"
	case failure.GetShapeDiffers() != nil:
		return "shape_differs"
	case failure.GetBusy() != nil:
		return "busy"
	case failure.GetHandoffFailed() != nil:
		return "handoff_failed"
	default:
		return "unspecified"
	}
}

// awaitLeft waits for a shim that was hung up on to exit, and kills one that
// outlives the window: it holds the session's locks, so nothing can serve the
// session until it is gone. The kill ends nothing in a session the shim let go,
// because the vendor child is not its child; one it never let go ends with it.
func (c *controller) awaitLeft(ctx context.Context, old shimclient.Client, ws ids.WorkspaceID, reason RelaunchReason, fields dlog.Context) error {
	exited := old.Exited()
	select {
	case info := <-exited:
		c.log.Debug(opRelaunch, "the shim asked to let its session go is reaped", dlog.Merge(fields, dlog.Context{"pid": info.PID, "exit_code": info.Code, "signal": info.Signal}))
		return nil
	case <-c.deps.Clock.After(c.deps.StandDownWindow):
	}
	c.log.Error(opRelaunch, "the shim asked to let its session go did not exit inside the stand-down window; killing it",
		dlog.Merge(fields, dlog.Context{"stand_down_window": c.deps.StandDownWindow.String()}))
	return c.killAndReap(ctx, old, exited, ws, reason, "it was asked to let its session go and did not exit", fields)
}

// loseCarry gives a let-go session up, for WHY: its watcher is told its work
// ended, and fresh, which may hold part of the session, is ended.
func (c *controller) loseCarry(ctx context.Context, ws ids.WorkspaceID, reason RelaunchReason, fresh shimclient.Client, why string, fields dlog.Context) {
	c.deps.Shims.Lost(ws, why)
	if _, reaped := fresh.Reaped(); reaped {
		return
	}
	c.retirePrelaunch(ctx, fresh, reason, fields)
}
