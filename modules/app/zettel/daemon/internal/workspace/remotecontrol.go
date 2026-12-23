package workspace

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"

	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// REMOTE CONTROL: a workspace's session reachable from claude.ai (and its
// mobile app) through the vendor's Remote Control bridge, which the shim
// drives (shim.v1.SetSessionRemoteControl). The MODE is the daemon's, kept per
// workspace in wsm (wsm.RemoteControl): unset, on for a repository's main
// worktree and off for every other workspace; any explicit set wins (owner
// ruling, 2026-10-31).
//
// THE SHIM HOLDS THE BRIDGE FOR ITS LIFE, NOT THE DAEMON'S. A shim puts the
// request's state in force on every vendor process it opens, so the daemon
// sends it once per shim: at every bring-up whose mode is on (sessionUp, and
// Fleet.Resume for a relaunched shim), and on every change. AN ADOPTED SHIM IS
// SENT NOTHING. A shim a previous daemon started (a boot adoption, a
// handover's successor) kept the bridge that daemon put in force, exactly as
// it kept its effort; the mode cannot have changed meanwhile, because only a
// daemon changes it, and the daemon that changed it sent the change to that
// same shim. A shim that predates the feature is a stale build, and its
// replacement is a relaunch, which comes through Fleet.Resume.
//
// THE SAME claude.ai SESSION ACROSS SHIMS. The bridge session an on answers is
// kept in wsm and handed back on the next shim's request, so claude.ai lists
// one session for the workspace rather than one per shim.
//
// ONE GATE PER WORKSPACE. Every read of the mode that a send acts on, and the
// send, happen under the workspace's remote-control gate, so a change racing a
// bring-up cannot leave the shim in the mode before it: whichever sends last
// read the mode the other wrote.

const (
	opRemoteControl = "daemon.workspace.remote_control"
)

// RemoteControlBound bounds ONE SetSessionRemoteControl. It is a PRODUCT
// window, not a bound on the daemon's own work: what it covers is the vendor
// connecting its bridge to claude.ai. No measurement of a healthy connect
// exists yet (the bridge is new), so it is sized at half of
// DefaultStartSessionBound, the window for the vendor work a start covers.
// The put-back (reapplyRemoteControl) records the call's took_ms on its INFO
// success and its ERROR failure, the failure with bound_ms beside it, so the
// bound is re-sized from those records. An overrun is the refusal path:
// logged at ERROR.
const RemoteControlBound = 30 * time.Second

// UpdateRemoteControlMode records the mode CHANGE leaves on workspace WS and
// puts it in force: on the live shim when one is up, and by starting one when
// the mode turns on with none (a settings visit's start, which the drain never
// stands down while the mode is on). An off with no shim is recorded alone.
func (v *verbs) UpdateRemoteControlMode(ctx context.Context, ws ids.WorkspaceID, change wsm.RemoteControlChange) (bool, error) {
	const rpc = "UpdateRemoteControlMode"
	_, log, err := v.owned(ctx, rpc, ws)
	if err != nil {
		return false, err
	}
	on, err := v.deps.Sessions.SetRemoteControl(ctx, log, ws, change)
	// THE MODE IS ON THE RECORD WHETHER OR NOT THE SHIM TOOK IT, so the cache
	// keeper reads it afresh: a session the mode kept up is given its
	// stand-down owner again (cachelapse.Keeper.own).
	v.deps.CacheLapses.RemoteControlChanged(ws)
	if !refusedNoSession(err) {
		return on, err
	}
	if !on {
		log.Info(opRemoteControl, "no shim holds a session; remote control off is recorded alone", nil)
		return on, nil
	}
	// A MODE TURNED ON WITH NO SHIM STARTS ONE, which every bring-up puts in
	// remote control (reapplyRemoteControl). A shim held with no session yet
	// is left to the start that is coming: the revival finds it up.
	if err := v.deps.Queue.ReviveForSettings(ctx, ws); err != nil {
		log.Error(opRemoteControl, "remote control was turned on and the workspace's shim could not be started", dlog.Context{"cause": err.Error()})
		return on, fmt.Errorf("update remote control on %q: start the shim: %w", ws, err)
	}
	log.Info(opRemoteControl, "no shim holds a session; remote control on is recorded and the session's start puts it in force", nil)
	return on, nil
}

// SetRemoteControl records the mode CHANGE leaves on workspace WS, states it to
// the topbar, and puts it in force on the workspace's live shim. It answers the
// mode recorded, with the shim's no_session refusal when no shim holds a
// session to bridge (the next bring-up puts the mode in force), and the
// vendor's refusal, which is logged at ERROR.
func (f *Fleet) SetRemoteControl(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, change wsm.RemoteControlChange) (bool, error) {
	gate := f.remoteControlGate(ws)
	gate.Lock()
	defer gate.Unlock()
	on, err := f.deps.DB.SetRemoteControlMode(ctx, ws, change)
	if err != nil {
		log.Error(opRemoteControl, "could not record the workspace's remote-control mode", dlog.Context{"change": change.String(), "cause": err.Error()})
		return false, fmt.Errorf("update remote control on %q: %w", ws, err)
	}
	fields := dlog.Context{"change": change.String(), "remote_control": on}
	log.Info(opRemoteControl, "recorded the workspace's remote-control mode", fields)
	return on, f.putRemoteControlInForce(ctx, log, ws, on, fields)
}

// RestateRemoteControl puts workspace WS's remote-control mode, read at this
// moment, in force after TRANSITION changed it underneath: a queue bypass
// take or release, which lifts the mode or drops the lift in the store
// (wsm.RemoteControl.LiftedByQueueBypass). The mode is derived in the store
// alone, so this only states what the store now reads to the topbar and the
// live shim. No shim holding a session is no failure: the next bring-up reads
// the same mode (reapplyRemoteControl).
//
// A FAILURE IS LOGGED HERE, the one ownership point, with the transition and
// its cause, and answered to the caller.
func (f *Fleet) RestateRemoteControl(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, transition string) error {
	gate := f.remoteControlGate(ws)
	gate.Lock()
	defer gate.Unlock()
	fields := dlog.Context{"transition": transition}
	standing, err := f.deps.DB.RemoteControl(ctx, ws)
	if err != nil {
		log.Error(opRemoteControl, "could not read the remote-control mode a queue bypass transition left", dlog.WithCause(fields, err))
		return fmt.Errorf("restate remote control on %q after queue bypass %s: %w", ws, transition, err)
	}
	fields["remote_control"], fields["lifted_by_queue_bypass"] = standing.On, standing.LiftedByQueueBypass
	log.Info(opRemoteControl, "stated the remote-control mode a queue bypass transition left", fields)
	if err := f.putRemoteControlInForce(ctx, log, ws, standing.On, fields); err != nil && !refusedNoSession(err) {
		return fmt.Errorf("restate remote control on %q after queue bypass %s: %w", ws, transition, err)
	}
	return nil
}

// putRemoteControlInForce states mode ON to the topbar and puts it in force on
// workspace WS's live shim, the caller holding the workspace's remote-control
// gate. It is the ONE tail of every mode change, explicit or a queue bypass
// transition's. It answers the shim's no_session refusal when no shim holds a
// session to bridge (the next bring-up puts the mode in force), and the
// vendor's refusal, logged at ERROR under FIELDS and stated on the warning
// strip.
func (f *Fleet) putRemoteControlInForce(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, on bool, fields dlog.Context) error {
	f.deps.Topbar.SetRemoteControl(ws, on)
	// THE REMOTE LIFECYCLE HAS NO GATE (owner ruling, 2026-11-27, and it pays
	// where it once compacted, 2026-12-19): turned on while an ordinary
	// workspace stands at its cold gate, the gate is passed by the pay answer
	// that stands in its place, which brings the session up
	// and puts the bridge in force (reapplyRemoteControl). An off at a gate
	// leaves the gate to the user, and no live session is asked anything.
	if _, gated := f.StandingColdGate(ws); gated {
		if !on {
			log.Info(opRemoteControl, "the workspace is parked at its cold gate; the gate stands, and remote control off changes nothing of it", fields)
			return nil
		}
		log.Info(opRemoteControl, "the workspace is parked at its cold gate; remote control on passes the gate by paying the cold read", fields)
		f.Detach(ws, func(ctx context.Context) {
			answer := &zettelv1.AnswerColdGateRequest{Choice: &zettelv1.AnswerColdGateRequest_Pay{Pay: &zettelv1.AnswerColdGatePay{}}}
			if err := f.deps.AnswerColdGate(ctx, ws, answer); err != nil {
				log.Error(opRemoteControl, "the cold gate could not be passed by pay for the workspace turned to remote control", dlog.WithCause(fields, err))
			}
		})
		return nil
	}
	client, ok := f.Client(ws)
	if !ok {
		return &ShimRefusal{Verb: "SetSessionRemoteControl", Arm: ArmShimNoSession, Detail: "the workspace has no live shim"}
	}
	if err := f.applyRemoteControl(ctx, log, ws, client, on); err != nil {
		if refusedNoSession(err) {
			log.Info(opRemoteControl, "the shim holds no session yet; its session's start puts the mode in force", fields)
			return err
		}
		if shimGone(err) {
			log.Info(opRemoteControl, "the shim went under the call; the next bring-up puts the mode in force", dlog.WithCause(fields, err))
			return &ShimRefusal{Verb: "SetSessionRemoteControl", Arm: ArmShimNoSession, Detail: err.Error()}
		}
		log.Error(opRemoteControl, "the shim did not put the remote-control mode in force", dlog.WithCause(fields, err))
		return err
	}
	log.Info(opRemoteControl, "the shim put the remote-control mode in force", fields)
	return nil
}

// reapplyRemoteControl puts a freshly started shim in remote control when the
// workspace's mode is on, read at this moment. An off needs nothing: a new
// shim starts with no bridge.
//
// A REFUSAL IS LOUD, NEVER FATAL. The session runs either way; the chip still
// says the mode is on, so the failure is logged at ERROR, as a failed effort
// put-back is.
//
// THE PUT-BACK OUTLIVES ITS CALLER'S CANCEL, the mode's read included: it
// runs once the session is up, while the bring-up's caller may already have
// gone (2026-11-17 13:43: store-peer-messages-timeout's read was canceled
// right after "the session is up", and its new shim came up with no bridge).
// The whole put-back is bounded by RemoteControlBound, which applyRemoteControl's
// own call sits within. The daemon's exit ends it (remoteControlContext).
func (f *Fleet) reapplyRemoteControl(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclientRemoteControl) {
	settled := context.WithoutCancel(ctx)
	ctx, cancel := f.remoteControlContext(ctx)
	defer cancel()
	gate := f.remoteControlGate(ws)
	gate.Lock()
	defer gate.Unlock()
	standing, err := f.deps.DB.RemoteControl(settled, ws)
	if err != nil {
		log.Error(opRemoteControl, "could not read the workspace's remote-control mode for its new shim", dlog.Context{"cause": err.Error()})
		return
	}
	if !standing.On {
		log.Debug(opRemoteControl, "remote control is off; the new shim is left with no bridge", dlog.Context{"remote_control_recorded": standing.Recorded})
		return
	}
	asked := f.now()
	err = f.applyRemoteControl(ctx, log, ws, client, true)
	took := f.now().Sub(asked)
	if err != nil {
		if shimGone(err) {
			// THE DEATH IS RECORDED ONCE, by daemon.shimclient.exit, and the
			// shim that replaces it comes up through here again.
			log.Info(opRemoteControl, "the new shim went before its bridge was asked; the next bring-up puts it in force", dlog.Context{"cause": err.Error()})
			return
		}
		if refusedNoSession(err) {
			// THE SESSION DIED BEFORE ITS BRIDGE WAS ASKED (its vendor query
			// ended). Its turn's end records the death, and the session that
			// replaces it comes up through here again.
			log.Info(opRemoteControl, "the new shim's session ended before its bridge was asked; the next bring-up puts it in force", dlog.Context{"cause": err.Error()})
			return
		}
		if ctxend.Is(err) && f.detachedCtx.Err() != nil {
			// THE DAEMON IS LEAVING: nothing refused the bridge, and the next
			// daemon's start puts it in force.
			log.Info(opRemoteControl, "the daemon left before the new shim's bridge answered; the next bring-up puts it in force", dlog.Context{
				"cause": err.Error(), "took_ms": took.Milliseconds(),
			})
			return
		}
		if f.owedForNetwork(ctx, log, ws, client, err) {
			return
		}
		log.Error(opRemoteControl, "the new shim could not be put in remote control", dlog.Context{
			"remote_control_recorded": standing.Recorded, "cause": err.Error(),
			"took_ms": took.Milliseconds(), "bound_ms": RemoteControlBound.Milliseconds(),
		})
		return
	}
	log.Info(opRemoteControl, "put the new shim in remote control", dlog.Context{
		"remote_control_recorded": standing.Recorded, "took_ms": took.Milliseconds(),
	})
}

// owedForNetwork answers whether ERR, the vendor's refusal of a new shim's
// bridge, was the network's (netstate's verdict); when it was, the put-back is
// owed and asked again once the network is restored.
//
// A BRIDGE THE NETWORK REFUSED IS OWED, NEVER DROPPED: the vendor cannot reach
// claude.ai while the network is down, and nothing else asks for the bridge
// again once it is back (2026-11-17 13:39:16, eval-cache-torch-human: "Couldn't
// reconnect to your Remote Control session" twenty seconds after its shim
// recorded ENOTFOUND, and no bridge after the network returned at 13:42:10).
// The latch is taken before this returns, so a restoration racing the
// classification is never missed, and the put-back runs again whole: it reads
// the mode afresh, and a shim gone by then is recorded as gone.
func (f *Fleet) owedForNetwork(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclientRemoteControl, err error) bool {
	var refusal *ShimRefusal
	if !errors.As(err, &refusal) || refusal.Arm != ArmShimVendorRefused {
		return false
	}
	verdict, restored := f.restorationOf(ctx, err.Error())
	if !verdict.Network {
		return false
	}
	// INFO, MARKED TRANSIENT: the outage is the machine's surroundings, which
	// netstate records, and the restoration answers it.
	log.Info(opRemoteControl, "the vendor could not bridge the new shim while the network is down; it is asked again once the network is restored",
		dlog.AsTransient(dlog.Context{"evidence": string(verdict.Evidence), "cause": err.Error()}))
	f.Detach(ws, func(life context.Context) {
		select {
		case <-restored:
		case <-life.Done():
			return
		}
		f.reapplyRemoteControl(life, f.logFor(life, ws), ws, client)
	})
	return true
}

// shimclientRemoteControl is the slice of the shim client a remote-control
// change uses.
type shimclientRemoteControl interface {
	SetSessionRemoteControl(ctx context.Context, req *shimv1.SetSessionRemoteControlRequest) (*shimv1.SetSessionRemoteControlResponse, error)
	standingDowner
}

// remoteControlContext is the context a bridge call runs under: it outlives
// CTX's cancel, within RemoteControlBound, and ends with the fleet's own
// lifetime (DrainStarts), so an exiting daemon never waits claude.ai's answer
// out.
func (f *Fleet) remoteControlContext(ctx context.Context) (context.Context, func()) {
	alive, release := ctxend.WithLife(context.WithoutCancel(ctx), f.detachedCtx)
	bounded, cancel := context.WithTimeout(alive, RemoteControlBound)
	return bounded, func() {
		cancel()
		release()
	}
}

// applyRemoteControl sends one SetSessionRemoteControl for ON, and keeps the
// bridge session an on answers. An on names the workspace as the sidebar
// draws it and re-binds the bridge session last kept. The caller holds the
// workspace's remote-control gate.
//
// THE CALL OUTLIVES ITS CALLER'S CANCEL, within RemoteControlBound: a bring-up
// may run under an rpc's context, which ends when the rpc answers, and a
// bridge cut there would be a refusal nobody caused. The daemon's exit ends it
// (remoteControlContext).
func (f *Fleet) applyRemoteControl(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclientRemoteControl, on bool) error {
	req, err := f.remoteControlRequest(ctx, ws, on)
	if err != nil {
		return err
	}
	bounded, cancel := f.remoteControlContext(ctx)
	defer cancel()
	response, err := client.SetSessionRemoteControl(bounded, req)
	if err != nil {
		return err
	}
	if failure := response.GetFailure(); failure != nil {
		return shimRefused(client, "SetSessionRemoteControl", remoteControlArm(failure), failure.GetDetail())
	}
	success := response.GetSuccess()
	switch {
	case success == nil:
		return fmt.Errorf("the shim answered SetSessionRemoteControl with neither a success nor a failure (response %v)", response)
	case success.GetEnabled() != on:
		return fmt.Errorf("the shim answered SetSessionRemoteControl success with the bridge %s, asked %s", onOff(success.GetEnabled()), onOff(on))
	case !on:
		return nil
	case success.GetBridgeSessionId() == "":
		// The contract: set when enabled. A bridge with no session is a
		// broken shim, and an id nobody stated is never kept.
		return fmt.Errorf("the shim answered SetSessionRemoteControl success with no bridge session")
	}
	// A BRIDGE SESSION THAT CANNOT BE KEPT IS NOT A FAILED BRIDGE: the session
	// is reachable now, and only the next shim lists a new claude.ai session.
	if err := f.deps.DB.SetRemoteControlBridgeSession(context.WithoutCancel(ctx), ws, success.GetBridgeSessionId()); err != nil {
		log.Error(opRemoteControl, "could not keep the bridge session; the next shim lists a new claude.ai session", dlog.Context{
			"bridge_session_id": success.GetBridgeSessionId(), "cause": err.Error(),
		})
		return nil
	}
	log.Debug(opRemoteControl, "kept the bridge session for the next shim to re-bind", dlog.Context{
		"bridge_session_id": success.GetBridgeSessionId(), "reattached": req.ReattachBridgeSessionId != nil,
	})
	return nil
}

// remoteControlRequest is the SetSessionRemoteControl that puts the bridge
// ON or off: an on names the workspace as the sidebar draws it and re-binds
// the bridge session last kept. It is the one builder of a bridge request, so
// a live session's bridge and a parked conversation's re-bind the same
// claude.ai session.
func (f *Fleet) remoteControlRequest(ctx context.Context, ws ids.WorkspaceID, on bool) (*shimv1.SetSessionRemoteControlRequest, error) {
	req := &shimv1.SetSessionRemoteControlRequest{Enabled: on}
	if !on {
		return req, nil
	}
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return nil, fmt.Errorf("read the workspace's name for claude.ai: %w", err)
	}
	standing, err := f.deps.DB.RemoteControl(ctx, ws)
	if err != nil {
		return nil, fmt.Errorf("read the bridge session to re-bind: %w", err)
	}
	req.Name = record.Name
	if standing.BridgeSessionID != "" {
		reattach := standing.BridgeSessionID
		req.ReattachBridgeSessionId = &reattach
	}
	return req, nil
}

// remoteControlArm names a SetSessionRemoteControl refusal's arm, spelled as
// UpdateRemoteControlModeError spells the same condition.
func remoteControlArm(failure *shimv1.SetSessionRemoteControlFailure) string {
	switch {
	case failure.GetNoSession() != nil:
		return ArmShimNoSession
	case failure.GetVendorRefused() != nil:
		return ArmShimVendorRefused
	default:
		return ArmShimUnspecified
	}
}

// shimGone reports whether a shim call failed because the shim is gone: it
// died under the call, or this daemon stood it down. Neither is the bridge's
// failure, and the death is recorded where it is observed.
func shimGone(err error) bool {
	return errors.Is(err, shimclient.ErrShimDied) || errors.Is(err, shimclient.ErrStandDownOrdered)
}

// remoteControlGate answers workspace WS's remote-control gate, minting it on
// first use.
func (f *Fleet) remoteControlGate(ws ids.WorkspaceID) *sync.Mutex {
	return f.remoteControlGates.For(ws)
}

// HoldRemoteControl takes workspace WS's remote-control gate and answers its
// release: the drain reads the mode and stands the session down under it
// (drain.Deps.HoldRemoteControl), so a change of the mode, recorded and put
// in force under the same gate (SetRemoteControl), never lands between that
// reading and the stand-down.
func (f *Fleet) HoldRemoteControl(ws ids.WorkspaceID) (release func()) {
	gate := f.remoteControlGate(ws)
	gate.Lock()
	return gate.Unlock
}

// onOff spells a mode for a sentence.
func onOff(on bool) string {
	if on {
		return "on"
	}
	return "off"
}
