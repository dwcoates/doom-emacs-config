package workspace

import (
	"context"
	"errors"
	"fmt"
	"strings"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/logging/logsite"

	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/opentabs"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
)

// A WORKSPACE AT ITS COLD GATE RUNS NO SHIM until the user answers the gate
// (owner ruling, 2026-10-27). The gate is the shim's judgment, made once at a
// start (askToStartSession's cold refusal); the fleet records it (wsm
// ColdGateRecord), raises it, and stands the shim down. From then on the gate
// is raised from the record with no shim behind it -- at every start, the
// boot's and a handover successor's included -- and its conversation is read
// from the store (ReadHistory). Only an answer spawns a shim: the one the
// remediated resume runs through (ResumeCold).
//
// A WORKSPACE IN REMOTE CONTROL HAS NO GATE (owner ruling, 2026-11-27): its
// lifecycle (lifecycle/remote) pays the cold read where an ordinary one is
// gated (owner ruling, 2026-12-19), so the gate machinery below only ever runs for an ordinary workspace.
//
// THE RECORD IS RETIRED when no gate can stand any more: a session coming up
// (sessionUp, which every answer's resume reaches, a clear's fresh
// conversation included) and a rebind to another conversation. Forgetting the
// workspace drops it with the workspace's row.

// recordGate records the gate the shim judged for WS. A record that cannot be
// written is an ERROR and leaves the gate standing in memory: this daemon
// stands it as before, and a later start asks the shim again.
//
// THE RECORD OUTLIVES ITS CALLER: the gate is the shim's judgment, already
// raised, and whoever asked for the start may have given up on it since (a
// merge's repair turn withdrawn as the gate refused it). On the caller's
// context the record was refused (2026-11-17 14:01:58, resizable-sidebar-
// sections: "wsm: begin transaction: context canceled"). The store bounds the
// write itself.
func (f *Fleet) recordGate(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, rec wsm.ColdGateRecord) {
	ctx = context.WithoutCancel(ctx)
	if err := f.deps.DB.SetColdGate(ctx, ws, rec); err != nil {
		log.Error(opColdGate, "could not record the cold gate; it stands for this daemon only, and a later start asks the shim again",
			dlog.Context{"vendor_session_id": rec.VendorSessionID, "cause": err.Error()})
		return
	}
	log.Debug(opColdGate, "recorded the cold gate", dlog.Context{"vendor_session_id": rec.VendorSessionID})
}

// raiseRecordedGate raises WS's recorded cold gate with no shim, answering
// whether one was recorded. It runs under the workspace's start gate.
func (f *Fleet) raiseRecordedGate(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	raised, err := f.raiseRecordedGateOnly(ctx, ws)
	if !raised || err != nil {
		return raised, err
	}
	// A GATE KEEPS NO SHIM.
	f.standDownAtGate(ctx, ws)
	return true, nil
}

// raiseRecordedGateOnly raises WS's recorded cold gate in memory and on its
// views, answering whether one was recorded, and settles nothing of its shim.
// It runs under the workspace's start gate.
func (f *Fleet) raiseRecordedGateOnly(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	log := f.logFor(ctx, ws)
	rec, found, err := f.deps.DB.ColdGate(ctx, ws)
	if err != nil {
		log.Error(opColdGate, "could not read the workspace's recorded cold gate; it is not started",
			dlog.Context{"cause": err.Error()})
		return false, fmt.Errorf("start session for %q: read the recorded cold gate: %w", ws, err)
	}
	if !found {
		return false, nil
	}
	f.raiseColdGate(ws, rec.VendorSessionID, rec.Cold, rec.ConfigDir, RaiseStanding)
	f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepColdGate})
	log.Info(opColdGate, "raised the workspace's recorded cold gate; no session is started until it is answered",
		dlog.Context{"vendor_session_id": rec.VendorSessionID, "context_tokens": rec.Cold.GetContextTokens()})
	return true, nil
}

// retireRecordedGate retires WS's recorded cold gate, WHY naming the reason
// for the record. A failure is recorded at ERROR and answered.
func (f *Fleet) retireRecordedGate(ctx context.Context, ws ids.WorkspaceID, why string) error {
	cleared, err := f.deps.DB.ClearColdGate(ctx, ws)
	if err != nil {
		ctxend.Log(err, f.logFor(ctx, ws), dlog.LevelInfo, opColdGate,
			logsite.Msg("the workspace's recorded cold gate was not retired because the call ended; a later start raises it again"),
			logsite.Msg("could not retire the workspace's recorded cold gate; a later start raises it again"),
			dlog.Context{"why": why, "cause": err.Error()})
		return fmt.Errorf("retire the recorded cold gate of %q: %w", ws, err)
	}
	if cleared {
		f.logFor(ctx, ws).Info(opColdGate, "retired the workspace's recorded cold gate: {why}", dlog.Context{"why": why})
	}
	// THE MERGE QUEUE IS TOLD EVERY RETIREMENT, a record found or not: a gate
	// whose record could not be written (recordGate) still kept its merge at
	// its place, and its session coming up is what passes it.
	if f.deps.ColdGateRetired != nil {
		f.deps.ColdGateRetired(ws)
	}
	return nil
}

// standDownForColdRead ends SESSION, already out of the fleet's map, because
// its conversation's cache went cold: a gate standing, an answer re-opening
// through a shim of its own, or a stand-down of a lapsed session. It is a graceful teardown counted as the cold gate's stand-down, the
// one way every such stand-down is made; REASON attributes the kill, and CTX
// is the caller's, whose bound reaches the kill.
func (f *Fleet) standDownForColdRead(ctx context.Context, ws ids.WorkspaceID, session *live, reason string) error {
	return f.teardown(shimlife.WithStandDown(ctx, shimlife.StandDownColdGate), ws, session, false, reason)
}

// standDownAtGate stands down the shim a standing cold gate leaves held with no
// session, keeping the gate. A shim a session runs on, a gate an answer has
// taken (its resume runs through this shim), and a workspace with no gate or no
// shim are left alone: each is checked under the fleet's lock in the same step
// that takes the shim out of the map.
//
// WHAT A GATE KEEPS OF ITS SHIM OUTLIVES WHOEVER RAISED THE GATE, as its record
// does (recordGate): on the caller's context the stand-down's kill escalated to
// SIGKILL inside its grace (2026-11-17 14:01:58, resizable-sidebar-sections:
// "context canceled"). The kill bounds itself with its grace.
func (f *Fleet) standDownAtGate(ctx context.Context, ws ids.WorkspaceID) {
	ctx = context.WithoutCancel(ctx)
	log := f.logFor(ctx, ws)
	f.mu.Lock()
	gate, gated := f.coldGates[ws]
	session, held := f.sessions[ws]
	switch {
	case !gated || gate.answering:
		f.mu.Unlock()
		log.Debug(opColdGate, "no unanswered cold gate stands; the shim is not stood down", dlog.Context{"gated": gated})
		return
	case !held || session.sessionStarted:
		f.mu.Unlock()
		log.Debug(opColdGate, "the gate holds no idle shim to stand down", dlog.Context{"held": held})
		return
	}
	f.removeStoodDownLocked(ws)
	f.mu.Unlock()
	if err := f.standDownForColdRead(ctx, ws, session, "the workspace stands at its cold gate, which runs no shim until it is answered"); err != nil {
		log.Error(opColdGate, "the cold gate's shim could not be stood down", dlog.Context{"cause": err.Error()})
		return
	}
	log.Info(opColdGate, "stood the cold gate's shim down; the gate stands until it is answered", nil)
}

// heldForAnswer answers the shim an answered gate's resume runs through: the
// one still held at the gate, or one spawned for the answer, held with no
// session. It runs under the workspace's start gate, so no other start spawns
// beside it, and leaves the taken gate standing: only the resume's outcome
// retires it or raises it again.
func (f *Fleet) heldForAnswer(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, record wsm.Workspace, previous wsm.Session, resume ColdResume) (*live, error) {
	gate := f.startGate(ws)
	gate.Lock()
	defer gate.Unlock()
	if held, ok := f.idleHeldForAnswer(ws); ok {
		return held, nil
	}
	if err := f.standDownRunningForAnswer(ctx, log, ws); err != nil {
		return nil, fmt.Errorf("re-open session for %q: %w", ws, err)
	}
	src := source{VendorSessionID: resume.VendorSessionID, ColdRemediation: resume.Remediation}.withRecord(record)
	log.Info(opColdGate, "the answered gate has no shim; spawning the one its resume runs through", dlog.Context{"vendor_session_id": resume.VendorSessionID})
	held, err := f.spawnAtGate(ctx, log, ws, record, previous, src, "AnswerColdGate")
	var refusal *Refusal
	if err != nil && !errors.As(err, &refusal) {
		return nil, fmt.Errorf("re-open session for %q: %w", ws, err)
	}
	return held, err
}

// ErrGateOverBusySession is an answer to a gate standing over a session that
// still runs work: standing it down would kill that work, so the answer fails
// and the gate stands again for the user to answer once the work is done.
var ErrGateOverBusySession = errors.New("workspace: the cold gate stands over a session still running work")

// standDownRunningForAnswer stands down the session the fleet still runs under
// an answered gate, so the answer's spawn starts from no shim at all.
//
// A GATE MAY STAND OVER A RUNNING SESSION. A gate raised from the shim's
// projection leaves a running session to its park, and the park is not taken
// while the session's own bring-up holds it up (wsm.Session.BringUpHold). An
// answer then found no idle shim, probed, met the shim this daemon's own
// supervisor still held, and was refused lock_held six times in 41 seconds
// (2026-12-03 18:11:40, child-landed-after-deploy, shim pid 91550). The gate
// says the conversation is re-opened with its remediation, which the shim runs
// inside StartSession, so the answer stands the running session down as the
// park would have, and the spawn below re-opens it.
func (f *Fleet) standDownRunningForAnswer(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID) error {
	// THE CALLER HOLDS THE WORKSPACE'S START GATE and a standing gate refuses
	// every prompt, so no session comes up and no turn starts between this
	// judgment and the stand-down below.
	if f.busy(ws) {
		blockers := strings.Join(f.Blockers(ws), ", ")
		log.Error(opColdGate, "the answered gate stands over a session still running work; it is not stood down", dlog.Context{
			"blockers": blockers,
		})
		return fmt.Errorf("%w (%s)", ErrGateOverBusySession, blockers)
	}
	f.mu.Lock()
	session, held := f.sessions[ws]
	if !held || !session.sessionStarted {
		f.mu.Unlock()
		return nil
	}
	f.removeStoodDownLocked(ws)
	f.mu.Unlock()
	if err := f.standDownForColdRead(context.WithoutCancel(ctx), ws, session,
		"the answered cold gate re-opens its conversation through a shim of its own"); err != nil {
		log.Error(opColdGate, "the session the answered gate stands over could not be stood down", dlog.Context{
			"shim_pid": session.client.PID(), "cause": err.Error(),
		})
		return fmt.Errorf("stand down the session the answered gate stands over: %w", err)
	}
	log.Info(opColdGate, "stood down the session the answered gate stands over; its resume spawns the shim it runs through",
		dlog.Context{"shim_pid": session.client.PID()})
	return nil
}

// spawnAtGate spawns the shim a standing gate's conversation is resumed
// through, held with no session, under the workspace's start gate (the
// caller holds it). VERB names the act for a refusal: a shim that already runs
// a session on the conversation leaves the gate nothing to resume.
func (f *Fleet) spawnAtGate(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, record wsm.Workspace, previous wsm.Session, src source, verb string) (*live, error) {
	configDir := accountRootFor(f.deps.Accounts, record.Dir, previous)
	hostSessionID := previous.HostSessionID
	if hostSessionID == "" {
		hostSessionID = wsm.NewHostSessionID()
	}
	client, path, err := f.reuseOrBringUp(ctx, stampSession(log, hostSessionID), ws, record.Dir, f.deps.SocketPath(ws), configDir, hostSessionID, src)
	if err != nil {
		return nil, fmt.Errorf("bring up the shim the cold gate's conversation resumes through: %w", err)
	}
	if path == pathAdopted {
		// A SHIM ALREADY RUNS A SESSION ON THIS CONVERSATION: there is nothing
		// cold left to resume, and a resume would be refused already_started.
		return nil, refuse(log, verb, ArmNoSession,
			fmt.Sprintf("a running shim already holds workspace %q's session; its cold gate has nothing to re-open", ws), false)
	}
	held, ok := f.idleHeldForAnswer(ws)
	if !ok || held.client != client {
		return nil, ErrShimTaken
	}
	return held, nil
}

// idleHeldForAnswer answers the shim held for WS with no session on it and a
// live process, as a copy of its entry.
func (f *Fleet) idleHeldForAnswer(ws ids.WorkspaceID) (*live, bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	session, ok := f.sessions[ws]
	if !ok || session.sessionStarted {
		return nil, false
	}
	if !session.held() {
		return nil, false
	}
	held := *session
	return &held, true
}

// remediationName names REMEDIATION for a record.
func remediationName(remediation *conversationv1.SessionColdRemediation) string {
	switch remediation.GetRemediation().(type) {
	case *conversationv1.SessionColdRemediation_Pay:
		return "pay"
	case *conversationv1.SessionColdRemediation_Clear:
		return "clear"
	case *conversationv1.SessionColdRemediation_Compact:
		return "compact"
	default:
		return "none"
	}
}
