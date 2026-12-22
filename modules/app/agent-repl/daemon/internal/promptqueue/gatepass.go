package promptqueue

import (
	"context"
	"fmt"
	"slices"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/promptorigin"
	"agent-repld/internal/wsm"
)

// AN AGENT'S PROMPT PASSES THE COLD GATE IT WAITS AT (owner ruling,
// 2026-11-25: "an attempt to reopen a workspace and send it a prompt should
// do two things automatically: immediately compact the workspace with Haiku,
// and queue the prompt sent as a held prompt for after compaction").
//
// A prompt another workspace's agent sent (PROMPT_ORIGIN_AGENT_SENT) that
// meets a standing cold gate waits there under wsm.WaitColdGate, and the SAME
// step that records that wait starts the gate's pass: the daemon does on the
// sender's behalf exactly what `workspace pass-gate` does, through the one
// compaction path (Deps.GatePass, workspace.Verbs.PassColdGateForPrompts):
// Haiku, the whole context, the prompts the user left held at the gate kept
// for the user. The gate's answer then drives the wait (arrivalGateAnswered),
// and the session the compaction brings up delivers it.
//
// THE FIRST PROMPT OF A WORKSPACE AN AGENT CREATED PASSES THE GATE TOO. It is
// that agent's prompt, though it travels under PROMPT_ORIGIN_WORKSPACE_CREATED,
// which a user's create shares, so who created the workspace is read off its
// record (wsm.Workspace.RequestedBy: the creating agent's workspace, nil for
// the user's own create, which waits for the user as before). It is HELD at
// the gate, as every create prompt is, and the daemon passes the gate for it
// wherever it comes to stand there: the tray's publish, a gate raised over a
// hold already stamped, a lease change, and the boot.
//
// THE PASS IS STRUCTURAL, NOT TIMED. The wait is recorded and the pass is
// raised under the workspace's delivery lock, in one step, so there is no
// instant at which an agent's prompt waits at the gate with no pass running;
// a second prompt arriving while one runs finds it raised and joins it, so
// two prompts start one compaction.
//
// EACH PROMPT PASSES THE GATE AT MOST ONCE. A pass that fails stands the gate
// again (the answer's own re-raise), tells every sender whose prompt waits at
// the gate, and leaves the prompts waiting for the user's answer: a failing
// re-open is never retried in a loop (the merge queue's 2026-11-21 lesson).
//
// WHAT EACH ORIGIN DOES AT A STANDING GATE:
//
//   - an agent's prompt waits at the gate and passes it (passesColdGate);
//   - an agent's create prompt is held at the gate and passes it
//     (passGateForCreatePrompts);
//   - a daemon notice that waits out the gate (waitsOutColdGate) waits there
//     and passes nothing: the daemon composed it, so no one asked to spend;
//   - a prompt the user typed is refused, since the user answers the gate on
//     its card, and paying the cold read or clearing the context stay the
//     user's answers alone.

// opGatePass is every record of a cold gate's pass for an agent's prompt.
const opGatePass = "daemon.promptqueue.gate_pass"

// passesColdGate reports whether a prompt of ORIGIN, arriving at a standing
// cold gate, passes it: only a prompt another workspace's agent sent.
func passesColdGate(origin conversationv1.PromptOrigin) bool {
	return origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT
}

// awaitColdGateLocked records SUB's wait at the standing cold gate, in words
// WHY, and, for a prompt whose origin passes the gate, starts the gate's pass
// in the same step (passGate). The caller holds the delivery lock (d).
func (q *queue) awaitColdGateLocked(ctx context.Context, d *delivery, sub Submission, why string, log dlog.Logger) (Disposition, error) {
	disposition, err := q.awaitArrival(ctx, sub, wsm.WaitColdGate, why, log)
	if err != nil || !passesColdGate(sub.Origin) {
		return disposition, err
	}
	q.passGate(d.ws, sub.Turn, log)
	return disposition, nil
}

// passGate starts the pass of the gate WS stands at for TURN, or joins the one
// running. A turn whose pass already ran starts none.
func (q *queue) passGate(ws ids.WorkspaceID, turn ids.TurnID, log dlog.Logger) {
	fields := dlog.Context{"turn": string(turn)}
	s := q.state(ws)
	q.mu.Lock()
	if _, spent := s.gatePassTurns[turn]; spent && !s.gatePass {
		q.mu.Unlock()
		log.Info(opGatePass, "the prompt's own pass of the cold gate already ran; it waits at the gate for the user's answer", fields)
		return
	}
	if s.gatePassTurns == nil {
		s.gatePassTurns = map[ids.TurnID]struct{}{}
	}
	s.gatePassTurns[turn] = struct{}{}
	running := s.gatePass
	s.gatePass = true
	q.mu.Unlock()
	if running {
		log.Info(opGatePass, "an agent's prompt waits at the cold gate a pass is already compacting; it joins that pass", fields)
		return
	}
	log.Info(opGatePass, "an agent's prompt waits at the cold gate; the gate is passed at once by a Haiku compaction of the whole context", fields)
	q.gatePasses.Add(1)
	inflight.ForWorkspace(string(ws)).Go(func() {
		defer q.gatePasses.Done()
		q.runGatePass(ws, log)
	})
}

// agentCreatePrompts answers the entries of STANDING that are the first prompt
// of a workspace an agent created, waiting on the session, and the
// workspace whose agent created it. The record is read only when a create
// prompt stands there.
func (q *queue) agentCreatePrompts(ctx context.Context, ws ids.WorkspaceID, standing []wsm.HeldPrompt) ([]wsm.HeldPrompt, *ids.WorkspaceID, error) {
	var prompts []wsm.HeldPrompt
	for _, h := range standing {
		if createPromptAtGate(h) {
			prompts = append(prompts, h)
		}
	}
	if len(prompts) == 0 {
		return nil, nil, nil
	}
	record, err := q.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return nil, nil, fmt.Errorf("read who created %q: %w", ws, err)
	}
	if record.RequestedBy == nil {
		return nil, nil, nil
	}
	return prompts, record.RequestedBy, nil
}

// createPromptAtGate reports whether H is a workspace's create prompt standing
// waiting on the session, whoever created the workspace.
func createPromptAtGate(h wsm.HeldPrompt) bool {
	return h.Tombstone == nil && h.Hold != nil && *h.Hold == wsm.HoldReconnect &&
		promptorigin.Named(h.Origin) == conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED
}

// passGateForCreatePrompts passes the cold gate standing on WS for an agent's
// create prompt among STANDING. It does nothing while no gate stands: an
// answered gate already has its compaction or its answer. A failed read is
// recorded here and answered.
func (q *queue) passGateForCreatePrompts(ctx context.Context, ws ids.WorkspaceID, standing []wsm.HeldPrompt, log dlog.Logger) error {
	if _, gate := q.coldGate(ws); gate != GateStanding {
		return nil
	}
	prompts, _, err := q.agentCreatePrompts(ctx, ws, standing)
	if err != nil {
		log.Error(opGatePass, "could not read whether an agent created the workspace; its create prompt's pass of the cold gate is not started", dlog.Context{"cause": err.Error()})
		return err
	}
	for _, h := range prompts {
		q.passGate(ws, h.Turn, log)
	}
	return nil
}

// driveCreatePromptsAtGate is the boot's drive of the create prompts agents'
// workspaces hold at a cold gate: a gate standing is passed, and a workspace
// with no shim has its session revived, whose coming up raises the gate again
// or releases the prompt. Without it, a pass cut by the predecessor's exit
// left the prompt waiting for a user nobody told.
func (q *queue) driveCreatePromptsAtGate(ctx context.Context) error {
	global := q.deps.Log.Global()
	all, err := q.deps.DB.AllHeldPrompts(ctx)
	if err != nil {
		global.Error(opGatePass, "the boot could not read the held prompts; no create prompt at a cold gate is driven", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("drive the create prompts at a cold gate: %w", err)
	}
	seen := map[ids.WorkspaceID]bool{}
	for _, h := range all {
		if createPromptAtGate(h) && !seen[h.Workspace] {
			seen[h.Workspace] = true
			q.driveCreatePrompt(ctx, h.Workspace)
		}
	}
	return nil
}

// driveCreatePrompt is the boot's drive of one workspace's create prompt. Its
// failures are recorded where they happen.
func (q *queue) driveCreatePrompt(ctx context.Context, ws ids.WorkspaceID) {
	log, err := q.logger(ctx, ws)
	if err != nil {
		return
	}
	d := q.lockDelivery(ws)
	defer d.unlock()
	standing, err := q.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		log.Error(opGatePass, "could not read the held prompts; the create prompt at the cold gate is not driven", dlog.Context{"cause": err.Error()})
		return
	}
	prompts, _, err := q.agentCreatePrompts(ctx, ws, standing)
	if err != nil {
		log.Error(opGatePass, "could not read whether an agent created the workspace; its create prompt is not driven", dlog.Context{"cause": err.Error()})
		return
	}
	if len(prompts) == 0 {
		return
	}
	if _, gate := q.coldGate(ws); gate == GateStanding {
		q.passGate(ws, prompts[0].Turn, log)
		return
	}
	if _, shim := q.deps.Client(ws); shim {
		log.Debug(opGatePass, "the workspace has a shim; its session's own edges settle the create prompt", nil)
		return
	}
	log.Info(opGatePass, "an agent's create prompt is held for a cold gate and the workspace has no shim; its session is revived", nil)
	q.reviveForLease(ctx, ws, log)
}

// runGatePass runs the pass of WS's cold gate to its end, off the delivery
// lock: the gate's answer settles the queue's own waits under that lock
// (ColdGateAnswered).
func (q *queue) runGatePass(ws ids.WorkspaceID, log dlog.Logger) {
	up, err := q.deps.GatePass.PassColdGateForPrompts(q.life, ws)
	s := q.state(ws)
	q.mu.Lock()
	s.gatePass = false
	if err == nil {
		// THE GATE IS GONE OR ANSWERED: a turn that meets a gate again meets
		// a new one, which it may pass once.
		s.gatePassTurns = nil
	}
	q.mu.Unlock()
	switch {
	case err != nil:
		log.Error(opGatePass, "the pass of the cold gate an agent's prompt started failed; the prompts wait at the gate for the user's answer", dlog.Context{"cause": err.Error()})
		q.gatePassFailed(ws, err, log)
	case up:
		log.Info(opGatePass, "the pass of the cold gate brought the session up; the prompts that waited at it are delivered as it serves", nil)
	default:
		log.Info(opGatePass, "the pass of the cold gate found no gate to answer or was abandoned; the prompts wait for the gate's next answer", nil)
	}
}

// gatePassFailed puts the prompts the failed pass's answer drove back at the
// gate it stood again, and tells each sender whose prompt waits there.
func (q *queue) gatePassFailed(ws ids.WorkspaceID, cause error, log dlog.Logger) {
	ctx := context.WithoutCancel(q.life)
	d := q.lockDelivery(ws)
	// THE ANSWER DROVE THE WAITS AT THE GATE ON TO THE SESSION it was
	// bringing up; the gate stands again, so they wait at it again.
	q.driveArrivalsLocked(ctx, d, arrivalGateRaised, log)
	senders, err := q.gateSenders(ctx, ws)
	d.unlock()
	if err != nil {
		log.Error(opGatePass, "could not read the prompts waiting at the cold gate; no sender is told the pass failed", dlog.Context{"cause": err.Error()})
		return
	}
	for _, sender := range senders {
		q.deps.GatePass.TellColdGatePassFailed(ctx, sender, ws, cause)
	}
}

// gateSenders answers, once each and in a stable order, the workspaces whose
// agents' prompts wait at WS's cold gate, the creator of a workspace whose
// create prompt is held there among them.
func (q *queue) gateSenders(ctx context.Context, ws ids.WorkspaceID) ([]ids.WorkspaceID, error) {
	waits, err := q.deps.DB.ArrivalWaits(ctx, ws)
	if err != nil {
		return nil, err
	}
	seen := map[ids.WorkspaceID]bool{}
	var senders []ids.WorkspaceID
	for _, w := range waits {
		if w.Reason != wsm.WaitColdGate || w.SentBy == nil || seen[*w.SentBy] {
			continue
		}
		seen[*w.SentBy] = true
		senders = append(senders, *w.SentBy)
	}
	standing, err := q.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		return nil, err
	}
	_, creator, err := q.agentCreatePrompts(ctx, ws, standing)
	if err != nil {
		return nil, err
	}
	if creator != nil && !seen[*creator] {
		senders = append(senders, *creator)
	}
	slices.Sort(senders)
	return senders, nil
}

// forgetGatePass drops TURN from the prompts that passed WS's gate, once it
// was delivered.
func (q *queue) forgetGatePass(ws ids.WorkspaceID, turn ids.TurnID) {
	s := q.state(ws)
	q.mu.Lock()
	delete(s.gatePassTurns, turn)
	q.mu.Unlock()
}
