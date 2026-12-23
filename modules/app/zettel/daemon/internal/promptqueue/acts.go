package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"slices"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/holdfold"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/sessioncommand"
	"zettel/daemon/internal/wsm"
)

// SubmitSessionAct sends a session act down the ONE delivery path, so it cannot
// overtake a prompt the user already queued: a model change that jumped the
// queue would run the queued prompt on a model the user did not choose for it.
// The one exception is a permission-mode change, which bypasses the queue and
// every hold (below).
//
// AN ACT THAT MUST WAIT IS A HELD ENTRY, EXACTLY AS A PROMPT IS (owner rule,
// 2026-09-30): durable, on the tray, in first-in-first-out order with the
// prompts around it, and never classified. A context cut is held as the prompt
// whose text is the command (deliver runs it as the cut); a model or
// permission-mode change is held with its act (wsm.HeldAct). It used to wait
// in process memory instead: invisible on the tray, lost to a restart, and
// run AHEAD of every prompt held before it (2026-09-30: a /compact typed during
// a turn never appeared as queued).
//
// THE DECISION IS TAKEN UNDER THE DELIVERY LOCK, the lock a turn end pops
// under, so an act can neither start beside a turn that begins in the instant
// after the check nor be missed by a turn end that pops in that instant.
//
// AN AWAITED ACT (Act.AwaitApplied) answers once the session has applied it:
// it names its own turn, and its wait is registered before it can be held, so
// a delivery in the instant after the hold cannot be missed (actwait.go).
func (q *queue) SubmitSessionAct(ctx context.Context, ws ids.WorkspaceID, act Act) error {
	log, err := q.logger(ctx, ws)
	if err != nil {
		return err
	}
	log = log.With(dlog.Context{"act": act.Kind, "value": act.Value})
	if !act.AwaitApplied {
		_, err := q.submitSessionAct(ctx, ws, act, log)
		return err
	}
	turn := act.Turn
	if turn == "" {
		turn = wsm.NewTurnID()
	}
	act.Turn = turn
	answer := q.actWaits.await(act.Turn)
	held, err := q.submitSessionAct(ctx, ws, act, log)
	if err != nil || !held {
		q.actWaits.forget(act.Turn)
		return err
	}
	return q.awaitApplied(ctx, act.Turn, answer, log)
}

// submitSessionAct is SubmitSessionAct's one delivery decision, answering
// whether the act was held rather than applied (or refused) at once.
func (q *queue) submitSessionAct(ctx context.Context, ws ids.WorkspaceID, act Act, log dlog.Logger) (bool, error) {
	if !slices.Contains(actKinds, act.Kind) {
		log.Error(opAct, "the act names a kind the one delivery path does not carry", nil)
		return false, fmt.Errorf("session act %q on %q is not a kind the queue carries", act.Kind, ws)
	}

	if act.Turn != "" {
		if watcher, ok := q.deps.Watcher(ws); ok {
			if running := watcher.TurnInFlight(); running != nil && *running == act.Turn {
				q.logRepeatedStart(log, "session_act", act.Turn)
				return false, nil
			}
		}
	}

	// A CONTEXT CUT IS A TURN, AND IT MEETS THE SESSION AS A PROMPT DOES: a
	// standing cold gate refuses it by the gate's own name, and a session that
	// does not serve yet holds it until the session comes up (Submit). It used
	// to go to the shim regardless, where its StartTurn waited for a main
	// watch that a failed start never opens: on 2026-10-20 a /compact sent to
	// a session whose start had timed out held the workspace's one shim call
	// with no end, and every stop and restart after it waited behind it.
	cut := act.Kind == ActClear || act.Kind == ActCompact
	if cut {
		if err := q.refuseAtColdGate(ctx, ws, opAct, "the context cut", log); err != nil {
			return false, err
		}
	}

	d := q.lockDelivery(ws)
	defer d.unlock()

	// A WORKSPACE MOVED OFF THIS DAEMON TAKES NO ACT HERE (movedAway): held,
	// it would be run by no daemon, and with the shim handed over it would
	// start a revival the successor's ownership refuses. This is decided
	// before the shim is looked for: in a deploy's handover an enqueue compaction
	// reached the outgoing daemon after its handover, found no shim, and
	// recorded a failed revival for a workspace the successor served.
	if q.movedAway(ws) {
		log.Log(refusalLevel(ctx, dlog.LevelInfo), opAct, logsite.Msg("the workspace was moved off this daemon; the act is refused so it is asked of the daemon it moved to"), nil)
		return false, fmt.Errorf("session act %q on %q: %w", act.Kind, ws, bounce.ErrMovedAway)
	}

	// AN ACT WITH NO SHIM IS ITS SESSION'S REVIVAL, WHATEVER ITS KIND, exactly
	// as a prompt is (Submit): a hibernated session is idle, not dead. It is
	// held, as a prompt would be, and the shim started for it; the session
	// coming up delivers it. Before 2026-11-09 only the picks took this path
	// (owner request, 2026-10-29), and a /compact sent to a hibernated
	// workspace was refused `no_session` and never woke it.
	if _, shim := q.deps.Client(ws); !shim {
		return true, q.holdActForRevival(ctx, ws, act, cut, log)
	}

	// A PERMISSION-MODE CHANGE NEVER WAITS: unlike a model or effort change it
	// alters nothing a queued prompt was composed against, so it goes to the
	// shim at once, ahead of a running turn, a standing hold, and every held
	// entry, and is never held or classified.
	if act.Kind == ActSetPermissionMode {
		return q.runActNow(ctx, d, act, log)
	}

	if cut {
		if _, why, waiting := q.sessionWait(ws); waiting {
			kind := wsm.HoldReconnect
			sub := heldActSubmission(ws, act)
			if _, err := q.hold(ctx, sub, "", &leaseHold{kind: kind}, log); err != nil {
				return false, err
			}
			log.Info(opAct, "the workspace's session does not serve yet; the context cut is held until it comes up",
				dlog.Context{"held_turn": string(sub.Turn), "hold": kind.String(), "why": why})
			return true, nil
		}
	}

	running, ahead, err := q.whatIsAhead(ctx, d, log)
	if err != nil {
		log.Error(opAct, "could not tell whether anything is ahead of the act",
			dlog.Context{"cause": err.Error()})
		return false, err
	}
	if !ahead {
		return q.runActNow(ctx, d, act, log)
	}
	sub := heldActSubmission(ws, act)
	if _, err := q.hold(ctx, sub, running, nil, log); err != nil {
		return false, err
	}
	log.Info(opAct, "the act is held behind the work already in the path, in order with the prompts around it",
		dlog.Context{"held_turn": string(sub.Turn), "running_turn": string(running)})
	return true, nil
}

// holdActForRevival holds an act whose workspace has no shim under the
// reconnect hold and starts the shim for it, off the request path
// (reviveInBackground); the session coming up delivers it in order with the
// prompts around it. A context cut starts the session as a prompt does, since
// it IS a turn; a pick starts it as a settings start, stood down on the switch
// away unless a turn runs meanwhile. A standing cold gate refuses the act by
// the gate's own name, and a queue with no revival wired, a workspace that
// cannot come back, refuses it as no_session (noSession). The caller holds the delivery
// lock.
func (q *queue) holdActForRevival(ctx context.Context, ws ids.WorkspaceID, act Act, cut bool, log dlog.Logger) error {
	if q.deps.Revive == nil {
		log.Log(refusalLevel(ctx, dlog.LevelWarn), opAct, logsite.Msg("the workspace has no session to act on and none can be started"), dlog.Context{"cause": causeNoRevival})
		return noSession(causeNoRevival)
	}
	if err := q.refuseAtColdGate(ctx, ws, opAct, "the act", log); err != nil {
		return err
	}
	sub := heldActSubmission(ws, act)
	cause, status := revivalSettings, footer.ActPrompt
	if cut {
		// A CONTEXT CUT IS A TURN, and the status spells it as the cut it
		// carries from the moment it is accepted.
		command, _ := contextCutCommand(act.Kind)
		cause, status = revivalLoad, footerAct(command)
	}
	if _, err := q.holdAndRevive(ctx, sub, cause, status, log); err != nil {
		return err
	}
	log.Info(opAct, "the workspace has no shim; the act is held and the shim started for it",
		dlog.Context{"held_turn": string(sub.Turn), "cut": cut})
	return nil
}

// heldActSubmission is the held entry an act that must wait becomes: a
// context cut as the prompt whose text is the command, any other act as an
// entry carrying the act and shown as its slash-command form.
func heldActSubmission(ws ids.WorkspaceID, act Act) Submission {
	turn := act.Turn
	if turn == "" {
		turn = wsm.NewTurnID()
	}
	origin := act.Origin
	if origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED {
		origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT
	}
	sub := Submission{WS: ws, Turn: turn, Origin: origin}
	switch act.Kind {
	case ActClear, ActCompact:
		_, literal := contextCutCommand(act.Kind)
		sub.Said = saidOf(joinArg(literal, act.Value))
	case ActSetModel:
		sub.Act = &wsm.HeldAct{Kind: wsm.ActModel, Value: act.Value}
		sub.Said = saidOf(joinArg("/model", act.Value))
	case ActSetPermissionMode:
		sub.Act = &wsm.HeldAct{Kind: wsm.ActPermissionMode, Value: act.Value}
		sub.Said = saidOf("permission mode: " + act.Value)
	}
	return sub
}

// actOfHeld is the act a held entry carrying one runs as.
func actOfHeld(sub Submission) Act {
	kind := ActSetModel
	if sub.Act.Kind == wsm.ActPermissionMode {
		kind = ActSetPermissionMode
	}
	return Act{Kind: kind, Value: sub.Act.Value, Turn: sub.Turn, Origin: sub.Origin}
}

// joinArg is a command literal with its argument, when it has one.
func joinArg(literal, arg string) string {
	if arg == "" {
		return literal
	}
	return literal + " " + arg
}

// saidOf is a text-only submission.
func saidOf(text string) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{Content: &conversationv1.UserContent{
		Blocks: []*conversationv1.UserContentBlock{{
			Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
		}},
	}}
}

// whatIsAhead reports whether anything stands ahead of a new act -- a bounce
// draining, a shim call in flight, a turn running (or a context cut recorded
// as the running turn), or a held entry -- and the running turn when one is.
// The caller holds the delivery lock (d).
func (q *queue) whatIsAhead(ctx context.Context, d *delivery, log dlog.Logger) (ids.TurnID, bool, error) {
	ws := d.ws
	// A SHIM CALL IN FLIGHT IS AHEAD: the act is held behind it, and the
	// call's settle delivers it in order (call.go).
	if call, ok := q.standingCall(ws); ok {
		q.deferToCall(d, log, "session act")
		if call.opensTurn {
			return call.turn, true, nil
		}
		return "", true, nil
	}
	running, _ := q.runningTurn(ws)
	// A BOUNCE IS AHEAD OF EVERYTHING: the act applies to the new shim.
	if q.isDraining(ws) || running != "" {
		return running, true, nil
	}
	standing, err := q.deps.DB.HeldPrompts(ctx, ws)
	if err != nil {
		return "", false, fmt.Errorf("read the holds for %q: %w", ws, err)
	}
	return "", len(standing) > 0, nil
}

// runActNow runs ACT, which nothing stands ahead of, against the shim now
// (runAct), answering whether it was held rather than applied.
//
// AN ACT THE SHIM COULD NOT TAKE IS HELD FOR THE NEXT SHIM, never refused,
// exactly as a held act is (deliver) and as a prompt is (holdForReconnect):
// a stand-down this daemon ordered under the call, or a shim gone before it
// (actStaysHeld), says nothing about the act, and the session that comes up
// next takes it in order with the prompts around it. It used to be refused:
// a merge's handback restored the workspace's model while the idle park
// stood its shim down, the restore was refused, and the handback turn ran on
// the merge queue's model (2026-12-05).
func (q *queue) runActNow(ctx context.Context, d *delivery, act Act, log dlog.Logger) (bool, error) {
	err := q.runAct(ctx, d, act, nil, log)
	if !actStaysHeld(err) {
		return false, err
	}
	if _, herr := q.holdActForReconnect(ctx, heldActSubmission(d.ws, act), err, log); herr != nil {
		return false, herr
	}
	return true, nil
}

// holdActForReconnect holds SUB, a session act the shim could not take for
// CAUSE (actStaysHeld), under the reconnect hold (holdUntilReconnect), so the
// session's next coming up applies it. An awaited act's wait stands: the act
// is not applied yet, and its delivery answers it.
func (q *queue) holdActForReconnect(ctx context.Context, sub Submission, cause error, log dlog.Logger) (Disposition, error) {
	disposition, err := q.holdUntilReconnect(ctx, sub, log)
	if err != nil {
		return Disposition{}, errors.Join(cause, err)
	}
	log.Info(opAct, "the shim could not take the act; it is held until the session comes up again",
		dlog.Context{"held_turn": string(sub.Turn), "cause": cause.Error()})
	return disposition, nil
}

// runAct performs one act against the shim now, with the delivery lock
// released for the call (call.go). CLAIMS are the holds the act is delivered
// from.
func (q *queue) runAct(ctx context.Context, d *delivery, act Act, claims []ids.TurnID, log dlog.Logger) error {
	ws := d.ws
	sender, ok := q.deps.Client(ws)
	if !ok {
		log.Log(refusalLevel(ctx, dlog.LevelWarn), opAct, logsite.Msg("the workspace has no session to act on"), dlog.Context{"cause": causeShimGone})
		return noSession(causeShimGone)
	}

	switch act.Kind {
	case ActSetModel:
		log.Debug("daemon.promptqueue.disposition_decision", "selected a prompt disposition branch: case ActSetModel", dlog.Context{"function": "queue", "branch": "case ActSetModel"})
		var err error
		d.outside(shimCall{what: "session_act", turn: act.Turn, holds: claims}, log, func() {
			err = sender.SetModel(ctx, act.Value)
		})
		if errors.Is(err, ErrShimStoodDown) {
			log.Info(opAct, "this daemon stood the shim down under the model change; the model was not changed", dlog.Context{"model": act.Value, "cause": err.Error()})
			return fmt.Errorf("set model on %q: %w", ws, err)
		}
		if err != nil {
			log.Error(opAct, "the model change failed", dlog.Context{"model": act.Value, "cause": err.Error()})
			return fmt.Errorf("set model on %q: %w", ws, err)
		}
	case ActSetPermissionMode:
		log.Debug("daemon.promptqueue.disposition_decision", "selected a prompt disposition branch: case ActSetPermissionMode", dlog.Context{"function": "queue", "branch": "case ActSetPermissionMode"})
		var err error
		d.outside(shimCall{what: "session_act", turn: act.Turn, holds: claims}, log, func() {
			err = sender.SetPermissionMode(ctx, act.Value)
		})
		if errors.Is(err, ErrShimStoodDown) {
			log.Info(opAct, "this daemon stood the shim down under the permission-mode change; the mode was not changed", dlog.Context{"cause": err.Error()})
			return fmt.Errorf("set permission mode on %q: %w", ws, err)
		}
		if err != nil {
			log.Error(opAct, "the shim refused the permission-mode change", dlog.Context{"cause": err.Error()})
			return fmt.Errorf("set permission mode on %q: %w", ws, err)
		}
	case ActClear, ActCompact:
		log.Debug("daemon.promptqueue.disposition_decision", "selected a prompt disposition branch: case ActClear, ActCompact", dlog.Context{"function": "queue", "branch": "case ActClear, ActCompact"})
		if err := q.runContextCut(ctx, d, act, sender, claims, log); err != nil {
			return err
		}
	}
	log.Info(opAct, "the session act was delivered", nil)
	return nil
}

// runContextCut delivers /clear or /compact as a turn — the vendor's own CLI
// answers the command — and marks the running turn UNINTERRUPTIBLE, which is
// the classification a prompt arriving behind it earns. Its StartTurn is made
// with the delivery lock released (call.go); the running-cut record is the
// claim a prompt submitted meanwhile is held behind.
func (q *queue) runContextCut(ctx context.Context, d *delivery, act Act, sender Sender, claims []ids.TurnID, log dlog.Logger) error {
	ws := d.ws
	command, literal := contextCutCommand(act.Kind)
	text := literal
	if act.Value != "" {
		text = literal + " " + act.Value
	}
	origin := act.Origin
	if origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED {
		origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT
	}
	said := &conversationv1.UserSaid{Content: &conversationv1.UserContent{
		Blocks: []*conversationv1.UserContentBlock{{
			Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
		}},
	}}

	turn := act.Turn
	if turn == "" {
		turn = wsm.NewTurnID()
	}
	record := wsm.Turn{ID: turn, Workspace: ws, Text: text, Origin: origin.String(), StartedAt: q.deps.Now()}
	if err := q.recordTurn(ctx, record, log); err != nil {
		log.Error(opAct, "could not record the context cut's turn", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("record the context cut on %q: %w", ws, err)
	}

	q.mu.Lock()
	state, ok := q.states[ws]
	if !ok {
		state = &wsState{}
		q.states[ws] = state
	}
	state.cut = &runningCut{turn: turn, command: command}
	q.mu.Unlock()

	// THE FOOTER IS TOLD WHAT THE TURN CARRIES, BEFORE THE TURN EXISTS. Nothing
	// on the shim's streams states it — the first frame of a turn is an
	// activity, by which time the status is already past `submitting` — so a
	// /clear or a compaction draws as thinking·submitting rather than as
	// clearing or compacting unless the daemon says which it is.
	started := &footer.TurnStarted{ID: turn, At: q.deps.Now(), Act: footerAct(command)}
	q.deps.Footer.SetTurn(ws, started)
	q.deps.Sidebar.SetTurn(ws, started)

	// A CONTEXT CUT IS REFLECTED IN THE FEED THE INSTANT IT IS ACCEPTED, before
	// the shim is asked. A /clear draws its cleared divider now — the red bar and
	// the cleared feed appear immediately, and the shim's later ContextCut
	// confirms that SAME divider with its "context cleared" subtext. Neither
	// directive draws a user-prompt bubble: they are directives, not
	// conversational prompts, and their only visible outcome is the bar.
	switch command {
	case conversationv1.SessionCommand_SESSION_COMMAND_CLEAR:
		q.deps.Feed.OnClearReceived(ws, turn)
	case conversationv1.SessionCommand_SESSION_COMMAND_COMPACT:
		q.deps.Feed.OnCompactReceived(ws, turn)
	}

	// The watcher learns the cut's turn before the shim does, for the reason
	// deliverToSession states: a terminal can beat StartTurn's response back.
	watcher, watching := q.deps.Watcher(ws)
	if watching {
		watcher.OnTurnOpening(ws, turn)
	}
	var success *shimv1.StartTurnSuccess
	var err error
	d.outside(shimCall{what: "context_cut", turn: turn, opensTurn: true, holds: claims}, log, func() {
		// A CONTEXT CUT IS THE SESSION'S OWN ACT: no agent sent it.
		success, err = sender.StartTurn(ctx, turn, said, origin, nil)
	})
	if err != nil {
		if watching {
			watcher.OnTurnOpenFailed(ws, turn)
		}
		// The optimistic divider promised a cut the shim refused; retire it so the
		// feed recovers to exactly what it showed before.
		q.deps.Feed.OnContextCutAborted(ws, turn)
		q.deps.Footer.SetTurn(ws, nil)
		q.deps.Sidebar.SetTurn(ws, nil)
		q.retireCut(ws)
		log.Error(opAct, "the shim refused the context cut", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("deliver the context cut on %q: %w", ws, err)
	}
	q.ackTurn(ws)
	// The cut IS a turn, so the watcher is handed it like any other. It earns
	// NO mirrored user-prompt row: a recognized command earns no user message,
	// and the cut's visible outcome is the separation row the feed resolver
	// draws at EXECUTION time.
	if watching {
		handOver(ws, success, watcher)
	}
	log.Debug(opAct, "the context cut is running and the turn is uninterruptible",
		dlog.Context{"turn": string(turn), "command": command.String()})
	return nil
}

// footerAct names the footer's spelling of a context cut, so the strip draws
// `clearing` or `compacting` rather than the ordinary submit.
func footerAct(command conversationv1.SessionCommand) footer.SessionAct {
	switch command {
	case conversationv1.SessionCommand_SESSION_COMMAND_CLEAR:
		return footer.ActClear
	case conversationv1.SessionCommand_SESSION_COMMAND_COMPACT:
		return footer.ActCompact
	default:
		return footer.ActPrompt
	}
}

// retireCut releases the running-cut record a context cut set.
func (q *queue) retireCut(ws ids.WorkspaceID) {
	q.mu.Lock()
	defer q.mu.Unlock()
	if state, ok := q.states[ws]; ok {
		state.cut = nil
	}
}

// retireCutIf retires the running-cut record when TURN is the cut's own turn,
// and records the retirement on LOG. Every close of a turn row comes through
// turnclose.go's door, and the door calls this, so the record's lifetime is
// its turn's: a /compact whose turn was closed as an orphan by a teardown or a
// boot reconciliation, never reaching OnTurnEnded, cannot leave the queue
// holding every later prompt behind an act that is no longer running.
//
// LOG is resolved only when a cut is retired: the door's orphan closes run
// at teardown and boot, where resolving a workspace for nothing is a record
// with nothing to say.
func (q *queue) retireCutIf(ws ids.WorkspaceID, turn ids.TurnID, log func() (dlog.Logger, bool)) {
	q.mu.Lock()
	state, ok := q.states[ws]
	if !ok || state.cut == nil || state.cut.turn != turn {
		q.mu.Unlock()
		return
	}
	cut := *state.cut
	state.cut = nil
	q.mu.Unlock()
	logger, ok := log()
	if !ok {
		return
	}
	logger.Info(opAct, "the session act's turn closed; the queue no longer holds prompts behind it", dlog.Context{
		"session_act_turn": string(cut.turn), "session_act": cut.command.String(),
	})
}

// workspaceLog answers a lazy resolution of a workspace's logger for
// retireCutIf. A workspace that cannot be resolved is recorded at ERROR by
// q.logger itself.
func (q *queue) workspaceLog(ctx context.Context, ws ids.WorkspaceID) func() (dlog.Logger, bool) {
	return func() (dlog.Logger, bool) {
		log, err := q.logger(ctx, ws)
		return log, err == nil
	}
}

// contextCutOf reports whether a session-addressed submission's text IS a
// context cut, and which, with its argument. A bubble-addressed prompt goes to
// a subagent's own composer and is never a session act.
func contextCutOf(sub Submission) (conversationv1.SessionCommand, string, bool) {
	return holdfold.ContextCut(sub.Target, sub.Said)
}

// actKindOf names the act kind a context-cut command is carried as.
func actKindOf(command conversationv1.SessionCommand) string {
	if command == conversationv1.SessionCommand_SESSION_COMMAND_COMPACT {
		return ActCompact
	}
	return ActClear
}

// contextCutCommand names the session command an act kind is, and the literal
// the vendor's CLI answers.
func contextCutCommand(kind string) (conversationv1.SessionCommand, string) {
	command := conversationv1.SessionCommand_SESSION_COMMAND_CLEAR
	if kind == ActCompact {
		command = conversationv1.SessionCommand_SESSION_COMMAND_COMPACT
	}
	return command, sessioncommand.Literal(command)
}
