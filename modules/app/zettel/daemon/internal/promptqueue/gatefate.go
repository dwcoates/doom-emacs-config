package promptqueue

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// A PROMPT IS HELD FOR A COLD GATE IF AND ONLY IF THE GATE STANDS (owner
// ruling, 2026-12-22; docs/protobuf-design/cold-gate-answer-holds.md). No
// stored hold says "cold gate": a prompt at a parked session waits on the
// session (wsm.HoldReconnect), as any prompt whose session is not up does, and
// is DRAWN at the gate exactly while the gate stands (publishTray). So a gate
// that is gone, however it went, holds nothing: what waited is delivered once
// the session is up, and nothing here asks how the gate went.
//
// THE ONE EXCEPTION IS CLEAR, the gate's big red button: it DISCARDS what
// waits, before the session is brought back. The gate's answer calls
// ColdGateAnswered before it starts the re-open, and the re-open is the only
// thing that raises the session-up release, so a discarded prompt is never
// delivered by the release the answer itself causes.

// GateFate is what a cold gate's answer does to the prompts held at it.
type GateFate int

// The fates.
const (
	// GateDiscard discards them (the clear answer).
	GateDiscard GateFate = iota + 1
	// GateSend sends them once the remediated session is up (the pay and
	// compact answers).
	GateSend
)

// String names a fate, for logs.
func (f GateFate) String() string {
	switch f {
	case GateDiscard:
		return "discard"
	case GateSend:
		return "send"
	default:
		return fmt.Sprintf("gate_fate(%d)", int(f))
	}
}

// tombstoneCleared retires a prompt held at a cold gate the user answered with
// clear.
const tombstoneCleared = "cleared_at_cold_gate"

const opColdGate = "daemon.promptqueue.cold_gate_answered"

// ColdGateAnswered implements Queue.
func (q *queue) ColdGateAnswered(ctx context.Context, ws ids.WorkspaceID, fate GateFate) error {
	log, err := q.logger(ctx, ws)
	if err != nil {
		return err
	}
	log = log.With(dlog.Context{"fate": fate.String()})
	d := q.lockDelivery(ws)
	defer d.unlock()
	// THE ANSWER ENDS THE ARRIVAL WAITS AT THE GATE (arrival.go), whatever
	// its fate: each then waits on the session the answer brings up.
	defer q.driveArrivalsLocked(ctx, d, arrivalGateAnswered, log)

	switch fate {
	case GateDiscard:
		return q.discardAtGate(ctx, d, log)
	case GateSend:
		log.Info(opColdGate, "the prompts waiting at the cold gate are sent once the remediated session is up", nil)
		// The answer has taken the gate, so the tray draws them waiting on the
		// session now.
		return q.pushTray(ctx, ws, log)
	default:
		log.Error(opColdGate, "the cold gate's answer named no fate for its held prompts", dlog.Context{
			"invariant_violation": "GateFate is not one of the declared fates",
			"remediation":         "map every AnswerColdGate arm to a GateFate",
		})
		return fmt.Errorf("cold gate answer on %q: unknown fate %s", ws, fate)
	}
}

// discardAtGate retires every prompt waiting on the session at the gate, in one
// store write, ALL OR NOTHING: a clear that discarded some of them and left
// others would send the rest into the cleared session.
func (q *queue) discardAtGate(ctx context.Context, d *delivery, log dlog.Logger) error {
	standing, err := q.deps.DB.HeldPrompts(ctx, d.ws)
	if err != nil {
		log.Error(opColdGate, "the prompts held at the cold gate could not be read; the clear is refused", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("read the holds for %q: %w", d.ws, err)
	}
	var at []wsm.HeldPrompt
	for _, h := range standing {
		if standingSessionHold(h) {
			at = append(at, h)
		}
	}
	if len(at) == 0 {
		log.Info(opColdGate, "no prompt is held at the cold gate; the clear has nothing to discard", nil)
		return nil
	}
	turns := make([]ids.TurnID, len(at))
	for i, h := range at {
		turns[i] = h.Turn
	}
	if err := q.retireHolds(ctx, turns, wsm.Tombstone{Kind: tombstoneCleared, At: q.deps.Now()}); err != nil {
		log.Error(opColdGate, "the prompts held at the cold gate could not be discarded; the clear is refused", dlog.Context{
			"held": len(turns), "cause": err.Error(),
		})
		return fmt.Errorf("discard the holds at the cold gate of %q: %w", d.ws, err)
	}
	for _, turn := range turns {
		q.clearHeadIf(d.ws, turn)
		q.retireEditIf(ctx, d, turn, tombstoneCleared, log)
	}
	log.Info(opColdGate, "the clear discarded the prompts held at the cold gate", dlog.Context{"discarded": len(turns)})
	return q.pushTray(ctx, d.ws, log)
}
