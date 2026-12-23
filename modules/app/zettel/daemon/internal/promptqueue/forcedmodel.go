package promptqueue

import (
	"context"
	"fmt"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// continueText is the whole of the prompt the daemon sends after a forced
// model change.
const continueText = "continue"

// A MODEL CHANGE THE USER FORCED THROUGH THE TRAY IS FOLLOWED BY A `continue`
// (owner request, 2026-12-01). "Send now" (or the keys that mean it) on a held
// model change interrupts the running turn and applies the model, which leaves
// the work the interrupt cut with no turn to carry it on. The daemon sends the
// agent a `continue` straight after the change, as its own turn, drawn as no
// prompt bubble (PROMPT_ORIGIN_MODEL_CHANGE_CONTINUE, feed.PromptRowHidden).
//
// A change is FORCED when the user pressed "Send now" on it: either it was
// delivered by that press (releaseByDelivery) or the press waited and is
// marked sent now (wsm.SentNow) when the pop delivers it. A change that waited
// its turn in the queue is not, and is followed by nothing.

// forcedModelAct reports whether HELD is a model change the user forced
// through the tray, with PRESSED naming whether the press delivered it itself.
func forcedModelAct(held wsm.HeldPrompt, pressed bool) bool {
	return held.Act != nil && held.Act.Kind == wsm.ActModel && (pressed || held.SentNow != nil)
}

// continueAfterForcedModel starts the daemon's hidden `continue` turn once a
// forced model change HELD has been applied. It answers whether the turn
// started: the caller must then deliver nothing behind it, since the turn is
// running. The caller holds the delivery lock (d).
func (q *queue) continueAfterForcedModel(ctx context.Context, d *delivery, held wsm.HeldPrompt, log dlog.Logger) (bool, error) {
	ws := d.ws
	sender, ok := q.deps.Client(ws)
	if !ok {
		log.Error(opDeliver, "the forced model change was applied but the session has no shim to continue on", dlog.Context{"cause": causeShimGone, "model_turn": string(held.Turn)})
		return false, noSession(causeShimGone)
	}
	watcher, ok := q.deps.Watcher(ws)
	if !ok {
		log.Error(opDeliver, "the forced model change was applied but the session has no watcher to continue on", dlog.Context{"cause": causeNoWatcher, "model_turn": string(held.Turn)})
		return false, noSession(causeNoWatcher)
	}
	sub := Submission{WS: ws, Turn: wsm.NewTurnID(), Said: textSaid(continueText),
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MODEL_CHANGE_CONTINUE}
	disposition, err := q.deliver(ctx, d, sub, sender, watcher, log)
	if err != nil {
		return false, fmt.Errorf("continue after the forced model change on %q: %w", ws, err)
	}
	if !disposition.Delivered {
		log.Error(opDeliver, "the session took no turn for the continue after the forced model change", dlog.Context{"model_turn": string(held.Turn)})
		return false, nil
	}
	log.Info(opDeliver, "continued after the forced model change, with no prompt shown", dlog.Context{"model_turn": string(held.Turn), "turn": string(sub.Turn)})
	return true, nil
}
