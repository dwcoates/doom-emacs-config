package cachelapse

import (
	"context"
	"time"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// A KEEP-ALIVE'S SESSION IS STOOD DOWN ONLY ONCE THE VENDOR HAS ANSWERED IT
// (owner request, 2026-10-29). The stand-down used to be asked the moment the
// shim said the keep-alive was SENT. The keep-alive is the shim's own turn,
// which the stand-down gate cannot see, so the gate found the session free and
// stood the shim down under it: the vendor never answered, the cache was not
// re-anchored, and the next restore met a cold gate. Of the keep-alives sent
// from 2026-10-27 to 2026-10-29, 92 of 168 were interrupted that way (ship-gns,
// 2026-10-29 17:57:11: interrupted 48ms after it was sent; cold at 18:48).
//
// THE ANSWER IS THE RESTATED LAPSE. The shim re-anchors the cache when the
// keep-alive's request answers and restates the projected lapse on the session
// stream (shim.v1 SendKeepaliveSent). A keep-alive goes out only for a cache
// bought at the hour tier, so a lapse anchored at or after the send falls at
// least an interval after it; a restatement from the anchor before it falls
// minutes after the send, since the beat itself is due an interval after that
// anchor.

// AnswerBound is how long a sent keep-alive's answer is awaited before its
// session is stood down anyway: just over twice the slowest healthy answer
// measured (p99 57s over 2,798 keep-alives in the owner's transcripts,
// 2026-10-20 to 2026-10-29).
const AnswerBound = 2 * time.Minute

// awaitAnswer holds WS's stand-down until the keep-alive sent at SENT is
// answered, or AnswerBound passes. KEEPUP awaits the answer without a
// stand-down after it: a keep-live run on a session within its grace waits
// for the vendor all the same.
func (k *Keeper) awaitAnswer(log dlog.Logger, ws ids.WorkspaceID, sent time.Time, fields dlog.Context, keepUp bool) {
	k.answering[ws] = sent
	k.answerBy[ws] = sent.Add(AnswerBound)
	if keepUp {
		k.answerKeepsUp[ws] = true
		log.Info(opDrive, "the keep-alive was sent; the vendor's answer is awaited, and the session stays up after it",
			dlog.Merge(fields, dlog.Context{"answer_by": k.answerBy[ws]}))
		return
	}
	log.Info(opDrive, "the keep-alive was sent; its session is stood down once the vendor answers it",
		dlog.Merge(fields, dlog.Context{"answer_by": k.answerBy[ws]}))
}

// answered stands WS's session down when STATED is the restated lapse of the
// keep-alive its stand-down awaits. Any other restatement leaves it waiting.
func (k *Keeper) answered(ctx context.Context, ws ids.WorkspaceID, stated *conversationv1.SessionCacheLapse) {
	sent, waiting := k.answering[ws]
	if !waiting {
		return
	}
	lapsesAt := time.UnixMilli(stated.GetLapsesAtMs())
	fields := dlog.Context{"workspace": string(ws), "trigger": k.triggerOf(ws), "sent": sent, "lapses_at": lapsesAt}
	log := k.deps.Log.Global()
	if lapsesAt.Before(sent.Add(k.deps.Interval)) {
		log.Debug(opDrive, "a lapse restated from the anchor before the keep-alive; its answer is still awaited", fields)
		return
	}
	log.Log(dlog.LevelInfo, opDrive, k.answerWords(ws,
		logsite.Msg("the vendor answered the keep-alive and the cache is re-anchored; its session is stood down until the next one"),
		logsite.Msg("the vendor answered the keep-alive and the cache is re-anchored; its session stays up")), fields)
	k.settleAnswer(ctx, ws, sent, answeredAck(lapsesAt))
}

// answeredFailed stands WS's session down when FAILED, a keep-alive whose
// turn ended in a failure, answers the keep-alive its stand-down awaits. A
// failure with nothing awaited is one whose lapse already answered it, since
// the shim restates a lapse its request moved before the failure on the same
// ordered stream (conversation.v1.SessionKeepaliveFailed).
//
// INFO: the vendor answered, and the cache lapses at its old anchor exactly as
// it would have; the failure itself is the shim's to record (its vendor
// failure record, its network fault). Before this answer existed the session
// waited out AnswerBound and was recorded unanswered at WARN (2026-11-17
// 13:19:20: answered in 0.3s on ENOTFOUND, warned at 13:21:19).
func (k *Keeper) answeredFailed(ctx context.Context, ws ids.WorkspaceID, failed *conversationv1.SessionKeepaliveFailed) {
	sent, waiting := k.answering[ws]
	if !waiting {
		k.deps.Log.Global().Debug(opDrive, "a failed keep-alive with no stand-down awaiting it; its lapse already answered", dlog.Context{
			"workspace": string(ws), "detail": failed.GetDetail(),
		})
		return
	}
	k.deps.Log.Global().Log(dlog.LevelInfo, opDrive, k.answerWords(ws,
		logsite.Msg("the keep-alive's request failed; its session is stood down, and the cache lapses at its old anchor"),
		logsite.Msg("the keep-alive's request failed; its session stays up, and the cache lapses at its old anchor")), dlog.Context{
		"workspace": string(ws), "trigger": k.triggerOf(ws), "sent": sent, "detail": failed.GetDetail(),
	})
	k.settleAnswer(ctx, ws, sent, failedAck(failed.GetDetail()))
}

// answersDue stands down every session whose keep-alive went unanswered past
// AnswerBound: the shim is not held up for an answer that is not coming.
//
// AN OUTAGE OVER THE WAIT IS THE NETWORK'S DOING (2026-11-30). A keep-alive
// sent at 15:35:13 went unanswered while the network monitor recorded it down
// 15:35:15 to 15:35:23, and was warned of at 15:37:13. When an outage the
// keeper was told of was restored after the send, or one stands now, the
// record is INFO and transient; WARN is kept for a wait the network stood up
// through. The stand-down is the same either way.
func (k *Keeper) answersDue(ctx context.Context) {
	now := k.deps.Clock.Now()
	for ws, by := range k.answerBy {
		if now.Before(by) {
			continue
		}
		sent := k.answering[ws]
		fields := dlog.Context{"workspace": string(ws), "trigger": k.triggerOf(ws), "sent": sent, "bound": AnswerBound.String()}
		if outage, down := k.outageOver(sent); down {
			k.deps.Log.Global().Log(dlog.LevelInfo, opDrive, k.answerWords(ws,
				logsite.Msg("the keep-alive went unanswered past its bound while the network was down; its session is stood down, and the cache lapses at its old anchor"),
				logsite.Msg("the keep-alive went unanswered past its bound while the network was down; its session stays up, and the cache lapses at its old anchor")),
				dlog.AsTransient(dlog.Merge(fields, outage)))
			k.settleAnswer(ctx, ws, sent, nil)
			continue
		}
		// warn: a keep-alive the vendor never answered with the network up
		// leaves the cache to lapse at its old anchor, and the next restore
		// may meet a cold gate.
		k.deps.Log.Global().Log(dlog.LevelWarn, opDrive, k.answerWords(ws,
			logsite.Msg("the keep-alive went unanswered past its bound; its session is stood down, and the cache lapses at its old anchor"),
			logsite.Msg("the keep-alive went unanswered past its bound; its session stays up, and the cache lapses at its old anchor")),
			fields)
		k.settleAnswer(ctx, ws, sent, nil)
	}
}

// outageOver answers the fields of the network outage that overlapped the
// wait on a keep-alive sent at SENT, false when the network stood up through
// it: a ledgered outage restored after SENT, or one standing now.
func (k *Keeper) outageOver(sent time.Time) (dlog.Context, bool) {
	fields := dlog.Context{}
	if outage, ok := k.outageSince(sent); ok {
		fields["outage_since"] = outage.Since
		fields["outage_restored"] = outage.Restored
	}
	if verdict, ok := k.deps.NetworkStanding(); ok {
		fields["outage_standing"] = true
		fields["outage_evidence"] = string(verdict.Evidence)
		fields["outage_detail"] = verdict.Detail
	}
	return fields, len(fields) > 0
}

// settleAnswer ends WS's wait on the keep-alive sent at SENT, however it
// ended (ACK answered or failed, or nil when unanswered past its bound), and
// stands its session down until the next one unless the wait kept it up: the
// one settlement every outcome shares, a keep-live run's included.
func (k *Keeper) settleAnswer(ctx context.Context, ws ids.WorkspaceID, sent time.Time, ack *agentreplv1.KeepLiveWorkspaceAck) {
	// THE ANSWER FOLLOWS THE KEEP-ALIVE'S SPEND on the session stream, so the
	// spend is read here (runspend.go).
	k.addRunSpend(ctx, k.deps.Log.Global().With(dlog.Context{"workspace": string(ws)}), ws)
	standDown := !k.answerKeepsUp[ws]
	delete(k.answering, ws)
	delete(k.answerBy, ws)
	delete(k.answerKeepsUp, ws)
	k.keepLiveAnswered(ws, ack, standDown)
	if !standDown {
		return
	}
	k.deps.CycleDown(ws, sent, k.stoodDownThen(ws))
}

// answerWords is the record of WS's settled answer: DOWN when its session is
// stood down after it, UP when the wait keeps it up (a keep-live on a session
// within its grace).
func (k *Keeper) answerWords(ws ids.WorkspaceID, down, up logsite.Message) logsite.Message {
	if k.answerKeepsUp[ws] {
		return up
	}
	return down
}
