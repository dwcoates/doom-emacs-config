/**
 * engine/keepalive.ts — the keep-alive cadence, and the yield it owes a real
 * prompt.
 *
 * RESPONSIBILITY. The vendor's prompt cache lapses on a timer, and a lapsed
 * cache makes the next real turn cost full price. The shim submits minimal
 * turns to keep it warm — work no consumer sees.
 *
 * THE DAEMON DRIVES EVERY BEAT (owner ruling, 2026-10-26). A shim runs no
 * keep-alive timer: every session is born HELD and stays held, so the cadence
 * below only projects the lapse (conversation.v1.SessionCacheLapse) and judges
 * a beat the daemon asks for (shim.v1.SendKeepalive) by the guards its own
 * beat honored. The daemon times each beat from its workspace's cache clock
 * and stands an idle shim down between beats (daemon cachelapse.Keeper). The
 * cadence's own scheduling (`run`, `lastRound`, `schedule`) is unreachable
 * from the engine now and is to be removed with its tests.
 *
 * THE MARKER IS THE CONTRACT (ruled 2026-08-29). Every keep-alive prompt BEGINS
 * with the literal `<!--zettel:keepalive-->`, mirroring the existing
 * `<!--zettel:meta-->` marker. NOTHING OF A KEEP-ALIVE IS STORED (2026-09-23):
 * this plane drops every entry its {@link KeepaliveScope} tags at the writer's
 * door (`store/writer.ts`), and the sidecar skips the turn's transcript records
 * by the marker plus the transcript's own promptId and parentUuid links. None
 * of the keep-alive's machinery needs a row: the send, the answer and the
 * rewind anchor below are this process's memory, and the rewind itself reads
 * the vendor's own transcript.
 *
 * THE INTERVAL. Fifty-two minutes (ruled 2026-09-17). The ~5-minute ephemeral
 * cache-invalidation window (`cache_creation.ephemeral_5m_input_tokens`,
 * engine/cold.ts) is an API-BILLING window, not a subscription-billing one:
 * subscription billing's own window is ~1 hour, so the keep-alive fires every
 * 52 minutes to stay inside THAT window, with an eight-minute margin against a
 * slow turn. The 52 minutes run from the conversation's LAST REQUEST, not from
 * the process (see {@link KeepaliveCadence}), and a cache the vendor bought at
 * the 5-minute tier gets no keep-alive at all: the keep-alive's own request is
 * the CLI's like any other and buys whatever tier the CLI is buying (1-hour on
 * 707 of the 710 keep-alive answers in the owner's transcripts on 2026-10-06,
 * the other three pure cache reads), so a beat 52 minutes after a 5-minute
 * write is only ever a cold read.
 *
 * THE YIELD OBLIGATION. A real prompt must never build on keep-alive context,
 * so before one is delivered the vendor context is ROLLED BACK to just after
 * the last real record. The mechanism is the SDK's own declared one: close the
 * query and open a new one with `resume: <vendor session id>` and
 * `resumeSessionAt: <uuid of the last real record>` — "when resuming, only
 * resume messages up to and including the message with this UUID". It is the
 * only declared surface that truncates a conversation without rewriting the
 * vendor's file, and rewriting the file is the thing the transcript backup
 * exists because we cannot safely do. The rewind is an explicit, tested step:
 * {@link KeepaliveRewind.obligation} answers whether one is owed and names the
 * uuid to resume at.
 *
 * THE SAME ROLLBACK RUNS BETWEEN KEEP-ALIVES (ruled 2026-09-17). The anchor is
 * always the last REAL record — keep-alive turns never advance it — so the same
 * obligation the next real prompt owes is owed by the next keep-alive BEAT too.
 * The cadence discharges it before each beat, so the transcript never holds
 * more than the one keep-alive currently in flight: a degenerate keep-alive
 * (see {@link keepalivePromptText}) is rewound out before the next one is sent,
 * and context can never accumulate a pile of them across an idle night. Because
 * every beat but the first {@link KeepaliveRewind.settled}s the debt, the count
 * an eventual real prompt discards is at most one. The rollback is byte-for-byte
 * the real-prompt rollback — same declared `resumeSessionAt` surface, same
 * uuid, no file rewrite — so nothing about the transcript's safety changes.
 *
 * THE ANCHOR IS A CONVERSATION RECORD OF A REAL TURN (ruled 2026-09-14,
 * widened 2026-10-06). The SDK says of the uuid it will accept: "The message
 * ID should be from `SDKAssistantMessage.uuid`". Every message the vendor
 * emits carries a `uuid` — `system:init` and `result` both declare one as a
 * REQUIRED field — and theirs name no transcript record, so a query opened at
 * one is refused by the vendor with `No message found with message.uuid of:
 * <uuid>` and the session dies with the prompt it was carrying. It killed two
 * of the owner's real sessions on 2026-09-14. A main-thread `user` message
 * (a tool result) names its transcript record exactly as an assistant does,
 * and an interrupted turn's tool result is the turn's last record, so both
 * anchor. {@link KeepaliveRewind.noteRecord} takes the MESSAGE, not a uuid,
 * and refuses everything that is not a main-thread `assistant` or `user`
 * message of a turn of real conversation — the filter cannot be got wrong by a
 * caller, because the caller never extracts the uuid.
 *
 * THE SPAN INVARIANT (owner requirement, 2026-10-06). A rewind discards
 * everything the vendor's conversation holds after the anchor, so before one
 * is performed {@link KeepaliveRewind.obligation} asserts that every turn in
 * that SPAN is keep-alive material: the keep-alive's own turn, or a vendor turn
 * the keep-alive's own rewind set off (a `stopped` task notification's answer,
 * see {@link KeepaliveScope}). A real prompt, a real reply, a genuine
 * vendor-started turn or a record no turn owns fails it, and the rewind is
 * REFUSED: the content is kept, the anchor is dropped (the next real record
 * takes a fresh one), and an ERROR names every offending turn and record. The
 * span is precise and cheap: it is fed the transcript records (main-thread
 * `assistant` and `user` messages, by uuid) and the sends (each a `user`
 * record under its client uuid) that land after the anchor, and every new
 * anchor, settled rewind or cleared anchor empties it, so it never holds more
 * than what lies between one anchor and now.
 *
 * A REWIND NEVER MEETS LIVE DETACHED WORK (owner ruling, 2026-10-14). A rewind
 * replaces the vendor's query, which restarts the vendor process, and every
 * background shell, background agent and other detached item that process
 * owns dies with it (2026-10-14: a watcher shell ended at 10:12:50.734, one
 * millisecond after a real prompt's rewind). So the cadence sends NO beat while
 * any detached work is live ({@link KeepaliveCadence}). Detached work starts
 * only inside a real turn, and a real turn performs its rewind BEFORE it starts
 * anything, so no keep-alive turn can stand while detached work is live and no
 * rewind can meet it: the loss is impossible, not merely unlikely. A rewind
 * that is about to run with detached work live is therefore a violated
 * invariant, logged at ERROR with the live items before it proceeds
 * (engine/session.ts, `collapseToAnchor`). The price the owner accepted: a
 * background task running past the cache's lifetime may let the cache lapse,
 * which costs one cold read and never loses work.
 *
 * AND THE ANCHOR DOES NOT CROSS A BOUNDARY. A uuid from before a compaction, a
 * conversation reset, or a fresh query binding may no longer be resumable, so
 * every such event {@link KeepaliveRewind.clearAnchor}s it and the next real
 * prompt after keep-alives simply carries them instead of rewinding.
 */
import { create } from "@bufbuild/protobuf";
import { bindLog } from "../log.js";
import { conversationv1 } from "../proto.js";
import type { SdkMessage } from "../sdk/types.js";
import { coverageContext, leftContextCached, type CacheCoverage, type CacheRequest, type TranscriptFacts } from "./cold.js";
import type { SendVerdict } from "./sends.js";
import { spawningCallOfMessage } from "../convert/fold-context.js";
import { promptMarkerKind } from "./prompt-marker.js";

const LOGGER = bindLog("shim.engine.keepalive", { component: "shim-engine-keepalive", operation: "shim.engine.keepalive" });

/**
 * The keep-alive's failed answer for a keep-alive turn whose terminal FRAME is
 * a failure, or absence when the turn succeeded (its answer is then the lapse
 * its request restated). THE KEEP-ALIVE'S ANSWER IS ONE OF THE TWO: the daemon
 * stands an idle session down once its keep-alive is answered, and a failed
 * request restates no lapse, so without this the daemon waits out its bound
 * for an answer that already came (2026-11-17 13:19:20: a keep-alive failed on
 * ENOTFOUND 0.3s after its send, and the daemon warned it unanswered two
 * minutes later). The detail is the vendor's own sentence when the API failed
 * the request, else its last error, else the failure's arm.
 */
export function keepaliveFailed(frame: conversationv1.AgentFrame): conversationv1.SessionUpdate | undefined {
  if (frame.result.case !== "failure") return undefined;
  const failure = frame.result.value;
  // AN EMPTY SENTENCE IS NO ACCOUNT, so each candidate is taken only when it
  // says something.
  const said = [
    failure.failure.case === "apiRequestFailed" ? failure.failure.value.message : "",
    failure.errors.at(-1) ?? "",
    failure.failure.case ?? "",
  ].find((candidate) => candidate !== "");
  const detail = said ?? "the keep-alive's turn failed without an account";
  return create(conversationv1.SessionUpdateSchema, {
    update: { case: "keepaliveFailed", value: create(conversationv1.SessionKeepaliveFailedSchema, { detail }) },
  });
}

/** Every keep-alive prompt BEGINS with this literal. */
export const KEEPALIVE_PROMPT_MARKER = "<!--zettel:keepalive-->";

/**
 * Fifty-two minutes: inside subscription billing's ~1-hour cache window, with
 * an eight-minute margin. (The ~5-minute ephemeral window is API billing's,
 * not subscription billing's.)
 */
export const KEEPALIVE_INTERVAL_MS = 52 * 60 * 1000;

/**
 * How long after a beat nothing answered the next beat may go out.
 *
 * A beat into an unreachable API ends its turn without a request answering,
 * so the anchor stays where it was and the beat it schedules is already due.
 * On 2026-10-20 21:30 a DNS outage sent one beat a second, each replacing the
 * vendor's process, for eight minutes, until the cache lapsed. A failed beat
 * is retried on this interval instead, so a cache can still be kept warm once
 * the API answers again.
 */
export const KEEPALIVE_UNANSWERED_RETRY_MS = 30 * 1000;

/**
 * The prompt itself.
 *
 * Minimal on purpose: it exists to make an API call that reads the cache back,
 * not to get an answer, so anything the model would have to think about is
 * wasted money.
 *
 * NUMBERED, AND WHY (ruled 2026-09-17). Successive keep-alives used to be
 * byte-for-byte identical. On 2026-09-17 a keep-alive turn on claude-opus-5
 * degenerated: instead of answering ".", the model echoed the prompt back into
 * a ~64,000-token block and hit max_tokens, and it did so on turn after turn.
 * A repeated-identical prompt is the pattern that reinforces such an echo loop,
 * so every keep-alive now carries an incrementing counter and no two are the
 * same. The counter trails the instruction, so the marker the store and
 * sidecar classify on is untouched and {@link isKeepalivePrompt} still matches.
 */
export function keepalivePromptText(counter: number): string {
  return `${KEEPALIVE_PROMPT_MARKER}\nRespond with the single character "." and nothing else. (${counter})`;
}

/** True when a prompt the shim is about to submit is one of its own keep-alives. */
export function isKeepalivePrompt(text: string): boolean {
  return promptMarkerKind(text) === "keepalive";
}

/** What a rewind needs: the record to resume at, and why. */
export interface RewindObligation {
  /** The vendor record uuid the next query resumes THROUGH, inclusive. */
  readonly resumeSessionAt: string;
  /** The turn whose assistant record that uuid is — the anchor's provenance. */
  readonly anchorTurnId: string;
  /** How many keep-alive turns are being discarded. */
  readonly discardedKeepaliveTurns: number;
  /** Every turn the rewind discards, each already proven keep-alive material. */
  readonly span: readonly SpanTurn[];
}

/**
 * What one turn in the span is, as the invariant judges it.
 *
 * - `keepalive`: the shim's own keep-alive turn.
 * - `keepalive_consequence`: a vendor turn the keep-alive's rewind set off.
 * - `real`: a turn a real send started (a user's prompt, the network-resume
 *   prompt, a join).
 * - `vendor_started`: a genuine turn the vendor started on its own.
 * - `unattributed`: a record no turn of this shim owns.
 *
 * Only the first two are keep-alive material.
 */
export type SpanTurnKind = "keepalive" | "keepalive_consequence" | "real" | "vendor_started" | "unattributed";

/** One turn in the span: its id, its kind, and the vendor records it left there. */
export interface SpanTurn {
  readonly turnId: string;
  readonly kind: SpanTurnKind;
  /** The record uuids, in arrival order, at most {@link SPAN_UUIDS_PER_TURN}. */
  readonly uuids: readonly string[];
  /** How many records the turn left in the span, the unlisted included. */
  readonly records: number;
}

/**
 * The most record uuids one span turn lists. A keep-alive turn leaves two or
 * three; the cap only bounds a pathological turn, whose count stays exact.
 */
export const SPAN_UUIDS_PER_TURN = 16;

/** The kinds a rewind may discard. */
const KEEPALIVE_MATERIAL: ReadonlySet<SpanTurnKind> = new Set(["keepalive", "keepalive_consequence"]);

/** A span turn under construction. */
export interface MutableSpanTurn {
  readonly turnId: string;
  readonly kind: SpanTurnKind;
  readonly uuids: string[];
  records: number;
}

/** The turn a record arrived under, as the rewind needs to see it. */
export interface RecordTurn {
  /** The turn's id, kept so the anchor can say which turn it came from. */
  readonly turnId: string;
  /** True when the shim opened this turn for its own keep-alive. */
  readonly keepalive: boolean;
  /**
   * True when the VENDOR started this turn on its own (an adopted turn): a
   * background task's completion, a hand-back. Real conversation, so its
   * assistant records anchor like any real turn's; a turn answering a stop
   * the rewind caused is never adopted (it is the keep-alive's, tagged).
   */
  readonly adopted?: boolean;
  /**
   * True when the turn is a VENDOR turn the keep-alive's own rewind set off
   * (with `keepalive`): keep-alive material, though the keep-alive's send did
   * not start it.
   */
  readonly consequence?: boolean;
}

/**
 * Whether a record of `turn` may anchor a rewind: a turn of REAL conversation.
 *
 * Not a keep-alive's: its answer is exactly the material the rewind exists to
 * discard. Not one with no turn: it belongs to no turn this shim asked for.
 *
 * A GENUINE ADOPTED TURN ANCHORS (ruled 2026-10-06). Adopted turns once never
 * anchored, because a turn answering a task the rewind itself had STOPPED
 * anchored the next rewind, which replayed the stop, whose answer anchored the
 * next -- the ship-gns loop of 2026-10-02. Those answers are now tagged as the
 * keep-alive's (see {@link KeepaliveScope}) and never reach here as adopted, so
 * the rule is no longer needed, and it cost real content: a completed task's
 * turn after the anchor was discarded by the next rewind (or, under the span
 * invariant, refused it at ERROR every time a task finished while idle).
 */
function anchors(turn: RecordTurn | undefined): turn is RecordTurn {
  return turn !== undefined && !turn.keepalive;
}

/** The span kind of a record that arrived under `turn`. */
function spanKind(turn: RecordTurn | undefined): SpanTurnKind {
  if (turn === undefined) return "unattributed";
  if (turn.keepalive) return turn.consequence === true ? "keepalive_consequence" : "keepalive";
  return turn.adopted === true ? "vendor_started" : "real";
}

/** A span turn as the log states it. */
function spanContext(turn: SpanTurn): Record<string, unknown> {
  return { turn_id: turn.turnId, kind: turn.kind, records: turn.records, uuids: [...turn.uuids] };
}

/**
 * The uuid of the main-conversation transcript record `message` is, or absence
 * when it is none: the one test the rewind's anchor and the fork point
 * (engine/fork-point.ts) both take a record by.
 *
 * Only a conversation record: an `assistant` or `user` message. The
 * `system:init`, `result`, stream events, hooks and control messages all carry
 * uuids that name no transcript record -- the vendor will not resume at one,
 * cut a fork at one, or discard one by a rewind.
 *
 * Only a MAIN-THREAD record. A subagent's message carries a
 * `parent_tool_use_id` and lives in that subagent's own transcript, so the main
 * conversation holds no record under its uuid.
 */
export function conversationRecordUuid(message: SdkMessage): string | undefined {
  if (message.type !== "assistant" && message.type !== "user") return undefined;
  if (spawningCallOfMessage(message) !== undefined) return undefined;
  const uuid = (message as { uuid?: unknown }).uuid;
  if (typeof uuid !== "string" || uuid === "") return undefined;
  return uuid;
}

/**
 * The yield obligation's bookkeeping: one remembered uuid and one counter.
 *
 * Deliberately not a history. The rewind needs exactly one anchor — the last
 * record written while a REAL turn was in flight — and the count of keep-alive
 * turns since, which is what makes the obligation reportable. Taking a new
 * anchor therefore starts the count over.
 */
export class KeepaliveRewind {
  private anchor: { readonly uuid: string; readonly turnId: string } | undefined;
  private keepaliveTurns = 0;
  /** Every turn with a record after the anchor, in first-arrival order. Empty with no anchor. */
  private spanTurns: MutableSpanTurn[] = [];
  /**
   * The keep-alive send pushed and not yet ended. A vendor turn may run AHEAD
   * of it (a task's completion queued before the send), and its anchor lies
   * before the keep-alive's prompt record, so a new anchor keeps this entry.
   */
  private outstandingKeepalive: { readonly uuid: string; readonly turnId: string } | undefined;

  /**
   * A message arrived under `turn`; it becomes the anchor only if it qualifies.
   *
   * IT TAKES THE MESSAGE, NOT A UUID, on purpose: the one rule that matters —
   * only an `assistant` message of a real, open turn may anchor a rewind — is
   * then enforced here rather than trusted to every call site.
   */
  noteRecord(message: SdkMessage, turn: RecordTurn | undefined): void {
    const uuid = conversationRecordUuid(message);
    if (uuid === undefined) return;
    // A RECORD OF REAL CONVERSATION ADVANCES THE ANCHOR, a `user` record as
    // much as an assistant one (ruled 2026-10-06). An interrupted turn's own
    // tool result lands after its last assistant record; anchoring only on
    // assistants left that result past the anchor, where the next rewind would
    // drop it (or, under the span invariant, refused at ERROR on ordinary
    // interrupts). A main-thread `user` message's uuid names its transcript
    // record exactly as an assistant's does (172 of 174 in the corpus
    // captures; the two others are the same class as the 21 of 520 assistants
    // that miss), so it is resumable through the same declared surface.
    if (anchors(turn)) {
      this.takeAnchor(uuid, turn.turnId);
      return;
    }
    this.noteSpan(uuid, turn);
  }

  /**
   * A send was pushed: the vendor files it as a `user` record under its client
   * `uuid`, so once an anchor stands it is in the span like any other record.
   * The caller names the send's turn exactly as {@link noteRecord} takes it.
   *
   * `behindAnchor` is a send whose record the transcript files BEFORE the
   * current anchor (a join the vendor folded in ahead of the reply that became
   * the anchor, though its fold was reported later): a rewind to the anchor
   * keeps it, so it is never in the span.
   */
  noteSend(uuid: string, turn: RecordTurn, behindAnchor = false): void {
    if (turn.keepalive) this.outstandingKeepalive = { uuid, turnId: turn.turnId };
    if (behindAnchor) return;
    this.noteSpan(uuid, turn);
  }

  /** The span as it stands: every turn a rewind now would discard. */
  span(): readonly SpanTurn[] {
    return this.spanTurns.map((turn) => ({ ...turn, uuids: [...turn.uuids] }));
  }

  /** The keep-alive turns since the anchor, for a caller that must assert none is owed. */
  debt(): number {
    return this.keepaliveTurns;
  }

  /** Book one record into the span, under the turn it arrived with. */
  private noteSpan(uuid: string, turn: RecordTurn | undefined): void {
    // NO ANCHOR, NO SPAN: nothing can be rewound, so nothing can be discarded.
    if (this.anchor === undefined) return;
    const kind = spanKind(turn);
    const turnId = turn?.turnId ?? "";
    let entry = this.spanTurns.find((held) => held.turnId === turnId && held.kind === kind);
    if (entry === undefined) {
      entry = { turnId, kind, uuids: [], records: 0 };
      this.spanTurns.push(entry);
    }
    entry.records++;
    if (entry.uuids.length < SPAN_UUIDS_PER_TURN && !entry.uuids.includes(uuid)) entry.uuids.push(uuid);
  }

  /** A qualifying record is the new anchor: everything before it is kept by any rewind to it. */
  private takeAnchor(uuid: string, turnId: string): void {
    this.anchor = { uuid, turnId };
    this.spanTurns.length = 0;
    const pending = this.outstandingKeepalive;
    if (pending !== undefined) this.noteSpan(pending.uuid, { turnId: pending.turnId, keepalive: true });
    // THE DEBT IS "KEEP-ALIVE TURNS SINCE THE LAST REAL RECORD", so a new
    // anchor starts it over. A keep-alive counted before this record — one that
    // ran ahead of the session's first real prompt, or after a cleared anchor,
    // and was CARRIED by the prompt that followed — lies behind the anchor, and
    // no rewind to it can discard that turn. Keeping it on the count made the
    // next keep-alive replace the vendor's query for nothing, and a replaced
    // query loses whatever the vendor had pending (2026-10-03: the e2e
    // TestKeepAliveAnswerAfterVendorTurnNeverServed lost its queued vendor turn
    // this way whenever a keep-alive beat before its first prompt).
    this.keepaliveTurns = 0;
  }

  /**
   * A boundary the anchor cannot be trusted across: forget it.
   *
   * INFO, not debug: the next real prompt after keep-alives will then carry
   * them rather than rewind, and an operator reading the feed has to be able to
   * see why. Silent when there was no anchor — nothing happened.
   */
  clearAnchor(reason: string): void {
    const held = this.anchor;
    if (held === undefined) return;
    this.anchor = undefined;
    this.spanTurns.length = 0;
    LOGGER.info(
      { reason, anchor_uuid: held.uuid, anchor_turn_id: held.turnId },
      "the keep-alive rewind anchor is CLEARED: a uuid from before this boundary may not be resumable",
    );
  }

  /** The anchor as it stands, for a caller that needs to name it. */
  anchorUuid(): string | undefined {
    return this.anchor?.uuid;
  }

  /** A keep-alive turn ended; the context now carries material a real prompt must not see. */
  noteKeepaliveTurn(): void {
    this.keepaliveTurns++;
    this.outstandingKeepalive = undefined;
  }

  /**
   * What the next REAL prompt owes, or absence when it owes nothing.
   *
   * Absence covers both ordinary cases: no keep-alive has run since the last
   * real record, or no real record exists yet (a first prompt on a fresh
   * session has nothing to roll back TO, and truncating to nothing would
   * discard the session's own opening).
   */
  obligation(): RewindObligation | undefined {
    if (this.keepaliveTurns === 0) return undefined;
    if (this.anchor === undefined) {
      // INFO: keep-alive material is about to be CARRIED into a real turn,
      // which is the thing the rewind exists to prevent. It is the right
      // answer -- there is nothing safe to resume at -- but it is never
      // invisible.
      LOGGER.info(
        { keepalive_turns: this.keepaliveTurns },
        "no rewind anchor exists (none taken yet, or cleared at a boundary): the next real prompt proceeds WITHOUT a rewind and carries the keep-alive turns",
      );
      return undefined;
    }
    // THE SPAN INVARIANT, asserted before anything is discarded: every turn
    // between the anchor and now is keep-alive material. One that is not would
    // be lost from the vendor's context by this rewind, so the rewind is
    // REFUSED and the content kept.
    const offending = this.spanTurns.filter((turn) => !KEEPALIVE_MATERIAL.has(turn.kind));
    if (offending.length > 0) {
      this.refuse(this.anchor, offending);
      return undefined;
    }
    return {
      resumeSessionAt: this.anchor.uuid,
      anchorTurnId: this.anchor.turnId,
      discardedKeepaliveTurns: this.keepaliveTurns,
      span: this.span(),
    };
  }

  /**
   * The span holds real content: refuse the rewind, loudly, and stop owing it.
   *
   * THE ANCHOR IS DROPPED AND THE DEBT SETTLED, not kept: the content after the
   * anchor stays in the vendor's context for good, so every later rewind to the
   * same anchor would discard it too and be refused again. Dropping it makes
   * the refusal ONE event; the next real record takes a fresh anchor, and the
   * keep-alive material in between is carried, as it is after any boundary.
   */
  private refuse(held: { readonly uuid: string; readonly turnId: string }, offending: readonly SpanTurn[]): void {
    LOGGER.error(
      {
        resume_session_at: held.uuid,
        anchor_turn_id: held.turnId,
        keepalive_turns: this.keepaliveTurns,
        offending: offending.map(spanContext),
        span: this.spanTurns.map(spanContext),
        detail: offending
          .map((turn) => `${turn.kind} turn ${turn.turnId === "" ? "(none)" : turn.turnId}: ${turn.uuids.join(", ")}`)
          .join("; "),
      },
      "the keep-alive rewind is REFUSED: the span since its anchor holds material that is not the keep-alive's, and the rewind would discard it; the content is kept and the anchor dropped",
    );
    this.anchor = undefined;
    this.spanTurns.length = 0;
    this.keepaliveTurns = 0;
  }

  /**
   * The rewind happened (or was found unnecessary); the debt is cleared. A
   * rewind that happened discarded the span with it.
   */
  settled(): void {
    this.keepaliveTurns = 0;
    this.spanTurns.length = 0;
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return { anchor: this.anchor, keepaliveTurns: this.keepaliveTurns, spanTurns: this.spanTurns, outstandingKeepalive: this.outstandingKeepalive };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<KeepaliveRewind["carry"]>): void {
    ({ anchor: this.anchor, keepaliveTurns: this.keepaliveTurns, spanTurns: this.spanTurns, outstandingKeepalive: this.outstandingKeepalive } = carried);
  }
}

/**
 * What one vendor message is, relative to the keep-alive turn scope.
 *
 * `keepalive` is THE TAG: true when the keep-alive turn produced the message,
 * so every row and every push it gives rise to must stay off every served
 * plane. `endsKeepalive` is true on exactly one message per keep-alive: the
 * `result` that answers the keep-alive's own send.
 */
export interface KeepaliveAttribution {
  readonly keepalive: boolean;
  readonly endsKeepalive: boolean;
}

/** The one keep-alive send that may be outstanding. */
interface PendingKeepalive {
  readonly uuid: string;
  readonly turnId: string;
}

/** True when MESSAGE is the vendor's notification that a task was stopped. */
function isStoppedTaskNotification(message: SdkMessage): boolean {
  if (message.type !== "system" || message.subtype !== "task_notification") return false;
  return (message as { status?: unknown }).status === "stopped";
}

/** The attribution of every message the keep-alive did not produce. */
const NOT_KEEPALIVE: KeepaliveAttribution = { keepalive: false, endsKeepalive: false };

/**
 * THE KEEP-ALIVE TURN SCOPE: which vendor messages the keep-alive produced.
 *
 * WHY THE SHIM'S OWN "OPEN TURN" IS NOT THE ANSWER (the leak of 2026-09-23).
 * The shim used to tag every message that arrived while its keep-alive turn
 * was open, and to close that turn on the next `result`. But the vendor runs
 * turns no send asked for — a background task's notification starts one — and
 * those end in a `result` exactly as a send's turn does. On the owner's
 * workspace the keep-alive was pushed, the vendor first ran a
 * task-notification turn, and ITS result closed the keep-alive: that turn's
 * rows were tagged keep-alive (the store refused them as an identity change),
 * and the keep-alive's real answer — `.` — arrived after the close, untagged,
 * and was drawn as a green final answer.
 *
 * SO THE VENDOR ATTRIBUTES, NOT THE ARRIVAL ORDER. Every keep-alive send
 * carries a client uuid the shim mints ({@link begin}), registered in the
 * session's one send ledger like every other send (engine/sends.ts, ruled
 * 2026-09-28), and the vendor echoes it on the replies to that send. A vendor
 * turn is the keep-alive's from its first frame naming the keep-alive's uuid
 * until its `result`; a frame naming some other send, or a turn whose first
 * reply names none, is not the keep-alive's. Frames that carry no stamp — a
 * turn's later blocks, its tool traffic, its subagents — belong to whichever
 * vendor turn is running. The LEDGER reads the echo and says which turn that
 * is; this scope only asks whether the answer is the keep-alive
 * ({@link attribute} takes the ledger's verdict, never the stamps).
 *
 * NEVER FROM THE TEXT. A reply is never classified by what it says — the
 * model's "." is evidence of nothing — only by the send it answers.
 *
 * WORK IS THE KEEP-ALIVE'S ONLY WHEN THE KEEP-ALIVE STARTED IT. A frame that
 * names the work it belongs to — a subagent's frame (`parent_tool_use_id`), a
 * tool's progress, a task's lifecycle — belongs to whoever opened that work,
 * never to the vendor turn running when it arrives. A BACKGROUNDED subagent
 * keeps streaming across the turns after the one that launched it, and its
 * frames used to inherit the running turn: on 2026-09-15 and 2026-09-23 three
 * of them landed during a keep-alive turn and were stored as keep-alive rows
 * under real subagent upsert_keys, and the sidecar's page line for each was
 * later refused as an identity change, parking the subagent's whole
 * transcript. So the scope remembers the tool_use ids the keep-alive's own
 * frames opened ({@link spawns}), and only work under one of those is tagged.
 *
 * WHAT IT DOES NOT CLAIM. The frames a vendor turn emits BEFORE its first
 * reply — its `init`, a `UserPromptSubmit` hook, a status line — carry no
 * stamp, and there a task-notification turn's preamble is indistinguishable
 * from the keep-alive's. They stay untagged: `init` folds only into session
 * facts the engine states itself, and a succeeded hook draws nothing. Tagging
 * every unstamped message while a keep-alive is pending is exactly the defect
 * above, turned around.
 *
 * ONE SEND AT A TIME, CONSTANT SIZE. The keep-alive is only ever submitted into
 * an idle session, and a real prompt that arrives while it is pending waits
 * inside the shim for it to leave the turn slot (engine/turn.ts,
 * `waitOutKeepalive`), so at most one keep-alive uuid is ever outstanding and
 * no real send is ever pushed while one is.
 */
export class KeepaliveScope {
  private send: PendingKeepalive | undefined;
  /**
   * Set when a `stopped` task notification arrives while a keep-alive is
   * outstanding, until the next result. A keep-alive's rewind replaces the
   * vendor's query, which stops the old query's background work, and the
   * vendor reports each stop as a notification it then answers in a turn of
   * its own. That turn is the keep-alive's consequence; a genuine notification
   * (a completion, a hand-back) is not a stop and is served as ever.
   */
  private stoppedByRewind = false;
  /**
   * Set when a keep-alive REWIND binds a new query, until the vendor starts a
   * send's turn on it. The rewind stops the old query's background work
   * whatever send it was performed for -- the next keep-alive, or a real
   * prompt -- and the vendor answers that stop AHEAD of the send, so a stop
   * in this window is the rewind's consequence even with no keep-alive
   * outstanding (the ship-gns replay: a real prompt's rewind otherwise stored
   * and served the stop's answer as a vendor-started turn).
   */
  private afterRewind = false;
  /** Whether the vendor turn now running is the pending keep-alive's own, as the ledger stated it. */
  private running = false;
  /**
   * The tool_use ids the keep-alive's own frames opened, nested subagents'
   * included: the only work whose frames are the keep-alive's. Emptied when the
   * scope closes, so it is bounded by one keep-alive turn's calls.
   */
  private spawns = new Set<string>();
  /** The vendor task ids a `task_started` bound to one of {@link spawns}. */
  private spawnedTasks = new Set<string>();

  /** A keep-alive send is about to be pushed under `uuid`. */
  begin(uuid: string, turnId: string): void {
    if (this.send !== undefined) {
      // The cadence never beats into an open turn, so a second keep-alive
      // while one is pending means the one-submitter bookkeeping broke.
      throw new Error(
        `keep-alive scope: keep-alive ${turnId} began while ${this.send.turnId} was still unanswered`,
      );
    }
    this.send = { uuid, turnId };
    LOGGER.debug({ turn: turnId, client_uuid: uuid }, "a keep-alive send opened its turn scope");
  }

  /** The pending keep-alive's client uuid, so a re-delivery carries the same one. */
  pendingUuid(): string | undefined {
    return this.send?.uuid;
  }

  /**
   * The keep-alive will never be answered (its submission failed, or the query
   * it was pushed onto is gone): close the scope without an answer.
   */
  abandon(reason: string): void {
    const held = this.send;
    this.send = undefined;
    this.running = false;
    this.forgetSpawns();
    if (held === undefined) return;
    LOGGER.info(
      { turn: held.turnId, client_uuid: held.uuid, reason },
      "a keep-alive's turn scope closed WITHOUT its answer",
    );
  }

  /**
   * A new query is bound: it is running no vendor turn yet. A pending
   * keep-alive stays pending — the rewind's recovery re-delivers the same send
   * onto the new query, uuid and all.
   */
  queryBound(): void {
    this.running = false;
  }

  /** The query just bound is a keep-alive rewind's: watch for the stop it causes. */
  rewound(): void {
    this.afterRewind = true;
    LOGGER.debug({}, "a keep-alive rewind bound a new query; a stop reported before its send's turn is the rewind's");
  }

  /** Whether the vendor turn now running is the keep-alive's. For callbacks between messages. */
  producing(): boolean {
    return this.running;
  }

  /**
   * Whether the work opened by `toolUseId` is the keep-alive's: the subagent
   * form of {@link producing}, for a callback raised inside that work.
   */
  spawned(toolUseId: string): boolean {
    return this.spawns.has(toolUseId);
  }

  /**
   * Tag one vendor message, under the send ledger's verdict for it. Called
   * ONCE per message, before anything else reads it, so every consumer sees
   * the same answer.
   */
  attribute(message: SdkMessage, verdict: SendVerdict): KeepaliveAttribution {
    const held = this.send;
    const turn = verdict.turn;
    const ownTurn = held !== undefined && turn.kind === "send" && turn.send.uuid === held.uuid;
    // THE SEND THE REWIND WAS PERFORMED FOR HAS BEGUN: whatever the vendor
    // reports from here was not set off before it.
    if (turn.kind === "send") this.afterRewind = false;
    const watching = held !== undefined || this.afterRewind;
    // A TURN THE VENDOR STARTS TO ANSWER THE STOP A KEEP-ALIVE'S REWIND CAUSED
    // IS THE KEEP-ALIVE'S (see `stoppedByRewind`): tagged, so nothing of it is
    // stored or adopted, and the next rewind discards it from the vendor's
    // context like the keep-alive's own answer. Any other turn the vendor
    // starts beside a keep-alive is real work and served.
    if (watching && isStoppedTaskNotification(message)) this.stoppedByRewind = true;
    const spanned = watching && turn.kind === "vendor" && this.stoppedByRewind;
    if (ownTurn !== this.running && !verdict.ended) {
      LOGGER.debug(
        { keepalive_pending: held !== undefined, attributed: ownTurn ? "keepalive" : "other" },
        "the running vendor turn's keep-alive attribution changed",
      );
    }
    if (message.type !== "result") {
      this.running = ownTurn;
      const work = workOf(message);
      const keepalive = work === undefined ? ownTurn || spanned : this.ownsWork(work) || spanned;
      if (keepalive) this.noteSpawns(message);
      return keepalive ? { keepalive: true, endsKeepalive: false } : NOT_KEEPALIVE;
    }
    // A RESULT ENDS THE VENDOR TURN, whoever's it was.
    this.running = false;
    this.stoppedByRewind = false;
    if (!ownTurn && spanned) {
      LOGGER.info(
        { keepalive_turn: held?.turnId ?? "", keepalive_pending: held !== undefined },
        "a vendor turn the keep-alive's rewind set off ended; it is the keep-alive's, never stored, and the keep-alive's own turn stays open",
      );
      return { keepalive: true, endsKeepalive: false };
    }
    if (!ownTurn) {
      if (held !== undefined) {
        LOGGER.info(
          { keepalive_turn: held.turnId },
          "a vendor turn the keep-alive did not start ended; the keep-alive's own turn stays open",
        );
      }
      return NOT_KEEPALIVE;
    }
    this.send = undefined;
    this.forgetSpawns();
    LOGGER.debug(
      { turn: held.turnId, client_uuid: held.uuid },
      "the keep-alive's own result closed its turn scope",
    );
    return { keepalive: true, endsKeepalive: true };
  }

  /** Whether the named work was opened by the keep-alive. */
  private ownsWork(work: WorkRef): boolean {
    return work.kind === "tool_use" ? this.spawns.has(work.id) : this.spawnedTasks.has(work.id);
  }

  /** Remember the work a keep-alive-tagged message opens. */
  private noteSpawns(message: SdkMessage): void {
    if (message.type === "assistant") {
      const content = (message.message as { content?: unknown }).content;
      if (!Array.isArray(content)) return;
      for (const block of content as readonly { type?: unknown; id?: unknown }[]) {
        if (block.type === "tool_use" && typeof block.id === "string" && block.id !== "") this.spawns.add(block.id);
      }
      return;
    }
    if (message.type === "system" && message.subtype === "task_started") this.spawnedTasks.add(message.task_id);
  }

  /** The scope closed: nothing it opened can still be running as its own. */
  private forgetSpawns(): void {
    this.spawns.clear();
    this.spawnedTasks.clear();
  }

  /** What keeps this from being handed over now, or absence: a keep-alive's end is awaited by this process. */
  get uncarried(): string | undefined {
    return this.send === undefined ? undefined : "a keep-alive is running";
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return { running: this.running, stoppedByRewind: this.stoppedByRewind, afterRewind: this.afterRewind, spawns: this.spawns, spawnedTasks: this.spawnedTasks };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<KeepaliveScope["carry"]>): void {
    ({ running: this.running, stoppedByRewind: this.stoppedByRewind, afterRewind: this.afterRewind, spawns: this.spawns, spawnedTasks: this.spawnedTasks } = carried);
  }
}

/** The work a frame names itself part of: the call that opened it, or the vendor task. */
type WorkRef = { readonly kind: "tool_use"; readonly id: string } | { readonly kind: "task"; readonly id: string };

/**
 * The work one message names as its own, or absence for a frame that names
 * none (it then belongs to the vendor turn running).
 *
 * Read off the SDK's DECLARED fields: `parent_tool_use_id` on a subagent's
 * assistant, stream, user and tool-progress frames; `tool_use_id` on a task's
 * start, progress and notification; the bare `task_id` on a task update, which
 * names no call.
 */
function workOf(message: SdkMessage): WorkRef | undefined {
  switch (message.type) {
    case "assistant":
    case "stream_event":
    case "user":
    case "tool_progress": {
      const parent = spawningCallOfMessage(message);
      return parent === undefined ? undefined : { kind: "tool_use", id: parent };
    }
    case "system":
      switch (message.subtype) {
        case "task_started":
        case "task_progress":
        case "task_notification":
          return message.tool_use_id === undefined || message.tool_use_id === ""
            ? { kind: "task", id: message.task_id }
            : { kind: "tool_use", id: message.tool_use_id };
        case "task_updated":
          return { kind: "task", id: message.task_id };
        default:
          return undefined;
      }
    default:
      return undefined;
  }
}

/** How the cadence schedules itself; injected so a suite never waits on a clock. */
export interface KeepaliveScheduler {
  setInterval(handler: () => void, ms: number): unknown;
  clearInterval(handle: unknown): void;
  setTimeout(handler: () => void, ms: number): unknown;
  clearTimeout(handle: unknown): void;
}

/**
 * A keep-alive must never be the reason a process stays alive: the listener
 * holds the shim open, and an unref'd timer keeps `--version`-style short lives
 * short.
 */
function unref<T>(handle: T): T {
  if (typeof (handle as { unref?: () => void }).unref === "function") {
    (handle as { unref: () => void }).unref();
  }
  return handle;
}

/** The real one. */
export const REAL_SCHEDULER: KeepaliveScheduler = {
  setInterval: (handler, ms) => unref(setInterval(handler, ms)),
  clearInterval: (handle) => clearInterval(handle as ReturnType<typeof setInterval>),
  setTimeout: (handler, ms) => unref(setTimeout(handler, ms)),
  clearTimeout: (handle) => clearTimeout(handle as ReturnType<typeof setTimeout>),
};

/**
 * The request the vendor's cache was last written or read by: what the
 * cadence keeps warm.
 *
 * `ttlMs` is the tier the cache was bought at (engine/cold.ts,
 * `cacheRequestOf`), or absence when no request has stated one -- a fresh
 * conversation that has made none yet.
 *
 * Its coverage is what that request left cached ({@link CacheCoverage}): a
 * request that left its context uncached keeps nothing warm, so the cache is
 * lapsed from that request on, whatever its tier ({@link anchorLapsesAtMs}).
 */
export interface CacheAnchor extends CacheCoverage {
  /** When that request happened, on the cadence's clock, in epoch milliseconds. */
  readonly atMs: number;
  readonly ttlMs: number | undefined;
}

/**
 * The anchor a transcript's last request states: when it happened, the tier
 * the cache was bought at, and what it left cached. THE ONE READING of a
 * transcript as an anchor, for a resumed session's cadence and a parked
 * conversation's beat alike. The caller answers a transcript that states no
 * request instant itself.
 */
export function transcriptCacheAnchor(facts: TranscriptFacts): CacheAnchor {
  return {
    atMs: facts.lastRequestAtMs,
    ttlMs: facts.cacheTtlMs,
    contextTokens: facts.contextTokens,
    cachedTokens: facts.cachedTokens,
  };
}

/**
 * When the anchored cache lapses: a tier after the anchor, or THE ANCHOR
 * ITSELF when nothing is known cached, because no request stated a tier or the
 * anchoring request left its context uncached ({@link leftContextCached}).
 * The one reading of an anchor's lapse, for the asked beat, the held
 * projection and the scheduled beat alike.
 */
export function anchorLapsesAtMs(anchor: CacheAnchor): number {
  if (anchor.ttlMs === undefined || !leftContextCached(anchor)) return anchor.atMs;
  return anchor.atMs + anchor.ttlMs;
}

/**
 * The cadence.
 *
 * ANCHORED TO THE CONVERSATION'S LAST REQUEST, NOT TO THE PROCESS (2026-10-06).
 * The vendor's cache lapses a TTL after the last request that read or wrote
 * it, whatever process made that request. The cadence used to be an interval
 * started with the session, so every shim restart moved the next beat to
 * restart + 52 minutes: on 2026-10-06 three deploy bounces inside half an hour
 * of the last turn (17:15:39, 1-hour cache) put the first beat at 18:38, the
 * cache lapsed at 18:15:39 with no keep-alive sent, and the 18:23 bring-up
 * parked at the cold gate. So the next beat is always
 * `anchor + interval`, where the anchor is the last request: at a start, the
 * transcript's (engine/cold.ts, the same reading the cold gate judged); after
 * that, every main-thread API response this session receives, a keep-alive's
 * included ({@link noteRequest}).
 *
 * - A beat whose time has PASSED while the cache is still warm is sent at once.
 * - A cache already COLD gets no beat: keeping it warm is no longer possible,
 *   and a keep-alive into it would buy the full-price read the cold gate exists
 *   to make the user decide on. The next real request re-anchors.
 * - A cache whose tier is no longer than the interval (the 5-minute tier) gets
 *   no beat either: a beat every 52 minutes cannot keep it warm, so each would
 *   be a cold read bought for nothing.
 * - With no tier stated (no request yet), the cadence beats on the interval
 *   from its anchor, as it always did.
 *
 * HELD while the workspace is backlogged (shim.v1.SetKeepalive, 2026-10-13): a held
 * cadence sends no beat, so the cache lapses on its own clock, and instead it
 * PROJECTS the lapse -- when it comes and the context a cold read would re-read
 * -- on every hold and on every anchor change while held. With no tier stated
 * nothing is known to be cached, so the lapse is the anchor itself. Running it
 * again schedules from the anchor exactly as a start does.
 *
 * ONE LAST ROUND when the workspace is closed (shim.v1.SetKeepalive's
 * `last_round`, 2026-10-17): the beat already scheduled from the anchor goes
 * out, and then the cadence holds exactly as above, projecting the lapse the
 * beat's own answer moves. A cache no beat can keep warm is held at once. The
 * round is SPENT once: a later last round leaves the cadence held, and only
 * {@link run} restarts the keep-alives.
 *
 * SPARED while detached work is live (owner ruling, 2026-10-14): a beat owes
 * the yield obligation's rewind, the rewind replaces the vendor's query, and
 * that kills every background shell and agent the old process ran. So while
 * the session's live set holds ANY item (read through `detachedWork`, never
 * copied, so the cadence cannot hold a stale view of it) no beat is
 * scheduled, and a beat that comes due anyway is skipped. When the last item
 * ends ({@link detachedWorkChanged}), the cadence schedules from the last
 * request exactly as it does when a turn ends. A task outliving the cache
 * costs one cold read, never lost work.
 *
 * STARTED BEFORE `StartSession` RETURNS SUCCESS, so a session that is never
 * prompted still keeps its cache warm. PAUSED while a turn is in flight,
 * because a keep-alive submitted into an open turn would be a second submitter
 * — the one thing the one-submitter invariant forbids; resuming schedules from
 * the anchor the turn's own requests moved. STOPPED at kill.
 */
export class KeepaliveCadence {
  private handle: unknown;
  private paused = false;
  private held = false;
  /** One more beat is owed before the cadence holds (the workspace was closed). */
  private lastRoundOwed = false;
  /** The last round's beat went out, or none could: a later last round is never granted. */
  private lastRoundSpent = false;
  private anchor: CacheAnchor | undefined;
  /** The schedule last stated at INFO, so an unchanged reschedule is not restated. */
  private stated: string | undefined;
  /** When the last beat went out, while no request has answered since. */
  private unansweredBeatAtMs: number | undefined;

  constructor(
    private readonly beat: () => void,
    /** States the projected lapse while held: when the cache lapses, and the context it held. */
    private readonly project: (lapsesAtMs: number, contextTokens: number, lastRequestAtMs: number, cacheTtlMs: number) => void,
    /** The detached work live in the session right now: while any is, no beat goes out. */
    private readonly detachedWork: () => readonly DetachedWorkItem[],
    private readonly nowMs: () => number,
    private readonly intervalMs: number = KEEPALIVE_INTERVAL_MS,
    private readonly scheduler: KeepaliveScheduler = REAL_SCHEDULER,
  ) {}

  /**
   * Begin beating from `anchor`, or from now when the conversation states no
   * request. A second start re-anchors; it never doubles the cadence.
   */
  start(anchor: CacheAnchor | undefined, reason: string): void {
    this.anchor = anchor ?? { atMs: this.nowMs(), ttlMs: undefined, contextTokens: 0, cachedTokens: 0 };
    this.unansweredBeatAtMs = undefined;
    this.arm(anchor === undefined ? `${reason}; no request stated, anchored at the start` : reason);
  }

  /**
   * An API request just answered: the cache was read or written now. A request
   * that wrote nothing states no tier and keeps the one the cache was bought at.
   * What it left cached is the anchor's coverage, so a request that left its
   * context uncached anchors a lapsed cache.
   */
  noteRequest(request: CacheRequest): void {
    if (this.anchor === undefined) return;
    // THE TRANSCRIPT'S INSTANT, NEVER THE RECEIPT'S: a gate raised from this
    // anchor and the next shim's projection from the transcript must name the
    // same lastRequestAtMs, or the daemon's exact comparison never matches.
    if (request.atMs === undefined) {
      throw new Error("an API request answered without a timestamp; the cadence cannot anchor it at the transcript's instant");
    }
    this.anchor = {
      atMs: request.atMs,
      ttlMs: request.writtenTtlMs ?? this.anchor.ttlMs,
      contextTokens: request.contextTokens,
      cachedTokens: request.cachedTokens,
    };
    if (!leftContextCached(request)) {
      LOGGER.info(
        { ...anchorContext(this.anchor) },
        "an API request left the conversation's context uncached; the cache is lapsed from it, and no keep-alive may go out until a request caches it again",
      );
    }
    this.unansweredBeatAtMs = undefined;
    this.arm("an API request answered");
  }

  /** A turn is in flight; hold the beat. */
  pause(): void {
    this.paused = true;
    this.disarm();
  }

  /** The turn ended; beat again, from the last request. */
  resume(): void {
    this.paused = false;
    this.arm("the session is idle again");
  }

  /**
   * The session's live detached work changed between none and some: spare it
   * while it runs, and beat again, from the last request, once it is gone.
   */
  detachedWorkChanged(): void {
    this.arm(this.detachedWork().length === 0 ? "the last detached-work item ended" : "detached work is live");
  }

  /**
   * The workspace is backlogged: send no beat, and project the lapse instead. A
   * hold before the start takes effect at the start, so a session born held
   * never beats.
   */
  hold(): void {
    this.held = true;
    this.lastRoundOwed = false;
    LOGGER.info({ ...anchorContext(this.anchor) }, "keep-alives are held; the cache is left to lapse");
    this.arm("keep-alives were held");
  }

  /** The workspace is shown again: keep the cache warm, from the last request. */
  run(): void {
    if (!this.held && !this.lastRoundOwed) return;
    this.held = false;
    this.lastRoundOwed = false;
    this.lastRoundSpent = false;
    LOGGER.info({ ...anchorContext(this.anchor) }, "keep-alives run again");
    this.arm("keep-alives run again");
  }

  /**
   * The workspace was closed: send the one beat scheduled from the last
   * request, then hold. A round already spent is not granted again; the
   * cadence stays held and restates its lapse.
   */
  lastRound(): void {
    if (this.lastRoundSpent) {
      LOGGER.info({ ...anchorContext(this.anchor) }, "the last keep-alive round was already spent; keep-alives stay held");
      this.arm("a last round was asked for after it was spent");
      return;
    }
    this.held = false;
    this.lastRoundOwed = true;
    LOGGER.info({ ...anchorContext(this.anchor) }, "one more keep-alive round, then keep-alives are held");
    this.arm("one more keep-alive round was asked for");
  }

  /**
   * Whether a keep-alive the user ASKED for may go out now
   * (shim.v1.SendKeepalive), or why not. The cadence is left exactly as it
   * was: a held cadence stays held, and the keep-alive's own answer re-anchors
   * it, which restates the projected lapse.
   *
   * THE SCHEDULED BEAT'S GUARDS, BUT FOR ONE: the tier rule is not applied. It
   * exists because a beat every interval cannot keep a short-tier cache warm;
   * one beat into a cache still warm keeps it warm whatever its tier. Only a
   * cache already lapsed is refused, because a keep-alive into it is the
   * full-price cold read the cold gate owns. A cache whose last request left
   * the context uncached is one ({@link anchorLapsesAtMs}): the keep-alive
   * would rewrite the whole context to keep it.
   */
  askedBeat(): AskedBeatRefusal | undefined {
    const anchor = this.anchor;
    if (anchor === undefined) {
      throw new Error("a keep-alive was asked of a cadence that was never started or has stopped; the session guards both");
    }
    if (this.paused) return { kind: "turnInFlight" };
    const work = this.detachedWork();
    if (work.length > 0) return { kind: "detachedWorkLive", liveItems: work.length };
    if (!leftContextCached(anchor)) {
      LOGGER.info(
        { ...anchorContext(anchor) },
        "the asked keep-alive is refused as lapsed: the conversation's last request left its context uncached, so a keep-alive would rewrite it all",
      );
      return { kind: "cacheLapsed", lapsedAtMs: anchor.atMs };
    }
    if (anchor.ttlMs !== undefined) {
      const lapsedAtMs = anchorLapsesAtMs(anchor);
      if (this.nowMs() >= lapsedAtMs) return { kind: "cacheLapsed", lapsedAtMs };
    }
    return undefined;
  }

  /** The session is ending. */
  stop(): void {
    const running = this.handle !== undefined;
    this.disarm();
    this.anchor = undefined;
    if (running) LOGGER.debug({}, "keep-alive cadence stopped");
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return {
      paused: this.paused,
      held: this.held,
      lastRoundOwed: this.lastRoundOwed,
      lastRoundSpent: this.lastRoundSpent,
      anchor: this.anchor,
      stated: this.stated,
      unansweredBeatAtMs: this.unansweredBeatAtMs,
    };
  }

  /** Take over the state {@link carry} answered in the shim before this one, and schedule the beat it owes. */
  adopt(carried: ReturnType<KeepaliveCadence["carry"]>): void {
    ({
      paused: this.paused,
      held: this.held,
      lastRoundOwed: this.lastRoundOwed,
      lastRoundSpent: this.lastRoundSpent,
      anchor: this.anchor,
      stated: this.stated,
      unansweredBeatAtMs: this.unansweredBeatAtMs,
    } = carried);
    this.arm("the session was carried into this shim");
  }

  private disarm(): void {
    if (this.handle === undefined) return;
    this.scheduler.clearTimeout(this.handle);
    this.handle = undefined;
  }

  /** Schedule the next beat from the anchor, or none when the cache cannot be kept warm. */
  private arm(reason: string): void {
    this.disarm();
    const anchor = this.anchor;
    if (anchor === undefined) return;
    if (this.held) {
      this.projectLapse(anchor);
      return;
    }
    if (this.paused) return;
    if (this.spares(reason)) return;
    if (!this.keepable(anchor, reason)) {
      this.spendLastRound(anchor, "no beat can keep the cache warm");
      return;
    }
    let dueAtMs = anchor.atMs + this.intervalMs;
    let why = reason;
    if (this.unansweredBeatAtMs !== undefined) {
      const retryAtMs = this.unansweredBeatAtMs + KEEPALIVE_UNANSWERED_RETRY_MS;
      if (retryAtMs > dueAtMs) {
        dueAtMs = retryAtMs;
        why = `${reason}; the last beat went unanswered, so the next waits the retry interval`;
      }
    }
    this.schedule(dueAtMs, Math.max(0, dueAtMs - this.nowMs()), why);
  }

  /**
   * The last round is over (its beat went out, or none could): hold, and
   * project the lapse. The beat's own answer, when it comes, re-anchors and
   * projects again. No last round owed is no change.
   */
  private spendLastRound(anchor: CacheAnchor, why: string): void {
    if (!this.lastRoundOwed) return;
    this.lastRoundOwed = false;
    this.lastRoundSpent = true;
    this.held = true;
    LOGGER.info({ ...anchorContext(anchor), why }, "the last keep-alive round is spent; keep-alives are held and the cache is left to lapse");
    this.projectLapse(anchor);
  }

  /** States when the anchored cache lapses ({@link anchorLapsesAtMs}). */
  private projectLapse(anchor: CacheAnchor): void {
    const lapsesAtMs = anchorLapsesAtMs(anchor);
    LOGGER.debug(
      { ...anchorContext(anchor), lapses_at: new Date(lapsesAtMs).toISOString(), context_tokens: anchor.contextTokens },
      "projected the held cache's lapse",
    );
    this.project(lapsesAtMs, anchor.contextTokens, anchor.atMs, anchor.ttlMs ?? 0);
  }

  /**
   * Whether detached work is live, so no beat may go out: its rewind would
   * kill that work. INFO, once per change, naming the items.
   */
  private spares(reason: string): boolean {
    const work = this.detachedWork();
    if (work.length === 0) return false;
    const statement = `spared:${work.map((item) => item.taskId).join(" ")}`;
    if (this.stated !== statement) {
      this.stated = statement;
      LOGGER.info(
        { ...anchorContext(this.anchor), detached_work: work.map(detachedWorkContext), reason },
        "no keep-alive is scheduled: detached work is live, and the rewind a keep-alive owes would kill it",
      );
    }
    return true;
  }

  /** Whether a beat can still keep the anchored cache warm; INFO when it cannot. */
  private keepable(anchor: CacheAnchor, reason: string): boolean {
    if (anchor.ttlMs === undefined && leftContextCached(anchor)) return true;
    const expiresAtMs = anchorLapsesAtMs(anchor);
    const why = !leftContextCached(anchor)
      ? "the conversation's last request left its context uncached, so a beat would rewrite it all"
      : anchor.ttlMs !== undefined && anchor.ttlMs <= this.intervalMs
        ? "the cache tier is no longer than the keep-alive interval, so no beat can keep it warm"
        : this.nowMs() >= expiresAtMs
          ? "the cache has already lapsed; the cold gate owns the next request"
          : undefined;
    if (why === undefined) return true;
    const statement = `none:${expiresAtMs}:${why}`;
    if (this.stated !== statement) {
      this.stated = statement;
      LOGGER.info(
        { ...anchorContext(anchor), cache_expires_at: new Date(expiresAtMs).toISOString(), interval_ms: this.intervalMs, reason },
        "no keep-alive is scheduled: {why}", { why },
      );
    }
    return false;
  }

  private schedule(dueAtMs: number, delayMs: number, reason: string): void {
    this.handle = this.scheduler.setTimeout(() => {
      this.fire();
    }, delayMs);
    const statement = `beat:${dueAtMs}`;
    if (this.stated === statement) return;
    this.stated = statement;
    LOGGER.info(
      { ...anchorContext(this.anchor), next_beat_at: new Date(dueAtMs).toISOString(), delay_ms: delayMs, interval_ms: this.intervalMs, reason },
      "keep-alive scheduled from the conversation's last request",
    );
  }

  private fire(): void {
    this.handle = undefined;
    const anchor = this.anchor;
    if (anchor === undefined) return;
    if (this.held) {
      LOGGER.logVerbose({ outcome: "skipped_held" }, "keep-alive beat skipped: keep-alives are held");
      return;
    }
    if (this.paused) {
      LOGGER.logVerbose({ outcome: "skipped_turn_in_flight" }, "keep-alive beat skipped: a turn is in flight");
      return;
    }
    // DETACHED WORK IS RE-READ AT THE BEAT, so a beat can never go out over it
    // even if the change that should have disarmed this timer was never told.
    if (this.spares("the beat came due")) return;
    // THE CACHE IS RE-JUDGED AT THE BEAT: a timer that fires late (a sleeping
    // host) must not buy a cold read the schedule never meant to.
    if (!this.keepable(anchor, "the beat came due")) {
      this.spendLastRound(anchor, "no beat can keep the cache warm");
      return;
    }
    this.unansweredBeatAtMs = this.nowMs();
    this.beat();
    if (this.lastRoundOwed) {
      this.spendLastRound(anchor, "the last round's beat came due");
      return;
    }
    // A BEAT THAT MAKES NO REQUEST (skipped, refused) must not end the cadence:
    // the next falls one interval on, and the keep-alive's own answer, when it
    // comes, re-anchors over it.
    if (this.handle === undefined && this.anchor !== undefined && !this.paused && !this.held) {
      const dueAtMs = this.nowMs() + this.intervalMs;
      this.schedule(dueAtMs, this.intervalMs, "the beat went out; the next falls one interval on unless its answer re-anchors");
    }
  }
}

/** Why an asked-for keep-alive may not go out now ({@link KeepaliveCadence.askedBeat}). */
export type AskedBeatRefusal =
  | { readonly kind: "turnInFlight" }
  | { readonly kind: "detachedWorkLive"; readonly liveItems: number }
  | { readonly kind: "cacheLapsed"; readonly lapsedAtMs: number };

/** One live detached-work item, as the cadence and the rewind's invariant name it. */
export interface DetachedWorkItem {
  readonly taskId: string;
  readonly toolUseId?: string;
  readonly taskType?: string;
  readonly description: string;
  readonly turnId?: string;
}

/** A live detached-work item as the log states it. */
export function detachedWorkContext(item: DetachedWorkItem): Record<string, unknown> {
  return {
    task_id: item.taskId,
    tool_use_id: item.toolUseId ?? "",
    task_type: item.taskType ?? "",
    description: item.description,
    turn_id: item.turnId ?? "",
  };
}

/** The anchor as the log states it. */
function anchorContext(anchor: CacheAnchor | undefined): Record<string, unknown> {
  if (anchor === undefined) return {};
  return {
    anchor_at: new Date(anchor.atMs).toISOString(),
    ...(anchor.ttlMs === undefined ? { cache_ttl: "unstated" } : { cache_ttl_ms: anchor.ttlMs }),
    ...coverageContext(anchor),
    context_cached: leftContextCached(anchor),
  };
}
