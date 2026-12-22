/**
 * The keep-alive cadence and the yield it owes a real prompt.
 *
 * WHAT THIS GUARDS: that a user's prompt never builds on the harness's own
 * housekeeping. The failure mode being excluded is a real turn answered in a
 * context whose last several exchanges are keep-alives — the model reads them,
 * the user paid for them, and nothing on any surface says they are there.
 */
import { readFileSync } from "node:fs";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import { overTheWire } from "../over-the-wire.js";
import {
  conversationRecordUuid,
  isKeepalivePrompt,
  KEEPALIVE_INTERVAL_MS,
  KEEPALIVE_UNANSWERED_RETRY_MS,
  KEEPALIVE_PROMPT_MARKER,
  KeepaliveCadence,
  KeepaliveRewind,
  anchorLapsesAtMs,
  transcriptCacheAnchor,
  KeepaliveScope,
  keepaliveFailed,
  keepalivePromptText,
  REAL_SCHEDULER,
  SPAN_UUIDS_PER_TURN,
  detachedWorkContext,
  type DetachedWorkItem,
  type KeepaliveAttribution,
} from "../../src/engine/keepalive.js";
import { SendLedger } from "../../src/engine/sends.js";
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { conversationv1 } from "../../src/proto.js";
import { CACHE_TTL_1H_MS, CACHE_TTL_5M_MS, cacheRequestOf } from "../../src/engine/cold.js";
import type { SdkMessage } from "../../src/sdk/types.js";
import { ManualScheduler } from "./fakes.js";

/** An assistant record, the ONE shape the SDK says `resumeSessionAt` accepts. */
const assistant = (uuid: string): SdkMessage =>
  ({
    type: "assistant",
    uuid,
    session_id: "vendor-1",
    parent_tool_use_id: null,
    message: { role: "assistant", content: [] },
  }) as unknown as SdkMessage;

/** A vendor message of some other type that nonetheless carries a uuid. */
const other = (type: string, uuid: string, subtype?: string): SdkMessage =>
  ({ type, uuid, session_id: "vendor-1", ...(subtype === undefined ? {} : { subtype }) }) as unknown as SdkMessage;

/** The real turn a record arrived under. */
const realTurn = { turnId: "turn-1", keepalive: false } as const;
/** The shim's own keep-alive turn. */
const keepaliveTurn = { turnId: "keepalive-1", keepalive: true } as const;

describe("the keep-alive prompt", () => {
  it("BEGINS with the marker the store and sidecar classify on", () => {
    expect(keepalivePromptText(1).startsWith(KEEPALIVE_PROMPT_MARKER)).toBe(true);
  });

  it("recognizes its own prompts by that prefix, counter and all", () => {
    expect(isKeepalivePrompt(keepalivePromptText(7))).toBe(true);
  });

  it("does not mistake a user's prompt for one", () => {
    expect(isKeepalivePrompt("ship the feature")).toBe(false);
  });

  it("carries the counter it was given, so no two beats are identical", () => {
    // A repeated-identical prompt is the pattern that reinforced the echo loop
    // on 2026-09-17; the counter is what breaks it.
    expect(keepalivePromptText(1)).not.toBe(keepalivePromptText(2));
  });

  it("appends the counter after the instruction", () => {
    expect(keepalivePromptText(42).endsWith("(42)")).toBe(true);
  });
});

describe("the interval", () => {
  it("is fifty-two minutes", () => {
    expect(KEEPALIVE_INTERVAL_MS).toBe(52 * 60 * 1000);
  });

  it("beats inside subscription billing's one-hour cache window", () => {
    // A beat at or past the window would let the cache lapse between beats,
    // which is the exact cost the cadence exists to avoid paying. (The
    // 5-minute ephemeral tier is API billing's window, not subscription
    // billing's, which is why the interval is checked against the 1-hour one.)
    expect(KEEPALIVE_INTERVAL_MS).toBeLessThan(CACHE_TTL_1H_MS);
  });
});

describe("the yield obligation", () => {
  it("owes nothing when no keep-alive has run", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("uuid-1"), realTurn);

    expect(rewind.obligation()).toBeUndefined();
  });

  it("anchors on a GENUINE turn the vendor started on its own", () => {
    // Ruled 2026-10-06: a completed task's turn is real conversation, and a
    // rewind past it would lose it. (A stop's answer is tagged, never adopted.)
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(assistant("adopted-1"), { turnId: "adopted-1", keepalive: false, adopted: true });

    expect(rewind.anchorUuid()).toBe("adopted-1");
  });

  it("never anchors on the answer to a stop the keep-alive's rewind caused", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(assistant("stop-answer-1"), { turnId: "keepalive-1", keepalive: true, consequence: true });

    expect(rewind.anchorUuid()).toBe("real-1");
  });

  it("names the last REAL assistant record as the resume anchor", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.resumeSessionAt).toBe("real-1");
  });

  it("reports which turn the anchor came from", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.anchorTurnId).toBe("turn-1");
  });

  it("never anchors on a keep-alive's own assistant record", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(assistant("keepalive-answer-1"), keepaliveTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.resumeSessionAt).toBe("real-1");
  });

  it("never anchors on the `system:init` uuid", () => {
    // The uuid that killed the owner's session on 2026-09-14: required on the
    // init message, and naming no transcript record.
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(other("system", "19e047a0-init", "init"), realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.resumeSessionAt).toBe("real-1");
  });

  it("never anchors on a `result` uuid", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(other("result", "b64f2741-result", "success"), realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.resumeSessionAt).toBe("real-1");
  });

  it("advances the anchor to a real turn's user record, an interrupted turn's tool result", () => {
    // Ruled 2026-10-06: the turn's own last record anchors, so the next rewind
    // keeps the result an interrupt left after the turn's last answer.
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(userRecord("tool-result-1"), realTurn);

    expect(rewind.anchorUuid()).toBe("tool-result-1");
  });

  it("advances the anchor to a genuine vendor-started turn's user record", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(userRecord("vendor-result-1"), vendorTurn);

    expect(rewind.anchorUuid()).toBe("vendor-result-1");
  });

  it("never anchors on a keep-alive's own user record", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(userRecord("keepalive-tool-result-1"), keepaliveTurn);

    expect(rewind.anchorUuid()).toBe("real-1");
  });

  it("never anchors on a stream event", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord(other("stream_event", "stream-1"), realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.resumeSessionAt).toBe("real-1");
  });

  it("never anchors on a subagent's assistant record, which lives in the subagent's own transcript", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteRecord({ ...assistant("subagent-1"), parent_tool_use_id: "toolu_spawn" } as SdkMessage, realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.resumeSessionAt).toBe("real-1");
  });

  it("never anchors on an assistant record that belongs to no open turn", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("idle-1"), undefined);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()).toBeUndefined();
  });

  it("counts the keep-alive turns being discarded", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteKeepaliveTurn();
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.discardedKeepaliveTurns).toBe(2);
  });

  it("owes nothing for keep-alive turns that PRECEDE the last real record", () => {
    // A keep-alive that ran before the session's first real prompt (nothing to
    // rewind TO, so that prompt carried it) lies BEHIND the real turn's anchor:
    // no rewind can discard it, and counting it made the next keep-alive
    // replace the vendor's query for nothing (2026-10-03, the e2e flake of
    // TestKeepAliveAnswerAfterVendorTurnNeverServed).
    const rewind = new KeepaliveRewind();
    rewind.noteKeepaliveTurn();
    rewind.noteRecord(assistant("real-1"), realTurn);

    expect(rewind.obligation()).toBeUndefined();
  });

  it("counts only the keep-alive turns AFTER the last real record", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteKeepaliveTurn();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.discardedKeepaliveTurns).toBe(1);
  });

  it("owes nothing when no real record exists to rewind TO", () => {
    // Truncating to nothing would discard the session's own opening.
    const rewind = new KeepaliveRewind();
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()).toBeUndefined();
  });

  it("owes nothing once the anchor is cleared at a boundary", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.clearAnchor("the vendor compacted the conversation");
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()).toBeUndefined();
  });

  it("reports no anchor at all once one is cleared", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.clearAnchor("the query was replaced without a rewind");

    expect(rewind.anchorUuid()).toBeUndefined();
  });

  it("clears the debt once the rewind is settled", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteKeepaliveTurn();
    rewind.settled();

    expect(rewind.obligation()).toBeUndefined();
  });

  it("KEEPS the anchor across a settled rewind, which does not cross a boundary", () => {
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteKeepaliveTurn();
    rewind.settled();

    expect(rewind.anchorUuid()).toBe("real-1");
  });
});

/** A `user` record (a tool result, a prompt) of the main conversation. */
const userRecord = (uuid: string): SdkMessage =>
  ({
    type: "user",
    uuid,
    session_id: "vendor-1",
    parent_tool_use_id: null,
    message: { role: "user", content: [] },
  }) as unknown as SdkMessage;

/** A vendor turn the keep-alive's own rewind set off. */
const consequenceTurn = { turnId: "keepalive-1", keepalive: true, consequence: true } as const;
/** A genuine turn the vendor started on its own. */
const vendorTurn = { turnId: "adopted-1", keepalive: false, adopted: true } as const;

/** A rewind anchored on a real turn, with one whole keep-alive turn after it. */
function anchoredWithKeepalive(): KeepaliveRewind {
  const rewind = new KeepaliveRewind();
  rewind.noteRecord(assistant("real-1"), realTurn);
  rewind.noteSend("keepalive-send-1", keepaliveTurn);
  rewind.noteRecord(assistant("keepalive-answer-1"), keepaliveTurn);
  rewind.noteKeepaliveTurn();
  return rewind;
}

/**
 * THE SPAN INVARIANT: a rewind discards only keep-alive material.
 *
 * Everything between the anchor and now must be the keep-alive's own turn or
 * a vendor turn its rewind set off; anything else refuses the rewind, at
 * ERROR, with the content kept.
 */
describe("the span invariant", () => {
  it("lets a rewind discard the keep-alive's own send and answer", () => {
    const rewind = anchoredWithKeepalive();

    expect(rewind.obligation()?.span).toEqual([
      { turnId: "keepalive-1", kind: "keepalive", uuids: ["keepalive-send-1", "keepalive-answer-1"], records: 2 },
    ]);
  });

  it("lets one rewind discard several keep-alives in a row", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("keepalive-send-2", { turnId: "keepalive-2", keepalive: true });
    rewind.noteKeepaliveTurn();

    expect(rewind.obligation()?.span.map((turn) => turn.turnId)).toEqual(["keepalive-1", "keepalive-2"]);
  });

  it("lets a rewind discard a vendor turn the keep-alive's rewind set off", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteRecord(assistant("stop-answer-1"), consequenceTurn);

    expect(rewind.obligation()?.span.map((turn) => turn.kind)).toEqual(["keepalive", "keepalive_consequence"]);
  });

  it("refuses a rewind whose span holds a real prompt", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false });

    expect(rewind.obligation()).toBeUndefined();
  });

  it("keeps a real send filed behind the anchor out of the span", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false }, true);

    expect(rewind.span().map((turn) => turn.kind)).toEqual(["keepalive"]);
    expect(rewind.obligation()).toBeDefined();
  });

  it("refuses a rewind whose span holds a record no turn owns", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteRecord(assistant("orphan-1"), undefined);

    expect(rewind.obligation()).toBeUndefined();
  });

  it("records a refusal at ERROR, naming each offending turn, its kind and its records", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false });
    const mark = logSinkMark();

    rewind.obligation();

    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("the keep-alive rewind is REFUSED"));
    expect({ level: record?.level, offending: record?.context.offending }).toEqual({
      level: "error",
      offending: [{ turn_id: "turn-2", kind: "real", records: 1, uuids: ["real-send-2"] }],
    });
  });

  it("states the offending turns in the refusal's detail text", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false });
    const mark = logSinkMark();

    rewind.obligation();

    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("the keep-alive rewind is REFUSED"));
    expect(record?.context.detail).toBe("real turn turn-2: real-send-2");
  });

  it("names the anchor the refused rewind would have resumed at", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false });
    const mark = logSinkMark();

    rewind.obligation();

    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("the keep-alive rewind is REFUSED"));
    expect(record?.context.resume_session_at).toBe("real-1");
  });

  it("drops the anchor on a refusal, so the content stays for good", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false });

    rewind.obligation();

    expect(rewind.anchorUuid()).toBeUndefined();
  });

  it("settles the debt on a refusal, so it is refused once, not every beat", () => {
    const rewind = anchoredWithKeepalive();
    rewind.noteSend("real-send-2", { turnId: "turn-2", keepalive: false });

    rewind.obligation();

    expect(rewind.debt()).toBe(0);
  });

  it("keeps an outstanding keep-alive's send in the span across a vendor turn that anchored ahead of it", () => {
    // The vendor ran a completed task's turn before answering the keep-alive's
    // send: the anchor lies before the keep-alive's prompt record.
    const rewind = new KeepaliveRewind();
    rewind.noteRecord(assistant("real-1"), realTurn);
    rewind.noteSend("keepalive-send-1", keepaliveTurn);

    rewind.noteRecord(assistant("vendor-answer-1"), vendorTurn);

    expect(rewind.span()).toEqual([
      { turnId: "keepalive-1", kind: "keepalive", uuids: ["keepalive-send-1"], records: 1 },
    ]);
  });

  it("forgets the keep-alive's send once its turn ended", () => {
    const rewind = anchoredWithKeepalive();

    rewind.noteRecord(assistant("vendor-answer-1"), vendorTurn);

    expect(rewind.span()).toEqual([]);
  });

  it("empties the span on a new anchor", () => {
    const rewind = anchoredWithKeepalive();

    rewind.noteRecord(assistant("real-2"), { turnId: "turn-2", keepalive: false });

    expect(rewind.span()).toEqual([]);
  });

  it("empties the span once a rewind is settled", () => {
    const rewind = anchoredWithKeepalive();

    rewind.settled();

    expect(rewind.span()).toEqual([]);
  });

  it("empties the span when the anchor is cleared at a boundary", () => {
    const rewind = anchoredWithKeepalive();

    rewind.clearAnchor("the vendor compacted the conversation");

    expect(rewind.span()).toEqual([]);
  });

  it("tracks nothing while no anchor stands", () => {
    const rewind = new KeepaliveRewind();

    rewind.noteSend("keepalive-send-1", keepaliveTurn);

    expect(rewind.span()).toEqual([]);
  });

  it("keeps a subagent's records out of the span", () => {
    const rewind = anchoredWithKeepalive();

    rewind.noteRecord({ ...assistant("subagent-1"), parent_tool_use_id: "toolu_spawn" } as SdkMessage, vendorTurn);

    expect(rewind.obligation()?.span.map((turn) => turn.kind)).toEqual(["keepalive"]);
  });

  it("keeps a `result` uuid out of the span", () => {
    const rewind = anchoredWithKeepalive();

    rewind.noteRecord(other("result", "vendor-result-1", "success"), vendorTurn);

    expect(rewind.obligation()?.span.map((turn) => turn.kind)).toEqual(["keepalive"]);
  });

  it("lists a re-delivered send's uuid once", () => {
    const rewind = anchoredWithKeepalive();

    rewind.noteSend("keepalive-send-1", keepaliveTurn);

    expect(rewind.span()[0]?.uuids).toEqual(["keepalive-send-1", "keepalive-answer-1"]);
  });

  it("caps the uuids a span turn lists while its record count stays exact", () => {
    const rewind = anchoredWithKeepalive();

    for (let index = 0; index < SPAN_UUIDS_PER_TURN; index++) {
      rewind.noteRecord(assistant(`keepalive-block-${index}`), keepaliveTurn);
    }

    expect([rewind.span()[0]?.uuids.length, rewind.span()[0]?.records]).toEqual([
      SPAN_UUIDS_PER_TURN,
      SPAN_UUIDS_PER_TURN + 2,
    ]);
  });

  it("states the keep-alive debt for a caller that must assert none is owed", () => {
    const rewind = anchoredWithKeepalive();

    expect(rewind.debt()).toBe(1);
  });
});

const MINUTE = 60 * 1000;
/** The instant of the conversation's last real request in the cadence tests. */
const TURN_AT = 1_800_000_000_000;

/** A cadence on a hand-moved clock, counting its beats. */
function cadenceAt(nowMs: number): {
  readonly cadence: KeepaliveCadence;
  readonly scheduler: ManualScheduler;
  readonly clock: { now: number };
  readonly beats: () => number;
  readonly lapses: Array<{ readonly lapsesAtMs: number; readonly contextTokens: number }>;
  /** Every projection's last request and lifetime, in the order of {@link lapses}. */
  readonly anchors: Array<{ readonly lastRequestAtMs: number; readonly cacheTtlMs: number }>;
  /** The session's live detached work, as the cadence reads it: edit it, then tell the cadence. */
  readonly detached: DetachedWorkItem[];
} {
  const scheduler = new ManualScheduler();
  const detached: DetachedWorkItem[] = [];
  const clock = { now: nowMs };
  let beats = 0;
  const lapses: Array<{ readonly lapsesAtMs: number; readonly contextTokens: number }> = [];
  const anchors: Array<{ readonly lastRequestAtMs: number; readonly cacheTtlMs: number }> = [];
  const cadence = new KeepaliveCadence(
    () => beats++,
    (lapsesAtMs, contextTokens, lastRequestAtMs, cacheTtlMs) => {
      lapses.push({ lapsesAtMs, contextTokens });
      anchors.push({ lastRequestAtMs, cacheTtlMs });
    },
    () => detached,
    () => clock.now,
    KEEPALIVE_INTERVAL_MS,
    scheduler,
  );
  return { cadence, scheduler, clock, beats: () => beats, lapses, anchors, detached };
}

/** The 1-hour cache the conversation's last request bought at {@link TURN_AT}. */
const HOUR_CACHE = { atMs: TURN_AT, ttlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 };

describe("the cadence, anchored to the conversation's last request", () => {
  it("schedules a restart 5 minutes after a turn at turn + 52 minutes, not restart + 52", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);

    cadence.start(HOUR_CACHE, "restart");

    expect(scheduler.pendingTimeout()?.delayMs).toBe(47 * MINUTE);
  });

  it("beats AT ONCE on a restart past turn + 52 minutes while the cache is still warm", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + 55 * MINUTE);

    cadence.start(HOUR_CACHE, "restart");

    expect(scheduler.pendingTimeout()?.delayMs).toBe(0);
  });

  it("schedules NO beat on a restart after the cache expired", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + 61 * MINUTE);

    cadence.start(HOUR_CACHE, "restart");

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("never lets repeated restarts push the beat past the cache's expiry", () => {
    // THE 2026-10-06 CHAIN: a turn, then deploy bounces at +5, +21 and +31
    // minutes. Every restart's beat falls at the same turn + 52.
    const dueAt = [5, 21, 31].map((restartAfter) => {
      const { cadence, scheduler, clock } = cadenceAt(TURN_AT + restartAfter * MINUTE);
      cadence.start(HOUR_CACHE, "restart");
      return clock.now + (scheduler.pendingTimeout()?.delayMs ?? Number.NaN);
    });

    expect(dueAt).toEqual([TURN_AT + 52 * MINUTE, TURN_AT + 52 * MINUTE, TURN_AT + 52 * MINUTE]);
  });

  it("schedules NO beat for a 5-minute cache, which a 52-minute cadence cannot keep warm", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + MINUTE);

    cadence.start({ atMs: TURN_AT, ttlMs: CACHE_TTL_5M_MS, contextTokens: 0, cachedTokens: 0 }, "restart");

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("beats one interval after its start when the conversation states no request", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT);

    cadence.start(undefined, "a fresh conversation");

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("beats when its timer fires on a warm cache", () => {
    const { cadence, scheduler, beats } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");

    scheduler.fireTimeout();

    expect(beats()).toBe(1);
  });

  it("does NOT beat when its timer fires after the cache lapsed (a host that slept)", () => {
    const { cadence, scheduler, clock, beats } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    clock.now = TURN_AT + 70 * MINUTE;

    scheduler.fireTimeout();

    expect(beats()).toBe(0);
  });

  it("re-anchors on the beat's own answer: the next beat is that request + 52 minutes", () => {
    // THE STEADY STATE: a beat every 52 minutes of idleness.
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    scheduler.fireTimeout();
    clock.now += 4000;

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: undefined, contextTokens: 0, cachedTokens: 0 });

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("falls one interval on when a beat makes no request", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");

    scheduler.fireTimeout();

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("waits the retry interval after a beat whose turn ended unanswered", () => {
    // THE 2026-10-20 OUTAGE: the beat's turn failed, so no request moved the
    // anchor, and the turn's end re-armed a beat already due.
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    scheduler.fireTimeout();
    cadence.pause();
    clock.now += 1000;

    cadence.resume();

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_UNANSWERED_RETRY_MS - 1000);
  });

  it("beats at once again after an unanswered beat once a request answers", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    scheduler.fireTimeout();
    cadence.pause();
    clock.now += 1000;

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: undefined, contextTokens: 0, cachedTokens: 0 });
    cadence.resume();

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("does not hold back a beat a restart finds due after an unanswered one", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    scheduler.fireTimeout();
    clock.now += 1000;

    cadence.start(HOUR_CACHE, "restart");

    expect(scheduler.pendingTimeout()?.delayMs).toBe(0);
  });

  it("re-anchors on a real turn's request: resuming schedules from that request", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    cadence.pause();
    clock.now = TURN_AT + 30 * MINUTE;
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });
    clock.now = TURN_AT + 31 * MINUTE;

    cadence.resume();

    expect(scheduler.pendingTimeout()?.delayMs).toBe(51 * MINUTE);
  });

  it("revives a lapsed cadence on the next request", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 61 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("keeps the cache's tier across a request that wrote nothing", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + MINUTE);
    cadence.start({ atMs: TURN_AT, ttlMs: CACHE_TTL_5M_MS, contextTokens: 0, cachedTokens: 0 }, "restart");

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: undefined, contextTokens: 0, cachedTokens: 0 });

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("takes the tier a request bought", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + MINUTE);
    cadence.start({ atMs: TURN_AT, ttlMs: CACHE_TTL_5M_MS, contextTokens: 0, cachedTokens: 0 }, "restart");

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });

    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("holds no timer while a turn is in flight", () => {
    // A keep-alive submitted into an open turn would be a second submitter.
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");

    cadence.pause();

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("records a request during a turn without scheduling", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    cadence.pause();

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("holds ONE timer across a second start", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);

    cadence.start(HOUR_CACHE, "restart");
    cadence.start(HOUR_CACHE, "restart");

    expect(scheduler.timeouts.filter((timeout) => timeout.pending)).toHaveLength(1);
  });

  it("clears its timer when stopped", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");

    cadence.stop();

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("schedules nothing after it is stopped, whatever request lands", () => {
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    cadence.stop();

    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });

    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("is a no-op to stop one that never started", () => {
    const { cadence, scheduler } = cadenceAt(TURN_AT);

    cadence.stop();

    expect(scheduler.timeouts).toHaveLength(0);
  });

  it("states the schedule at INFO: the anchor, the cache's tier and the next beat", () => {
    const { cadence } = cadenceAt(TURN_AT + 5 * MINUTE);
    const before = logSinkMark();

    cadence.start(HOUR_CACHE, "restart");

    const record = logRecordsSince(before).find((held) => held.message.includes("keep-alive scheduled"));
    expect([record?.level, record?.context["anchor_at"], record?.context["cache_ttl_ms"], record?.context["next_beat_at"]]).toEqual([
      "info",
      new Date(TURN_AT).toISOString(),
      CACHE_TTL_1H_MS,
      new Date(TURN_AT + 52 * MINUTE).toISOString(),
    ]);
  });

  it("states at INFO why no beat is scheduled for a lapsed cache", () => {
    const { cadence } = cadenceAt(TURN_AT + 61 * MINUTE);
    const before = logSinkMark();

    cadence.start(HOUR_CACHE, "restart");

    const record = logRecordsSince(before).find((held) => held.message.includes("no keep-alive is scheduled"));
    expect([record?.level, record?.context["cache_expires_at"]]).toEqual([
      "info",
      new Date(TURN_AT + CACHE_TTL_1H_MS).toISOString(),
    ]);
  });

  it("does not restate an unchanged schedule", () => {
    const { cadence } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    const before = logSinkMark();

    cadence.resume();

    expect(logRecordsSince(before).filter((held) => held.message.includes("keep-alive scheduled"))).toHaveLength(0);
  });
});

/** The 1-hour cache, above the cold gate's floor. */
const HELD_CACHE = { atMs: TURN_AT, ttlMs: CACHE_TTL_1H_MS, contextTokens: 120_000, cachedTokens: 120_000 };

/** A background shell a real turn left running. */
const WATCHER: DetachedWorkItem = {
  taskId: "bwatch01",
  toolUseId: "toolu_watch",
  taskType: "local_bash",
  description: "tail -f build.log",
  turnId: "turn-1",
};

/** The INFO the cadence states when it spares live detached work. */
const SPARED = "no keep-alive is scheduled: detached work is live, and the rewind a keep-alive owes would kill it";

describe("the cadence spares live detached work", () => {
  it("schedules no beat at a start while detached work is live", () => {
    // Arrange
    const { cadence, scheduler, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    detached.push(WATCHER);

    // Act
    cadence.start(HOUR_CACHE, "restart");

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("cancels the scheduled beat when detached work becomes live", () => {
    // Arrange
    const { cadence, scheduler, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    detached.push(WATCHER);

    // Act
    cadence.detachedWorkChanged();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("schedules no beat when a turn ends with detached work live", () => {
    // Arrange: the turn started the work, so it is live when the turn ends.
    const { cadence, scheduler, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    cadence.pause();
    detached.push(WATCHER);
    cadence.detachedWorkChanged();

    // Act
    cadence.resume();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("schedules no beat on a request answered while detached work is live", () => {
    // Arrange
    const { cadence, scheduler, detached, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    detached.push(WATCHER);
    cadence.detachedWorkChanged();

    // Act
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("skips a beat that comes due while detached work is live, even if no change was told", () => {
    // Arrange: the work went live without the cadence being told, so its timer still stands.
    const { cadence, scheduler, detached, beats } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    detached.push(WATCHER);

    // Act
    scheduler.fireTimeout();

    // Assert
    expect([beats(), scheduler.pendingTimeout()]).toEqual([0, undefined]);
  });

  it("schedules again from the last request when the last detached item ends", () => {
    // Arrange
    const { cadence, scheduler, clock, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    detached.push(WATCHER);
    cadence.start(HOUR_CACHE, "restart");
    clock.now = TURN_AT + 20 * MINUTE;
    detached.length = 0;

    // Act
    cadence.detachedWorkChanged();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(32 * MINUTE);
  });

  it("beats at once when the last detached item ends past the beat's time with the cache still warm", () => {
    // Arrange
    const { cadence, scheduler, clock, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    detached.push(WATCHER);
    cadence.start(HOUR_CACHE, "restart");
    clock.now = TURN_AT + 55 * MINUTE;
    detached.length = 0;

    // Act
    cadence.detachedWorkChanged();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(0);
  });

  it("schedules no beat when the last detached item ends after the cache lapsed", () => {
    // THE ACCEPTED TRADE-OFF: a task outliving the cache costs one cold read.
    const { cadence, scheduler, clock, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    detached.push(WATCHER);
    cadence.start(HOUR_CACHE, "restart");
    clock.now = TURN_AT + 90 * MINUTE;
    detached.length = 0;

    // Act
    cadence.detachedWorkChanged();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("stays spared while one of two detached items is still live", () => {
    // Arrange
    const { cadence, scheduler, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    detached.push(WATCHER, { taskId: "agent01", description: "a background agent" });
    cadence.start(HOUR_CACHE, "restart");
    detached.splice(0, 1);

    // Act
    cadence.detachedWorkChanged();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("keeps a held cadence projecting the lapse while detached work is live", () => {
    // Arrange
    const { cadence, detached, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    detached.push(WATCHER);
    cadence.start(HOUR_CACHE, "restart");

    // Act
    cadence.hold();

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT + CACHE_TTL_1H_MS, contextTokens: 0 }]);
  });

  it("states the spared items at INFO", () => {
    // Arrange
    const { cadence, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    detached.push(WATCHER);
    const mark = logSinkMark();

    // Act
    cadence.detachedWorkChanged();

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message === SPARED);
    expect([record?.level, record?.context.detached_work, record?.context.reason]).toEqual([
      "info",
      [detachedWorkContext(WATCHER)],
      "detached work is live",
    ]);
  });

  it("states an unchanged spare once, not at every request", () => {
    // Arrange
    const { cadence, detached, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    detached.push(WATCHER);
    const mark = logSinkMark();

    // Act
    cadence.detachedWorkChanged();
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });

    // Assert
    expect(logRecordsSince(mark).filter((entry) => entry.message === SPARED)).toHaveLength(1);
  });
});

describe("detachedWorkContext", () => {
  it("names every field of a fully stated item", () => {
    // Act
    const context = detachedWorkContext(WATCHER);

    // Assert
    expect(context).toEqual({
      task_id: "bwatch01",
      tool_use_id: "toolu_watch",
      task_type: "local_bash",
      description: "tail -f build.log",
      turn_id: "turn-1",
    });
  });

  it("states an unstated call, kind and turn as empty", () => {
    // Act
    const context = detachedWorkContext({ taskId: "t9", description: "ambient" });

    // Assert
    expect(context).toEqual({ task_id: "t9", tool_use_id: "", task_type: "", description: "ambient", turn_id: "" });
  });
});

describe("the cadence held while the workspace is hidden", () => {
  it("cancels the scheduled beat on a hold", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");

    // Act
    cadence.hold();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("projects the lapse a tier after the anchor, with the anchor's context, on a hold", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");

    // Act
    cadence.hold();

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT + CACHE_TTL_1H_MS, contextTokens: 120_000 }]);
  });

  it("projects the anchor's last request and tier for the gate the lapse will raise", () => {
    // Arrange
    const { cadence, anchors } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");

    // Act
    cadence.hold();

    // Assert
    expect(anchors).toEqual([{ lastRequestAtMs: TURN_AT, cacheTtlMs: CACHE_TTL_1H_MS }]);
  });

  it("projects the anchor itself as the lapse when no tier is stated", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT);
    cadence.start(undefined, "a fresh conversation");

    // Act
    cadence.hold();

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT, contextTokens: 0 }]);
  });

  it("re-projects the lapse from a request answered while held", () => {
    // Arrange
    const { cadence, clock, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 130_000, cachedTokens: 130_000 });

    // Assert
    expect(lapses.at(-1)).toEqual({ lapsesAtMs: clock.now + CACHE_TTL_1H_MS, contextTokens: 130_000 });
  });

  it("schedules no beat for a request answered while held", () => {
    // Arrange
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 130_000, cachedTokens: 130_000 });

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("schedules no beat for a session held before its start", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.hold();

    // Act
    cadence.start(HELD_CACHE, "restart");

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("projects the lapse at the start of a session held before it", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.hold();

    // Act
    cadence.start(HELD_CACHE, "restart");

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT + CACHE_TTL_1H_MS, contextTokens: 120_000 }]);
  });

  it("schedules no beat when a turn ends while held", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();
    cadence.pause();

    // Act
    cadence.resume();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("schedules the beat from the anchor when it runs again", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    cadence.run();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(47 * MINUTE);
  });

  it("projects nothing when it runs again", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    cadence.run();

    // Assert
    expect(lapses).toHaveLength(1);
  });

  it("changes nothing when asked to run while not held", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    const before = logSinkMark();

    // Act
    cadence.run();

    // Assert
    expect(logRecordsSince(before)).toEqual([]);
  });
});

describe("the cadence's last round, when the workspace is closed", () => {
  it("keeps the beat scheduled from the anchor", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");

    // Act
    cadence.lastRound();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(47 * MINUTE);
  });

  it("projects nothing while the round's beat is owed", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");

    // Act
    cadence.lastRound();

    // Assert
    expect(lapses).toEqual([]);
  });

  it("sends the round's one beat when it comes due", () => {
    // Arrange
    const { cadence, scheduler, beats } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();

    // Act
    scheduler.fireTimeout();

    // Assert
    expect(beats()).toBe(1);
  });

  it("schedules no further beat once the round's beat went out", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();

    // Act
    scheduler.fireTimeout();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("projects the lapse once the round's beat went out", () => {
    // Arrange
    const { cadence, scheduler, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();

    // Act
    scheduler.fireTimeout();

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT + CACHE_TTL_1H_MS, contextTokens: 120_000 }]);
  });

  it("re-projects the lapse from the round's beat's own answer, scheduling no beat", () => {
    // Arrange
    const { cadence, scheduler, clock, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();
    clock.now = TURN_AT + 52 * MINUTE;
    scheduler.fireTimeout();

    // Act
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 121_000, cachedTokens: 121_000 });

    // Assert
    expect({ lapse: lapses.at(-1), pending: scheduler.pendingTimeout() }).toEqual({
      lapse: { lapsesAtMs: clock.now + CACHE_TTL_1H_MS, contextTokens: 121_000 },
      pending: undefined,
    });
  });

  it("holds at once, projecting the lapse, when the cache has already lapsed", () => {
    // Arrange
    const { cadence, scheduler, lapses } = cadenceAt(TURN_AT + 61 * MINUTE);
    cadence.start(HELD_CACHE, "restart");

    // Act
    cadence.lastRound();

    // Assert
    expect({ pending: scheduler.pendingTimeout(), lapses }).toEqual({
      pending: undefined,
      lapses: [{ lapsesAtMs: TURN_AT + CACHE_TTL_1H_MS, contextTokens: 120_000 }],
    });
  });

  it("holds at once, projecting the lapse, for a tier no beat can keep warm", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT + MINUTE);
    cadence.start({ atMs: TURN_AT, ttlMs: CACHE_TTL_5M_MS, contextTokens: 9_000, cachedTokens: 9_000 }, "restart");

    // Act
    cadence.lastRound();

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT + CACHE_TTL_5M_MS, contextTokens: 9_000 }]);
  });

  it("holds when a beat that came due late finds the cache lapsed", () => {
    // Arrange
    const { cadence, scheduler, clock, beats, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();
    clock.now = TURN_AT + 61 * MINUTE;

    // Act
    scheduler.fireTimeout();

    // Assert
    expect({ beats: beats(), lapses }).toEqual({
      beats: 0,
      lapses: [{ lapsesAtMs: TURN_AT + CACHE_TTL_1H_MS, contextTokens: 120_000 }],
    });
  });

  it("grants no second round once the first is spent", () => {
    // Arrange
    const { cadence, scheduler, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();
    scheduler.fireTimeout();

    // Act
    cadence.lastRound();

    // Assert
    expect({ pending: scheduler.pendingTimeout(), projections: lapses.length }).toEqual({ pending: undefined, projections: 2 });
  });

  it("runs again from the anchor after a spent round when asked to run", () => {
    // Arrange
    const { cadence, scheduler, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();
    clock.now = TURN_AT + 52 * MINUTE;
    scheduler.fireTimeout();
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 121_000, cachedTokens: 121_000 });

    // Act
    cadence.run();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("runs on, beating every interval, when asked to run while the round is owed", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();
    cadence.run();

    // Act
    scheduler.fireTimeout();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(KEEPALIVE_INTERVAL_MS);
  });

  it("grants a round to a cadence held but never given one", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    cadence.lastRound();

    // Assert
    expect(scheduler.pendingTimeout()?.delayMs).toBe(47 * MINUTE);
  });

  it("drops an owed round on a hold", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();

    // Act
    cadence.hold();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("records the spent round at INFO with why it ended", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.lastRound();
    const before = logSinkMark();

    // Act
    scheduler.fireTimeout();

    // Assert
    const record = logRecordsSince(before).find(
      (entry) => entry.message === "the last keep-alive round is spent; keep-alives are held and the cache is left to lapse",
    );
    expect([record?.level, record?.context.why]).toEqual(["info", "the last round's beat came due"]);
  });
});

/**
 * REAL_SCHEDULER is the cadence's default (every unit test above injects
 * ManualScheduler instead), wired in production whenever `createEngine` is
 * not handed a scheduler override. Pin the real timer wiring directly rather
 * than only through the fake.
 */
describe("a keep-alive asked for (SendKeepalive)", () => {
  it("allows one into a held cache that is still warm", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + 30 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toBeUndefined();
  });

  it("allows one into a short-tier cache the scheduled beat would leave alone", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + 2 * MINUTE);
    cadence.start({ atMs: TURN_AT, ttlMs: CACHE_TTL_5M_MS, contextTokens: 0, cachedTokens: 0 }, "restart");

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toBeUndefined();
  });

  it("allows one when no tier is stated", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT);
    cadence.start(undefined, "a fresh conversation");

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toBeUndefined();
  });

  it("refuses one while a turn is in flight", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    cadence.pause();

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toEqual({ kind: "turnInFlight" });
  });

  it("refuses one while detached work is live, naming how much", () => {
    // Arrange
    const { cadence, detached } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HOUR_CACHE, "restart");
    detached.push(WATCHER);

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toEqual({ kind: "detachedWorkLive", liveItems: 1 });
  });

  it("refuses one into a cache that has lapsed, naming when it lapsed", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + CACHE_TTL_1H_MS);
    cadence.start(HOUR_CACHE, "restart");

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toEqual({ kind: "cacheLapsed", lapsedAtMs: TURN_AT + CACHE_TTL_1H_MS });
  });

  it("leaves a held cadence held: no beat is scheduled after asking", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(HELD_CACHE, "restart");
    cadence.hold();

    // Act
    cadence.askedBeat();

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });

  it("fails hard when asked of a cadence that was never started", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT);

    // Act, Assert
    expect(() => cadence.askedBeat()).toThrow(/never started or has stopped/);
  });
});

// THE INCIDENT'S SHAPE (torch-human-cancel-hang, 2026-11-11): a request that
// sent ~950k tokens, of which only a 35,089-token prefix was cached.
const UNCACHED_REQUEST = { writtenTtlMs: undefined, contextTokens: 951_544, cachedTokens: 35_089 };
const UNCACHED_CACHE = { atMs: TURN_AT, ttlMs: CACHE_TTL_1H_MS, contextTokens: 951_544, cachedTokens: 35_089 };

describe("a cache whose last request left its context uncached", () => {
  it("lapses AT the anchoring request, whatever its tier", () => {
    expect(anchorLapsesAtMs(UNCACHED_CACHE)).toBe(TURN_AT);
  });

  it("lapses a tier after a cached request", () => {
    expect(anchorLapsesAtMs({ ...UNCACHED_CACHE, cachedTokens: 951_544 })).toBe(TURN_AT + CACHE_TTL_1H_MS);
  });

  it("lapses at the anchor when no tier is stated", () => {
    expect(anchorLapsesAtMs({ ...UNCACHED_CACHE, ttlMs: undefined, cachedTokens: 951_544 })).toBe(TURN_AT);
  });

  it("refuses the asked keep-alive as lapsed at the anchoring request, inside the tier", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(UNCACHED_CACHE, "restart");

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toEqual({ kind: "cacheLapsed", lapsedAtMs: TURN_AT });
  });

  it("records the refusal with the coverage that decided it", () => {
    // Arrange
    const { cadence } = cadenceAt(TURN_AT + 52 * MINUTE);
    cadence.start(UNCACHED_CACHE, "restart");
    const before = logSinkMark();

    // Act
    cadence.askedBeat();

    // Assert
    const record = logRecordsSince(before).find((r) => r.message.includes("the asked keep-alive is refused as lapsed"));
    expect([record?.level, record?.context.context_tokens, record?.context.cached_tokens, record?.context.uncached_tokens, record?.context.context_cached]).toEqual([
      "info",
      951_544,
      35_089,
      916_455,
      false,
    ]);
  });

  it("refuses the asked keep-alive once a live request leaves the context uncached", () => {
    // Arrange
    const { cadence, clock } = cadenceAt(TURN_AT);
    cadence.start(HOUR_CACHE, "restart");
    clock.now = TURN_AT + 5 * MINUTE;
    cadence.noteRequest({ ...UNCACHED_REQUEST, atMs: clock.now });
    clock.now = TURN_AT + 57 * MINUTE;

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toEqual({ kind: "cacheLapsed", lapsedAtMs: TURN_AT + 5 * MINUTE });
  });

  it("records the uncaching request with its coverage when it is noted", () => {
    // Arrange
    const { cadence, clock } = cadenceAt(TURN_AT);
    cadence.start(HOUR_CACHE, "restart");
    const before = logSinkMark();

    // Act
    cadence.noteRequest({ ...UNCACHED_REQUEST, atMs: clock.now });

    // Assert
    const record = logRecordsSince(before).find((r) => r.message.includes("left the conversation's context uncached"));
    expect([record?.level, record?.context.uncached_tokens]).toEqual(["info", 916_455]);
  });

  it("allows the asked keep-alive again once a later request caches the context", () => {
    // Arrange
    const { cadence, clock } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(UNCACHED_CACHE, "restart");
    cadence.noteRequest({ atMs: clock.now, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 951_600, cachedTokens: 951_598 });

    // Act
    const refusal = cadence.askedBeat();

    // Assert
    expect(refusal).toBeUndefined();
  });

  it("projects a held lapse at the anchoring request", () => {
    // Arrange
    const { cadence, lapses } = cadenceAt(TURN_AT + 5 * MINUTE);
    cadence.start(UNCACHED_CACHE, "restart");

    // Act
    cadence.hold();

    // Assert
    expect(lapses).toEqual([{ lapsesAtMs: TURN_AT, contextTokens: 951_544 }]);
  });

  it("schedules no beat of its own", () => {
    // Arrange
    const { cadence, scheduler } = cadenceAt(TURN_AT + 5 * MINUTE);

    // Act
    cadence.start(UNCACHED_CACHE, "restart");

    // Assert
    expect(scheduler.pendingTimeout()).toBeUndefined();
  });
});

describe("REAL_SCHEDULER", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });

  afterEach(() => {
    vi.useRealTimers();
  });

  it("setInterval beats the handler on the given cadence", () => {
    const beats: number[] = [];
    REAL_SCHEDULER.setInterval(() => beats.push(1), 10);

    vi.advanceTimersByTime(35);

    expect(beats.length).toBe(3);
  });

  it("clearInterval stops further beats", () => {
    const beats: number[] = [];
    const handle = REAL_SCHEDULER.setInterval(() => beats.push(1), 10);

    vi.advanceTimersByTime(15);
    REAL_SCHEDULER.clearInterval(handle);
    vi.advanceTimersByTime(100);

    expect(beats.length).toBe(1);
  });

  it("setTimeout fires the handler once after the delay", () => {
    const beats: number[] = [];
    REAL_SCHEDULER.setTimeout(() => beats.push(1), 10);

    vi.advanceTimersByTime(35);

    expect(beats.length).toBe(1);
  });

  it("clearTimeout stops a pending timer", () => {
    const beats: number[] = [];
    const handle = REAL_SCHEDULER.setTimeout(() => beats.push(1), 10);

    REAL_SCHEDULER.clearTimeout(handle);
    vi.advanceTimersByTime(35);

    expect(beats.length).toBe(0);
  });
});

/** The client uuid the keep-alive send carries in these tests. */
const KEEPALIVE_SEND = "00000000-0000-4000-8000-00000000ka01";
/** Some OTHER send's client uuid. */
const OTHER_SEND = "00000000-0000-4000-8000-00000000re01";

/** The echo a reply frame carries: the complete list and the single field. */
const stampedWith = (send: string): Record<string, unknown> => ({
  user_message_uuid: send,
  user_message_uuids: [send],
});

/** A top-level assistant frame, optionally naming the send it answers. */
const reply = (stamp: Record<string, unknown> = {}): SdkMessage =>
  ({ ...assistant("assistant-uuid"), ...stamp });

/** A top-level stream event, optionally naming the send it answers. */
const streamEvent = (stamp: Record<string, unknown> = {}): SdkMessage =>
  ({
    type: "stream_event",
    uuid: "stream-uuid",
    session_id: "vendor-1",
    parent_tool_use_id: null,
    event: { type: "message_start" },
    ...stamp,
  }) as unknown as SdkMessage;

/** A thinking-progress frame, optionally naming the send it answers. */
const thinkingTokens = (stamp: Record<string, unknown> = {}): SdkMessage =>
  ({
    type: "system",
    subtype: "thinking_tokens",
    estimated_tokens: 10,
    estimated_tokens_delta: 10,
    uuid: "thinking-uuid",
    session_id: "vendor-1",
    ...stamp,
  }) as unknown as SdkMessage;

/** A turn's result, optionally naming the send it answers. */
const result = (stamp: Record<string, unknown> = {}): SdkMessage =>
  ({ ...other("result", "result-uuid", "success"), ...stamp });

/** A subagent's frame inside whatever turn is running: never stamped. */
const subagentReply = (parent = "toolu_spawn", opens: readonly string[] = []): SdkMessage =>
  ({
    ...assistant("subagent-uuid"),
    parent_tool_use_id: parent,
    message: { role: "assistant", content: opens.map((id) => ({ type: "tool_use", id, name: "Agent", input: {} })) },
  }) as unknown as SdkMessage;

/** A top-level reply that opens `toolu_spawn`, optionally naming the send it answers. */
const spawningReply = (stamp: Record<string, unknown> = {}): SdkMessage =>
  ({
    ...reply(stamp),
    message: { role: "assistant", content: [{ type: "tool_use", id: "toolu_spawn", name: "Agent", input: {} }] },
  }) as unknown as SdkMessage;

/** A vendor task's lifecycle message, naming the call that opened it when `toolUseId` is given. */
const taskMessage = (subtype: string, taskId: string, toolUseId?: string): SdkMessage =>
  ({
    type: "system",
    subtype,
    task_id: taskId,
    ...(toolUseId === undefined ? {} : { tool_use_id: toolUseId }),
    uuid: `${subtype}-uuid`,
    session_id: "vendor-1",
  }) as unknown as SdkMessage;

/**
 * The keep-alive scope AS THE SESSION DRIVES IT: beside the one send ledger
 * that reads every echo (engine/sends.ts). Its keep-alive send is registered in
 * the ledger the way the session registers every send, and each message is
 * attributed by the ledger first and tagged by the scope from that verdict.
 */
class LedgeredScope {
  readonly ledger = new SendLedger();
  readonly scope = new KeepaliveScope();

  begin(uuid: string, turnId: string): void {
    this.scope.begin(uuid, turnId);
    this.ledger.sent({ uuid, turnId, keepalive: true });
  }

  attribute(message: SdkMessage): KeepaliveAttribution {
    return this.scope.attribute(message, this.ledger.attribute(message));
  }

  abandon(reason: string): void {
    const held = this.scope.pendingUuid();
    this.scope.abandon(reason);
    if (held !== undefined) this.ledger.forget("keepalive-1", reason);
  }

  queryBound(): void {
    this.scope.queryBound();
    this.ledger.queryBound();
  }

  pendingUuid(): string | undefined {
    return this.scope.pendingUuid();
  }

  /** A real send pushed onto the query, as the session registers it. */
  sent(uuid: string, turnId: string): void {
    this.ledger.sent({ uuid, turnId, keepalive: false });
  }

  rewound(): void {
    this.queryBound();
    this.scope.rewound();
  }

  producing(): boolean {
    return this.scope.producing();
  }

  spawned(toolUseId: string): boolean {
    return this.scope.spawned(toolUseId);
  }
}

/** A scope with no keep-alive pending. */
function idleScope(): LedgeredScope {
  return new LedgeredScope();
}

/** A scope with the keep-alive send pending. */
function pendingScope(): LedgeredScope {
  const scope = new LedgeredScope();
  scope.begin(KEEPALIVE_SEND, "keepalive-1");
  return scope;
}

/**
 * THE KEEP-ALIVE TURN SCOPE.
 *
 * WHAT THIS GUARDS: that the tag every row and push of a vendor message carries
 * comes from the SEND the vendor says the message answers, never from what was
 * open when it arrived. The failure mode being excluded is the leak of
 * 2026-09-23: a turn the vendor ran on its own closed the keep-alive, and the
 * keep-alive's own answer then arrived untagged and was served.
 */
describe("the keep-alive turn scope", () => {
  it("tags nothing while no keep-alive is pending", () => {
    // Arrange
    const scope = idleScope();

    // Act
    const tagged = scope.attribute(reply(stampedWith(OTHER_SEND)));

    // Assert
    expect(tagged).toEqual({ keepalive: false, endsKeepalive: false });
  });

  it.each([
    ["a top-level assistant message", reply],
    ["a top-level stream event", streamEvent],
    ["a thinking-progress frame", thinkingTokens],
  ])("tags %s that names the keep-alive's send", (_name, frame) => {
    // Arrange
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(frame(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(tagged).toEqual({ keepalive: true, endsKeepalive: false });
  });

  it("tags a frame whose batch list names the keep-alive among other sends", () => {
    // Arrange
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(
      reply({ user_message_uuid: OTHER_SEND, user_message_uuids: [KEEPALIVE_SEND, OTHER_SEND] }),
    );

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("falls back to the single field when the producer states no list", () => {
    // Arrange
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(reply({ user_message_uuid: KEEPALIVE_SEND }));

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("carries the tag to the keep-alive turn's later, unstamped frames", () => {
    // Arrange: the vendor stamps only the FIRST reply of each kind.
    const scope = pendingScope();
    scope.attribute(streamEvent(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("carries the tag to the frame of a subagent the keep-alive spawned", () => {
    // Arrange: the subagent is the keep-alive's only because its reply opened it.
    const scope = pendingScope();
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(subagentReply());

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("does not tag a backgrounded subagent's frame arriving during the keep-alive's turn", () => {
    // Arrange: THE 2026-09-15 SEQUENCE — a real turn launched the subagent in
    // the background, and its frames keep arriving while the keep-alive runs.
    const scope = pendingScope();
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(subagentReply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("carries the tag to a subagent the keep-alive's own subagent spawned", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));
    scope.attribute(subagentReply("toolu_spawn", ["toolu_nested"]));

    // Act
    const tagged = scope.attribute(subagentReply("toolu_nested"));

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("does not tag a task notification for work the keep-alive did not start", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(taskMessage("task_notification", "task-bg", "toolu_background"));

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("tags the start of a task the keep-alive's own call opened", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(taskMessage("task_started", "task-ka", "toolu_spawn"));

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("tags an update of a task the keep-alive started", () => {
    // Arrange: an update names only the task, which the start bound to the call.
    const scope = pendingScope();
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));
    scope.attribute(taskMessage("task_started", "task-ka", "toolu_spawn"));

    // Act
    const tagged = scope.attribute(taskMessage("task_updated", "task-ka"));

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("does not tag an update of a task the keep-alive did not start", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(taskMessage("task_updated", "task-bg"));

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("answers spawned() for a call the keep-alive's turn opened", () => {
    // Arrange
    const scope = pendingScope();

    // Act
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(scope.spawned("toolu_spawn")).toBe(true);
  });

  it("does not remember a call a turn it did not tag opened", () => {
    // Arrange
    const scope = pendingScope();

    // Act: a real turn's reply opens the call.
    scope.attribute(spawningReply(stampedWith(OTHER_SEND)));

    // Assert
    expect(scope.spawned("toolu_spawn")).toBe(false);
  });

  it("forgets its spawns once its own result closes the scope", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));

    // Act
    scope.attribute(result(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(scope.spawned("toolu_spawn")).toBe(false);
  });

  it("forgets its spawns when abandoned", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(spawningReply(stampedWith(KEEPALIVE_SEND)));

    // Act
    scope.abandon("the vendor query died");

    // Assert
    expect(scope.spawned("toolu_spawn")).toBe(false);
  });

  it("ignores a stamp on a subagent frame", () => {
    // Arrange: a subagent frame is never the one that names a turn's send.
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute({ ...subagentReply(), ...stampedWith(KEEPALIVE_SEND) });

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("closes the scope on the keep-alive's own result", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Act
    const tagged = scope.attribute(result(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect([tagged, scope.pendingUuid()]).toEqual([{ keepalive: true, endsKeepalive: true }, undefined]);
  });

  it("closes the scope on a stamped result that follows no reply at all", () => {
    // Arrange: a turn a hook refused answers with its result alone.
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(result(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(tagged).toEqual({ keepalive: true, endsKeepalive: true });
  });

  it("does not tag a turn whose first reply names no send", () => {
    // Arrange: the vendor's own task-notification turn, while the keep-alive waits.
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("tags the turn the vendor runs to answer a stop the keep-alive's rewind caused", () => {
    // Arrange: the rewind replaced the query; the vendor reports the old
    // query's background shell as stopped, then answers that in a turn.
    const scope = pendingScope();
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "stopped" } as SdkMessage);

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("ends that turn as the keep-alive's without ending the keep-alive", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "stopped" } as SdkMessage);
    scope.attribute(reply());

    // Act
    const tagged = scope.attribute(result());

    // Assert
    expect([tagged, scope.pendingUuid()]).toEqual([{ keepalive: true, endsKeepalive: false }, KEEPALIVE_SEND]);
  });

  it("serves a turn answering a genuine completion beside the keep-alive", () => {
    // Arrange: a completed background task, not a stop.
    const scope = pendingScope();
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "completed" } as SdkMessage);

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("tags the turn answering a stop a REAL prompt's rewind caused, with no keep-alive pending", () => {
    // Arrange: the rewind ran for a real prompt; the stop is reported ahead
    // of that prompt's own turn (the ship-gns replay).
    const scope = idleScope();
    scope.rewound();
    scope.sent("real-send-1", "turn-1");
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "stopped" } as SdkMessage);

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("stops watching for the rewind's stop once the send's own turn began", () => {
    // Arrange
    const scope = idleScope();
    scope.rewound();
    scope.sent("real-send-1", "turn-1");
    scope.attribute(reply(stampedWith("real-send-1")));
    scope.attribute(result(stampedWith("real-send-1")));
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "stopped" } as SdkMessage);

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("serves a stop's answer after a query binding that was no rewind", () => {
    // Arrange: a user's own stop of a task, on an ordinary query.
    const scope = idleScope();
    scope.queryBound();
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "stopped" } as SdkMessage);

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("claims no later vendor turn once the stop's turn ended", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute({ ...other("system", "notif-1", "task_notification"), task_id: "t-1", status: "stopped" } as SdkMessage);
    scope.attribute(reply());
    scope.attribute(result());

    // Act
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("keeps the keep-alive pending across a vendor turn's unstamped result", () => {
    // Arrange: THE 2026-09-23 SEQUENCE — the vendor's own turn ends first.
    const scope = pendingScope();
    scope.attribute(reply());

    // Act
    const tagged = scope.attribute(result());

    // Assert
    expect([tagged, scope.pendingUuid()]).toEqual([{ keepalive: false, endsKeepalive: false }, KEEPALIVE_SEND]);
  });

  it("keeps the keep-alive pending across a vendor turn with no reply at all", () => {
    // Arrange: the observed vendor turn was an `init` and a `result`, nothing else.
    const scope = pendingScope();
    scope.attribute(other("system", "init-uuid", "init"));

    // Act
    const tagged = scope.attribute(result());

    // Assert
    expect([tagged.keepalive, scope.pendingUuid()]).toEqual([false, KEEPALIVE_SEND]);
  });

  it("recognizes the keep-alive's answer after a vendor turn ran first", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply());
    scope.attribute(result());

    // Act
    const tagged = scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(tagged.keepalive).toBe(true);
  });

  it("leaves a vendor turn's frames untagged before it folds the keep-alive in", () => {
    // Arrange: a running meta turn takes the queued keep-alive in mid-turn.
    const scope = pendingScope();

    // Act
    const before = scope.attribute(reply());

    // Assert
    expect(before.keepalive).toBe(false);
  });

  it("tags a vendor turn's frames from the moment it folds the keep-alive in", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply());

    // Act
    const after = scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(after.keepalive).toBe(true);
  });

  it("does not tag a turn whose first stream event names no send", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(streamEvent());

    // Act: the same turn's later blocks carry no stamp either.
    const tagged = scope.attribute(reply());

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("does not tag a frame that names some other send", () => {
    // Arrange
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(reply(stampedWith(OTHER_SEND)));

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("leaves a turn's unstamped preamble untagged", () => {
    // Arrange: nothing before the first reply says whose turn it is.
    const scope = pendingScope();

    // Act
    const tagged = scope.attribute(other("system", "init-uuid", "init"));

    // Assert
    expect(tagged.keepalive).toBe(false);
  });

  it("forgets the running turn when a new query is bound", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Act
    scope.queryBound();

    // Assert
    expect([scope.producing(), scope.pendingUuid()]).toEqual([false, KEEPALIVE_SEND]);
  });

  it("answers producing() while the keep-alive's turn runs", () => {
    // Arrange
    const scope = pendingScope();

    // Act
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Assert
    expect(scope.producing()).toBe(true);
  });

  it("REFUSES a second keep-alive while one is unanswered", () => {
    // Arrange
    const scope = pendingScope();

    // Act
    const second = (): void => scope.begin("another-send", "keepalive-2");

    // Assert
    expect(second).toThrow(/keepalive-2 began while keepalive-1 was still unanswered/);
  });

  it("closes the scope without an answer when abandoned", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply(stampedWith(KEEPALIVE_SEND)));

    // Act
    scope.abandon("the vendor query died");

    // Assert
    expect([scope.pendingUuid(), scope.producing()]).toEqual([undefined, false]);
  });

  it("records an abandoned keep-alive at INFO through the canonical logger", () => {
    // Arrange
    const scope = pendingScope();
    const before = logSinkMark();

    // Act
    scope.abandon("the vendor query died");

    // Assert
    expect(
      logRecordsSince(before).map((record) => [record.level, record.message, record.context.reason]),
    ).toContainEqual(["info", "a keep-alive's turn scope closed WITHOUT its answer", "the vendor query died"]);
  });

  it("records nothing when abandoning with no keep-alive pending", () => {
    // Arrange
    const scope = idleScope();
    const before = logSinkMark();

    // Act
    scope.abandon("nothing was pending");

    // Assert
    expect(logRecordsSince(before)).toEqual([]);
  });

  it("records a vendor turn ending under a waiting keep-alive at INFO", () => {
    // Arrange
    const scope = pendingScope();
    scope.attribute(reply());
    const before = logSinkMark();

    // Act
    scope.attribute(result());

    // Assert
    expect(logRecordsSince(before).map((record) => [record.level, record.message])).toContainEqual([
      "info",
      "a vendor turn the keep-alive did not start ended; the keep-alive's own turn stays open",
    ]);
  });
});

describe("conversationRecordUuid", () => {
  it.each([
    { name: "a main-thread assistant record", message: { type: "assistant", uuid: "a1", parent_tool_use_id: null }, expected: "a1" },
    { name: "a main-thread user record", message: { type: "user", uuid: "u1", parent_tool_use_id: null }, expected: "u1" },
    { name: "a subagent's record", message: { type: "assistant", uuid: "a1", parent_tool_use_id: "toolu_1" }, expected: undefined },
    { name: "a result", message: { type: "result", uuid: "r1" }, expected: undefined },
    { name: "a record with an empty uuid", message: { type: "assistant", uuid: "", parent_tool_use_id: null }, expected: undefined },
    { name: "a record with no uuid", message: { type: "user", parent_tool_use_id: null }, expected: undefined },
  ])("answers $name as $expected", ({ message, expected }) => {
    // Act
    const uuid = conversationRecordUuid(message as never);

    // Assert
    expect(uuid).toBe(expected);
  });

  it("is the one test session.ts books records by: every rewind booking goes through the shared helpers", () => {
    // Arrange
    const source = readFileSync(new URL("../../src/engine/session.ts", import.meta.url), "utf8");

    // Act
    const noteRecordSites = source.match(/rewind\.noteRecord\(/g) ?? [];
    const noteSendSites = source.match(/rewind\.noteSend\(/g) ?? [];

    // Assert: one call each, inside noteConversationRecord and noteSendRecord,
    // so the rewind and the fork point can never count different records.
    expect(noteRecordSites).toHaveLength(1);
    expect(noteSendSites).toHaveLength(1);
    expect(source).toMatch(/function noteConversationRecord\([^)]*\): void \{\n\s+rewind\.noteRecord\(/);
    expect(source).toMatch(/function noteSendRecord\([^)]*\): void \{\n\s+rewind\.noteSend\(/);
  });
});

describe("the anchor a transcript's last request states", () => {
  const FACTS = { contextTokens: 951_544, cachedTokens: 35_089, sawUsage: true, lastRequestAtMs: TURN_AT, cacheTtlMs: CACHE_TTL_1H_MS, prompts: 3 };

  it("anchors at the last request, with its tier and its coverage", () => {
    expect(transcriptCacheAnchor(FACTS)).toEqual({ atMs: TURN_AT, ttlMs: CACHE_TTL_1H_MS, contextTokens: 951_544, cachedTokens: 35_089 });
  });
});

describe("keepaliveFailed", () => {
  const failureFrame = (failure: MessageInitShape<typeof conversationv1.AgentFailureSchema>): conversationv1.AgentFrame =>
    create(conversationv1.AgentFrameSchema, {
      result: { case: "failure", value: create(conversationv1.AgentFailureSchema, failure) },
    });
  const detailOf = (update: conversationv1.SessionUpdate | undefined): string | undefined =>
    update?.update.case === "keepaliveFailed" ? update.update.value.detail : undefined;

  it("states nothing for a keep-alive that succeeded, whose answer is its restated lapse", () => {
    // Arrange.
    const frame = create(conversationv1.AgentFrameSchema, {
      result: { case: "success", value: create(conversationv1.AgentSuccessSchema, {}) },
    });

    // Act / Assert.
    expect(keepaliveFailed(frame)).toBeUndefined();
  });

  it("states the vendor's own sentence when the API failed the request", () => {
    // Arrange.
    const frame = failureFrame({
      errors: ["an earlier error"],
      failure: {
        case: "apiRequestFailed",
        value: create(conversationv1.ApiRequestFailedSchema, {
          message: "API Error: Can't reach the API server — check your internet or DNS (ENOTFOUND)",
        }),
      },
    });

    // Act / Assert.
    expect(detailOf(keepaliveFailed(frame))).toBe("API Error: Can't reach the API server — check your internet or DNS (ENOTFOUND)");
  });

  it("states the last error when the failure carries no sentence of its own", () => {
    // Arrange.
    const frame = failureFrame({
      errors: ["first", "last"],
      failure: { case: "executionError", value: create(conversationv1.AgentExecutionErrorSchema, {}) },
    });

    // Act / Assert.
    expect(detailOf(keepaliveFailed(frame))).toBe("last");
  });

  it("states the failure's arm when the vendor gave no words at all", () => {
    // Arrange.
    const frame = failureFrame({
      failure: { case: "executionError", value: create(conversationv1.AgentExecutionErrorSchema, {}) },
    });

    // Act / Assert.
    expect(detailOf(keepaliveFailed(frame))).toBe("executionError");
  });
});

describe("a live request is anchored at the transcript's instant, never the receipt's", () => {
  const REQUEST_AT = TURN_AT + 10 * MINUTE;
  const RECEIPT_SKEW_MS = 4;

  it("anchors the held projection at the request's own instant, not the clock at receipt", () => {
    // Arrange
    const { cadence, clock, anchors } = cadenceAt(TURN_AT);
    cadence.start(HOUR_CACHE, "restart");
    cadence.hold();
    clock.now = REQUEST_AT + RECEIPT_SKEW_MS;
    anchors.length = 0;

    // Act
    cadence.noteRequest({ atMs: REQUEST_AT, writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 10, cachedTokens: 10 });

    // Assert
    expect(anchors.at(-1)?.lastRequestAtMs).toBe(REQUEST_AT);
  });

  it("names the same instant as the transcript reading of the same request", () => {
    // Arrange
    const timestamp = new Date(REQUEST_AT).toISOString();
    const record = { type: "assistant", timestamp, message: { usage: { input_tokens: 1, cache_read_input_tokens: 9, cache_creation_input_tokens: 0 } } };
    const request = cacheRequestOf(record as never);
    const { cadence, clock, anchors } = cadenceAt(TURN_AT);
    cadence.start(HOUR_CACHE, "restart");
    cadence.hold();
    clock.now = REQUEST_AT + RECEIPT_SKEW_MS;
    anchors.length = 0;

    // Act
    cadence.noteRequest(request as never);

    // Assert
    expect(anchors.at(-1)?.lastRequestAtMs).toBe(Date.parse(timestamp));
  });

  it("fails hard when the answered request states no instant", () => {
    // Arrange
    const { cadence, clock } = cadenceAt(TURN_AT);
    cadence.start(HOUR_CACHE, "restart");

    // Act
    const note = () => cadence.noteRequest({ writtenTtlMs: undefined, contextTokens: 0, cachedTokens: 0 });

    // Assert
    expect(note).toThrow(/without a timestamp/);
  });
});

describe("the cadence carried between shims", () => {
  it("beats when the last shim's next beat was due", () => {
    // Arrange
    const last = cadenceAt(TURN_AT + 5 * MINUTE);
    last.cadence.start(HOUR_CACHE, "start");
    const next = cadenceAt(TURN_AT + 20 * MINUTE);

    // Act
    next.cadence.adopt(overTheWire(last.cadence.carry()));

    // Assert
    expect(next.scheduler.pendingTimeout()?.delayMs).toBe(32 * MINUTE);
  });

  it("states no lapse the last shim already stated", () => {
    // Arrange
    const last = cadenceAt(TURN_AT + 5 * MINUTE);
    last.cadence.start(HOUR_CACHE, "start");
    const next = cadenceAt(TURN_AT + 20 * MINUTE);

    // Act
    next.cadence.adopt(overTheWire(last.cadence.carry()));

    // Assert
    expect(next.lapses).toEqual([]);
  });

  it("schedules no beat for a session whose beats were paused", () => {
    // Arrange
    const last = cadenceAt(TURN_AT + 5 * MINUTE);
    last.cadence.start(HOUR_CACHE, "start");
    last.cadence.pause();
    const next = cadenceAt(TURN_AT + 20 * MINUTE);

    // Act
    next.cadence.adopt(overTheWire(last.cadence.carry()));

    // Assert
    expect(next.scheduler.pendingTimeout()).toBeUndefined();
  });
});

describe("a keep-alive under way keeps a session from being handed over", () => {
  it("has nothing in the way with no keep-alive sent", () => {
    expect(new KeepaliveScope().uncarried).toBeUndefined();
  });

  it("names the keep-alive once one was sent", () => {
    // Arrange
    const scope = new KeepaliveScope();

    // Act
    scope.begin("uuid-1", "keepalive-1");

    // Assert
    expect(scope.uncarried).toBe("a keep-alive is running");
  });
});
