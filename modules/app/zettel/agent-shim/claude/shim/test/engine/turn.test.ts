/**
 * The turn verbs.
 *
 * WHAT THIS GUARDS: the two invariants a consumer cannot see being broken. One
 * turn is in flight STRUCTURALLY — a second StartTurn is refused, never queued,
 * because a queue nobody can see makes the daemon's model of what is pending
 * silently untrue. The one wait is behind the shim's OWN keep-alive, which no
 * consumer can see either: that StartTurn opens its turn, once, when the
 * keep-alive leaves the slot. And the prompt row is DURABLE before the prompt is submitted
 * (R15) — a crash between the two would leave a turn's activity hanging under a
 * prompt that was never recorded.
 */
import { overTheWire } from "../over-the-wire.js";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError } from "@connectrpc/connect";
import { describe, expect, it, vi } from "vitest";
import { logRecordsSince, logSinkMark, type LogRecord } from "../log-records.js";
import { conversationv1, shimv1 } from "../../src/proto.js";
import { PersistenceError, type AgentPageSession, type PersistEntry } from "../../src/store/persistence.js";
import { ForegroundUnitTable } from "../../src/engine/foreground.js";
import { PermissionGate } from "../../src/engine/permission-gate.js";
import { LiveWorkTable } from "../../src/engine/detached.js";
import { SessionIdentity, createAgentIdentityStore } from "../../src/engine/identity.js";
import {
  buildPrompt,
  joinsShimPrompt,
  promptEntry,
  shimTurnName,
  STARTED_TURNS_REMEMBERED,
  textSaid,
  TurnEngine,
  vendorSaid,
  type OpenTurn,
  type SessionContext,
} from "../../src/engine/turn.js";
import { RecordingPersistence, ScriptedQuery } from "./fakes.js";
import { saidContent } from "../../src/engine/said-content.js";
import { mkdtempSync } from "node:fs";
import os from "node:os";
import path from "node:path";
import type { SdkTaskStartedMessage } from "../../src/sdk/types.js";
import type { TranscriptHolds } from "../../src/engine/rollback.js";

const TURN = create(conversationv1.TurnIdSchema, { value: "turn-1" });
/** A turn other than {@link TURN}: a second start that is NOT a repeat. */
const OTHER_TURN = create(conversationv1.TurnIdSchema, { value: "turn-2" });

interface Harness {
  readonly turns: TurnEngine;
  readonly persistence: RecordingPersistence;
  readonly query: ScriptedQuery;
  readonly live: LiveWorkTable;
  readonly gate: PermissionGate;
  readonly foreground: ForegroundUnitTable;
  readonly submitted: { said: conversationv1.UserSaid; keepalive: boolean; sentBy: shimv1.StartTurnSentBy | undefined }[];
  open: OpenTurn | undefined;
  /** What `SessionContext.adoptedTurn()` answers: a turn the vendor started beside the slot. */
  adopted: OpenTurn | undefined;
  identity: SessionIdentity | undefined;
  submitRejects: Error | undefined;
  /** Every prompt sent to join the running turn, with the turn it joins. */
  readonly joins: { prompt: conversationv1.AgentPrompt; turn: string; into: string }[];
  /** When set, `SessionContext.joinRunningTurn` throws it, as a refused push does. */
  joinRejects: Error | undefined;
  /** When set, `SessionContext.joinRunningTurn`'s admission rejects with it, as a held peer message's does. */
  joinAdmissionRejects: Error | undefined;
  /** What the session answers for askOpen(): whether an ask blocks the vendor. */
  askOpen: boolean;
  /** What the vendor transcript holds of each turn's prompt; absent unless set. */
  readonly recorded: Map<string, TranscriptHolds>;
  /** The sender every join was pushed with, in order. */
  readonly joinSentBys: (shimv1.StartTurnSentBy | undefined)[];
  /** What this session's `knowsAgent` answers. */
  knows: boolean;
  /** When set, `SessionContext.query()` answers absence, as a dead query does. */
  queryDead: boolean;
  /** What `SessionContext.shimTurnEnded()` answers; set by {@link openKeepalive}. */
  keepaliveEnd: Promise<void> | undefined;
  /** What `SessionContext.keepaliveYieldBudgetMs` answers. */
  yieldBudgetMs: number;
  /**
   * Every reading session the engine registered with the session, in order.
   *
   * The teardown concludes a watcher through exactly this registration, so it
   * is the only handle a test has on the conclusion the handler observes.
   */
  readonly watchers: AgentPageSession[];
  /** How many of those registrations the engine has dropped. */
  watchersEnded: number;
  /** What `SessionContext.shellRunStart` answers, by run value. */
  readonly shellStarts: Map<string, PersistEntry>;
  /**
   * Every stop command the engine held for a turn's terminal, in order, and
   * whether the vendor interrupt had already been sent when it was held.
   */
  /** Every unit the engine told the fold the user asked to move, in order. */
  readonly userDetaches: string[];
  /** Every such request the engine retired, with why, in order. */
  readonly retiredUserDetaches: { toolUseId: string; why: string }[];
  readonly stopCommands: {
    turn: string;
    command: conversationv1.AgentInterruptedByUser | undefined;
    afterInterrupt: boolean;
  }[];
  /** Every turn the engine started the bounded stop wait for, with whether its slot was already released. */
  readonly stopsIssued: { turn: string; released: boolean }[];
}

async function harness(persistence: RecordingPersistence = new RecordingPersistence()): Promise<Harness> {
  const foreground = new ForegroundUnitTable();
  const query = new ScriptedQuery();
  const live = new LiveWorkTable();
  const identity = await SessionIdentity.fresh(
    createAgentIdentityStore(mkdtempSync(path.join(os.tmpdir(), "shim-turn-")), "ws000000"),
    () => "agent-1",
  );
  const gate = new PermissionGate({
    mainAgentId: () => identity.agentId,
    agentFor: () => undefined,
    persist: (entries) => persistence.write(entries),
    keepalive: () => false,
    turn: () => undefined,
    nowMs: () => 1,
    onPermissionModeSet: () => undefined,
    onAskOpened: () => undefined,
    unattended: () => false,
    remoteControl: () => false,
  });
  const state: Harness = {
    turns: undefined as unknown as TurnEngine,
    persistence,
    query,
    live,
    gate,
    foreground,
    submitted: [],
    open: undefined,
    adopted: undefined,
    identity,
    submitRejects: undefined,
    joins: [],
    joinRejects: undefined,
    joinAdmissionRejects: undefined,
    joinSentBys: [],
    askOpen: false,
    recorded: new Map<string, TranscriptHolds>(),
    knows: true,
    queryDead: false,
    keepaliveEnd: undefined,
    yieldBudgetMs: 60_000,
    watchers: [] as AgentPageSession[],
    watchersEnded: 0,
    stopCommands: [],
    stopsIssued: [],
    shellStarts: new Map<string, PersistEntry>(),
    userDetaches: [],
    retiredUserDetaches: [],
  };
  const context: SessionContext = {
    persistence,
    foreground,
    noteUserDetach: (toolUseId) => state.userDetaches.push(toolUseId),
    retireUserDetach: (toolUseId, why) => state.retiredUserDetaches.push({ toolUseId, why }),
    gate,
    live,
    identity: () => state.identity,
    query: () => (state.queryDead ? undefined : query),
    nowMs: () => 1,
    openTurn: () => state.open,
    adoptedTurn: () => state.adopted,
    shimTurnEnded: () =>
      state.open?.keepalive === true || state.open?.adopted === true ? state.keepaliveEnd : undefined,
    get keepaliveYieldBudgetMs() {
      return state.yieldBudgetMs;
    },
    watcherOpened: (_agent, page) => {
      state.watchers.push(page);
      return () => {
        state.watchersEnded++;
      };
    },
    bashWatcherOpened: () => () => undefined,
    shellRunStart: (work) => state.shellStarts.get(work.value),
    concludeStoppedRuns: () => undefined,
    knowsAgent: () => state.knows,
    submit: (said, turn, sentBy) => {
      if (state.submitRejects !== undefined) return Promise.reject(state.submitRejects);
      state.submitted.push({ said, keepalive: turn.keepalive, sentBy });
      return Promise.resolve();
    },
    setOpenTurn: (turn) => {
      state.open = turn;
    },
    joinRunningTurn: (prompt, turn, into, sentBy) => {
      if (state.joinRejects !== undefined) throw state.joinRejects;
      state.joins.push({ prompt, turn: turn.id.value, into: into.id.value });
      state.joinSentBys.push(sentBy);
      return state.joinAdmissionRejects === undefined ? Promise.resolve() : Promise.reject(state.joinAdmissionRejects);
    },
    askOpen: () => state.askOpen,
    promptRecorded: (turnId) => state.recorded.get(turnId) ?? { kind: "absent" },
    releaseTurn: (turn) => {
      if (state.open === turn) state.open = undefined;
      if (state.adopted === turn) state.adopted = undefined;
    },
    noteStopCommand: (turn, command) => {
      state.stopCommands.push({ turn: turn.value, command, afterInterrupt: query.calls.includes("interrupt") });
    },
    stopIssued: (turn) => {
      state.stopsIssued.push({ turn: turn.id.value, released: state.open !== turn && state.adopted !== turn });
    },
  };
  return Object.assign(state, { turns: new TurnEngine(context) });
}

function startTurn(
  turn: conversationv1.TurnId = TURN,
  origin: conversationv1.PromptOrigin = conversationv1.PromptOrigin.USER_SENT,
): shimv1.StartTurnRequest {
  return create(shimv1.StartTurnRequestSchema, {
    turn,
    said: textSaid("do the thing"),
    origin,
  });
}

function failureKind(response: { result: { case?: string; value?: unknown } }): string | undefined {
  const failure = response.result.value as { kind?: { case?: string }; cause?: { case?: string } };
  return failure?.kind?.case ?? failure?.cause?.case;
}

const KEEPALIVE_TURN = create(conversationv1.TurnIdSchema, { value: "keepalive-1" });

/**
 * Put the shim's own keep-alive in the slot; the returned callback makes it
 * leave, as the session's one slot writer does (open cleared, then released).
 */
function openKeepalive(h: Harness): () => void {
  let release = (): void => {};
  h.keepaliveEnd = new Promise<void>((resolve) => {
    release = resolve;
  });
  h.open = { id: KEEPALIVE_TURN, keepalive: true, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.KEEPALIVE };
  return () => {
    h.open = undefined;
    h.keepaliveEnd = undefined;
    release();
  };
}

/** Whether `promise` has settled, observed without waiting on a clock. */
async function settled(promise: Promise<unknown>): Promise<boolean> {
  let done = false;
  void promise.then(
    () => {
      done = true;
    },
    () => {
      done = true;
    },
  );
  for (let turn = 0; turn < 20; turn++) await Promise.resolve();
  return done;
}

describe("StartTurn behind the shim's own keep-alive", () => {
  it("does not answer while the keep-alive holds the slot", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const starting = h.turns.startTurn(startTurn());

    // Assert
    expect(await settled(starting)).toBe(false);
  });

  it("interrupts the keep-alive a real prompt waits behind", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const starting = h.turns.startTurn(startTurn());
    await settled(starting);

    // Assert
    expect(h.query.calls).toEqual(["interrupt"]);
  });

  it("keeps the keep-alive in the slot after the interrupt until its own result closes it", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const starting = h.turns.startTurn(startTurn());
    await settled(starting);

    // Assert
    expect(h.open?.id.value).toBe("keepalive-1");
  });

  it("logs the keep-alive interrupt at INFO with both turns named", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    const mark = logSinkMark();

    // Act
    await settled(h.turns.startTurn(startTurn()));

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("interrupted the keep-alive"));
    expect(record).toMatchObject({ level: "info", context: { turn_id: "turn-1", keepalive_turn: "keepalive-1" } });
  });

  it("logs a refused keep-alive interrupt at ERROR with its cause", async () => {
    // Arrange
    const h = await harness();
    h.query.interruptRejects = new Error("vendor said no");
    openKeepalive(h);
    const mark = logSinkMark();

    // Act
    await settled(h.turns.startTurn(startTurn()));

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("the vendor refused the interrupt"));
    expect(record).toMatchObject({
      level: "error",
      context: { turn_id: "turn-1", keepalive_turn: "keepalive-1", cause: "vendor said no" },
    });
  });

  it("still opens the turn when the keep-alive interrupt was refused and the keep-alive then leaves", async () => {
    // Arrange
    const h = await harness();
    h.query.interruptRejects = new Error("vendor said no");
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());
    await settled(starting);

    // Act
    leave();
    const response = await starting;

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("waits without an interrupt when no vendor query runs under the keep-alive", async () => {
    // Arrange
    const h = await harness();
    h.queryDead = true;
    openKeepalive(h);

    // Act
    await settled(h.turns.startTurn(startTurn()));

    // Assert
    expect(h.query.calls).toEqual([]);
  });

  it("never interrupts the network-resume turn a prompt waits behind", async () => {
    // Arrange
    const h = await harness();
    openShimPrompt(h, conversationv1.VendorCallCause.NETWORK_RESUME);

    // Act
    await settled(h.turns.startTurn(startTurn()));

    // Assert
    expect(h.query.calls).toEqual([]);
  });

  it("opens the turn once the keep-alive leaves the slot", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());

    // Act
    leave();
    const response = await starting;

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("delivers the waiting prompt exactly once", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());

    // Act
    leave();
    await starting;

    // Assert
    expect(h.submitted.map((entry) => [saidContent(entry.said), entry.keepalive])).toEqual([["do the thing", false]]);
  });

  it("writes no prompt row while it waits", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const starting = h.turns.startTurn(startTurn());
    await settled(starting);

    // Assert
    expect(h.persistence.buffered.map((entry) => entry.upsertKey)).not.toContain("prompt:turn-1");
  });

  it("answers with the requested turn, never the keep-alive's", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());

    // Act
    leave();
    const response = await starting;

    // Assert
    expect(response.result.case === "success" ? response.result.value.prompt?.id?.value : undefined).toBe("turn-1");
  });

  it("reports a start in flight while it waits", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    void h.turns.startTurn(startTurn());

    // Assert
    expect(h.turns.startInFlight()).toBe(true);
  });

  it("reports no start in flight once the waiting start has opened its turn", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());

    // Act
    leave();
    await starting;

    // Assert
    expect(h.turns.startInFlight()).toBe(false);
  });

  it("refuses a second StartTurn that arrives while the first waits", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const first = h.turns.startTurn(startTurn());

    // Act
    const second = await h.turns.startTurn(startTurn(OTHER_TURN));
    leave();
    await first;

    // Assert
    expect([failureKind(second), h.submitted.length]).toEqual(["turnAlreadyOpen", 1]);
  });

  it("answers query_dead when the vendor query died under the keep-alive", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());

    // Act
    h.queryDead = true;
    leave();
    const response = await starting;

    // Assert
    expect(failureKind(response)).toBe("queryDead");
  });

  it("records the wait at info when it begins", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    const before = logSinkMark();

    // Act
    const starting = h.turns.startTurn(startTurn());
    await settled(starting);

    // Assert
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "info",
        message:
          "a StartTurn arrived while the shim's own turn runs; it waits for that turn to end, then opens its turn",
      }),
    );
  });

  it("refuses vendor_refused when the keep-alive outlasts the bound", async () => {
    // Arrange: a keep-alive that never leaves, and a bound that expires.
    const h = await harness();
    openKeepalive(h);
    h.yieldBudgetMs = 1;

    // Act
    const response = await h.turns.startTurn(startTurn());

    // Assert
    expect(failureKind(response)).toBe("vendorRefused");
  });

  it("delivers nothing when the keep-alive outlasts the bound", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    h.yieldBudgetMs = 1;

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect([h.submitted.length, h.open?.keepalive]).toEqual([0, true]);
  });

  it("records the expired bound at error", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    h.yieldBudgetMs = 1;
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "error",
        message:
          "a StartTurn waited out its budget behind the shim's own turn; refusing the turn undelivered",
      }),
    );
  });

  it("refuses undelivered when the caller aborts while it waits", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    const caller = new AbortController();
    const starting = h.turns.startTurn(startTurn(), caller.signal);

    // Act
    caller.abort();
    const response = await starting;

    // Assert
    expect([failureKind(response), h.submitted.length]).toEqual(["vendorRefused", 0]);
  });

  it("refuses undelivered when the caller had already aborted", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    const caller = new AbortController();
    caller.abort();

    // Act
    const response = await h.turns.startTurn(startTurn(), caller.signal);

    // Assert
    expect([failureKind(response), h.submitted.length]).toEqual(["vendorRefused", 0]);
  });

  it("does not deliver an abandoned start when the keep-alive later leaves", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const caller = new AbortController();
    const starting = h.turns.startTurn(startTurn(), caller.signal);
    caller.abort();
    await starting;

    // Act
    leave();
    await settled(Promise.resolve());

    // Assert
    expect(h.submitted).toEqual([]);
  });

  it("records an abandoned wait at info", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);
    const caller = new AbortController();
    const starting = h.turns.startTurn(startTurn(), caller.signal);
    const before = logSinkMark();

    // Act
    caller.abort();
    await starting;

    // Assert
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "info",
        message:
          "the caller abandoned a StartTurn while it waited behind the shim's own turn; nothing was delivered",
      }),
    );
  });

  it("lets a KillTurn for the waiting turn interrupt it once it opens", async () => {
    // Arrange
    const h = await harness();
    const leave = openKeepalive(h);
    const starting = h.turns.startTurn(startTurn());
    const killing = h.turns.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN }));

    // Act
    leave();
    const [, killed] = await Promise.all([starting, killing]);

    // Assert
    expect([killed.result.case, h.query.calls.includes("interrupt"), h.open]).toEqual(["success", true, undefined]);
  });

  it("answers a KillTurn that finds only the keep-alive open as no_turn_open", async () => {
    // Arrange: the consumer's own turn ended; the keep-alive holds the slot.
    const h = await harness();
    openKeepalive(h);

    // Act
    const response = await h.turns.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN }));

    // Assert
    expect(failureKind(response)).toBe("noTurnOpen");
  });

  it("never interrupts the keep-alive for a KillTurn", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    await h.turns.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN }));

    // Assert
    expect([h.query.calls.includes("interrupt"), h.open?.keepalive]).toEqual([false, true]);
  });

  it("answers a main-agent stop that finds only the keep-alive open as nothing running", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const response = await h.turns.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        input: create(conversationv1.AgentInputSchema, { input: { case: "stop", value: create(conversationv1.AgentStopSchema, {}) } }),
      }),
    );

    // Assert
    expect([failureKind(response), h.query.calls.includes("interrupt")]).toEqual(["nothingRunning", false]);
  });

  it("keeps a KillTurn for the waiting turn waiting past the ordinary start budget", async () => {
    // Arrange: the clock is the suite's, so the 1s budget can be passed
    // without waiting on it.
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    try {
      const h = await harness();
      openKeepalive(h);
      void h.turns.startTurn(startTurn());
      const killing = h.turns.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN }));

      // Act
      vi.advanceTimersByTime(1_500);

      // Assert
      expect(await settled(killing)).toBe(false);
    } finally {
      vi.useRealTimers();
    }
  });
});

describe("the prompt row", () => {
  it("is keyed by the turn", () => {
    const agent = create(conversationv1.AgentIdSchema, { value: "agent-1" });
    const prompt = buildPrompt(TURN, agent, textSaid("x"), conversationv1.PromptOrigin.USER_SENT);

    expect(promptEntry(prompt, agent, false).upsertKey).toBe("prompt:turn-1");
  });

  it("is stamped with the turn it opens", () => {
    const agent = create(conversationv1.AgentIdSchema, { value: "agent-1" });
    const prompt = buildPrompt(TURN, agent, textSaid("x"), conversationv1.PromptOrigin.USER_SENT);

    expect(promptEntry(prompt, agent, false).turn?.value).toBe("turn-1");
  });

  it("is flagged keep-alive for the shim's own turns", () => {
    const agent = create(conversationv1.AgentIdSchema, { value: "agent-1" });
    const prompt = buildPrompt(TURN, agent, textSaid("x"), conversationv1.PromptOrigin.UNSPECIFIED);

    expect(promptEntry(prompt, agent, true).keepalive).toBe(true);
  });
});

describe("StartTurn", () => {
  it("accepts the prompt and returns it as delivered", async () => {
    const h = await harness();

    const response = await h.turns.startTurn(startTurn());

    expect(response.result.case).toBe("success");
  });

  it("adopts the daemon's TurnId rather than minting one", async () => {
    const h = await harness();

    const response = await h.turns.startTurn(startTurn());

    expect(
      response.result.case === "success" ? response.result.value.prompt?.id?.value : undefined,
    ).toBe("turn-1");
  });

  it("addresses the prompt to the main agent — the WatchAgent address", async () => {
    const h = await harness();

    const response = await h.turns.startTurn(startTurn());

    expect(
      response.result.case === "success" ? response.result.value.prompt?.agent?.value : undefined,
    ).toBe("agent-1");
  });

  it("writes the prompt row DURABLY (R15)", async () => {
    const h = await harness();

    await h.turns.startTurn(startTurn());

    expect(h.persistence.durable.map((entry) => entry.upsertKey)).toEqual(["prompt:turn-1"]);
  });

  it("has that ack BEFORE it submits", async () => {
    // The order is the whole of R15: a crash between the two must never leave a
    // turn's activity hanging under a prompt nothing recorded.
    const h = await harness();
    const order: string[] = [];
    const durable = h.persistence.writeDurable.bind(h.persistence);
    h.persistence.writeDurable = async (entries) => {
      await durable(entries);
      order.push("durable");
    };
    const submitted = h.submitted;
    Object.defineProperty(submitted, "push", {
      value: (...items: { said: conversationv1.UserSaid; keepalive: boolean }[]) => {
        order.push("submit");
        return Array.prototype.push.apply(submitted, items);
      },
    });

    await h.turns.startTurn(startTurn());

    expect(order).toEqual(["durable", "submit"]);
  });

  it("still opens the turn when the store cannot ack the prompt row", async () => {
    // A STORE OUTAGE IS NOT A REFUSED TURN: the vendor can still do the work,
    // and letting the PersistenceError escape answered Code.Internal, which
    // the daemon cannot tell from a shim defect.
    const h = await harness();
    h.persistence.writeDurable = () =>
      Promise.reject(new PersistenceError("store_unavailable", "the store is down"));

    const response = await h.turns.startTurn(startTurn());

    expect(response.result.case).toBe("success");
  });

  it("does NOT re-queue a prompt row the writer already holds", async () => {
    // The writer keeps a durable row it could not ack on its own ordered
    // buffer; a second copy queued here would be written twice.
    const h = await harness();
    h.persistence.writeDurable = () =>
      Promise.reject(new PersistenceError("store_unavailable", "the store is down"));

    await h.turns.startTurn(startTurn());

    expect(h.persistence.buffered.map((entry) => entry.upsertKey)).not.toContain("prompt:turn-1");
  });

  it("still opens the turn when the store refuses the prompt row as malformed", async () => {
    // The writer has named the row at ERROR and raised the converter defect;
    // the turn is the vendor's work and still runs.
    const h = await harness();
    h.persistence.writeDurable = () =>
      Promise.reject(new PersistenceError("invalid_request", "the store refused a durable row as malformed"));

    const response = await h.turns.startTurn(startTurn());

    expect(response.result.case).toBe("success");
  });

  it("states at ERROR that the unacked prompt row is held by the retry buffer", async () => {
    // Arrange.
    const h = await harness();
    h.persistence.writeDurable = () =>
      Promise.reject(new PersistenceError("store_unavailable", "the store is down"));
    const before = logSinkMark();

    // Act.
    await h.turns.startTurn(startTurn());

    // Assert.
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "error",
        message: "the prompt row could not be acked before the turn; the retry buffer holds it in order",
      }),
    );
  });

  it("states at ERROR that the store refused the prompt row as malformed", async () => {
    // Arrange.
    const h = await harness();
    h.persistence.writeDurable = () =>
      Promise.reject(new PersistenceError("invalid_request", "the store refused a durable row as malformed"));
    const before = logSinkMark();

    // Act.
    await h.turns.startTurn(startTurn());

    // Assert.
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "error",
        message: "the store refused the prompt row as malformed; the turn runs without it",
      }),
    );
  });

  it("does NOT swallow a non-persistence failure of the prompt write", async () => {
    const h = await harness();
    h.persistence.writeDurable = () => Promise.reject(new Error("a defect, not an outage"));

    await expect(h.turns.startTurn(startTurn())).rejects.toThrow("a defect, not an outage");
  });

  it("REFUSES a second StartTurn while one is open", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());

    const second = await h.turns.startTurn(startTurn(OTHER_TURN));

    expect(failureKind(second)).toBe("turnAlreadyOpen");
  });

  it("REFUSES a StartTurn while another is still being started", async () => {
    // Arrange: the first start is held inside its durable prompt write.
    const h = await harness();
    const durable = h.persistence.writeDurable.bind(h.persistence);
    let release = (): void => {};
    const blocked = new Promise<void>((resolve) => {
      release = resolve;
    });
    h.persistence.writeDurable = async (entries) => {
      await blocked;
      await durable(entries);
    };
    const first = h.turns.startTurn(startTurn());

    // Act
    const second = await h.turns.startTurn(startTurn(OTHER_TURN));
    release();
    await first;

    // Assert
    expect(failureKind(second)).toBe("turnAlreadyOpen");
  });

  it("records the refusal of a StartTurn that overlaps another start at debug", async () => {
    // Arrange
    const h = await harness();
    h.persistence.writeDurable = () => new Promise<void>(() => {});
    void h.turns.startTurn(startTurn());
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn(OTHER_TURN));

    // Assert
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "debug",
        message: "refused a StartTurn because another StartTurn is still being started",
      }),
    );
  });

  it("does not queue the refused prompt", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());

    await h.turns.startTurn(startTurn(OTHER_TURN));

    expect(h.submitted).toHaveLength(1);
  });

  it("refuses when no session has been started", async () => {
    const h = await harness();
    h.identity = undefined;

    expect(failureKind(await h.turns.startTurn(startTurn()))).toBe("noSession");
  });

  it("refuses with the vendor's wording when the submission fails", async () => {
    const h = await harness();
    h.submitRejects = new Error("the binary said no");

    expect(failureKind(await h.turns.startTurn(startTurn()))).toBe("vendorRefused");
  });

  it("does not leave the turn open after a refused submission", async () => {
    const h = await harness();
    h.submitRejects = new Error("no");

    await h.turns.startTurn(startTurn());

    expect(h.open).toBeUndefined();
  });
});

/** The record a repeated StartTurn writes. */
const REPEAT_MESSAGE =
  "a StartTurn repeated a turn id this shim already started; nothing is started again and the original's success is answered";

/** The repeated-start record written since `before`, if any. */
function repeatRecord(before: number): LogRecord | undefined {
  return logRecordsSince(before).find((record) => record.message === REPEAT_MESSAGE);
}

/** A StartTurn asking to join the running turn (`join_running_turn`). */
function joinTurn(turn: conversationv1.TurnId = OTHER_TURN): shimv1.StartTurnRequest {
  return create(shimv1.StartTurnRequestSchema, {
    turn,
    said: textSaid("also cover the edge case"),
    origin: conversationv1.PromptOrigin.USER_SENT,
    joinRunningTurn: true,
  });
}

/** A daemon turn standing in the send slot. */
function openDaemonTurn(h: Harness): OpenTurn {
  h.open = { id: TURN, keepalive: false, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.USER_PROMPT };
  return h.open;
}

describe("the vendor note on a prompt", () => {
  it("sends what was said untouched when there is no note", () => {
    const said = textSaid("do the thing");
    expect(vendorSaid(said, undefined)).toBe(said);
  });

  it("sends what was said untouched when the note is empty", () => {
    const said = textSaid("do the thing");
    expect(vendorSaid(said, "")).toBe(said);
  });

  it("closes what was said with the note, marked as the harness's own", () => {
    const blocks = vendorSaid(textSaid("do the thing"), "the work was cut for this").content?.blocks ?? [];
    expect(blocks.map((block) => (block.block.case === "text" ? block.block.value.text : block.block.case))).toEqual([
      "do the thing",
      "<system-reminder>the work was cut for this</system-reminder>",
    ]);
  });

  it("sends the vendor the note with the prompt", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: TURN,
        said: textSaid("do it the other way"),
        origin: conversationv1.PromptOrigin.USER_SENT,
        vendorNote: "the work was cut for this",
      }),
    );

    // Assert
    expect(saidContent(h.submitted[0]?.said ?? textSaid(""))).toContain("<system-reminder>the work was cut for this</system-reminder>");
  });

  it("keeps the note off the prompt row", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: TURN,
        said: textSaid("do it the other way"),
        origin: conversationv1.PromptOrigin.USER_SENT,
        vendorNote: "the work was cut for this",
      }),
    );

    // Assert
    const row = h.persistence.durable.find((entry) => entry.item.kind === "prompt");
    const said = row?.item.kind === "prompt" ? row.item.prompt.said : undefined;
    expect(saidContent(said ?? textSaid(""))).toBe("do it the other way");
  });
});

describe("a reply's quote", () => {
  /** A prompt replying to an earlier bubble: the quote block, then the words. */
  function quotedSaid(): conversationv1.UserSaid {
    return create(conversationv1.UserSaidSchema, {
      content: create(conversationv1.UserContentSchema, {
        blocks: [
          create(conversationv1.UserContentBlockSchema, {
            block: { case: "quote", value: create(conversationv1.UserQuoteBlockSchema, { text: "the quote" }) },
          }),
          ...(textSaid("my words").content?.blocks ?? []),
        ],
      }),
    });
  }

  it("keeps its own block on the prompt row, so a replay still tells it from the words", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: TURN,
        said: quotedSaid(),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    // Assert
    const row = h.persistence.durable.find((entry) => entry.item.kind === "prompt");
    const blocks = row?.item.kind === "prompt" ? (row.item.prompt.said?.content?.blocks ?? []) : [];
    expect(blocks.map((block) => block.block.case)).toEqual(["quote", "text"]);
  });

  it("reaches the vendor as text ahead of the words", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: TURN,
        said: quotedSaid(),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    // Assert
    expect(saidContent(h.submitted[0]?.said ?? textSaid(""))).toBe("the quote\nmy words");
  });
});

describe("StartTurn for a prompt the vendor already recorded", () => {
  it("refuses the start as prompt_recorded", async () => {
    // Arrange
    const h = await harness();
    h.recorded.set(TURN.value, { kind: "recorded" });

    // Act
    const response = await h.turns.startTurn(startTurn());

    // Assert
    expect(response.result.case === "failure" ? response.result.value.kind.case : "accepted").toBe("promptRecorded");
  });

  it("pushes nothing and opens no turn for a start refused as prompt_recorded", async () => {
    // Arrange
    const h = await harness();
    h.recorded.set(TURN.value, { kind: "recorded" });

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect({ submitted: h.submitted.length, open: h.open, rows: h.persistence.durable.length + h.persistence.buffered.length }).toEqual({
      submitted: 0,
      open: undefined,
      rows: 0,
    });
  });

  it("logs the refused start at ERROR naming the turn", async () => {
    // Arrange
    const h = await harness();
    h.recorded.set(TURN.value, { kind: "recorded" });
    const mark = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(
      logRecordsSince(mark).find((entry) => entry.message.startsWith("refused a StartTurn whose prompt the vendor already recorded")),
    ).toMatchObject({ level: "error", context: { turn_id: TURN.value, join_running_turn: false } });
  });

  it("refuses a join as prompt_recorded and pushes nothing", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.recorded.set(OTHER_TURN.value, { kind: "recorded" });

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect({
      kind: response.result.case === "failure" ? response.result.value.kind.case : "accepted",
      joins: h.joins.length,
    }).toEqual({ kind: "promptRecorded", joins: 0 });
  });

  it("refuses the start as vendor_refused when the transcript cannot be read", async () => {
    // Arrange
    const h = await harness();
    h.recorded.set(TURN.value, { kind: "unreadable", detail: "EACCES" });

    // Act
    const response = await h.turns.startTurn(startTurn());

    // Assert
    expect({
      kind: response.result.case === "failure" ? response.result.value.kind.case : "accepted",
      submitted: h.submitted.length,
    }).toEqual({ kind: "vendorRefused", submitted: 0 });
  });

  it("delivers a start whose prompt the transcript does not hold", async () => {
    // Arrange
    const h = await harness();

    // Act
    const response = await h.turns.startTurn(startTurn());

    // Assert
    expect({ result: response.result.case, submitted: h.submitted.length }).toEqual({ result: "success", submitted: 1 });
  });
});

describe("StartTurn joining the running turn", () => {
  it("refuses a join as ask_open while an ask blocks the vendor", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.askOpen = true;

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect(response.result.case === "failure" ? response.result.value.kind.case : "accepted").toBe("askOpen");
  });

  it("pushes nothing to the vendor for a join refused as ask_open", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.askOpen = true;

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(h.joins).toEqual([]);
  });

  it("refuses a join as no_turn_to_join when no turn is open", async () => {
    // Arrange
    const h = await harness();

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect(response.result.case === "failure" ? response.result.value.kind.case : "accepted").toBe("noTurnToJoin");
  });

  it("pushes nothing and opens no turn for a join refused as no_turn_to_join", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect({ joins: h.joins.length, submitted: h.submitted.length, open: h.open }).toEqual({
      joins: 0,
      submitted: 0,
      open: undefined,
    });
  });

  it("records the no_turn_to_join refusal at INFO with the turn", async () => {
    // Arrange
    const h = await harness();
    const mark = logSinkMark();

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(logRecordsSince(mark).find((record) => record.message.startsWith("refused a StartTurn sent to join the running turn"))).toMatchObject({
      level: "info",
      context: { turn_id: OTHER_TURN.value },
    });
  });

  it("delivers a join beside a turn the vendor started, with the send slot empty", async () => {
    // Arrange
    const h = await harness();
    h.adopted = {
      id: create(conversationv1.TurnIdSchema, { value: "adopted-1" }),
      keepalive: false,
      adopted: true,
      startedAtMs: 1,
      spendCause: conversationv1.VendorCallCause.VENDOR_STARTED,
    };

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect({ result: response.result.case, submitted: h.submitted.length }).toEqual({ result: "success", submitted: 1 });
  });

  it("accepts a join while a daemon turn runs", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("sends the prompt to join the running turn under its own id", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(h.joins.map((join) => [join.turn, join.into])).toEqual([["turn-2", "turn-1"]]);
  });

  it("carries what the user said and the request's origin on the joining prompt", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    const prompt = h.joins[0]?.prompt;
    expect([saidContent(prompt?.said ?? textSaid("")), prompt?.origin]).toEqual([
      "also cover the edge case",
      conversationv1.PromptOrigin.USER_SENT,
    ]);
  });

  it("interrupts nothing to join", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(h.query.calls).toEqual([]);
  });

  it("writes no prompt row before the vendor decides the join's fate", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect([...h.persistence.durable, ...h.persistence.buffered].map((entry) => entry.upsertKey)).toEqual([]);
  });

  it("leaves the running turn in the send slot", async () => {
    // Arrange
    const h = await harness();
    const running = openDaemonTurn(h);

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(h.open).toBe(running);
  });

  it("accepts a second join while one waits", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    await h.turns.startTurn(joinTurn());

    // Act
    const response = await h.turns.startTurn(joinTurn(create(conversationv1.TurnIdSchema, { value: "turn-3" })));

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("sends every waiting join to join the running turn, in the order they came", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    await h.turns.startTurn(joinTurn());

    // Act
    await h.turns.startTurn(joinTurn(create(conversationv1.TurnIdSchema, { value: "turn-3" })));

    // Assert
    expect(h.joins.map((join) => [join.turn, join.into])).toEqual([
      ["turn-2", "turn-1"],
      ["turn-3", "turn-1"],
    ]);
  });

  it("refuses a join against a dead query as query_dead", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.queryDead = true;

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect(failureKind(response)).toBe("queryDead");
  });

  it("refuses a join the vendor would not take as vendor_refused, and logs it", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.joinRejects = new Error("the input stream is closed");
    const mark = logSinkMark();

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    const logged = logRecordsSince(mark).find(
      (record: LogRecord) => record.message === "the vendor refused the prompt sent to join the running turn",
    );
    expect([failureKind(response), logged?.level, logged?.context.cause]).toEqual([
      "vendorRefused",
      "error",
      "the input stream is closed",
    ]);
  });

  it("does not remember a refused join as started, so its retry is a first start", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.joinRejects = new Error("the input stream is closed");
    await h.turns.startTurn(joinTurn());
    h.joinRejects = undefined;

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(h.joins).toHaveLength(1);
  });

  it("never joins the shim's own keep-alive: the prompt waits for it like any start", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const starting = h.turns.startTurn(joinTurn());

    // Assert
    expect([await settled(starting), h.joins.length]).toEqual([false, 0]);
  });
});

describe("StartTurn racing a turn the vendor started on its own", () => {
  // RULED 2026-09-28: a turn the vendor started on its own is adopted BESIDE
  // the send slot, and a StartTurn is never refused because of it: its prompt
  // is delivered, and each turn's reply is matched by the vendor's echo.
  const ADOPTED = create(conversationv1.TurnIdSchema, { value: "adopted-1" });

  /** Adopt a vendor turn beside the slot while the start writes its prompt row. */
  function adoptDuringPromptWrite(h: Harness): void {
    const durable = h.persistence.writeDurable.bind(h.persistence);
    h.persistence.writeDurable = async (entries) => {
      await durable(entries);
      h.adopted = { id: ADOPTED, keepalive: false, adopted: true, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.VENDOR_STARTED };
    };
  }

  it.each<[string, (h: Harness) => void]>([
    ["adopted during the start's awaits", adoptDuringPromptWrite],
    [
      "already running when the start arrives",
      (h) => {
        h.adopted = { id: ADOPTED, keepalive: false, adopted: true, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.VENDOR_STARTED };
      },
    ],
  ])("accepts the start when the vendor's turn was %s", async (_name, adopt) => {
    // Arrange
    const h = await harness();
    adopt(h);

    // Act
    const response = await h.turns.startTurn(startTurn());

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("delivers the prompt while the vendor's turn runs", async () => {
    // Arrange
    const h = await harness();
    adoptDuringPromptWrite(h);

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.submitted).toHaveLength(1);
  });

  it("opens the started turn in the send slot beside the adopted turn", async () => {
    // Arrange
    const h = await harness();
    adoptDuringPromptWrite(h);

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect([h.open?.id.value, h.adopted?.id.value]).toEqual([TURN.value, "adopted-1"]);
  });
});

describe("StartTurn finding the send slot taken during its awaits", () => {
  // AN INVARIANT BREAK: the start mark keeps the beat and the network resume
  // out of the send slot, so one found there is refused, never pushed into.
  const TAKEN = create(conversationv1.TurnIdSchema, { value: "taken-1" });

  /** Put a turn in the send slot while the start writes its prompt row. */
  function takeSlotDuringPromptWrite(h: Harness): void {
    const durable = h.persistence.writeDurable.bind(h.persistence);
    h.persistence.writeDurable = async (entries) => {
      await durable(entries);
      h.open = { id: TAKEN, keepalive: false, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.USER_PROMPT };
    };
  }

  it("refuses the start turn_already_open", async () => {
    // Arrange
    const h = await harness();
    takeSlotDuringPromptWrite(h);

    // Act
    const response = await h.turns.startTurn(startTurn());

    // Assert
    expect(failureKind(response)).toBe("turnAlreadyOpen");
  });

  it("delivers nothing", async () => {
    // Arrange
    const h = await harness();
    takeSlotDuringPromptWrite(h);

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.submitted).toEqual([]);
  });

  it("records the break at ERROR", async () => {
    // Arrange
    const h = await harness();
    takeSlotDuringPromptWrite(h);
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(logRecordsSince(before).map((record) => [record.level, record.message])).toContainEqual([
      "error",
      "the send slot was taken while a StartTurn was being started; refusing the turn undelivered",
    ]);
  });
});

describe("StartTurn behind the network-resume turn", () => {
  it("waits for the shim's own network-resume turn to leave the slot", async () => {
    // Arrange
    const h = await harness();
    let release = (): void => {};
    h.keepaliveEnd = new Promise<void>((resolve) => {
      release = resolve;
    });
    const resume = { id: create(conversationv1.TurnIdSchema, { value: "adopted-resume" }), keepalive: false, adopted: true, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.VENDOR_STARTED };
    h.open = resume;

    // Act
    const starting = h.turns.startTurn(startTurn());
    const answeredWhileHeld = await settled(starting);
    h.open = undefined;
    h.keepaliveEnd = undefined;
    release();

    // Assert
    expect([answeredWhileHeld, (await starting).result.case]).toEqual([false, "success"]);
  });
});

/** The shim's own prompt (engine/shim-prompt.ts) standing in the send slot, opened under CAUSE; it never leaves. */
function openShimPrompt(h: Harness, cause: conversationv1.VendorCallCause): OpenTurn {
  h.keepaliveEnd = new Promise<void>(() => undefined);
  h.open = { id: create(conversationv1.TurnIdSchema, { value: "adopted-retry" }), keepalive: false, adopted: true, startedAtMs: 1, spendCause: cause };
  return h.open;
}

describe("StartTurn joining the shim's own prompt", () => {
  it("accepts a join while the vendor-error retry holds the slot", async () => {
    // Arrange
    const h = await harness();
    openShimPrompt(h, conversationv1.VendorCallCause.VENDOR_ERROR_RETRY);

    // Act
    const response = await h.turns.startTurn(joinTurn());

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("sends the join into the shim's own prompt's turn", async () => {
    // Arrange
    const h = await harness();
    openShimPrompt(h, conversationv1.VendorCallCause.NETWORK_RESUME);

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(h.joins.map((join) => [join.turn, join.into])).toEqual([["turn-2", "adopted-retry"]]);
  });

  it("records no expired wait for a join behind the shim's own prompt", async () => {
    // Arrange: a bound that would expire at once, were the join held.
    const h = await harness();
    openShimPrompt(h, conversationv1.VendorCallCause.VENDOR_ERROR_RETRY);
    h.yieldBudgetMs = 1;
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(joinTurn());

    // Assert
    expect(logRecordsSince(before).filter((record) => record.level === "error")).toEqual([]);
  });

  it("still holds a join behind the keep-alive until it leaves", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const joining = h.turns.startTurn(joinTurn());

    // Assert
    expect(await settled(joining)).toBe(false);
  });

  it("names the vendor-error retry on the expired wait of a start behind it", async () => {
    // Arrange
    const h = await harness();
    openShimPrompt(h, conversationv1.VendorCallCause.VENDOR_ERROR_RETRY);
    h.yieldBudgetMs = 1;
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    const record = logRecordsSince(before).find((entry) => entry.message.startsWith("a StartTurn waited out its budget"));
    expect(record?.context["shim_turn"]).toBe("vendor_error_retry");
  });
});

describe("joinsShimPrompt", () => {
  const turn = (over: Partial<OpenTurn>): OpenTurn => ({
    id: TURN,
    keepalive: false,
    startedAtMs: 1,
    spendCause: conversationv1.VendorCallCause.NETWORK_RESUME,
    ...over,
  });
  it.each([
    { name: "a join behind a shim prompt", join: true, open: turn({ adopted: true }), want: true },
    { name: "a start behind a shim prompt", join: false, open: turn({ adopted: true }), want: false },
    { name: "a join behind a keep-alive", join: true, open: turn({ keepalive: true, spendCause: conversationv1.VendorCallCause.KEEPALIVE }), want: false },
    { name: "a join behind a daemon turn", join: true, open: turn({}), want: false },
    { name: "a join with no turn open", join: true, open: undefined, want: false },
  ])("answers $want for $name", ({ join, open, want }) => {
    // Arrange
    const request = join ? joinTurn() : startTurn();

    // Act
    const joins = joinsShimPrompt(request, open);

    // Assert
    expect(joins).toBe(want);
  });
});

describe("shimTurnName", () => {
  it.each([
    { keepalive: true, cause: conversationv1.VendorCallCause.KEEPALIVE, want: "keepalive" },
    { keepalive: false, cause: conversationv1.VendorCallCause.NETWORK_RESUME, want: "network_resume" },
    { keepalive: false, cause: conversationv1.VendorCallCause.VENDOR_ERROR_RETRY, want: "vendor_error_retry" },
  ])("names the shim's own turn $want", ({ keepalive, cause, want }) => {
    // Arrange
    const turn: OpenTurn = { id: TURN, keepalive, adopted: !keepalive, startedAtMs: 1, spendCause: cause };

    // Act
    const name = shimTurnName(turn);

    // Assert
    expect(name).toBe(want);
  });
});

describe("KillTurn with a vendor-started turn beside the send slot", () => {
  const ADOPTED = create(conversationv1.TurnIdSchema, { value: "adopted-1" });

  function killRequest(turn: string): shimv1.KillTurnRequest {
    return create(shimv1.KillTurnRequestSchema, { turn: create(conversationv1.TurnIdSchema, { value: turn }) });
  }

  it.each<[string, string, string | undefined, string | undefined]>([
    ["the adopted turn it names leaves its slot", "adopted-1", TURN.value, undefined],
    ["the send slot's turn it names leaves the slot", TURN.value, undefined, "adopted-1"],
  ])("kills by name: %s", async (_name, named, openAfter, adoptedAfter) => {
    // Arrange
    const h = await harness();
    h.open = { id: TURN, keepalive: false, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.USER_PROMPT };
    h.adopted = { id: ADOPTED, keepalive: false, adopted: true, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.VENDOR_STARTED };

    // Act
    const response = await h.turns.killTurn(killRequest(named));

    // Assert
    expect([response.result.case, h.open?.id.value, h.adopted?.id.value]).toEqual([
      "success",
      openAfter,
      adoptedAfter,
    ]);
  });
});

describe("a repeated StartTurn of a turn id the shim already started", () => {
  /** Hold every durable write until the returned callback runs. */
  function holdDurableWrites(h: Harness): () => void {
    const durable = h.persistence.writeDurable.bind(h.persistence);
    let release = (): void => {};
    const blocked = new Promise<void>((resolve) => {
      release = resolve;
    });
    h.persistence.writeDurable = async (entries) => {
      await blocked;
      await durable(entries);
    };
    return release;
  }

  it("is answered success while the original is still open", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    const repeat = await h.turns.startTurn(startTurn());

    // Assert
    expect(repeat.result.case).toBe("success");
  });

  it("is answered success once the original has ended", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.open = undefined;

    // Act
    const repeat = await h.turns.startTurn(startTurn());

    // Assert
    expect(repeat.result.case).toBe("success");
  });

  it("answers the prompt under the same turn id", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    const repeat = await h.turns.startTurn(startTurn());

    // Assert
    const success = repeat.result.value as shimv1.StartTurnSuccess;
    expect(success.prompt?.id?.value).toBe("turn-1");
  });

  it("answers the prompt with the ORIGINAL start's origin", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn(TURN, conversationv1.PromptOrigin.MERGE_CONFLICT_REPAIR));

    // Act
    const repeat = await h.turns.startTurn(startTurn(TURN, conversationv1.PromptOrigin.USER_SENT));

    // Assert
    const success = repeat.result.value as shimv1.StartTurnSuccess;
    expect(success.prompt?.origin).toBe(conversationv1.PromptOrigin.MERGE_CONFLICT_REPAIR);
  });

  it("delivers nothing to the vendor a second time", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.submitted).toHaveLength(1);
  });

  it("delivers a repeated context cut to the vendor once", async () => {
    // Arrange: a /clear is a StartTurn carrying the command's literal.
    const h = await harness();
    const cut = create(shimv1.StartTurnRequestSchema, {
      turn: TURN,
      said: textSaid("/clear"),
      origin: conversationv1.PromptOrigin.USER_SENT,
    });
    await h.turns.startTurn(cut);

    // Act
    const repeat = await h.turns.startTurn(cut);

    // Assert
    expect([repeat.result.case, h.submitted.map((entry) => saidContent(entry.said))]).toEqual(["success", ["/clear"]]);
  });

  it("writes no second prompt row", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    const rows = h.persistence.durable.length;

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.persistence.durable).toHaveLength(rows);
  });

  it("opens no second turn after the original ended", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.open = undefined;

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.open).toBeUndefined();
  });

  it("records the repeat at ERROR with the original's state", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(repeatRecord(before)).toMatchObject({
      level: "error",
      context: {
        turn_id: "turn-1",
        verb: "StartTurn",
        original_state: "open",
        original_origin: "USER_SENT",
        requested_origin: "USER_SENT",
        agent_id: "agent-1",
        vendor_session_id: "agent-1",
      },
    });
  });

  it("records an ended original's state as ended", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.open = undefined;
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(repeatRecord(before)).toMatchObject({ level: "error", context: { original_state: "ended" } });
  });

  it("does not wait behind the shim's own keep-alive", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.open = undefined;
    openKeepalive(h);

    // Act
    const repeat = h.turns.startTurn(startTurn());

    // Assert
    expect(await settled(repeat)).toBe(true);
  });

  it("racing its still-starting original is answered success once the original is accepted", async () => {
    // Arrange
    const h = await harness();
    const release = holdDurableWrites(h);
    const original = h.turns.startTurn(startTurn());
    const repeat = h.turns.startTurn(startTurn());

    // Act
    release();
    await original;

    // Assert
    expect((await repeat).result.case).toBe("success");
  });

  it("racing its still-starting original delivers the prompt once", async () => {
    // Arrange
    const h = await harness();
    const release = holdDurableWrites(h);
    const original = h.turns.startTurn(startTurn());
    const repeat = h.turns.startTurn(startTurn());

    // Act
    release();
    await Promise.all([original, repeat]);

    // Assert
    expect(h.submitted).toHaveLength(1);
  });

  it("racing its still-starting original records the repeat at ERROR as starting", async () => {
    // Arrange
    const h = await harness();
    h.persistence.writeDurable = () => new Promise<void>(() => {});
    void h.turns.startTurn(startTurn());
    const before = logSinkMark();

    // Act
    void h.turns.startTurn(startTurn());

    // Assert
    expect(repeatRecord(before)).toMatchObject({ level: "error", context: { original_state: "starting" } });
  });

  it("racing an original the vendor refused is started as a first StartTurn", async () => {
    // Arrange
    const h = await harness();
    const release = holdDurableWrites(h);
    h.submitRejects = new Error("the binary said no");
    const original = h.turns.startTurn(startTurn());
    const repeat = h.turns.startTurn(startTurn());

    // Act
    release();
    await original;
    h.submitRejects = undefined;
    const answered = await repeat;

    // Assert
    expect([answered.result.case, h.submitted.length]).toEqual(["success", 1]);
  });

  it("after the vendor refused the original is started as a first StartTurn", async () => {
    // Arrange
    const h = await harness();
    h.submitRejects = new Error("the binary said no");
    await h.turns.startTurn(startTurn());
    h.submitRejects = undefined;

    // Act
    const retry = await h.turns.startTurn(startTurn());

    // Assert
    expect([retry.result.case, h.submitted.length]).toEqual(["success", 1]);
  });

  it("records nothing at ERROR for a retry after the vendor refused the original", async () => {
    // Arrange
    const h = await harness();
    h.submitRejects = new Error("the binary said no");
    await h.turns.startTurn(startTurn());
    h.submitRejects = undefined;
    const before = logSinkMark();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(repeatRecord(before)).toBeUndefined();
  });

  it("still starts a different turn id once the first has ended", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.open = undefined;

    // Act
    const second = await h.turns.startTurn(startTurn(OTHER_TURN));

    // Assert
    expect([second.result.case, h.submitted.length]).toEqual(["success", 2]);
  });

  it("starts an id pushed out of the remembered window as a first StartTurn", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    for (let i = 0; i < STARTED_TURNS_REMEMBERED; i++) {
      h.open = undefined;
      await h.turns.startTurn(startTurn(create(conversationv1.TurnIdSchema, { value: `later-${i}` })));
    }
    h.open = undefined;
    const delivered = h.submitted.length;

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.submitted).toHaveLength(delivered + 1);
  });
});

describe("UpdateAgent.stop", () => {
  const stop = (target?: conversationv1.AgentId): shimv1.UpdateAgentRequest =>
    create(shimv1.UpdateAgentRequestSchema, {
      ...(target === undefined ? {} : { target }),
      input: create(conversationv1.AgentInputSchema, {
        input: { case: "stop", value: create(conversationv1.AgentStopSchema, {}) },
      }),
    });

  it("interrupts the main agent", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());

    await h.turns.updateAgent(stop());

    expect(h.query.calls).toContain("interrupt");
  });

  it("resolves pending callbacks BEFORE the interrupt", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    const pending = h.gate.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_1",
      requestId: "r",
    });
    await Promise.resolve();

    await h.turns.updateAgent(stop());

    expect(await pending).toEqual({ behavior: "deny", message: "the main agent was stopped" });
  });

  it("refuses when the main agent has no turn in flight", async () => {
    const h = await harness();

    expect(failureKind(await h.turns.updateAgent(stop()))).toBe("nothingRunning");
  });

  it("stops a subagent by its task id", async () => {
    const h = await harness();
    h.live.onTaskStarted({
      type: "system",
      subtype: "task_started",
      task_id: "a01",
      tool_use_id: "toolu_1",
      description: "",
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });

    await h.turns.updateAgent(stop(create(conversationv1.AgentIdSchema, { value: "a01" })));

    expect(h.query.stoppedTasks).toEqual(["a01"]);
  });

  it("refuses an unknown agent", async () => {
    const h = await harness();

    expect(
      failureKind(await h.turns.updateAgent(stop(create(conversationv1.AgentIdSchema, { value: "nope" })))),
    ).toBe("unknownAgent");
  });
});

/**
 * The gate holds ONE book for the whole session, so an ask raised under a
 * subagent survives that subagent being stopped. Answering it would settle a
 * promise for an agent that is gone and report `delivered` for a delivery that
 * reached nobody, so the addressee is resolved BEFORE the gate is asked.
 *
 * Each case leaves the gate EMPTY on purpose: an empty gate answers
 * `noOpenAsk`, so `unknownAgent` can only come from the addressee check, and
 * `noOpenAsk` proves the check let the answer through to the gate.
 */
describe("UpdateAgent.answer addressee", () => {
  const answer = (target?: conversationv1.AgentId): shimv1.UpdateAgentRequest =>
    create(shimv1.UpdateAgentRequestSchema, {
      ...(target === undefined ? {} : { target }),
      input: create(conversationv1.AgentInputSchema, {
        input: {
          case: "answer",
          value: create(conversationv1.AgentAnswerSchema, {
            answer: {
              case: "permissionDecision",
              value: create(conversationv1.AgentPermissionDecisionSchema, {
                ask: create(conversationv1.AgentPermissionIdSchema, { value: "ask-1" }),
                decision: {
                  case: "denied",
                  value: create(conversationv1.AgentPermissionDeniedByUserSchema, {}),
                },
              }),
            },
          }),
        },
      }),
    });

  const started = (taskId: string, toolUseId: string): SdkTaskStartedMessage =>
    ({
      type: "system",
      subtype: "task_started",
      task_id: taskId,
      tool_use_id: toolUseId,
      description: "",
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });

  const cases: {
    readonly name: string;
    readonly live: readonly SdkTaskStartedMessage[];
    readonly target: string | undefined;
    readonly want: string | undefined;
  }[] = [
    {
      name: "reaches the gate for the main agent, which names no subagent at all",
      live: [],
      target: undefined,
      want: "noOpenAsk",
    },
    {
      name: "reaches the gate for a subagent addressed by its task id",
      live: [started("a01", "toolu_1")],
      target: "a01",
      want: "noOpenAsk",
    },
    {
      name: "reaches the gate for a subagent addressed by its spawning tool_use_id",
      live: [started("a01", "toolu_1")],
      target: "toolu_1",
      want: "noOpenAsk",
    },
    {
      name: "REFUSES unknown_agent for an ask whose subagent has been stopped",
      live: [],
      target: "a01",
      want: "unknownAgent",
    },
  ];

  for (const testCase of cases) {
    it(testCase.name, async () => {
      // Arrange.
      const h = await harness();
      for (const message of testCase.live) h.live.onTaskStarted(message);

      // Act.
      const response = await h.turns.updateAgent(
        answer(
          testCase.target === undefined
            ? undefined
            : create(conversationv1.AgentIdSchema, { value: testCase.target }),
        ),
      );

      // Assert.
      expect(failureKind(response)).toBe(testCase.want);
    });
  }
});

describe("UpdateAgent.prompt", () => {
  const prompt = (target: conversationv1.AgentId): shimv1.UpdateAgentRequest =>
    create(shimv1.UpdateAgentRequestSchema, {
      target,
      input: create(conversationv1.AgentInputSchema, {
        input: { case: "prompt", value: textSaid("more") },
      }),
    });

  it("refuses to prompt the session's own turn — StartTurn is that verb", async () => {
    const h = await harness();

    expect(
      failureKind(await h.turns.updateAgent(prompt(create(conversationv1.AgentIdSchema, { value: "agent-1" })))),
    ).toBe("unknownAgent");
  });

  it("REFUSES to prompt a subagent, stating that no declared route delivers one", async () => {
    // Guessing an address would inject the user's words into the main thread.
    const response = await (await harness()).turns.updateAgent(
      prompt(create(conversationv1.AgentIdSchema, { value: "a01" })),
    );

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toMatch(/declares no route/);
  });
});

describe("KillTurn", () => {
  const kill = (force: boolean, turn = TURN): shimv1.KillTurnRequest =>
    create(shimv1.KillTurnRequestSchema, { turn, force });

  it("refuses when no turn is open", async () => {
    const h = await harness();

    expect(failureKind(await h.turns.killTurn(kill(false)))).toBe("noTurnOpen");
  });

  // AN INTERRUPT ENDS ONLY THE SYNCHRONOUS TURN, and a closed turn has none.
  // What it left running ends only through its own stop or a forced kill.
  it("refuses noTurnOpen, unforced, for a CLOSED turn whose work is still running", async () => {
    // Arrange
    const h = await harness();
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    // Act
    const response = await h.turns.killTurn(kill(false));

    // Assert
    expect(failureKind(response)).toBe("noTurnOpen");
  });

  it("leaves a CLOSED turn's work running when the kill is not forced", async () => {
    // Arrange
    const h = await harness();
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect({ stopped: h.query.stoppedTasks, live: h.live.all().map((e) => e.taskId) }).toEqual({
      stopped: [],
      live: ["b01"],
    });
  });

  it("records the unforced kill of a CLOSED turn at debug, naming the work it spared", async () => {
    // Arrange
    const h = await harness();
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );
    const before = logSinkMark();

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "debug",
        message: "refused KillTurn because no turn is open; any live work the turn left keeps running",
      }),
    );
  });

  it("forced, ends the work a CLOSED turn left running", async () => {
    const h = await harness();
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    const response = await h.turns.killTurn(kill(true));

    expect(response.result.case === "success" ? response.result.value.killed?.how.case : undefined).toBe(
      "forced",
    );
  });

  it("still refuses noTurnOpen when a closed turn left nothing running", async () => {
    const h = await harness();

    expect(failureKind(await h.turns.killTurn(kill(false)))).toBe("noTurnOpen");
  });

  // A TURN WHOSE START IS IN FLIGHT IS NOT "NO TURN OPEN". `startTurn` makes
  // the prompt row durable and reads the opening page BEFORE `setOpenTurn`, so
  // the session reports no open turn for the length of two store round trips
  // -- and a forced restart's kill that lands there was refused, which
  // `workspace.Restart` returns to its caller, so the relaunch never ran.
  it("waits for a StartTurn still in flight and kills the turn it opened", async () => {
    // Arrange: a start blocked exactly where the real one blocks, on the
    // durable prompt row.
    const h = await harness();
    let releaseStart = (): void => {};
    const blocked = new Promise<void>((resolve) => {
      releaseStart = resolve;
    });
    const durable = h.persistence.writeDurable.bind(h.persistence);
    h.persistence.writeDurable = async (entries) => {
      await blocked;
      await durable(entries);
    };
    const starting = h.turns.startTurn(startTurn());

    // Act: the kill arrives while the start is still inside that write.
    const killing = h.turns.killTurn(kill(true));
    releaseStart();
    const [, killed] = await Promise.all([starting, killing]);

    // Assert
    expect(killed.result.case).toBe("success");
    expect(h.open).toBeUndefined();
  });

  // The wait is for the START, not for a turn: a start that is refused leaves
  // nothing open, and the kill must say so rather than claim it killed one.
  it("still refuses noTurnOpen when the StartTurn it waited for was refused", async () => {
    // Arrange
    const h = await harness();
    h.submitRejects = new Error("the vendor refused the prompt");
    let releaseStart = (): void => {};
    const blocked = new Promise<void>((resolve) => {
      releaseStart = resolve;
    });
    const durable = h.persistence.writeDurable.bind(h.persistence);
    h.persistence.writeDurable = async (entries) => {
      await blocked;
      await durable(entries);
    };
    const starting = h.turns.startTurn(startTurn());

    // Act
    const killing = h.turns.killTurn(kill(true));
    releaseStart();
    const [, killed] = await Promise.all([starting, killing]);

    // Assert
    expect(failureKind(killed)).toBe("noTurnOpen");
  });

  // The wait is addressed: a kill for a DIFFERENT turn must not be held behind
  // somebody else's start.
  it("does not wait for a start of some other turn", async () => {
    // Arrange
    const h = await harness();
    const blocked = new Promise<void>(() => {});
    const durable = h.persistence.writeDurable.bind(h.persistence);
    h.persistence.writeDurable = async (entries) => {
      await blocked;
      await durable(entries);
    };
    void h.turns.startTurn(startTurn());

    // Act
    const killed = await h.turns.killTurn(
      kill(true, create(conversationv1.TurnIdSchema, { value: "turn-other" })),
    );

    // Assert
    expect(failureKind(killed)).toBe("noTurnOpen");
  });

  it("refuses a turn that is not the open one", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());

    const response = await h.turns.killTurn(
      kill(false, create(conversationv1.TurnIdSchema, { value: "turn-2" })),
    );

    expect(failureKind(response)).toBe("notTheOpenTurn");
  });

  it("kills an idle turn as agent_only", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());

    const response = await h.turns.killTurn(kill(false));

    expect(response.result.case === "success" ? response.result.value.killed?.how.case : undefined).toBe(
      "agentOnly",
    );
  });

  it.each([
    { name: "an unforced kill", force: false },
    { name: "a forced kill", force: true },
  ])("starts the bounded stop wait for $name once the turn left its slot", async ({ force }) => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    await h.turns.killTurn(kill(force));

    // Assert
    expect(h.stopsIssued).toEqual([{ turn: "turn-1", released: true }]);
  });

  it("starts the bounded stop wait for a rollback's interrupt once the turn left its slot", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    await h.turns.interruptForRollback();

    // Assert
    expect(h.stopsIssued).toEqual([{ turn: "turn-1", released: true }]);
  });

  it("starts no bounded stop wait for a kill refused with no turn open", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect(h.stopsIssued).toEqual([]);
  });

  it("holds the caller's commanded_by for the killed turn's terminal, verbatim", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    const commandedBy = create(conversationv1.AgentInterruptedByUserSchema, {
      command: { case: "interjection", value: create(conversationv1.AgentInterruptedByUserInterjectionSchema, {}) },
    });

    // Act
    await h.turns.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN, force: false, commandedBy }));

    // Assert
    expect(h.stopCommands.map((held) => ({ turn: held.turn, command: held.command }))).toEqual([
      { turn: "turn-1", command: commandedBy },
    ]);
  });

  it("holds an unstated command when the caller stated no commanded_by", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect(h.stopCommands.map((held) => ({ turn: held.turn, command: held.command }))).toEqual([
      { turn: "turn-1", command: undefined },
    ]);
  });

  it("holds the stop command BEFORE the vendor interrupt is sent", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect(h.stopCommands.map((held) => held.afterInterrupt)).toEqual([false]);
  });

  it("holds no stop command for a kill that finds no open turn", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect(h.stopCommands).toEqual([]);
  });

  // AN INTERRUPT ENDS ONLY THE SYNCHRONOUS TURN. A non-forced kill used to
  // refuse `live` here, so an interjection could never interrupt a turn that
  // had spawned background work.
  it("interrupts the turn as agent_only while its work is live and force was not set", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    // Act
    const response = await h.turns.killTurn(kill(false));

    // Assert
    expect(response.result.case === "success" ? response.result.value.killed?.how.case : undefined).toBe(
      "agentOnly",
    );
  });

  it("closes the turn it interrupted without force", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect({ open: h.open, interrupted: h.query.calls.includes("interrupt") }).toEqual({
      open: undefined,
      interrupted: true,
    });
  });

  it("stops none of the turn's live work when force was not set, and keeps it live", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect({ stopped: h.query.stoppedTasks, live: h.live.all().map((e) => e.taskId) }).toEqual({
      stopped: [],
      live: ["b01"],
    });
  });

  it("records the unforced interrupt at info, naming how much work it spared", async () => {
    // Arrange
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );
    const before = logSinkMark();

    // Act
    await h.turns.killTurn(kill(false));

    // Assert
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "info",
        message: "interrupted a turn; the detached work it spawned keeps running",
      }),
    );
  });

  it("stops the whole transitive set when forced", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b01", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "turn-1",
    );

    await h.turns.killTurn(kill(true));

    expect(h.query.stoppedTasks).toEqual(["b01"]);
  });

  it("does not reach work another turn spawned", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.live.onTaskStarted(
      { type: "system", subtype: "task_started", task_id: "b99", tool_use_id: "t", description: "", uuid: "00000000-0000-4000-8000-000000000000", session_id: "s" },
      "another-turn",
    );

    await h.turns.killTurn(kill(true));

    expect(h.query.stoppedTasks).toEqual([]);
  });
});

describe("DetachForeground", () => {
  const detach = (unit: string): shimv1.DetachForegroundRequest =>
    create(shimv1.DetachForegroundRequestSchema, {
      unit: create(conversationv1.AgentActivityIdSchema, { value: unit }),
    });

  it("refuses a unit nothing knows about", async () => {
    const h = await harness();

    expect(failureKind(await h.turns.detachForeground(detach("toolu_x")))).toBe("unknownUnit");
  });

  it("refuses a known unit with no live background work", async () => {
    const h = await harness();
    h.live.onTaskStarted({
      type: "system",
      subtype: "task_started",
      task_id: "b01",
      tool_use_id: "toolu_1",
      description: "",
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });

    expect(failureKind(await h.turns.detachForeground(detach("toolu_1")))).toBe("alreadyConcluded");
  });

  it("reports a unit the vendor is already running in the background as detached", async () => {
    const h = await harness();
    h.query.backgroundTaskAnswer = true;

    expect((await h.turns.detachForeground(detach("toolu_1"))).result.case).toBe("success");
  });

  it("notes the user's request with the fold BEFORE asking the vendor", async () => {
    // Arrange
    const h = await harness();
    h.query.backgroundTaskAnswer = true;
    let notedWhenAsked: string[] = [];
    const ask = h.query.backgroundTasks.bind(h.query);
    h.query.backgroundTasks = (toolUseId?: string) => {
      notedWhenAsked = [...h.userDetaches];
      return ask(toolUseId);
    };

    // Act
    await h.turns.detachForeground(detach("toolu_1"));

    // Assert
    expect(notedWhenAsked).toEqual(["toolu_1"]);
  });

  it("keeps the request standing when the vendor moved the unit, for its patch to consume", async () => {
    // Arrange
    const h = await harness();
    h.query.backgroundTaskAnswer = true;

    // Act
    await h.turns.detachForeground(detach("toolu_1"));

    // Assert
    expect([h.userDetaches, h.retiredUserDetaches]).toEqual([["toolu_1"], []]);
  });

  it("retires the request when the vendor moved nothing for it", async () => {
    // Arrange
    const h = await harness();
    h.query.backgroundTaskAnswer = false;

    // Act
    await h.turns.detachForeground(detach("toolu_1"));

    // Assert
    expect(h.retiredUserDetaches).toEqual([{ toolUseId: "toolu_1", why: "the vendor moved nothing for the request" }]);
  });

  it("retires the request when the vendor refused it, and still surfaces the refusal", async () => {
    // Arrange
    const h = await harness();
    h.query.backgroundTasks = () => Promise.reject(new Error("background tasks are disabled"));

    // Act
    const outcome = await h.turns.detachForeground(detach("toolu_1")).then(
      () => "answered",
      (err: unknown) => (err instanceof Error ? err.message : String(err)),
    );

    // Assert
    expect([outcome, h.retiredUserDetaches]).toEqual([
      "background tasks are disabled",
      [{ toolUseId: "toolu_1", why: "the vendor refused the request" }],
    ]);
  });

});

describe("WatchAgent", () => {
  it("opens with the page", async () => {
    const h = await harness();
    const frames: string[] = [];

    for await (const response of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      frames.push(response.frame.case ?? "");
    }

    expect(frames[0]).toBe("page");
  });

  it("opens as a repaint when the request states no opening", async () => {
    // Arrange.
    const h = await harness();

    // Act.
    for await (const _ of h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}))) break;

    // Assert.
    expect(h.persistence.openings).toEqual([{ case: "repaint" }]);
  });

  it("relays a tail_only opening to the record plane", async () => {
    // Arrange.
    const h = await harness();

    // Act.
    for await (const _ of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {
        opening: { case: "tailOnly", value: create(shimv1.WatchAgentTailOnlySchema, {}) },
      }),
    )) {
      break;
    }

    // Assert.
    expect(h.persistence.openings).toEqual([{ case: "tailOnly" }]);
  });

  it("relays a known_through opening with the caller's mark", async () => {
    // Arrange.
    const h = await harness();
    const mark = create(conversationv1.HistoryPointerSchema, { value: "p-9" });

    // Act.
    for await (const _ of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, { opening: { case: "knownThrough", value: mark } }),
    )) {
      break;
    }

    // Assert.
    expect(h.persistence.openings).toEqual([{ case: "knownThrough", value: mark }]);
  });

  it("serves an unannounced target whose tail-only open found history behind its empty page", async () => {
    // A tail-only page is empty by request; the book, not the page, decides
    // whether an unannounced target names anything.
    // Arrange.
    const h = await harness();
    h.knows = false;
    h.persistence.foundNothing = false;
    const frames: string[] = [];

    // Act.
    for await (const response of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {
        opening: { case: "tailOnly", value: create(shimv1.WatchAgentTailOnlySchema, {}) },
      }),
    )) {
      frames.push(response.frame.case ?? "");
      break;
    }

    // Assert.
    expect(frames).toEqual(["page"]);
  });

  it("refuses an unannounced target whose open found nothing in the book", async () => {
    // Arrange.
    const h = await harness();
    h.knows = false;
    h.persistence.foundNothing = true;

    // Act.
    const error = await (async () => {
      try {
        for await (const _ of h.turns.watchAgent(
          create(shimv1.WatchAgentRequestSchema, {
            opening: { case: "tailOnly", value: create(shimv1.WatchAgentTailOnlySchema, {}) },
          }),
        )) {
          // the open is refused before anything is yielded
        }
        return undefined;
      } catch (caught) {
        return caught;
      }
    })();

    // Assert.
    expect(error instanceof ConnectError ? error.code : undefined).toBe(Code.NotFound);
  });

  it("tails an unannounced target the caller expects, rather than refusing its empty book", async () => {
    // Arrange: an agent announced by a shim before this one, with no rows yet.
    const h = await harness();
    h.knows = false;
    h.persistence.foundNothing = true;
    const frames: string[] = [];

    // Act.
    for await (const response of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {
        expected: true,
        opening: { case: "tailOnly", value: create(shimv1.WatchAgentTailOnlySchema, {}) },
      }),
    )) {
      frames.push(response.frame.case ?? "");
      break;
    }

    // Assert.
    expect(frames).toEqual(["page"]);
  });

  it("then tails one entry per store write", async () => {
    const h = await harness();
    h.persistence.tail = [
      {
        case: "entry",
        value: create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: "p-1" }),
        }),
      },
    ];
    const frames: string[] = [];

    for await (const response of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      frames.push(response.frame.case ?? "");
    }

    expect(frames).toEqual(["page", "entry"]);
  });

  it("relays a retired line as the retired arm, carrying the entry at its pointer", async () => {
    // Arrange.
    const h = await harness();
    h.persistence.tail = [
      {
        case: "retired",
        value: create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: "p-7" }),
        }),
      },
    ];
    const frames: { arm: string; at: string | undefined }[] = [];

    // Act.
    for await (const response of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      if (response.frame.case === "page") continue;
      frames.push({ arm: response.frame.case ?? "", at: response.frame.value?.at?.value });
    }

    // Assert.
    expect(frames).toEqual([{ arm: "retired", at: "p-7" }]);
  });

  it("closes the stream at the transport when the target names no agent", async () => {
    const h = await harness();
    h.persistence.openError = new PersistenceError("unknown_agent", "no such book");

    await expect(
      (async () => {
        for await (const _ of h.turns.watchAgent(
          create(shimv1.WatchAgentRequestSchema, {}),
        )) {
          // the open is refused before anything is yielded
        }
      })(),
    ).rejects.toThrow(/no such book/);
  });

  it("hands the record plane the producer's own verdict on the target", async () => {
    // The store refuses a book it holds no row for, and the main agent's row is
    // created by its FIRST WRITE — so the record plane needs this verdict to
    // tell a fresh agent apart from an id nobody ever minted.
    // Arrange.
    const h = await harness();
    h.knows = false;

    // Act. The empty book is refused after the open, which is beside the point
    // here: what is asserted is the verdict the open was given.
    await expect(
      (async () => {
        for await (const _ of h.turns.watchAgent(
          create(shimv1.WatchAgentRequestSchema, {}),
        )) {
          break;
        }
      })(),
    ).rejects.toThrow();

    // Assert.
    expect(h.persistence.lastKnownAgent?.()).toBe(false);
  });

  it("closes the store's own unknown_agent refusal with Code.NotFound", async () => {
    // Landing 7: the store refuses a well-formed id naming no book; the shim
    // relays that as NotFound rather than as an internal error.
    const h = await harness();
    h.persistence.openError = new PersistenceError("unknown_agent", "no book under that id");

    const error = await (async () => {
      try {
        for await (const _ of h.turns.watchAgent(
          create(shimv1.WatchAgentRequestSchema, {}),
        )) {
          // the open is refused before anything is yielded
        }
        return undefined;
      } catch (caught) {
        return caught;
      }
    })();

    expect(error instanceof ConnectError ? error.code : undefined).toBe(Code.NotFound);
  });

  it("records an ending nothing asked for at error", async () => {
    // THE SILENT ENDING IS THE DEFECT. A `WatchAgent` whose tail runs out while
    // the session lives is what the daemon reports as a severed link, and the
    // shim used to say nothing about it at any level it runs at.
    // Arrange. The fake's tail is finite, so it runs out with no conclusion.
    const h = await harness();
    const before = logSinkMark();

    // Act.
    for await (const _ of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      // every frame, to the end of the tail
    }

    // Assert.
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "error",
        message:
          "the WatchAgent tail ended without anything asking it to; the daemon will see a standing stream end while the session lives",
      }),
    );
  });

  it("records an ending the teardown concluded at info", async () => {
    // A CONCLUDED TAIL IS THE ONE ENDING THAT IS ORDINARY: the teardown wrote
    // what it owed, named the pointer, and the stream ended on it.
    // Arrange.
    const h = await harness();
    const before = logSinkMark();

    // Act. The conclusion arrives while the stream stands, as the teardown's
    // does: the registration the session holds is the only way in.
    for await (const _ of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      h.watchers[0]?.concludeThrough(undefined);
    }

    // Assert.
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "info",
        message: "the WatchAgent tail served everything its conclusion named and ended",
      }),
    );
  });

  it("records a consumer that stopped consuming as the departure it is", async () => {
    // Arrange. A standing tail, so only the consumer can end this stream.
    const persistence = new RecordingPersistence();
    persistence.standingTail = true;
    const h = await harness(persistence);
    const before = logSinkMark();

    // Act.
    for await (const _ of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      break;
    }

    // Assert.
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "debug",
        message: "the WatchAgent stream ended: its consumer stopped consuming it",
      }),
    );
  });

  it("drops its registration the moment the consumer's call aborts, while parked at a yield", async () => {
    // A parked generator is never resumed by an adapter whose peer left, so
    // only the signal can tell the teardown not to wait on this tail.
    // Arrange. A standing tail, pulled up to its page and left parked there.
    const persistence = new RecordingPersistence();
    persistence.standingTail = true;
    const h = await harness(persistence);
    const call = new AbortController();
    const stream = h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}), call.signal)[Symbol.asyncIterator]();
    await stream.next();

    // Act.
    call.abort();

    // Assert.
    expect(h.watchersEnded).toBe(1);
  });

  it("closes the reading session the moment the consumer's call aborts", async () => {
    // Arrange.
    const persistence = new RecordingPersistence();
    persistence.standingTail = true;
    const h = await harness(persistence);
    const call = new AbortController();
    const stream = h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}), call.signal)[Symbol.asyncIterator]();
    await stream.next();

    // Act.
    call.abort();

    // Assert.
    expect(persistence.closedPages).toBe(1);
  });

  it("records the consumer's departure at info when its call aborts", async () => {
    // Arrange.
    const persistence = new RecordingPersistence();
    persistence.standingTail = true;
    const h = await harness(persistence);
    const call = new AbortController();
    const stream = h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}), call.signal)[Symbol.asyncIterator]();
    await stream.next();
    const before = logSinkMark();

    // Act.
    call.abort();

    // Assert.
    expect(logRecordsSince(before)).toContainEqual(
      expect.objectContaining({
        level: "info",
        message: "the WatchAgent consumer departed; its tail is closed and nothing more is written to it",
      }),
    );
  });

  it("yields nothing for a frame the tail hands over after the consumer left", async () => {
    // Arrange. A tail with an entry still to hand over when the call aborts.
    const persistence = new RecordingPersistence();
    persistence.tail = [{ case: "entry", value: create(conversationv1.HistoryEntryAtSchema, {}) }];
    const h = await harness(persistence);
    const call = new AbortController();
    const stream = h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}), call.signal)[Symbol.asyncIterator]();
    await stream.next();

    // Act.
    call.abort();
    const next = await stream.next();

    // Assert.
    expect(next.done).toBe(true);
  });

  it("serves not even the page to a call that had already closed", async () => {
    // Arrange.
    const h = await harness();
    const call = new AbortController();
    call.abort();

    // Act.
    const frames: shimv1.WatchAgentResponse[] = [];
    for await (const frame of h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}), call.signal)) {
      frames.push(frame);
    }

    // Assert.
    expect(frames).toEqual([]);
  });

  it("records no unasked ending for a tail its departed consumer closed", async () => {
    // The tail running out because the departure closed it is the consumer's
    // ending, not the silent one the error record exists for.
    // Arrange.
    const persistence = new RecordingPersistence();
    persistence.tail = [{ case: "entry", value: create(conversationv1.HistoryEntryAtSchema, {}) }];
    const h = await harness(persistence);
    const call = new AbortController();
    const stream = h.turns.watchAgent(create(shimv1.WatchAgentRequestSchema, {}), call.signal)[Symbol.asyncIterator]();
    await stream.next();
    const before = logSinkMark();

    // Act.
    call.abort();
    await stream.next();

    // Assert.
    expect(logRecordsSince(before).filter((record) => record.level === "error")).toEqual([]);
  });

  it("passes the teardown's conclusion through to the reading session", async () => {
    // Observing the conclusion must not absorb it: the record plane is what
    // actually ends the tail on the pointer the teardown named.
    // Arrange.
    const h = await harness();

    // Act.
    for await (const _ of h.turns.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )) {
      h.watchers[0]?.concludeThrough(undefined);
    }

    // Assert.
    expect(h.persistence.concludedThrough).toEqual([""]);
  });
});

describe("StopBash", () => {
  const stop = (work: string): shimv1.StopBashRequest =>
    create(shimv1.StopBashRequestSchema, {
      work: create(conversationv1.DetachedWorkIdSchema, { value: work }),
    });

  it("resolves the HANDLE to the vendor's task id, which is what stopTask wants", async () => {
    const h = await harness();
    h.live.onTaskStarted({
      type: "system",
      subtype: "task_started",
      task_id: "b01",
      tool_use_id: "t",
      description: "",
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });

    // The handle names the SPAWNING CALL (ruling, landing 3); the task id stays
    // shim-side as the internal address.
    await h.turns.stopBash(stop("t"));

    expect(h.query.stoppedTasks).toEqual(["b01"]);
  });

  it("refuses work nothing is running", async () => {
    const h = await harness();

    expect(failureKind(await h.turns.stopBash(stop("b99")))).toBe("unknownWork");
  });
});

describe("WatchBash", () => {
  it("relays the run's frames", async () => {
    const h = await harness();
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];
    const frames: conversationv1.AgentBash[] = [];

    for await (const response of h.turns.watchBash(
      create(shimv1.WatchBashRequestSchema, {
        work: create(conversationv1.DetachedWorkIdSchema, { value: "b01" }),
      }),
    )) {
      if (response.bash !== undefined) frames.push(response.bash);
    }

    expect(frames).toHaveLength(1);
  });
});

// ---------------------------------------------------------------------------
// Landing 3: the opening page, and the two arms that name the SDK's gaps
// ---------------------------------------------------------------------------

describe("the opening page StartTurn paints", () => {
  it("rides the answer, so one call submits AND paints", async () => {
    const h = await harness();
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [
        create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: "1" }),
          entry: create(conversationv1.HistoryEntrySchema, {
            entry: { case: "userPrompt", value: create(conversationv1.AgentPromptSchema, {}) },
          }),
        }),
      ],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });

    const response = await h.turns.startTurn(startTurn());

    const success = response.result.value as shimv1.StartTurnSuccess;
    expect(success.page?.entries).toHaveLength(1);
  });

  it("carries the page's turn heads", async () => {
    // Arrange.
    const h = await harness();
    h.persistence.page = pageWithHead("prompt-1");

    // Act.
    const response = await h.turns.startTurn(startTurn());

    // Assert.
    const success = response.result.value as shimv1.StartTurnSuccess;
    expect(success.page?.heads.map((head) => [head.entry?.at?.value, head.between.case])).toEqual([
      ["prompt-1", "stepsBetween"],
    ]);
  });

  it("is read AFTER the prompt is durable, so the first paint holds the new turn", async () => {
    const h = await harness();

    await h.turns.startTurn(startTurn());

    // The durable prompt row lands before the page is opened; a page read first
    // would paint a feed missing the very turn the caller just opened.
    expect(h.persistence.durable).toHaveLength(1);
    expect(h.persistence.closedPages).toBe(1);
  });

  it("opens no page session at all: StartTurn paints once and never tails", async () => {
    // The opening page goes through the ONE-SHOT verb, so the store mints no
    // watch token for it. A reading session opened here and closed again would
    // leave the store holding a token nothing will ever spend, because
    // OpenAgentSession is unary and its service has no close.
    const h = await harness();

    await h.turns.startTurn(startTurn());

    expect([h.persistence.firstPageReads, h.persistence.pagesOpened]).toEqual([1, 0]);
  });

  it("reads the opening page as a repaint when the request states no opening", async () => {
    // Arrange.
    const h = await harness();

    // Act.
    await h.turns.startTurn(startTurn());

    // Assert.
    expect(h.persistence.openings).toEqual([{ case: "repaint" }]);
  });

  it("relays a tail_only opening to the record plane", async () => {
    // Arrange.
    const h = await harness();
    const request = startTurn();
    request.opening = { case: "tailOnly", value: create(shimv1.StartTurnTailOnlySchema, {}) };

    // Act.
    await h.turns.startTurn(request);

    // Assert.
    expect(h.persistence.openings).toEqual([{ case: "tailOnly" }]);
  });

  it("relays a known_through opening with the caller's mark", async () => {
    // Arrange.
    const h = await harness();
    const mark = create(conversationv1.HistoryPointerSchema, { value: "p-3" });
    const request = startTurn();
    request.opening = { case: "knownThrough", value: mark };

    // Act.
    await h.turns.startTurn(request);

    // Assert.
    expect(h.persistence.openings).toEqual([{ case: "knownThrough", value: mark }]);
  });

  it("answers an EMPTY page with a floor when the store cannot be read, never a failure", async () => {
    const h = await harness();
    h.persistence.openError = new PersistenceError("store_unavailable", "the store is down");

    const response = await h.turns.startTurn(startTurn());

    // The prompt is already durable and already delivered, so a failure here
    // would tell the daemon a turn did not start that is running.
    expect(response.result.case).toBe("success");
    const success = response.result.value as shimv1.StartTurnSuccess;
    expect(success.page?.entries).toHaveLength(0);
    expect(success.page?.boundary.case).toBe("floor");
  });

  it("never answers an ABSENT page, which a consumer cannot tell from an empty one", async () => {
    const h = await harness();
    h.persistence.openError = new PersistenceError("store_unavailable", "the store is down");

    const response = await h.turns.startTurn(startTurn());

    const success = response.result.value as shimv1.StartTurnSuccess;
    expect(success.page).toBeDefined();
  });
});

describe("UpdateAgent.prompt to a subagent", () => {
  it("refuses not_deliverable: the gap is the SDK's, not the agent's state", async () => {
    const h = await harness();

    const response = await h.turns.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        target: create(conversationv1.AgentIdSchema, { value: "agent-7" }),
        input: create(conversationv1.AgentInputSchema, {
          input: { case: "prompt", value: textSaid("carry on") },
        }),
      }),
    );

    expect(failureKind(response)).toBe("notDeliverable");
  });

  it("never says nothing_running, which would send a caller hunting a live agent", async () => {
    const h = await harness();

    const response = await h.turns.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        target: create(conversationv1.AgentIdSchema, { value: "agent-7" }),
        input: create(conversationv1.AgentInputSchema, {
          input: { case: "prompt", value: textSaid("carry on") },
        }),
      }),
    );

    expect(failureKind(response)).not.toBe("nothingRunning");
  });

  /** A running task under `taskId`, of the named kind. */
  function running(h: Harness, taskId: string, taskType?: string): void {
    h.live.onTaskStarted(
      {
        type: "system",
        subtype: "task_started",
        task_id: taskId,
        tool_use_id: `toolu_${taskId}`,
        description: "a subagent",
        uuid: "00000000-0000-4000-8000-000000000000",
        session_id: "s",
        ...(taskType === undefined ? {} : { task_type: taskType }),
      },
      "turn-1",
    );
  }

  const promptTo = (target: string): shimv1.UpdateAgentRequest =>
    create(shimv1.UpdateAgentRequestSchema, {
      target: create(conversationv1.AgentIdSchema, { value: target }),
      input: create(conversationv1.AgentInputSchema, {
        input: { case: "prompt", value: textSaid("carry on") },
      }),
    });

  it("refuses agent_busy when the addressed subagent's own turn is running", async () => {
    // Landing 7: the daemon relays this as bubble_refused{agent_busy}.
    const h = await harness();
    running(h, "agent-7", "local_agent");

    const response = await h.turns.updateAgent(promptTo("agent-7"));

    expect(failureKind(response)).toBe("agentBusy");
  });

  it("refuses agent_busy when the target is the SPAWNING CALL's handle", async () => {
    // A subagent is addressed by its tool_use_id on the wire, never by the
    // vendor's task id.
    const h = await harness();
    running(h, "agent-7", "local_agent");

    const response = await h.turns.updateAgent(promptTo("toolu_agent-7"));

    expect(failureKind(response)).toBe("agentBusy");
  });

  it("refuses agent_busy for a running task whose kind the vendor left unstated", async () => {
    // An unset `task_type` is the agent kind, as everywhere else in the shim.
    const h = await harness();
    running(h, "agent-7");

    const response = await h.turns.updateAgent(promptTo("agent-7"));

    expect(failureKind(response)).toBe("agentBusy");
  });

  it("keeps not_deliverable for a running SHELL under the same handle", async () => {
    // A `local_bash` run is not an agent, so its liveness says nothing about a
    // subagent's turn; the SDK route gap is still the refusal.
    const h = await harness();
    running(h, "agent-7", "local_bash");

    const response = await h.turns.updateAgent(promptTo("agent-7"));

    expect(failureKind(response)).toBe("notDeliverable");
  });
});

describe("DetachForeground on a live foreground unit", () => {
  /** A live task the vendor has NOT backgrounded. */
  function liveForeground(h: Harness): void {
    h.live.onTaskStarted(
      {
        type: "system",
        subtype: "task_started",
        task_id: "b01",
        tool_use_id: "toolu_f",
        description: "sleep 100",
        uuid: "00000000-0000-4000-8000-000000000000",
        session_id: "s",
      },
      "turn-1",
    );
  }

  it("refuses not_in_foreground: the vendor matched a live detachable unit to no foreground task", async () => {
    // The unit is detachable in kind and in flight here, but `backgroundTasks`
    // answered `false`: the vendor tracks no foreground task for the call, so
    // nothing was moved.
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.foreground.note("toolu_f", "bash", false);
    h.query.backgroundTaskAnswer = false;

    const response = await h.turns.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_f" }),
      }),
    );

    expect(failureKind(response)).toBe("notInForeground");
  });

  it("never says not_detachable, which would deny a kind that backgrounds routinely", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.foreground.note("toolu_f", "bash", false);
    h.query.backgroundTaskAnswer = false;

    const response = await h.turns.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_f" }),
      }),
    );

    expect(failureKind(response)).not.toBe("notDetachable");
  });

  it("CONFIRMS on backgroundTasks alone, without waiting for the live table's flag", async () => {
    // `backgroundTasks(unit) === true` IS the observation of the detachment;
    // the table's own `backgrounded` flag is a laggier restatement that arrives
    // on a later background_tasks_changed, and requiring it too refused
    // detachments the vendor had already made.
    const h = await harness();
    await h.turns.startTurn(startTurn());
    liveForeground(h);
    h.query.backgroundTaskAnswer = true;

    const response = await h.turns.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_f" }),
      }),
    );

    expect(response.result.case).toBe("success");
  });

  it("CONFIRMS a detachment the vendor made on its own", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    liveForeground(h);
    h.live.onTaskUpdated({
      type: "system",
      subtype: "task_updated",
      task_id: "b01",
      patch: { is_backgrounded: true },
      uuid: "00000000-0000-4000-8000-000000000001",
      session_id: "s",
    } as never);
    h.query.backgroundTaskAnswer = true;

    const response = await h.turns.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_f" }),
      }),
    );

    expect(response.result.case).toBe("success");
  });
});

describe("DetachForeground on a live foreground subagent", () => {
  // A subagent spawned by Task/Agent is addressed on the wire by its
  // tool_use id, exactly like a bash call -- `AgentActivity.item.case` is
  // "subagent" rather than "bash", and both are DETACHABLE_KINDS.
  const detach = (unit: string): shimv1.DetachForegroundRequest =>
    create(shimv1.DetachForegroundRequestSchema, {
      unit: create(conversationv1.AgentActivityIdSchema, { value: unit }),
    });

  it("refuses not_in_foreground: a live foreground subagent the vendor matched to no foreground task", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.foreground.note("toolu_agent", "subagent", false);
    h.query.backgroundTaskAnswer = false;

    const response = await h.turns.detachForeground(detach("toolu_agent"));

    expect(failureKind(response)).toBe("notInForeground");
  });

  it("CONFIRMS a live foreground subagent the vendor already holds live background work for", async () => {
    // `backgroundTasks(unit) === true` is the observation of a detachment the
    // vendor made on its own; it applies to a subagent's tool_use id exactly
    // as it does to a bash's.
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.foreground.note("toolu_agent", "subagent", false);
    h.query.backgroundTaskAnswer = true;

    const response = await h.turns.detachForeground(detach("toolu_agent"));

    expect(response.result.case).toBe("success");
  });

  it("refuses unknown_unit for a stale subagent tool_use id the foreground table never saw", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.query.backgroundTaskAnswer = false;

    const response = await h.turns.detachForeground(detach("toolu_agent_stale"));

    expect(failureKind(response)).toBe("unknownUnit");
  });
});

/**
 * watchBash's durability barrier: a run this shim wrote a start for has that
 * start made durable BEFORE the store's run is opened, so the first frame is
 * owed at once and nothing is ever waited for.
 */
describe("WatchBash's durability barrier", () => {
  const WORK = create(conversationv1.DetachedWorkIdSchema, { value: "t" });

  /** The start row the fold produced for run `t`. */
  function startRow(): PersistEntry {
    return {
      agentId: create(conversationv1.AgentIdSchema, { value: "agent-1" }),
      upsertKey: "bash:t:start",
      source: { vendorUuid: "shell-run:t", discriminator: "agent_bash.start" },
      keepalive: false,
      turn: undefined,
      item: {
        kind: "bash_run",
        run: create(conversationv1.AgentActivityIdSchema, { value: "t" }),
        frame: create(conversationv1.AgentBashSchema, {}),
      },
    };
  }

  /** Pull the first frame of one WatchBash, then let it go. */
  async function openOnce(h: Awaited<ReturnType<typeof harness>>): Promise<void> {
    for await (const response of h.turns.watchBash(create(shimv1.WatchBashRequestSchema, { work: WORK }))) {
      void response;
      break;
    }
  }

  it("asks the store to wait for the first row of a run it holds live", async () => {
    // Arrange: a live detached shell whose rows are all the sidecar's.
    const h = await harness();
    h.live.onTaskStarted({
      type: "system",
      subtype: "task_started",
      task_id: "b01",
      tool_use_id: "t",
      description: "",
      is_backgrounded: true,
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];

    // Act.
    await openOnce(h);

    // Assert.
    expect(h.persistence.bashRunAwaits).toEqual([true]);
  });

  it("does not ask the store to wait for a run it does not hold live", async () => {
    // Arrange.
    const h = await harness();
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];

    // Act.
    await openOnce(h);

    // Assert.
    expect(h.persistence.bashRunAwaits).toEqual([false]);
  });

  it("asks the store to wait for the first row of a run the caller expects", async () => {
    // Arrange: a run announced by a shim before this one, which this process never held.
    const h = await harness();
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];

    // Act.
    for await (const response of h.turns.watchBash(
      create(shimv1.WatchBashRequestSchema, { work: WORK, expected: true }),
    )) {
      void response;
      break;
    }

    // Assert.
    expect(h.persistence.bashRunAwaits).toEqual([true]);
  });

  it("asks the store to wait for the first row of a run it watched retire", async () => {
    // Arrange: a shell that ended before the sidecar read its spool.
    const h = await harness();
    h.live.onTaskStarted({
      type: "system",
      subtype: "task_started",
      task_id: "b01",
      tool_use_id: "t",
      description: "",
      is_backgrounded: true,
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });
    h.live.onTaskNotification({
      type: "system",
      subtype: "task_notification",
      task_id: "b01",
      status: "completed",
      output_file: "/spool/b01.output",
      summary: "",
      uuid: "00000000-0000-4000-8000-000000000001",
      session_id: "s",
    });
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];

    // Act.
    await openOnce(h);

    // Assert.
    expect(h.persistence.bashRunAwaits).toEqual([true]);
  });

  it("makes the run's remembered start durable before it opens the run", async () => {
    // Arrange.
    const h = await harness();
    h.shellStarts.set("t", startRow());
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];

    // Act.
    await openOnce(h);

    // Assert.
    expect(h.persistence.bashRunCalls).toEqual(["durable:bash:t:start", "open:t"]);
  });

  it("opens a run it remembers no start for without writing anything", async () => {
    // Arrange: a run adopted from an earlier process, whose start the store holds.
    const h = await harness();
    h.persistence.bashFrames = [create(conversationv1.AgentBashSchema, {})];

    // Act.
    await openOnce(h);

    // Assert.
    expect(h.persistence.bashRunCalls).toEqual(["open:t"]);
  });

  it("refuses the watch, loudly, when the start cannot be made durable", async () => {
    // Arrange.
    const h = await harness();
    h.shellStarts.set("t", startRow());
    h.persistence.writeDurableRejects = new PersistenceError("store_unavailable", "the store is down");

    // Act.
    const refused = openOnce(h);

    // Assert: Unavailable, since a store that is down refuses no handle.
    await expect(refused).rejects.toMatchObject({ code: Code.Unavailable });
  });

  it("never opens the run when the start could not be made durable", async () => {
    // Arrange.
    const h = await harness();
    h.shellStarts.set("t", startRow());
    h.persistence.writeDurableRejects = new PersistenceError("store_unavailable", "the store is down");

    // Act.
    await openOnce(h).catch(() => undefined);

    // Assert.
    expect(h.persistence.bashRunCalls).toEqual(["durable:bash:t:start"]);
  });
});

// ---------------------------------------------------------------------------
// The refusals and guards a healthy session never reaches: a dead query, a
// malformed request the wire validator would have caught, and the record
// plane failing in a way that is not a PersistenceError.
// ---------------------------------------------------------------------------

/** A record plane whose page reads reject with something that is not an Error. */
class NonErrorPageStore extends RecordingPersistence {
  override openAgentPage(): Promise<never> {
    return Promise.reject("the store threw a string");
  }
  override readFirstPage(): Promise<never> {
    return Promise.reject("the store threw a string");
  }
}

/** A record plane whose `openBashRun` rejects with a failure the suite chooses. */
class FailingBashStore extends RecordingPersistence {
  constructor(private readonly failure: unknown) {
    super();
  }
  override openBashRun(): Promise<never> {
    return Promise.reject(this.failure);
  }
}

const AGENT = create(conversationv1.AgentIdSchema, { value: "agent-1" });

describe("the prompt row's own guard", () => {
  it("REFUSES to record a prompt that carries no turn id", () => {
    const prompt = create(conversationv1.AgentPromptSchema, { agent: AGENT, said: textSaid("x") });

    expect(() => promptEntry(prompt, AGENT, false)).toThrow(/no turn id cannot be recorded/);
  });
});

describe("StartTurn against a dead query", () => {
  it("refuses query_dead rather than writing a prompt row nothing can deliver", async () => {
    const h = await harness();
    h.queryDead = true;

    expect(failureKind(await h.turns.startTurn(startTurn()))).toBe("queryDead");
  });

  it("writes no prompt row at all when the query is dead", async () => {
    const h = await harness();
    h.queryDead = true;

    await h.turns.startTurn(startTurn());

    expect(h.persistence.durable).toEqual([]);
  });

  it("RAISES when a StartTurn reaches the engine with no turn id", async () => {
    const h = await harness();
    const request = create(shimv1.StartTurnRequestSchema, { said: textSaid("x") });

    await expect(h.turns.startTurn(request)).rejects.toThrow(/without a turn id or a prompt/);
  });

  it("RAISES when a StartTurn reaches the engine with no prompt", async () => {
    const h = await harness();
    const request = create(shimv1.StartTurnRequestSchema, { turn: TURN });

    await expect(h.turns.startTurn(request)).rejects.toThrow(/without a turn id or a prompt/);
  });

  it("still refuses turn_already_open when the second StartTurn names no turn of its own", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());

    const response = await h.turns.startTurn(
      create(shimv1.StartTurnRequestSchema, { said: textSaid("again") }),
    );

    expect(failureKind(response)).toBe("turnAlreadyOpen");
  });

  it("reports a non-Error submission failure by its string value", async () => {
    const h = await harness();
    h.submitRejects = "the vendor threw a string" as unknown as Error;

    const response = await h.turns.startTurn(startTurn());

    expect(response.result.case === "failure" ? response.result.value.detail : undefined).toBe(
      "the vendor threw a string",
    );
  });

  it("answers an empty page when the store rejects the opening read with a non-Error", async () => {
    const h = await harness(new NonErrorPageStore());

    const response = await h.turns.startTurn(startTurn());

    expect(
      response.result.case === "success" ? response.result.value.page?.entries.length : undefined,
    ).toBe(0);
  });
});

describe("UpdateAgent's own guards", () => {
  it("refuses no_session before it looks at the input", async () => {
    const h = await harness();
    h.identity = undefined;

    const response = await h.turns.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        input: create(conversationv1.AgentInputSchema, {
          input: { case: "stop", value: create(conversationv1.AgentStopSchema, {}) },
        }),
      }),
    );

    expect(failureKind(response)).toBe("noSession");
  });

  it("RAISES when UpdateAgent reaches the engine with no input", async () => {
    const h = await harness();

    await expect(h.turns.updateAgent(create(shimv1.UpdateAgentRequestSchema, {}))).rejects.toThrow(
      /with no input/,
    );
  });

  it("RAISES when the input carries no arm", async () => {
    const h = await harness();
    const request = create(shimv1.UpdateAgentRequestSchema, {
      input: create(conversationv1.AgentInputSchema, {}),
    });

    await expect(h.turns.updateAgent(request)).rejects.toThrow(/with no input arm/);
  });

  it("refuses a stop with nothing_running when the vendor query is dead", async () => {
    const h = await harness();
    await h.turns.startTurn(startTurn());
    h.queryDead = true;

    const response = await h.turns.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        input: create(conversationv1.AgentInputSchema, {
          input: { case: "stop", value: create(conversationv1.AgentStopSchema, {}) },
        }),
      }),
    );

    expect(failureKind(response)).toBe("nothingRunning");
  });
});

describe("UpdateAgent.answer's own guards", () => {
  const answerRequest = (
    answer: conversationv1.AgentAnswer,
  ): shimv1.UpdateAgentRequest =>
    create(shimv1.UpdateAgentRequestSchema, {
      input: create(conversationv1.AgentInputSchema, { input: { case: "answer", value: answer } }),
    });

  it("RAISES when a question answer carries no ask", async () => {
    const h = await harness();
    const answer = create(conversationv1.AgentAnswerSchema, {
      answer: {
        case: "questionAnswer",
        value: create(conversationv1.AgentQuestionAnswerSchema, {
          answers: create(conversationv1.AgentQuestionAnswersSchema, {}),
        }),
      },
    });

    await expect(h.turns.updateAgent(answerRequest(answer))).rejects.toThrow(
      /carries no ask or no answers/,
    );
  });

  it("RAISES when an answer carries no arm", async () => {
    const h = await harness();

    await expect(
      h.turns.updateAgent(answerRequest(create(conversationv1.AgentAnswerSchema, {}))),
    ).rejects.toThrow(/an answer carries no arm/);
  });

  it("routes a question answer to the gate, which refuses an ask it is not holding", async () => {
    const h = await harness();
    const answer = create(conversationv1.AgentAnswerSchema, {
      answer: {
        case: "questionAnswer",
        value: create(conversationv1.AgentQuestionAnswerSchema, {
          ask: create(conversationv1.AgentQuestionIdSchema, { value: "q-1" }),
          answers: create(conversationv1.AgentQuestionAnswersSchema, {}),
        }),
      },
    });

    expect(failureKind(await h.turns.updateAgent(answerRequest(answer)))).toBe("noOpenAsk");
  });

  it("refuses answer_mismatch when a permission IS open and the answer names another", async () => {
    const h = await harness();
    void h.gate.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_open",
      requestId: "r",
    });
    await Promise.resolve();
    const answer = create(conversationv1.AgentAnswerSchema, {
      answer: {
        case: "permissionDecision",
        value: create(conversationv1.AgentPermissionDecisionSchema, {
          ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_other" }),
          decision: {
            case: "denied",
            value: create(conversationv1.AgentPermissionDeniedByUserSchema, {}),
          },
        }),
      },
    });

    expect(failureKind(await h.turns.updateAgent(answerRequest(answer)))).toBe("answerMismatch");
  });

  it("refuses no_open_ask for a permission decision that names no ask at all", async () => {
    const h = await harness();
    const answer = create(conversationv1.AgentAnswerSchema, {
      answer: {
        case: "permissionDecision",
        value: create(conversationv1.AgentPermissionDecisionSchema, {
          decision: {
            case: "denied",
            value: create(conversationv1.AgentPermissionDeniedByUserSchema, {}),
          },
        }),
      },
    });

    expect(failureKind(await h.turns.updateAgent(answerRequest(answer)))).toBe("noOpenAsk");
  });
});

describe("KillTurn and DetachForeground without a session", () => {
  it("KillTurn refuses no_session", async () => {
    const h = await harness();
    h.identity = undefined;

    expect(
      failureKind(await h.turns.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN }))),
    ).toBe("noSession");
  });

  it("KillTurn refuses no_turn_open for a request that names no turn at all", async () => {
    const h = await harness();

    expect(failureKind(await h.turns.killTurn(create(shimv1.KillTurnRequestSchema, {})))).toBe(
      "noTurnOpen",
    );
  });

  it("DetachForeground refuses no_session", async () => {
    const h = await harness();
    h.identity = undefined;

    expect(
      failureKind(
        await h.turns.detachForeground(
          create(shimv1.DetachForegroundRequestSchema, {
            unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_1" }),
          }),
        ),
      ),
    ).toBe("noSession");
  });

  it("DetachForeground refuses already_concluded when the vendor query is dead", async () => {
    const h = await harness();
    h.queryDead = true;

    expect(
      failureKind(
        await h.turns.detachForeground(
          create(shimv1.DetachForegroundRequestSchema, {
            unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_1" }),
          }),
        ),
      ),
    ).toBe("alreadyConcluded");
  });
});

describe("WatchAgent's non-persistence failures", () => {
  it("lets a failure that is not a store refusal out as itself, not as NotFound", async () => {
    const h = await harness(new NonErrorPageStore());

    await expect(
      (async () => {
        for await (const _ of h.turns.watchAgent(
          create(shimv1.WatchAgentRequestSchema, {}),
        )) {
          break;
        }
      })(),
    ).rejects.toBe("the store threw a string");
  });
});

describe("WatchBash's failure arms", () => {
  const request = create(shimv1.WatchBashRequestSchema, {
    work: create(conversationv1.DetachedWorkIdSchema, { value: "b01" }),
  });

  const drain = async (stream: AsyncIterable<shimv1.WatchBashResponse>): Promise<void> => {
    for await (const _ of stream) {
      // The failure surfaces from the iteration itself.
    }
  };

  it("RAISES when WatchBash reaches the engine with no work id", async () => {
    const h = await harness();

    await expect(drain(h.turns.watchBash(create(shimv1.WatchBashRequestSchema, {})))).rejects.toThrow(
      /no work id/,
    );
  });

  it("closes the stream with NotFound when the store refuses the run", async () => {
    const h = await harness(
      new FailingBashStore(new PersistenceError("unknown_agent", "no such run")),
    );

    await expect(drain(h.turns.watchBash(request))).rejects.toBeInstanceOf(ConnectError);
  });

  it("names the run in the NotFound it closes with", async () => {
    const h = await harness(
      new FailingBashStore(new PersistenceError("unknown_agent", "no such run")),
    );

    await expect(drain(h.turns.watchBash(request))).rejects.toMatchObject({
      code: Code.NotFound,
    });
  });

  it("closes the stream with Unavailable, never NotFound, when the store stayed unreachable", async () => {
    const h = await harness(
      new FailingBashStore(new PersistenceError("store_unavailable", "connect ENOENT store.sock")),
    );

    await expect(drain(h.turns.watchBash(request))).rejects.toMatchObject({
      code: Code.Unavailable,
    });
  });

  it("lets a failure that is not a store refusal out as itself", async () => {
    const boom = new Error("the reader blew up");
    const h = await harness(new FailingBashStore(boom));

    await expect(drain(h.turns.watchBash(request))).rejects.toBe(boom);
  });
});

describe("StopBash's remaining arms", () => {
  const stopRequest = (work: string): shimv1.StopBashRequest =>
    create(shimv1.StopBashRequestSchema, {
      work: create(conversationv1.DetachedWorkIdSchema, { value: work }),
    });

  const started = (taskId: string, toolUseId: string): SdkTaskStartedMessage =>
    ({
      type: "system",
      subtype: "task_started",
      task_id: taskId,
      tool_use_id: toolUseId,
      description: "",
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: "s",
    });

  it("RAISES when StopBash reaches the engine with no work id", async () => {
    const h = await harness();

    await expect(h.turns.stopBash(create(shimv1.StopBashRequestSchema, {}))).rejects.toThrow(
      /no work id/,
    );
  });

  it("refuses already_ended for a handle the live table watched RETIRE", async () => {
    const h = await harness();
    h.live.onTaskStarted(started("b01", "t"));
    h.live.onTaskNotification({
      type: "system",
      subtype: "task_notification",
      task_id: "b01",
      status: "completed",
      output_file: "",
      summary: "",
      uuid: "00000000-0000-4000-8000-000000000001",
      session_id: "s",
    });

    expect(failureKind(await h.turns.stopBash(stopRequest("t")))).toBe("alreadyEnded");
  });

  it("refuses already_ended when the vendor query is dead under a live handle", async () => {
    const h = await harness();
    h.live.onTaskStarted(started("b01", "t"));
    h.queryDead = true;

    expect(failureKind(await h.turns.stopBash(stopRequest("t")))).toBe("alreadyEnded");
  });
});

describe("DetachForeground's kind-before-state answer", () => {
  it("refuses not_detachable for a live unit whose KIND can never be backgrounded", async () => {
    const h = await harness();
    h.foreground.note("toolu_read", "read", false);

    const response = await h.turns.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_read" }),
      }),
    );

    expect(failureKind(response)).toBe("notDetachable");
  });

  it("refuses a request that addresses no unit at all as invalid input", async () => {
    // Arrange
    const h = await harness();

    // Act
    const refused = h.turns.detachForeground(create(shimv1.DetachForegroundRequestSchema, {}));

    // Assert
    await expect(refused).rejects.toMatchObject({ code: Code.InvalidArgument });
  });

  it("never asks the vendor to move a unit when the request names none", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.detachForeground(create(shimv1.DetachForegroundRequestSchema, {})).catch(() => undefined);

    // Assert
    expect([h.query.calls.filter((call) => call.startsWith("backgroundTasks")), h.userDetaches]).toEqual([[], []]);
  });

  it("records the invalid request, as the validation layer records its own refusal", async () => {
    // Arrange
    const h = await harness();
    const mark = logSinkMark();

    // Act
    await h.turns.detachForeground(create(shimv1.DetachForegroundRequestSchema, {})).catch(() => undefined);

    // Assert
    const record = logRecordsSince(mark).find((r) => r.context.field === "detach_foreground.unit.value");
    expect([record?.level, record?.message]).toEqual([
      "debug",
      "refused a DetachForeground naming no unit as invalid input; the vendor was not asked",
    ]);
  });
});

describe("RollBackSession's turn steps", () => {
  /** One live shell `turn` spawned. */
  function spawn(h: Harness, taskId: string, turn: string): void {
    h.live.onTaskStarted(
      {
        type: "system",
        subtype: "task_started",
        task_id: taskId,
        tool_use_id: `toolu_${taskId}`,
        description: "",
        uuid: "00000000-0000-4000-8000-000000000000",
        session_id: "s",
      },
      turn,
    );
  }

  it("interrupts nothing and answers absence when no turn is open", async () => {
    // Arrange
    const h = await harness();

    // Act
    const interrupted = await h.turns.interruptForRollback();

    // Assert
    expect({ interrupted, calls: h.query.calls.filter((call) => call === "interrupt") }).toEqual({
      interrupted: undefined,
      calls: [],
    });
  });

  it("interrupts the open turn as an unforced kill does, sparing its detached work", async () => {
    // Arrange
    const h = await harness();
    h.open = { id: TURN, keepalive: false, startedAtMs: 1, spendCause: conversationv1.VendorCallCause.USER_PROMPT };
    spawn(h, "b01", TURN.value);

    // Act
    const interrupted = await h.turns.interruptForRollback();

    // Assert
    expect({
      interrupted: interrupted?.id.value,
      calls: h.query.calls.filter((call) => call === "interrupt"),
      stopped: h.query.stoppedTasks,
      open: h.open,
      stopCommands: h.stopCommands.map((held) => held.turn),
    }).toEqual({ interrupted: TURN.value, calls: ["interrupt"], stopped: [], open: undefined, stopCommands: [TURN.value] });
  });

  it("leaves the shim's own keep-alive alone", async () => {
    // Arrange
    const h = await harness();
    openKeepalive(h);

    // Act
    const interrupted = await h.turns.interruptForRollback();

    // Assert
    expect(interrupted).toBeUndefined();
  });

  it("stops the work every named turn spawned and nothing else", async () => {
    // Arrange
    const h = await harness();
    spawn(h, "b00", "turn-0");
    spawn(h, "b01", "turn-1");
    spawn(h, "b02", "turn-2");

    // Act
    const stopped = await h.turns.stopWorkSpawnedBy(["turn-1", "turn-2"]);

    // Assert
    expect({ stopped: stopped.map((entry) => entry.taskId), vendor: h.query.stoppedTasks }).toEqual({
      stopped: ["b01", "b02"],
      vendor: ["b01", "b02"],
    });
  });
});

/** A floor page of one step whose turn's prompt, at `headPointer`, rides as its turn head with steps between. */
function pageWithHead(headPointer: string): conversationv1.HistoryPage {
  return create(conversationv1.HistoryPageSchema, {
    entries: [
      create(conversationv1.HistoryEntryAtSchema, {
        at: create(conversationv1.HistoryPointerSchema, { value: "step-1" }),
        entry: create(conversationv1.HistoryEntrySchema, {
          entry: { case: "agentFrame", value: create(conversationv1.AgentFrameSchema, {}) },
        }),
      }),
    ],
    boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    heads: [
      create(conversationv1.HistoryTurnHeadSchema, {
        entry: create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: headPointer }),
          entry: create(conversationv1.HistoryEntrySchema, {
            entry: { case: "userPrompt", value: create(conversationv1.AgentPromptSchema, {}) },
          }),
        }),
        between: { case: "stepsBetween", value: create(conversationv1.HistoryTurnHeadStepsBetweenSchema, {}) },
      }),
    ],
  });
}

/**
 * AN AGENT'S PROMPT names its sender (StartTurnRequest.sent_by), and the turn
 * verbs hand that sender to the session, which delivers the prompt as another
 * session's message and refuses it when the vendor holds it.
 */
describe("an agent's prompt", () => {
  const SENDER = create(shimv1.StartTurnSentBySchema, { workspaceId: "ws-sender", workspaceName: "parser-fix" });

  /** REQUEST as an agent's prompt from SENDER. */
  const fromAgent = (request: shimv1.StartTurnRequest): shimv1.StartTurnRequest => {
    request.origin = conversationv1.PromptOrigin.AGENT_SENT;
    request.sentBy = SENDER;
    return request;
  };

  it("hands its sender to the session's submit", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(fromAgent(startTurn()));

    // Assert
    expect(h.submitted.map((entry) => entry.sentBy?.workspaceName)).toEqual(["parser-fix"]);
  });

  it("hands no sender for a user's prompt", async () => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(startTurn());

    // Assert
    expect(h.submitted.map((entry) => entry.sentBy)).toEqual([undefined]);
  });

  it("is refused vendor_refused when the session's submit says the vendor held it", async () => {
    // Arrange
    const h = await harness();
    h.submitRejects = new Error("the vendor HELD turn turn-1's message");

    // Act
    const response = await h.turns.startTurn(fromAgent(startTurn()));

    // Assert
    const detail = response.result.case === "failure" ? response.result.value.detail : "";
    expect([failureKind(response), detail, h.open]).toEqual(["vendorRefused", "the vendor HELD turn turn-1's message", undefined]);
  });

  it("hands its sender to the session's join", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);

    // Act
    await h.turns.startTurn(fromAgent(joinTurn()));

    // Assert
    expect(h.joinSentBys.map((sentBy) => sentBy?.workspaceName)).toEqual(["parser-fix"]);
  });

  it("refuses a join the vendor held as vendor_refused, and logs it", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.joinAdmissionRejects = new Error("the vendor HELD turn turn-2's message");
    const mark = logSinkMark();

    // Act
    const response = await h.turns.startTurn(fromAgent(joinTurn()));

    // Assert
    const logged = logRecordsSince(mark).find(
      (record: LogRecord) => record.message === "the vendor did not queue the prompt sent to join the running turn",
    );
    expect([failureKind(response), logged?.level]).toEqual(["vendorRefused", "error"]);
  });

  it("does not remember a held join as started, so its retry is a first start", async () => {
    // Arrange
    const h = await harness();
    openDaemonTurn(h);
    h.joinAdmissionRejects = new Error("the vendor HELD turn turn-2's message");
    await h.turns.startTurn(fromAgent(joinTurn()));
    h.joinAdmissionRejects = undefined;

    // Act
    const response = await h.turns.startTurn(fromAgent(joinTurn()));

    // Assert
    expect([response.result.case, h.joins.length]).toEqual(["success", 2]);
  });
});

describe("a turn no user attends", () => {
  it.each([
    ["a merge's conflict repair", true, conversationv1.PromptOrigin.MERGE_CONFLICT_REPAIR],
    ["a merge's test repair", true, conversationv1.PromptOrigin.MERGE_TEST_REPAIR],
    ["the user's own prompt", false, conversationv1.PromptOrigin.USER_SENT],
    ["a deploy's prompt hook before it lands", true, conversationv1.PromptOrigin.MERGE_BEFORE_ACTION],
    ["a deploy's prompt hook after it lands", true, conversationv1.PromptOrigin.MERGE_AFTER_ACTION],
    ["a displaced turn's resume", false, conversationv1.PromptOrigin.MERGE_DISPLACED_TURN_RESUME],
  ])("opens %s marked unattended: %s", async (_name, unattended, origin) => {
    // Arrange
    const h = await harness();

    // Act
    await h.turns.startTurn(startTurn(TURN, origin));

    // Assert
    expect(h.open?.unattended === true).toBe(unattended);
  });
});

describe("the turns a shim accepted, carried between shims", () => {
  it("answers a repeated StartTurn as the last shim would have, submitting nothing", async () => {
    // Arrange
    const last = await harness();
    const first = await last.turns.startTurn(startTurn());
    const next = await harness();

    // Act
    next.turns.adopt(overTheWire(last.turns.carry()));
    const repeated = await next.turns.startTurn(startTurn());

    // Assert
    expect(next.submitted).toEqual([]);
    expect(repeated.result.case).toBe(first.result.case);
  });
});
