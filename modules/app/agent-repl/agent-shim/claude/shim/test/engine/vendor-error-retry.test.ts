/**
 * test/engine/vendor-error-retry.test.ts — which failed turns are retried,
 * the vendor-error cadence and its window, the schedule stated on the session
 * stream, the retry asked for now, the usage-limit wait for the
 * exhausted window's reset and its tail, and how a chain ends.
 *
 * No clock and no vendor: the scheduler is fired by hand, `nowMs` is a
 * variable, and delivery and the usage reading are scripted.
 */
import { overTheWire } from "../over-the-wire.js";
import { readFileSync } from "node:fs";
import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import {
  USAGE_LIMIT_RETRY_TAIL_MS,
  VENDOR_ERROR_RETRY_BUSY_MS,
  VENDOR_ERROR_RETRY_INTERVAL_MS,
  VENDOR_ERROR_RETRY_WINDOW_MS,
  VendorErrorRetry,
  exhaustedWindow,
  isRetryableApiFailure,
  retryVendorErrorNowResponse,
  stampRetryPromise,
  vendorErrorRetryUpdate,
  type StatedRetry,
  type RateLimitReading,
} from "../../src/engine/vendor-error-retry.js";
import { isVendorErrorRetryPrompt, vendorErrorRetryPrompt } from "../../src/engine/vendor-error-retry-prompt.js";
import type { ShimPromptDelivery } from "../../src/engine/shim-prompt.js";
import { conversationv1, shimv1 } from "../../src/proto.js";
import { ManualScheduler } from "./fakes.js";
import { logRecordsSince, logSinkMark, type LogRecord } from "../log-records.js";

const MINUTE = 60_000;
const START = 1_000_000_000;

// ---------------------------------------------------------------------------
// Builders
// ---------------------------------------------------------------------------

function frame(result: conversationv1.AgentFrame["result"]): conversationv1.AgentFrame {
  return create(conversationv1.AgentFrameSchema, { result });
}

function failed(failure: conversationv1.AgentFailure["failure"]): conversationv1.AgentFrame {
  return frame({ case: "failure", value: create(conversationv1.AgentFailureSchema, { failure }) });
}

function apiFailed(kind: conversationv1.ApiRequestFailed["kind"]): conversationv1.AgentFrame {
  return failed({
    case: "apiRequestFailed",
    value: create(conversationv1.ApiRequestFailedSchema, { message: "API Error", kind }),
  });
}

const unmodeled = (type: string): conversationv1.AgentFrame =>
  apiFailed({ case: "unmodeled", value: create(conversationv1.ApiUnmodeledErrorSchema, { type }) });

const OVERLOADED = apiFailed({ case: "overloaded", value: create(conversationv1.ApiOverloadedSchema, {}) });
const UNREACHABLE = apiFailed({ case: "unreachable", value: create(conversationv1.ApiUnreachableSchema, { code: "ENOTFOUND" }) });
const RATE_LIMITED = apiFailed({ case: "rateLimited", value: create(conversationv1.ApiRateLimitedSchema, {}) });
const INVALID_REQUEST = apiFailed({ case: "invalidRequest", value: create(conversationv1.ApiInvalidRequestSchema, {}) });
const BLOCKING_LIMIT = failed({ case: "blockingLimit", value: create(conversationv1.AgentStoppedAtBlockingLimitSchema, {}) });
const MODEL_ERROR = failed({ case: "modelError", value: create(conversationv1.AgentModelErrorSchema, {}) });
const COMPLETED = frame({
  case: "success",
  value: create(conversationv1.AgentSuccessSchema, {
    outcome: { case: "completed", value: create(conversationv1.AgentCompletedSchema, {}) },
  }),
});

interface WindowAt {
  readonly utilization: number;
  readonly resetsAtMs: number;
}

/** Each window's newest rate-limit event: a window at its limit refused the request. */
function usage(windows: Partial<Record<"five_hour" | "seven_day" | "seven_day_opus", WindowAt>>): readonly RateLimitReading[] {
  return Object.entries(windows).map(([name, at]) => ({
    name,
    status: at.utilization >= 100 ? "rejected" : "allowed",
    resetsAtMs: at.resetsAtMs,
  }));
}

// ---------------------------------------------------------------------------
// Harness
// ---------------------------------------------------------------------------

interface Harness {
  readonly retry: VendorErrorRetry;
  readonly scheduler: ManualScheduler;
  readonly clock: { now: number };
  readonly prompts: string[];
  /** Every schedule the chain stated, in order. */
  readonly states: (StatedRetry | undefined)[];
  /** The last statement standing when each prompt was delivered. */
  readonly statedAtDelivery: (StatedRetry | undefined)[];
  delivery: ShimPromptDelivery | Error;
  reading: readonly RateLimitReading[];
  readings: number;
  /** Every standing the chain told, in order: true as one opens, false as it ends. */
  readonly standings: boolean[];
  /** Whether the session's network fault stands, as the retry reads it. */
  faultStanding: boolean;
  /** Every network fault the retry stood, by its detail. */
  readonly stoodFaults: string[];
}

function harness(): Harness {
  const scheduler = new ManualScheduler();
  const clock = { now: START };
  const prompts: string[] = [];
  const states: (StatedRetry | undefined)[] = [];
  const statedAtDelivery: (StatedRetry | undefined)[] = [];
  const standings: boolean[] = [];
  const h: Harness = {
    standings,
    scheduler,
    clock,
    prompts,
    states,
    statedAtDelivery,
    delivery: { kind: "delivered", turnId: "retry-1" },
    reading: usage({}),
    readings: 0,
    faultStanding: false,
    stoodFaults: [],
    retry: new VendorErrorRetry({
      deliver: (prompt) => {
        prompts.push(prompt);
        statedAtDelivery.push(states.at(-1));
        const answer = h.delivery;
        return answer instanceof Error ? Promise.reject(answer) : Promise.resolve(answer);
      },
      state: (scheduled) => {
        states.push(scheduled);
      },
      standing: (stands) => {
        standings.push(stands);
      },
      readLimits: () => {
        h.readings += 1;
        return h.reading;
      },
      network: {
        faultStands: () => h.faultStanding,
        standFault: (detail) => {
          h.stoodFaults.push(detail);
          h.faultStanding = true;
        },
      },
      nowMs: () => clock.now,
      scheduler,
    }),
  };
  return h;
}

/** Let every queued promise continuation run. */
async function settle(): Promise<void> {
  for (let i = 0; i < 10; i++) await Promise.resolve();
}

/** A turn the vendor failed with TERMINAL. */
async function failedTurnEnds(h: Harness, turnId: string | undefined, terminal = OVERLOADED): Promise<void> {
  h.retry.turnEnded(turnId, terminal);
  await settle();
}

/** Fire the pending retry and let its delivery settle. */
async function fire(h: Harness): Promise<void> {
  h.scheduler.fireTimeout();
  await settle();
}

const recordsSaying = (records: LogRecord[], message: string): LogRecord[] =>
  records.filter((record) => record.message === message);

// ---------------------------------------------------------------------------
// The prompt
// ---------------------------------------------------------------------------

describe("the retry prompt", () => {
  it("is recognized as the shim's own", () => {
    // Act
    const prompt = vendorErrorRetryPrompt(3);

    // Assert
    expect(isVendorErrorRetryPrompt(prompt)).toBe(true);
  });

  it("names its attempt", () => {
    // Act
    const prompt = vendorErrorRetryPrompt(3);

    // Assert
    expect(prompt).toContain("automatic retry 3");
  });

  it("does not claim an ordinary prompt", () => {
    // Act
    const claimed = isVendorErrorRetryPrompt("continue please");

    // Assert
    expect(claimed).toBe(false);
  });
});

// ---------------------------------------------------------------------------
// The exhausted window
// ---------------------------------------------------------------------------

describe("exhaustedWindow", () => {
  const cases: { name: string; usage: readonly RateLimitReading[]; expected: ReturnType<typeof exhaustedWindow> }[] = [
    {
      name: "an exhausted session window answers its reset",
      usage: usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } }),
      expected: { window: "session", name: "five_hour", resetsAtMs: START + 76 * MINUTE },
    },
    {
      name: "an exhausted weekly window answers its reset",
      usage: usage({
        five_hour: { utilization: 20, resetsAtMs: START + 60 * MINUTE },
        seven_day: { utilization: 100, resetsAtMs: START + 3 * 24 * 60 * MINUTE },
      }),
      expected: { window: "weekly", name: "seven_day", resetsAtMs: START + 3 * 24 * 60 * MINUTE },
    },
    {
      name: "a model's weekly window counts as weekly",
      usage: usage({ seven_day_opus: { utilization: 100, resetsAtMs: START + 90 * MINUTE } }),
      expected: { window: "weekly", name: "seven_day_opus", resetsAtMs: START + 90 * MINUTE },
    },
    {
      name: "of two exhausted windows the later reset answers",
      usage: usage({
        five_hour: { utilization: 100, resetsAtMs: START + 60 * MINUTE },
        seven_day: { utilization: 100, resetsAtMs: START + 600 * MINUTE },
      }),
      expected: { window: "weekly", name: "seven_day", resetsAtMs: START + 600 * MINUTE },
    },
    {
      name: "a window whose newest event allowed the request is not exhausted",
      usage: usage({ five_hour: { utilization: 99.9, resetsAtMs: START + 60 * MINUTE } }),
      expected: undefined,
    },
    {
      name: "an exhausted window whose reset has passed is not waited for",
      usage: usage({ five_hour: { utilization: 100, resetsAtMs: START - MINUTE } }),
      expected: undefined,
    },
    {
      name: "a session that saw no rate-limit event has no exhausted window",
      usage: [],
      expected: undefined,
    },
  ];

  it.each(cases)("$name", ({ usage: sampled, expected }) => {
    // Act
    const exhausted = exhaustedWindow(sampled, START);

    // Assert
    expect(exhausted).toEqual(expected);
  });
});

// ---------------------------------------------------------------------------
// Which failures open a chain
// ---------------------------------------------------------------------------

describe("a failed turn", () => {
  it("opens a chain on a retryable API failure", async () => {
    // Arrange
    const h = harness();

    // Act
    await failedTurnEnds(h, "turn-1");

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("opens no chain for an API refusal of the request itself", () => {
    // Arrange
    const h = harness();

    // Act
    h.retry.turnEnded("turn-1", INVALID_REQUEST);

    // Assert
    expect(h.retry.standing()).toBe(false);
  });

  it("opens no chain for a failure that is not an API failure", () => {
    // Arrange
    const h = harness();

    // Act
    h.retry.turnEnded("turn-1", MODEL_ERROR);

    // Assert
    expect(h.retry.standing()).toBe(false);
  });

  it("opens no chain for a completed turn", () => {
    // Arrange
    const h = harness();

    // Act
    h.retry.turnEnded("turn-1", COMPLETED);

    // Assert
    expect(h.retry.standing()).toBe(false);
  });

  it("records the chain opening", async () => {
    // Arrange
    const h = harness();
    const before = logSinkMark();

    // Act
    await failedTurnEnds(h, "turn-1");

    // Assert
    const opened = recordsSaying(logRecordsSince(before), "the turn ended on a failure agent-repl retries; a retry chain opened");
    expect(opened.map((record) => record.context["turn_id"])).toEqual(["turn-1"]);
  });
});

// ---------------------------------------------------------------------------
// The vendor-error cadence
// ---------------------------------------------------------------------------

describe("the vendor-error cadence", () => {
  it("delivers the first retry when the interval elapses", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    await fire(h);

    // Assert
    expect(h.prompts).toEqual([vendorErrorRetryPrompt(1)]);
  });

  it("schedules the next retry when the retried turn fails the same way", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now += 10 * MINUTE;

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("numbers each delivered retry", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    await failedTurnEnds(h, "retry-1");
    h.delivery = { kind: "delivered", turnId: "retry-2" };

    // Act
    await fire(h);

    // Assert
    expect(h.prompts).toEqual([vendorErrorRetryPrompt(1), vendorErrorRetryPrompt(2)]);
  });

  it("ends the chain when the retried turn is answered", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.turnEnded("retry-1", COMPLETED);

    // Assert
    expect({ standing: h.retry.standing(), scheduled: h.retry.scheduled() }).toEqual({ standing: false, scheduled: false });
  });

  it("tells its standing as a chain opens and as it ends", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.turnEnded("retry-1", COMPLETED);

    // Assert: open once, then ended -- never ended while it stood between attempts.
    expect(h.standings).toEqual([true, false]);
  });

  it("tells its end when it gives up", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now += VENDOR_ERROR_RETRY_WINDOW_MS;

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    expect(h.standings).toEqual([true, false]);
  });

  it("ends the chain when the retried turn fails on a refusal", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.turnEnded("retry-1", INVALID_REQUEST);

    // Assert
    expect(h.retry.standing()).toBe(false);
  });

  it("is not moved by another turn's end while the retry runs", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.turnEnded("vendor-turn", COMPLETED);
    h.retry.turnEnded("retry-1", COMPLETED);

    // Assert: the retry's own end still ended it, as answered.
    expect(h.retry.standing()).toBe(false);
  });

  it("keeps waiting for the retry it delivered when another turn ends first", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.turnEnded("vendor-turn", COMPLETED);

    // Assert
    expect(h.retry.standing()).toBe(true);
  });

  it("is not moved by another turn's end while the retry waits to be delivered", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.turnEnded("vendor-turn", COMPLETED);

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("measures the window from the chain's first failure", async () => {
    // Arrange: the chain's first failure is two hours ago, less a few seconds.
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now += VENDOR_ERROR_RETRY_WINDOW_MS - 5_000;

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

  it("makes the last retry that starts inside the window", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now += VENDOR_ERROR_RETRY_WINDOW_MS - VENDOR_ERROR_RETRY_INTERVAL_MS;

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("gives up at ERROR once the window is spent", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now += VENDOR_ERROR_RETRY_WINDOW_MS;
    const before = logSinkMark();

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the vendor kept failing the turn for the whole retry window; agent-repl stopped retrying and the turn keeps its failure",
    );
    expect(records.map((record) => ({ level: record.level, retries: record.context["retries"] }))).toEqual([
      { level: "error", retries: 1 },
    ]);
  });

  it("leaves no chain once the window is spent", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now += VENDOR_ERROR_RETRY_WINDOW_MS;

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    expect(h.retry.standing()).toBe(false);
  });
});

// ---------------------------------------------------------------------------
// Delivery
// ---------------------------------------------------------------------------

describe("delivering a retry", () => {
  it("asks again shortly while the main agent is busy", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = { kind: "busy", detail: "a keep-alive turn is open" };

    // Act
    await fire(h);

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_BUSY_MS);
  });

  it("ends the chain when the session can never take the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = { kind: "unavailable", detail: "the session is standing down" };

    // Act
    await fire(h);

    // Assert
    expect({ standing: h.retry.standing(), scheduled: h.retry.scheduled() }).toEqual({ standing: false, scheduled: false });
  });

  it("gives up at ERROR when the vendor refuses the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the prompt queue is closed");
    const before = logSinkMark();

    // Act
    await fire(h);

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the vendor refused the retry prompt; agent-repl stopped retrying and the turn keeps its failure",
    );
    expect(records.map((record) => ({ level: record.level, cause: record.context["cause"] }))).toEqual([
      { level: "error", cause: "the prompt queue is closed" },
    ]);
  });

  it("leaves no chain when the vendor refuses the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the prompt queue is closed");

    // Act
    await fire(h);

    // Assert
    expect(h.retry.standing()).toBe(false);
  });

  it("is not revived by a delivery that lands after the chain ended", async () => {
    // Arrange
    const scheduler = new ManualScheduler();
    let release: (delivery: ShimPromptDelivery) => void = () => undefined;
    const pending = new Promise<ShimPromptDelivery>((resolve) => {
      release = resolve;
    });
    const retry = new VendorErrorRetry({
      deliver: () => pending,
      state: () => undefined,
      standing: () => undefined,
      readLimits: () => [],
      network: { faultStands: () => false, standFault: () => undefined },
      nowMs: () => START,
      scheduler,
    });
    retry.turnEnded("turn-1", OVERLOADED);
    scheduler.fireTimeout();
    retry.promptSubmitted("turn-2");

    // Act
    release({ kind: "delivered", turnId: "retry-1" });
    await settle();

    // Assert
    expect(retry.standing()).toBe(false);
  });
});

// ---------------------------------------------------------------------------
// The usage-limit wait
// ---------------------------------------------------------------------------

describe("a usage-limit failure", () => {
  it("retries when the exhausted session window resets", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } });

    // Act
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(76 * MINUTE);
  });

  it("retries when the exhausted weekly window resets", async () => {
    // Arrange
    const h = harness();
    const weeklyReset = START + 2 * 24 * 60 * MINUTE;
    h.reading = usage({
        five_hour: { utilization: 30, resetsAtMs: START + 60 * MINUTE },
        seven_day: { utilization: 100, resetsAtMs: weeklyReset },
      });

    // Act
    h.retry.turnEnded("turn-1", RATE_LIMITED);
    await settle();

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(weeklyReset - START);
  });

  it("waits for the reset of a 429 with an exhausted window", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } });

    // Act
    await failedTurnEnds(h, "turn-1", RATE_LIMITED);

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(76 * MINUTE);
  });

  it("reads the account's usage after the failure", async () => {
    // Arrange
    const h = harness();

    // Act
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    expect(h.readings).toBe(1);
  });

  it("does not read the usage for a failure that is not a usage limit", async () => {
    // Arrange
    const h = harness();

    // Act
    await failedTurnEnds(h, "turn-1");

    // Assert
    expect(h.readings).toBe(0);
  });

  it("retries every interval after the reset while the vendor still refuses", async () => {
    // Arrange
    const h = harness();
    const reset = START + 76 * MINUTE;
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: reset } });
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();
    h.clock.now = reset;
    await fire(h);

    // Act
    h.retry.turnEnded("retry-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("gives up at ERROR once the tail after the reset is spent", async () => {
    // Arrange
    const h = harness();
    const reset = START + 76 * MINUTE;
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: reset } });
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();
    h.clock.now = reset + USAGE_LIMIT_RETRY_TAIL_MS - VENDOR_ERROR_RETRY_INTERVAL_MS / 2;
    await fire(h);
    const before = logSinkMark();

    // Act
    h.retry.turnEnded("retry-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the vendor kept refusing the turn's usage after the window reset; agent-repl stopped retrying and the turn keeps its failure",
    );
    expect(records.map((record) => ({ level: record.level, window: record.context["window"] }))).toEqual([
      { level: "error", window: "session" },
    ]);
  });

  it("waits for a later reset the fresh reading names", async () => {
    // Arrange: the session window resets, and the weekly one is now the exhausted one.
    const h = harness();
    const reset = START + 76 * MINUTE;
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: reset } });
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();
    h.clock.now = reset;
    await fire(h);
    const weeklyReset = reset + 24 * 60 * MINUTE;
    h.reading = usage({ seven_day: { utilization: 100, resetsAtMs: weeklyReset } });

    // Act
    h.retry.turnEnded("retry-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(weeklyReset - reset);
  });

  it("retries a 429 with no exhausted window as a vendor error", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 40, resetsAtMs: START + 60 * MINUTE } });

    // Act
    await failedTurnEnds(h, "turn-1", RATE_LIMITED);

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("does not retry a blocking limit with no exhausted window", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 40, resetsAtMs: START + 60 * MINUTE } });

    // Act
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    expect({ standing: h.retry.standing(), scheduled: h.retry.scheduled() }).toEqual({ standing: false, scheduled: false });
  });

  it("records why it is not retried when no rate-limit event refused a request", async () => {
    // Arrange
    const h = harness();
    h.reading = [];
    const before = logSinkMark();

    // Act
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the usage-limit failure names no exhausted allowance to wait for; the turn is not retried",
    );
    expect(records.map((record) => record.context["detail"])).toEqual([
      "no window's newest rate-limit event refused a request and is still to reset",
    ]);
  });

  it("is not scheduled once a prompt is submitted after the usage-limit failure", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } });
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);

    // Act
    h.retry.promptSubmitted("turn-2");
    await settle();

    // Assert
    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });
});

// ---------------------------------------------------------------------------
// How a chain ends
// ---------------------------------------------------------------------------

describe("ending a chain", () => {
  it("yields to a submitted prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.promptSubmitted("turn-2");

    // Assert
    expect({ standing: h.retry.standing(), scheduled: h.retry.scheduled() }).toEqual({ standing: false, scheduled: false });
  });

  it("opens a fresh chain when the submitted prompt fails the same way", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.retry.promptSubmitted("turn-2");

    // Act
    await failedTurnEnds(h, "turn-2");

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("cancels the pending retry at stand-down", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.stop("the session stood down");

    // Assert
    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

  it("records the abandoned chain at stand-down", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    const before = logSinkMark();

    // Act
    h.retry.stop("the session stood down");

    // Assert
    const records = recordsSaying(logRecordsSince(before), "the shim is standing down; the failed turn keeps its failure");
    expect(records.map((record) => record.context["reason"])).toEqual(["the session stood down"]);
  });

  it("opens nothing after stand-down", async () => {
    // Arrange
    const h = harness();
    h.retry.stop("the session stood down");

    // Act
    await failedTurnEnds(h, "turn-1");

    // Assert
    expect(h.retry.standing()).toBe(false);
  });
});

// ---------------------------------------------------------------------------
// Which API failures waiting can cure
// ---------------------------------------------------------------------------

describe("isRetryableApiFailure", () => {
  const api = (kind: conversationv1.ApiRequestFailed["kind"]): conversationv1.AgentFrame => apiFailed(kind);
  const cases: { name: string; frame: conversationv1.AgentFrame; expected: boolean }[] = [
    { name: "an overload", frame: OVERLOADED, expected: true },
    { name: "the API's own error", frame: api({ case: "internal", value: create(conversationv1.ApiInternalSchema, {}) }), expected: true },
    { name: "a rate limit", frame: RATE_LIMITED, expected: true },
    { name: "a connection that never reached the API", frame: api({ case: "unreachable", value: create(conversationv1.ApiUnreachableSchema, { code: "ECONNRESET" }) }), expected: true },
    { name: "a failure that stated no status", frame: unmodeled("unknown"), expected: true },
    { name: "a 502", frame: unmodeled("http_502"), expected: true },
    { name: "a 408", frame: unmodeled("http_408"), expected: true },
    { name: "a 409", frame: unmodeled("http_409"), expected: true },
    { name: "an unmodeled class with no status", frame: unmodeled("new_vendor_class"), expected: false },
    { name: "a 418", frame: unmodeled("http_418"), expected: false },
    { name: "a malformed request", frame: INVALID_REQUEST, expected: false },
    {
      name: "a rejected credential",
      frame: api({ case: "authenticationFailed", value: create(conversationv1.ApiAuthenticationFailedSchema, {}) }),
      expected: false,
    },
    { name: "a billing refusal", frame: api({ case: "billingError", value: create(conversationv1.ApiBillingErrorSchema, {}) }), expected: false },
    { name: "a request too large", frame: api({ case: "requestTooLarge", value: create(conversationv1.ApiRequestTooLargeSchema, {}) }), expected: false },
    { name: "a failure that is not an API failure", frame: MODEL_ERROR, expected: false },
    { name: "a completed turn", frame: COMPLETED, expected: false },
  ];

  it.each(cases)("$name: $expected", ({ frame: terminal, expected }) => {
    // Act
    const retryable = isRetryableApiFailure(terminal);

    // Assert
    expect(retryable).toBe(expected);
  });

  it("throws on an API failure that carries no kind", () => {
    // Arrange
    const kindless = failed({ case: "apiRequestFailed", value: create(conversationv1.ApiRequestFailedSchema, { message: "x" }) });

    // Act, Assert
    expect(() => isRetryableApiFailure(kindless)).toThrow("an api_request_failed terminal carries no kind");
  });
});

// ---------------------------------------------------------------------------
// The stated schedule
// ---------------------------------------------------------------------------

describe("the stated schedule", () => {
  it("states the first retry, its instant and the failure it retries", async () => {
    // Arrange
    const h = harness();

    // Act
    await failedTurnEnds(h, "turn-1");

    // Assert
    expect(h.states).toEqual([{ attempt: 1, atMs: START + VENDOR_ERROR_RETRY_INTERVAL_MS, status: "API Error" }]);
  });

  it("states the retry being made just before its prompt is delivered", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    await fire(h);

    // Assert
    expect(h.statedAtDelivery).toEqual([{ attempting: true, attempt: 1, status: "API Error" }]);
  });

  it("states the retry being made when it is asked for now", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    await h.retry.retryNow();

    // Assert
    expect(h.statedAtDelivery).toEqual([{ attempting: true, attempt: 1, status: "API Error" }]);
  });

  it("states the next schedule after an attempt that found the main agent busy", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = { kind: "busy", detail: "a keep-alive is running" };

    // Act
    await fire(h);

    // Assert
    expect(h.states.slice(1)).toEqual([
      { attempting: true, attempt: 1, status: "API Error" },
      { attempt: 1, atMs: START + VENDOR_ERROR_RETRY_BUSY_MS, status: "API Error" },
    ]);
  });

  it("states the promised retry abandoned after an attempt the vendor refused", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the input stream is closed");

    // Act
    await fire(h);

    // Assert: no retry is due, and the failure turn-1 was promised a retry for
    // stands (conversation.v1.SessionVendorErrorRetryAbandoned).
    expect(h.states.slice(1)).toEqual([
      { attempting: true, attempt: 1, status: "API Error" },
      { abandoned: true, failedTurn: "turn-1", cause: "the input stream is closed" },
    ]);
  });

  it("states that none is due once the retry is delivered", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    await fire(h);

    // Assert
    expect(h.states.at(-1)).toBeUndefined();
  });

  it("states the next attempt's number after a retried turn fails", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    await failedTurnEnds(h, "retry-1");

    // Assert
    const last = h.states.at(-1);
    expect(last !== undefined && "attempt" in last ? last.attempt : undefined).toBe(2);
  });

  it("states that none is due when a submitted prompt ends the chain", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.promptSubmitted("turn-2");

    // Assert
    expect(h.states).toEqual([{ attempt: 1, atMs: START + VENDOR_ERROR_RETRY_INTERVAL_MS, status: "API Error" }, undefined]);
  });

  it("states the window's reset as the instant of a usage-limit retry", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } });

    // Act
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Assert
    expect(h.states.at(-1)).toMatchObject({ atMs: START + 76 * MINUTE });
  });

  it("states nothing for a failure it does not retry", () => {
    // Arrange
    const h = harness();

    // Act
    h.retry.turnEnded("turn-1", INVALID_REQUEST);

    // Assert
    expect(h.states).toEqual([]);
  });
});

// ---------------------------------------------------------------------------
// The API reachable again
// ---------------------------------------------------------------------------

describe("networkRecovered", () => {
  it("makes a vendor-error retry waiting out its interval at once", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect([h.prompts.length, h.scheduler.pendingTimeout()]).toEqual([1, undefined]);
  });

  it("leaves a usage-limit retry at its window's reset", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } });
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect([h.prompts.length, h.scheduler.pendingTimeout()?.delayMs]).toEqual([0, 76 * MINUTE]);
  });

  it("makes nothing when no retry is pending", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect(h.prompts).toHaveLength(1);
  });
});

describe("the network latch", () => {
  it("leaves an unreachable failure and a fault opened over an interval in the same latched state", async () => {
    // Arrange: one chain latched by its unreachable failure, one moved onto
    // the latch when the fault opened over its interval.
    const unreachable = harness();
    unreachable.faultStanding = true;
    const moved = harness();
    await failedTurnEnds(moved, "turn-1");

    // Act
    await failedTurnEnds(unreachable, "turn-1", UNREACHABLE);
    moved.retry.networkFaultOpened();

    // Assert
    const latched = (h: Harness): unknown[] => [h.scheduler.pendingTimeout(), h.retry.awaitingNetwork(), h.states.at(-1)];
    expect(latched(moved)).toEqual(latched(unreachable));
  });
});

describe("networkFaultOpened", () => {
  it("cancels the timer of a vendor-error retry waiting out its interval", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.networkFaultOpened();

    // Assert
    expect([h.scheduler.pendingTimeout(), h.retry.awaitingNetwork()]).toEqual([undefined, true]);
  });

  it("states the moved retry as waiting for the network", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.networkFaultOpened();

    // Assert
    expect(h.states.at(-1)).toEqual({ awaitingNetwork: true, attempt: 1, status: "API Error" });
  });

  it("makes the moved retry when the network fault resolves", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.retry.networkFaultOpened();

    // Act
    h.retry.networkFaultResolved();
    await settle();

    // Assert
    expect(h.prompts).toHaveLength(1);
  });

  it("logs the move at info", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    const before = logSinkMark();

    // Act
    h.retry.networkFaultOpened();

    // Assert
    expect(
      recordsSaying(
        logRecordsSince(before),
        "the network fault opened while a retry waited out its interval; agent-repl makes it when the fault resolves, on no timer",
      ).map((record) => record.level),
    ).toEqual(["info"]);
  });

  it("leaves a usage-limit retry at its window's reset", async () => {
    // Arrange
    const h = harness();
    h.reading = usage({ five_hour: { utilization: 100, resetsAtMs: START + 76 * MINUTE } });
    h.retry.turnEnded("turn-1", BLOCKING_LIMIT);
    await settle();

    // Act
    h.retry.networkFaultOpened();

    // Assert
    expect([h.scheduler.pendingTimeout()?.delayMs, h.retry.awaitingNetwork()]).toEqual([76 * MINUTE, false]);
  });

  it("does nothing while the latest retry runs as a turn", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    const stated = h.states.length;

    // Act
    h.retry.networkFaultOpened();

    // Assert
    expect([h.retry.awaitingNetwork(), h.states.length]).toEqual([false, stated]);
  });

  it("does nothing after stand-down", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.retry.stop("test");

    // Act
    h.retry.networkFaultOpened();

    // Assert
    expect(h.retry.awaitingNetwork()).toBe(false);
  });
});

// ---------------------------------------------------------------------------
// The retry that waits for the network (the latch)
// ---------------------------------------------------------------------------

describe("a failure that never reached the API", () => {
  it("schedules no timer for an unreachable failure", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;

    // Act
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Assert
    expect([h.scheduler.pendingTimeout(), h.retry.awaitingNetwork()]).toEqual([undefined, true]);
  });

  it("schedules no timer for a retryable failure while the network fault stands", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;

    // Act
    await failedTurnEnds(h, "turn-1", unmodeled("unknown"));

    // Assert
    expect([h.scheduler.pendingTimeout(), h.retry.awaitingNetwork()]).toEqual([undefined, true]);
  });

  it("keeps the interval for a vendor error while no network fault stands", async () => {
    // Arrange
    const h = harness();

    // Act
    await failedTurnEnds(h, "turn-1", OVERLOADED);

    // Assert
    expect([h.scheduler.pendingTimeout()?.delayMs, h.retry.awaitingNetwork()]).toEqual([VENDOR_ERROR_RETRY_INTERVAL_MS, false]);
  });

  it("delivers no retry however long the fault stands", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Act
    h.clock.now += 3 * VENDOR_ERROR_RETRY_WINDOW_MS;
    await settle();

    // Assert
    expect(h.prompts).toEqual([]);
  });

  it("stands the network fault when the unreachable failure found none standing", async () => {
    // Arrange
    const h = harness();

    // Act
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Assert
    expect(h.stoodFaults).toEqual(["API Error"]);
  });

  it("stands no second fault when one already stands", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;

    // Act
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Assert
    expect(h.stoodFaults).toEqual([]);
  });

  it("states the retry as waiting for the network, with no instant", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;

    // Act
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Assert
    expect(h.states).toEqual([{ awaitingNetwork: true, attempt: 1, status: "API Error" }]);
  });

  it("makes the retry exactly once when the probe answers", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Act
    h.retry.networkRecovered();
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect(h.prompts).toEqual([vendorErrorRetryPrompt(1)]);
  });

  it("makes the retry when a request reaching the vendor resolves the fault", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Act
    h.retry.networkFaultResolved();
    await settle();

    // Assert
    expect(h.prompts).toEqual([vendorErrorRetryPrompt(1)]);
  });

  it("leaves a vendor error on its interval when a request reaches the vendor", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1", OVERLOADED);

    // Act
    h.retry.networkFaultResolved();
    await settle();

    // Assert
    expect([h.prompts.length, h.scheduler.pendingTimeout()?.delayMs]).toEqual([0, VENDOR_ERROR_RETRY_INTERVAL_MS]);
  });

  it("states the retry being made when the latch fires", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect(h.statedAtDelivery).toEqual([{ attempting: true, attempt: 1, status: "API Error" }]);
  });

  it("waits on the latch again when the retried turn fails to reach the API", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);
    h.retry.networkRecovered();
    await settle();

    // Act
    await failedTurnEnds(h, "retry-1", UNREACHABLE);

    // Assert
    expect([h.scheduler.pendingTimeout(), h.states.at(-1)]).toEqual([undefined, { awaitingNetwork: true, attempt: 2, status: "API Error" }]);
  });

  it("starts a fresh vendor-error window at the first failure that reached the API", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);
    h.clock.now += 3 * VENDOR_ERROR_RETRY_WINDOW_MS;
    h.faultStanding = false;
    h.retry.networkRecovered();
    await settle();

    // Act
    await failedTurnEnds(h, "retry-1", OVERLOADED);

    // Assert
    expect(h.scheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("yields to a prompt submitted while it waits, and the prompt's own failure waits on the latch", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);
    h.retry.promptSubmitted("turn-2");

    // Act
    await failedTurnEnds(h, "turn-2", UNREACHABLE);
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect({ prompts: h.prompts, states: h.states.slice(1, 3) }).toEqual({
      prompts: [vendorErrorRetryPrompt(1)],
      states: [undefined, { awaitingNetwork: true, attempt: 1, status: "API Error" }],
    });
  });

  it("makes nothing on the latch once a submitted prompt ended the chain", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);
    h.retry.promptSubmitted("turn-2");

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect(h.prompts).toEqual([]);
  });

  it("makes nothing on the latch after stand-down", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);
    h.retry.stop("the session stood down");

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    expect(h.prompts).toEqual([]);
  });

  it("is made at once when asked for now", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect({ outcome, prompts: h.prompts, latched: h.retry.awaitingNetwork() }).toEqual({
      outcome: { kind: "retried" },
      prompts: [vendorErrorRetryPrompt(1)],
      latched: false,
    });
  });

  it("records the wait with the network cause", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    const before = logSinkMark();

    // Act
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the turn failed because the API could not be reached; agent-repl retries it when the network fault resolves, on no timer",
    );
    expect(records.map((record) => [record.level, record.context["unreachable"], record.context["fault_stood"]])).toEqual([["info", true, true]]);
  });

  it("records the latch firing and what fired it", async () => {
    // Arrange
    const h = harness();
    h.faultStanding = true;
    await failedTurnEnds(h, "turn-1", UNREACHABLE);
    const before = logSinkMark();

    // Act
    h.retry.networkRecovered();
    await settle();

    // Assert
    const records = recordsSaying(logRecordsSince(before), "the network fault resolved; agent-repl makes the retry that waited for the network");
    expect(records.map((record) => [record.context["attempt"], record.context["how"]])).toEqual([[1, "the reachability probe answered"]]);
  });
});

// ---------------------------------------------------------------------------
// The retry asked for now
// ---------------------------------------------------------------------------

describe("retryNow", () => {
  it("delivers the pending retry at once", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect({ outcome, prompts: h.prompts }).toEqual({ outcome: { kind: "retried" }, prompts: [vendorErrorRetryPrompt(1)] });
  });

  it("cancels the timer it overtook", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    await h.retry.retryNow();

    // Assert
    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

  it("makes nothing when no chain stands", async () => {
    // Arrange
    const h = harness();

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect({ outcome, prompts: h.prompts }).toEqual({ outcome: { kind: "nothing_scheduled" }, prompts: [] });
  });

  it("makes nothing while the latest retry runs as a turn", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect({ outcome, prompts: h.prompts.length }).toEqual({ outcome: { kind: "nothing_scheduled" }, prompts: 1 });
  });

  it("makes nothing after stand-down", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.retry.stop("the session stood down");

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect(outcome).toEqual({ kind: "nothing_scheduled" });
  });

  it("answers busy and asks again shortly when the main agent is busy", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = { kind: "busy", detail: "a keep-alive turn is open" };

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect({ outcome, delay: h.scheduler.pendingTimeout()?.delayMs }).toEqual({
      outcome: { kind: "busy", detail: "a keep-alive turn is open" },
      delay: VENDOR_ERROR_RETRY_BUSY_MS,
    });
  });

  it("answers ended when the session cannot take the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = { kind: "unavailable", detail: "the session is standing down" };

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect({ outcome, standing: h.retry.standing() }).toEqual({
      outcome: { kind: "ended", detail: "the session is standing down" },
      standing: false,
    });
  });

  it("answers ended when the vendor refuses the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the prompt queue is closed");

    // Act
    const outcome = await h.retry.retryNow();

    // Assert
    expect(outcome).toEqual({ kind: "ended", detail: "the prompt queue is closed" });
  });

  it("records the retry asked for now", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    const before = logSinkMark();

    // Act
    await h.retry.retryNow();

    // Assert
    const records = recordsSaying(logRecordsSince(before), "a retry was asked for now; agent-repl makes it at once");
    expect(records.map((record) => record.context["attempt"])).toEqual([1]);
  });
});

// ---------------------------------------------------------------------------
// The wire
// ---------------------------------------------------------------------------

describe("vendorErrorRetryUpdate", () => {
  it("carries a scheduled retry whole", () => {
    // Act
    const update = vendorErrorRetryUpdate({ attempt: 3, atMs: START, status: "Overloaded" });

    // Assert
    expect(update.update.case === "vendorErrorRetry" && update.update.value.stated.case === "scheduled" ? update.update.value.stated.value : undefined).toEqual(
      create(conversationv1.SessionVendorErrorRetryScheduledSchema, { attempt: 3, nextAttemptAtMs: BigInt(START), status: "Overloaded" }),
    );
  });

  it("carries a retry being made whole", () => {
    // Act
    const update = vendorErrorRetryUpdate({ attempting: true, attempt: 2, status: "Overloaded" });

    // Assert
    const stated = update.update.case === "vendorErrorRetry" ? update.update.value.stated : undefined;
    expect(stated).toEqual({
      case: "attempting",
      value: create(conversationv1.SessionVendorErrorRetryAttemptingSchema, { attempt: 2, status: "Overloaded" }),
    });
  });

  it("states no schedule when none is due", () => {
    // Act
    const update = vendorErrorRetryUpdate(undefined);

    // Assert
    expect(update.update.case === "vendorErrorRetry" ? update.update.value.stated.case : "wrong arm").toBeUndefined();
  });

  it("carries a retry waiting for the network whole, with no instant", () => {
    // Act
    const update = vendorErrorRetryUpdate({ awaitingNetwork: true, attempt: 4, status: "ENOTFOUND" });

    // Assert
    expect(update.update.case === "vendorErrorRetry" ? update.update.value.stated : undefined).toEqual({
      case: "awaitingNetwork",
      value: create(conversationv1.SessionVendorErrorRetryAwaitingNetworkSchema, { attempt: 4, status: "ENOTFOUND" }),
    });
  });
});

describe("retryVendorErrorNowResponse", () => {
  it.each([
    [{ kind: "retried" } as const, "retried"],
    [{ kind: "nothing_scheduled" } as const, "nothingScheduled"],
    [{ kind: "busy", detail: "d" } as const, "busy"],
    [{ kind: "ended", detail: "d" } as const, "ended"],
  ])("answers %o as its own arm", (outcome, arm) => {
    // Act
    const response = retryVendorErrorNowResponse(outcome);

    // Assert
    expect(response.outcome.case).toBe(arm);
  });

  it("carries the detail of a busy answer", () => {
    // Act
    const response = retryVendorErrorNowResponse({ kind: "busy", detail: "a turn is in flight" });

    // Assert
    expect(response.outcome.value).toEqual(create(shimv1.RetryVendorErrorNowBusySchema, { detail: "a turn is in flight" }));
  });
});

// ---------------------------------------------------------------------------
// The retry a failed terminal promises
// ---------------------------------------------------------------------------

describe("the retry a failed terminal promises", () => {
  it.each([
    ["an overloaded API", OVERLOADED, { attempt: 1 }],
    ["an unreachable API", UNREACHABLE, { attempt: 1 }],
    ["an API refusal of the request itself", INVALID_REQUEST, undefined],
    ["a failure that is not an API failure", MODEL_ERROR, undefined],
    ["a completed turn", COMPLETED, undefined],
  ])("for %s is %o", (_name, terminal, promised) => {
    // Arrange
    const h = harness();

    // Act
    const promise = h.retry.turnEnded("turn-1", terminal);

    // Assert
    expect(promise).toEqual(promised);
  });

  it("names the next attempt when a retried turn fails again", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    const promise = h.retry.turnEnded("retry-1", OVERLOADED);

    // Assert
    expect(promise).toEqual({ attempt: 2 });
  });

  it("is none for the failure the chain gives up at", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    h.clock.now = START + VENDOR_ERROR_RETRY_WINDOW_MS;

    // Act
    const promise = h.retry.turnEnded("retry-1", OVERLOADED);

    // Assert
    expect(promise).toBeUndefined();
  });

  it("is none for a turn that answered none of the shim's", () => {
    // Arrange
    const h = harness();

    // Act
    const promise = h.retry.turnEnded(undefined, OVERLOADED);

    // Assert
    expect(promise).toBeUndefined();
  });

  it("is none for another turn's failure while the chain waits", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    const promise = h.retry.turnEnded("turn-2", OVERLOADED);

    // Assert
    expect(promise).toBeUndefined();
  });

  it("is none after stand-down", () => {
    // Arrange
    const h = harness();
    h.retry.stop("the session stood down");

    // Act
    const promise = h.retry.turnEnded("turn-1", OVERLOADED);

    // Assert
    expect(promise).toBeUndefined();
  });

  it("is recorded with its turn and attempt", () => {
    // Arrange
    const h = harness();
    const before = logSinkMark();

    // Act
    h.retry.turnEnded("turn-1", OVERLOADED);

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the failed turn's terminal promises agent-repl's retry; the feed draws no failure for it",
    );
    expect(records.map((record) => ({ level: record.level, turn: record.context["turn_id"], attempt: record.context["attempt"] }))).toEqual([
      { level: "info", turn: "turn-1", attempt: 1 },
    ]);
  });
});

describe("stampRetryPromise", () => {
  it("states the promised attempt on a failed terminal", () => {
    // Arrange
    const terminal = apiFailed({ case: "overloaded", value: create(conversationv1.ApiOverloadedSchema, {}) });

    // Act
    stampRetryPromise(terminal, { attempt: 3 });

    // Assert
    expect(terminal.result.case === "failure" ? terminal.result.value.retryPromised : undefined).toEqual(
      create(conversationv1.AgentFailureRetryPromisedSchema, { attempt: 3 }),
    );
  });

  it("throws for a terminal that is no failure", () => {
    // Arrange
    const terminal = frame({
      case: "success",
      value: create(conversationv1.AgentSuccessSchema, {
        outcome: { case: "completed", value: create(conversationv1.AgentCompletedSchema, {}) },
      }),
    });

    // Act
    const stamp = (): void => stampRetryPromise(terminal, { attempt: 1 });

    // Assert
    expect(stamp).toThrow("a retry was promised to a terminal that is no failure (success)");
  });
});

// ---------------------------------------------------------------------------
// A promised retry abandoned
// ---------------------------------------------------------------------------

describe("a promised retry abandoned", () => {
  it("is stated, naming the failed turn, when the vendor refuses the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the prompt queue is closed");

    // Act
    await fire(h);

    // Assert
    expect(h.states.at(-1)).toEqual({ abandoned: true, failedTurn: "turn-1", cause: "the prompt queue is closed" });
  });

  it("is stated when the session can never take the prompt", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = { kind: "unavailable", detail: "no vendor query is accepting prompts" };

    // Act
    await fire(h);

    // Assert
    expect(h.states.at(-1)).toEqual({ abandoned: true, failedTurn: "turn-1", cause: "no vendor query is accepting prompts" });
  });

  it("is stated at stand-down while the retry waits", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1", UNREACHABLE);

    // Act
    h.retry.stop("the session stood down");

    // Assert
    expect(h.states.at(-1)).toEqual({ abandoned: true, failedTurn: "turn-1", cause: "the session stood down" });
  });

  it("names the chain's latest failed turn", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);
    await failedTurnEnds(h, "retry-1");

    // Act
    h.retry.stop("the session stood down");

    // Assert
    expect(h.states.at(-1)).toMatchObject({ abandoned: true, failedTurn: "retry-1" });
  });

  it("is not stated at stand-down while the delivered retry runs", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    await fire(h);

    // Act
    h.retry.stop("the session stood down");

    // Assert
    expect(h.states.some((stated) => stated !== undefined && "abandoned" in stated)).toBe(false);
  });

  it("is not stated when a submitted prompt ends the chain", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");

    // Act
    h.retry.promptSubmitted("turn-2");

    // Assert
    expect(h.states.at(-1)).toBeUndefined();
  });

  it("ends the chain", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the prompt queue is closed");

    // Act
    await fire(h);

    // Assert
    expect({ standing: h.retry.standing(), standings: h.standings }).toEqual({ standing: false, standings: [true, false] });
  });

  it("records the refused prompt at ERROR with the abandoned turn", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    h.delivery = new Error("the prompt queue is closed");
    const before = logSinkMark();

    // Act
    await fire(h);

    // Assert
    const records = recordsSaying(
      logRecordsSince(before),
      "the vendor refused the retry prompt; agent-repl stopped retrying and the turn keeps its failure",
    );
    expect(records.map((record) => ({ level: record.level, turn: record.context["failed_turn"], abandoned: record.context["abandoned"] }))).toEqual([
      { level: "error", turn: "turn-1", abandoned: true },
    ]);
  });

  it("records a stand-down at INFO with the abandoned turn", async () => {
    // Arrange
    const h = harness();
    await failedTurnEnds(h, "turn-1");
    const before = logSinkMark();

    // Act
    h.retry.stop("the session stood down");

    // Assert
    const records = recordsSaying(logRecordsSince(before), "the shim is standing down; the failed turn keeps its failure");
    expect(records.map((record) => ({ level: record.level, turn: record.context["failed_turn"] }))).toEqual([
      { level: "info", turn: "turn-1" },
    ]);
  });

  it("is built as the session stream's abandoned arm", () => {
    // Act
    const update = vendorErrorRetryUpdate({ abandoned: true, failedTurn: "turn-1", cause: "the prompt queue is closed" });

    // Assert
    expect(update.update.case === "vendorErrorRetry" ? update.update.value.stated : undefined).toEqual({
      case: "abandoned",
      value: create(conversationv1.SessionVendorErrorRetryAbandonedSchema, {
        failedTurn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        cause: "the prompt queue is closed",
      }),
    });
  });
});

// ---------------------------------------------------------------------------
// The one way a chain ends
// ---------------------------------------------------------------------------

describe("closing a chain", () => {
  it("withdraws the standing exactly once whichever way the chain ends", async () => {
    // Arrange: one chain given up, one ended, one abandoned.
    const givenUp = harness();
    await failedTurnEnds(givenUp, "turn-1");
    await fire(givenUp);
    givenUp.clock.now = START + VENDOR_ERROR_RETRY_WINDOW_MS;
    const ended = harness();
    await failedTurnEnds(ended, "turn-1");
    const abandoned = harness();
    await failedTurnEnds(abandoned, "turn-1");

    // Act
    givenUp.retry.turnEnded("retry-1", OVERLOADED);
    ended.retry.promptSubmitted("turn-2");
    abandoned.retry.stop("the session stood down");

    // Assert
    expect([givenUp.standings, ended.standings, abandoned.standings]).toEqual([
      [true, false],
      [true, false],
      [true, false],
    ]);
  });

  it("leaves no timer and no latch whichever way the chain ends", async () => {
    // Arrange
    const timed = harness();
    await failedTurnEnds(timed, "turn-1");
    const latched = harness();
    await failedTurnEnds(latched, "turn-1", UNREACHABLE);

    // Act
    timed.retry.promptSubmitted("turn-2");
    latched.retry.stop("the session stood down");

    // Assert
    expect([timed.retry.scheduled(), timed.retry.awaitingNetwork(), latched.retry.scheduled(), latched.retry.awaitingNetwork()]).toEqual([
      false,
      false,
      false,
      false,
    ]);
  });

  it("is the only site that withdraws a chain's standing", () => {
    // Arrange
    const source = readFileSync(new URL("../../src/engine/vendor-error-retry.ts", import.meta.url), "utf8");

    // Act
    const withdrawals = source.split("this.deps.standing(false)").length - 1;

    // Assert: a hand-rolled ending elsewhere would withdraw it a second way.
    expect(withdrawals).toBe(1);
  });
});

describe("the retry carried between shims", () => {
  it("has nothing in the way of a hand-over with no chain", () => {
    expect(harness().retry.uncarried).toBeUndefined();
  });

  it("names a turn waiting for its retry as in the way", async () => {
    // Arrange
    const h = harness();

    // Act
    await failedTurnEnds(h, "turn-1");

    // Assert
    expect(h.retry.uncarried).toBe("a failed turn waits for its retry");
  });

  it("never gives a chain an id the last shim gave one", async () => {
    // Arrange
    const last = harness();
    await failedTurnEnds(last, "turn-1");
    last.retry.turnEnded("retry-1", COMPLETED);
    const next = harness();

    // Act
    next.retry.adopt(overTheWire(last.retry.carry()));

    // Assert
    expect(next.retry.carry()).toEqual(last.retry.carry());
    expect(next.retry.carry()).not.toEqual(harness().retry.carry());
  });
});
