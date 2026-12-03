/**
 * The cold gate: the four facts read off the transcript, and the judgement.
 *
 * WHAT THIS GUARDS: that a cold continuation is REFUSED with its cost before
 * any money is spent. The failure mode being excluded is a resume that quietly
 * pays full price for a lapsed cache — the user learns about it on the bill, at
 * which point the refusal this module exists to produce is worthless.
 */
import { mkdirSync, mkdtempSync, writeFileSync } from "node:fs";
import os from "node:os";
import path from "node:path";
import { describe, expect, it } from "vitest";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import { keepalivePromptText } from "../../src/engine/keepalive.js";
import {
  CACHE_TTL_1H_MS,
  CACHE_TTL_5M_MS,
  COLD_GATE_FLOOR_TOKENS,
  CACHE_READ_PRICE,
  CACHE_WRITE_PRICE,
  cacheRequestOf,
  coverageContext,
  judgeCold,
  leftContextCached,
  readTranscriptFacts,
  sessionCacheLapse,
  sessionCold,
  TRANSCRIPT_OPENING_MAX_CHARS,
  type TranscriptFacts,
} from "../../src/engine/cold.js";

function transcript(lines: unknown[]): string {
  const dir = mkdtempSync(path.join(os.tmpdir(), "shim-cold-"));
  const file = path.join(dir, "session.jsonl");
  writeFileSync(file, lines.map((line) => JSON.stringify(line)).join("\n"), "utf8");
  return file;
}

function assistant(overrides: Record<string, unknown> = {}): Record<string, unknown> {
  return {
    type: "assistant",
    timestamp: "2026-08-29T12:00:00.000Z",
    message: {
      model: "claude-opus-5",
      usage: {
        input_tokens: 2,
        cache_creation_input_tokens: 100,
        cache_read_input_tokens: 1000,
        cache_creation: { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 100 },
      },
    },
    ...overrides,
  };
}

describe("reading the transcript's facts", () => {
  it("answers absence when there is no transcript", () => {
    const dir = mkdtempSync(path.join(os.tmpdir(), "shim-cold-"));

    expect(readTranscriptFacts(path.join(dir, "missing.jsonl"))).toBeUndefined();
  });

  it("sums the last request's cache reads, cache writes and fresh input", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.contextTokens).toBe(1102);
  });

  it("takes the LAST assistant line's figures, not the first", () => {
    const file = transcript([
      assistant(),
      assistant({ message: { model: "m", usage: { input_tokens: 1, cache_read_input_tokens: 5 } } }),
    ]);

    expect(readTranscriptFacts(file)?.contextTokens).toBe(6);
  });

  it("reads the request instant from the line's timestamp", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.lastRequestAtMs).toBe(
      Date.parse("2026-08-29T12:00:00.000Z"),
    );
  });

  it("reads the 5-minute tier when only the 5m ephemeral bucket was written", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.cacheTtlMs).toBe(CACHE_TTL_5M_MS);
  });

  it("reads the 1-hour tier when the 1h ephemeral bucket was written", () => {
    const file = transcript([
      assistant({
        message: {
          model: "m",
          usage: { cache_creation: { ephemeral_1h_input_tokens: 14001, ephemeral_5m_input_tokens: 0 } },
        },
      }),
    ]);

    expect(readTranscriptFacts(file)?.cacheTtlMs).toBe(CACHE_TTL_1H_MS);
  });

  it("keeps the tier the last write bought across a request that wrote nothing", () => {
    // A request that only READ the cache refreshed the entry an earlier request
    // wrote; it says nothing of its own about the tier.
    const file = transcript([
      assistant({
        message: { model: "m", usage: { cache_creation: { ephemeral_1h_input_tokens: 500, ephemeral_5m_input_tokens: 0 } } },
      }),
      assistant({
        message: {
          model: "m",
          usage: { cache_read_input_tokens: 900, cache_creation: { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 0 } },
        },
      }),
    ]);

    expect(readTranscriptFacts(file)?.cacheTtlMs).toBe(CACHE_TTL_1H_MS);
  });

  it("reads the 5-minute tier when the only request wrote nothing", () => {
    const file = transcript([assistant({ message: { model: "m", usage: { cache_read_input_tokens: 900 } } })]);

    expect(readTranscriptFacts(file)?.cacheTtlMs).toBe(CACHE_TTL_5M_MS);
  });

  it("recovers the model the conversation was last answered by", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.lastModel).toBe("claude-opus-5");
  });

  it("never recovers the synthetic marker as the model", () => {
    // Arrange: the CLI's own notice for a refused request comes after a real answer.
    const file = transcript([
      assistant(),
      assistant({
        isApiErrorMessage: true,
        message: { model: "<synthetic>", usage: { input_tokens: 0, cache_read_input_tokens: 0 } },
      }),
    ]);

    // Act + Assert
    expect(readTranscriptFacts(file)?.lastModel).toBe("claude-opus-5");
  });

  it("never reads a CLI notice's zeroed usage as the conversation's size", () => {
    // Arrange
    const file = transcript([
      assistant(),
      assistant({
        isApiErrorMessage: true,
        message: { model: "<synthetic>", usage: { input_tokens: 0, cache_read_input_tokens: 0 } },
      }),
    ]);

    // Act + Assert
    expect(readTranscriptFacts(file)?.contextTokens).toBe(1102);
  });

  it("skips a synthetic record that is not flagged as an api error", () => {
    // Arrange: a session-limit or stop notice carries the marker without the flag.
    const file = transcript([
      assistant(),
      assistant({ message: { model: "<synthetic>", usage: { input_tokens: 0 } } }),
    ]);

    // Act + Assert
    expect(readTranscriptFacts(file)?.lastModel).toBe("claude-opus-5");
  });

  it("recovers no model from a transcript that holds only CLI notices", () => {
    // Arrange
    const file = transcript([
      assistant({ isApiErrorMessage: true, message: { model: "<synthetic>", usage: { input_tokens: 0 } } }),
    ]);

    // Act + Assert
    expect(readTranscriptFacts(file)?.lastModel).toBeUndefined();
  });

  it("recovers the permission mode from the last user record", () => {
    const file = transcript([
      { type: "user", permissionMode: "default" },
      { type: "user", permissionMode: "auto" },
      assistant(),
    ]);

    expect(readTranscriptFacts(file)?.lastPermissionMode).toBe("auto");
  });

  it("skips an unparsable trailing line rather than refusing to start", () => {
    const dir = mkdtempSync(path.join(os.tmpdir(), "shim-cold-"));
    mkdirSync(dir, { recursive: true });
    const file = path.join(dir, "torn.jsonl");
    writeFileSync(file, `${JSON.stringify(assistant())}\n{"type":"assist`, "utf8");

    expect(readTranscriptFacts(file)?.contextTokens).toBe(1102);
  });

  it("states that it saw usage when an assistant line carried some", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.sawUsage).toBe(true);
  });

  it("states that it saw NO usage when no assistant line carried any", () => {
    // A zero that cannot be told from an absence ranks an unread conversation
    // as the cheapest one.
    const file = transcript([{ type: "user", message: { role: "user", content: "just asked" } }]);

    expect(readTranscriptFacts(file)?.sawUsage).toBe(false);
  });

  it("takes the OPENING from the first user prompt, not the last", () => {
    const file = transcript([
      { type: "user", message: { role: "user", content: "explain hash tables" } },
      { type: "user", message: { role: "user", content: "now the collisions" } },
    ]);

    expect(readTranscriptFacts(file)?.opening).toBe("explain hash tables");
  });

  it("truncates the opening at the stated cap", () => {
    const file = transcript([
      { type: "user", message: { role: "user", content: "x".repeat(500) } },
    ]);

    expect(readTranscriptFacts(file)?.opening).toBe("x".repeat(TRANSCRIPT_OPENING_MAX_CHARS));
  });

  it("never opens a listing with the shim's own keep-alive prompt", () => {
    // A keep-alive is never served; a conversation that began idle opens with
    // the first thing a person said.
    const file = transcript([
      { type: "user", message: { role: "user", content: keepalivePromptText(1) } },
      { type: "user", message: { role: "user", content: "explain hash tables" } },
    ]);

    expect(readTranscriptFacts(file)?.opening).toBe("explain hash tables");
  });

  it("states no opening when the transcript holds no user prompt", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.opening).toBeUndefined();
  });

  it("counts the user prompts the transcript holds", () => {
    const file = transcript([
      { type: "user", message: { role: "user", content: "one" } },
      assistant(),
      { type: "user", message: { role: "user", content: "two" } },
    ]);

    expect(readTranscriptFacts(file)?.prompts).toBe(2);
  });

  it("does not count a tool result as a prompt", () => {
    const file = transcript([
      { type: "user", message: { role: "user", content: "one" } },
      { type: "user", message: { role: "user", content: [{ type: "tool_result", text: "out" }] } },
    ]);

    expect(readTranscriptFacts(file)?.prompts).toBe(1);
  });

  it("reports the clear's instant when the last boundary is a clear", () => {
    const file = transcript([
      {
        type: "user",
        timestamp: "2026-08-29T11:00:00.000Z",
        message: { role: "user", content: "<command-name>/clear</command-name>" },
      },
      { type: "user", message: { role: "user", content: "fresh start" } },
    ]);

    expect(readTranscriptFacts(file)?.clearedAtMs).toBe(Date.parse("2026-08-29T11:00:00.000Z"));
  });

  it("reports NO clear when a compaction came after it", () => {
    // Last-writer-wins: the conversation no longer resumes empty.
    const file = transcript([
      {
        type: "user",
        timestamp: "2026-08-29T11:00:00.000Z",
        message: { role: "user", content: "<command-name>/clear</command-name>" },
      },
      { type: "system", subtype: "compact_boundary" },
    ]);

    expect(readTranscriptFacts(file)?.clearedAtMs).toBeUndefined();
  });

  it("reports no clear for a conversation that was never cut", () => {
    expect(readTranscriptFacts(transcript([assistant()]))?.clearedAtMs).toBeUndefined();
  });
});

// ABOVE THE COLD-GATE FLOOR ON PURPOSE. The gate does not ask at or under
// 150,000 tokens, so a fixture under it would make every judging case below read
// "warm" for the floor's reason rather than the one it is testing.
const FACTS: TranscriptFacts = {
  contextTokens: 180_000,
  cachedTokens: 180_000,
  sawUsage: true,
  lastRequestAtMs: 1_000_000,
  cacheTtlMs: CACHE_TTL_5M_MS,
  lastModel: "claude-opus-5",
  prompts: 1,
};

describe("what one assistant record states about its request", () => {
  it("states the 1-hour tier for a request that wrote the 1h bucket", () => {
    const record = { message: { model: "m", usage: { cache_creation: { ephemeral_1h_input_tokens: 3, ephemeral_5m_input_tokens: 0 } } } };

    expect(cacheRequestOf(record)).toEqual({ writtenTtlMs: CACHE_TTL_1H_MS, contextTokens: 0, cachedTokens: 0 });
  });

  it("states the 5-minute tier for a request that wrote the 5m bucket", () => {
    const record = { message: { model: "m", usage: { cache_creation: { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 3 } } } };

    expect(cacheRequestOf(record)).toEqual({ writtenTtlMs: CACHE_TTL_5M_MS, contextTokens: 0, cachedTokens: 0 });
  });

  it("states the 5-minute tier for cache writes with no per-tier split", () => {
    const record = { message: { model: "m", usage: { cache_creation_input_tokens: 3 } } };

    expect(cacheRequestOf(record)).toEqual({ writtenTtlMs: CACHE_TTL_5M_MS, contextTokens: 3, cachedTokens: 3 });
  });

  it("states no tier for a request that wrote nothing", () => {
    const record = { message: { model: "m", usage: { cache_read_input_tokens: 3 } } };

    expect(cacheRequestOf(record)).toEqual({ writtenTtlMs: undefined, contextTokens: 3, cachedTokens: 3 });
  });

  it("states the context the request sent as its read, written and uncached input", () => {
    const record = { message: { model: "m", usage: { input_tokens: 2, cache_creation_input_tokens: 30, cache_read_input_tokens: 400 } } };

    expect(cacheRequestOf(record)?.contextTokens).toBe(432);
  });

  it("states what the request left cached as its read and written input, never its uncached input", () => {
    const record = { message: { model: "m", usage: { input_tokens: 2, cache_creation_input_tokens: 30, cache_read_input_tokens: 400 } } };

    expect(cacheRequestOf(record)?.cachedTokens).toBe(430);
  });

  it("is no request when the record states no usage", () => {
    expect(cacheRequestOf({ message: { model: "m" } })).toBeUndefined();
  });

  it("is no request when the CLI wrote the record itself", () => {
    const record = { message: { model: "<synthetic>", usage: { input_tokens: 0 } } };

    expect(cacheRequestOf(record)).toBeUndefined();
  });

  it("is no request when the record is a failed API call", () => {
    const record = { isApiErrorMessage: true, message: { model: "m", usage: { input_tokens: 0 } } };

    expect(cacheRequestOf(record)).toBeUndefined();
  });
});

describe("judging the cache", () => {
  it("is warm inside the tier", () => {
    expect(judgeCold(FACTS, 1_000_000 + CACHE_TTL_5M_MS - 1, "claude-opus-5")).toBeUndefined();
  });

  it("is LAPSED past the tier", () => {
    expect(judgeCold(FACTS, 1_000_000 + CACHE_TTL_5M_MS + 1, "claude-opus-5")).toBe("lapsed");
  });

  it("is a MODEL SWITCH when the models differ, however recent the request", () => {
    // The prompt cache is per model, so recency buys nothing across a switch.
    expect(judgeCold(FACTS, 1_000_000 + 1, "claude-sonnet-5")).toBe("model_switch");
  });

  it("is warm when no model was requested", () => {
    expect(judgeCold(FACTS, 1_000_000 + 1, undefined)).toBeUndefined();
  });

  it("is warm when the transcript states no request instant", () => {
    expect(judgeCold({ ...FACTS, lastRequestAtMs: 0 }, 9_999_999, "claude-opus-5")).toBeUndefined();
  });
});

/** The one record the floor writes when it lets a continuation through. */
function floorRecord(before: number): { level: string; context: Record<string, unknown> } | undefined {
  return logRecordsSince(before).find((record) => record.message.includes("under the cold-gate floor"));
}

describe("the cold-gate floor", () => {
  // OWNER RULING, 2026-09-13: no cold gate when the context a cold read would
  // re-read is at or under 150,000 tokens (raised from 70,000 then 120,000 on
  // 2026-10-14, again 2026-11-11); above 150,000 the gate asks. The floor is stated once here so a change to the constant has to
  // be a deliberate change to this table too.
  it("stands at the 150,000 tokens the owner ruled", () => {
    expect(COLD_GATE_FLOOR_TOKENS).toBe(150_000);
  });

  const LAPSED_AT = 1_000_000 + CACHE_TTL_5M_MS + 1;

  const cases: ReadonlyArray<{
    readonly name: string;
    readonly facts: TranscriptFacts;
    readonly nowMs: number;
    readonly requestedModel: string | undefined;
    readonly expected: string | undefined;
  }> = [
    {
      name: "a lapse holding exactly 150,000 tokens continues WARM: the gate asks only above the floor",
      facts: { ...FACTS, contextTokens: 150_000 },
      nowMs: LAPSED_AT,
      requestedModel: "claude-opus-5",
      expected: undefined,
    },
    {
      name: "a lapse holding 150,001 tokens GATES, one token above the floor",
      facts: { ...FACTS, contextTokens: 150_001 },
      nowMs: LAPSED_AT,
      requestedModel: "claude-opus-5",
      expected: "lapsed",
    },
    {
      name: "a lapse holding 0 tokens (a fresh transcript) continues WARM",
      facts: { ...FACTS, contextTokens: 0 },
      nowMs: LAPSED_AT,
      requestedModel: "claude-opus-5",
      expected: undefined,
    },
    {
      name: "a MODEL CHANGE holding 50,000 tokens continues WARM: the same floor applies to a switch",
      facts: { ...FACTS, contextTokens: 50_000 },
      nowMs: 1_000_000 + 1,
      requestedModel: "claude-sonnet-5",
      expected: undefined,
    },
    {
      name: "a lapse holding 200,000 tokens GATES as before",
      facts: { ...FACTS, contextTokens: 200_000 },
      nowMs: LAPSED_AT,
      requestedModel: "claude-opus-5",
      expected: "lapsed",
    },
  ];

  for (const testCase of cases) {
    it(testCase.name, () => {
      expect(judgeCold(testCase.facts, testCase.nowMs, testCase.requestedModel)).toBe(
        testCase.expected,
      );
    });
  }

  it("records ONE info line naming the context, the lapse and the rule when it lets a lapse through", () => {
    // Arrange: a lapsed conversation exactly at the floor.
    const before = logSinkMark();

    // Act.
    judgeCold({ ...FACTS, contextTokens: 150_000 }, LAPSED_AT, "claude-opus-5");

    // Assert: the log can answer "why was I not asked".
    const record = floorRecord(before);
    expect([record?.level, record?.context.context_tokens, record?.context.floor_tokens, record?.context.lapse_ms, record?.context.reason]).toEqual([
      "info",
      150_000,
      150_000,
      CACHE_TTL_5M_MS + 1,
      "lapsed",
    ]);
  });

  it("records NOTHING when the conversation was warm anyway, so the floor is not credited for it", () => {
    // Arrange: inside the tier, and far under the floor.
    const before = logSinkMark();

    // Act.
    judgeCold({ ...FACTS, contextTokens: 1_000 }, 1_000_000 + 1, "claude-opus-5");

    // Assert.
    expect(floorRecord(before)).toBeUndefined();
  });
});

describe("the refusal message", () => {
  it("carries the cost and the lapsed tier", () => {
    const cold = sessionCold(FACTS, "lapsed", "claude-opus-5");

    expect({
      contextTokens: cold.contextTokens,
      lastRequestAtMs: cold.lastRequestAtMs,
      reason: cold.reason.case,
      ttl: cold.reason.case === "lapsed" ? cold.reason.value.cacheTtlMs : undefined,
    }).toEqual({
      contextTokens: 180_000n,
      lastRequestAtMs: 1_000_000n,
      reason: "lapsed",
      ttl: BigInt(CACHE_TTL_5M_MS),
    });
  });

  it("names the requested model on a model switch", () => {
    const cold = sessionCold(FACTS, "model_switch", "claude-sonnet-5");

    expect([cold.reason.case, cold.requestedModel?.name]).toEqual(["modelSwitch", "claude-sonnet-5"]);
  });
});

describe("reading facts off a transcript that cannot be read", () => {
  it("RAISES a read failure that is not a missing file, rather than judging the cache from nothing", () => {
    // Arrange: a directory where a transcript file is expected.
    const dir = mkdtempSync(path.join(os.tmpdir(), "shim-cold-eisdir-"));

    // Act + Assert: EISDIR is a broken state dir, not an absent conversation.
    expect(() => readTranscriptFacts(dir)).toThrow(/EISDIR|illegal operation/);
  });

  it("skips an assistant record that states no usage, because it says nothing about the cache", () => {
    // Arrange: the usage-bearing record comes FIRST, the usageless one after.
    const file = transcript([
      assistant(),
      { type: "assistant", timestamp: "2026-08-29T13:00:00.000Z", message: { model: "other" } },
    ]);

    // Act.
    const facts = readTranscriptFacts(file);

    // Assert: the earlier record's numbers survive untouched.
    expect([facts?.contextTokens, facts?.lastModel]).toEqual([1102, "claude-opus-5"]);
  });

  it("leaves the model unstated when no assistant record named one", () => {
    const file = transcript([
      { type: "assistant", timestamp: "2026-08-29T12:00:00.000Z", message: { usage: { input_tokens: 7 } } },
    ]);

    expect(readTranscriptFacts(file)?.lastModel).toBeUndefined();
  });
});

describe("the held cache's projected lapse", () => {
  it.each([
    ["at the floor", COLD_GATE_FLOOR_TOKENS, "ungated"],
    ["above the floor", COLD_GATE_FLOOR_TOKENS + 1, "gated"],
    ["under the floor", COLD_GATE_FLOOR_TOKENS - 1, "ungated"],
    ["with no context", 0, "ungated"],
  ] as const)("states the gate's verdict %s", (_name, contextTokens, verdict) => {
    // Act
    const lapse = sessionCacheLapse(1_000, contextTokens, 400, 600);

    // Assert
    expect(lapse.afterLapse.case).toBe(verdict);
  });

  it("states when the cache lapses", () => {
    // Act
    const lapse = sessionCacheLapse(1_234, 0, 1_000, 234);

    // Assert
    expect(lapse.lapsesAtMs).toBe(1_234n);
  });

  it("states the context a gated resume re-reads", () => {
    // Act
    const lapse = sessionCacheLapse(1_000, 180_000, 400, 600);

    // Assert
    expect(lapse.afterLapse.case === "gated" ? lapse.afterLapse.value.contextTokens : undefined).toBe(180_000n);
  });

  it("states the last request and the lifetime a gated lapse will report", () => {
    // Act
    const lapse = sessionCacheLapse(1_000, 180_000, 400, 600);

    // Assert
    const gated = lapse.afterLapse.case === "gated" ? lapse.afterLapse.value : undefined;
    expect({ lastRequestAtMs: gated?.lastRequestAtMs, cacheTtlMs: gated?.cacheTtlMs }).toEqual({
      lastRequestAtMs: 400n,
      cacheTtlMs: 600n,
    });
  });
});

describe("reading a compaction as the latest request", () => {
  const boundary = (overrides: Record<string, unknown> = {}): Record<string, unknown> => ({
    type: "system",
    subtype: "compact_boundary",
    timestamp: "2026-08-29T13:00:00.000Z",
    compactMetadata: { trigger: "manual", preTokens: 230437, postTokens: 16048 },
    ...overrides,
  });

  it("takes the context the compaction left", () => {
    // Arrange
    const file = transcript([assistant(), boundary()]);

    // Act
    const facts = readTranscriptFacts(file);

    // Assert
    expect(facts?.contextTokens).toBe(16048);
  });

  it("states the context the compaction left as cached, as before the coverage rule", () => {
    // Arrange
    const file = transcript([assistant(), boundary()]);

    // Act
    const facts = readTranscriptFacts(file);

    // Assert
    expect(facts?.cachedTokens).toBe(16048);
  });

  it("takes the compaction's instant as the last request", () => {
    // Arrange
    const file = transcript([assistant(), boundary()]);

    // Act
    const facts = readTranscriptFacts(file);

    // Assert
    expect(facts?.lastRequestAtMs).toBe(Date.parse("2026-08-29T13:00:00.000Z"));
  });

  it("is overtaken by an answer after the compaction", () => {
    // Arrange
    const file = transcript([assistant(), boundary(), assistant({ timestamp: "2026-08-29T14:00:00.000Z" })]);

    // Act
    const facts = readTranscriptFacts(file);

    // Assert
    expect(facts?.contextTokens).toBe(1102);
    expect(facts?.lastRequestAtMs).toBe(Date.parse("2026-08-29T14:00:00.000Z"));
  });

  it("leaves the facts as they stood for a boundary that states no size", () => {
    // Arrange
    const file = transcript([assistant(), boundary({ compactMetadata: { trigger: "manual" } })]);

    // Act
    const facts = readTranscriptFacts(file);

    // Assert
    expect(facts?.contextTokens).toBe(1102);
    expect(facts?.lastRequestAtMs).toBe(Date.parse("2026-08-29T12:00:00.000Z"));
  });
});

// THE INCIDENT'S OWN FIGURES (torch-human-cancel-hang, 2026-11-11 14:58 UTC):
// a vendor-error retry sent 916,455 tokens uncached over a 35,089-token cached
// prefix and wrote nothing.
const RETRY_CONTEXT = 916_455 + 35_089;

describe("whether a request left its context cached", () => {
  it("states the vendor's read and one-hour write prices", () => {
    expect([CACHE_READ_PRICE, CACHE_WRITE_PRICE]).toEqual([0.1, 2]);
  });

  const cases: ReadonlyArray<{ readonly name: string; readonly contextTokens: number; readonly cachedTokens: number; readonly expected: boolean }> = [
    { name: "the incident's retry, its context uncached past the prefix, left it UNCACHED", contextTokens: RETRY_CONTEXT, cachedTokens: 35_089, expected: false },
    { name: "an ordinary request, a few tokens past its last breakpoint, left it cached", contextTokens: 945_000, cachedTokens: 944_998, expected: true },
    { name: "an uncached part whose write costs exactly the re-read left it cached", contextTokens: 100_000, cachedTokens: 95_000, expected: true },
    { name: "an uncached part one token past the re-read's cost left it UNCACHED", contextTokens: 100_000, cachedTokens: 94_999, expected: false },
    { name: "a request that sent nothing has nothing to keep, and counts as cached", contextTokens: 0, cachedTokens: 0, expected: true },
  ];

  for (const testCase of cases) {
    it(testCase.name, () => {
      expect(leftContextCached({ contextTokens: testCase.contextTokens, cachedTokens: testCase.cachedTokens })).toBe(testCase.expected);
    });
  }

  it("states a coverage's context, cached and uncached tokens for the log", () => {
    expect(coverageContext({ contextTokens: 10, cachedTokens: 7 })).toEqual({ context_tokens: 10, cached_tokens: 7, uncached_tokens: 3 });
  });

  it("reads the last request's cached tokens off the transcript", () => {
    const file = transcript([
      assistant(),
      assistant({ message: { model: "m", usage: { input_tokens: 916_455, cache_read_input_tokens: 35_089, cache_creation_input_tokens: 0 } } }),
    ]);

    expect(readTranscriptFacts(file)?.cachedTokens).toBe(35_089);
  });
});

describe("judging a cache whose last request left its context uncached", () => {
  const UNCACHED: TranscriptFacts = { ...FACTS, cacheTtlMs: CACHE_TTL_1H_MS, contextTokens: RETRY_CONTEXT, cachedTokens: 35_089 };
  const INSIDE_TIER = FACTS.lastRequestAtMs + 52 * 60 * 1000;

  it("judges it LAPSED inside its tier, so the gate asks before the full-price read", () => {
    expect(judgeCold(UNCACHED, INSIDE_TIER, "claude-opus-5")).toBe("lapsed");
  });

  it("records the coverage that judged it at INFO", () => {
    // Arrange
    const before = logSinkMark();

    // Act
    judgeCold(UNCACHED, INSIDE_TIER, "claude-opus-5");

    // Assert
    const record = logRecordsSince(before).find((r) => r.message.includes("left its context uncached"));
    expect([record?.level, record?.context.context_tokens, record?.context.cached_tokens, record?.context.uncached_tokens]).toEqual([
      "info",
      RETRY_CONTEXT,
      35_089,
      916_455,
    ]);
  });

  it("judges a cached context inside its tier warm, as before", () => {
    expect(judgeCold({ ...UNCACHED, cachedTokens: RETRY_CONTEXT }, INSIDE_TIER, "claude-opus-5")).toBeUndefined();
  });

  it("lets an uncached context under the floor continue without the gate", () => {
    expect(judgeCold({ ...UNCACHED, contextTokens: 100_000, cachedTokens: 0 }, INSIDE_TIER, "claude-opus-5")).toBeUndefined();
  });
});

describe("cacheRequestOf's instant", () => {
  it("states the record's own timestamp as atMs", () => {
    const record = { type: "assistant", timestamp: "2026-08-29T13:00:00.123Z", message: { usage: { input_tokens: 1 } } };

    expect(cacheRequestOf(record as never)?.atMs).toBe(Date.parse("2026-08-29T13:00:00.123Z"));
  });

  it("states no instant when the record's timestamp is illegible", () => {
    const record = { type: "assistant", timestamp: "not a time", message: { usage: { input_tokens: 1 } } };

    expect(cacheRequestOf(record as never)?.atMs).toBeUndefined();
  });
});
