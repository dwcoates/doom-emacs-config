/**
 * Holding a resumed session's start until its MCP servers stop connecting.
 *
 * WHAT THIS GUARDS: a request that leaves while a server is `pending` changes
 * how the vendor renders the history's tool announcements and misses the
 * prompt cache. Each case is one outcome of the wait.
 */
import { describe, expect, it } from "vitest";
import { awaitMcpSettled, MCP_SETTLE_BOUND_MS, MCP_SETTLE_POLL_MS, pendingServers } from "../../src/engine/mcp-settle.js";
import type { McpServerStatusLike } from "../../src/sdk/types.js";
import { logRecordsSince, logSinkMark } from "../log-records.js";

const server = (name: string, status: McpServerStatusLike["status"]): McpServerStatusLike => ({ name, status, scope: "claudeai" }) as McpServerStatusLike;

/** A virtual clock: sleeping advances it, so no test waits on time. */
function clock(): { nowMs: () => number; sleep: (ms: number) => Promise<void>; slept: number[] } {
  let now = 0;
  const slept: number[] = [];
  return {
    nowMs: () => now,
    sleep: async (ms) => {
      slept.push(ms);
      now += ms;
    },
    slept,
  };
}

describe("pendingServers", () => {
  it("names only the pending servers", () => {
    expect(pendingServers([server("a", "pending"), server("b", "connected"), server("c", "failed"), server("d", "pending")])).toEqual(["a", "d"]);
  });
});

describe("awaitMcpSettled", () => {
  it("settles at once, without sleeping, when nothing is pending", async () => {
    // Arrange.
    const time = clock();

    // Act.
    const outcome = await awaitMcpSettled({ read: async () => [server("a", "connected")], ...time });

    // Assert.
    expect(outcome).toEqual({ kind: "settled", waitedMs: 0, polls: 1 });
    expect(time.slept).toEqual([]);
  });

  it("polls until the pending servers connect", async () => {
    // Arrange.
    const time = clock();
    const answers = [[server("a", "pending")], [server("a", "pending")], [server("a", "connected")]];
    const before = logSinkMark();

    // Act.
    const outcome = await awaitMcpSettled({ read: async () => answers.shift() ?? [], ...time });

    // Assert.
    expect(outcome).toEqual({ kind: "settled", waitedMs: 2 * MCP_SETTLE_POLL_MS, polls: 3 });
    expect(time.slept).toEqual([MCP_SETTLE_POLL_MS, MCP_SETTLE_POLL_MS]);
    expect(logRecordsSince(before).filter((r) => r.level === "error")).toEqual([]);
  });

  it("treats failed and needs-auth servers as settled", async () => {
    const outcome = await awaitMcpSettled({ read: async () => [server("a", "failed"), server("b", "needs-auth")], ...clock() });
    expect(outcome.kind).toBe("settled");
  });

  it("states the bound firing at error with the pending names and the expected time", async () => {
    // Arrange.
    const time = clock();
    const before = logSinkMark();

    // Act.
    const outcome = await awaitMcpSettled({ read: async () => [server("claude.ai Docs", "pending")], ...time });

    // Assert.
    expect(outcome).toMatchObject({ kind: "bound_exceeded", pending: ["claude.ai Docs"] });
    expect(outcome.kind === "bound_exceeded" && outcome.waitedMs).toBeGreaterThanOrEqual(MCP_SETTLE_BOUND_MS);
    const errors = logRecordsSince(before).filter((r) => r.level === "error");
    expect(errors.map((r) => [r.context.pending, r.context.bound_ms, r.context.expected_ms])).toEqual([["claude.ai Docs", MCP_SETTLE_BOUND_MS, 17_000]]);
  });

  it("honors an injected bound", async () => {
    const outcome = await awaitMcpSettled({ read: async () => [server("a", "pending")], boundMs: 1000, pollMs: 250, ...clock() });
    expect(outcome).toMatchObject({ kind: "bound_exceeded", waitedMs: 1000, polls: 5 });
  });

  it("states a failed status read at error and ends the wait", async () => {
    // Arrange.
    const before = logSinkMark();

    // Act.
    const outcome = await awaitMcpSettled({
      read: async () => {
        throw new Error("Query closed before response received");
      },
      ...clock(),
    });

    // Assert.
    expect(outcome).toEqual({ kind: "read_failed", waitedMs: 0, cause: "Query closed before response received" });
    expect(logRecordsSince(before).filter((r) => r.level === "error").map((r) => r.context.cause)).toEqual(["Query closed before response received"]);
  });
});
